// Reference client for the Arizona JSON (`?json`) render target.
//
// A minimal, faithful counterpart of the browser worker (assets/js/
// arizona-core.js + arizona-worker.js) for non-browser clients: it speaks the
// exact same WebSocket wire protocol, but reconstructs a JSON *widget tree*
// instead of HTML and applies ops against an `az -> node` registry instead of
// the DOM. This is the executable spec a real platform client (Kotlin/Compose,
// Swift/SwiftUI, ...) mirrors.
//
// Differences from the browser worker, by design:
//   - interleave JSON-encodes each dynamic value (string -> quoted, number ->
//     as-is) instead of string-concatenating;
//   - a `#slot` is a transparent fragment (its children splice into the parent);
//   - ops resolve nodes via an `az` registry, not `querySelector`.
//
// Native has no SSR page, so the client connects with `_az_reconnect=1` to make
// the live process send its `mount_and_render` output as the first OP_REPLACE.

// Op codes (mirror include/arizona_wire.hrl).
const OP_TEXT = 0;
const OP_SET_ATTR = 1;
const OP_REM_ATTR = 2;
const OP_REMOVE_NODE = 4;
const OP_INSERT = 5;
const OP_REMOVE = 6;
const OP_ITEM_PATCH = 7;
const OP_REPLACE = 8;
const OP_MOVE = 9;
// arizona_effect op codes (mirror include/arizona_effect.hrl).
const EFFECT_PUSH_EVENT = 0;
const EFFECT_NAVIGATE = 10;

// A command value holds one command ([0, "inc"]) or a list of them
// ([[0, "inc"], [10, "/n"]]), told apart by the first element exactly as the
// web client's executeJS does.
const commands = (cmds) => (Array.isArray(cmds) && Array.isArray(cmds[0]) ? cmds : [cmds]);

// Is `c` a navigation this client runs? Newer wins: the reply to an older
// navigate than the last one sent runs none. Only a bare navigate is one: a
// `transition` (and whatever it wraps) and a `patch` are web-only effects
// `_runEffect` skips, like every effect but push_event and navigate.
const isNavigation = (c) => Array.isArray(c) && c[0] === EFFECT_NAVIGATE;

// Does an effect list navigate away from `page` (a URL), the page a navigate's
// reply answers for? Such a reply is itself a navigation (a redirect, a full
// navigate), so the page it asked for did not go on screen. One that only names a
// fragment of that page, and is no full navigate, has nothing to ask the server.
// A reply whose navigation this client skips put its page on screen.
const navigates = (effects, page) =>
    (effects ?? []).some(
        (c) => isNavigation(c) && (c[2]?.full === true || !fragmentOf(c[1], page)),
    );

// Does `url`, resolved against `page`, name a fragment of it (the same path and
// query, an empty one included)? A native client has no `<base>`: the page is
// the base its URLs resolve against.
function fragmentOf(url, page) {
    if (typeof url !== 'string') return false;
    const u = new URL(url, page);
    const p = new URL(page);
    const hasQuery = (h) => h.split('#')[0].includes('?');
    return (
        (u.hash !== '' || u.href.endsWith('#')) &&
        u.pathname === p.pathname &&
        u.search === p.search &&
        hasQuery(u.href) === hasQuery(p.href)
    );
}

// A page as a URL fragments resolve against.
const pageUrl = (path, qs) => `http://page${path}${qs ? `?${qs}` : ''}`;

// Heartbeat (the protocol of assets/js/arizona-worker.js): the client pings '0' every 30s
// and the server pongs '1'; a missed pong before the next tick means the socket
// is silently dead, so we close it and let the reconnect path re-open.
const SYS_PING = '0';
const SYS_PONG = '1';
const HEARTBEAT_MS = 30000;
// Close codes (must match arizona_socket.erl): a crash after the mount, and a
// failed mount. A view that crashes within CRASH_STABLE_MS of its mount does not
// reset the reconnect backoff -- mirrors the browser worker, except that the worker
// also closes 4500 itself on a frame it cannot read, where this client skips it.
const WS_CLOSE_CRASH = 4500;
const WS_CLOSE_MOUNT_FAILED = 4501;
const CRASH_STABLE_MS = 10000;
// The first reconnect attempt index whose backoff delay is the cap (10 s).
const BACKOFF_CAP_ATTEMPT = 3;
// The fresh connections that answer navigates issued with no user input are bounded
// (mirrors navLoadDelay in assets/js/arizona-connection.js): past NAV_LOAD_MAX within
// NAV_LOAD_WINDOW each waits NAV_LOAD_FAILSAFE, and that slow state sticks until
// NAV_LOAD_QUIET passes with none. Two pages whose navigates fail over the socket
// but mount fresh, each navigating to the other on connect, would otherwise
// reconnect to each other as fast as the server answers.
const NAV_LOAD_WINDOW = 300000;
const NAV_LOAD_MAX = 10;
const NAV_LOAD_FAILSAFE = 30000;
const NAV_LOAD_QUIET = 30000;

// Fingerprint-cache bound (mirrors FP_CACHE_MAX in assets/js/arizona-core.js).
// A fingerprint hashes a template's statics, so every deploy mints a new key and
// orphans the old one: unbounded, a long-lived client accumulates one generation
// per deploy. Evicting is never wrong -- the cache is content-addressed, so the
// server re-sends the statics for any key the client did not announce, and a miss
// costs bytes only -- but it is only SAFE between connections: once a socket has
// announced a key the server stops shipping that template's statics, so dropping
// it mid-connection would leave a payload the client cannot resolve. The prune
// therefore runs at announce time; the map is free to grow within a session.
const FP_CACHE_MAX = 1000;

// Reconnect backoff: step delays (ms) capped at 10s, with ±20% jitter (mirrors
// assets/js/arizona-core.js).
function backoff(attempt) {
    const delays = [1000, 2000, 5000, 10000];
    const base = attempt < delays.length ? delays[attempt] : 10000;
    return Math.round(base * (0.8 + Math.random() * 0.4));
}

export class NativeClient {
    constructor(baseUrl, path) {
        // baseUrl like http://localhost:4041 -> ws://localhost:4041/ws
        this.wsUrl = `${baseUrl.replace(/^http/, 'ws')}/ws?_az_reconnect=1`;
        // The page on screen, the path and query as a navigate asked for them (as
        // written, the way the web client keeps `_shownPath`/`_shownQs`): what the
        // reconnect dials re-encodes the query, `q=a%20b` as `q=a+b`. The launch
        // path dials the way every later one does: the route in `_az_path`, the
        // query as plain params.
        const [launchPath, launchQs = ''] = path.split('?');
        this._dialPage(launchPath, launchQs);
        // fingerprint -> { s, t }, in least-recently-used FIRST order: a Map
        // iterates by insertion order, and `_statics` re-inserts on every hit, so
        // the announce-time prune just drops from the front (see FP_CACHE_MAX).
        this.fpCache = new Map();
        // viewId -> (az -> raw node). Per-view so two instances of the same
        // stateful child (which share a fingerprint's az values) don't collide.
        this.views = new Map();
        this.root = null; // raw root node
        // `ondisconnect({code, requestId})`, if set: the socket closed (not by
        // `close()`); `requestId` is the closed socket's upgrade request ID -- a
        // crash's (4500/4501) or a refusal's (4502) close reason, else the ID its
        // connect frame named (`i`), null when none arrived -- the ID every log line
        // of the session names, as the web client's `arizona:disconnected` gives it.
        this.ondisconnect = null;
        this._requestId = null;
        this.viewId = null;
        this._waiters = [];
        this._closing = false;
        this._reconnectAttempt = 0;
        this._reconnectTimer = null;
        this._heartbeatTimer = null;
        this._heartbeatPending = false;
        this._mountedAt = null; // when the open socket's view last mounted
        // Frames awaiting their reply, by the ref they carried. Replies keep frame
        // order, but each one names its ref, so a frame without "r" (a push, the
        // reply to an untagged frame) can never be mistaken for one.
        this._nextRef = 1;
        this._replies = new Map();
        // Reconnect to the page on screen (mirrors the web client). The reconnect
        // re-mounts what `wsUrl` names, which moves only when a navigate's reply
        // arrives that put its page on screen. `_navOwed` holds the navigates sent
        // on the open socket by ref; `_pendingNav` is the one a down socket could
        // not carry -- issued while down, or owed a reply a close lost -- sent once
        // the reconnect's OP_REPLACE has put the page on screen back.
        this._live = false;
        this._mountProof = false;
        this._ended = false;
        // Connect attempts started so far, and whether the last one was scheduled at
        // the backoff's cap: a pending navigation records the count when pended, and
        // once an attempt started after it fails without opening, no socket is about
        // to carry it, so it connects fresh to its page -- one a close lost (`lost`)
        // only once an attempt at the cap fails, so a restart has time to come back.
        this._dials = 0;
        this._dialCapped = false;
        this._nextCapped = false;
        this._navOwed = new Map();
        this._pendingNav = null;
        // The reply ref of the last navigate sent (see isNavigation).
        this._lastNavRef = null;
        // While a server frame's effects run: what they send is no user input.
        this._inFrame = false;
        // A person acted on the view on screen since it mounted: the UI layer called
        // noteUserInput() from a real touch or key handler (tap() does). A bare app
        // navigate()/pushEvent() is no person. Set to the issuing navigate's own
        // `acted` when its reply mounts the view, cleared at any other mount. A
        // navigate issued with no input since (one a view makes on connect) is what
        // a loop is made of; one answering a person's input is theirs.
        this._userActed = false;
        // While the effects of the reply to a navigate issued with no input run.
        this._answeringNav = false;
        // The fresh connection of a bounded full navigate is waiting its delay: the
        // client has no open socket for up to NAV_LOAD_FAILSAFE meanwhile.
        this._delayedReopen = false;
        // The fresh connections answering navigates issued with no input (`{t, slow}`).
        this._navLoads = [];
    }

    connect() {
        return new Promise((resolve, reject) => {
            this._resolveConnect = resolve;
            this._rejectConnect = reject;
            this._open();
        });
    }

    // Open (or reopen) the socket -- reused for the initial connect and each
    // reconnect. The reconnect path re-mounts via _az_reconnect=1 and re-applies
    // the OP_REPLACE the server sends.
    _open() {
        this._mountedAt = null;
        this._ended = false;
        this._dials++;
        this._dialCapped = this._nextCapped;
        this.ws = new WebSocket(this.wsUrl);
        this._requestId = null;
        this.ws.onopen = () => {
            this._live = true;
            this._mountProof = true;
            this.ws.send(JSON.stringify(['cached_fps', this._cachedFps()]));
            this._startHeartbeat();
        };
        this.ws.onerror = (e) => {
            // Reject only the initial connect; once rendered, drops are handled
            // by onclose -> reconnect.
            if (!this.root) this._rejectConnect(new Error(`ws error: ${e.message || e}`));
        };
        this.ws.onmessage = (e) => {
            this._heartbeatPending = false; // any frame proves the socket is live
            if (e.data === SYS_PONG) return; // pong
            // A frame that will not parse is the same class of problem as an op
            // that will not apply: it is the server's output, not the user's, and
            // dropping it must cost one frame rather than the client.
            let msg;
            try {
                msg = JSON.parse(e.data);
            } catch (err) {
                console.warn('[arizona] unparseable frame; skipping', err);
                return;
            }
            if (typeof msg.i === 'string' && msg.i !== '') this._requestId = msg.i;
            // An OP_REPLACE is a mount: the reconnect's first render, or a
            // navigate's new view.
            const mounted = msg.o?.some((op) => op[0] === OP_REPLACE) ?? false;
            const nav = msg.r === undefined ? undefined : this._navOwed.get(msg.r);
            if (mounted) {
                this._mountedAt = Date.now();
                // A navigate reply's mount keeps its navigate's input.
                this._userActed = nav?.acted === true;
            }
            // A navigate's reply that put its page on screen moves the reconnect
            // there; one that navigates again moves nothing.
            const effects =
                nav && msg.r !== this._lastNavRef ? msg.e?.filter((c) => !isNavigation(c)) : msg.e;
            if (nav) {
                this._navOwed.delete(msg.r);
                if (!navigates(msg.e, pageUrl(nav.path, nav.qs))) this._dialPage(nav.path, nav.qs);
            }
            if (msg.o) this._applyOps(msg.o);
            // After the ops, so an awaited frame resolves on the state its reply
            // produced; before the effects, so a full navigate among them (which
            // replaces this socket, failing what it still owes) cannot fail the
            // very frame this one answers.
            if (msg.r !== undefined) this._settleReply(msg.r);
            // Handler-returned effects (the "e" array): dispatch the portable
            // ones, skip web-only effects (set_title, dispatch_event, ...).
            // Isolated per effect, like the ops.
            this._inFrame = true;
            this._answeringNav = nav !== undefined && !nav.acted;
            try {
                if (effects) for (const cmd of effects) this._runEffectSafe(cmd);
            } finally {
                this._inFrame = false;
                this._answeringNav = false;
            }
            if (this.root) this._resolveConnect(this); // first frame applied (no-op after)
            // The socket's first mount put the page on screen back: send the
            // navigation it could not carry.
            if (mounted && this._mountProof) {
                this._mountProof = false;
                this._replayPendingNav();
            }
            this._flushWaiters();
        };
        this.ws.onclose = (e) => {
            this._stopHeartbeat();
            // An attempt that never opened.
            const failedAttempt = !this._live;
            this._live = false;
            this._mountProof = false;
            // A close loses every reply still owed, whatever happens next. The last
            // navigate owed one becomes the pending one, whatever the close: the
            // server answers a navigate it could not complete with a full navigate,
            // so one still owed is not one it failed (one whose reply this client
            // lost may run again: a navigation must be idempotent).
            const last = [...this._navOwed.values()].pop();
            this._navOwed.clear();
            if (last) this._pendingNav = { ...last, dials: this._dials, lost: true };
            this._failReplies(new Error(`socket closed (${e.code}) before the reply`));
            if (!this._closing && typeof this.ondisconnect === 'function') {
                const named = e.code === 4500 || e.code === 4501 || e.code === 4502;
                // A throwing callback must not skip the reconnect below.
                try {
                    this.ondisconnect({
                        code: e.code,
                        requestId: named && e.reason ? e.reason : this._requestId,
                    });
                } catch (err) {
                    console.error('ondisconnect threw', err);
                }
            }
            if (this._closing) {
                this._pendingNav = null;
                return;
            }
            // No reconnect follows a deliberate end (1000): a pending navigation
            // connects fresh to its page, as the browser loads it.
            if (e.code === 1000 && this._pendingNav) {
                const { path, qs } = this._pendingNav;
                this._pendingNav = null;
                this.reload(qs ? `${path}?${qs}` : path);
                return;
            }
            // No reconnect on an intentional close (1000) or a never-connected
            // initial failure; any other drop reconnects with backoff. After a
            // deliberate end a navigate connects fresh to its page (see navigate).
            if (e.code === 1000) this._ended = true;
            if (e.code === 1000 || !this.root) return;
            const pending = this._pendingNav;
            if (
                failedAttempt &&
                pending &&
                this._dials > pending.dials &&
                (!pending.lost || this._dialCapped)
            ) {
                this.reload(pending.qs ? `${pending.path}?${pending.qs}` : pending.path);
                return;
            }
            // Reset the backoff only after a working session: one that mounted,
            // did not fail to mount, and did not crash right after its last mount.
            if (
                this._mountedAt !== null &&
                e.code !== WS_CLOSE_MOUNT_FAILED &&
                (e.code !== WS_CLOSE_CRASH || Date.now() - this._mountedAt >= CRASH_STABLE_MS)
            ) {
                this._reconnectAttempt = 0;
            }
            this._nextCapped = this._reconnectAttempt >= BACKOFF_CAP_ATTEMPT;
            this._reconnectTimer = setTimeout(
                () => this._open(),
                backoff(this._reconnectAttempt++),
            );
        };
    }

    // Ping every 30s; if the previous ping's pong never arrived, the socket is
    // silently dead -- close it so onclose triggers the reconnect path.
    _startHeartbeat() {
        this._heartbeatPending = false;
        this._heartbeatTimer = setInterval(() => {
            if (this._heartbeatPending) {
                this.ws.close();
                return;
            }
            this._heartbeatPending = true;
            this.ws.send(SYS_PING);
        }, HEARTBEAT_MS);
    }

    _stopHeartbeat() {
        if (this._heartbeatTimer) clearInterval(this._heartbeatTimer);
        this._heartbeatTimer = null;
        this._heartbeatPending = false;
    }

    close() {
        this._closing = true;
        this._stopHeartbeat();
        if (this._reconnectTimer) clearTimeout(this._reconnectTimer);
        this._delayedReopen = false;
        if (this.ws) this.ws.close(1000);
    }

    // The user-visible widget tree: the raw tree with every #slot spliced away,
    // each node stamped with its enclosing view id so a tap routes to the owning
    // view (the root, or a stateful child).
    tree() {
        const t = flatten(structuredClone(this.root));
        stampViews(t, this.viewId);
        return t;
    }

    // Resolve when `predicate(tree)` holds (checked after each applied frame).
    waitFor(predicate, timeoutMs = 2000) {
        return new Promise((resolve, reject) => {
            const check = () => predicate(this.tree());
            if (check()) return resolve(this.tree());
            const timer = setTimeout(() => reject(new Error('waitFor timeout')), timeoutMs);
            this._waiters.push(() => {
                if (check()) {
                    clearTimeout(timer);
                    resolve(this.tree());
                    return true;
                }
                return false;
            });
        });
    }

    // Send an event frame [ViewId, Event, Payload], as the browser's pushEvent
    // does. ViewId defaults to the root view; a tap routes to the tapped node's
    // enclosing view (so events reach a stateful child, not just the root).
    pushEvent(event, payload = {}, viewId = this.viewId) {
        this.ws.send(JSON.stringify([viewId, event, payload]));
    }

    // A person acted: the UI layer calls this from a real touch or key handler
    // (tap() does), as the web client listens for trusted pointer and key events.
    noteUserInput() {
        this._userActed = true;
    }

    // pushEvent, resolved once the server has handled the event: the frame
    // carries a reply ref, which the server answers with exactly one frame even
    // when the event changes nothing (and so would otherwise get no reply), or
    // when it could not read the frame (answered alone, the frame dropped). The
    // pushes queued ahead of the reply arrive just before it, in a frame of their
    // own with no ref. A ref that never comes back means the frame was lost: the
    // promise rejects on the timeout, or on a close.
    pushEventAwait(event, payload = {}, viewId = this.viewId, timeoutMs = 2000) {
        return this._sendAwait([viewId, event, payload], event, timeoutMs);
    }

    // navigate, resolved once the server has answered it: with the new view's
    // OP_REPLACE, a redirect, or a full navigate (whose reload then replaces the
    // socket).
    navigateAwait(path, timeoutMs = 2000) {
        const [p, qs = ''] = path.split('?');
        return this._sendAwait(
            ['navigate', { path: p, qs }],
            `navigate ${path}`,
            timeoutMs,
            (ref) => this._sentNav(ref, p, qs, this._userActed),
        );
    }

    // Send `frame` with a fresh reply ref appended and wait for the frame that
    // carries it back. `sent(ref)` runs once the frame is actually on the socket.
    _sendAwait(frame, label, timeoutMs, sent = (_ref) => {}) {
        const ref = this._nextRef++;
        return new Promise((resolve, reject) => {
            const timer = setTimeout(() => {
                this._replies.delete(ref);
                reject(new Error(`no reply to ${label} (ref ${ref})`));
            }, timeoutMs);
            this._replies.set(ref, { resolve, reject, timer });
            try {
                this.ws.send(JSON.stringify([...frame, ref]));
                sent(ref);
            } catch (err) {
                // Not sent (the socket is still connecting, or already gone), so
                // no reply is coming: fail now rather than at the timeout.
                clearTimeout(timer);
                this._replies.delete(ref);
                reject(err);
            }
        });
    }

    _settleReply(ref) {
        const pending = this._replies.get(ref);
        if (!pending) return;
        this._replies.delete(ref);
        clearTimeout(pending.timer);
        pending.resolve(this.tree());
    }

    _failReplies(err) {
        for (const { reject, timer } of this._replies.values()) {
            clearTimeout(timer);
            reject(err);
        }
        this._replies.clear();
    }

    // SPA navigate: transition to a new view on the same socket (the server's
    // handle_navigate re-mounts and replies with OP_REPLACE). Mirrors the browser
    // sending ['navigate', {path, qs}, ref]. While the socket is down it is not
    // sent: it becomes the pending navigation (the last one wins), sent once the
    // reconnect has put the page on screen back -- once a page has mounted and no
    // deliberate end (1000) stopped the reconnects: otherwise nothing proves a
    // socket will open again, so it connects fresh to its page, as the browser
    // loads it. After close() nothing runs.
    navigate(path) {
        // A person navigating does not wait out a bounded fresh connection, nor land
        // on the page it was for: it connects fresh to their page at once.
        if (!this._inFrame && this._userActed && this._delayedReopen) {
            this.reload(path);
            return;
        }
        this._navigate(path, this._userActed);
    }

    // `acted`: the view had user input when it was issued (see `_userActed`).
    _navigate(path, acted) {
        const [p, qs = ''] = path.split('?');
        if (this._closing) return;
        if (!this._live && (!this.root || this._ended)) {
            this.reload(path);
            return;
        }
        if (!this._live) {
            // One to the page on screen leaves nothing to carry: drop the pending one.
            this._pendingNav =
                this._shownUrl() === pageUrl(p, qs)
                    ? null
                    : { path: p, qs, dials: this._dials, lost: false, acted };
            return;
        }
        const ref = this._nextRef++;
        this.ws.send(JSON.stringify(['navigate', { path: p, qs }, ref]));
        this._sentNav(ref, p, qs, acted);
    }

    // A navigate went out on the open socket: it is owed a reply, and it
    // supersedes the pending one.
    _sentNav(ref, path, qs, acted) {
        this._lastNavRef = ref;
        this._pendingNav = null;
        this._navOwed.set(ref, { path, qs, acted });
    }

    // Send the pending navigation, unless it names the page on screen -- the one
    // the reconnect just mounted.
    _replayPendingNav() {
        const pending = this._pendingNav;
        this._pendingNav = null;
        if (!pending) return;
        if (this._shownUrl() === pageUrl(pending.path, pending.qs)) return;
        this._navigate(pending.qs ? `${pending.path}?${pending.qs}` : pending.path, pending.acted);
    }

    // Record a fresh connection answering a navigate issued with no input, and return
    // how long it must wait: 0 within the bound, NAV_LOAD_FAILSAFE past it.
    _navLoadDelay() {
        const now = Date.now();
        const recent = this._navLoads.filter((e) => now - e.t < NAV_LOAD_WINDOW);
        const last = recent.reduce((a, e) => (a === null || e.t > a.t ? e : a), null);
        const slow =
            recent.length >= NAV_LOAD_MAX || (last?.slow === true && now - last.t < NAV_LOAD_QUIET);
        const delay = slow ? NAV_LOAD_FAILSAFE : 0;
        this._navLoads = [...recent, { t: now + delay, slow }];
        return delay;
    }

    // The page on screen, as a URL fragments resolve against.
    _shownUrl() {
        return pageUrl(this._shownPath, this._shownQs);
    }

    // Point the reconnect at the page on screen: the route in `_az_path`, the
    // query as plain params beside the framework ones (the way the browser
    // connect carries them).
    _dialPage(path, qs) {
        this._shownPath = path;
        this._shownQs = qs;
        const u = new URL(this.wsUrl);
        u.searchParams.set('_az_path', path);
        for (const key of [...u.searchParams.keys()]) {
            if (!key.startsWith('_az_')) u.searchParams.delete(key);
        }
        for (const [k, v] of new URLSearchParams(qs)) u.searchParams.append(k, v);
        this.wsUrl = u.toString();
    }

    // A `full` navigate: the server cannot serve `path` on this socket (a
    // middleware halt, different layouts, no live route). Sending the navigate
    // back would loop, so do what a browser's full page load does: drop this
    // socket and connect fresh to the path, running its upgrade middlewares and
    // mount anew. A refused upgrade then takes the normal backoff.
    reload(path) {
        // Path and query, the way the browser connect carries them: the route in
        // `_az_path`, the query as plain params beside the framework ones.
        const [p, qs = ''] = path.split('?');
        this._dialPage(p, qs);
        // The old socket's handlers are detached below, so its close would fail
        // nothing: what it still owes is lost with it, now.
        this._failReplies(new Error(`socket replaced by a full navigate to ${path}`));
        const old = this.ws;
        old.onmessage = null;
        old.onclose = null;
        old.onerror = null;
        this._stopHeartbeat();
        // A fresh page: nothing the old one owed or held back carries over.
        this._live = false;
        this._mountProof = false;
        this._navOwed.clear();
        this._pendingNav = null;
        old.close(1000);
        // One answering a navigate issued with no input is bounded (`_navLoadDelay`).
        const delay = this._answeringNav ? this._navLoadDelay() : 0;
        if (this._reconnectTimer) clearTimeout(this._reconnectTimer);
        this._reconnectTimer = null;
        this._delayedReopen = delay > 0;
        if (delay === 0) this._open();
        else
            this._reconnectTimer = setTimeout(() => {
                this._delayedReopen = false;
                this._open();
            }, delay);
    }

    // Interpret a node's tap command prop (an arizona_effect command array) and
    // fire it, like the browser delegating an az-click. Strict: an unexpected
    // command throws. A prop that is not an array (a disabled command reads
    // `false`, or none at all) fires nothing.
    tap(node, prop = 'on_tap') {
        if (!Array.isArray(node[prop])) return;
        // A tap is a person's touch.
        this.noteUserInput();
        for (const cmd of commands(node[prop])) this._runEffect(cmd, true, node.__view);
    }

    // Run one effect command (from a tap prop or the server's "e" array). `strict`
    // throws on an unsupported command (taps); non-strict skips it (web-only
    // effects in the "e" stream don't apply to native). `view` (a tap's enclosing
    // view id) routes the event; the server's "e" effects pass none -> root.
    _runEffect(cmd, strict, view) {
        const arg = (i) => {
            if (typeof cmd[i] !== 'string')
                throw new Error(`malformed command: ${JSON.stringify(cmd)}`);
            return cmd[i];
        };
        if (Array.isArray(cmd) && cmd[0] === EFFECT_PUSH_EVENT)
            this.pushEvent(arg(1), cmd[2] ?? {}, view);
        else if (Array.isArray(cmd) && cmd[0] === EFFECT_NAVIGATE) {
            // A fragment of the page on screen has nothing to ask the server.
            if (cmd[2]?.full !== true && fragmentOf(arg(1), this._shownUrl())) return;
            cmd[2]?.full === true ? this.reload(arg(1)) : this.navigate(arg(1));
        } else if (strict) throw new Error(`unsupported command: ${JSON.stringify(cmd)}`);
    }

    // The server's "e" entries are wire input arriving asynchronously, so one
    // malformed command must cost that command, not the client. A tap keeps the
    // strict, throwing path: it is a synchronous call on the caller's stack and
    // the throw is the development signal that a template built a bad command.
    _runEffectSafe(cmd) {
        try {
            this._runEffect(cmd, false, undefined);
        } catch (err) {
            // Static format string: the payload goes in an ARGUMENT, never in the
            // format position. Interpolated there, a `%s` in wire data consumes the
            // `err` that follows and drops it from the log -- the one thing this
            // line exists to show.
            console.warn('[arizona] effect %s failed; skipping', JSON.stringify(cmd), err);
        }
    }

    _flushWaiters() {
        this._waiters = this._waiters.filter((w) => !w());
    }

    _applyOps(ops) {
        // Top-level ops address nodes as "ViewId:az" via the per-view registry;
        // OP_REMOVE_NODE searches within the whole tree to splice the node out.
        for (const op of ops) this._dispatch(op, this._viewScope(), this.root);
    }

    // How one batch addresses and re-indexes nodes. A scope is
    // `{resolve, unindexSubtree, unindexChildren, reindex}`: `resolve` maps an op
    // target to a node, and the rest keep the registry in step with the tree --
    // every op that adds or destroys nodes has to say so, or the registry drifts
    // from the tree in one direction or the other (unaddressable new nodes, or
    // entries pinning detached ones). Three scopes exist -- this one (top-level
    // "ViewId:az" over the per-view registry), the per-item one in `_applyInner`,
    // and the child-view one in `_applyChildViewOps`.
    //
    // `viewId` names the registry a rebuilt subtree belongs to; nodes carry it as
    // `__view` (stamped by indexByViews), so a nested `az_view` payload lands
    // under its OWN id and its ops resolve.
    _viewScope() {
        return {
            resolve: (target) => this._resolve(target),
            unindexSubtree: (node) => unindexByViews(node, this.views),
            unindexChildren: (node) => {
                for (const c of node.children ?? []) unindexByViews(c, this.views);
            },
            reindex: (parent, child) =>
                indexByViews(child, enclosingView(child, parent.__view), this.views),
        };
    }

    // Apply one op, resolving its target node via `scope.resolve`. Top-level ops
    // pass "ViewId:az"; an OP_ITEM_PATCH's inner ops pass a bare az resolved
    // within the patched item (mirrors the browser worker's applyItemOps).
    // `scopeRoot` bounds OP_REMOVE_NODE's parent search (the whole tree, or one
    // patched item).
    //
    // Isolate each op: an unexpected wire shape (or a target this client cannot
    // resolve) must degrade one slot, not take the whole client down. Mirrors the
    // browser client's per-op try/catch in applyOps.
    _dispatch(op, scope, scopeRoot) {
        try {
            this._dispatchOne(op, scope, scopeRoot);
        } catch (err) {
            console.warn('[arizona] op %s failed; skipping', op?.[0], err);
        }
    }

    _dispatchOne(op, scope, scopeRoot) {
        // A child view's ops ride in a `[ChildViewId, ChildOps]` wrapper that
        // `flatten_ops/2` unwraps only at TOP level -- so a ?stateful child inside
        // a stream item ships the wrapper as an OP_ITEM_PATCH INNER op, where the
        // first element is a view id string rather than an op code.
        if (typeof op[0] === 'string') {
            this._applyChildViewOps(op[0], op[1], scopeRoot);
            return;
        }
        if (op[0] === OP_REPLACE) {
            this.root = JSON.parse(this._interleave(op[2]));
            // The live view id is the rendered root's `id` (== the server's
            // socket.view_id, what it prefixes pushed ops with), NOT op[1] --
            // after a navigate op[1] is the OLD id (the replace target). Mirrors
            // the browser reading the new root's az-view id from the DOM.
            this.viewId = this.root.id;
            this.views = new Map();
            indexByViews(this.root, this.viewId, this.views);
            return;
        }
        const target = op[1];
        const node = scope.resolve(target);
        if (!node) {
            // Loud like the browser client's missing-target warn: a silently
            // dropped op reads as "nothing happened" and costs a debugging trip.
            console.warn(`[arizona] op ${op[0]} target "${target}" not found; skipping`);
            return;
        }
        switch (op[0]) {
            case OP_TEXT: {
                // OP_TEXT's value is usually a scalar, but a dynamic that is a
                // nested template (e.g. a conditional subtree) ships a {f,s,d}
                // payload, and a container full render (a plain-list or stream
                // `?each`) re-renders the node's content wholesale. Either way
                // the node's children are REPLACED, so the registry has to
                // follow: drop the destroyed subtree's entries and index the new
                // one, or every az the payload introduced -- a nested child
                // view's id included -- is unaddressable and the next op
                // targeting it has nothing to hit.
                scope.unindexChildren(node);
                const child = this._decode(op[2]);
                node.children = [child];
                scope.reindex(node, child);
                break;
            }
            case OP_REMOVE_NODE:
                // A dynamic returned the `remove` sentinel: drop the node from its
                // parent (the browser does el.remove()). One-way -- bringing it back
                // needs a parent re-render, not an op on the removed az.
                //
                // Unindex only on a successful splice: the registry must not lose a
                // node that is still in the tree.
                if (removeFromParent(scopeRoot, node)) scope.unindexSubtree(node);
                break;
            case OP_SET_ATTR:
                node[op[2]] = op[3];
                break;
            case OP_REM_ATTR:
                delete node[op[2]];
                break;
            case OP_INSERT: {
                const items = itemList(node);
                const pos = op[3];
                const item = this._decode(op[4]);
                // Any out-of-range position appends (the server's tail insert is
                // -1). Spelled as a range test, not `=== -1`, so the three clients
                // agree on a value none of them should ever see -- a raw negative
                // index means "count from the end" to splice, an exception to
                // Kotlin's List.add, and a TRAP to Swift's Array.insert.
                if (pos < 0 || pos >= items.length) items.push(item);
                else items.splice(pos, 0, item);
                // Index the new item, like OP_REPLACE already indexes the items it
                // renders: a ?stateful child inside a stream item owns its own view
                // id, and that view's ops arrive addressed to it.
                scope.reindex(node, item);
                break;
            }
            case OP_REMOVE: {
                const items = itemList(node);
                const i = items.findIndex((it) => it.az_key === op[2]);
                if (i !== -1) {
                    // Drop the item's entries: since OP_INSERT indexes what it
                    // grafts in, not unindexing here would grow the registry -- and
                    // pin the detached subtree -- once per insert/remove cycle for
                    // the life of the connection.
                    scope.unindexSubtree(items[i]);
                    items.splice(i, 1);
                }
                break;
            }
            case OP_MOVE: {
                const items = itemList(node);
                const i = items.findIndex((it) => it.az_key === op[2]);
                if (i === -1) break;
                const [item] = items.splice(i, 1);
                const afterKey = op[3];
                if (afterKey === null) {
                    items.unshift(item);
                } else {
                    const r = items.findIndex((it) => it.az_key === afterKey);
                    if (r === -1) items.push(item);
                    else items.splice(r + 1, 0, item);
                }
                break;
            }
            case OP_ITEM_PATCH: {
                const items = itemList(node);
                const item = items.find((it) => it.az_key === op[2]);
                if (item) this._applyInner(item, op[3]);
                break;
            }
            default:
                console.warn(`[arizona] unhandled op code ${op[0]}; skipping`);
        }
    }

    // Resolve a top-level op's "ViewId:az" target within that view's own
    // registry, so two instances of the same stateful child (sharing a
    // fingerprint's az values) don't collide. The id is the app's and may hold a
    // `:`; a JSON az never does (`arizona_json:content_slot_az/2` spells a further
    // slot `X` + `tN`), so the last one splits. Mirrors the browser scoping the az
    // lookup to getElementById(ViewId). Undefined when unknown -- the caller
    // warns and skips the op.
    _resolve(target) {
        const i = target.lastIndexOf(':');
        return this.views.get(target.slice(0, i))?.get(target.slice(i + 1));
    }

    // Apply an OP_ITEM_PATCH's inner ops, scoped to one keyed item: inner ops
    // carry bare az indices resolved within the item's own subtree.
    //
    // Addressing is item-local, but index MAINTENANCE is both: an inner op that
    // rebuilds a subtree can introduce a nested `az_view` -- a `?stateful` child
    // a conditional in the item template just switched on -- and that child's own
    // ops arrive as TOP-LEVEL "ChildViewId:az" targets. Keeping them out of the
    // per-view registry leaves the child unaddressable and its slot frozen.
    _applyInner(item, innerOps) {
        const reg = new Map();
        indexByAz(item, reg);
        const view = this._viewScope();
        const scope = {
            resolve: (az) => reg.get(az) || item,
            unindexSubtree: (node) => {
                unindexByAz(node, reg);
                view.unindexSubtree(node);
            },
            unindexChildren: (node) => {
                for (const c of node.children ?? []) unindexByAz(c, reg);
                view.unindexChildren(node);
            },
            reindex: (parent, child) => {
                indexByAz(child, reg);
                view.reindex(parent, child);
            },
        };
        for (const op of innerOps) this._dispatch(op, scope, item);
    }

    // Apply a child view's ops (the `[ChildViewId, ChildOps]` wrapper): their
    // targets are bare `az`s resolved inside that child's own registry, exactly
    // as the top-level flattened `ChildViewId:az` form resolves. `scopeRoot` stays
    // the enclosing item so OP_REMOVE_NODE's parent search still finds the node.
    _applyChildViewOps(viewId, childOps, scopeRoot) {
        const scope = {
            ...this._viewScope(),
            resolve: (az) => this.views.get(viewId)?.get(az),
        };
        for (const op of childOps) this._dispatch(op, scope, scopeRoot);
    }

    // Decode an op payload: a {t:0} each-list -> array, a {f,s,d} template ->
    // node, a scalar -> itself.
    _decode(payload) {
        return JSON.parse(this._encodeValue(payload));
    }

    // Stitch statics + dynamics into a JSON string (the browser's zipTemplate,
    // but JSON-encoding each value). Recurses into nested {f,s,d} payloads and
    // each {t:0} item-lists. Returns a JSON string to be parsed by the caller.
    _interleave(payload) {
        const s = this._statics(payload);
        let out = s[0];
        payload.d.forEach((v, i) => {
            out += this._encodeValue(v) + s[i + 1];
        });
        return out;
    }

    _statics(payload) {
        const f = payload.f;
        const entry = payload.s ? { s: payload.s, t: payload.t } : this.fpCache.get(f);
        if (!entry) throw new Error(`uncached fingerprint: ${f}`);
        // Re-insert so the Map's iteration order stays least-recently-used first.
        this.fpCache.delete(f);
        this.fpCache.set(f, entry);
        return entry.s;
    }

    // The fingerprints this client holds statics for, announced on every socket
    // open so the server can omit those statics from what it renders next (a
    // reconnect mounts a fresh live process with an empty sent set, so without the
    // announcement every reconnect re-ships every template's statics). Native
    // deliberately does NOT pass `_az_fps_follow`: the server keeps the immediate
    // resync, and this seeds the process for the frames after it.
    _cachedFps() {
        while (this.fpCache.size > FP_CACHE_MAX) {
            this.fpCache.delete(this.fpCache.keys().next().value);
        }
        return [...this.fpCache.keys()];
    }

    _encodeValue(v) {
        // An array is a value too (an effect command prop), encoded like a scalar.
        if (v !== null && typeof v === 'object' && !Array.isArray(v)) {
            if (v.t === 0) {
                // an ?each expansion -> a JSON array of items the parent splices
                const s = this._statics(v);
                const items = v.d.map((itemD) => this._interleaveWith(s, itemD));
                return `[${items.join(',')}]`;
            }
            // a nested {f,s,d} template
            return this._interleave(v);
        }
        return JSON.stringify(v); // a value: string -> quoted, number/array -> as-is
    }

    _interleaveWith(s, d) {
        let out = s[0];
        d.forEach((v, i) => {
            out += this._encodeValue(v) + s[i + 1];
        });
        return out;
    }
}

// Build an az -> node index over the raw tree (includes #slot nodes, which carry
// the az that OP_TEXT targets). Used for an OP_ITEM_PATCH's item-scoped lookups.
function indexByAz(node, reg) {
    if (node === null || typeof node !== 'object') return;
    if (Array.isArray(node)) {
        for (const c of node) indexByAz(c, reg);
        return;
    }
    if (node.az) reg.set(node.az, node);
    if (node.children) {
        for (const c of node.children) indexByAz(c, reg);
    }
}

// The inverse of indexByAz: drop `node`'s subtree from an item-scoped registry
// before the ops discard it. Identity-checked (see unindexByViews).
function unindexByAz(node, reg) {
    if (node === null || typeof node !== 'object') return;
    if (Array.isArray(node)) {
        for (const c of node) unindexByAz(c, reg);
        return;
    }
    if (node.az && reg.get(node.az) === node) reg.delete(node.az);
    if (node.children) {
        for (const c of node.children) unindexByAz(c, reg);
    }
}

// The view a node belongs to: a nested `az_view` child owns its subtree; anything
// else stays in the parent's view. The top-level (root) view is always the live
// process's id (the OP_REPLACE ViewId, what the server prefixes ops with) -- after
// a navigate that differs from the rendered root's `id` attr, so the root must use
// the passed process id, not its own `id`.
function enclosingView(node, parentView) {
    return node !== null && typeof node === 'object' && node.az_view === true && node.id
        ? node.id
        : parentView;
}

// Build per-view az -> node indices over the raw tree: each node is indexed under
// its enclosing view, so a "ViewId:az" target resolves within the right view even
// when sibling stateful-child instances share az values from a shared fingerprint.
// Each node is also STAMPED with that view (`__view`), which is what lets a later
// re-index of a rebuilt subtree know which registry it belongs to -- Android and
// iOS keep the same field on their Node.
function indexByViews(node, viewId, views) {
    if (node === null || typeof node !== 'object') return;
    if (Array.isArray(node)) {
        for (const c of node) indexByViews(c, viewId, views);
        return;
    }
    node.__view = viewId;
    if (node.az) {
        let reg = views.get(viewId);
        if (!reg) {
            reg = new Map();
            views.set(viewId, reg);
        }
        reg.set(node.az, node);
    }
    if (node.children)
        for (const c of node.children) indexByViews(c, enclosingView(c, viewId), views);
}

// The inverse: drop `node`'s subtree from the per-view registry before the ops
// discard it, so a rebuilt slot leaves no entry pointing at a detached node.
// Identity-checked -- stream items share az values (one fingerprint, many items),
// so a destroyed item must never delete an entry that now names a surviving one.
function unindexByViews(node, views) {
    if (node === null || typeof node !== 'object') return;
    if (Array.isArray(node)) {
        for (const c of node) unindexByViews(c, views);
        return;
    }
    const reg = views.get(node.__view);
    if (reg && node.az && reg.get(node.az) === node) {
        reg.delete(node.az);
        if (reg.size === 0) views.delete(node.__view);
    }
    if (node.children) for (const c of node.children) unindexByViews(c, views);
}

// A stream container (#slot) holds its keyed items as the single each-array
// among its children; the keyed-list ops (insert/remove/move/patch) address it.
function itemList(container) {
    const items = container.children.find(Array.isArray);
    if (!items) throw new Error(`container ${container.az} has no item list`);
    return items;
}

// Find `target` within `root`'s subtree (descending into child nodes and each-
// arrays) and splice it out of its parent's children. Used by OP_REMOVE_NODE.
function removeFromParent(root, target) {
    if (root === null || typeof root !== 'object' || !root.children) return false;
    const i = root.children.indexOf(target);
    if (i !== -1) {
        root.children.splice(i, 1);
        return true;
    }
    for (const c of root.children) {
        if (Array.isArray(c)) {
            if (c.indexOf(target) !== -1) {
                c.splice(c.indexOf(target), 1);
                return true;
            }
            if (c.some((e) => removeFromParent(e, target))) return true;
        } else if (removeFromParent(c, target)) {
            return true;
        }
    }
    return false;
}

// Splice every #slot's children into its parent, and flatten nested arrays
// (each expansions), producing the user-visible widget tree.
function flatten(node) {
    if (node === null || typeof node !== 'object' || !node.children) return node;
    node.children = node.children.flatMap(flattenChild);
    return node;
}

function flattenChild(child) {
    if (child !== null && typeof child === 'object' && child.type === '#slot') {
        return child.children.flatMap(flattenChild);
    }
    if (Array.isArray(child)) return child.flatMap(flattenChild);
    if (child !== null && typeof child === 'object' && child.children) return [flatten(child)];
    return [child];
}

// Stamp each node with its enclosing view id (see enclosingView): the root view
// is the live process id, a nested az_view child switches to its own id. Mirrors
// the browser resolving an event target via el.closest('[az-view]').id.
function stampViews(node, view) {
    if (node === null || typeof node !== 'object') return;
    node.__view = view;
    if (node.children)
        for (const child of node.children) stampViews(child, enclosingView(child, view));
}
