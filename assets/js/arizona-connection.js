import { applyChooser, applyChoosers, shownDefault, syncsProp } from './arizona-attrs.js';
import {
    applyEffects,
    executeJS,
    fetchInFlight,
    flushKeepAlive,
    formFields,
    heldNodes,
    JS_NAVIGATE,
    JS_PATCH,
    JS_TRANSITION,
    osHost,
    rehome,
    replayEvents,
    withAllControls,
} from './arizona-commands.js';
import { allDocs, closeAllPip, findViewRoot } from './arizona-docs.js';
import {
    bindDocumentEvents,
    noteAzAttrs,
    noteEmbeddedAttrs,
    proven,
    unbindDocuments,
    whenParsed,
} from './arizona-events.js';
import { destroyAllHooks, mountHooks, notifyUpdated } from './arizona-hooks.js';
import { setHost } from './arizona-host.js';
import { applyOps, isUnseen, OP, opsMatchTransition } from './arizona-ops.js';
import { _pendingScroll, applyScroll, setPendingScroll } from './arizona-scroll.js';
import {
    afterTransitions,
    parseTransitionAttr,
    runTransition,
    withTransitionAttr,
} from './arizona-transitions.js';
import {
    formControls,
    isForm,
    isFragmentOfPage,
    isSamePage,
    isWebUrl,
    LEAVE_TIMEOUT,
    loadPage,
    pageLeaving,
    pageLeft,
    pageLoading,
    pageStayed,
    pageUrl,
    reloadPage,
    reportCaught,
    warnOnce,
} from './arizona-util.js';

/** Worker protocol opcodes -- must match arizona-worker.js. */
const W_CONNECT = 0;

const W_SEND = 1;

const W_CLOSE = 2;

const W_ACK_REPLAY = 4;

const W_MOUNTED = 5;

/** WebSocket close codes used by Arizona (must match `arizona_socket.erl`). */
const WS_CLOSE_NORMAL = 1000;

/** The view crashed after it mounted, or the worker could not read a frame of it. */
const WS_CLOSE_CRASH = 4500;

/** The view failed to mount. */
const WS_CLOSE_MOUNT_FAILED = 4501;

/** The route refused the page a reconnect asked for. */
const WS_CLOSE_REFUSED = 4502;

/**
 * Crash recovery, by the close code.
 *
 * - WS_CLOSE_CRASH: the page is current, so the worker's backoff reconnect
 *   remounts the view in place -- no reload, which would throw away client-only
 *   state for nothing. The worker closes with it too, on a frame it could not read,
 *   and says so: a navigation a person issued is then loaded instead of sent again.
 * - WS_CLOSE_MOUNT_FAILED: the page itself may be stale (a deploy changed the
 *   route or the assets), so reload it -- after a random
 *   MOUNT_RELOAD_DELAY_MIN..MAX delay, so the tabs a bad deploy breaks don't all
 *   reload at once. The worker keeps reconnecting meanwhile, and a mount that
 *   succeeds first cancels the reload.
 *
 * Consecutive mount-failure reloads of one path are counted in sessionStorage,
 * under one key holding `{path, count}`: it survives the reload of this tab, which
 * is all the count needs, and is gone when the tab closes, so a path (which may
 * carry a secret, a reset token or an invite code) never outlives the tab. A
 * reload of a different path starts over; a successful mount removes the key.
 * Each tab counts on its own: its jittered delay already spreads the tabs out.
 * Past MOUNT_RELOAD_MAX the delay becomes MOUNT_RELOAD_FAILSAFE: a page that
 * cannot mount keeps retrying, slowly, and says why once per page load.
 */
const MOUNT_RELOAD_DELAY_MIN = 5000;

const MOUNT_RELOAD_DELAY_MAX = 10000;

const MOUNT_RELOAD_MAX = 10;

const MOUNT_RELOAD_FAILSAFE = 30000;

const MOUNT_RELOAD_KEY = 'arizona:mount-reloads';

/** @type {ReturnType<typeof setTimeout> | null} */
let _mountReloadTimer = null;

/** Whether this page load already logged entering the failsafe delay. */
let _mountReloadLogged = false;

/**
 * @param {string} path
 * @returns {number} this tab's consecutive mount-failure reloads of `path`; 0
 *   when the stored count is for another path, unreadable, or unavailable
 */
function mountReloadCount(path) {
    try {
        const stored = JSON.parse(sessionStorage.getItem(MOUNT_RELOAD_KEY) ?? 'null');
        return stored?.path === path && Number.isInteger(stored.count) ? stored.count : 0;
    } catch {
        return 0;
    }
}

/**
 * Schedule the reload for a mount failure, unless one is already pending.
 * @returns {number|null} the delay of the reload this call scheduled, or null
 *   when one was already pending
 */
function scheduleMountReload() {
    if (_mountReloadTimer !== null) return null;
    const count = mountReloadCount(location.pathname);
    let delay =
        MOUNT_RELOAD_DELAY_MIN +
        Math.floor(Math.random() * (MOUNT_RELOAD_DELAY_MAX - MOUNT_RELOAD_DELAY_MIN + 1));
    if (count >= MOUNT_RELOAD_MAX) {
        delay = MOUNT_RELOAD_FAILSAFE;
        if (!_mountReloadLogged) {
            _mountReloadLogged = true;
            console.error(
                `[arizona] the view failed to mount ${count} times in a row; ` +
                    `retrying every ${MOUNT_RELOAD_FAILSAFE / 1000} s.`,
            );
        }
    }
    _mountReloadTimer = setTimeout(() => {
        _mountReloadTimer = null;
        // Count the URL actually reloaded: the path may have changed meanwhile.
        const path = location.pathname;
        try {
            sessionStorage.setItem(
                MOUNT_RELOAD_KEY,
                JSON.stringify({ path, count: mountReloadCount(path) + 1 }),
            );
        } catch {
            /* sessionStorage unavailable -- reload anyway */
        }
        location.reload();
    }, delay);
    return delay;
}

function cancelMountReload() {
    if (_mountReloadTimer !== null) clearTimeout(_mountReloadTimer);
    _mountReloadTimer = null;
}

/**
 * The page loads that answer navigations issued with no user input since the page
 * mounted (`_userActed`) are bounded per tab: two pages whose navigations fail over
 * the socket but load over HTTP, each navigating to the other on connect, would load
 * each other forever. Each such load is recorded before it starts, in sessionStorage
 * (it survives the loads it bounds, and is gone with the tab), as `{t, slow}`: its
 * start time and whether it waited. Once NAV_LOAD_MAX of them fall within
 * NAV_LOAD_WINDOW, every further one waits NAV_LOAD_FAILSAFE first, and says why
 * once per page load; that slow state sticks until NAV_LOAD_QUIET passes with no
 * such load, so a loop slower than the window cannot drift out of it. A load
 * answering another such navigation while one waits takes its place and keeps its
 * deadline. Nothing clears the record: its entries expire. A load answering a
 * navigation issued after user input (a layout-crossing click, a wizard step whose
 * handler redirects) is never counted or delayed. The load of a refused page
 * (`loadRefused`) follows the same rule: a page HTTP serves, whose reconnect is
 * refused each time, would load forever.
 */
const NAV_LOAD_KEY = 'arizona:nav-loads';

const NAV_LOAD_WINDOW = 300000;

const NAV_LOAD_MAX = 10;

const NAV_LOAD_FAILSAFE = 30000;

const NAV_LOAD_QUIET = 30000;

/** Whether this page load already logged entering the failsafe delay. */
let _navLoadLogged = false;

/** @type {ReturnType<typeof setTimeout> | null} */
let _navLoadTimer = null;

/** The effects being applied answer a navigation issued with no user input. */
let _answeringNav = false;

/**
 * The navigation of this page whose reply is being applied: the page its frame asked
 * for, `null` outside such a reply.
 * @type {{path: string, qs: string} | null}
 */
let _answeringOwn = null;

/**
 * Record a load that answers a navigation issued with no input, and return how long
 * it must wait: 0 within the bound, NAV_LOAD_FAILSAFE past it.
 * @returns {number}
 */
function navLoadDelay() {
    const now = Date.now();
    /** @type {Array<{t: number, slow: boolean}>} */
    let recent = [];
    try {
        const stored = JSON.parse(sessionStorage.getItem(NAV_LOAD_KEY) ?? '[]');
        if (Array.isArray(stored)) {
            recent = stored.filter((e) => Number.isFinite(e?.t) && now - e.t < NAV_LOAD_WINDOW);
        }
    } catch {
        /* sessionStorage unavailable or the value corrupt -- an empty record */
    }
    const last = recent.reduce(
        (/** @type {{t: number, slow: boolean}|null} */ a, e) => (a === null || e.t > a.t ? e : a),
        null,
    );
    const slow =
        recent.length >= NAV_LOAD_MAX ||
        (last !== null && last.slow === true && now - last.t < NAV_LOAD_QUIET);
    const delay = slow ? NAV_LOAD_FAILSAFE : 0;
    try {
        // Stamped with when the load starts, so a delayed one counts from then.
        sessionStorage.setItem(NAV_LOAD_KEY, JSON.stringify([...recent, { t: now + delay, slow }]));
    } catch {
        /* sessionStorage unavailable -- unbounded, as without a record */
    }
    if (slow && !_navLoadLogged) {
        _navLoadLogged = true;
        console.error(
            `[arizona] ${recent.length} page loads nobody asked for within ` +
                `${NAV_LOAD_WINDOW / 60000} min (navigations answered with a load, refused ` +
                `reconnects); loading every ${NAV_LOAD_FAILSAFE / 1000} s until they stop.`,
        );
    }
    return delay;
}

/**
 * The load waiting out the failsafe, run when its timer fires: the latest one the
 * server answered its navigations with while it waited.
 * @type {(() => void) | null}
 */
let _navLoadNext = null;

/** The load waiting out the failsafe is a refused page's (`loadRefused`). */
let _navLoadRefused = false;

function cancelNavLoad() {
    if (_navLoadTimer !== null) clearTimeout(_navLoadTimer);
    _navLoadTimer = null;
    _navLoadNext = null;
    _navLoadRefused = false;
}

/**
 * The load of the refused page started and nothing has mounted since: the user may have
 * cancelled it at a `beforeunload` prompt, which nothing reports, so a further refusal
 * of the page does not prompt again.
 */
let _refusedLoad = false;

/**
 * When a fetch in flight first held back the load of a refused page (`fetchHolds`).
 * @type {number|null}
 */
let _heldAt = null;

/**
 * Whether the load of a refused page waits for a fetch in flight or queued, which it
 * would cancel. The next refusal asks again: the worker keeps retrying, and a fetch that
 * signed the user in makes that attempt succeed. For no longer than the browser's own
 * leaving counts, since a hung request, or one its own answer sends again, may never end.
 */
function fetchHolds() {
    if (!fetchInFlight()) {
        _heldAt = null;
        return false;
    }
    _heldAt ??= Date.now();
    return Date.now() - _heldAt < LEAVE_TIMEOUT;
}

/** The page is allowed again, or gone: the next refusal is a new one. */
function forgetRefusal() {
    _refusedLoad = false;
    _heldAt = null;
}

/**
 * The server refused the page on screen (4502: its login ended, say). Nothing brings
 * it back but the user, so load it: the refusal's own answer shows. A pending
 * navigation loads its page instead, at once, as the link it was would. The browser
 * leaving the page goes first (`pageLeaving`): a load of ours, or one of its own, whose
 * answer may be a form POST's. So does a fetch in flight (`fetchHolds`).
 * @returns {number|null} the delay of the load this call scheduled, 0 for one that starts
 *   once the running code, which announces it, has returned; null for none
 */
function loadRefused() {
    // Reported by a worker torn down since.
    if (_worker === null) return null;
    // Not asked for by this client (the page's own query may hold `_az_refusal`): HTTP
    // has just served the page, so loading it could go on forever.
    if (!_hadMount) return null;
    if (_refusedLoad && _pendingNav === null) return null;
    if (pageLeaving()) return null;
    // A navigation's load waits out the failsafe: it leaves this page anyway.
    if (_navLoadTimer !== null && !_navLoadRefused) return null;
    if (_pendingNav === null && fetchHolds()) return null;
    // A person on the page, or leaving it, is no loop (see NAV_LOAD_KEY).
    const bounded = _pendingNav === null && !_userActed;
    // Refused again while its load waits out the failsafe: the same load.
    if (bounded && _navLoadTimer !== null) return null;
    const delay = bounded ? navLoadDelay() : 0;
    const worker = _worker;
    const own = _pendingNav === null;
    if (delay === 0) {
        queueMicrotask(() => {
            // A listener of the announcement called disconnect().
            if (_worker !== worker) return;
            // One that navigated instead took this load's place: still asked for once,
            // or it would be told, and navigate, again after each load the user cancels.
            if (own) _refusedLoad = true;
            leaveRefused();
        });
        return 0;
    }
    _navLoadRefused = true;
    _navLoadNext = () => {
        // It gives way as its turn comes too: the next refusal asks again.
        if (!pageLeaving() && (_pendingNav !== null || !fetchHolds())) leaveRefused();
    };
    startNavLoadTimer(delay);
    return delay;
}

/** Load the page a pending navigation asked for, else the one refused. */
function leaveRefused() {
    if (_pendingNav !== null) {
        // It may be a download, so the page refused can still need its own load.
        loadPendingNav();
        return;
    }
    _refusedLoad = true;
    // The page refused, not the address bar's: that may name one whose load the user
    // cancelled.
    leavePage(_shownHref, true, true);
}

/** How long the load for another user waits for a fetch in flight, in ms. */
const FETCH_WAIT = 5000;

/** @type {ReturnType<typeof setInterval> | null} */
let _anotherLoad = null;

function cancelAnotherLoad() {
    if (_anotherLoad !== null) clearInterval(_anotherLoad);
    _anotherLoad = null;
}

/**
 * The page on screen is another user's, or nobody's any more. A resync rebuilds the view,
 * but not the layout, where the first one's name mostly stands: so the page is loaded
 * again. Unlike a refused page's load, no mount takes this one back: the resync always
 * follows, and until the load comes it leaves nothing in the view.
 *
 * It waits for a fetch in flight, which it would cancel, for FETCH_WAIT at most, and for
 * the bound of loads nobody asked for (NAV_LOAD_KEY). A page the browser is leaving is
 * left to it.
 */
function loadForAnother() {
    cancelAnotherLoad();
    const worker = _worker;
    const load = () => {
        // A listener of the event called disconnect().
        if (worker === null || _worker !== worker) return;
        if (_pendingNav !== null) loadPendingNav();
        else leavePage(_shownHref, true, true);
    };
    /** @type {number|null} */
    let reloadInMs = null;
    if (!pageLeaving()) {
        // A person on the page is no loop.
        const delay = _userActed ? 0 : navLoadDelay();
        if (delay === 0 && !fetchInFlight()) {
            reloadInMs = 0;
            queueMicrotask(load);
        } else {
            const due = Date.now() + delay;
            reloadInMs = delay || FETCH_WAIT;
            _anotherLoad = setInterval(() => {
                const late = Date.now() - due;
                if (late < 0 || pageLeaving()) return;
                // A navigation owed its reply has the address bar on the next page, and
                // the page on screen is still the one before.
                if ((fetchInFlight() || _navOwed.size > 0) && late < FETCH_WAIT) return;
                cancelAnotherLoad();
                load();
            }, 100);
        }
    }
    document.dispatchEvent(new CustomEvent('arizona:viewer-changed', { detail: { reloadInMs } }));
}

/**
 * A view mounted: a mount-failure loop in this tab, if any, is over.
 * @param {boolean} [acted] the input the page's view starts with: the issuing
 *   navigation's own for a navigate reply's mount, else none
 */
function mountSucceeded(acted = false) {
    _userActed = acted;
    cancelMountReload();
    // The page is allowed again.
    if (_navLoadRefused) cancelNavLoad();
    if (_refusedLoad) shownAgain();
    forgetRefusal();
    // The worker's reconnect backoff keys on mounts too; this is their one source.
    workerPost(W_MOUNTED);
    try {
        sessionStorage.removeItem(MOUNT_RELOAD_KEY);
    } catch {
        /* sessionStorage unavailable -- nothing to clear */
    }
}

/** @type {Worker|null} */
let _worker = null;

/** @type {boolean} */
let _connected = false;

/**
 * The frame that proves the open connection's view mounted, or null once it
 * arrived (or with no connection). The server sends nothing before a first
 * connect's mount, so any frame proves it; a reconnect's first frame only
 * declares the `az-*` names ahead of the deferred mount, so there the resync
 * (`firstAfterReconnect`) does.
 * @type {'frame'|'resync'|null}
 */
let _mountProof = null;

/**
 * An `arizona:disconnected` went out and no `arizona:connected` has since: the
 * outage it announced is still on, so a further close (a failed reconnect
 * attempt) belongs to it and announces nothing, unless it schedules a reload or
 * changes `_willReconnect`.
 * @type {boolean}
 */
let _outage = false;

/**
 * The `willReconnect` the outage was last announced with: a close that changes the
 * answer is announced again, so the app never shows a stale one.
 * @type {boolean}
 */
let _willReconnect = false;

/**
 * An `arizona:connected` went out on this page load: a later one remounts a view
 * the page already had, whatever the socket's own reconnect flag says (a first
 * connect that never opened still reconnects with it).
 * @type {boolean}
 */
let _hadMount = false;

/**
 * Closes and failed worker starts seen so far. A mount's `arizona:connected` waits
 * for its frame's ops, which a view transition defers; a close in between voids
 * the announcement.
 * @type {number}
 */
let _closeCount = 0;

/**
 * Announce a connection change to the page as a `CustomEvent` on `document`.
 * @param {'arizona:connected'|'arizona:disconnected'} type
 * @param {object} detail
 */
function dispatchConnection(type, detail) {
    _outage = type === 'arizona:disconnected';
    document.dispatchEvent(new CustomEvent(type, { detail }));
}

/**
 * Announce an outage, or a change in what is known about it.
 * @param {number|null} code the close code, `null` when no socket ever opened
 * @param {number|null} reloadInMs the delay of the page reload this scheduled
 * @param {boolean} willReconnect the page will come back by itself
 * @param {string|null} requestId the closed socket's request ID (a crash's or a refusal's
 *   close reason, else the ID its connect frame named), null when it never connected
 */
function announceDisconnected(code, reloadInMs, willReconnect, requestId) {
    _willReconnect = willReconnect;
    dispatchConnection('arizona:disconnected', { code, reloadInMs, willReconnect, requestId });
}

/** Announce a mounted view, unless the socket closed after `closes` was read. */
function announceConnected(/** @type {number} */ closes) {
    if (closes !== _closeCount) return;
    const reconnect = _hadMount;
    _hadMount = true;
    dispatchConnection('arizona:connected', { reconnect });
}

// The page on screen: the path + query of the view the DOM holds, which is what a
// reconnect dials (the worker keeps its own copy, `_wsUrl`) and what a popstate
// compares against to tell a fragment change from a page change. It starts at the
// loaded URL and moves when a navigate/patch reply arrives that put its page there
// -- on arrival, not when applied: a reply held behind a view transition is still
// applied before any later resync. A reply that is itself a navigation (a
// redirect, a full load the server answered the frame with) moves nothing.
/** @type {string} */
let _shownPath = '';

/** @type {string} */
let _shownQs = '';

// Its URL, an empty query included: popstate tells a fragment change on it from a
// page change by `isShownPage`, the rule the az-navigate click handler's
// `isFragmentOfPage` applies to the address bar.
/** @type {string} */
let _shownHref = '';

// The other spelling of it `loadEntry` gave the address, which a cancelled load leaves.
/** @type {string|null} */
let _shownAlias = null;

/**
 * Whether `u` names the page on screen, its fragment aside.
 * @param {URL|Location} u
 */
function isShownPage(u) {
    return [_shownHref, _shownAlias].some((href) => href && isSamePage(u, new URL(href)));
}

/**
 * The address bar names the page on screen again (a navigation's reply put a page
 * there, or Back returned to it): an unload no longer leaves a page the DOM is not
 * showing, as after a load the user cancelled (see _unloadingToOtherPage).
 */
function shownAgain() {
    _unloadingToOtherPage = false;
    _replacingEntry = false;
    pageStayed();
}

/**
 * The navigate/patch frames sent on a live socket whose reply has not arrived, by
 * reply ref, with the page each asks for and the view transition it was issued
 * under. A close loses them (`dropOwedReplies`).
 * `acted` says the page had user input since it mounted when it was issued (see
 * `_userActed`): a load answering it is no loop, and is never bounded.
 * @type {Map<number, {kind: 'navigate'|'patch', path: string, qs: string, href: string, own: typeof _pendingTransition, acted: boolean}>}
 */
const _navOwed = new Map();

/**
 * A person acted on the page on screen since it mounted: a trusted pointer, key or
 * click reached it (see `watchUserInput`), or a cross-page Back or Forward the
 * browser started (see the popstate listener). What the page's own code sends -- an
 * `arizona:connected` listener, a hook, a timer, an app's `executeJS` or `fetch` --
 * is no person, however it reaches the server. Set to the issuing
 * navigation's own `acted` when a navigate reply mounts its page (a person's chain
 * through a live hop stays theirs), cleared at any other mount. What tells a loop
 * from a person: a page that navigates on connect with no input is one, a wizard
 * step answering a click is not, whoever chose the URL.
 */
let _userActed = false;

/** The last traversal the Navigation API reported was started by the user. */
let _traverseByUser = false;

/**
 * The input events a person makes. A page's own code cannot dispatch them trusted:
 * a scripted `click()` is untrusted. Not `input` or `change`: a checkbox's scripted
 * `click()` and `execCommand` both fire those trusted, with no person.
 */
const USER_INPUT_EVENTS = ['pointerdown', 'keydown', 'click'];

/**
 * Note a person acting on `win` (see `_userActed`): a trusted pointer, key or click
 * -- the click covers a screen reader's default action and voice control. A held
 * key's autorepeat is not a fresh act. Captured on the window,
 * ahead of every document listener, so one stopping the event cannot hide it.
 * Also run on each Document Picture-in-Picture window (`host.watchInput`).
 * @param {Window} win
 * @param {AbortSignal} signal
 */
function watchUserInput(win, signal) {
    /** @param {Event} e */
    const input = (e) => {
        if (e.isTrusted && !(/** @type {KeyboardEvent} */ (e).repeat)) _userActed = true;
    };
    for (const type of USER_INPUT_EVENTS) {
        win.addEventListener(type, input, { capture: true, signal });
    }
}

/**
 * The reply ref of the last navigation issued, sent or pended. Newer wins: a reply
 * to an older one may still carry a navigation of its own (a redirect, a full load
 * the server answered it with), which must not override the one the user issued
 * since (`withoutNavigations`).
 * @type {number|null}
 */
let _lastNavRef = null;

/**
 * `cmds` without the navigations they carry (a `navigate`/`patch`, also inside a
 * `transition`, which goes when it wraps nothing else).
 * @param {Array<Array<*>>} cmds
 * @returns {Array<Array<*>>}
 */
function withoutNavigations(cmds) {
    /** @type {Array<Array<*>>} */
    const kept = [];
    for (const c of cmds) {
        const op = Array.isArray(c) ? c[0] : undefined;
        if (op === JS_NAVIGATE || op === JS_PATCH) continue;
        if (op === JS_TRANSITION) {
            const inner = withoutNavigations(Array.isArray(c[2]?.[0]) ? c[2] : [c[2]]);
            if (inner.length > 0) kept.push([c[0], c[1], inner]);
            continue;
        }
        kept.push(c);
    }
    return kept;
}

/**
 * The one navigation waiting for the page on screen to be live again: issued while
 * the socket was down with a reconnect due, or owed a reply a close lost. The last
 * one wins. It carries the scroll and view transition it was issued with, taken off
 * the globals so the reconnect's resync (an `OP_REPLACE` of the page on screen) does
 * not consume them. Sent once the frame proving the mount is applied
 * (`replayPendingNav`), or dropped when it names the page on screen.
 *
 * `dials` is how many connect attempts the worker had started when it was pended:
 * once one started after it fails without opening, the socket will not carry it
 * soon (an upgrade-only outage, a halt with `503`), so it runs as with no socket, a
 * load of its URL -- leaving the page the user was already
 * leaving. One requeued from a lost reply (`lost`) waits for a failed attempt at
 * the backoff's cap instead: the user issued nothing while down, and an ordinary
 * server restart gets the whole backoff to come back before the page loads.
 * @type {{kind: 'navigate'|'patch', path: string, qs: string, href: string,
 *   scroll: typeof _pendingScroll,
 *   transition: typeof _pendingTransition, dials: number, lost: boolean,
 *   acted: boolean}|null}
 */
let _pendingNav = null;

/** Connect attempts the worker has started (its `[4]`). */
let _dials = 0;

/** The last of them was scheduled at the backoff's cap. */
let _dialCapped = false;

/**
 * The worker will (re)open a socket: set at every spawn, cleared by a `1000` close
 * (a deliberate end, never reconnected), by a worker that failed to start and by
 * `disconnect()`. A `pagehide` keeps it: the bfcache restore respawns.
 */
let _reconnectDue = false;

/**
 * Whether a navigation the socket cannot carry now waits for it (`_pendingNav`):
 * only with a reconnect due on a page that has mounted once. Before a first mount
 * nothing proves a socket will ever open (a proxy that never upgrades), so a
 * navigation is served as with no socket: its page loads, a link is left to the
 * browser.
 */
function navWaits() {
    return _reconnectDue && _hadMount;
}

// Extra query params passed to `connect(endpoint, params)`. Unlike the page's
// own query string they are connection-level config, constant across SPA
// navigations, so they are re-merged into every reconnect URL (the page qs is
// replaced by the navigated-to qs; these ride along).
/** @type {string} */
let _connectQs = '';

/**
 * Typed form fields saved on an abnormal close, restored by the next resync.
 * `replay` says whether that restore re-sends the form's `az-change`.
 * @type {Map<string, {fields: Object<string, string|string[]>, azChange: string|null, replay: boolean}>}
 */
const _savedForms = new Map();

/**
 * The mark of the user the view on screen is for, and so of whoever typed into it: '' for
 * nobody, null when the server could not tell, undefined while no socket was ever up. It
 * moves when a view is there for another one, not when a socket opens: that one can drop
 * again before it rebuilt the view.
 * @type {string|null|undefined}
 */
let _viewOf;

/**
 * The mark the open socket gave of its user, null when its server cannot tell.
 * @type {string|null}
 */
let _socketOf = null;

/** The page came back from the bfcache, and no resync has rebuilt its view since. */
let _backFromCache = false;

/**
 * The open socket may be another user's than the view on screen, until its resync has
 * rebuilt that. What is raised on the view meanwhile holds what the first one typed.
 */
let _awaitsRebuild = false;

/**
 * What a resync may take over from the view on screen, for a socket of the user `now`.
 * - `all`: the same user, or nobody both times.
 * - `seen`: only what one sees. It cannot be told who typed, or it was nobody signed in,
 *   who is most often the one that is now (a cart starts a session, too).
 * - `none`: another user, or nobody where there was one.
 * @param {string|null} now
 * @returns {'all'|'seen'|'none'}
 */
function takesOver(now) {
    // Of nobody whom one could tell, a page back from the bfcache may be anybody's.
    const unnamed = _backFromCache ? 'seen' : 'all';
    if (_viewOf === undefined) return now ? 'seen' : unnamed;
    if (_viewOf === null || now === null) return _viewOf === now ? unnamed : 'seen';
    if (_viewOf === '') return now === '' ? unnamed : 'seen';
    return _viewOf === now ? 'all' : 'none';
}

/**
 * The view on screen is another one, so what is raised on it may go out: between the old
 * one's hooks going and the new one's mounting. Unless it is an older socket's, whose frame
 * a transition held back, with the open one's still to come.
 */
function rebuilt() {
    _awaitsRebuild = _awaitsRebuild && takesOver(_socketOf) !== 'all';
}

/**
 * Forms whose `az-change` the last restore replayed, until the server proves it
 * handled the replay (see W_ACK_REPLAY). A crash (4500) before that may have been
 * caused by the replayed values, so the next restore puts them back without
 * replaying them.
 * @type {Set<string>}
 */
const _replayedForms = new Set();

/**
 * Event frames posted to the worker so far: a replay compares it across its run
 * to tell whether it sent anything, whatever a command threw after.
 */
let _eventsSent = 0;

/**
 * Keep the origin of the command running now for work it runs later: the returned
 * runner runs that work as the command would have, so one a server frame ran (a
 * handler's `transition(set_attr(...))`) still writes as the server (`_inFrame`).
 * With `nav` -- a transition, whose update callback runs the very commands of the
 * frame later -- a load in a navigation's reply
 * (`transition(navigate(Url, #{full => true}))`) still answers that navigation
 * (`_answeringNav`, `_answeringOwn`): bounded, and a reload of the entry it pushed
 * when it names that page. A fetch's response is no reply to a navigation, so its
 * loads go by URL, unbounded.
 * @param {boolean} [nav]
 * @returns {(fn: () => void) => void}
 */
function keepOrigin(nav = false) {
    const inFrame = _inFrame;
    const answeringNav = _answeringNav;
    const answeringOwn = _answeringOwn;
    return (fn) => {
        const outerFrame = _inFrame;
        const outerNav = _answeringNav;
        const outerOwn = _answeringOwn;
        _inFrame = inFrame;
        if (nav) {
            _answeringNav = answeringNav;
            _answeringOwn = answeringOwn;
        }
        try {
            fn();
        } finally {
            _inFrame = outerFrame;
            _answeringNav = outerNav;
            _answeringOwn = outerOwn;
        }
    };
}

// Teardown for the connection currently owning the module state, so a second
// `connect()` can retire the first instead of orphaning its Worker. Cleared by
// the teardown itself.
/** @type {(() => void)|null} */
let _teardown = null;

/**
 * Set right before an unload the framework starts while the current history
 * entry already names a page the DOM is not showing: a `leavePage` replace (a
 * navigate the server answered with a full load, its entry pushed before asking)
 * and a popstate served by `location.reload()` (the browser already moved to the
 * destination entry). A full load that is not a replace leaves this page's
 * entry in place, so its scroll is stamped for Back to restore. The scroll on
 * screen belongs to the previous page, so the unload stamp must not write it onto
 * that entry. Cleared by `loadEntry`, which names the entry after the page on screen,
 * by `pagehide`, and by `shownAgain`: a load the user cancelled
 * (a `beforeunload` prompt) leaves it set until the address bar names the page on
 * screen again.
 */
let _unloadingToOtherPage = false;

/** A load of ours is to take the current entry over (`location.replace`). */
let _replacingEntry = false;

/**
 * `history.state` as the page began to unload, `undefined` when nothing told (iOS Safari
 * fires no `beforeunload`, an older one has no Navigation API either). By the `pagehide`
 * of a Back/Forward to another document WebKit has already moved history there: the state
 * read is the destination entry's, and a write would wipe it. The same object still there
 * means the entry is this page's own.
 * @type {*}
 */
let _leavingState;

/**
 * Save the current scroll position onto the current (outgoing) history entry so
 * back/popstate can restore it. When leaving via a patch, also tag the outgoing
 * entry `_azNav: 'patch'` so a later back-navigation to it replays as a patch
 * (keeping the view) rather than the default navigate -- important when the
 * entry was a full page load, which carries no tag of its own. The server still
 * corrects the verb (a cross-handler patch falls back to navigate), so the tag
 * is only a hint. The same write records the edge being created towards the
 * next entry (`_azTransitionNext`: the view transition the navigation runs under,
 * or none -- a plain navigation overwrites an older transitioned edge from this
 * entry) and
 * the entry's position (`_azIdx`), which popstate needs to tell which edge a
 * traversal crossed -- one replaceState per outgoing entry, not one per concern
 * (Safari rate-limits history writes to ~100/30s, then throws SecurityError).
 * @param {string} [navKind]
 * @param {typeof _pendingTransition} [own] the navigation's own view transition
 */
function saveCurrentScroll(navKind, own = null) {
    const { _azTransitionNext: _, ...st } = history.state || {};
    const next = {
        ...st,
        _azScroll: { x: window.scrollX, y: window.scrollY },
        _azIdx: _historyIdx,
    };
    if (navKind === 'patch') next._azNav = 'patch';
    if (own) next._azTransitionNext = own;
    history.replaceState(next, '', location.href);
}

/**
 * Position of the current history entry among this document's SPA entries,
 * stamped on each as `_azIdx`. A view transition belongs to an EDGE between two
 * entries, and each entry has two (one per direction), so popstate compares the
 * destination's index with this one to know which edge it crossed: Back replays
 * the destination's `_azTransitionNext`, Forward its `_azTransitionPrev`. An
 * entry the hash fast path pushes carries no index and never animates (a hash
 * jump has no transition).
 */
let _historyIdx = 0;

/**
 * This client made the current entry, or put another page in it, and no traversal led
 * to it since: renaming it (`loadEntry`) loses no page the history held before.
 */
let _entryIsNew = false;

// --------------------------------------------------------------------------
// View transitions
// --------------------------------------------------------------------------
// A view transition wraps a DOM change in document.startViewTransition so the
// browser cross-fades (or, with user CSS, morphs) old -> new. Transitions are
// not tied to navigation -- they wrap any DOM change the framework drives:
//   - a synchronous client effect (toggle/add_class/...) -- wrapped immediately
//   - an az-navigate round-trip -- the OP_REPLACE arrives a message later
//   - a push_event -- the resulting server diff arrives a message later
// Real <a href> navigations animate via the user's `@view-transition` CSS, no
// code here.
//
// For the async cases (navigate/push_event) `_pendingTransition` holds the
// intent until the server response lands; the worker message handler then wraps
// that message's ops+effects together. `kind` says which batch to wait for:
// 'replace' (a navigation's page swap -- a stray text/attr tick is ignored) or
// 'any' (the reply to the push_event or patch it wraps, `_transitionRef`). Set by
// the az-transition attribute, an arizona_js:transition command, or replayed from
// history state on back/forward. Synchronous effects never set it -- they wrap in
// place.

/** @type {{types?: string[], kind: 'replace'|'any'}|null} */
let _pendingTransition = null;

// The reply ref of the frame an 'any' transition waits for, bound when that frame
// is sent (`null` until then). The reply is the frame carrying it back: a server
// push landing first is not wrapped, and a reply that changes nothing still
// answers, so the intent never outlives the frame it was armed for. A frame is
// tagged only here, so every other event goes out without a ref.
/** @type {number|null} */
let _transitionRef = null;

/**
 * Arm (or, with `null`, drop) the pending view transition; the frame it waits
 * for is bound when it is sent.
 * @param {typeof _pendingTransition} t
 */
function armPendingTransition(t) {
    _pendingTransition = t;
    _transitionRef = null;
}

// Frames that arrived while an earlier frame's apply waits in a transition's
// update callback, which the browser runs later. Each frame is a delta against
// the one before, so applying one early leaves the older frame to land last and
// overwrite it, with nothing to show the page is stale. `null` when no apply is
// deferred; `disconnect()` drops it, so a torn-down connection's frames neither
// apply nor hold the next connection's.
/** @type {Array<() => void>|null} */
let _heldFrames = null;

// Bumped by `disconnect()`. A held frame can tear the connection down while the
// held frames are being applied (an effect whose listener reconnects), and the
// frames after it belong to the torn-down connection.
let _frameGen = 0;

/**
 * Apply a server frame in arrival order, wrapped in a view transition when
 * `transition` is set.
 * @param {() => void} apply
 * @param {{types?: string[]}|null} transition
 */
function applyFrame(apply, transition) {
    if (_heldFrames) {
        _heldFrames.push(() => applyFrame(apply, transition));
        return;
    }
    if (!transition) {
        apply();
        return;
    }
    /** @type {Array<() => void>} */
    const held = [];
    _heldFrames = held;
    runTransition(transition, () => {
        if (_heldFrames !== held) return;
        // Each frame on its own: once `_heldFrames` is cleared, a throw would
        // drop every frame after it with nothing left to apply them. The first
        // error is rethrown after the rest have run, and the others are reported.
        /** @type {unknown[]} */
        const errors = [];
        const gen = _frameGen;
        try {
            apply();
        } catch (err) {
            errors.push(err);
        }
        _heldFrames = null;
        for (const f of held) {
            if (_frameGen !== gen) break;
            try {
                f();
            } catch (err) {
                errors.push(err);
            }
        }
        for (const err of errors.slice(1)) reportCaught(err);
        if (errors.length) throw errors[0];
    });
}

// Reply refs, unique per page: a frame tagged with one is answered by exactly one
// frame carrying it back (`"r"`), even when it changes nothing -- the protocol
// otherwise sends nothing for such a frame, which no client can tell from a slow
// reply. Never reused, so a reply owed to a socket that closed cannot settle a
// frame the next socket was sent.
let _nextRef = 1;

function nextRef() {
    return _nextRef++;
}

// The page-swap window of a navigate: from posting the `navigate` frame until its
// reply lands. The server replaces the root view when it handles the frame, but
// the old DOM stays on screen until the `OP_REPLACE` arrives, and an event sent
// from it in between is dispatched by view id alone -- to the NEW root, which
// often shares the id (`page`) and then either crashes on an event it does not
// know or runs the old page's intent. The server cannot tell such an event from
// one sent after the swap (frames carry no page epoch), so the client drops it,
// exactly as a full page load would.
//
// Kept by reply ref, not counted: navigates can be in flight back to back, and the
// window must stay open until the LAST one is answered. Every navigate frame
// carries a ref, which the server answers with exactly one frame -- its
// `OP_REPLACE`, or a navigate effect (a middleware redirect, which re-arms through
// `sendNav`, or a full-page load, where the server kept the old view) -- so only
// that frame settles it (`settleNavReplies`). A navigate effect in an old-page push
// (a timer redirect) and the `OP_REPLACE` of a patch the server degraded to a
// replace answer no navigate ref, so neither closes the window early. A close loses
// every reply still owed: the window moves to `_navAwaitResync`, which the
// reconnect's resync `OP_REPLACE` clears.
//
// There is no timeout escape hatch, on purpose: the server answers every ref'd
// frame, and a crash closes the socket, which hands over to the resync. A patch
// does not arm: it usually keeps the view, and the client cannot know ahead that
// the server will degrade it.
/** @type {Set<number>} */
const _navRefs = new Set();

let _navAwaitResync = false;

// The page epoch: the page on screen. Bumped by every new page put on screen (a
// non-resync `OP_REPLACE`: a navigate's reply, or a patch the server degraded to a
// replace -- `host.newPage`, between the old page's hooks going and the new page's
// mounting) and by `disconnect()`, so what was raised before either -- a debounced
// or throttled push_event, a fetch's response -- is dropped when it lands later. So it is
// by a socket that may be another user's (`_awaitsRebuild`), and by the resync of one.
// Not by sending a navigate: one the server answers with a full load leaves the
// page on screen, live, until the load unloads it -- or for good, when a
// `beforeunload` prompt cancels it -- and what it raised applies meanwhile, as on
// a page a plain full load leaves. While a navigate's reply is owed, `host.swapping()` says so.
let _navEpoch = 0;

/**
 * Send a view event unless it was raised on a page a navigate is replacing, on a view
 * that may be another user's by now, or on a connection since torn down.
 * Framework frames (navigate, patch, cached_fps, ping) do not come through here.
 * A drop is reported, like the worker's socket-down drop: silence would read as
 * a handler that never fired. By event name only -- the payload may carry the
 * auto-collected form fields.
 *
 * `transition` is the view transition the event was raised under: when it is
 * the pending 'any' one, the frame is tagged with the reply ref it waits for. One
 * raised while disconnected takes that transition with it (the worker drops it, so
 * no reply comes), so the intent cannot settle onto a later, unrelated reply. A
 * stale event never finds its transition pending: a navigate disarms a pending
 * 'any' one, and none is armed while its window is open (`host.armTransition`). A
 * 'replace' transition waits for a navigate, not for an event raised under it.
 *
 * `ctls` are the server-owned controls whose state the event sends, as it was when
 * raised, and `onReply` runs when the reply lands (before its ops and effects) or
 * the socket goes away. On a live socket either makes the frame take a reply ref,
 * one per frame, shared with a waiting transition: each control is held until that
 * reply (`_owned`), and `onReply` is kept by it (`_replyWaiters`).
 *
 * Returns whether the frame went out on a live socket, so a reply will come: a
 * caller whose `onReply` was not kept must run it itself.
 * @param {string} name event name, for the warning
 * @param {Array<*>} frame `[target, event, payload]`
 * @param {{
 *   epoch?: number,
 *   transition?: typeof _pendingTransition,
 *   ctls?: Array<[Element, string|boolean]>|null,
 *   onReply?: (() => void)|null
 * }} [opts] `epoch` is `_navEpoch` when the event was raised
 * @returns {boolean}
 */
function sendEvent(
    name,
    frame,
    { epoch = _navEpoch, transition = null, ctls = null, onReply = null } = {},
) {
    if (_navRefs.size > 0 || _navAwaitResync || _awaitsRebuild || epoch !== _navEpoch) {
        console.warn(`[arizona] dropped stale event "${name}"`);
        if (ctls) release(ctls);
        return false;
    }
    // Sent, the raise is no longer pending (`carry`).
    if (ctls) release(ctls);
    const waits = awaitsTransition(transition);
    if (_connected && (waits || ctls || onReply)) {
        const ref = nextRef();
        if (waits) _transitionRef = ref;
        if (ctls) {
            for (const [c, snap] of ctls) {
                _owned.set(c, { ref, snap });
                _guardWrote.delete(c);
            }
            _ownedRefs.set(
                ref,
                ctls.map(([c]) => c),
            );
        }
        if (onReply) _replyWaiters.set(ref, onReply);
        frame = [...frame, ref];
    } else if (waits) {
        armPendingTransition(null);
    }
    workerPost(W_SEND, JSON.stringify(frame, wellFormed));
    _eventsSent++;
    return _connected;
}

/**
 * Is `transition` the pending 'any' one, still waiting for the frame it binds to?
 * @param {typeof _pendingTransition} transition
 * @returns {boolean}
 */
function awaitsTransition(transition) {
    return (
        transition !== null &&
        transition === _pendingTransition &&
        transition.kind === 'any' &&
        _transitionRef === null
    );
}

/**
 * `host.unsent`: a raised event was refused as a repeat (`on_repeat: 'drop'`) and
 * will never be sent. It no longer keeps its controls pending. A transition it armed
 * gives the pending slot back to the one it displaced -- the first raise's, whose
 * frame is still in flight and is the one to animate -- and with none displaced it
 * stays armed, for a command beside the dropped event under it to bind.
 * @param {typeof _pendingTransition} transition
 * @param {Array<[Element, string|boolean]>|null} ctls
 */
function unsent(transition, ctls) {
    if (ctls) release(ctls);
    if (_displaced?.by === transition && awaitsTransition(transition)) {
        _pendingTransition = _displaced.transition;
        _transitionRef = _displaced.ref;
        _displaced = null;
    }
}

// The pending transition, and the ref of the frame it was bound to, that the last
// one armed (`by`) displaced, for `unsent` to put back. Cleared when that ref's reply
// lands or the socket goes: put back after that, the transition would be bound to a
// ref never answered again, and keep the pending slot from the one it displaced --
// whose events beside the dropped one could no longer bind it.
/** @type {{by: {types?: string[], kind: 'replace'|'any'}, transition: {types?: string[], kind: 'replace'|'any'}, ref: number|null}|null} */
let _displaced = null;

// What runs when the reply to an event frame lands, by its reply ref: the release of
// a `push_event`'s `on_repeat: 'drop'` guard. Run before the reply's ops and effects
// (`settleEventReplies`), so an effect may send the event again, and all at once when
// the socket goes away (`dropReplyWaiters`), since those replies never come.
/** @type {Map<number, () => void>} */
const _replyWaiters = new Map();

/**
 * Run what waited for the reply a server frame carries the ref of.
 * @param {number|null} ref
 */
function settleEventReplies(ref) {
    if (ref === null) return;
    if (_displaced?.ref === ref) _displaced = null;
    const waiter = _replyWaiters.get(ref);
    if (!waiter) return;
    _replyWaiters.delete(ref);
    waiter();
}

/** Run every reply waiter: the socket they wait on went away. */
function dropReplyWaiters() {
    _displaced = null;
    const waiters = [..._replyWaiters.values()];
    _replyWaiters.clear();
    for (const w of waiters) w();
}

/**
 * A lone surrogate (a half-typed astral character) as U+FFFD: JSON escapes it,
 * and a server reading the frame as UTF-8 refuses it, so the frame would go
 * unanswered.
 * @param {string} _key
 * @param {*} v
 */
function wellFormed(_key, v) {
    return typeof v === 'string'
        ? v.replace(/[\ud800-\udbff][\udc00-\udfff]|[\ud800-\udfff]/g, (m) =>
              m.length === 2 ? m : '\ufffd',
          )
        : v;
}

// Server-owned controls (`az-ctl`). The attribute a server write changes is only the
// control's default; once the user edits it, what it shows is the live property, so a
// write the user is not shown is lost. Only a write a server frame applies (its ops
// and effects, `_inFrame`) is ever held; a command the user's own event runs writes
// through. Three states hold a control, so a server write reaches its attribute alone
// (`holds`):
// - pending: an event carrying its state is raised and not yet sent (a debounce).
// - in flight: that event awaits its reply, which settles it (`settleCtls`): unless
//   the user changed it since, it shows what the server rendered -- the refused or
//   normalised value, which no op carries when the binding did not change. A later
//   event takes it over, so an earlier reply cannot put back what the user typed
//   after it (`123`, never `13`).
// - edited and unsent: focused (or composing) and differing from its default.
// A write held other than by the reply to an event carrying the control is a push
// and is noted (`_guardWrote`); when focus leaves the control with nothing pending
// or in flight, a noted write wins, since the server changed what the user was
// editing. Unwritten, the edit is kept for the event that sends it.
/** @type {Map<Element, {ref: number, snap: string|boolean}>} */
const _owned = new Map();
/** @type {Map<number, Element[]>} */
const _ownedRefs = new Map();
// The raised, unsent events (their carried arrays) that carry each control, and the
// trigger each was raised on: one whose trigger left the page counts no more
// (`isPending`), since its send may never fire (a blur debounce on a removed field).
// An array is live from its raise to its release, once, so a send a reconnect left
// in its slot releases nothing of the new connection's.
/** @type {WeakMap<Element, Set<Array<[Element, string|boolean]>>>} */
let _pending = new WeakMap();
/** @type {WeakMap<Array<[Element, string|boolean]>, Element>} */
let _live = new WeakMap();
/** @type {WeakSet<Element>} */
let _guardWrote = new WeakSet();
// A `value` write deferred while the user is mid bad input (`holds`).
/** @type {WeakMap<Element, string|null>} */
let _deferred = new WeakMap();
/** @type {Element|null} */
let _composing = null;
// While a server frame is applied; and the reply ref of its ops (`null` for a push,
// and for its effects: a command a handler returns is a server statement).
let _inFrame = false;
/** @type {number|null} */
let _applying = null;

/**
 * Is `el` a control whose shown part the server renders (`az-ctl`, listing the parts
 * the parse transform saw rendered)? A checkbox or radio shows its checkedness, a
 * select its options' selectedness (or its kept `value`), the rest their value.
 * @param {Element} el
 * @returns {boolean}
 */
function isCtl(el) {
    const tag = el.localName;
    const parts = (el.getAttribute('az-ctl') ?? '').split(' ');
    if (tag === 'select')
        return parts.includes('value') || el.querySelector('option[az-ctl~="selected"]') !== null;
    if (tag === 'textarea') return parts.includes('content');
    const type = /** @type {HTMLInputElement} */ (el).type;
    return (
        tag === 'input' &&
        parts.includes(type === 'checkbox' || type === 'radio' ? 'checked' : 'value')
    );
}

/**
 * Is `part` a part `ctl` shows (`isCtl`): a write to another one (a checkbox's
 * `value`) is not held. A textarea's `value` write is its live value too.
 * @param {Element} ctl
 * @param {string} part
 * @returns {boolean}
 */
function shows(ctl, part) {
    const tag = ctl.localName;
    const type = /** @type {HTMLInputElement} */ (ctl).type;
    if (tag === 'select') return part === 'value' || part === 'selected';
    if (tag === 'textarea') return part === 'content' || part === 'value';
    return part === (type === 'checkbox' || type === 'radio' ? 'checked' : 'value');
}

/**
 * The controls whose state goes with `ctl`'s: a radio's marked group (same name, same
 * form, or same root without one), else `ctl` alone. With `all`, unmarked ones too.
 * @param {Element} ctl
 * @param {boolean} [all]
 * @returns {Element[]}
 */
function ctlGroup(ctl, all = false) {
    const r = /** @type {HTMLInputElement} */ (ctl);
    if (r.type !== 'radio' || !r.name || ctl.localName !== 'input') return [ctl];
    const scope = r.form
        ? formControls(r.form)
        : /** @type {Document} */ (ctl.getRootNode()).querySelectorAll(
              `input[name="${CSS.escape(r.name)}"]`,
          );
    return Array.from(scope).filter(
        (m) =>
            /** @type {HTMLInputElement} */ (m).type === 'radio' &&
            /** @type {HTMLInputElement} */ (m).name === r.name &&
            /** @type {HTMLInputElement} */ (m).form === r.form &&
            (all || isCtl(m)),
    );
}

/**
 * What `ctl` shows: its checkedness, a select's selected values, or its value.
 * @param {Element} ctl
 * @returns {string|boolean}
 */
function ctlState(ctl) {
    const c = /** @type {any} */ (ctl);
    if (ctl.localName === 'select')
        return JSON.stringify(Array.from(c.selectedOptions, (/** @type {any} */ o) => o.value));
    return c.type === 'checkbox' || c.type === 'radio' ? c.checked : c.value;
}

/**
 * `host.carry`: the server-owned controls whose state an event raised on `el` sends,
 * as `[control, state]` pairs, or `null`: the trigger when it is one (a radio with
 * its group), a form's controls it submits (named, not disabled) when it is a form.
 * An event whose default was prevented edited nothing, and a drop sends no control.
 * Each is pending until that event is sent or dropped (`release`), held like one in
 * flight: while any raised event carries it.
 * @param {Element} el
 * @param {Event|null} event
 * @returns {Array<[Element, string|boolean]>|null}
 */
function carry(el, event) {
    // A submit is always prevented (the client sends it), its fields still edited.
    const prevented = event?.defaultPrevented && event.type !== 'submit';
    if (prevented || /** @type {any} */ (event)?.dataTransfer) return null;
    const ctls = isForm(el)
        ? withAllControls(el, () =>
              Array.from(formControls(el)).filter(
                  (c) =>
                      isCtl(c) &&
                      /** @type {HTMLInputElement} */ (c).name &&
                      !c.matches(':disabled'),
              ),
          )
        : isCtl(el)
          ? ctlGroup(el)
          : [];
    if (!ctls.length) return null;
    /** @type {Array<[Element, string|boolean]>} */
    const carried = ctls.map((c) => [c, ctlState(c)]);
    _live.set(carried, el);
    for (const [c] of carried) {
        const raises = _pending.get(c) ?? new Set();
        _pending.set(c, raises.add(carried));
    }
    return carried;
}

/**
 * `host.release`: a raised event carrying `ctls` was sent, dropped, or replaced by a
 * later raise in its debounce/throttle slot: it no longer keeps them pending.
 * @param {Array<[Element, string|boolean]>} ctls
 */
function release(ctls) {
    if (!_live.delete(ctls)) return;
    for (const [c] of ctls) {
        const raises = _pending.get(c);
        raises?.delete(ctls);
        if (raises?.size === 0) _pending.delete(c);
    }
}

/**
 * Does a raised, unsent event whose trigger is still on the page carry `ctl`? One
 * whose trigger left is released here.
 * @param {Element} ctl
 * @returns {boolean}
 */
function isPending(ctl) {
    for (const raise of [...(_pending.get(ctl) ?? [])]) {
        if (_live.get(raise)?.isConnected) return true;
        release(raise);
    }
    return false;
}

/**
 * Does `ctl` show something other than its default?
 * @param {Element} ctl
 * @returns {boolean}
 */
function edited(ctl) {
    const c = /** @type {any} */ (ctl);
    if (ctl.localName === 'select')
        return Array.from(c.options).some(
            (/** @type {any} */ o) => o.selected !== o.defaultSelected,
        );
    if (c.type === 'checkbox' || c.type === 'radio') return c.checked !== c.defaultChecked;
    return syncsProp(ctl, 'value') && c.value !== shownDefault(ctl, c.defaultValue);
}

/**
 * The controls an event changed since `connect`. What the browser puts back as it loads
 * the page again (every one on a Back, Firefox on a reload too) comes with none.
 * @type {WeakSet<EventTarget>}
 */
let _changed = new WeakSet();

/** Is a checkbox, a radio or an option chosen, and did the server render it so? */
const isChosen = (/** @type {any} */ el) => (el.localName === 'option' ? el.selected : el.checked);
const isRendered = (/** @type {any} */ el) =>
    el.localName === 'option' ? el.defaultSelected : el.defaultChecked;

/** The checkboxes, radios and selects in no form, whose choice is no form's draft. */
const formlessChoices = () =>
    Array.from(
        /** @type {NodeListOf<HTMLInputElement|HTMLSelectElement>} */ (
            document.querySelectorAll('input[type=checkbox], input[type=radio], select')
        ),
    ).filter((c) => !c.form);

/**
 * Show what the server rendered on the choices it owns and the browser put back: the
 * view starts over, and one left showing the old choice has its next event act on the
 * wrong one.
 */
function dropRestored() {
    for (const c of formlessChoices())
        if (isCtl(c) && edited(c) && !ctlGroup(c, true).some((m) => _changed.has(m)))
            showDefault(c);
}

/**
 * Undo what Chromium puts back right after `DOMContentLoaded`, which a slow script of the
 * page may hold past the socket's open: by then a choice may be the user's.
 */
function undoLateRestore() {
    const shown = formlessChoices().flatMap((/** @type {any} */ ctl) =>
        (ctl.localName === 'select' ? Array.from(ctl.options) : [ctl]).map((el) => ({
            ctl,
            el,
            was: isChosen(el),
            rendered: isRendered(el),
        })),
    );
    /** @param {Event} e */
    const again = (e) => {
        const group = ctlGroup(/** @type {Element} */ (e.target), true);
        for (const s of shown) if (group.includes(s.ctl)) s.was = isChosen(s.el);
    };
    for (const type of ['input', 'change']) document.addEventListener(type, again, true);
    setTimeout(() => {
        for (const type of ['input', 'change']) document.removeEventListener(type, again, true);
        // What a server frame wrote since is what they show now.
        const wrote = new Set(
            shown.filter((s) => isRendered(s.el) !== s.rendered).map((s) => s.ctl),
        );
        const back = shown.filter(
            ({ ctl, el, was }) =>
                isChosen(el) !== was &&
                ctlGroup(ctl).some(isCtl) &&
                !ctlGroup(ctl, true).some((m) => wrote.has(m)),
        );
        for (const { el, was } of back)
            el[el.localName === 'option' ? 'selected' : 'checked'] = was;
    });
}

/** @param {Element} ctl */
const badInput = (ctl) => /** @type {any} */ (ctl).validity?.badInput === true;

/**
 * `host.holds`: must a server write of `name` (`val`, `null` a removal) to `el` leave
 * the live state alone (`true`), or not happen yet (`'defer'`: the `value` of a
 * focused control mid bad input, which a browser may clear on the write -- written
 * when the input is good again or focus leaves)?
 * @param {Element} el
 * @param {string} name
 * @param {string|null} val
 * @returns {boolean|'defer'}
 */
function holds(el, name, val) {
    if (!_inFrame) return false;
    const option = el.localName === 'option';
    const ctl = option ? el.closest('select') : el;
    if (!ctl || !isCtl(ctl) || !shows(ctl, option ? 'selected' : name)) return false;
    const group = ctlGroup(ctl);
    const focus = ctl.ownerDocument.activeElement;
    const isPush = _applying === null || !_ownedRefs.get(_applying)?.includes(ctl);
    if (name === 'value' && focus === ctl && badInput(ctl)) {
        _deferred.set(ctl, val);
        return 'defer';
    }
    if (
        _owned.has(ctl) ||
        isPending(ctl) ||
        (_composing && group.includes(_composing)) ||
        (focus && group.includes(focus) && group.some(edited))
    ) {
        if (isPush) _guardWrote.add(ctl);
        return true;
    }
    return false;
}

/**
 * Make `ctl` show its default, the value the server rendered, and tell its hooks (a
 * radio's group: checking one unchecks another). A focused text keeps its
 * selection, clamped to the new value.
 * @param {Element} ctl
 */
function showDefault(ctl) {
    const c = /** @type {any} */ (ctl);
    const group = ctlGroup(ctl);
    const before = group.map(ctlState);
    if (ctl === _composing) {
        // Never mid-composition: noted, so leaving the field settles it.
        _guardWrote.add(ctl);
    } else if (ctl.localName === 'select') {
        if (ctl.hasAttribute('value')) applyChooser(c, true);
        else
            for (const o of c.options)
                if (o.selected !== o.defaultSelected) o.selected = o.defaultSelected;
    } else if (c.type === 'checkbox' || c.type === 'radio') {
        if (c.checked !== c.defaultChecked) c.checked = c.defaultChecked;
    } else if (syncsProp(ctl, 'value') && c.value !== shownDefault(ctl, c.defaultValue)) {
        let range = null;
        try {
            if (ctl.ownerDocument.activeElement === ctl && c.selectionStart !== null)
                range = [c.selectionStart, c.selectionEnd];
        } catch {
            // A type without a selection.
        }
        c.value = c.defaultValue;
        if (range) {
            const n = c.value.length;
            c.setSelectionRange(Math.min(range[0], n), Math.min(range[1], n));
        }
    }
    group.forEach((m, i) => {
        if (ctlState(m) !== before[i]) notifyUpdated(m);
    });
}

/**
 * The reply to the frame tagged `ref` has been applied: each control it carried that
 * no later event took over shows what the server rendered, unless the user changed
 * it since it was sent. One showing bad input (`1e-` in a number) reads `""`, so it
 * waits for focus to leave it.
 * @param {number|null} ref
 */
function settleCtls(ref) {
    const ctls = ref === null ? undefined : _ownedRefs.get(ref);
    if (!ctls || ref === null) return;
    _ownedRefs.delete(ref);
    for (const c of ctls) {
        const st = _owned.get(c);
        if (st?.ref !== ref) continue;
        _owned.delete(c);
        if (!_connected || ctlState(c) !== st.snap) continue;
        if (badInput(c)) {
            _guardWrote.add(c);
        } else {
            _guardWrote.delete(c);
            showDefault(c);
        }
    }
}

/**
 * `host.ctlEvent`: an event bearing on a control the user edits. Focus leaving it
 * (within the document: a window losing focus keeps the edit guarded) lets a server
 * write held meanwhile win, unless an event carrying it is still pending or in
 * flight; an edit no write met is kept for the event that sends it. A good input
 * (or leaving) releases a deferred `value` write. A composition holds the control.
 * @param {Event} e
 */
function ctlEvent(e) {
    const el = /** @type {Element} */ (e.target);
    if (e.type === 'compositionstart') _composing = el;
    else if (e.type === 'compositionend') _composing = null;
    if (el.nodeType !== 1 || !isCtl(el)) return;
    const leave = e.type === 'focusout';
    if (leave && !el.ownerDocument.hasFocus()) return;
    if ((leave || (e.type === 'input' && !badInput(el))) && _deferred.has(el)) {
        const v = _deferred.get(el);
        _deferred.delete(el);
        if (v == null) el.removeAttribute('value');
        else el.setAttribute('value', v);
        _guardWrote.add(el);
    }
    if (!leave) return;
    const group = ctlGroup(el);
    let wrote = false;
    for (const m of group) if (_guardWrote.delete(m)) wrote = true;
    if (wrote && _connected && !group.some((m) => _owned.has(m) || isPending(m)))
        group.forEach(showDefault);
}

// The user-facing query string carried to the worker for the next reconnect
// after an SPA navigation: the navigated-to page qs plus the connection-level
// `connect()` extras (constant across navigations). The worker replaces the
// previous page's user params with this, preserving the framework `_az_*` keys.
/**
 * @param {string} qs navigated-to page query string (no leading `?`)
 * @returns {string}
 */
function reconnectUserQs(qs) {
    return [qs, _connectQs].filter(Boolean).join('&');
}

/**
 * Perform an SPA navigation. Shared code path for `az-navigate` clicks and
 * `arizona_js:navigate/1,2` effects.
 *
 * `own` is the view transition this navigation was issued under (`null` for
 * none): the one it stamps onto history and the one a patch binds to its reply.
 * Any other pending transition is not this navigation's -- a debounced
 * `transition(push_event)` still waiting for its event, say -- so it is never
 * stamped onto this edge, a patch leaves it waiting (the event still goes out on
 * this page), and a navigate drops it (the page it belongs to is going away, and
 * its event with it).
 *
 * @param {string} path     Path portion (no hash, no query), sent to the server.
 * @param {string} qs       Query string without leading `?`, sent to the server.
 * @param {string} hash     Fragment without leading `#`; used client-side
 *                          to scroll to the target after OP_REPLACE.
 * @param {{replace?: boolean, noscroll?: boolean, fullUrl?: string, kind?: string}} opts
 *   - replace  Use `replaceState` instead of `pushState`. Does not save
 *              outgoing scroll, does not reset scroll.
 *   - noscroll Push only: skip the scroll-to-top/hash after REPLACE.
 *   - fullUrl  Exact URL to write to history (defaults to
 *              `path + '?' + qs + '#' + hash`). Lets the click handler
 *              preserve the original href verbatim.
 *   - kind     `'navigate'` (default, replaces the root view) or `'patch'`
 *              (in-place: the server keeps the view and re-renders it). The
 *              kind is the WS frame verb and is tagged onto the history entry
 *              (`_azNav`) so popstate replays the same mode on back/forward.
 *
 * The navigation's own transition (`own`, from the az-transition attribute or a
 * transition command): on a push it is stamped onto both ends of the new
 * edge -- the outgoing entry's `_azTransitionNext`, the new entry's
 * `_azTransitionPrev` -- so popstate replays it only when traversing this edge.
 * A replace creates no edge: it keeps the replaced entry's stamps.
 * @param {typeof _pendingTransition} [own]
 */
function navigateTo(path, qs, hash, opts, own = null) {
    const kind = opts.kind === 'patch' ? 'patch' : 'navigate';
    const ref = nextRef();
    if (kind === 'navigate' && _pendingTransition?.kind === 'any' && _pendingTransition !== own) {
        armPendingTransition(null);
    }
    const pathAndQs = qs ? `${path}?${qs}` : path;
    const fullUrl = opts.fullUrl || (hash ? `${pathAndQs}#${hash}` : pathAndQs);
    /** @type {{_azTransitionPrev?: typeof _pendingTransition, _azTransitionNext?: typeof _pendingTransition, _azNav?: string, _azIdx?: number}} */
    const navState = {};
    if (kind === 'patch') navState._azNav = 'patch';
    if (opts.replace) {
        // Same position, a different page: the edges into and out of this
        // position are unchanged, so the replaced entry's stamps carry over
        // (Forward into the new page crosses the same edge Back out of it
        // does) and a pending transition stamps nothing -- it animates this
        // swap, not an edge.
        const cur = history.state || {};
        navState._azIdx = _historyIdx;
        if (cur._azTransitionPrev) navState._azTransitionPrev = cur._azTransitionPrev;
        if (cur._azTransitionNext) navState._azTransitionNext = cur._azTransitionNext;
        // Over the page on screen, that page is what the entry held; over another,
        // the entry is new or not as before.
        if (isShownPage(location)) _entryIsNew = true;
        history.replaceState(navState, '', fullUrl);
    } else {
        // One replaceState: saveCurrentScroll stamps scroll, patch tag, index
        // AND the outgoing end of this edge onto the outgoing entry together.
        saveCurrentScroll(kind, own);
        _historyIdx += 1;
        navState._azIdx = _historyIdx;
        if (own) navState._azTransitionPrev = own;
        history.pushState(navState, '', fullUrl);
        _entryIsNew = true;
        if (!opts.noscroll) {
            setPendingScroll({ kind: 'push', hash, patch: kind === 'patch', ref });
        }
    }
    sendNav(kind, path, qs, ref, own);
}

/**
 * Settle the navigate a server frame answers, by the reply ref it carries. The
 * first frame after a reconnect is the resync, which clears the post-close wait
 * instead. Called before the frame is applied, so its own effects -- a redirect
 * re-arming, the new page's push_event -- see the window settled.
 * @param {number|null} ref
 * @param {boolean} resync
 */
function settleNavReplies(ref, resync) {
    if (resync) {
        _navAwaitResync = false;
        return;
    }
    if (ref !== null) _navRefs.delete(ref);
}

/**
 * Take a navigation's scroll and view transition out of the globals, so the resync
 * does not consume them, and return them (`null` for one it does not hold).
 * @param {number} ref
 * @param {typeof _pendingTransition} own
 */
function disarmNav(ref, own) {
    const scroll = _pendingScroll?.ref === ref ? _pendingScroll : null;
    if (scroll) setPendingScroll(null);
    const transition = own !== null && own === _pendingTransition ? own : null;
    if (transition) armPendingTransition(null);
    return { scroll, transition };
}

/**
 * A socket that went away owes no more replies. An open page-swap window waits
 * for the reconnect's resync instead, and a transition waiting for a reply no
 * longer comes would otherwise sit armed until something re-armed it.
 *
 * The last navigate/patch still owed becomes the pending one, sent again once the
 * reconnect has put the page on screen back, whatever the close -- except one a
 * person issued, at a frame the worker could not read: its page loads (the `[2]`
 * handler). One the server
 * failed is never among them: it answers a navigation it could not complete with
 * the full load of its page. One whose reply was lost on this side (a dropped
 * socket, a `pagehide`) may have run already and runs again, so a navigation must
 * be idempotent, as any request. Its scroll and transition leave the globals, so
 * the resync does not consume them.
 */
function dropOwedReplies() {
    const last = [..._navOwed].pop();
    _navOwed.clear();
    if (last) {
        const [ref, { kind, path, qs, href, own, acted }] = last;
        const { scroll, transition } = disarmNav(ref, own);
        // None is pending: a navigation sent on a live socket supersedes the
        // pending one, so an owed one and a pending one never coexist.
        _pendingNav = {
            kind,
            path,
            qs,
            href,
            scroll,
            transition,
            dials: _dials,
            lost: true,
            acted,
        };
    }
    if (_navRefs.size > 0) {
        _navRefs.clear();
        _navAwaitResync = true;
    }
    if (_transitionRef !== null) armPendingTransition(null);
    _owned.clear();
    _ownedRefs.clear();
    dropReplyWaiters();
}

/**
 * Post a navigate/patch frame, tagged with its reply ref and, for the worker, with
 * the page it asks for (the reply that puts it on screen moves the reconnect URL
 * there). On a live socket only: the frame is owed a reply (`_navOwed`), a navigate
 * arms the page-swap window (`_navRefs`), and a patch issued under the pending 'any'
 * transition (`own`) is the frame that transition waits for. A navigation sent now
 * supersedes the pending one.
 *
 * While the socket is down with a reconnect due, nothing is sent: the navigation
 * becomes the pending one, sent once the page on screen is live again
 * (`replayPendingNav`). With no reconnect due (the connection was torn down) it is
 * dropped.
 * @param {'navigate'|'patch'} kind
 * @param {string} path
 * @param {string} qs
 * @param {number} [ref]
 * @param {typeof _pendingTransition} [own]
 * @param {string} [href] the URL of the page asked for (its callers have moved the
 *   address bar there already)
 * @param {boolean|null} [acted] the page had user input when it was issued (see
 *   `_navOwed`); `null` takes it from now, this navigation counting as input
 *   when no server frame is applied
 */
function sendNav(kind, path, qs, ref = nextRef(), own = null, href = location.href, acted = null) {
    _lastNavRef = ref;
    // A load started before it no longer counts as under way: it may have been a
    // download or a 204, which leave the page on screen and which nothing reports.
    pageStayed();
    // A navigation issued outside a server frame after a person acted wins over a
    // load still waiting out the failsafe. Any other does not: answered with a load
    // in turn, that load takes the waiting one's place and deadline, so a loop keeps
    // its pace rather than putting its next load off forever.
    if (acted === null) {
        if (!_inFrame && _userActed) cancelNavLoad();
        acted = _userActed;
    }
    if (!_connected) {
        // Its scroll and transition go with it: the resync must not consume them.
        const { scroll, transition } = disarmNav(ref, own);
        if (!navWaits()) return;
        // Back (or any navigation) to the page on screen: nothing is left to carry,
        // so the pending one is dropped rather than replaced, and its scroll lands
        // here at once.
        if (path === _shownPath && qs === _shownQs) {
            _pendingNav = null;
            shownAgain();
            if (scroll) applyScroll(scroll);
            return;
        }
        _pendingNav = {
            kind,
            path,
            qs,
            href,
            scroll,
            transition,
            dials: _dials,
            lost: false,
            acted,
        };
        return;
    }
    _pendingNav = null;
    _navOwed.set(ref, { kind, path, qs, href, own, acted });
    if (kind === 'navigate') _navRefs.add(ref);
    if (
        own !== null &&
        own === _pendingTransition &&
        own.kind === 'any' &&
        _transitionRef === null
    ) {
        if (kind === 'patch') _transitionRef = ref;
        else armPendingTransition(null);
    }
    workerPost(W_SEND, JSON.stringify([kind, { path, qs }, ref]), {
        ref,
        path,
        qs: reconnectUserQs(qs),
        href,
        base: document.baseURI,
        closes: _closeCount,
    });
}

/**
 * Send the pending navigation, if any, now that the frame proving the page on
 * screen mounted has been applied (its form restore and focus included): in that
 * same apply, so no user event fits between the two. One naming the page on screen
 * is dropped -- that page is what the reconnect mounted. Its scroll and transition
 * are armed again, for the new frame.
 */
function replayPendingNav() {
    const p = _pendingNav;
    if (!p) return;
    _pendingNav = null;
    if (p.path === _shownPath && p.qs === _shownQs) return;
    const ref = nextRef();
    if (p.scroll) setPendingScroll({ ...p.scroll, ref });
    if (p.transition) armPendingTransition(p.transition);
    sendNav(p.kind, p.path, p.qs, ref, p.transition, p.href, p.acted);
}

/** Serve the pending navigation, if any, by a load of the address bar's URL. */
function loadPendingNav() {
    if (_pendingNav === null) return;
    _pendingNav = null;
    leavePage(location.href, true, true);
}

/**
 * Load `url` as a real page. `replace` finishes a navigation already in history
 * -- the server answering the client's own navigate frame with a full load, its
 * entry pushed before asking -- so it must not add a second entry. One that loads
 * the very page that navigation asked for loads the entry itself, keeping its
 * state (`isOwnPage`, `loadEntry`), unless the path is not in the form its route
 * declares: the server redirects that load. A load the server answered a navigation with is bounded
 * (`navLoadDelay`). The URL is resolved now, as
 * `loadPage` resolves it, so a load waiting out the bound goes where it named when
 * asked for, wherever the address bar has moved since.
 *
 * Only an http(s) URL may be loaded. Any other scheme (`javascript:`, `data:`)
 * would run in this page, and the URL can come from a server that echoed a
 * request parameter -- so it is dropped with a warning, never loaded.
 * @param {string} url
 * @param {boolean} [replace]
 * @param {boolean} [recover] a recovery load of the address bar's own URL -- a
 *   pending navigation's fallback, or the resync of a view the page does not hold --
 *   rather than a load an effect or a link asked for
 */
function leavePage(url, replace, recover = false) {
    if (!isWebUrl(url)) return;
    const own = _answeringOwn;
    const u = pageUrl(url);
    const target = u.href;
    const load = () => {
        // A replace finishes a navigation whose entry already names `url`, so the
        // scroll on screen is not that entry's to keep (see _unloadingToOtherPage).
        _unloadingToOtherPage = Boolean(replace);
        _replacingEntry = Boolean(replace);
        const bare = location.href.split('#')[0];
        if (own && isOwnPage(u, own)) {
            // The load answering this page's own navigation, of the page its frame
            // asked for, loads the entry it left history on, not the server's URL: the
            // entry keeps its state (`_azIdx`, the transition edges), its fragment (the
            // frame carries none), which the loaded page scrolls to, and its URL as the
            // link spelled it (`/x?`, whose frame asks for `qs: ''`).
            reloadPage(loadEntry);
        } else if (recover && _entryIsNew && target.split('#')[0] === bare) {
            reloadPage(loadEntry);
        } else if (
            recover &&
            target.split('#')[0] === bare &&
            (target.includes('#') || location.href.includes('#'))
        ) {
            // A recovery load of the address bar's own URL with a fragment cannot go
            // by URL: that is a same-document fragment navigation, which loads
            // nothing. An entry this client stamped (it rewrote its state, so it is no
            // form POST's) reloads, its fragment kept; any other loads the page
            // without its fragment, since a reload would post a form again.
            const st = history.state;
            if (typeof st?._azIdx === 'number' || st?._azScroll) reloadPage();
            else loadPage(target.split('#')[0], replace);
        } else {
            // A load an effect or a link asked for goes by URL, a fragment of the page
            // on screen included (which only scrolls, as the browser does).
            loadPage(target, replace);
        }
    };
    // A load answering a navigation issued with no input while another waits takes its
    // place, keeping its deadline (and its one entry in the record).
    if (_answeringNav && _navLoadTimer !== null) {
        _navLoadNext = load;
        return;
    }
    cancelNavLoad();
    const delay = _answeringNav ? navLoadDelay() : 0;
    if (delay === 0) {
        load();
        return;
    }
    _navLoadNext = load;
    startNavLoadTimer(delay);
}

/**
 * The state of the entry `loadEntry` loads, on its way to the page loaded there: with
 * the URL and the count of entries it belongs to, in sessionStorage.
 */
const ENTRY_KEY = 'arizona:entry';

/**
 * How far from the start of the load the document taking the state may have started. A
 * page with no client leaves the state behind, and nothing in a document says which
 * load made it. Its own start does not count the server's time to answer, so a slow
 * page still takes its state; a long wait at a `beforeunload` prompt, or a retry of a
 * load that failed, loses it.
 */
const ENTRY_MAX_AGE = 5000;

/**
 * Load the page the current entry names, in a document of its own.
 *
 * Entries made by `pushState` share the document they were pushed from, and a reload
 * replaces it for all of them: Back from a loaded page that runs no client (a 404, a
 * plain page) would then only change the address, that page staying on screen. A
 * `location.replace` starts a new document for its entry alone -- unless the entry
 * already has the URL loaded, which Chromium and WebKit take for a reload, judged as
 * the page is replaced. So the entry takes the URL of the page on screen until then,
 * and a load that never replaces that page (a prompt the user cancels, a download)
 * leaves the address naming it.
 *
 * Only for an entry that is new (`_entryIsNew`): one Back or Forward led to would lose
 * its page for good if the user leaves before the load arrives, so it is reloaded.
 *
 * The new document starts with no state, so the state is handed over (`takeEntryState`).
 */
function loadEntry() {
    if (!_entryIsNew) {
        location.reload();
        return;
    }
    const { href } = location;
    const { state, length } = history;
    let shown = (_shownHref || href).split('#')[0];
    // The page on screen itself (a navigate to it the server failed): the entries of
    // other pages behind it share its document too, so it needs another spelling.
    const same = shown === href.split('#')[0];
    if (same) shown += shown.includes('?') ? '&' : '?';
    try {
        sessionStorage.setItem(ENTRY_KEY, JSON.stringify({ href, state, length, at: Date.now() }));
        history.replaceState(state, '', shown);
    } catch {
        // No storage, or Safari's limit on history writes: a reload keeps the state.
        location.reload();
        return;
    }
    _shownAlias = same ? shown : null;
    _unloadingToOtherPage = false;
    _replacingEntry = true;
    location.replace(href);
}

/**
 * Give this page's entry the state `loadEntry` handed over. Whatever is there is
 * dropped otherwise: the page loaded instead may have run no client to take it.
 */
function takeEntryState() {
    try {
        const stored = sessionStorage.getItem(ENTRY_KEY);
        sessionStorage.removeItem(ENTRY_KEY);
        const kept = JSON.parse(stored ?? 'null');
        // Not `timeOrigin`: a sleep or a clock correction leaves it off the wall clock.
        const started = Date.now() - performance.now();
        if (
            kept?.state &&
            history.state === null &&
            kept.href === location.href &&
            kept.length === history.length &&
            Math.abs(started - kept.at) < ENTRY_MAX_AGE
        ) {
            history.replaceState(kept.state, '');
        }
    } catch {
        /* sessionStorage unavailable, or a history write refused -- no state */
    }
}

/** Run `_navLoadNext`, whichever load it is by then, after `delay`. */
function startNavLoadTimer(/** @type {number} */ delay) {
    _navLoadTimer = setTimeout(() => {
        const next = _navLoadNext;
        cancelNavLoad();
        next?.();
    }, delay);
}

/**
 * Whether `u` is the page a navigation frame asked for, named by the server's answer:
 * by what the frame carried (path and query), not by the URL's spelling, since the
 * server builds its answer from those (`/x?` asks for `qs: ''` and comes back as
 * `/x`). Never with a fragment of its own: the frame carries none, so one there is
 * a load the server asked for by URL. And only while the address bar still names
 * that page, the entry a reload would reload.
 * @param {URL} u
 * @param {{path: string, qs: string}} owed
 * @returns {boolean}
 */
function isOwnPage(u, owed) {
    const names = (/** @type {URL | Location} */ l) =>
        l.origin === location.origin && l.pathname === owed.path && l.search.slice(1) === owed.qs;
    return names(u) && u.hash === '' && !u.href.endsWith('#') && names(location);
}

/**
 * Where a `navigate`/`patch` to `u` goes: `'leave'` (another origin, which
 * `pushState` refuses, so it loads as a page), `'hash'` (a new fragment on this
 * page, which only scrolls) or `'server'` (an SPA frame).
 * @param {URL} u
 * @returns {'leave'|'hash'|'server'}
 */
function navRoute(u) {
    if (u.origin !== location.origin) return 'leave';
    if (isFragmentOfPage(u)) return 'hash';
    // The address may spell the page on screen another way.
    if (_shownAlias && u.hash && isShownPage(u) && isShownPage(location)) return 'hash';
    return 'server';
}

/**
 * Run a `navigate`/`patch`, from an effect or an `az-navigate`/`az-patch` click.
 * The URL resolves against the document base, as `pushState` resolves it, so the
 * frame asks the server for the page the address bar will show (`?page=2` on
 * `/users/1/` is `/users/1/?page=2`, and `x` under `<base href="/sub/">` is
 * `/sub/x`). A link to this very URL is a real navigation too; only a new
 * fragment on this page scrolls in place.
 *
 * `transition` (when given) is the view transition this navigation runs under,
 * `null` for none. It becomes `_pendingTransition` only if a frame is sent: a
 * hash jump or a page load has no server reply to wrap, so an intent set there
 * would animate the next unrelated batch. Re-giving the pending one (a
 * transition command's own navigate) keeps it as armed.
 * @param {string} full
 * @param {{replace?: boolean, noscroll?: boolean}} opts
 * @param {'navigate'|'patch'} kind
 * @param {typeof _pendingTransition} [transition]
 */
function navigateEffect(full, opts, kind, transition) {
    const u = pageUrl(full);
    const route = navRoute(u);
    if (route === 'leave') {
        leavePage(full, opts.replace);
        return;
    }
    const hash = u.hash ? u.hash.slice(1) : '';
    if (route === 'hash') {
        if (opts.replace) {
            history.replaceState(history.state, '', u.href);
        } else {
            saveCurrentScroll();
            history.pushState(null, '', u.href);
            _entryIsNew = true;
        }
        if (!opts.noscroll) applyScroll({ kind: 'push', hash });
        return;
    }
    // With no connection (`disconnect()` tore it down, or none was made) nothing
    // would carry the frame: the old page stays on screen, so no entry is pushed.
    if (!_teardown) return;
    // After a deliberate end (`1000`) or a worker that failed to start (which leaves
    // none), or before the page has mounted once, no socket is known to come back to
    // ask: load the page. A worker gone with a reconnect due is a `pagehide`'s.
    if ((_worker || !_reconnectDue) && !_connected && !navWaits()) {
        leavePage(full, opts.replace);
        return;
    }
    if (transition !== undefined && transition !== _pendingTransition) {
        armPendingTransition(transition);
    }
    const qs = u.search ? u.search.slice(1) : '';
    navigateTo(u.pathname, qs, hash, { ...opts, fullUrl: full, kind }, transition ?? null);
}

/**
 * Post a control message to the Worker. No-op if the Worker isn't
 * spawned. The Worker is the authority on transport state -- pre-open
 * `W_SEND` messages are dropped by the Worker itself, so the main
 * thread doesn't gate on `_connected` before posting.
 * @param {number} opcode
 * @param {...*} args
 */
function workerPost(opcode, ...args) {
    if (_worker) _worker.postMessage([opcode, ...args]);
}

/**
 * Send an event to the root view. The target goes out as null and the server
 * resolves it against the root view id it already holds -- see pushEventTo.
 * @param {string} event
 * @param {*} [payload]
 */
export function pushEvent(event, payload) {
    pushEventTo(null, event, payload);
}

/**
 * Send an event to a specific view by id, or to the root view when `view` is
 * null/undefined.
 *
 * A null target is the wire value for "the root view", NOT a missing value: the
 * server maps a non-binary target to the root view id it is already tracking
 * (`arizona_socket:event_target/2`). Resolving it here from the DOM instead
 * would be a guess -- `document.querySelector('[az-view]')` returns the FIRST
 * marker in document order, which is not the root view when the page carries a
 * marker for a component that was never registered as a live view (a ?stateful
 * rendered outside the live tree). Such a guess sends a plausible-looking id the
 * server cannot recognize, and it drops the event; null is always recoverable.
 * @param {string|null|undefined} view
 * @param {string} event
 * @param {*} [payload]
 */
export function pushEventTo(view, event, payload) {
    sendEvent(event, [view ?? null, event, payload]);
}

// Whether this page has already handed the shell its OS-event callback. Module
// scope, and deliberately NOT cleared by disconnect(): the shell's onEvent contract
// is a bare callback with no unregister, so a registration outlives the connection
// that made it and a second connect() would double every OS event forever.
let _osEventBound = false;

/**
 * Save form state for all forms with id attributes. Called on disconnect
 * to preserve user input across reconnections, and again just before the resync
 * replaces the view, to keep what the user typed while disconnected.
 *
 * The values are always the DOM's, so the user's typing is never lost. Only the
 * `az-change` replay is withheld: for the `suspect` forms (see `_replayedForms`),
 * and for a form already saved without it that has not been restored since.
 * @param {Set<string>|null} [suspect]
 */
export function saveFormState(suspect = null) {
    const held = new Map(_savedForms);
    _savedForms.clear();
    // Every hosting document, not just the main one: a view popped out to a PiP
    // window keeps its forms in THAT window's document, and a reconnect has to
    // preserve the user's typing there exactly as it does on the main page.
    for (const doc of allDocs()) {
        doc.querySelectorAll('form[id]').forEach((form) => {
            if (!isForm(form)) return; // an SVG `form` holds no fields
            const data = formFields(
                new FormData(/** @type {HTMLFormElement} */ (form)),
                /** @type {HTMLFormElement} */ (form),
            );
            // Only under a proven name: anything else is app data, which a
            // replay would otherwise run as commands.
            const azChange = (proven('az-change') && form.getAttribute('az-change')) || null;
            // The attribute: a control named `id` is the form's `id` property.
            const id = /** @type {string} */ (form.getAttribute('id'));
            const replay = !suspect?.has(id) && (held.get(id)?.replay ?? true);
            _savedForms.set(id, { fields: data, azChange, replay });
        });
    }
}

/**
 * What the fresh markup of a resync carries again for an element it rebuilds: its
 * id, or its form's id plus its name and position among that form's same-named
 * fields.
 * @typedef {{doc: Document, el: Element, id: string|null, form: string|null,
 *   name: string|null, nth: number}} NodeMark
 */

/**
 * @param {Element} el
 * @returns {NodeMark}
 */
function nodeMark(el) {
    const f = /** @type {HTMLInputElement} */ (el);
    // A <form>'s own `form` is undefined; a <form name> is not one of its fields.
    const owner = isForm(el) ? null : f.form;
    // Attributes, not properties: a control named `id` is its form's `id`.
    const form = owner?.getAttribute('id') || null;
    const name = (owner && f.name) || null;
    let nth = 0;
    if (owner && form && name) {
        nth = [...formControls(owner)]
            .filter((x) => /** @type {any} */ (x).name === name)
            .indexOf(el);
    }
    return { doc: el.ownerDocument, el, id: el.getAttribute('id') || null, form, name, nth };
}

/**
 * The element a `nodeMark` names after the resync: the same node when it was
 * kept (inside a kept az-nodiff element), else the one the fresh markup carries
 * at its place.
 * @param {NodeMark} mark
 * @returns {any}
 */
function findMarked({ doc, el, id, form, name, nth }) {
    // Duck-typed, not `instanceof`: a popped-out (PiP) view's elements belong
    // to another window's constructors.
    /** @type {any} */
    let target = null;
    if (el.isConnected) target = el;
    else if (id) target = doc.getElementById(id);
    if (!target && form && name) {
        const f = doc.getElementById(form);
        if (f && isForm(f)) {
            target =
                [...formControls(f)].filter((/** @type {any} */ x) => x.name === name)[nth] || null;
        }
    }
    return target;
}

/** @typedef {NodeMark & {sel: [number, number, string]|null}} FocusMark */

/**
 * Record each hosting document's focused element before a resync replaces the
 * view (see `nodeMark`). The caret and selection ride along -- restoring values
 * moves the caret to the end.
 * @returns {FocusMark[]}
 */
function captureFocus() {
    /** @type {FocusMark[]} */
    const marks = [];
    for (const doc of allDocs()) {
        const el = doc.activeElement;
        if (!el || el === doc.body || el === doc.documentElement) continue;
        const f = /** @type {HTMLInputElement} */ (el);
        /** @type {[number, number, string]|null} */
        let sel = null;
        try {
            if (typeof f.selectionStart === 'number') {
                sel = [
                    f.selectionStart,
                    /** @type {number} */ (f.selectionEnd),
                    f.selectionDirection || 'none',
                ];
            }
        } catch {}
        marks.push({ ...nodeMark(el), sel });
    }
    return marks;
}

/**
 * Put focus (and the caret) back on the element a `captureFocus` mark names, when
 * the resync replaced it and nothing else took focus in the meantime -- a resync
 * effect that focused another element wins.
 * @param {FocusMark[]} marks
 */
function restoreFocus(marks) {
    for (const mark of marks) {
        const { doc, el, sel } = mark;
        const active = doc.activeElement;
        if (active === el) continue; // untouched: focus and caret survived
        if (active && active !== doc.body && active !== doc.documentElement) continue;
        // A kept node is the same one, but moving it through the parsed fragment
        // detached it, which dropped focus.
        const target = findMarked(mark);
        if (typeof target?.focus !== 'function') continue;
        target.focus({ preventScroll: true });
        if (sel) {
            try {
                target.setSelectionRange(sel[0], sel[1], /** @type {any} */ (sel[2]));
            } catch {}
        }
    }
}

/**
 * Record the nodes holding a fetch in flight or a pending form reset before a
 * reconnect resync replaces the view. The app never chose that re-render, so the
 * request still belongs to the page: `rehomeHeld` moves it onto the node the
 * fresh markup carries at the same place. A navigate is a new page and carries
 * nothing (its old nodes are detached by the time a resync comes).
 * @returns {NodeMark[]}
 */
function captureHeld() {
    return Array.from(heldNodes(), nodeMark);
}

/** @param {NodeMark[]} marks */
function rehomeHeld(marks) {
    for (const mark of marks) {
        if (mark.el.isConnected) continue; // kept: still the holder
        const target = findMarked(mark);
        if (target?.localName === mark.el.localName && target.namespaceURI === mark.el.namespaceURI)
            rehome(mark.el, target);
    }
}

/**
 * Replay the `push_event`s of a restored form's `az-change`, as far as the live
 * `change` listener would run them. A value that does not parse replays nothing;
 * one that parses is read item by item as the interpreter reads it, so an item it
 * skips (a number, a string, a nested list) is skipped here too, and the replay
 * stops at the first item it cannot read (a `null`, a transition of `null`, or a
 * `null` a transition's scan meets) with the push_events before it. Only those two cases warn, once per
 * form, rather than throw: a throw here would leave the forms after it unrestored
 * and the resync frame unfinished (focus, `arizona:connected`, and the pending navigation).
 * @param {HTMLFormElement} form
 * @param {string} formId
 * @param {string} azChange
 */
function replayForm(form, formId, azChange) {
    /** @type {Array<Array<*>>} */
    const events = [];
    try {
        // Fills `events` in order, so what it collected before a bad item stays.
        // Wrapped in the form's `az-transition` as the live listener wraps it.
        replayEvents(withTransitionAttr(form, JSON.parse(azChange)), events);
    } catch (err) {
        const detail = err instanceof Error ? err.message : String(err);
        // Once per form: the value stays bad, and every reconnect would repeat it.
        warnOnce(
            `[arizona] az-change of form #${formId} did not replay as a command list: ${detail}`,
            `az-change-replay:${formId}`,
        );
    }
    if (events.length === 0) return;
    const sent = _eventsSent;
    try {
        executeJS(form, null, events);
    } catch (err) {
        console.error('[arizona] az-change replay of form #%s failed', formId);
        reportCaught(err);
    } finally {
        // Only a form that sent something awaits the acknowledgement, including
        // one whose replay threw after a send: nothing sent cannot crash the view.
        if (_eventsSent !== sent) _replayedForms.add(formId);
    }
}

/**
 * Whether a hidden field of `form` holds another value than the one saved for it.
 * @param {HTMLFormElement} form
 * @param {Object<string, *>} fields
 */
function hiddenDiffer(form, fields) {
    /** @type {Object<string, number>} */
    const seen = Object.create(null);
    for (const field of formControls(form)) {
        const el = /** @type {any} */ (field);
        // Those `restoreFormState` puts back by position, whose count this one shares.
        if (!el.name || !(el.name in fields) || el.multiple) continue;
        if (['file', 'checkbox', 'radio'].includes(el.type)) continue;
        const nth = seen[el.name] || 0;
        seen[el.name] = nth + 1;
        if (el.type !== 'hidden') continue;
        const saved = fields[el.name];
        if ((Array.isArray(saved) ? saved[nth] : saved) !== el.value) return true;
    }
    return false;
}

/**
 * Restore form state after reconnection. Sets field values on matching forms
 * and replays their az-change push_events to sync server state, once: a replayed form is
 * tracked in `_replayedForms` until the server acknowledges the replay.
 *
 * With `onlySeen`, when it cannot be told who typed, hidden and password fields stay as the
 * server rendered them and no az-change is replayed: the page may be another user's by
 * now, whose next submit would carry them. A form whose hidden values the server renders
 * otherwise than they were stays as rendered as a whole: it is about something else now, or
 * a widget (a date picker) wrote them, and the date one sees would not be the one sent.
 * @param {boolean} [onlySeen]
 */
export function restoreFormState(onlySeen = false) {
    for (const [formId, { fields, azChange, replay }] of _savedForms) {
        // Saved from any hosting document, so look in all of them -- a form popped
        // out to a PiP window is not reachable from the main document.
        let form = null;
        for (const doc of allDocs()) {
            const el = doc.getElementById(formId);
            // The id may name an element that is no form now: nothing to restore.
            if (el && isForm(el)) {
                form = el;
                break;
            }
        }
        if (!form) continue;
        const formEl = /** @type {HTMLFormElement} */ (form);
        if (onlySeen && hiddenDiffer(formEl, fields)) continue;
        // A duplicate name (a repeated text input, a checkbox group) was saved as
        // an array. Value-setting fields consume it positionally, so track how many
        // values each name has handed out; checkbox groups match by value instead.
        /** @type {Object<string, number>} */
        const cursor = Object.create(null);
        /** @param {string} name @returns {string|undefined} */
        const nextValue = (name) => {
            const val = fields[name];
            if (!Array.isArray(val)) return /** @type {string} */ (val);
            const i = cursor[name] || 0;
            cursor[name] = i + 1;
            return val[i];
        };
        // Matched by local name, not `instanceof`: a resync re-parses a popped-out
        // (PiP) form in its window's realm, whose constructors are not ours.
        for (const field of formControls(formEl)) {
            const el = /** @type {any} */ (field);
            // As the server rendered it, but its saved value is taken off the list all the
            // same, or a repeated name's others would get the wrong ones.
            const skipped = onlySeen && isUnseen(el);
            if (el.localName === 'input') {
                if (!el.name || el.type === 'file') continue;
                if (skipped && (el.type === 'checkbox' || el.type === 'radio')) continue;
                if (el.type === 'checkbox') {
                    // Check by value membership: a checkbox group saves only the
                    // checked boxes' values, so `name in fields` would tick them all.
                    const val = fields[el.name];
                    el.checked = Array.isArray(val) ? val.includes(el.value) : val === el.value;
                } else if (el.type === 'radio') {
                    el.checked = fields[el.name] === el.value;
                } else if (el.name in fields) {
                    const v = nextValue(el.name);
                    // A readonly field is server-owned -- the user cannot have
                    // typed into it -- so the resync's fresh value stands. Its
                    // saved value is still consumed above, keeping a repeated
                    // name's positions aligned. A hidden input is restored: a
                    // widget (rich text, date picker, tags) may hold the user's
                    // input there, which outweighs a stale server-owned value.
                    // So is a password. Neither is when nobody can tell who typed.
                    if (v !== undefined && !el.readOnly && !skipped) el.value = v;
                }
            } else if (el.localName === 'select') {
                if (!el.name || !(el.name in fields)) continue;
                if (el.multiple) {
                    if (skipped) continue;
                    const val = fields[el.name];
                    const arr = Array.isArray(val) ? val : [val];
                    for (const opt of el.options) opt.selected = arr.includes(opt.value);
                } else {
                    const v = nextValue(el.name);
                    if (v !== undefined && !skipped) el.value = v;
                }
            } else if (el.localName === 'textarea') {
                if (el.name && el.name in fields) {
                    const v = nextValue(el.name);
                    if (v !== undefined && !el.readOnly && !skipped) el.value = v;
                }
            }
        }
        // Only the push_events (see replayEvents): a fetch-only form asks for
        // no acknowledgement, so it never becomes suspect.
        if (replay && azChange && _connected && !onlySeen) replayForm(formEl, formId, azChange);
    }
    _savedForms.clear();
    // The server handles a socket's frames in order, and an event synchronously,
    // so the pong to a ping sent after every replayed event proves they were
    // handled without crashing the view.
    if (_replayedForms.size > 0) workerPost(W_ACK_REPLAY);
}

/**
 * Bootstrap: spawn Worker, set up document-level event delegation for all
 * supported event types, and wire up form submission and drag-and-drop.
 *
 * Returns a `disconnect` function that tears down every listener this call
 * registered and terminates the Worker. Idempotent -- calling it twice is
 * a no-op. Useful for tests that spin Arizona up and down repeatedly, and
 * for host apps that need to shut Arizona down on route change.
 *
 * The connection owns module-level state (the Worker handle, the connected flag,
 * the saved forms), so only one can be live: calling `connect` again retires the
 * previous one first. Left unretired, its Worker would keep a second socket
 * applying ops to the same document, and its `disconnect` -- reading the same
 * module state -- would terminate THIS connection's Worker instead of its own.
 *
 * @param {string} endpoint
 * @param {Object<string, unknown>} [params]
 * @returns {() => void} disconnect
 */
export function connect(endpoint, params = {}) {
    if (_teardown) {
        console.warn('[arizona] connect() called twice; disconnecting the previous connection');
        _teardown();
    }
    const controller = new AbortController();
    const signal = controller.signal;
    const prevScrollRestoration = /** @type {any} */ (history).scrollRestoration;

    // Event delegation on the main document: az-* events, form submit, and
    // drag-and-drop. (requestPip binds the same set on a PiP window's document.)
    // The names the page embedded are the ones the connect frame will carry,
    // known now: the socket's set arrives a round trip after the open, and a
    // click or an HTTP-form submit in between must find its proof.
    bindDocumentEvents(document, signal);
    noteEmbeddedAttrs(signal);
    // Needs no socket, and later it would undo what the user picked meanwhile.
    whenParsed(() => applyChoosers(document), signal);

    // Take over scroll restoration so the browser doesn't scroll to a stale
    // position before OP_REPLACE swaps in the new content. See the block
    // comment above applyScroll for the full model.
    if ('scrollRestoration' in history) history.scrollRestoration = 'manual';

    watchUserInput(window, signal);
    _changed = new WeakSet();
    for (const type of ['input', 'change'])
        document.addEventListener(
            type,
            (e) => _changed.add(/** @type {EventTarget} */ (e.target)),
            {
                capture: true,
                signal,
            },
        );
    document.addEventListener('DOMContentLoaded', undoLateRestore, { signal });
    // Where the Navigation API exists, it says whether the browser's own Back or
    // Forward started a traversal (`userInitiated`), which popstate does not.
    // Every navigate event sets it, so a stale traverse never carries over.
    const navApi = /** @type {any} */ (globalThis).navigation;
    if (navApi?.addEventListener) {
        navApi.addEventListener(
            'navigate',
            (/** @type {any} */ e) => {
                _traverseByUser = e.navigationType === 'traverse' && e.userInitiated === true;
                if (!e.destination?.sameDocument) _leavingState = history.state;
            },
            { signal },
        );
    }

    takeEntryState();
    // The page on screen is the one loaded.
    _shownPath = location.pathname;
    _shownQs = location.search.slice(1);
    _shownHref = location.href;
    _shownAlias = null;
    _entryIsNew = false;
    // Resume the entry index a reload or a full-document return lands on.
    _historyIdx = typeof history.state?._azIdx === 'number' ? history.state._azIdx : 0;

    // 'manual' also switches off the browser's own restore for a full-document
    // load of an existing entry (a reload, a Back with no bfcache), so restore
    // the position its unload stamped onto this entry. A new entry carries no
    // stamp and falls through to the hash (or stays at the top).
    // Once disconnected, a scroll not drawn yet is dropped: the page is the host's again.
    const scrollNextFrame = (/** @type {Parameters<typeof applyScroll>[0]} */ intent) =>
        requestAnimationFrame(() => {
            if (!signal.aborted) applyScroll(intent, 'instant');
        });
    const savedScroll = history.state?._azScroll;
    if (savedScroll) {
        scrollNextFrame({ kind: 'pop', hash: '', saved: savedScroll });
    } else if (location.hash) {
        // On initial load with a URL hash, honor it -- with scrollRestoration
        // set to 'manual', the browser may have skipped or raced its native
        // anchor jump, so we take care of it ourselves.
        scrollNextFrame({ kind: 'push', hash: location.hash.slice(1) });
    }

    // SPA navigation: az-navigate (replace the view) or az-patch (keep the view,
    // re-render in place) -- both boolean attrs on <a>. The path is read from
    // href (hash stripped before sending). az-navigate sends ["navigate", ...]
    // and the server replies OP_REPLACE; az-patch sends ["patch", ...] and the
    // server replies a diff. Scroll resets to top (or #hash) on new nav; opt out
    // with az-noscroll.
    document.addEventListener(
        'click',
        (e) => {
            const me = /** @type {MouseEvent} */ (e);
            // Let the browser handle modifier-key and non-primary clicks (open in
            // new tab/window, etc.) so the link isn't hijacked.
            if (me.button !== 0 || me.ctrlKey || me.metaKey || me.shiftKey || me.altKey) return;
            const el = /** @type {HTMLAnchorElement} */ (
                /** @type {Element} */ (e.target).closest('[az-navigate], [az-patch]')
            );
            // Down with a reconnect due on a mounted page, the click is queued
            // (`sendNav`); otherwise the browser follows the link.
            if (!el || !(_connected || navWaits())) return;
            // An app listener already handled the click, or the browser is meant
            // to open the link elsewhere (`target`) or save it (`download`).
            if (e.defaultPrevented || el.hasAttribute('download')) return;
            const target = el.getAttribute('target');
            if (target && target.toLowerCase() !== '_self') return;
            const href = el.getAttribute('href');
            if (!href) return;
            // Another origin cannot be SPA-navigated (pushState refuses it, and
            // its pathname is not ours to request): the browser follows the link.
            if (el.origin !== location.origin) return;
            const isPatch = el.hasAttribute('az-patch');

            e.preventDefault();

            // az-transition opts this navigation into a view transition. A patch
            // produces a diff (no OP_REPLACE), so its intent is consumed by the
            // first response batch ('any'); a navigate waits for the OP_REPLACE.
            // A plain patch link runs under no transition rather than clearing
            // one: a transition still waiting for its (debounced) event stays on
            // this page, and the patch must not take it from it.
            const t = parseTransitionAttr(el);
            // `el.href` is resolved against the document base, as the browser would.
            navigateEffect(
                el.href,
                { noscroll: el.hasAttribute('az-noscroll') },
                isPatch ? 'patch' : 'navigate',
                t
                    ? { types: t.types, kind: isPatch ? 'any' : 'replace' }
                    : isPatch
                      ? undefined
                      : null,
            );
        },
        { signal },
    );

    // Browser back/forward: send navigate on popstate so the server
    // renders the correct page for the current URL. Restore the saved
    // scroll position (or #hash target) after REPLACE applies.
    window.addEventListener(
        'popstate',
        (e) => {
            // Taken now: the navigate event that set it belongs to this traversal.
            const byUser = navApi?.addEventListener ? _traverseByUser : true;
            _traverseByUser = false;
            _entryIsNew = false;
            const path = location.pathname;
            const qs = location.search ? location.search.slice(1) : '';
            const hash = location.hash ? location.hash.slice(1) : '';
            const saved = e.state?._azScroll || null;
            // Which edge this traversal crossed: going back, the one from the
            // destination to its next entry; going forward, the one into it from
            // its previous entry. An entry with no index has no SPA edge, and a
            // multi-step jump (`history.go(+-2)`) crossed several, so it is not
            // animated at all rather than by whichever edge sits next to the
            // destination (which would differ between the two directions).
            const idx = e.state?._azIdx;
            const hasIdx = typeof idx === 'number';
            const transition = !hasIdx
                ? null
                : idx === _historyIdx - 1
                  ? e.state._azTransitionNext
                  : idx === _historyIdx + 1
                    ? e.state._azTransitionPrev
                    : null;
            if (hasIdx) _historyIdx = idx;
            // Fragment-only change (the page on screen, with no navigation in
            // flight or pending to replace it): a same-page hash jump fires
            // popstate in some browsers, but it needs no server round-trip --
            // just scroll. Mirrors the click handler's same-page fast path so
            // in-page anchors don't trigger a full OP_REPLACE. Needs no
            // connection either, so it runs even while disconnected.
            if (isShownPage(location) && _navOwed.size === 0 && _pendingNav === null) {
                shownAgain();
                applyScroll({ kind: 'pop', hash, saved });
                return;
            }
            // A cross-page Back or Forward is a person: where the Navigation API
            // can tell, only one the browser's own UI started (a script's
            // `history.back()` is not); without it, every traversal counts. A
            // fragment-only one above never does: a script writing `location.hash`
            // or a scroll-spy's history entries are no person.
            if (byUser) _userActed = true;
            // Down with a reconnect due on a mounted page, it is queued like any
            // navigation (`sendNav`). Otherwise no socket is known to come back to
            // serve it, and the browser has already changed the URL: load the URL
            // it now shows, like a disconnected az-navigate click falls through to
            // the browser.
            if (!_connected && !navWaits()) {
                _unloadingToOtherPage = true;
                location.reload();
                return;
            }
            // Replay the same mode the edge was navigated with (tagged `_azNav`),
            // so back/forward over a patch re-patches rather than replacing.
            const navKind = e.state?._azNav === 'patch' ? 'patch' : 'navigate';
            const ref = nextRef();
            setPendingScroll({ kind: 'pop', hash, saved, patch: navKind === 'patch', ref });
            // Replay the transition of the edge just crossed, in either
            // direction; an edge navigated without one stays instant.
            armPendingTransition(transition || null);
            sendNav(navKind, path, qs, ref, transition || null);
        },
        { signal },
    );

    // The WS URL is (re)built at every worker spawn -- the Worker can't access
    // location.*. Framework keys are `_az_`-prefixed so they can't collide with
    // user params or the page's own query string; the user-facing qs is the
    // page's qs plus the connect() extras (server reaches them via
    // arizona_req:params/1). It names the page on screen (`_shownPath`), not a
    // connect-time snapshot nor the address bar: the worker dies on pagehide, and
    // the respawned one must resync the view the restored DOM holds.
    /** @type {Record<string, string>} */
    const stringParams = {};
    for (const k of Object.keys(params)) stringParams[k] = String(params[k]);
    _connectQs = new URLSearchParams(stringParams).toString();
    const buildWsUrl = () => {
        const protocol = location.protocol === 'https:' ? 'wss:' : 'ws:';
        const pagePath = encodeURIComponent(_shownPath);
        const userQs = reconnectUserQs(_shownQs);
        const qs = userQs ? `_az_path=${pagePath}&${userQs}` : `_az_path=${pagePath}`;
        // Native-shell capabilities (Electron/Tauri/...) advertised at the WS
        // handshake so the live process can answer ?capability(...). Absent in a
        // plain browser (no `__arizona_os__`), so capsQs is empty and nothing
        // changes. Rides reconnect because the Worker reuses this URL's search.
        const osCaps = osHost()?.capabilities;
        const capsQs = osCaps ? `&_az_caps=${encodeURIComponent(JSON.stringify(osCaps))}` : '';
        return `${protocol}//${location.host}${endpoint}?${qs}${capsQs}`;
    };

    /** @type {Function|null} */
    let _onmessageHook = null;

    // The page's hooks were mounted, the layout's included, which no frame renders.
    // Per connect(): disconnect() destroys every hook.
    let hooksMounted = false;
    const mountPageHooks = () => {
        hooksMounted = true;
        for (const doc of allDocs()) mountHooks(doc);
    };

    // The worker never started, so no socket will open and no close will ever say so.
    // A bfcache restore is the next try.
    const startFailed = () => {
        _worker?.terminate();
        _worker = null;
        _connected = false;
        _mountProof = null;
        _closeCount++;
        _reconnectDue = false;
        document.documentElement.classList.add('az-disconnected');
        document.documentElement.classList.remove('az-connected');
        // Nothing will carry the pending navigation.
        if (!pageLoading()) loadPendingNav();
        announceDisconnected(null, null, false, null);
    };

    // Spawn the Worker, wire its message handler, and open the socket. Extracted
    // so a bfcache restore (`pageshow`) can re-establish the connection that
    // `pagehide` tore down. `reconnect` flags that spawn: the restored page's
    // DOM already exists with the live state it had at pagehide, so the worker
    // must open with `_az_reconnect=1` -- only that makes the server send the
    // full-page resync (and the first frame restore any saved form state).
    /** @param {boolean} reconnect */
    const spawnWorker = (reconnect) => {
        _reconnectDue = true;
        // Worker is co-located with this script. This static
        // `new Worker(new URL(..., import.meta.url), { type: 'module' })` shape is
        // what bundlers (Vite/Rollup/rolldown) statically detect: Arizona's own
        // build emits the sibling `arizona-worker.min.js` next to
        // `arizona.min.js` and rewrites this reference to it, and a consumer that
        // re-bundles the built client gets the worker auto-emitted,
        // content-hashed, and its URL rewritten (no runtime-string 404).
        /** @type {Worker} */
        let worker;
        try {
            worker = new Worker(new URL('./arizona-worker.js', import.meta.url), {
                type: 'module',
            });
        } catch (err) {
            _reconnectDue = false;
            // Later, so a listener added right after connect() hears it. A timer, not
            // a microtask: a listener that connects again would loop without a pause.
            setTimeout(() => {
                if (!signal.aborted && !_worker) startFailed();
                // Uncaught, as thrown by connect() it would be: the console and
                // `window`'s `error` event get it.
                throw err;
            }, 0);
            return;
        }
        _worker = worker;

        // Any message proves the script ran: the first is `[4]`, a connect attempt.
        let started = false;

        // A Worker that fails to load or throws at top level posts nothing at all.
        worker.onerror = (e) => {
            console.error('[arizona] worker error:', e.message || e);
            if (!started && _worker === worker) startFailed();
        };

        worker.onmessage = (e) => {
            started = true;
            const msg = e.data;
            switch (msg[0]) {
                case 0: {
                    // [0, ops|null, effects|null, firstAfterReconnect, azAttrs|null, ref|null, shown]
                    // A navigate/patch reply that put its page on screen (`shown`,
                    // decided by the worker, which moved its reconnect URL with it)
                    // moves the page on screen -- here, on arrival, ahead of the
                    // mount proof, which compares it with the address bar.
                    const owed = msg[5] === null ? undefined : _navOwed.get(msg[5]);
                    // The reply to an older navigation than the last one issued
                    // navigates nowhere: newer wins.
                    const effects =
                        owed && msg[5] !== _lastNavRef && msg[2]
                            ? withoutNavigations(msg[2])
                            : msg[2];
                    if (owed) {
                        _navOwed.delete(msg[5]);
                        if (msg[6]) {
                            _shownPath = owed.path;
                            _shownQs = owed.qs;
                            _shownHref = owed.href;
                            _shownAlias = null;
                            shownAgain();
                            // A newer navigation went live: a load still waiting
                            // out the failsafe would override it.
                            cancelNavLoad();
                        }
                    }
                    // A navigate's reply is its new view's OP_REPLACE, which proves
                    // that mount too. Only the first proof on a socket is a
                    // connection event: a later one is a navigate on a live socket.
                    let mounted = false;
                    const closes = _closeCount;
                    const firstConnect = _mountProof === 'frame';
                    if (
                        _mountProof === 'frame' ||
                        (_mountProof === 'resync' && msg[3]) ||
                        msg[1]?.some((/** @type {Array<*>} */ op) => op[0] === OP.REPLACE)
                    ) {
                        mounted = _mountProof !== null;
                        _mountProof = null;
                        // A navigate reply's mount keeps its navigation's input.
                        mountSucceeded(owed?.acted === true);
                    }
                    // The app's `az-*` vocabulary, collected by the parse transform
                    // and sent on the connect frame. Delegated BEFORE the ops land,
                    // so a listener exists the moment an element declaring one does.
                    if (msg[4]) noteAzAttrs(msg[4]);
                    if (msg[7] !== undefined) _socketOf = msg[7];
                    if (firstConnect) {
                        // The view came with the page, for this user.
                        _viewOf = _socketOf;
                    } else if (msg[7] !== undefined) {
                        // On arrival: the socket is that user's already, the view not yet.
                        const takes = takesOver(_socketOf);
                        _awaitsRebuild = takes !== 'all';
                        if (_awaitsRebuild) _navEpoch++;
                        if (takes === 'none') loadForAnother();
                    }
                    // Of the socket the frame came on: a transition may apply it later.
                    const viewer = _socketOf;
                    const apply = () => {
                        // A resync replaces the view the DOM holds, by its id. One
                        // naming a view the DOM lacks (the reconnect mounted another
                        // page than the one on screen) has nothing to replace, and applying the rest would leave the old page up,
                        // its events reaching a view that is gone: load the address
                        // bar's URL, the page the user last asked for. It does not
                        // loop: the loaded page holds its own view.
                        if (
                            msg[3] &&
                            msg[1]?.some(
                                (/** @type {Array<*>} */ op) =>
                                    op[0] === OP.REPLACE && findViewRoot(op[1]) === null,
                            )
                        ) {
                            leavePage(location.href, true, true);
                            return;
                        }
                        // A patch-scroll intent lives until its patch's reply: the
                        // frame carrying the patch's ref, which the server sends
                        // even when the patch changed nothing. It scrolls when that
                        // reply carries a diff and is dropped either way; a push
                        // landing first is not the reply and leaves it armed. (A
                        // patch the server degraded to a replace scrolls on its
                        // OP_REPLACE, inside applyOps, like a navigate.)
                        const armedScroll = _pendingScroll;
                        const patchReply =
                            armedScroll?.patch === true &&
                            msg[5] !== null &&
                            msg[5] === armedScroll.ref;
                        // Here, not on arrival: a transition defers this, and the
                        // old DOM stays live (and gated) until the swap is applied.
                        settleNavReplies(msg[5], !!msg[3]);
                        // Before the ops and effects, which may send the event again.
                        settleEventReplies(msg[5]);
                        // The view is another user's now: nothing of the first one's
                        // stays, neither typed values nor kept elements or a fetch.
                        const takes = msg[3] ? takesOver(viewer) : 'none';
                        const carry = takes !== 'none';
                        if (msg[3]) {
                            _backFromCache = false;
                            _viewOf = viewer;
                            if (!carry) {
                                _savedForms.clear();
                                _replayedForms.clear();
                            }
                        }
                        // Re-save what was typed while disconnected: the resync's
                        // OP_REPLACE is about to discard it.
                        if (carry && _savedForms.size > 0) saveFormState();
                        // ...and so is the element being typed into: put focus
                        // and caret back once the values are restored.
                        const focus = msg[3] ? captureFocus() : null;
                        // ...and so are the nodes holding a fetch in flight.
                        const held = takes === 'all' ? captureHeld() : null;
                        _inFrame = true;
                        _applying = msg[5];
                        try {
                            if (msg[1]) applyOps(msg[1], !!msg[3], carry, takes === 'seen');
                            if (msg[3]) rebuilt();
                            // Before the frame's effects, which may fetch again.
                            if (held) rehomeHeld(held);
                            // The first socket to open was a reconnect. Not at its
                            // open: the resync would remount the view's hooks at once.
                            if (mounted && !hooksMounted) {
                                mountPageHooks();
                            }
                            // Identity-checked: an OP_REPLACE in this frame consumed it.
                            if (patchReply && _pendingScroll === armedScroll) {
                                if (msg[1]?.length) applyScroll(armedScroll);
                                setPendingScroll(null);
                            }
                            _applying = null;
                            // A navigation's reply: a load among its effects answers
                            // it, bounded when the page had no user input when it
                            // was issued.
                            _answeringOwn = owed ?? null;
                            _answeringNav = owed !== undefined && !owed.acted;
                            if (effects) applyEffects(effects);
                        } finally {
                            _inFrame = false;
                            _applying = null;
                            _answeringNav = false;
                            _answeringOwn = null;
                        }
                        settleCtls(msg[5]);
                        if (carry) restoreFormState(takes === 'seen');
                        if (focus) restoreFocus(focus);
                        // Here, not after the dispatch below: a transition defers
                        // this, and a listener must see the remounted view.
                        if (mounted) announceConnected(closes);
                        // Last: the page on screen is live, its fields and focus
                        // back. A close since voids it, as it does the announcement.
                        if (mounted && closes === _closeCount) replayPendingNav();
                    };
                    // A pending transition wraps its batch -- ops and effects
                    // together, in order, so the swap and any effect fall inside
                    // one snapshot. 'replace' (navigate) waits for the page-swap
                    // batch, ignoring stray ticks; 'any' (push_event, patch) waits
                    // for the reply to the frame it wraps and is consumed by it
                    // either way, so a reply with no diff cannot leave the intent
                    // dangling onto a later batch.
                    const pt = _pendingTransition;
                    const answers =
                        pt?.kind === 'any' && _transitionRef !== null && msg[5] === _transitionRef;
                    const wrap =
                        pt !== null &&
                        (pt.kind === 'replace' || answers) &&
                        opsMatchTransition(msg[1], pt.kind);
                    if (wrap || answers) armPendingTransition(null);
                    applyFrame(apply, wrap ? { types: pt.types } : null);
                    if (_onmessageHook) {
                        _onmessageHook({
                            data: JSON.stringify({
                                ...(msg[1] ? { o: msg[1] } : {}),
                                ...(msg[2] ? { e: msg[2] } : {}),
                            }),
                        });
                    }
                    break;
                }
                case 1: {
                    // [1, isReconnect]
                    _connected = true;
                    _mountProof = msg[1] ? 'resync' : 'frame';
                    _socketOf = null;
                    document.documentElement.classList.add('az-connected');
                    document.documentElement.classList.remove('az-disconnected');
                    if (!msg[1]) {
                        // Before the hooks, which may choose for themselves.
                        dropRestored();
                        mountPageHooks();
                    }
                    break;
                }
                case 2: {
                    // [2, closeCode, unreadable?, reason?, socketRequestId?]
                    const code = msg[1];
                    // A server crash (not the client's own close on a frame it could
                    // not read) or a refusal closes with the request's ID as its
                    // reason. Any other close names the socket's ID from its connect
                    // frame, when one arrived: every log line of the session has it.
                    const serverCrash =
                        (code === WS_CLOSE_CRASH || code === WS_CLOSE_MOUNT_FAILED) &&
                        msg[2] !== true &&
                        typeof msg[3] === 'string' &&
                        msg[3] !== '';
                    const reasonId =
                        (serverCrash || code === WS_CLOSE_REFUSED) &&
                        typeof msg[3] === 'string' &&
                        msg[3] !== ''
                            ? msg[3]
                            : null;
                    const socketId = typeof msg[4] === 'string' && msg[4] !== '' ? msg[4] : null;
                    const requestId = reasonId ?? socketId;
                    // An attempt that never opened (the socket was not up).
                    const failedAttempt = !_connected;
                    _closeCount++;
                    _connected = false;
                    _mountProof = null;
                    if (code === WS_CLOSE_NORMAL) {
                        _reconnectDue = false;
                        // The server took the page back before ending it: a refused
                        // page's load still waiting its turn is off.
                        if (_navLoadRefused) cancelNavLoad();
                    }
                    // The replies still owed died with the socket: the reconnect
                    // resyncs the page on screen and then sends the last
                    // navigation again (`dropOwedReplies`).
                    dropOwedReplies();
                    // The worker could not read a frame, which may be the owed reply:
                    // asking again could fail forever, so its page loads. Only for a
                    // person: a page that navigates by itself on connect would load
                    // itself forever, where the backoff paces asking again.
                    if (msg[2] === true && _pendingNav?.acted && !pageLoading()) loadPendingNav();
                    // No reconnect follows a deliberate end, and an attempt that
                    // started after the navigation was pended failing without
                    // opening says none will carry it soon: either way it is
                    // served by loading the address bar's URL, as with no socket.
                    if (code === WS_CLOSE_NORMAL) {
                        // The effects the server ended the page with may load
                        // another one, inside a transition once its callback runs.
                        // That load wins: the navigation stays pending, for a
                        // bfcache restore of this page to send.
                        afterTransitions(() => {
                            if (!_reconnectDue && !pageLoading()) loadPendingNav();
                        });
                    } else if (
                        failedAttempt &&
                        _pendingNav !== null &&
                        _dials > _pendingNav.dials &&
                        (!_pendingNav.lost || _dialCapped)
                    ) {
                        loadPendingNav();
                    }
                    document.documentElement.classList.add('az-disconnected');
                    document.documentElement.classList.remove('az-connected');
                    // A crash after the mount needs no reload: the worker's
                    // reconnect remounts the view in place.
                    /** @type {number|null} */
                    let reloadInMs = null;
                    if (code === WS_CLOSE_MOUNT_FAILED) reloadInMs = scheduleMountReload();
                    else if (code === WS_CLOSE_REFUSED) reloadInMs = loadRefused();
                    // A crash before the server acknowledged the last replay may
                    // come from the replayed values: keep them, but restore them
                    // next time without replaying.
                    if (code !== WS_CLOSE_NORMAL) {
                        saveFormState(code === WS_CLOSE_CRASH ? _replayedForms : null);
                    }
                    _replayedForms.clear();
                    // The worker reconnects after any close but a 1000, a deliberate
                    // end; a mount-failure reload still pending brings the page back
                    // after that one too.
                    const willReconnect = code !== WS_CLOSE_NORMAL || _mountReloadTimer !== null;
                    // Once per outage, since the worker's failed reconnect attempts
                    // each report a close too -- and again when this close scheduled a
                    // reload, the app's cue to save state, or changed whether the page
                    // comes back by itself. A 1000 with no outage announces nothing.
                    // A server crash is announced even mid-outage, so every crash
                    // reaches the page with its ID: each socket reports at most one
                    // close, and each upgrade has its own. Any other close names its
                    // socket too, but announces only by the rules above, or every
                    // reconnect attempt that opened would.
                    if (
                        _outage
                            ? reloadInMs !== null || willReconnect !== _willReconnect || serverCrash
                            : code !== WS_CLOSE_NORMAL
                    ) {
                        announceDisconnected(code, reloadInMs, willReconnect, requestId);
                    }
                    break;
                }
                case 3:
                    // [3] -- the server handled the form replay (see W_ACK_REPLAY).
                    _replayedForms.clear();
                    break;
                case 4:
                    // [4, capped] -- the worker started a connect attempt.
                    _dials++;
                    _dialCapped = msg[1] === true;
                    break;
            }
        };

        // Send connect message to Worker, rebuilding the URL from the
        // currently tracked route (see buildWsUrl).
        workerPost(W_CONNECT, buildWsUrl(), reconnect, _closeCount, _hadMount);
    };

    spawnWorker(false);

    // Let the native shell (if any) inject OS events (window focus/blur, capture
    // state, ...) into the ROOT view's normal event handling. The shell calls
    // cb(name, payload); we relay it as an ordinary pushEvent so the view's
    // handle_event/3 sees it like any other event. Registered ONCE PER PAGE -- not
    // per spawnWorker, bfcache restore, or connect(): the shell's listener is
    // persistent and has no unregister, so disconnect() cannot take it back and a
    // second registration would deliver every OS event twice. The callback relays
    // through module state, so it keeps addressing the CURRENT connection. A bare
    // callback is the documented contextBridge/Tauri-listen form (an object of
    // functions can't cross contextBridge).
    if (!_osEventBound) {
        _osEventBound = true;
        osHost()?.onEvent?.((name, payload) => pushEvent(name, payload));
    }

    // window._ws proxy for E2E test compatibility
    if (typeof window !== 'undefined') {
        /** @type {any} */ (window)._ws = {
            get readyState() {
                return _connected ? 1 : 3;
            },
            /** @param {string} data */ send(data) {
                workerPost(W_SEND, data);
            },
            /** @param {number} [code] */ close(code) {
                workerPost(W_CLOSE, code || WS_CLOSE_NORMAL);
            },
            set onmessage(fn) {
                _onmessageHook = fn;
            },
            get onmessage() {
                return _onmessageHook;
            },
        };
    }

    // Stamp the scroll onto the entry being left, so a full-document return to
    // it (reload, Back without bfcache) can restore it at connect -- 'manual'
    // scrollRestoration stops the browser doing it. One write per unload, not
    // per scroll. Both events: Chromium snapshots a reloading entry's state
    // before `pagehide` runs, so only a `beforeunload` write survives a reload,
    // while `pagehide` is the one that fires on every unload (iOS Safari skips
    // `beforeunload`) and sees the last scroll, but may not always write (see
    // _leavingState). Neither listener kept a page out of Chromium's bfcache
    // (checked with its own eligibility report); other engines unverified. A
    // throw (Safari's history-write rate limit) only loses the restore, so it
    // is swallowed rather than allowed to abort the `pagehide` teardown.
    // Only onto the entry of the page on screen: while a navigation's reply is
    // in flight or pending (an outage), the address bar already names the
    // destination, and its entry must not keep the old page's scroll for a
    // reload of it to restore.
    const stampUnloadScroll = () => {
        if (_unloadingToOtherPage) return;
        if (_shownHref && !isShownPage(location)) return;
        try {
            const st = history.state || {};
            history.replaceState(
                { ...st, _azScroll: { x: window.scrollX, y: window.scrollY } },
                '',
            );
        } catch {}
    };
    window.addEventListener(
        'beforeunload',
        () => {
            stampUnloadScroll();
            _leavingState = history.state;
        },
        { signal },
    );
    window.addEventListener('beforeunload', pageLeft, { signal });

    // Back/forward cache: a live WebSocket makes the page ineligible for the
    // bfcache, so tear the worker (and its socket) down when the page is hidden,
    // then re-establish it if the page is later restored from the cache. The
    // close must be synchronous -- by the time `pagehide` fires the socket is
    // still open (precisely why the page would otherwise be excluded), and an
    // async `workerPost(W_CLOSE)` may not run before the page is frozen.
    window.addEventListener(
        'pagehide',
        () => {
            if (_leavingState === undefined || _leavingState === history.state) stampUnloadScroll();
            _leavingState = undefined;
            _unloadingToOtherPage = false;
            // WebKit hands the entry's 'manual' on to the page that takes it over, which
            // may have no client to restore its scroll. Not as the load starts: one the
            // user cancels leaves this page live, and nothing tells of it.
            if (_replacingEntry) history.scrollRestoration = 'auto';
            _replacingEntry = false;
            forgetRefusal();
            pageStayed();
            // A queued keep_alive fetch must not wait for a settle the page may
            // never run.
            flushKeepAlive();
            // Preserve typed form fields first: the pageshow reconnect asks
            // the server for a full resync, whose OP_REPLACE rebuilds the
            // DOM bfcache had preserved -- the same save/restore that
            // covers an abnormal close covers this. With no worker too (it failed
            // to start): the restore spawns one.
            saveFormState();
            _worker?.terminate();
            _worker = null;
            _connected = false;
            _mountProof = null;
            // Same as a close: the owed replies die with the socket.
            dropOwedReplies();
            _replayedForms.clear();
            cancelMountReload();
            cancelNavLoad();
            // Reflect the dropped connection so a bfcache-restored snapshot
            // shows disconnected until `pageshow` reconnects (the worker is
            // killed abruptly, so no [2, closeCode] arrives to do this).
            document.documentElement.classList.remove('az-connected');
            document.documentElement.classList.add('az-disconnected');
        },
        { signal },
    );
    window.addEventListener(
        'pageshow',
        (e) => {
            // Only on a real bfcache restore; a normal load already has a
            // worker. A restore is semantically a reconnect: the DOM exists
            // with evolved live state, so the server must resync it.
            _traverseByUser = false;
            if (e.persisted) {
                _backFromCache = true;
                _entryIsNew = false;
                history.scrollRestoration = 'manual';
            }
            if (e.persisted && !_worker) spawnWorker(true);
        },
        { signal },
    );

    let disconnected = false;
    _teardown = function disconnect() {
        if (disconnected) return;
        disconnected = true;
        _teardown = null;
        controller.abort();
        if (_worker) {
            _worker.terminate();
            _worker = null;
        }
        _connected = false;
        _mountProof = null;
        _outage = false;
        _reconnectDue = false;
        _navOwed.clear();
        _pendingNav = null;
        forgetRefusal();
        _replayedForms.clear();
        cancelMountReload();
        cancelNavLoad();
        setPendingScroll(null);
        _unloadingToOtherPage = false;
        _replacingEntry = false;
        pageStayed();
        armPendingTransition(null);
        _heldFrames = null;
        _frameGen++;
        _navRefs.clear();
        _navAwaitResync = false;
        _owned.clear();
        _ownedRefs.clear();
        dropReplyWaiters();
        _pending = new WeakMap();
        _live = new WeakMap();
        _guardWrote = new WeakSet();
        _deferred = new WeakMap();
        _composing = null;
        _connectQs = '';
        _savedForms.clear();
        _backFromCache = false;
        _awaitsRebuild = false;
        cancelAnotherLoad();
        _viewOf = undefined;
        _socketOf = null;
        closeAllPip();
        unbindDocuments();
        destroyAllHooks();
        // Debounce/throttle timers live in a WeakMap keyed by element and aren't
        // iterable, so they are left to expire: each captured the epoch this
        // bump retires and drops its send, which would otherwise reach the NEXT
        // connection's worker carrying this one's view id.
        _navEpoch++;
        document.documentElement.classList.remove('az-connected');
        document.documentElement.classList.remove('az-disconnected');
        if ('scrollRestoration' in history) {
            /** @type {any} */ (history).scrollRestoration = prevScrollRestoration;
        }
        if (typeof window !== 'undefined') {
            delete (/** @type {any} */ (window)._ws);
        }
    };
    return _teardown;
}

// The shared runtime (delegation, commands, hooks) reaches the socket and the
// history through `host`; this module is what serves a live page.
setHost({
    watchInput: watchUserInput,
    ready: () => _connected,
    // The page on screen: it moves only when a new page goes there, so what was
    // raised on a page a navigate's full-load answer left in place (held back,
    // or cancelled) still lands on it.
    epoch: () => _navEpoch,
    // A navigate's reply is owed: whether it replaces the page is not known yet.
    swapping: () => _navRefs.size > 0,
    sendEvent,
    awaitsReply: (url) => navRoute(pageUrl(url)) === 'server',
    // An 'any' transition armed inside the page-swap window waits for an event
    // the window is about to drop; arming it would only displace the navigate's
    // own transition, which then dies with the dropped event.
    armTransition: (t) => {
        if (t.kind === 'any' && (_navRefs.size > 0 || _navAwaitResync)) return;
        _displaced = _pendingTransition && {
            by: t,
            transition: _pendingTransition,
            ref: _transitionRef,
        };
        armPendingTransition(t);
    },
    keepOrigin,
    carry,
    release,
    unsent,
    holds,
    ctlEvent,
    navigate: navigateEffect,
    leavePage,
    newPage: () => {
        _navEpoch++;
        rebuilt();
    },
});
