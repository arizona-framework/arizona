import { createRequire } from 'node:module';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { catchErrors, expectErrors } from './test-errors.js';
import { embedAttrs } from './test-proofs.js';

// jsdom's own wrapper-to-impl map: a test cannot make a trusted event through the
// DOM API (dispatchEvent always clears `isTrusted`), so it dispatches the impl.
// This reaches into jsdom internals (`lib/generated/idl/webidl2js-api.js`'s
// `implForWrapper`, the impl's `isTrusted` and `_dispatch`), as of the jsdom 31.3.0
// the lockfile pins: a jsdom upgrade may move them.
const { implForWrapper } = createRequire(import.meta.url)(
    'jsdom/lib/generated/idl/webidl2js-api.js',
);

/**
 * A person's input on `target`: a trusted event, as only the browser makes.
 * @param {'pointerdown'|'keydown'|'click'|'input'|'change'} [type]
 * @param {{repeat?: boolean}} [init]
 * @param {Element} [target]
 */
function person(type = 'pointerdown', init = {}, target = document.body) {
    const e =
        type === 'keydown'
            ? new KeyboardEvent(type, { bubbles: true, composed: true, ...init })
            : new Event(type, { bubbles: true, composed: true });
    implForWrapper(e).isTrusted = true;
    implForWrapper(target)._dispatch(implForWrapper(e));
}

// Op codes (must match include/arizona_wire.hrl / include/arizona_effect.hrl).
const OP_REPLACE = 8;
const JS_NAVIGATE = 10;
const JS_RELOAD = 15;
const JS_TRANSITION = 20;
const JS_FETCH = 22;
const JS_PATCH = 24;

// A reconnect resyncs the page on screen -- the view the DOM holds -- and a
// navigation the socket could not carry (issued while it was down, or owed a reply
// the close lost) goes out once that page is live again.

const PAGE = '<main id="page" az-view><button az="0" az-click=\'[0,"bump"]\'></button></main>';
const NEXT = '<main id="next" az-view><p id="x">next</p></main>';

/** @type {any} */
let mod = null;
/**
 * The load `l` made is of the entry's own `url`, its state handed over for the loaded
 * page and the entry named after the page on screen until then.
 */
function expectEntryLoad(/** @type {any} */ l, /** @type {string} */ url, shown = '/start') {
    expect(l.reload).not.toHaveBeenCalled();
    expect(l.replace.mock.calls).toEqual([[`http://localhost:3000${url}`]]);
    const kept = JSON.parse(sessionStorage.getItem('arizona:entry') ?? 'null');
    expect(kept.href).toBe(`http://localhost:3000${url}`);
    expect(kept.state).toEqual(history.state);
    expect(location.href).toBe(`http://localhost:3000${shown}`);
    return kept.state;
}
/** @type {any} */
let mock = null;

/** Mock the Worker + connect(); mirrors the harness in arizona.test.js. */
function setupMockWorker() {
    /** @type {Array<Array<*>>} */
    const posted = [];
    /** @type {any} */
    let onmessage = null;
    let open = false;
    // As the worker keeps them: the navigate/patch frames sent on the open socket
    // (ref -> path).
    /** @type {Map<number, string>} */
    const navRefs = new Map();
    const worker = {
        postMessage: (/** @type {Array<*>} */ d) => {
            posted.push(d);
            if (d[0] === 1 && d[2] && open) navRefs.set(d[2].ref, d[2].path);
        },
        set onmessage(fn) {
            onmessage = fn;
        },
        get onmessage() {
            return onmessage;
        },
        terminate: vi.fn(),
    };
    const OrigWorker = globalThis.Worker;
    globalThis.Worker = /** @type {any} */ (
        function () {
            return worker;
        }
    );
    const unembed = embedAttrs();
    const disconnect = mod.connect('/ws');
    unembed();
    const sent = () => posted.filter((d) => d[0] === 1).map((d) => JSON.parse(d[1]));
    // As the worker reports it: the reply to a navigate/patch frame sent on the open
    // socket put its page on screen unless it navigates again.
    /** @type {(ops: *, effects?: *, resync?: boolean, ref?: number|null) => void} */
    const frame = (ops, effects = null, resync = false, ref = null) => {
        // The transitions here each wrap a navigate.
        const again = (effects ?? []).some((/** @type {Array<*>} */ c) =>
            [JS_NAVIGATE, JS_PATCH, JS_TRANSITION].includes(c[0]),
        );
        const path = ref === null ? undefined : navRefs.get(ref);
        const shown = path !== undefined && navRefs.delete(/** @type {number} */ (ref)) && !again;
        worker.onmessage({ data: [0, ops, effects, resync, null, ref, shown] });
    };
    return {
        posted,
        open: (reconnect = false) => {
            open = true;
            worker.onmessage({ data: [1, reconnect] });
        },
        close: (/** @type {number} */ code) => {
            open = false;
            navRefs.clear();
            worker.onmessage({ data: [2, code] });
        },
        frame,
        /** The worker starts a (re)connect attempt. */
        /** The worker's socket is gone, before the main thread hears of it. */
        setOpen: (/** @type {boolean} */ v) => {
            open = v;
        },
        /** The worker closed the socket on a frame it could not read. */
        unreadable: () => {
            open = false;
            navRefs.clear();
            worker.onmessage({ data: [2, 4500, true] });
        },
        /** A message from the worker, as it is. */
        raw: (/** @type {Array<*>} */ data) => worker.onmessage({ data }),
        dial: (capped = false) => worker.onmessage({ data: [4, capped] }),
        /** A reconnect attempt that starts (at the backoff cap or not) and fails without opening. */
        failAttempt: (capped = false) => {
            worker.onmessage({ data: [4, capped] });
            worker.onmessage({ data: [2, 1006] });
        },
        /** The reconnect's resync: the page on screen, re-rendered. */
        resync: (html = PAGE) => frame([[OP_REPLACE, 'page', html]], null, true),
        sent,
        /** The navigate/patch frames sent so far. */
        navs: () => sent().filter((m) => m[0] === 'navigate' || m[0] === 'patch'),
        restore: () => {
            disconnect();
            globalThis.Worker = OrigWorker;
        },
    };
}

/** A fresh module, connected (and mounted), with the page on screen. */
async function connected() {
    vi.resetModules();
    mod = await import('./arizona.js');
    document.body.innerHTML = PAGE;
    mock = setupMockWorker();
    mock.open();
    mock.frame(null); // the first connect's frame: the view mounted
}

/** Down with a reconnect due. */
async function down() {
    await connected();
    mock.close(1006);
}

const navigate = (/** @type {string} */ path, opts = {}) =>
    mod.applyEffects([[JS_NAVIGATE, path, opts]]);
const events = () =>
    mock.sent().filter((/** @type {Array<*>} */ m) => m[0] !== 'navigate' && m[0] !== 'patch');
const click = () => /** @type {HTMLElement} */ (document.querySelector('button')).click();
/** The URL the reconnect dials, as the worker was last handed it. */
const dialed = () => mock.posted.filter((/** @type {Array<*>} */ d) => d[0] === 0).at(-1)[1];

beforeEach(() => {
    history.replaceState(null, '', '/start');
    vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
    // A new tab's: the client counts its page loads there, and delays them past a bound.
    sessionStorage.clear();
    // Every browser has it, jsdom does not: connect() takes it over only where it exists.
    history.scrollRestoration = 'auto';
});

afterEach(() => {
    if (mock) mock.restore();
    mock = null;
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
    history.replaceState(null, '', '/');
});

describe('a navigation while down', () => {
    it('is not sent, and goes out once the resync puts the page on screen back', async () => {
        await down();
        navigate('/next');
        expect(location.pathname).toBe('/next');
        expect(mock.navs()).toEqual([]);
        // Nothing moves the worker's reconnect URL off the page on screen.
        expect(mock.posted.some((/** @type {Array<*>} */ d) => d[0] === 3)).toBe(false);
        mock.open(true);
        expect(mock.navs()).toEqual([]);
        mock.resync();
        expect(mock.navs()).toEqual([['navigate', { path: '/next', qs: '' }, expect.any(Number)]]);
    });

    it('sends only the last of several, and history keeps them all', async () => {
        await down();
        const len0 = history.length;
        navigate('/a');
        navigate('/b?x=1');
        mod.applyEffects([[JS_PATCH, '/c', {}]]);
        expect(history.length).toBe(len0 + 3);
        mock.open(true);
        mock.resync();
        expect(mock.navs()).toEqual([['patch', { path: '/c', qs: '' }, expect.any(Number)]]);
    });

    it('naming the page on screen is dropped', async () => {
        await down();
        navigate('/next');
        navigate('/start');
        mock.open(true);
        mock.resync();
        expect(mock.navs()).toEqual([]);
    });

    it('goes out in the resync apply, so the window shuts before any user event', async () => {
        await down();
        navigate('/next');
        mock.open(true);
        mock.resync();
        click();
        expect(events()).toEqual([]);
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs()[0][2]);
        expect(document.getElementById('next')).not.toBeNull();
    });

    it('goes out after a resync whose form holds a bad az-change', async () => {
        // A restore that cannot read a form's az-change warns and moves on: the
        // rest of the resync frame, the pending navigation included, still runs.
        vi.spyOn(console, 'warn').mockImplementation(() => {});
        const view =
            '<main id="page" az-view><form id="f" az-change=\'[0,\'><input name="x" value=""></form></main>';
        await connected();
        document.body.innerHTML = view;
        mock.close(1006);
        navigate('/next');
        mock.open(true);
        mock.resync(view);
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/next']);
    });

    it('is superseded by a navigation sent live before the resync', async () => {
        await down();
        navigate('/next');
        mock.open(true);
        navigate('/other');
        mock.resync();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/other']);
    });

    it('from an az-navigate click is queued, not left to the browser', async () => {
        await down();
        const a = document.createElement('a');
        a.setAttribute('az-navigate', '');
        a.setAttribute('href', '/next');
        document.body.appendChild(a);
        const evt = new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 });
        a.dispatchEvent(evt);
        expect(evt.defaultPrevented).toBe(true);
        expect(location.pathname).toBe('/next');
        mock.open(true);
        mock.resync();
        expect(mock.navs()).toEqual([['navigate', { path: '/next', qs: '' }, expect.any(Number)]]);
    });

    it('keeps its scroll for its own reply, not the resync', async () => {
        await down();
        navigate('/next');
        mock.open(true);
        mock.resync();
        expect(window.scrollTo).not.toHaveBeenCalled();
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs()[0][2]);
        expect(window.scrollTo).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    it('keeps its view transition for its own reply, not the resync', async () => {
        const vt = vi.fn((/** @type {any} */ arg) => {
            (typeof arg === 'object' ? arg.update : arg)();
            return { ready: Promise.resolve(), finished: Promise.resolve() };
        });
        /** @type {any} */ (document).startViewTransition = vt;
        vi.stubGlobal('matchMedia', () => ({ matches: false }));
        try {
            await down();
            mod.applyEffects([[JS_TRANSITION, {}, [[JS_NAVIGATE, '/next', {}]]]]);
            mock.open(true);
            mock.resync();
            expect(vt).not.toHaveBeenCalled();
            mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs()[0][2]);
            expect(vt).toHaveBeenCalledOnce();
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('after a deliberate end (1000) loads its URL', async () => {
        await connected();
        mock.close(1000);
        const assign = vi.fn();
        vi.stubGlobal('location', {
            assign,
            href: 'http://localhost/start',
            origin: 'http://localhost',
        });
        navigate('/next');
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(assign).toHaveBeenCalledWith('http://localhost:3000/next');
        expect(mock.navs()).toEqual([]);
    });

    it('a 1000 close with one pending loads the address bar URL', async () => {
        await down();
        navigate('/next');
        mock.open(true);
        const replace = vi.fn();
        const reload = vi.fn();
        vi.stubGlobal('location', { replace, reload, href: 'http://localhost/next' });
        mock.close(1000);
        await Promise.resolve();
        vi.unstubAllGlobals();
        // Loaded by URL: it answers nothing this page sent, so no reload.
        expect(replace).toHaveBeenCalledWith('http://localhost/next');
        expect(reload).not.toHaveBeenCalled();
    });

    it('is cleared by disconnect(), which leaves nothing to run', async () => {
        await down();
        navigate('/next');
        mock.restore();
        history.replaceState(null, '', '/start');
        mock = setupMockWorker();
        mock.open();
        mock.frame(null);
        expect(mock.navs()).toEqual([]);
    });
});

// Until the page has mounted once nothing proves a socket will ever open (a proxy
// that never upgrades), so a navigation is served as with no socket at all: the
// page it names loads, and a link is left to the browser.
describe('a navigation before the page has mounted', () => {
    /** The page, connecting: never opened, or opened and closed before a mount. */
    async function unmounted(opened) {
        vi.resetModules();
        mod = await import('./arizona.js');
        document.body.innerHTML = PAGE;
        mock = setupMockWorker();
        if (opened) {
            mock.open();
            mock.close(1006);
        }
    }
    /** Stub location around `fn`, returning the loads it asked for. */
    async function loads(fn) {
        const assign = vi.fn();
        const replace = vi.fn();
        const reload = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', {
            assign,
            replace,
            reload,
            origin,
            href,
            pathname,
            search,
            hash,
        });
        try {
            fn();
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        return { assign, replace, reload };
    }

    for (const opened of [false, true]) {
        const when = opened ? 'opened and closed' : 'never opened';
        it(`loads the page of a navigate effect (socket ${when})`, async () => {
            await unmounted(opened);
            const { assign } = await loads(() => navigate('/next'));
            expect(assign).toHaveBeenCalledWith('http://localhost:3000/next');
            expect(location.pathname).toBe('/start');
            mock.open(opened);
            mock.frame(opened ? [[OP_REPLACE, 'page', PAGE]] : null, null, opened);
            expect(mock.navs()).toEqual([]);
        });

        it(`leaves an az-navigate click to the browser (socket ${when})`, async () => {
            await unmounted(opened);
            const a = document.createElement('a');
            a.setAttribute('az-navigate', '');
            a.setAttribute('href', '/next');
            document.body.appendChild(a);
            const evt = new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 });
            a.dispatchEvent(evt);
            expect(location.pathname).toBe('/start');
            expect(mock.navs()).toEqual([]);
            // Left alone: the browser follows the link.
            expect(evt.defaultPrevented).toBe(false);
        });

        it(`reloads on a cross-page popstate (socket ${when})`, async () => {
            await unmounted(opened);
            history.pushState(null, '', '/other');
            const { reload } = await loads(() =>
                window.dispatchEvent(new PopStateEvent('popstate', { state: null })),
            );
            expect(reload).toHaveBeenCalledOnce();
        });
    }
});

// A reconnect attempt that started after a navigation was pended and fails without
// opening says the socket will not carry it soon (an upgrade-only outage: an auth
// gate halting the upgrade): the navigation runs as with no socket, a load of its
// URL, leaving the page the user was already leaving.
describe('a pending navigation whose next reconnect attempt fails', () => {
    /** Stub location around `fn`, returning the loads it asked for. */
    async function loads(fn) {
        const assign = vi.fn();
        const replace = vi.fn();
        const reload = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', {
            assign,
            replace,
            reload,
            origin,
            href,
            pathname,
            search,
            hash,
        });
        try {
            fn();
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        return { assign, replace, reload, href };
    }

    it('waits while the attempt in flight when it was pended fails, loads on the next', async () => {
        await down();
        mock.dial(); // an attempt starts...
        navigate('/next'); // ...the navigation is pended while it is in flight...
        let l = await loads(() => mock.close(1006)); // ...and that attempt fails
        expect(l.replace).not.toHaveBeenCalled();
        expect(l.reload).not.toHaveBeenCalled();
        l = await loads(() => mock.failAttempt());
        expect(l.replace).toHaveBeenCalledWith(l.href);
        expect(l.href).toContain('/next');
    });

    it('loads for a click and a popstate alike', async () => {
        let l;
        // A click.
        history.replaceState(null, '', '/start');
        await down();
        const a = document.createElement('a');
        a.setAttribute('az-navigate', '');
        a.setAttribute('href', '/next');
        document.body.appendChild(a);
        a.dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 }));
        l = await loads(() => mock.failAttempt());
        expect(l.replace).toHaveBeenCalledOnce();
        mock.restore();
        // A popstate.
        history.replaceState(null, '', '/start');
        await down();
        history.pushState(null, '', '/other');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        l = await loads(() => mock.failAttempt());
        expect(l.replace).toHaveBeenCalledOnce();
    });

    it('a lost reply loads only once an attempt at the backoff cap fails', async () => {
        // A reply lost to an ordinary restart: the user issued nothing while down,
        // so the server gets the whole backoff to come back before the page loads.
        await connected();
        navigate('/next');
        let l = await loads(() => mock.close(1006));
        l = await loads(() => mock.failAttempt());
        expect(l.replace).not.toHaveBeenCalled();
        expect(l.reload).not.toHaveBeenCalled();
        l = await loads(() => mock.failAttempt());
        expect(l.replace).not.toHaveBeenCalled();
        expect(l.reload).not.toHaveBeenCalled();
        l = await loads(() => mock.failAttempt(true));
        expect(l.replace).toHaveBeenCalledWith(l.href);
    });

    it('a pending navigation to page#fragment loads its entry, where its URL alone would only scroll', async () => {
        // `location.replace` of the address bar's own URL with its fragment is a
        // same-document fragment navigation, which loads nothing.
        await down();
        navigate('/next#sec');
        mock.dial();
        const l = await loads(() => mock.failAttempt());
        expect(expectEntryLoad(l, '/next#sec')._azIdx).toBe(1);
    });

    it('an attempt that opens and closes before its mount proof loads nothing', async () => {
        // It opened: the socket is carrying traffic again, so the navigation waits
        // for the next attempt rather than loading.
        await down();
        navigate('/next');
        mock.dial(true);
        const l = await loads(() => {
            mock.open(true);
            mock.close(1006);
        });
        expect(l.replace).not.toHaveBeenCalled();
        expect(l.reload).not.toHaveBeenCalled();
    });

    it('does not load when the attempt opens: the navigation goes out after the resync', async () => {
        await down();
        navigate('/next');
        mock.dial();
        const l = await loads(() => {
            mock.open(true);
            mock.resync();
        });
        expect(l.replace).not.toHaveBeenCalled();
        expect(l.reload).not.toHaveBeenCalled();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/next']);
    });
});

// Back (or any navigation) to the page on screen while a navigation is pending
// leaves nothing to carry: the pending one is dropped, so no failed attempt loads it.
describe('a navigation back to the page on screen while one is pending', () => {
    /** Stub location around `fn`, returning the loads it asked for. */
    async function loads(fn) {
        const replace = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', {
            replace,
            assign: vi.fn(),
            reload: vi.fn(),
            origin,
            href,
            pathname,
            search,
            hash,
        });
        try {
            fn();
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        return replace;
    }

    for (const [name, pend] of [
        ['issued while down', () => navigate('/next')],
        ['whose reply a close lost', () => undefined],
    ]) {
        it(`drops the pending one ${name}`, async () => {
            await connected();
            if (name.startsWith('whose')) navigate('/next');
            mock.close(1006);
            pend();
            history.back();
            await vi.waitFor(() => expect(location.pathname).toBe('/start'));
            expect(await loads(() => mock.failAttempt(true))).not.toHaveBeenCalled();
            mock.open(true);
            mock.resync();
            expect(
                mock.navs().filter((/** @type {Array<*>} */ m) => m[1].path === '/next').length,
            ).toBe(name.startsWith('whose') ? 1 : 0);
        });
    }
});

// A crash (4500) that loses a navigation is a mount failure's (4501): the view's
// reaction to it may be what crashed, so it is dropped and the counted, delayed
// load of the lost navigation's page decides -- kept past the resync of the page on
// screen, and in the failsafe delay once it recurs. Only a navigation to the page on
// screen's own path (a navigate or a patch, whatever its query) is dialed instead:
// the same route and layouts, its fresh mount restoring the typed fields.
// The server answers a navigation it ran and could not complete (its mount failed,
// the view crashed reacting to it, a middleware raised) with the full load of its
// page, then closes 4500. A navigation still owed a reply at a close is one it never
// ran, so it goes out again once the page on screen is live.
describe('a navigation and a crash', () => {
    // The loads here answer navigations issued with no input: each test starts with
    // an empty record, so none waits out the bound another test filled.
    beforeEach(() => sessionStorage.removeItem('arizona:nav-loads'));

    /** Run `fn` with `location` stubbed, returning the loads it asked for. */
    async function loads(/** @type {() => void | Promise<void>} */ fn) {
        const reload = vi.fn();
        const replace = vi.fn();
        const assign = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', {
            reload,
            replace,
            assign,
            origin,
            href,
            pathname,
            search,
            hash,
        });
        try {
            await fn();
            await Promise.resolve();
        } finally {
            vi.unstubAllGlobals();
        }
        return {
            reload,
            replace,
            assign,
            count: reload.mock.calls.length + replace.mock.calls.length + assign.mock.calls.length,
        };
    }

    for (const code of [4500, 4501]) {
        it(`one still owed a reply at a ${code} goes out again after the resync`, async () => {
            vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
            await connected();
            navigate('/next');
            mock.close(code);
            mock.open(true);
            const l = await loads(() => {
                mock.resync();
                vi.advanceTimersByTime(60000);
            });
            // The resync's mount cancels a 4501's reload of the page on screen.
            expect(l.count).toBe(0);
            expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual([
                '/next',
                '/next',
            ]);
        });
    }

    it('one a person issued loads its page when a frame could not be read', async () => {
        // Its reply may be that frame, and asking again could fail forever.
        await connected();
        person();
        navigate('/next');
        const l = await loads(() => mock.unreadable());
        expect(l.count).toBe(1);
        expect(l.replace).toHaveBeenCalledWith(expect.stringMatching(/\/next$/));
        mock.open(true);
        mock.resync();
        expect(mock.navs()).toHaveLength(1);
    });

    for (const code of [1006, 4500]) {
        it(`one a person issued goes out again after a ${code} of the server's or the network's`, async () => {
            await connected();
            person();
            navigate('/next');
            const l = await loads(() => mock.close(code));
            expect(l.count).toBe(0);
            mock.open(true);
            mock.resync();
            expect(mock.navs()).toHaveLength(2);
        });
    }

    it('one nobody acted on goes out again after an unreadable frame, loading nothing', async () => {
        // A page that navigates by itself on connect would load itself forever.
        await connected();
        navigate('/next');
        const l = await loads(() => mock.unreadable());
        expect(l.count).toBe(0);
        mock.open(true);
        mock.resync();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual([
            '/next',
            '/next',
        ]);
    });

    it('a page load already under way wins over one an unreadable frame lost', async () => {
        await connected();
        person();
        navigate('/next');
        const l = await loads(async () => {
            navigate('/other', { full: true });
            await Promise.resolve(); // a load starts in a microtask
            mock.unreadable();
        });
        expect(l.count).toBe(1);
        expect(l.assign).toHaveBeenCalledWith(expect.stringMatching(/\/other$/));
    });

    it('typed fields are kept across an unreadable frame', async () => {
        const view = '<main id="page" az-view><form id="f"><input name="t" value=""></form></main>';
        const field = () => /** @type {HTMLInputElement} */ (document.querySelector('input'));
        await connected();
        document.body.innerHTML = view;
        field().value = 'typed';
        mock.unreadable();
        mock.open(true);
        mock.resync(view);
        expect(field().value).toBe('typed');
    });

    it('with nothing owed, an unreadable frame loads nothing', async () => {
        await connected();
        person();
        const l = await loads(() => mock.unreadable());
        expect(l.count).toBe(0);
    });

    it('a patch owed a reply a crash lost goes out again too, its typed fields kept', async () => {
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><form id="f"><input name="t" value=""></form></main>';
        /** @type {HTMLInputElement} */ (document.querySelector('input')).value = 'typed';
        mod.applyEffects([[JS_PATCH, '/start?b=1', {}]]);
        mock.close(4500);
        mock.open(true);
        mock.resync('<main id="page" az-view><form id="f"><input name="t" value=""></form></main>');
        expect(mock.navs().map((/** @type {Array<*>} */ m) => [m[0], m[1]])).toEqual([
            ['patch', { path: '/start', qs: 'b=1' }],
            ['patch', { path: '/start', qs: 'b=1' }],
        ]);
        expect(/** @type {HTMLInputElement} */ (document.querySelector('input')).value).toBe(
            'typed',
        );
        // Not on screen until its reply says so: the bfcache respawn dials /start.
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        expect(dialed()).not.toContain('b=1');
    });

    it('one the server answers with a full load loads its page once, keeping its entry', async () => {
        // The load names the address bar's page: its entry's state (`_azIdx`, the
        // transition edges) goes to the loaded page.
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        const l = await loads(() =>
            mock.frame(null, [[JS_NAVIGATE, '/next', { full: true, replace: true }]], false, ref),
        );
        expect(l.count).toBe(1);
        expect(expectEntryLoad(l, '/next')._azIdx).toBe(1);
    });

    describe('the load of its entry', () => {
        const asksFor = async (/** @type {string} */ path) => {
            await connected();
            navigate(path);
        };
        const answer = (url = '/next', opts = {}) =>
            loads(() =>
                mock.frame(
                    null,
                    [[JS_NAVIGATE, url, { full: true, ...opts }]],
                    false,
                    mock.navs().at(-1)[2],
                ),
            );
        const fire = (/** @type {string} */ type, persisted = false) =>
            window.dispatchEvent(new PageTransitionEvent(type, { persisted }));

        it('is a reload once the page came back from the cache', async () => {
            await asksFor('/next');
            // Left, and restored, with the entry there before.
            fire('pagehide', true);
            fire('pageshow', true);
            mock.open(true);
            mock.resync();
            const l = await answer();
            expect(l.reload).toHaveBeenCalledOnce();
            expect(l.replace).not.toHaveBeenCalled();
        });

        // The entry is named after the page on screen meanwhile.
        it("keeps that page's scroll, for one that leaves it on screen", async () => {
            await asksFor('/next');
            expectEntryLoad(await answer('/next', { replace: true }), '/next');
            window.dispatchEvent(new Event('beforeunload'));
            expect(history.state?._azScroll).toBeDefined();
        });

        // WebKit gives the entry's to the page that takes it over.
        for (const [what, url, opts, left] of /** @type {Array<[string, string, any, string]>} */ ([
            ['its own page', '/next', {}, 'auto'],
            ['another page in its place', '/login', { replace: true }, 'auto'],
            ['another page in an entry of its own', '/login', {}, 'manual'],
        ]))
            it(`leaves the scroll restoration '${left}' to ${what}, as this one goes`, async () => {
                await asksFor('/next');
                await answer(url, opts);
                // It may still be cancelled, and this page stays.
                expect(history.scrollRestoration).toBe('manual');
                fire('pagehide', true);
                expect(history.scrollRestoration).toBe(left);
                fire('pageshow', true);
                expect(history.scrollRestoration).toBe('manual');
            });

        it('is no longer under way once another page is shown', async () => {
            await asksFor('/next');
            await answer();
            navigate('/c');
            mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]);
            fire('pagehide');
            expect(history.scrollRestoration).toBe('manual');
        });
    });

    it('one whose entry state cannot be handed over reloads the entry, which keeps it', async () => {
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        const set = vi.spyOn(Storage.prototype, 'setItem').mockImplementation(() => {
            throw new Error('denied');
        });
        try {
            const l = await loads(() =>
                mock.frame(null, [[JS_NAVIGATE, '/next', { full: true }]], false, ref),
            );
            // The handover was tried: this is its fallback.
            expect(set).toHaveBeenCalledWith('arizona:entry', expect.any(String));
            expect(l.reload).toHaveBeenCalledOnce();
            expect(l.count).toBe(1);
        } finally {
            set.mockRestore();
        }
        expect(location.pathname).toBe('/next');
        expect(history.state._azIdx).toBe(1);
    });

    /** Answer the last navigation with the full load of `url`. */
    const answered = (/** @type {string} */ url) =>
        loads(() =>
            mock.frame(
                null,
                [[JS_NAVIGATE, url, { full: true, replace: true }]],
                false,
                mock.navs().at(-1)[2],
            ),
        );

    it('a full load answering a Back reloads its entry, which was there before', async () => {
        await connected();
        navigate('/next');
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, false, mock.navs()[0][2]);
        history.back();
        await vi.waitFor(() => expect(mock.navs().length).toBe(2));
        const l = await answered('/start');
        expect(l.reload).toHaveBeenCalledOnce();
        expect(l.count).toBe(1);
        expect(location.pathname).toBe('/start');
        expect(sessionStorage.getItem('arizona:entry')).toBe(null);
    });

    it('a full load answering a replace navigation loads its entry', async () => {
        await connected();
        mod.applyEffects([[JS_NAVIGATE, '/next', { replace: true }]]);
        // Until then the entry names what it held: the page on screen.
        expectEntryLoad(await answered('/next'), '/next');
    });

    it('a full load answering a replace of the entry a Back led to reloads it', async () => {
        await connected();
        navigate('/next');
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, false, mock.navs()[0][2]);
        history.back();
        await vi.waitFor(() => expect(mock.navs().length).toBe(2));
        // The page on screen is still /next: its name is not what the entry held.
        mod.applyEffects([[JS_NAVIGATE, '/other', { replace: true }]]);
        const l = await answered('/other');
        expect(l.reload).toHaveBeenCalledOnce();
        expect(location.pathname).toBe('/other');
    });

    it('a cancelled load of the page on screen leaves an address that still names it', async () => {
        await connected();
        navigate('/start');
        expectEntryLoad(await answered('/start'), '/start', '/start?');
        const sent = mock.navs().length;
        navigate('#a');
        expect(location.href).toBe('http://localhost:3000/start?#a');
        navigate('/start#b');
        history.back();
        await vi.waitFor(() => expect(location.hash).toBe('#a'));
        history.back();
        await vi.waitFor(() => expect(location.href).toBe('http://localhost:3000/start?'));
        history.back();
        await vi.waitFor(() => expect(location.href).toBe('http://localhost:3000/start'));
        expect(mock.navs().length).toBe(sent);
    });

    it('a full load answering a navigation to page#fragment loads its entry too', async () => {
        // The frame carries no fragment, so the answer names the page without it: the
        // entry keeps it and the loaded page scrolls there.
        await connected();
        navigate('/next#sec');
        const ref = mock.navs()[0][2];
        const l = await loads(() =>
            mock.frame(null, [[JS_NAVIGATE, '/next', { full: true, replace: true }]], false, ref),
        );
        expectEntryLoad(l, '/next#sec');
    });

    it('a full load answering a navigation to page? loads its entry too', async () => {
        // An empty query is part of the page the entry names, but the frame asks for
        // `qs: ''`, so the server's answer names the page without the `?`: what the
        // frame asked for decides, not the URL's spelling.
        await connected();
        navigate('/next?');
        const ref = mock.navs()[0][2];
        expect(location.href).toBe('http://localhost:3000/next?');
        const l = await loads(() =>
            mock.frame(null, [[JS_NAVIGATE, '/next', { full: true, replace: true }]], false, ref),
        );
        expectEntryLoad(l, '/next?');
    });

    it('a full load of its page inside a view transition in the reply loads its entry too', async () => {
        // The transition runs the load in its update callback, after the reply has
        // been applied: it still answers that reply's navigation.
        await connected();
        /** @type {Array<() => void>} */
        const updates = [];
        /** @type {any} */ (document).startViewTransition = (/** @type {() => void} */ fn) => {
            updates.push(fn);
        };
        try {
            navigate('/next');
            const ref = mock.navs()[0][2];
            mock.frame(
                null,
                [[JS_TRANSITION, {}, [JS_NAVIGATE, '/next', { full: true }]]],
                false,
                ref,
            );
            expect(updates.length).toBe(1);
            const l = await loads(() => updates[0]());
            expectEntryLoad(l, '/next');
            expect(l.count).toBe(1);
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('a full load answering a navigation to another query of its page replaces the entry', async () => {
        // The query is part of the page the frame asked for: `?a=2` is another page.
        await connected();
        navigate('/next?a=1');
        const ref = mock.navs()[0][2];
        const l = await loads(() =>
            mock.frame(
                null,
                [[JS_NAVIGATE, '/next?a=2', { full: true, replace: true }]],
                false,
                ref,
            ),
        );
        expect(l.reload).not.toHaveBeenCalled();
        expect(l.replace).toHaveBeenCalledWith('http://localhost:3000/next?a=2');
    });

    it('a full load of its page once the address bar names another goes by URL', async () => {
        // The entry on screen now is not the one the navigation pushed.
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        history.replaceState(history.state, '', '/moved');
        const l = await loads(() =>
            mock.frame(null, [[JS_NAVIGATE, '/next', { full: true, replace: true }]], false, ref),
        );
        expect(l.reload).not.toHaveBeenCalled();
        expect(l.replace).toHaveBeenCalledWith('http://localhost:3000/next');
    });

    it('a full load answering a navigation under a <base href> loads its entry', async () => {
        // The frame asks for the page the base resolves the link to, `/sub/x`.
        await connected();
        const base = document.createElement('base');
        base.setAttribute('href', '/sub/');
        document.head.appendChild(base);
        try {
            navigate('x');
            const ref = mock.navs()[0][2];
            expect(mock.navs()[0][1]).toEqual({ path: '/sub/x', qs: '' });
            const l = await loads(() =>
                mock.frame(
                    null,
                    [[JS_NAVIGATE, '/sub/x', { full: true, replace: true }]],
                    false,
                    ref,
                ),
            );
            expectEntryLoad(l, '/sub/x');
            expect(l.count).toBe(1);
        } finally {
            base.remove();
        }
    });

    it("a full load a reply's fetch response asks for is not bounded", async () => {
        // The navigation was issued with no input, but the fetch's response is no
        // reply to it: its load starts at once, past a full record, and counts nothing.
        await connected();
        const full = JSON.stringify(Array(10).fill({ t: Date.now(), slow: false }));
        sessionStorage.setItem('arizona:nav-loads', full);
        navigate('/next');
        const ref = mock.navs()[0][2];
        /** @type {(r: *) => void} */
        let resolve = () => {};
        const pending = new Promise((r) => {
            resolve = r;
        });
        vi.stubGlobal(
            'fetch',
            vi.fn(() => pending),
        );
        mock.frame(null, [[JS_FETCH, '/api', { method: 'post' }]], false, ref);
        vi.unstubAllGlobals();
        const l = await loads(async () => {
            resolve({
                ok: true,
                status: 200,
                url: 'http://localhost:3000/api',
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () =>
                    Promise.resolve(
                        JSON.stringify({ e: [[JS_NAVIGATE, '/login', { full: true }]] }),
                    ),
            });
            await new Promise((r) => setTimeout(r, 0));
            await new Promise((r) => setTimeout(r, 0));
        });
        expect(l.assign).toHaveBeenCalledExactlyOnceWith('http://localhost:3000/login');
        expect(sessionStorage.getItem('arizona:nav-loads')).toBe(full);
    });

    it("a full load of its page a reply's fetch response asks for goes by URL", async () => {
        // A fetch's response is no reply to the navigation: its loads go by URL,
        // unbounded, whatever page the address bar names when it lands.
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        /** @type {(r: *) => void} */
        let resolve = () => {};
        const pending = new Promise((r) => {
            resolve = r;
        });
        vi.stubGlobal(
            'fetch',
            vi.fn(() => pending),
        );
        mock.frame(null, [[JS_FETCH, '/api', { method: 'post' }]], false, ref);
        vi.unstubAllGlobals();
        const l = await loads(async () => {
            resolve({
                ok: true,
                status: 200,
                url: 'http://localhost:3000/api',
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () =>
                    Promise.resolve(
                        JSON.stringify({ e: [[JS_NAVIGATE, '/next', { full: true }]] }),
                    ),
            });
            await new Promise((r) => setTimeout(r, 0));
            await new Promise((r) => setTimeout(r, 0));
        });
        expect(l.reload).not.toHaveBeenCalled();
        expect(l.assign).toHaveBeenCalledExactlyOnceWith('http://localhost:3000/next');
    });

    it('a full navigate to a fragment of the page on screen goes by URL, as the browser does', async () => {
        await connected();
        const l = await loads(() => navigate('/start#sec', { full: true }));
        expect(l.reload).not.toHaveBeenCalled();
        expect(l.assign).toHaveBeenCalledWith('http://localhost:3000/start#sec');
    });

    it('a full load a reply answers with to a fragment of its own page goes by URL', async () => {
        // Only the answer naming the pushed URL itself reloads the entry.
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        const l = await loads(() =>
            mock.frame(null, [[JS_NAVIGATE, '/next#x', { full: true, replace: true }]], false, ref),
        );
        expect(l.reload).not.toHaveBeenCalled();
        expect(l.replace).toHaveBeenCalledWith('http://localhost:3000/next#x');
    });

    it('an app full navigate to the address bar URL loads it by URL, never a reload', async () => {
        // It answers no navigation this page sent: on an entry a form POST made, a
        // reload would post the form again.
        await connected();
        const l = await loads(() => navigate(location.href, { full: true }));
        expect(l.reload).not.toHaveBeenCalled();
        expect(l.assign).toHaveBeenCalledWith(location.href);
    });

    it('a full load of another page than the address bar names replaces the entry', async () => {
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        const l = await loads(() =>
            mock.frame(null, [[JS_NAVIGATE, '/login', { full: true, replace: true }]], false, ref),
        );
        expect(l.count).toBe(1);
        expect(l.replace).toHaveBeenCalledWith('http://localhost:3000/login');
    });

    it('after a load the user cancelled, an unload stamps scroll again once a page is shown', async () => {
        await connected();
        navigate('/next');
        await loads(() =>
            mock.frame(
                null,
                [[JS_NAVIGATE, '/login', { full: true, replace: true }]],
                false,
                mock.navs()[0][2],
            ),
        );
        // Cancelled: the page stays. An unload now would stamp the page on screen's
        // scroll onto the entry naming /next, so it does not...
        window.dispatchEvent(new Event('beforeunload'));
        expect(history.state?._azScroll).toBeUndefined();
        // ...until a reply puts a page on screen, which the address bar names.
        navigate('/c');
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]);
        window.dispatchEvent(new Event('beforeunload'));
        expect(history.state?._azScroll).toBeDefined();
    });

    it('an unload while a navigation is in flight leaves its entry unstamped', async () => {
        // The address bar names /next while the old page is still on screen: a
        // reload of /next must not restore the old page's scroll.
        await connected();
        navigate('/next');
        window.dispatchEvent(new Event('beforeunload'));
        expect(history.state?._azScroll).toBeUndefined();
        // Once the reply shows /next, its entry stamps again.
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]);
        window.dispatchEvent(new Event('beforeunload'));
        expect(history.state?._azScroll).toBeDefined();
    });

    it('an unload while a navigation is pending during an outage leaves its entry unstamped', async () => {
        await connected();
        mock.close(1006);
        navigate('/next');
        window.dispatchEvent(new Event('pagehide'));
        expect(history.state?._azScroll).toBeUndefined();
    });

    // By the `pagehide` of a Back/Forward to another document WebKit has moved history to
    // the destination: `history.state` reads that entry's, and a write wipes it.
    describe('pagehide never writes over the entry a Back or Forward lands on', () => {
        /** @type {EventTarget} */
        let nav;
        beforeEach(() => {
            nav = new EventTarget();
            vi.stubGlobal('navigation', nav);
        });
        afterEach(() => vi.unstubAllGlobals());

        const fire = (type) => window.dispatchEvent(new Event(type));
        /** The browser announces a navigation, as the Navigation API does. */
        const announce = (sameDocument = false) =>
            nav.dispatchEvent(
                Object.assign(new Event('navigate'), { destination: { sameDocument } }),
            );
        const moveHistory = (state = { theirs: 1 }) => history.replaceState(state, '');
        /** Does `pagehide` write to history? */
        const writes = () => {
            const spy = vi.spyOn(history, 'replaceState');
            fire('pagehide');
            const n = spy.mock.calls.length;
            spy.mockRestore();
            return n > 0;
        };

        it.each([
            ['after `beforeunload`', () => fire('beforeunload')],
            ['announced, with no `beforeunload`', () => announce()],
        ])('not once history moved, %s', async (_name, leave) => {
            await connected();
            leave();
            moveHistory();
            expect(writes()).toBe(false);
            expect(history.state).toEqual({ theirs: 1 });
            // Each unload is judged alone: a page the bfcache restored starts over.
            expect(writes()).toBe(true);
        });

        it('nor over an entry with a scroll of its own, equal to this one', async () => {
            await connected();
            fire('beforeunload');
            moveHistory({ ...history.state });
            expect(writes()).toBe(false);
        });

        it.each([
            ['after `beforeunload`', () => fire('beforeunload')],
            ['announced, with no `beforeunload`', () => announce()],
            ['when nothing told of the unload', () => {}],
        ])('but while the entry is still its own, %s', async (_name, leave) => {
            await connected();
            leave();
            expect(writes()).toBe(true);
        });

        it('and a same-document navigation is no unload', async () => {
            await connected();
            announce(true);
            moveHistory({ mine: 1 });
            expect(writes()).toBe(true);
            expect(history.state).toMatchObject({ mine: 1, _azScroll: {} });
        });
    });

    it('an unload after a same-page fragment jump still stamps the page on screen', async () => {
        await connected();
        history.pushState(history.state, '', `${location.pathname}${location.search}#section`);
        window.dispatchEvent(new Event('beforeunload'));
        expect(history.state?._azScroll).toBeDefined();
    });

    it('a load the user cancels leaves the page on screen live, with nothing to send again', async () => {
        // The answered navigation is settled: the 4500 that follows reconnects the
        // page on screen and nothing re-arms -- no second load, no second prompt.
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
        await connected();
        navigate('/next');
        const ref = mock.navs()[0][2];
        const l = await loads(() => {
            mock.frame(null, [[JS_NAVIGATE, '/next', { full: true, replace: true }]], false, ref);
        });
        expect(l.count).toBe(1);
        mock.close(4500);
        mock.open(true);
        const after = await loads(() => {
            mock.resync();
            vi.advanceTimersByTime(60000);
        });
        expect(after.count).toBe(0);
        expect(mock.navs().length).toBe(1);
        expect(document.documentElement.classList.contains('az-connected')).toBe(true);
        // The reconnect dialed the page on screen, not the page the load named.
        expect(dialed()).toContain('_az_path=%2Fstart');
    });

    it('a crashing event and a navigate behind it loop over the socket, loading nothing', async () => {
        // The navigate is innocent: the event crashed the view, so the server never
        // ran the navigate. It goes out again after every remount, under the worker's
        // backoff, and nothing loads.
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
        await connected();
        const l = await loads(() => {
            for (let i = 0; i < 5; i++) {
                if (i === 0) navigate('/next');
                mock.close(4500);
                mock.open(true);
                mock.resync();
            }
            vi.advanceTimersByTime(60000);
        });
        expect(l.count).toBe(0);
        expect(mock.navs().length).toBe(6);
    });
});

// The server ends a page (`arizona_live:disconnect/2`): its effects, then a 1000.
// A navigation still owed a reply is served by a load, as after any deliberate end,
// unless the page is already loading another one.
describe('a page ended while a navigation is owed', () => {
    const FULL = { full: true };

    beforeEach(() => sessionStorage.removeItem('arizona:nav-loads'));

    /** @type {string[]} */
    let started = [];

    /** Records each load as it starts, in order; the address bar stays readable. */
    function recordLoads() {
        started = [];
        const real = window.location;
        vi.stubGlobal('location', {
            reload: () => started.push(`reload ${real.pathname}`),
            replace: (/** @type {string} */ u) => started.push(`replace ${u}`),
            assign: (/** @type {string} */ u) => started.push(`assign ${u}`),
            get origin() {
                return real.origin;
            },
            get href() {
                return real.href;
            },
            get pathname() {
                return real.pathname;
            },
            get search() {
                return real.search;
            },
            get hash() {
                return real.hash;
            },
        });
    }

    const settle = async () => {
        for (let i = 0; i < 5; i++) await Promise.resolve();
    };

    /** The disconnect's effects, then its close, each its own message. */
    async function end(/** @type {Array<Array<*>>} */ effects) {
        mock.frame(null, effects);
        await settle();
        mock.close(1000);
        await settle();
    }

    async function owing() {
        await connected();
        recordLoads();
        navigate('/next');
    }

    // A download or a 204 answers such a load without leaving the page.
    it('loads the navigation issued after a load that left the page on screen', async () => {
        await connected();
        recordLoads();
        mock.frame(null, [[JS_NAVIGATE, '/export.csv', FULL]]);
        await settle();
        navigate('/next');
        await end([]);
        expect(started).toEqual([
            'assign http://localhost:3000/export.csv',
            'replace http://localhost:3000/next',
        ]);
    });

    it('loads the one pended after such a load too', async () => {
        await connected();
        recordLoads();
        mock.frame(null, [[JS_NAVIGATE, '/export.csv', FULL]]);
        await settle();
        mock.close(1006);
        navigate('/next');
        mock.open(true);
        await end([]);
        expect(started).toEqual([
            'assign http://localhost:3000/export.csv',
            'replace http://localhost:3000/next',
        ]);
    });

    it('loads the navigation after a transition that could not start', async () => {
        expectErrors(1);
        const start = vi.fn(() => {
            throw new TypeError('refused');
        });
        document.startViewTransition = start;
        try {
            await owing();
            await end([[JS_TRANSITION, {}, [14, 'Bye']]]);
            expect(start).toHaveBeenCalledTimes(1);
            expect(started).toEqual(['replace http://localhost:3000/next']);
        } finally {
            delete document.startViewTransition;
        }
    });

    it('loads what the effects asked for, not the navigation', async () => {
        await owing();
        await end([[JS_NAVIGATE, '/bye', FULL]]);
        expect(started).toEqual(['assign http://localhost:3000/bye']);
    });

    it('counts a reload', async () => {
        await owing();
        await end([[JS_RELOAD]]);
        expect(started).toEqual(['reload /next']);
    });

    it('counts a load its history entry is replaced by', async () => {
        await owing();
        await end([[JS_NAVIGATE, '/bye', { full: true, replace: true }]]);
        expect(started).toEqual(['replace http://localhost:3000/bye']);
    });

    it('loads the page of an SPA navigate among the effects, once', async () => {
        await owing();
        await end([[JS_NAVIGATE, '/bye']]);
        expect(started).toEqual(['replace http://localhost:3000/bye']);
    });

    for (const [name, effects] of /** @type {Array<[string, Array<Array<*>>]>} */ ([
        ['no effect', []],
        ['an effect that loads nothing', [[14, 'Bye']]],
        ['a refused URL', [[JS_NAVIGATE, 'javascript:alert(1)', FULL]]],
        ['a full navigate to a fragment, which only scrolls', [[JS_NAVIGATE, '/next#top', FULL]]],
    ])) {
        it(`with ${name} loads the navigation's page, as before`, async () => {
            vi.spyOn(console, 'warn').mockImplementation(() => {});
            await owing();
            if (effects.length > 0) mock.frame(null, effects);
            await settle();
            started = started.filter((l) => !l.includes('#top'));
            mock.close(1000);
            await settle();
            expect(started).toEqual(['replace http://localhost:3000/next']);
        });
    }

    it('waits for a load inside a view transition, which starts after the close', async () => {
        /** @type {Array<() => void>} */
        const updates = [];
        /** @type {any} */ (document).startViewTransition = (/** @type {() => void} */ fn) => {
            updates.push(fn);
        };
        try {
            await owing();
            await end([[JS_TRANSITION, {}, [JS_NAVIGATE, '/bye', FULL]]]);
            expect(started).toEqual([]);
            updates[0]();
            await settle();
            expect(started).toEqual(['assign http://localhost:3000/bye']);
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('waits for a transition that loads nothing, then loads the navigation', async () => {
        /** @type {Array<() => void>} */
        const updates = [];
        /** @type {any} */ (document).startViewTransition = (/** @type {() => void} */ fn) => {
            updates.push(fn);
        };
        try {
            await owing();
            await end([[JS_TRANSITION, {}, [14, 'Bye']]]);
            expect(started).toEqual([]);
            updates[0]();
            await settle();
            expect(started).toEqual(['replace http://localhost:3000/next']);
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('waits for effects held behind the transition of an earlier frame', async () => {
        /** @type {Array<() => void>} */
        const updates = [];
        /** @type {any} */ (document).startViewTransition = (/** @type {() => void} */ fn) => {
            updates.push(fn);
        };
        try {
            await connected();
            recordLoads();
            mod.applyEffects([[JS_TRANSITION, {}, [[JS_NAVIGATE, '/a', {}]]]]);
            mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs()[0][2]);
            navigate('/next');
            await end([[JS_NAVIGATE, '/bye', FULL]]);
            expect(started).toEqual([]);
            updates[0]();
            await settle();
            expect(started).toEqual(['assign http://localhost:3000/bye']);
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('runs on a reconnect ended before its resync, with a navigation pending', async () => {
        await down();
        navigate('/next');
        recordLoads();
        mock.open(true);
        await end([[JS_NAVIGATE, '/bye', FULL]]);
        expect(started).toEqual(['assign http://localhost:3000/bye']);
        expect(mock.navs()).toEqual([]);
    });

    it('a load the user cancelled on a page that lived on does not count', async () => {
        await connected();
        recordLoads();
        // Cancelled at a `beforeunload` prompt: the page stays, live, and moves on.
        mock.frame(null, [[JS_NAVIGATE, '/away', FULL]]);
        await settle();
        navigate('/b');
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]);
        started = [];
        navigate('/next');
        mock.close(1000);
        await settle();
        expect(started).toEqual(['replace http://localhost:3000/next']);
    });

    it('sends the navigation once a bfcache restore brings the page back', async () => {
        // The load left the page; its entry names /next, the DOM another page.
        await owing();
        await end([[JS_NAVIGATE, '/bye', FULL]]);
        vi.unstubAllGlobals();
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        mock.open(true);
        mock.resync();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual([
            '/next',
            '/next',
        ]);
        // Restored, the page is no longer leaving.
        recordLoads();
        mock.close(1000);
        await settle();
        expect(started).toEqual(['replace http://localhost:3000/next']);
    });
});

describe('a resync of a view the page does not hold', () => {
    it('loads the address bar URL instead of leaving the old page up', async () => {
        await connected();
        navigate('/next');
        mock.close(1006);
        mock.open(true);
        const replace = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', { replace, assign: vi.fn(), origin, href, pathname, search });
        try {
            mock.frame([[OP_REPLACE, 'next', NEXT]], null, true);
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(replace).toHaveBeenCalledWith(href);
        // The old page was not touched, and nothing was sent on it.
        expect(document.getElementById('page')).not.toBeNull();
        expect(mock.navs().length).toBe(1);
    });

    it("loads the address bar's page without its fragment, which by URL would only scroll", async () => {
        // An entry this client did not push may be a form POST's: no reload.
        history.replaceState(null, '', '/start#x');
        await connected();
        mock.close(1006);
        mock.open(true);
        const replace = vi.fn();
        const reload = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', {
            replace,
            reload,
            assign: vi.fn(),
            origin,
            href,
            pathname,
            search,
        });
        try {
            mock.frame([[OP_REPLACE, 'next', NEXT]], null, true);
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(reload).not.toHaveBeenCalled();
        expect(replace).toHaveBeenCalledWith('http://localhost:3000/start');
    });

    it("reloads the address bar's page with its fragment when this client stamped the entry", async () => {
        // A stamped entry (`_azIdx`) was rewritten by this client: it is no form POST's.
        history.replaceState({ _azIdx: 0 }, '', '/start#x');
        await connected();
        mock.close(1006);
        mock.open(true);
        const replace = vi.fn();
        const reload = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', {
            replace,
            reload,
            assign: vi.fn(),
            origin,
            href,
            pathname,
            search,
        });
        try {
            mock.frame([[OP_REPLACE, 'next', NEXT]], null, true);
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(reload).toHaveBeenCalledOnce();
        expect(replace).not.toHaveBeenCalled();
    });

    it("reloads the address bar's page with its fragment when the entry carries only a scroll stamp", async () => {
        history.replaceState({ _azScroll: { x: 0, y: 0 } }, '', '/start#x');
        await connected();
        mock.close(1006);
        mock.open(true);
        const replace = vi.fn();
        const reload = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', {
            replace,
            reload,
            assign: vi.fn(),
            origin,
            href,
            pathname,
            search,
        });
        try {
            mock.frame([[OP_REPLACE, 'next', NEXT]], null, true);
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(reload).toHaveBeenCalledOnce();
        expect(replace).not.toHaveBeenCalled();
    });

    it('sends no pending navigation from the page it leaves', async () => {
        await down();
        navigate('/other'); // pended while down
        mock.open(true);
        const replace = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', { replace, assign: vi.fn(), origin, href, pathname, search });
        try {
            mock.frame([[OP_REPLACE, 'next', NEXT]], null, true);
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(replace).toHaveBeenCalledOnce();
        expect(mock.navs()).toEqual([]);
    });

    it('applies a resync of the view the page holds, loading nothing', async () => {
        await connected();
        mock.close(1006);
        mock.open(true);
        const replace = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', { replace, assign: vi.fn(), origin, href, pathname, search });
        try {
            mock.resync();
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(replace).not.toHaveBeenCalled();
    });
});

describe('a navigation whose reply is lost', () => {
    it('keeps its scroll for its own reply, not the resync', async () => {
        await connected();
        navigate('/next');
        mock.close(1006);
        mock.open(true);
        mock.resync();
        expect(window.scrollTo).not.toHaveBeenCalled();
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]);
        expect(window.scrollTo).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    it('keeps its view transition for its own reply, not the resync', async () => {
        const vt = vi.fn((/** @type {any} */ arg) => {
            (typeof arg === 'object' ? arg.update : arg)();
            return { ready: Promise.resolve(), finished: Promise.resolve() };
        });
        /** @type {any} */ (document).startViewTransition = vt;
        vi.stubGlobal('matchMedia', () => ({ matches: false }));
        try {
            await connected();
            mod.applyEffects([[JS_TRANSITION, {}, [[JS_NAVIGATE, '/next', {}]]]]);
            mock.close(1006);
            mock.open(true);
            mock.resync();
            expect(vt).not.toHaveBeenCalled();
            mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]);
            expect(vt).toHaveBeenCalledOnce();
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('reconnects to the page on screen, then is sent again', async () => {
        await connected();
        navigate('/next');
        mock.close(1006);
        expect(mock.navs().length).toBe(1);
        mock.open(true);
        mock.resync();
        const navs = mock.navs();
        expect(navs.length).toBe(2);
        expect(navs[1][1]).toEqual({ path: '/next', qs: '' });
        expect(navs[1][2]).not.toBe(navs[0][2]);
    });

    it('naming the page on screen is not sent again: the resync already remounted it', async () => {
        // An az-navigate to the URL on screen is a real navigation, but once its
        // reply is lost the reconnect's resync mounts that very page.
        await connected();
        navigate('/start');
        mock.close(1006);
        mock.open(true);
        mock.resync();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/start']);
    });

    it('whose reply arrived is on screen: the bfcache respawn dials it', async () => {
        await connected();
        navigate('/next?tab=2');
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs()[0][2]);
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        expect(dialed()).toContain('_az_path=%2Fnext');
        expect(dialed()).toContain('tab=2');
    });

    it('answered by a redirect is not on screen: the respawn dials the page on screen', async () => {
        await connected();
        navigate('/protected');
        mock.frame(null, [[JS_NAVIGATE, '/login', { replace: true }]], false, mock.navs()[0][2]);
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        expect(dialed()).toContain('_az_path=%2Fstart');
        // The redirect's own navigate was lost to the pagehide: it goes out again.
        mock.open(true);
        mock.resync();
        expect(mock.navs().at(-1)[1]).toEqual({ path: '/login', qs: '' });
    });
});

// A 4501 is the page on screen's own mount failure: it arms a reload of the page,
// which the next successful mount cancels, whatever navigation is pending.
describe('the reload of a mount failure', () => {
    /** Advance past any mount reload, returning how many times it reloaded. */
    function reloads() {
        const reload = vi.fn();
        const replace = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', { reload, replace, origin, href, pathname, search, hash });
        try {
            vi.advanceTimersByTime(60000);
        } finally {
            vi.unstubAllGlobals();
        }
        return reload.mock.calls.length + replace.mock.calls.length;
    }

    it('is cancelled by a resync with a navigation pending, which then goes out', async () => {
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
        await connected();
        mock.close(1006);
        mock.open(true);
        mock.close(4501);
        navigate('/next');
        mock.open(true);
        mock.resync();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/next']);
        expect(reloads()).toBe(0);
    });

    it('stays armed while nothing mounts', async () => {
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
        await connected();
        navigate('/next');
        mock.close(4501);
        expect(reloads()).toBeGreaterThan(0);
    });
});

// Newer wins: the reply to a navigation older than the last one issued may carry a
// navigation of its own (a redirect, the full load the server answered it with),
// which must not override the newer one.
describe('a reply to an older navigation', () => {
    /** Run `fn` with `location` stubbed, returning the loads it asked for. */
    async function loads(/** @type {() => void} */ fn) {
        const reload = vi.fn();
        const replace = vi.fn();
        const assign = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', {
            reload,
            replace,
            assign,
            origin,
            href,
            pathname,
            search,
            hash,
        });
        try {
            fn();
            await Promise.resolve();
        } finally {
            vi.unstubAllGlobals();
        }
        return reload.mock.calls.length + replace.mock.calls.length + assign.mock.calls.length;
    }

    it('loads nothing for a full load the server answered it with', async () => {
        await connected();
        navigate('/b');
        navigate('/c');
        const [b, c] = mock.navs().map((/** @type {Array<*>} */ m) => m[2]);
        expect(
            await loads(() =>
                mock.frame(null, [[JS_NAVIGATE, '/b', { full: true, replace: true }]], false, b),
            ),
        ).toBe(0);
        expect(location.pathname).toBe('/c');
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, c);
        expect(document.getElementById('next')).not.toBeNull();
    });

    it('follows no redirect it carries, even inside a transition', async () => {
        await connected();
        navigate('/protected');
        navigate('/c');
        const p = mock.navs()[0][2];
        mock.frame(
            null,
            [
                [JS_NAVIGATE, '/login', { replace: true }],
                [JS_TRANSITION, {}, [[JS_PATCH, '/login', {}]]],
            ],
            false,
            p,
        );
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual([
            '/protected',
            '/c',
        ]);
        expect(location.pathname).toBe('/c');
    });

    it('still runs the other effects it carries', async () => {
        await connected();
        navigate('/b');
        navigate('/c');
        const b = mock.navs()[0][2];
        mock.frame(
            null,
            [
                [14, 'Stale title'],
                [JS_NAVIGATE, '/login', {}],
            ],
            false,
            b,
        );
        expect(document.title).toBe('Stale title');
        expect(mock.navs().length).toBe(2);
    });

    it('of the last navigation issued follows its redirect', async () => {
        await connected();
        navigate('/protected');
        const p = mock.navs()[0][2];
        mock.frame(null, [[JS_NAVIGATE, '/login', { replace: true }]], false, p);
        expect(mock.navs().at(-1)[1].path).toBe('/login');
        expect(
            await loads(() =>
                mock.frame(
                    null,
                    [[JS_NAVIGATE, '/login', { full: true, replace: true }]],
                    false,
                    mock.navs().at(-1)[2],
                ),
            ),
        ).toBe(1);
    });
});

// The page loads that answer navigations issued with no person acting since the page
// mounted are bounded per tab: past 10 within 5 min, each waits 30 s first, and that
// slow state sticks until 30 s pass with no such load. A load answering a navigation
// issued after a person's pointer or key (or a popstate) is never counted.
describe('the bound on loads answering navigations', () => {
    const KEY = 'arizona:nav-loads';
    beforeEach(() => sessionStorage.clear());
    afterEach(() => sessionStorage.clear());

    /** Stub `location`, run `fn`, flush the load microtask; the loads it asked for. */
    async function loads(/** @type {() => void} */ fn) {
        const replace = vi.fn();
        const assign = vi.fn();
        const reload = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', {
            replace,
            assign,
            reload,
            origin,
            href,
            pathname,
            search,
            hash,
        });
        try {
            fn();
            await Promise.resolve();
        } finally {
            vi.unstubAllGlobals();
        }
        return replace.mock.calls.length + assign.mock.calls.length + reload.mock.calls.length;
    }

    /** The last navigation sent answered with the load of `path`. */
    function answerWithLoad(/** @type {string} */ path) {
        mock.frame(
            null,
            [[JS_NAVIGATE, path, { full: true, replace: true }]],
            false,
            mock.navs().at(-1)[2],
        );
    }

    /** A navigate the server issues (a push), no person acting, answered with a load. */
    function serverNavAnsweredWithLoad(/** @type {string} */ path) {
        mock.frame(null, [[JS_NAVIGATE, path, {}]]);
        answerWithLoad(path);
    }

    /** A navigate a person issues, answered with its page's load. */
    function userNavAnsweredWithLoad(/** @type {string} */ path) {
        person();
        navigate(path);
        answerWithLoad(path);
    }

    const stored = () => JSON.parse(sessionStorage.getItem(KEY) ?? '[]');

    async function setup() {
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
        await connected();
        return vi.spyOn(console, 'error').mockImplementation(() => {});
    }

    it('never counts or delays a load answering a navigation the user issued', async () => {
        const error = await setup();
        for (let i = 0; i < 20; i++) {
            expect(await loads(() => userNavAnsweredWithLoad(`/p${i}`))).toBe(1);
        }
        expect(stored()).toEqual([]);
        expect(error).not.toHaveBeenCalled();
    });

    it('a delayed load goes where its URL named when the server asked for it', async () => {
        // A relative URL resolves against the page the answer came to, not the one
        // the address bar names once the failsafe delay is over.
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        mock.frame(null, [[JS_NAVIGATE, '/dir/a', {}]]);
        mock.frame(
            null,
            [[JS_NAVIGATE, 'b', { full: true, replace: true }]],
            false,
            mock.navs().at(-1)[2],
        );
        history.replaceState(history.state, '', '/elsewhere/page');
        const replace = vi.fn();
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', { replace, origin, href, pathname, search, hash });
        try {
            vi.advanceTimersByTime(30000);
            await Promise.resolve();
        } finally {
            vi.unstubAllGlobals();
        }
        expect(replace).toHaveBeenCalledExactlyOnceWith('http://localhost:3000/dir/b');
    });

    it('bounds a load inside a view transition in the reply too', async () => {
        // The transition runs the load in its update callback, after the reply has
        // been applied: it still answers that reply's navigation.
        await setup();
        /** @type {Array<() => void>} */
        const updates = [];
        /** @type {any} */ (document).startViewTransition = (/** @type {() => void} */ fn) => {
            updates.push(fn);
        };
        try {
            sessionStorage.setItem(
                KEY,
                JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })),
            );
            mock.frame(null, [[JS_NAVIGATE, '/a', {}]]);
            mock.frame(
                null,
                [[JS_TRANSITION, {}, [JS_NAVIGATE, '/b', { full: true }]]],
                false,
                mock.navs().at(-1)[2],
            );
            expect(updates.length).toBe(1);
            expect(await loads(() => updates[0]())).toBe(0);
            expect(await loads(() => vi.advanceTimersByTime(30000))).toBe(1);
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('lets 10 through, then delays each by 30 s, said once', async () => {
        const error = await setup();
        for (let i = 0; i < 10; i++) {
            expect(await loads(() => serverNavAnsweredWithLoad(`/p${i}`))).toBe(1);
        }
        expect(await loads(() => serverNavAnsweredWithLoad('/p10'))).toBe(0);
        expect(error).toHaveBeenCalledOnce();
        expect(await loads(() => vi.advanceTimersByTime(29999))).toBe(0);
        expect(await loads(() => vi.advanceTimersByTime(1))).toBe(1);
        expect(stored().length).toBe(11);
        expect(stored().at(-1).slow).toBe(true);
    });

    it('stays slow while such loads keep coming, however slowly', async () => {
        await setup();
        // Slow once, long ago: the 5 min window holds a single entry.
        sessionStorage.setItem(KEY, JSON.stringify([{ t: Date.now() - 10000, slow: true }]));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
        expect(await loads(() => vi.advanceTimersByTime(30000))).toBe(1);
        // The next comes 10 s after that load started: still slow.
        vi.advanceTimersByTime(10000);
        expect(await loads(() => serverNavAnsweredWithLoad('/b'))).toBe(0);
    });

    it('leaves the slow state once 30 s pass with no such load', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify([{ t: Date.now() - 30000, slow: true }]));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(1);
        expect(stored().at(-1).slow).toBe(false);
    });

    it('counts the whole 5 minutes, not just the last 30 s', async () => {
        await setup();
        const recent = Date.now() - 60000;
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: recent, slow: false })));
        expect(await loads(() => serverNavAnsweredWithLoad('/p'))).toBe(0);
    });

    it('counts only the last 5 minutes: older entries expire', async () => {
        await setup();
        const old = Date.now() - 300000;
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: old, slow: false })));
        expect(await loads(() => serverNavAnsweredWithLoad('/p'))).toBe(1);
        expect(stored().length).toBe(1);
    });

    it('never delays a load the user asked for directly', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: true })));
        expect(await loads(() => navigate('https://elsewhere.example/x'))).toBe(1);
        expect(stored().length).toBe(10);
    });

    it('a newer navigation cancels a load waiting out the failsafe', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
        person('keydown');
        navigate('/b');
        expect(await loads(() => vi.advanceTimersByTime(60000))).toBe(0);
        expect(mock.navs().at(-1)[1].path).toBe('/b');
    });

    it("the page's own sends are no person: a loop stays bounded", async () => {
        // An `arizona:connected` listener's pushEvent, a hook's, a timer's, an app
        // navigate or a script's untrusted click: none of them is a person.
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        mod.pushEvent('hello', {});
        click(); // dispatched by script: untrusted
        document.body.dispatchEvent(new Event('pointerdown', { bubbles: true }));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
    });

    it("an app's own navigate answered with a load is bounded", async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        expect(
            await loads(() => {
                navigate('/b');
                answerWithLoad('/b');
            }),
        ).toBe(0);
    });

    it('Back or Forward is a person: the load answering it is never bounded', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        history.pushState(null, '', '/other');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(mock.navs().at(-1)[1].path).toBe('/other');
        expect(await loads(() => answerWithLoad('/other'))).toBe(1);
    });

    it("the page's own navigate does not cancel a load waiting out the failsafe", async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
        navigate('/b'); // the page's own code, no person
        expect(await loads(() => vi.advanceTimersByTime(30000))).toBe(1);
    });

    it("a person's chain through a live hop stays theirs", async () => {
        // A person's click navigates live to a page whose view navigates on connect
        // across layouts: that load answers the person, so it is never bounded.
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        person();
        navigate('/r');
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, false, mock.navs().at(-1)[2]);
        expect(await loads(() => serverNavAnsweredWithLoad('/w'))).toBe(1);
    });

    it('a navigation the page pended while down keeps its lack of input', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        mock.close(1006);
        navigate('/a'); // the page's own code, while down: pended
        mock.open(true);
        mock.resync();
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/a']);
        expect(await loads(() => answerWithLoad('/a'))).toBe(0);
    });

    it('never bounds a user stepping through server redirects, one step every 20 s', async () => {
        // A wizard: each click raises an event whose handler navigates across layouts,
        // which the server answers with a load. A person acted, so it is no loop.
        const error = await setup();
        for (let i = 0; i < 20; i++) {
            mock.frame([[OP_REPLACE, 'page', PAGE]]); // the step's page mounted
            person(); // a person's pointer...
            click(); // ...on the step's button
            mock.frame(null, [[JS_NAVIGATE, `/step${i}`, {}]]); // its handler navigates
            expect(await loads(() => answerWithLoad(`/step${i}`))).toBe(1);
            vi.advanceTimersByTime(20000);
        }
        expect(stored()).toEqual([]);
        expect(error).not.toHaveBeenCalled();
    });

    it('a mount clears the input: a page navigating on its own is bounded again', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        person();
        mock.frame([[OP_REPLACE, 'page', PAGE]]); // a new view mounted, no input since
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
    });

    /** Seeded full: the next no-input load waits. */
    const seedFull = () =>
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));

    for (const type of /** @type {const} */ (['pointerdown', 'keydown', 'click'])) {
        it(`a trusted ${type} is a person`, async () => {
            await setup();
            seedFull();
            person(type);
            expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(1);
        });
    }

    for (const type of /** @type {const} */ (['input', 'change'])) {
        it(`a trusted ${type} is no person: the page's own code fires it trusted`, async () => {
            // A checkbox's scripted click() fires a trusted change, execCommand a
            // trusted input: neither is a person.
            await setup();
            seedFull();
            person(type);
            expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
        });
    }

    it("a held key's autorepeat is no fresh person", async () => {
        await setup();
        seedFull();
        person('keydown', { repeat: true });
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
    });

    it('a listener stopping the event cannot hide a person', async () => {
        await setup();
        seedFull();
        document.body.addEventListener('pointerdown', (e) => e.stopPropagation());
        person();
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(1);
    });

    it('a fragment-only popstate is no person', async () => {
        // A script writing `location.hash`, or a scroll-spy's own history entries.
        await setup();
        seedFull();
        history.pushState(null, '', '/start#t1');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
    });

    for (const userInitiated of [false, true]) {
        it(`a cross-page traversal is a person only when the browser started it (${userInitiated})`, async () => {
            // Where the Navigation API says who started it: a script's history.back()
            // is no person, the browser's Back button is.
            /** @type {((e: *) => void)|null} */
            let onNavigate = null;
            vi.stubGlobal('navigation', {
                addEventListener: (/** @type {string} */ t, /** @type {*} */ fn) => {
                    if (t === 'navigate') onNavigate = fn;
                },
            });
            await setup();
            seedFull();
            history.pushState(null, '', '/other');
            /** @type {*} */ (onNavigate)({ navigationType: 'traverse', userInitiated });
            window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
            expect(mock.navs().at(-1)[1].path).toBe('/other');
            expect(await loads(() => answerWithLoad('/other'))).toBe(userInitiated ? 1 : 0);
        });
    }

    /** Stub the Navigation API, returning a dispatcher for its `navigate` events. */
    function stubNavigationApi() {
        /** @type {((e: *) => void)|null} */
        let onNavigate = null;
        vi.stubGlobal('navigation', {
            addEventListener: (/** @type {string} */ t, /** @type {*} */ fn) => {
                if (t === 'navigate') onNavigate = fn;
            },
        });
        return (/** @type {*} */ e) => /** @type {*} */ (onNavigate)(e);
    }

    it('a navigate event other than a traverse resets a traverse the user started', async () => {
        const fire = stubNavigationApi();
        await setup();
        seedFull();
        fire({ navigationType: 'traverse', userInitiated: true });
        fire({ navigationType: 'push', userInitiated: true, destination: { sameDocument: true } });
        history.pushState(null, '', '/other');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(await loads(() => answerWithLoad('/other'))).toBe(0);
    });

    it('a traverse the user started counts for its own popstate only', async () => {
        const fire = stubNavigationApi();
        await setup();
        seedFull();
        fire({ navigationType: 'traverse', userInitiated: true });
        history.pushState(null, '', '/other');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(await loads(() => answerWithLoad('/other'))).toBe(1);
        // A later popstate the API reported nothing for is no person.
        mock.frame([[OP_REPLACE, 'page', PAGE]]); // a new view mounted, no input since
        history.pushState(null, '', '/third');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(await loads(() => answerWithLoad('/third'))).toBe(0);
    });

    it('a bfcache restore forgets a traverse the user started', async () => {
        const fire = stubNavigationApi();
        await setup();
        seedFull();
        fire({ navigationType: 'traverse', userInitiated: true });
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: false }));
        history.pushState(null, '', '/other');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(await loads(() => answerWithLoad('/other'))).toBe(0);
    });

    it('a no-person live hop keeps no input: the load after it is bounded', async () => {
        await setup();
        seedFull();
        mock.frame(null, [[JS_NAVIGATE, '/r', {}]]); // the server navigates, no person
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, false, mock.navs().at(-1)[2]); // live
        expect(await loads(() => serverNavAnsweredWithLoad('/w'))).toBe(0);
    });

    it('a navigation a frame runs after a person acted does not cancel a waiting load', async () => {
        await setup();
        seedFull();
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
        person();
        mock.frame(null, [[JS_NAVIGATE, '/b', {}]]); // the server's, in a frame
        expect(await loads(() => vi.advanceTimersByTime(30000))).toBe(1);
    });

    it('the input listeners go with disconnect()', async () => {
        await setup();
        const add = vi.spyOn(window, 'addEventListener');
        mock.restore();
        vi.resetModules();
        mod = await import('./arizona.js');
        document.body.innerHTML = PAGE;
        mock = setupMockWorker();
        const opts = add.mock.calls
            .filter((c) => c[0] === 'pointerdown')
            .map((c) => /** @type {AddEventListenerOptions} */ (c[2]));
        expect(opts.length).toBe(1);
        expect(opts[0].capture).toBe(true);
        mock.restore();
        expect(opts[0].signal?.aborted).toBe(true);
        mock = null;
    });

    it('the form replay of a reconnect is no user input', async () => {
        // A page that navigates on its own and holds a form: the resync replays the
        // form's az-change event, which no person raised.
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        const view =
            '<main id="page" az-view><form id="f" az-change=\'[0,"v"]\'><input name="x" value=""></form></main>';
        document.body.innerHTML = view;
        /** @type {HTMLInputElement} */ (document.querySelector('input')).value = 'typed';
        mock.close(1006);
        mock.open(true);
        mock.resync(view);
        expect(events().map((/** @type {Array<*>} */ e) => e[1])).toContain('v');
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
    });

    it('a waiting load is dropped once a newer navigation goes live', async () => {
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        expect(await loads(() => serverNavAnsweredWithLoad('/w2'))).toBe(0);
        mock.frame(null, [[JS_NAVIGATE, '/q2', {}]]); // the server navigates again...
        mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, mock.navs().at(-1)[2]); // ...live
        expect(await loads(() => vi.advanceTimersByTime(60000))).toBe(0);
    });

    it('another no-input load while one waits takes its place, keeping its deadline', async () => {
        // A loop keeps navigating while its delayed load waits (the socket remounts
        // and the view navigates again): that must not put the load off forever.
        await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        expect(await loads(() => serverNavAnsweredWithLoad('/a'))).toBe(0);
        vi.advanceTimersByTime(20000);
        expect(await loads(() => serverNavAnsweredWithLoad('/b'))).toBe(0);
        expect(stored().length).toBe(11);
        // The /b entry, the one its navigation pushed, reloaded at /a's deadline.
        expect(location.pathname).toBe('/b');
        expect(await loads(() => vi.advanceTimersByTime(9999))).toBe(0);
        expect(await loads(() => vi.advanceTimersByTime(1))).toBe(1);
    });

    it('a navigation pended while down keeps who issued it across the replay', async () => {
        const error = await setup();
        sessionStorage.setItem(KEY, JSON.stringify(Array(10).fill({ t: Date.now(), slow: false })));
        mock.frame(null, [[JS_NAVIGATE, '/a', {}]]); // the server issues it...
        mock.close(1006); // ...its reply is lost...
        mock.open(true);
        mock.resync(); // ...and it goes out again
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual(['/a', '/a']);
        expect(await loads(() => answerWithLoad('/a'))).toBe(0);
        expect(error).toHaveBeenCalledOnce();
    });
});

describe('the tag a navigate frame carries for the worker', () => {
    it('names the document base its reply effects resolve against', async () => {
        const base = document.createElement('base');
        base.href = '/';
        document.head.appendChild(base);
        try {
            history.replaceState(null, '', '/docs/intro');
            await connected();
            navigate('/docs/other');
            const tag = mock.posted.filter((/** @type {Array<*>} */ d) => d[0] === 1).at(-1)[2];
            expect(tag.base).toBe(document.baseURI);
            expect(tag.href).toContain('/docs/other');
        } finally {
            base.remove();
        }
    });

    it('names the closes the main thread has seen, for the worker to drop a stale one', async () => {
        await connected();
        const tag = () => mock.posted.filter((/** @type {Array<*>} */ d) => d[0] === 1).at(-1)[2];
        navigate('/a');
        expect(tag().closes).toBe(0);
        mock.close(1006);
        mock.open(true);
        mock.resync();
        mock.close(1006);
        mock.open(true);
        mock.resync();
        navigate('/b');
        expect(tag().closes).toBe(2);
        // A respawned worker starts counting from there.
        expect(mock.posted.find((/** @type {Array<*>} */ d) => d[0] === 0)[3]).toBe(0);
    });
});

describe('popstate', () => {
    it('to the page on screen, with a navigation in flight, is a navigation', async () => {
        await connected();
        navigate('/next');
        history.back();
        await new Promise((r) => window.addEventListener('popstate', r, { once: true }));
        expect(mock.navs().map((/** @type {Array<*>} */ m) => m[1].path)).toEqual([
            '/next',
            '/start',
        ]);
    });

    it('to the address of a page a cancelled full load left on screen only scrolls', async () => {
        await connected();
        // The server degrades the navigate to a full load, which a beforeunload
        // prompt cancels: the page on screen is still /start.
        navigate('/next');
        const replace = vi.fn();
        vi.stubGlobal('location', { replace, href: 'http://localhost/start' });
        mock.frame(
            null,
            [[JS_NAVIGATE, '/next', { full: true, replace: true }]],
            false,
            mock.navs()[0][2],
        );
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(replace).toHaveBeenCalledOnce();
        history.back();
        await new Promise((r) => window.addEventListener('popstate', r, { once: true }));
        expect(mock.navs().length).toBe(1);
    });
});

describe('a reconnect that never opens', () => {
    // Such an attempt says nothing about the page: a proxy restarting answers for
    // the app, an upgrade middleware may answer `503`. The worker keeps retrying, and
    // the page stays as it is -- nothing is asked over HTTP, nothing is loaded.
    it('asks nothing over HTTP and loads nothing, however many attempts fail', async () => {
        const fetchMock = vi.fn(() => Promise.resolve({ status: 404, url: location.href }));
        vi.stubGlobal('fetch', fetchMock);
        await connected();
        const assign = vi.fn();
        const replace = vi.fn();
        for (let n = 0; n < 4; n++) mock.close(1006);
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', { assign, replace, origin, href, pathname, search });
        await new Promise((r) => setTimeout(r, 0));
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(fetchMock).not.toHaveBeenCalled();
        expect(assign).not.toHaveBeenCalled();
        expect(replace).not.toHaveBeenCalled();
        // The next attempt that opens resyncs the page in place.
        mock.open(true);
        mock.resync();
        expect(document.querySelector('#page')).not.toBeNull();
    });
});

// The page on screen is another user's, or nobody's any more: what stands around the view
// is the first one's, so the page is loaded again.
describe('a reconnect as another user', () => {
    /** @type {any} */
    let loads;
    /** @type {Array<*>} */
    let told;
    const listen = (/** @type {any} */ e) => {
        told.push([e.detail.reloadInMs, loads.replace.mock.calls.length]);
    };
    beforeEach(async () => {
        sessionStorage.clear();
        await down();
        told = [];
        document.addEventListener('arizona:viewer-changed', listen);
        as('A');
        mock.resync();
    });
    afterEach(() => {
        document.removeEventListener('arizona:viewer-changed', listen);
        sessionStorage.clear();
    });

    /** A socket whose connect frame names `viewer`. */
    const as = (/** @type {string|null} */ viewer) => {
        mock.close(1006);
        mock.open(true);
        mock.raw([0, null, null, false, [], null, false, viewer]);
    };
    /** Stub `location` around `fn`, and flush the microtasks a load starts in. */
    async function during(/** @type {() => void} */ fn) {
        loads = { assign: vi.fn(), replace: vi.fn(), reload: vi.fn() };
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', { ...loads, origin, href, pathname, search, hash });
        try {
            fn();
            await Promise.resolve();
            await Promise.resolve();
        } finally {
            vi.unstubAllGlobals();
        }
        return loads.replace.mock.calls.length + loads.reload.mock.calls.length;
    }

    it.each([
        ['another user', 'B'],
        ['nobody any more', ''],
    ])('loads the page for %s, and says so first', async (_, viewer) => {
        expect(await during(() => as(viewer))).toBe(1);
        expect(loads.replace).toHaveBeenCalledWith('http://localhost:3000/start');
        expect(told).toEqual([[0, 0]]);
    });

    it.each([
        ['the same user', 'A'],
        ['one nobody can tell', null],
    ])('loads nothing for %s', async (_, viewer) => {
        expect(await during(() => as(viewer))).toBe(0);
        expect(told).toEqual([]);
    });

    it('loads nothing where a user appears and there was none', async () => {
        await during(() => as(''));
        mock.resync();
        told = [];
        expect(await during(() => as('A'))).toBe(0);
        expect(told).toEqual([]);
    });

    it('waits when pages load each other for ever, and the resync serves meanwhile', async () => {
        vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval', 'Date'] });
        const error = vi.spyOn(console, 'error').mockImplementation(() => {});
        try {
            sessionStorage.setItem(
                'arizona:nav-loads',
                JSON.stringify(Array.from({ length: 10 }, () => ({ t: Date.now(), slow: false }))),
            );
            expect(await during(() => as('B'))).toBe(0);
            expect(told).toEqual([[30000, 0]]);
            mock.resync();
            expect(document.querySelector('#page')).not.toBeNull();
            // The mount takes nothing back: the layout is still the first user's.
            expect(await during(() => vi.advanceTimersByTime(29000))).toBe(0);
            expect(await during(() => vi.advanceTimersByTime(1500))).toBe(1);
        } finally {
            vi.useRealTimers();
            error.mockRestore();
        }
    });

    describe('with a fetch in flight', () => {
        /** @type {() => void} */
        let answer;
        beforeEach(() => {
            vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval', 'Date'] });
            vi.spyOn(globalThis, 'fetch').mockImplementation(
                () =>
                    new Promise((resolve) => {
                        answer = () =>
                            resolve(
                                /** @type {any} */ ({
                                    ok: true,
                                    status: 200,
                                    url: '',
                                    text: async () => '',
                                }),
                            );
                    }),
            );
            mod.applyEffects([[JS_FETCH, '/save', { method: 'post' }]]);
        });
        afterEach(() => {
            vi.useRealTimers();
            vi.restoreAllMocks();
        });
        const settle = async () => {
            for (let i = 0; i < 10; i++) await Promise.resolve();
        };

        it('loads the page once it has its answer', async () => {
            expect(await during(() => as('B'))).toBe(0);
            expect(told).toEqual([[5000, 0]]);
            mock.resync();
            expect(await during(() => vi.advanceTimersByTime(1000))).toBe(0);
            answer();
            await settle();
            expect(await during(() => vi.advanceTimersByTime(200))).toBe(1);
            // Once.
            expect(await during(() => vi.advanceTimersByTime(10000))).toBe(0);
        });

        it('lets a navigation of the new user have its reply first', async () => {
            await during(() => as('B'));
            mock.resync();
            navigate('/next');
            answer();
            await settle();
            const ref = mock.navs().at(-1).at(-1);
            // The tick falls between the frame and its reply.
            expect(await during(() => vi.advanceTimersByTime(200))).toBe(0);
            mock.frame([[OP_REPLACE, 'page', NEXT]], null, false, ref);
            expect(await during(() => vi.advanceTimersByTime(200))).toBe(1);
            expect(loads.replace).toHaveBeenCalledWith('http://localhost:3000/next');
        });

        it('loads the page after five seconds without one', async () => {
            await during(() => as('B'));
            mock.resync();
            expect(await during(() => vi.advanceTimersByTime(4800))).toBe(0);
            expect(await during(() => vi.advanceTimersByTime(300))).toBe(1);
        });
    });

    it('leaves a page alone that the browser is leaving', async () => {
        window.dispatchEvent(new Event('beforeunload'));
        expect(await during(() => as('B'))).toBe(0);
        expect(told).toEqual([[null, 0]]);
    });
});

// The server refuses the page on screen a reconnect asked for (the user signed out or
// was banned meanwhile): a load of that page shows the refusal's own answer.
describe('a refused reconnect (4502)', () => {
    const REFUSED = 4502;
    /** @type {any} */
    let loads;
    beforeEach(() => sessionStorage.clear());
    afterEach(() => sessionStorage.clear());

    /**
     * Stub `location` around `fn`, flush the microtasks a load starts in (the refused
     * page's, once it is announced, then the load's own), collect the loads.
     */
    async function during(/** @type {() => void} */ fn, over = {}) {
        loads = { assign: vi.fn(), replace: vi.fn(), reload: vi.fn() };
        const { origin, href, pathname, search, hash } = window.location;
        vi.stubGlobal('location', { ...loads, origin, href, pathname, search, hash, ...over });
        try {
            fn();
            await Promise.resolve();
            await Promise.resolve();
        } finally {
            vi.unstubAllGlobals();
        }
        return loads.assign.mock.calls.length + loads.replace.mock.calls.length + reloads();
    }
    const reloads = () => loads.reload.mock.calls.length;
    /** Ten loads nobody asked for just now: the next one waits out the failsafe. */
    const crowd = () =>
        sessionStorage.setItem(
            'arizona:nav-loads',
            JSON.stringify(Array.from({ length: 10 }, () => ({ t: Date.now(), slow: false }))),
        );
    /** A reconnect attempt the server opens only to refuse the page. */
    const refuse = (capped = false) => {
        mock.dial(capped);
        mock.open(true);
        mock.close(REFUSED);
    };

    it('loads the page on screen in place of its entry', async () => {
        await down();
        expect(await during(() => refuse())).toBe(1);
        expect(loads.replace).toHaveBeenCalledWith('http://localhost:3000/start');
    });

    it('loads nothing for any other failed or broken attempt', async () => {
        await down();
        const n = await during(() => {
            mock.failAttempt();
            for (const code of [1006, 1001, 4500]) {
                mock.dial(true);
                mock.open(true);
                mock.close(code);
            }
        });
        expect(n).toBe(0);
    });

    it('keeps the fragment on screen, reloading an entry this client stamped', async () => {
        await down();
        history.replaceState({ _azIdx: 0 }, '', '/start#sec');
        expect(await during(() => refuse())).toBe(1);
        expect(reloads()).toBe(1);
    });

    it('names the page on screen when the address bar names one a cancelled load left', async () => {
        await down();
        history.pushState(null, '', '/elsewhere');
        await during(() => refuse());
        expect(loads.replace).toHaveBeenCalledWith('http://localhost:3000/start');
    });

    it('a load the user cancels is not asked for again: the page stays, retrying', async () => {
        await down();
        expect(await during(() => refuse())).toBe(1);
        // Still here: the prompt was cancelled.
        expect(
            await during(() => {
                refuse(true);
                refuse(true);
            }),
        ).toBe(0);
        expect(document.documentElement.classList.contains('az-disconnected')).toBe(true);
        // Allowed again, the page resyncs in place...
        mock.open(true);
        mock.resync();
        expect(document.documentElement.classList.contains('az-connected')).toBe(true);
        // ...and a later refusal is a new one.
        mock.close(1006);
        expect(await during(() => refuse())).toBe(1);
    });

    it('gives way for two minutes to a load of ours under way, beforeunload fired or not', async () => {
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
        await connected();
        // A full navigate that leaves the page on screen: a download, a slow page.
        await during(() => navigate('/export', { full: true }));
        mock.close(1006);
        expect(await during(() => refuse())).toBe(0);
        vi.advanceTimersByTime(119999);
        expect(await during(() => refuse(true))).toBe(0);
        vi.advanceTimersByTime(1);
        expect(await during(() => refuse(true))).toBe(1);
    });

    it('gives way to a reload under way too', async () => {
        await down();
        await during(() => mod.applyEffects([[JS_RELOAD]]));
        expect(await during(() => refuse(true))).toBe(0);
    });

    describe('while the browser is leaving for a page of its own (a form POST, a plain link)', () => {
        const leave = () => window.dispatchEvent(new Event('beforeunload', { cancelable: true }));
        const LEAVE = 120000;
        beforeEach(() => vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] }));

        it('gives way to it, an attempt at the cap included, until it evidently stayed', async () => {
            await down();
            leave();
            expect(await during(() => refuse())).toBe(0);
            vi.advanceTimersByTime(LEAVE - 1);
            expect(await during(() => refuse(true))).toBe(0);
            // Still here: a download, or a prompt the user cancelled.
            vi.advanceTimersByTime(1);
            expect(await during(() => refuse(true))).toBe(1);
        });

        it('a pending navigation issued before it gives way too, one issued after does not', async () => {
            await down();
            navigate('/next');
            leave();
            expect(await during(() => refuse())).toBe(0);
            navigate('/other');
            await during(() => refuse());
            expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/other']]);
        });

        it('a page back from the bfcache is not leaving', async () => {
            await down();
            leave();
            window.dispatchEvent(new Event('pagehide'));
            window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
            expect(await during(() => refuse())).toBe(1);
        });

        it('a load waiting out the failsafe gives way as its turn comes', async () => {
            vi.spyOn(console, 'error').mockImplementation(() => {});
            crowd();
            await down();
            expect(await during(() => refuse())).toBe(0);
            vi.advanceTimersByTime(20000);
            leave();
            expect(await during(() => vi.advanceTimersByTime(10000))).toBe(0);
        });
    });

    it('loads nothing for a page that never mounted, asked for by its own query or not', async () => {
        vi.resetModules();
        mod = await import('./arizona.js');
        document.body.innerHTML = PAGE;
        mock = setupMockWorker();
        expect(
            await during(() => {
                mock.dial(true);
                mock.open();
                mock.close(REFUSED);
            }),
        ).toBe(0);
    });

    it('a page connected again after disconnect() loads as any other', async () => {
        await down();
        expect(await during(() => refuse())).toBe(1); // cancelled
        mock.restore();
        mock = setupMockWorker();
        expect(await during(() => refuse())).toBe(1);
    });

    it('a pending navigation loads its own page, at once; the page refused, if it stays, after it', async () => {
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
        await down();
        mock.dial(); // in flight already when the navigation is pended
        navigate('/next');
        await during(() => {
            mock.open(true);
            mock.close(REFUSED);
        });
        expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
        // Still here: it was a download, or the user cancelled it.
        vi.advanceTimersByTime(119999);
        expect(await during(() => refuse(true))).toBe(0);
        vi.advanceTimersByTime(1);
        expect(await during(() => refuse(true))).toBe(1);
        expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/start']]);
        expect(await during(() => refuse(true))).toBe(0);
    });

    it('a navigation issued after a cancelled load still loads', async () => {
        await down();
        await during(() => refuse());
        navigate('/next');
        await during(() => refuse(true));
        expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
    });

    it('a navigation the close left owed loads its own page', async () => {
        await connected();
        navigate('/next');
        mock.close(1006); // its reply is lost
        await during(() => refuse());
        expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
    });

    it('a navigation sent as the socket opened to refuse the page loads its own page', async () => {
        await down();
        mock.open(true);
        navigate('/next');
        await during(() => mock.close(REFUSED));
        expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
    });

    it('a page restored from the bfcache tells its worker it had mounted', async () => {
        await connected();
        expect(mock.posted.find((/** @type {Array<*>} */ d) => d[0] === 0)[4]).toBe(false);
        window.dispatchEvent(new Event('pagehide'));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        const connects = mock.posted.filter((/** @type {Array<*>} */ d) => d[0] === 0);
        expect(connects.at(-1)[4]).toBe(true);
        expect(await during(() => refuse())).toBe(1);
    });

    it('a page that left on the load and came back by the bfcache loads again', async () => {
        await down();
        expect(await during(() => refuse())).toBe(1);
        window.dispatchEvent(new Event('pagehide'));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        expect(await during(() => refuse())).toBe(1);
    });

    it('a refusal reported after disconnect() or pagehide loads nothing', async () => {
        await down();
        window.dispatchEvent(new Event('pagehide'));
        expect(await during(() => refuse())).toBe(0);
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        const m = mock;
        m.restore();
        expect(await during(() => m.raw([2, REFUSED]))).toBe(0);
        mock = null;
    });

    // What it is told, in time to save its state: the load ends the page.
    describe('announced as arizona:disconnected', () => {
        /** @type {Array<any>} */
        let heard;
        /** @type {AbortController} */
        let off;
        /** @type {(() => void)|null} */
        let onHeard;
        beforeEach(() => {
            heard = [];
            onHeard = null;
            off = new AbortController();
            document.addEventListener(
                'arizona:disconnected',
                (e) => {
                    heard.push(/** @type {CustomEvent} */ (e).detail);
                    onHeard?.();
                },
                { signal: off.signal },
            );
        });
        afterEach(() => off.abort());
        const NOW = { code: REFUSED, reloadInMs: 0, willReconnect: true, requestId: null };

        it('once, before the load starts', async () => {
            await down();
            heard.length = 0;
            /** @type {number[]} */
            const started = [];
            onHeard = () => started.push(loads.replace.mock.calls.length);
            expect(await during(() => refuse())).toBe(1);
            expect(heard).toEqual([NOW]);
            expect(started).toEqual([0]);
            // The user cancelled it: no further load, nothing to announce.
            await during(() => refuse(true));
            expect(heard).toHaveLength(1);
        });

        it('with the delay of one that waits, and not again as it starts', async () => {
            vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
            vi.spyOn(console, 'error').mockImplementation(() => {});
            crowd();
            await down();
            heard.length = 0;
            await during(() => refuse());
            await during(() => refuse(true));
            expect(heard).toEqual([{ ...NOW, reloadInMs: 30000 }]);
            expect(await during(() => vi.advanceTimersByTime(30000))).toBe(1);
            expect(heard).toHaveLength(1);
        });

        it('for a pending navigation too: its load leaves the page', async () => {
            await down();
            heard.length = 0;
            navigate('/next');
            expect(await during(() => refuse())).toBe(1);
            expect(heard).toEqual([NOW]);
        });

        it('not while the load is held back', async () => {
            await down();
            heard.length = 0;
            window.dispatchEvent(new Event('beforeunload', { cancelable: true }));
            await during(() => refuse());
            expect(heard).toEqual([]);
        });

        it('a listener that throws does not stop the load', async () => {
            await down();
            const errors = catchErrors();
            onHeard = () => {
                throw new Error('listener');
            };
            expect(await during(() => refuse())).toBe(1);
            expect(errors).toEqual([new Error('listener')]);
        });

        it('a listener that navigates instead is told once, though the user cancels', async () => {
            vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
            await down();
            heard.length = 0;
            onHeard = () => navigate('/login');
            expect(await during(() => refuse())).toBe(1);
            for (let i = 0; i < 3; i++) {
                vi.advanceTimersByTime(120000);
                expect(await during(() => refuse(true))).toBe(0);
            }
            expect(heard).toEqual([NOW]);
        });

        it('a listener that disconnects stops the load, and a pending navigation', async () => {
            for (const pending of [false, true]) {
                await down();
                if (pending) navigate('/next');
                onHeard = () => mock.restore();
                expect(await during(() => refuse())).toBe(0);
                onHeard = null;
            }
        });
    });

    // A load would cancel it, a write queued behind it included.
    describe('while a fetch is in flight', () => {
        /** @type {Array<(ok: boolean) => void>} */
        let answers;
        const LATEST = { method: 'post', on_repeat: 'latest' };
        beforeEach(() => {
            vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
            answers = [];
            vi.spyOn(globalThis, 'fetch').mockImplementation(
                () =>
                    new Promise((resolve, reject) => {
                        answers.push((ok) =>
                            ok
                                ? resolve(
                                      /** @type {any} */ ({
                                          ok,
                                          status: 200,
                                          url: '',
                                          text: async () => '',
                                      }),
                                  )
                                : reject(new TypeError('offline')),
                        );
                    }),
            );
        });
        afterEach(() => vi.restoreAllMocks());
        const save = (opts = {}) =>
            mod.applyEffects([[JS_FETCH, '/save', { method: 'post', ...opts }]]);
        /** Let the answered request settle. */
        const settle = async () => {
            for (let i = 0; i < 10; i++) await Promise.resolve();
        };

        it('waits for its answer; the refusal after it loads the page', async () => {
            await down();
            save();
            const heard = vi.fn();
            document.addEventListener('arizona:disconnected', heard);
            expect(await during(() => refuse())).toBe(0);
            expect(await during(() => refuse(true))).toBe(0);
            expect(heard).not.toHaveBeenCalled();
            answers[0](true);
            await settle();
            expect(await during(() => refuse(true))).toBe(1);
            document.removeEventListener('arizona:disconnected', heard);
            expect(heard).toHaveBeenCalledOnce();
        });

        it('waits for one that fails too', async () => {
            await down();
            save();
            expect(await during(() => refuse())).toBe(0);
            answers[0](false);
            await settle();
            expect(await during(() => refuse(true))).toBe(1);
        });

        it('waits for the write queued behind it', async () => {
            await down();
            save(LATEST);
            save(LATEST);
            expect(answers).toHaveLength(1);
            expect(await during(() => refuse())).toBe(0);
            answers[0](true);
            await settle();
            expect(answers).toHaveLength(2);
            expect(await during(() => refuse(true))).toBe(0);
            answers[1](true);
            await settle();
            expect(await during(() => refuse(true))).toBe(1);
        });

        it('for two minutes at most, since a request may never settle', async () => {
            await down();
            save();
            expect(await during(() => refuse())).toBe(0);
            vi.advanceTimersByTime(119999);
            expect(await during(() => refuse(true))).toBe(0);
            vi.advanceTimersByTime(1);
            expect(await during(() => refuse(true))).toBe(1);
        });

        it('for two minutes from the refusal, not from one before the page was live again', async () => {
            await down();
            save();
            await during(() => refuse());
            mock.open(true);
            mock.resync();
            vi.advanceTimersByTime(200000);
            mock.close(1006);
            expect(await during(() => refuse())).toBe(0);
        });

        it('waits for one in flight as a load waiting out the failsafe has its turn', async () => {
            vi.spyOn(console, 'error').mockImplementation(() => {});
            crowd();
            await down();
            expect(await during(() => refuse())).toBe(0);
            save();
            expect(await during(() => vi.advanceTimersByTime(30000))).toBe(0);
            answers[0](true);
            await settle();
            await during(() => refuse(true));
            expect(await during(() => vi.advanceTimersByTime(30000))).toBe(1);
        });

        it('for two minutes from a later refusal once one found none in flight', async () => {
            vi.spyOn(console, 'error').mockImplementation(() => {});
            crowd();
            await down();
            save();
            expect(await during(() => refuse())).toBe(0);
            answers[0](true);
            await settle();
            await during(() => refuse(true)); // none in flight: its load waits its turn
            vi.advanceTimersByTime(20000);
            save();
            expect(await during(() => vi.advanceTimersByTime(10000))).toBe(0); // held
            vi.advanceTimersByTime(100000); // 130 s from the first hold, 100 s from this one
            expect(await during(() => refuse(true))).toBe(0);
            expect(vi.getTimerCount()).toBe(0); // held: no load waits its turn
        });

        it('a navigation pending as a waiting load has its turn leaves at once', async () => {
            vi.spyOn(console, 'error').mockImplementation(() => {});
            crowd();
            await down();
            await during(() => refuse());
            save();
            navigate('/next');
            await during(() => vi.advanceTimersByTime(30000));
            expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
        });

        it('a pending navigation leaves at once, as a link does', async () => {
            await down();
            save();
            navigate('/next');
            expect(await during(() => refuse())).toBe(1);
        });
    });

    describe('with nobody acting on the page', () => {
        const KEY = 'arizona:nav-loads';
        const WAIT = 30000;
        async function looping() {
            vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
            crowd();
            await down();
            return vi.spyOn(console, 'error').mockImplementation(() => {});
        }

        it('is counted, and waits once ten loads fell within five minutes', async () => {
            await down();
            await during(() => refuse());
            expect(JSON.parse(sessionStorage.getItem(KEY) ?? '[]')).toHaveLength(1);
            mock.restore();
            sessionStorage.clear();
            const error = await looping();
            expect(await during(() => refuse())).toBe(0);
            expect(error).toHaveBeenCalledOnce();
            // Refused again meanwhile: the same load, at the same time.
            expect(await during(() => vi.advanceTimersByTime(WAIT - 1))).toBe(0);
            expect(await during(() => refuse(true))).toBe(0);
            expect(await during(() => vi.advanceTimersByTime(1))).toBe(1);
        });

        it('one that waited its turn is not asked for again once the user cancels it', async () => {
            await looping();
            await during(() => refuse());
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(1);
            vi.advanceTimersByTime(120000);
            await during(() => refuse(true));
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(0);
        });

        it('a person on the page is not a loop: never counted nor delayed', async () => {
            await looping();
            person();
            expect(await during(() => refuse())).toBe(1);
        });

        /** The load of `/other`, a navigation's answer, waits its turn. */
        async function navLoadWaits() {
            await looping();
            mock.open(true);
            mock.resync();
            navigate('/next');
            const ref = mock.navs().at(-1)[2];
            const full = [[JS_NAVIGATE, '/other', { full: true, replace: true }]];
            expect(await during(() => mock.frame(null, full, false, ref))).toBe(0);
        }

        it('leaves a navigation load waiting its turn alone, a person acting or not', async () => {
            for (const acted of [false, true]) {
                await navLoadWaits();
                if (acted) person();
                mock.close(1006);
                expect(await during(() => refuse())).toBe(0);
                expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(1);
                expect(loads.replace).toHaveBeenCalledWith('http://localhost:3000/other');
                mock.restore();
                vi.useRealTimers();
                sessionStorage.clear();
            }
        });

        it('a navigation load waiting its turn outlives a 1000', async () => {
            await navLoadWaits();
            mock.close(1000);
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(1);
        });

        it('a pending navigation is not bounded, whoever issued it', async () => {
            await looping();
            navigate('/next');
            await during(() => refuse());
            expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
        });

        it('a navigation load waiting after a refused one was dropped outlives a mount', async () => {
            await looping();
            await during(() => refuse());
            mock.open(true);
            mock.resync(); // the page is allowed again: its load is dropped
            navigate('/next');
            const ref = mock.navs().at(-1)[2];
            const full = [[JS_NAVIGATE, '/other', { full: true, replace: true }]];
            await during(() => mock.frame(null, full, false, ref));
            mock.close(1006);
            mock.open(true);
            mock.resync();
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(1);
            expect(loads.replace).toHaveBeenCalledWith('http://localhost:3000/other');
        });

        it('a person acting while it waits loads the page at the next refusal', async () => {
            await looping();
            await during(() => refuse());
            person();
            expect(await during(() => refuse(true))).toBe(1);
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(0);
        });

        it('a navigation issued while it waits loads its own page at its turn', async () => {
            await looping();
            await during(() => refuse());
            navigate('/next');
            await during(() => vi.advanceTimersByTime(WAIT));
            expect(loads.replace.mock.calls).toEqual([['http://localhost:3000/next']]);
        });

        it('a waiting load is dropped when the server ends the page (1000)', async () => {
            await looping();
            await during(() => refuse());
            /** @type {Array<any>} */
            const heard = [];
            const hear = (/** @type {any} */ e) => heard.push(e.detail);
            document.addEventListener('arizona:disconnected', hear);
            mock.open(true);
            mock.close(1000);
            document.removeEventListener('arizona:disconnected', hear);
            expect(heard).toEqual([
                { code: 1000, reloadInMs: null, willReconnect: false, requestId: null },
            ]);
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(0);
        });

        it('a waiting load is dropped once the page is live again', async () => {
            await looping();
            await during(() => refuse());
            mock.open(true);
            mock.resync();
            expect(await during(() => vi.advanceTimersByTime(WAIT))).toBe(0);
        });
    });
});

// The state of an entry `loadEntry` loads crosses the load in sessionStorage.
describe('the state handed over to the page loaded in its entry', () => {
    const KEY = 'arizona:entry';
    const STATE = { _azIdx: 3, _azNav: 'patch', mine: 'kept' };
    /** When this document started, by the clock that stamps the load. */
    const started = () => Date.now() - performance.now();
    const hand = (over = {}) =>
        sessionStorage.setItem(
            KEY,
            JSON.stringify({
                href: 'http://localhost:3000/start#sec',
                state: STATE,
                length: history.length,
                at: started() - 100,
                ...over,
            }),
        );
    const load = async (state = null) => {
        history.replaceState(state, '', '/start#sec');
        await connected();
    };
    afterEach(() => sessionStorage.clear());

    it('is given back to the entry, once', async () => {
        hand();
        await load();
        expect(history.state).toEqual(STATE);
        expect(sessionStorage.getItem(KEY)).toBe(null);
        // The next navigation counts on from its position.
        navigate('/next');
        expect(history.state._azIdx).toBe(4);
    });

    for (const [name, over, state] of [
        ['of another URL', { href: 'http://localhost:3000/start' }, null],
        ['left behind by an earlier entry', { length: 99 }, null],
        ['of an older load', { at: started() - 6000 }, null],
        ['with no time', { at: undefined }, null],
        ['under a state of its own', {}, { own: 1 }],
        ['that is none', { state: null }, null],
    ]) {
        it(`is dropped ${name}`, async () => {
            hand(over);
            await load(state);
            expect(history.state).toEqual(state);
            expect(sessionStorage.getItem(KEY)).toBe(null);
        });
    }

    it('is given back when timeOrigin is off the wall clock', async () => {
        // As in a renderer older than a sleep or a clock correction.
        const own = Object.getOwnPropertyDescriptor(performance, 'timeOrigin');
        const off = performance.timeOrigin - 3_600_000;
        Object.defineProperty(performance, 'timeOrigin', { configurable: true, value: off });
        try {
            hand();
            await load();
        } finally {
            if (own) Object.defineProperty(performance, 'timeOrigin', own);
            else delete (/** @type {any} */ (performance).timeOrigin);
        }
        expect(history.state).toEqual(STATE);
    });

    it('is dropped when unreadable', async () => {
        sessionStorage.setItem(KEY, '{');
        await load();
        expect(history.state).toBe(null);
        expect(sessionStorage.getItem(KEY)).toBe(null);
    });
});
