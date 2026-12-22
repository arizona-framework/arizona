import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { embedAttrs } from './test-proofs.js';

// Op codes (must match include/arizona_wire.hrl / include/arizona_effect.hrl).
const OP_TEXT = 0;
const OP_REPLACE = 8;
const JS_PUSH_EVENT = 0;
const JS_NAVIGATE = 10;
const JS_PATCH = 24;

// Between posting a navigate frame and receiving its OP_REPLACE the old DOM is
// still on screen, but the server has already replaced the root view. An event
// raised there is dispatched by view id alone and would reach the NEW root (which
// often shares the id), so the client drops it, as a full page load would.

const PAGE = '<main id="page" az-view><button az="0" az-click=\'[0,"bump"]\'></button></main>';
const NEW_PAGE = '<main id="page" az-view><button az="0" az-click=\'[0,"inc"]\'></button></main>';

/** @type {any} */
let mod = null;
/** @type {any} */
let mock = null;

/** Mock the Worker + connect(); mirrors the harness in arizona.test.js. */
function setupMockWorker() {
    /** @type {Array<Array<*>>} */
    const posted = [];
    /** @type {any} */
    let onmessage = null;
    const worker = {
        postMessage: (/** @type {Array<*>} */ d) => posted.push(d),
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
    // As the worker reports it: the reply to a navigate/patch frame put its page on
    // screen unless it navigates again.
    /** @type {(ops: *, effects?: *, resync?: boolean, ref?: number|null) => void} */
    const frame = (ops, effects = null, resync = false, ref = null) => {
        const nav = posted.some((d) => d[0] === 1 && d[2]?.ref === ref);
        const again = (effects ?? []).some(
            (/** @type {Array<*>} */ c) => c[0] === JS_NAVIGATE || c[0] === JS_PATCH,
        );
        worker.onmessage({ data: [0, ops, effects, resync, null, ref, nav && !again] });
    };
    // The server answers every navigate/patch frame, in order, with one frame
    // carrying its reply ref back.
    let answered = 0;
    const owed = () =>
        sent()
            .filter((m) => m[0] === 'navigate' || m[0] === 'patch')
            .map((m) => m[2]);
    return {
        open: (reconnect = false) => worker.onmessage({ data: [1, reconnect] }),
        close: (/** @type {number} */ code) => worker.onmessage({ data: [2, code] }),
        frame,
        answer: (/** @type {*} */ ops, /** @type {*} */ effects = null) =>
            frame(ops, effects, false, owed()[answered++]),
        sent,
        restore: () => {
            disconnect();
            globalThis.Worker = OrigWorker;
        },
    };
}

/** A fresh module, connected, with the old page on screen. */
async function connected() {
    vi.resetModules();
    mod = await import('./arizona.js');
    document.body.innerHTML = PAGE;
    mock = setupMockWorker();
    mock.open();
}

/** The view events sent so far (navigate/patch frames excluded). */
const events = () =>
    mock.sent().filter((/** @type {Array<*>} */ m) => m[0] !== 'navigate' && m[0] !== 'patch');
const click = () => /** @type {HTMLElement} */ (document.querySelector('button')).click();
const navigate = (/** @type {string} */ path) => mod.applyEffects([[JS_NAVIGATE, path, {}]]);
const replace = () => mock.answer([[OP_REPLACE, 'page', NEW_PAGE]]);

beforeEach(() => {
    history.replaceState(null, '', '/start');
    vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
});

afterEach(() => {
    if (mock) mock.restore();
    mock = null;
    vi.useRealTimers();
    vi.restoreAllMocks();
    history.replaceState(null, '', '/');
});

describe('navigate page-swap window', () => {
    it('drops an old-page event sent before the OP_REPLACE, sends one after', async () => {
        await connected();
        navigate('/next');
        expect(mock.sent()).toContainEqual([
            'navigate',
            { path: '/next', qs: '' },
            expect.any(Number),
        ]);

        click();
        mod.pushEventTo('page', 'bump', {});
        mod.pushEvent('bump', {});
        mod.applyEffects([[JS_PUSH_EVENT, 'relayed', {}]]);
        expect(events()).toEqual([]);

        replace();
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('an az-navigate click arms the window, and a hook pushEvent is dropped', async () => {
        await connected();
        /** @type {any} */
        let hook = null;
        mod.hooks.Probe = {
            mounted() {
                hook = this;
            },
        };
        document.body.insertAdjacentHTML(
            'beforeend',
            '<div id="h" az-hook="Probe"></div><a id="l" az-navigate href="/next">n</a>',
        );
        mod.mountHooks(document);
        /** @type {HTMLElement} */ (document.getElementById('l')).click();
        expect(mock.sent()).toContainEqual([
            'navigate',
            { path: '/next', qs: '' },
            expect.any(Number),
        ]);

        click();
        hook.pushEvent('hooked', {});
        expect(events()).toEqual([]);
        replace();
        hook.pushEvent('hooked', {});
        expect(events()).toEqual([[null, 'hooked', {}]]);
    });

    it('an old-page diff frame ahead of the reply does not close the window', async () => {
        await connected();
        navigate('/next');
        mock.frame([[OP_TEXT, 'page:0', 'tick']]);
        click();
        expect(events()).toEqual([]);
    });

    // A timer redirect the old page pushes is a navigate of its own, not the
    // answer to the one in flight: with the push settling it, the window would
    // close on that navigate's reply while the redirect's is still owed.
    it('a navigate effect in an old-page push does not settle the navigate in flight', async () => {
        await connected();
        navigate('/next');
        mock.frame(null, [[JS_NAVIGATE, '/timer']]);
        replace(); // /next's reply: /timer is still in flight
        click();
        expect(events()).toEqual([]);
        replace(); // /timer's reply
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    // A cross-handler patch is answered by an OP_REPLACE; it answers the patch,
    // not a navigate sent after it.
    it('a patch degraded to a replace does not settle a navigate', async () => {
        await connected();
        mod.applyEffects([[JS_PATCH, '/other?tab=2', {}]]);
        navigate('/next');
        replace(); // the patch's reply
        click();
        expect(events()).toEqual([]);
        replace(); // the navigate's reply
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('a push_event effect in the OP_REPLACE frame goes out', async () => {
        await connected();
        navigate('/next');
        mock.answer([[OP_REPLACE, 'page', NEW_PAGE]], [[JS_PUSH_EVENT, 'ready', {}]]);
        expect(events()).toEqual([[null, 'ready', {}]]);
    });

    it('a patch does not block events', async () => {
        await connected();
        mod.applyEffects([[JS_PATCH, '/start?tab=2', {}]]);
        expect(mock.sent()).toContainEqual([
            'patch',
            { path: '/start', qs: 'tab=2' },
            expect.any(Number),
        ]);
        click();
        expect(events()).toEqual([['page', 'bump', {}]]);
    });

    it('a full-page navigate reply closes the window (the server kept the view)', async () => {
        await connected();
        navigate('/next');
        const assign = vi.fn();
        vi.stubGlobal('location', { assign, href: 'http://localhost/' });
        mock.answer(null, [[JS_NAVIGATE, '/next', { full: true }]]);
        // The load starts in a microtask (`loadPage`).
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(assign).toHaveBeenCalledWith(new URL('/next', document.baseURI).href);
        click();
        expect(events()).toEqual([['page', 'bump', {}]]);
    });

    it('a redirect reply re-arms the window for its own navigate', async () => {
        await connected();
        navigate('/admin');
        mock.answer(null, [[JS_NAVIGATE, '/login']]);
        expect(mock.sent()).toContainEqual([
            'navigate',
            { path: '/login', qs: '' },
            expect.any(Number),
        ]);
        click();
        expect(events()).toEqual([]);
        replace();
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('a close keeps the window through the resync, until the navigate sent again is answered', async () => {
        await connected();
        navigate('/next');
        mock.close(1006);
        mock.open(true);
        click();
        expect(events()).toEqual([]);
        // The resync puts the page on screen back; the lost navigate goes out again
        // in the same apply, so the window stays shut.
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, true);
        click();
        expect(events()).toEqual([]);
        const navs = mock.sent().filter((m) => m[0] === 'navigate');
        expect(navs.length).toBe(2);
        mock.frame([[OP_REPLACE, 'page', NEW_PAGE]], null, false, navs[1][2]);
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('a navigate posted while disconnected arms nothing', async () => {
        await connected();
        mock.close(1006);
        navigate('/next');
        mock.open(true);
        mod.pushEvent('bump', {});
        expect(events()).toEqual([[null, 'bump', {}]]);
    });

    // The app tore the connection down: a navigate or patch then pushes no entry,
    // which would leave the old page on screen under the new URL, and loads nothing.
    it('a navigate or patch effect after disconnect() leaves history alone', async () => {
        await connected();
        mock.restore();
        mock = null;
        const before = history.length;
        const loc = { assign: vi.fn(), replace: vi.fn(), reload: vi.fn() };
        vi.stubGlobal('location', {
            ...loc,
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
            hash: '',
        });
        try {
            mod.applyEffects([[JS_NAVIGATE, '/next', {}]]);
            mod.applyEffects([[JS_PATCH, '/start?tab=2', {}]]);
        } finally {
            vi.unstubAllGlobals();
        }
        expect(history.length).toBe(before);
        expect(window.location.pathname + window.location.search).toBe('/start');
        expect(loc.assign).not.toHaveBeenCalled();
        expect(loc.replace).not.toHaveBeenCalled();
    });

    it('popstate arms the window for a navigate but not for a patch', async () => {
        await connected();
        history.pushState({ _azNav: 'patch' }, '', '/start?tab=3');
        window.dispatchEvent(new PopStateEvent('popstate', { state: { _azNav: 'patch' } }));
        mod.pushEvent('a', {});
        history.pushState(null, '', '/other');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        mod.pushEvent('b', {});
        expect(mock.sent()).toContainEqual([
            'navigate',
            { path: '/other', qs: '' },
            expect.any(Number),
        ]);
        expect(events()).toEqual([[null, 'a', {}]]);
    });

    it('a debounced send raised before the navigate is dropped after the swap', async () => {
        vi.useFakeTimers();
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><input id="inp" az-change=\'[[0,"change"]]\' az-debounce="200" /></main>';
        /** @type {HTMLElement} */ (document.getElementById('inp')).dispatchEvent(
            new Event('change', { bubbles: true }),
        );
        navigate('/next');
        replace();
        vi.advanceTimersByTime(300);
        expect(events()).toEqual([]);
    });

    // The old DOM stays live inside the window, so an event can still be raised
    // there; its debounce firing after the swap must not reach the new root.
    it('a debounced send raised inside the window is dropped after the swap', async () => {
        vi.useFakeTimers();
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><input id="inp" az-change=\'[[0,"typed"]]\' az-debounce="200" /></main>';
        navigate('/next');
        /** @type {HTMLElement} */ (document.getElementById('inp')).dispatchEvent(
            new Event('change', { bubbles: true }),
        );
        replace();
        vi.advanceTimersByTime(300);
        expect(events()).toEqual([]);
    });

    // A patch arms no window, but the server may degrade it to a replace: that puts
    // a new page on screen, which the old page's debounced event must not reach.
    it('a debounced send raised before a patch the server degraded to a replace is dropped after it', async () => {
        vi.useFakeTimers();
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><input id="inp" az-change=\'[[0,"typed"]]\' az-debounce="200" /></main>';
        /** @type {HTMLElement} */ (document.getElementById('inp')).dispatchEvent(
            new Event('change', { bubbles: true }),
        );
        mod.applyEffects([[JS_PATCH, '/other', {}]]);
        mock.answer([[OP_REPLACE, 'page', NEW_PAGE]]);
        vi.advanceTimersByTime(300);
        expect(events()).toEqual([]);
    });

    it('a debounced send raised before a patch kept in place goes out', async () => {
        vi.useFakeTimers();
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><input id="inp" az-change=\'[[0,"typed"]]\' az-debounce="200" /></main>';
        /** @type {HTMLElement} */ (document.getElementById('inp')).dispatchEvent(
            new Event('change', { bubbles: true }),
        );
        mod.applyEffects([[JS_PATCH, '/start?tab=2', {}]]);
        mock.answer([[OP_TEXT, 'page:0', 'x']]);
        vi.advanceTimersByTime(300);
        expect(events()).toEqual([['page', 'typed', { value: '' }]]);
    });

    // A full load the server answered the navigate with replaced no page: until it
    // unloads this one (or for good, when the user cancels it), the old view is live.
    it('a debounced send raised before a navigate answered with a full load goes out', async () => {
        vi.useFakeTimers();
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><input id="inp" az-change=\'[[0,"typed"]]\' az-debounce="200" /></main>';
        /** @type {HTMLElement} */ (document.getElementById('inp')).dispatchEvent(
            new Event('change', { bubbles: true }),
        );
        navigate('/next');
        vi.stubGlobal('location', { assign: vi.fn(), href: 'http://localhost/' });
        mock.answer(null, [[JS_NAVIGATE, '/next', { full: true }]]);
        await Promise.resolve();
        vi.unstubAllGlobals();
        vi.advanceTimersByTime(300);
        expect(events()).toEqual([['page', 'typed', { value: '' }]]);
    });

    it('a debounced send raised while a navigate was owed goes out when the answer was a full load', async () => {
        vi.useFakeTimers();
        await connected();
        document.body.innerHTML =
            '<main id="page" az-view><input id="inp" az-change=\'[[0,"typed"]]\' az-debounce="200" /></main>';
        navigate('/next');
        /** @type {HTMLElement} */ (document.getElementById('inp')).dispatchEvent(
            new Event('change', { bubbles: true }),
        );
        vi.stubGlobal('location', { assign: vi.fn(), href: 'http://localhost/' });
        mock.answer(null, [[JS_NAVIGATE, '/next', { full: true }]]);
        await Promise.resolve();
        vi.unstubAllGlobals();
        vi.advanceTimersByTime(300);
        expect(events()).toEqual([['page', 'typed', { value: '' }]]);
    });

    it('a dropped event is reported by name, not silently', async () => {
        await connected();
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        navigate('/next');
        click();
        expect(events()).toEqual([]);
        expect(warn).toHaveBeenCalledWith(expect.stringContaining('"bump"'));
        // The payload never reaches the log (it may carry form fields).
        warn.mockClear();
        mod.pushEvent('secretive', { password: 'hunter2' });
        expect(warn.mock.calls.flat().join(' ')).not.toContain('hunter2');
    });

    it('back-to-back navigates keep the window open until the last reply', async () => {
        await connected();
        navigate('/a');
        navigate('/b');
        replace(); // /a's reply: /b is still in flight
        click();
        expect(events()).toEqual([]);
        replace(); // /b's reply
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('a redirect reply to an older navigate re-arms nothing: newer wins', async () => {
        await connected();
        navigate('/admin');
        navigate('/b');
        mock.answer(null, [[JS_NAVIGATE, '/login']]); // /admin's reply: its redirect dropped
        click();
        expect(events()).toEqual([]); // /b still in flight
        replace(); // /b's reply
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
        expect(
            mock
                .sent()
                .filter((m) => m[0] === 'navigate')
                .map((m) => m[1].path),
        ).toEqual(['/admin', '/b']);
    });

    it('a full-page navigate reply to an older navigate loads nothing, the newer one awaited', async () => {
        await connected();
        navigate('/a');
        navigate('/b');
        const assign = vi.fn();
        const replaceLoad = vi.fn();
        vi.stubGlobal('location', { assign, replace: replaceLoad, href: 'http://localhost/' });
        mock.answer(null, [[JS_NAVIGATE, '/a', { full: true }]]);
        // A load would start in a microtask (`loadPage`).
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(assign).not.toHaveBeenCalled();
        expect(replaceLoad).not.toHaveBeenCalled();
        click();
        expect(events()).toEqual([]);
    });

    it('a close with navigates in flight sends the last again after the resync, and waits for it', async () => {
        await connected();
        navigate('/a');
        navigate('/b');
        mock.close(1006);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, true);
        const navs = mock.sent().filter((m) => m[0] === 'navigate');
        expect(navs.map((m) => m[1].path)).toEqual(['/a', '/b', '/b']);
        click();
        expect(events()).toEqual([]);
        mock.frame([[OP_REPLACE, 'page', NEW_PAGE]], null, false, navs[2][2]);
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('a bfcache round trip with a navigate in flight sends it again after the resync', async () => {
        await connected();
        navigate('/a');
        window.dispatchEvent(new Event('pagehide'));
        const show = new Event('pageshow');
        Object.defineProperty(show, 'persisted', { value: true });
        window.dispatchEvent(show);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', PAGE]], null, true);
        const navs = mock.sent().filter((m) => m[0] === 'navigate');
        expect(navs.map((m) => m[1].path)).toEqual(['/a', '/a']);
        click();
        expect(events()).toEqual([]);
        mock.frame([[OP_REPLACE, 'page', NEW_PAGE]], null, false, navs[1][2]);
        click();
        expect(events()).toEqual([['page', 'inc', {}]]);
    });

    it('a client-triggered navigate effect is not taken as a reply', async () => {
        await connected();
        navigate('/a');
        // An event-attribute navigate the user fires runs through executeJS, not
        // a server frame: it adds a navigate, it does not answer one.
        navigate('/b');
        replace();
        click();
        expect(events()).toEqual([]);
    });

    it('disconnect() clears a pending window', async () => {
        await connected();
        navigate('/next');
        mock.restore();
        mock = setupMockWorker();
        mock.open();
        mod.pushEvent('bump', {});
        expect(events()).toEqual([[null, 'bump', {}]]);
    });
});

describe('isFragmentOfPage', () => {
    // On /start: only a fragment of this very URL -- origin, path and query -- is.
    it.each([
        ['#x', true],
        ['#', true],
        ['/start#x', true],
        ['/start', false],
        ['/other#x', false],
        ['/start?q=1#x', false],
        // An empty query is still a query: the browser loads `/start?` from `/start`.
        ['/start?#x', false],
        ['https://elsewhere.example/start#x', false],
    ])('%s is %s', async (url, expected) => {
        const { isFragmentOfPage } = await import('./arizona-util.js');
        expect(isFragmentOfPage(new URL(url, window.location.href))).toBe(expected);
    });

    // On /start?a: a query of the same presence but another value is another page.
    it.each([
        ['/start?a#x', true],
        ['/start?b#x', false],
        ['/start#x', false],
    ])('on /start?a, %s is %s', async (url, expected) => {
        history.replaceState(null, '', '/start?a');
        const { isFragmentOfPage } = await import('./arizona-util.js');
        expect(isFragmentOfPage(new URL(url, window.location.href))).toBe(expected);
    });

    // A navigate to a fragment of this page only scrolls; one under an empty query
    // is another page, which the browser would load, so it asks the server for it.
    it.each([
        ['/start#x', false],
        ['/start?#x', true],
    ])('a navigate to %s on /start sends a frame: %s', async (url, frame) => {
        await connected();
        navigate(url);
        expect(mock.sent().some((m) => m[0] === 'navigate')).toBe(frame);
    });

    // The same through an az-navigate click.
    it.each([
        ['/start#x', false],
        ['/start?#x', true],
    ])('an az-navigate click to %s on /start sends a frame: %s', async (url, frame) => {
        await connected();
        const a = document.createElement('a');
        a.setAttribute('href', url);
        a.setAttribute('az-navigate', '');
        document.body.appendChild(a);
        a.dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 }));
        expect(mock.sent().some((m) => m[0] === 'navigate')).toBe(frame);
    });

    // The page loaded at connect is the one popstate compares with, its empty
    // query included: on `/start?`, landing on `/start?#x` only scrolls, and
    // landing on `/start#x` is another page.
    it.each([
        ['/start?#x', 0],
        ['/start#x', 1],
    ])('a popstate onto %s on a page loaded at /start? sends %s frames', async (url, n) => {
        history.replaceState(null, '', '/start?');
        await connected();
        history.replaceState(null, '', url);
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        expect(mock.sent().filter((m) => m[0] === 'navigate')).toHaveLength(n);
    });

    // Back and Forward across that edge cross between two pages, so each asks the
    // server again; across a fragment of the page they only scroll.
    it.each([
        ['/start#x', []],
        [
            '/start?#x',
            [
                { path: '/start', qs: '' },
                { path: '/start', qs: '' },
            ],
        ],
    ])('Back and Forward between /start and %s', async (url, frames) => {
        await connected();
        navigate(url);
        const before = mock.sent().filter((m) => m[0] === 'navigate').length;
        if (before > 0) replace();
        history.replaceState(null, '', '/start');
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        history.replaceState(null, '', url);
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        const navs = mock.sent().filter((m) => m[0] === 'navigate');
        expect(navs.slice(before).map((m) => m[1])).toEqual(frames);
    });
});
