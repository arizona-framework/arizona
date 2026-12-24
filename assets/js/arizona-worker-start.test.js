import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { embedAttrs } from './test-proofs.js';

// A worker that never starts (its script fails to load, or throws before its first
// message) opens no socket, so no close ever reports the outage: the page announces
// it, and every navigation is a page load until a respawn succeeds.

// Op codes (must match include/arizona_wire.hrl / include/arizona_effect.hrl).
const OP_REPLACE = 8;
const JS_NAVIGATE = 10;
const JS_TRANSITION = 20;

const PAGE =
    '<main id="page" az-view><form id="f"><input name="x" value=""></form>' +
    '<a id="link" az-navigate href="/next">next</a></main>';
const FAILED = { code: null, reloadInMs: null, willReconnect: false, requestId: null };

/** @type {any} */
let mod = null;
/** @type {Array<any>} */
let workers = [];
/** What the next `new Worker` throws, if anything. @type {Error|null} */
let ctorError = null;
/** @type {Array<[string, any]>} */
let events = [];
/** @type {() => void} */
let disconnect = () => {};
/** @type {any} */
let error;
const record = (/** @type {Event} */ e) =>
    events.push([e.type, /** @type {CustomEvent} */ (e).detail]);

class MockWorker {
    constructor() {
        if (ctorError) throw ctorError;
        /** @type {Array<Array<*>>} */
        this.posted = [];
        /** @type {any} */
        this.onmessage = null;
        /** @type {any} */
        this.onerror = null;
        this.terminate = vi.fn();
        workers.push(this);
    }

    /** @param {Array<*>} data */
    postMessage(data) {
        this.posted.push(data);
    }

    /** @param {...*} data */
    says(...data) {
        this.onmessage({ data });
    }

    /** As the browser reports a script that did not load: no message. */
    fails(init = {}) {
        this.onerror(Object.assign(new Event('error'), init));
    }

    /** Open the socket and mount the view. */
    mounts(reconnect = false) {
        this.says(4, false);
        this.says(1, reconnect);
        this.says(0, reconnect ? [[OP_REPLACE, 'page', PAGE]] : null, null, reconnect, null, null);
    }
}

const worker = () => workers.at(-1);
const disconnects = () => events.filter(([t]) => t === 'arizona:disconnected').map(([, d]) => d);
const hide = () => window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
const restore = () =>
    window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
const connect = () => {
    const unembed = embedAttrs();
    disconnect = mod.connect('/ws');
    unembed();
};

/** Run `fn` with page loads recorded instead of made. */
async function loads(/** @type {() => void|Promise<void>} */ fn) {
    /** @type {Array<[string, string?]>} */
    const made = [];
    const { href, origin, pathname, search, hash } = window.location;
    vi.stubGlobal('location', {
        href,
        origin,
        pathname,
        search,
        hash,
        assign: (/** @type {string} */ u) => made.push(['assign', new URL(u).pathname]),
        replace: (/** @type {string} */ u) => made.push(['replace', new URL(u).pathname]),
        reload: () => made.push(['reload']),
    });
    await fn();
    await Promise.resolve();
    vi.unstubAllGlobals();
    vi.stubGlobal('Worker', MockWorker);
    return made;
}

/** A link click's own fate: true when it was left to the browser. */
function clickLeftToBrowser() {
    const e = new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 });
    let prevented = true;
    // jsdom cannot follow the link: note the outcome, then stop it.
    window.addEventListener(
        'click',
        (ev) => {
            prevented = ev.defaultPrevented;
            ev.preventDefault();
        },
        { once: true },
    );
    /** @type {any} */ (document.getElementById('link')).dispatchEvent(e);
    return !prevented;
}

beforeEach(async () => {
    vi.useFakeTimers();
    vi.resetModules();
    mod = await import('./arizona.js');
    workers = [];
    ctorError = null;
    events = [];
    disconnect = () => {};
    vi.stubGlobal('Worker', MockWorker);
    error = vi.spyOn(console, 'error').mockImplementation(() => {});
    vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
    history.replaceState(null, '', '/start');
    document.body.innerHTML = PAGE;
    document.documentElement.className = '';
    document.addEventListener('arizona:connected', record);
    document.addEventListener('arizona:disconnected', record);
});

afterEach(() => {
    disconnect();
    document.removeEventListener('arizona:connected', record);
    document.removeEventListener('arizona:disconnected', record);
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
    history.replaceState(null, '', '/');
});

describe('a worker that fails before its first message', () => {
    it('announces once that nothing will reconnect, with no message', () => {
        connect();
        worker().fails({ message: 'secret-token' });
        expect(events).toEqual([['arizona:disconnected', FAILED]]);
        expect(error).toHaveBeenCalledWith('[arizona] worker error:', 'secret-token');
        expect(document.documentElement.classList.contains('az-disconnected')).toBe(true);
        expect(worker().terminate).toHaveBeenCalled();
        // A second error of the same worker is the same failure.
        worker().fails();
        expect(disconnects()).toHaveLength(1);
    });

    it('after its first message only logs', () => {
        connect();
        worker().says(4, false);
        worker().fails({ message: 'boom' });
        expect(events).toEqual([]);
        expect(error).toHaveBeenCalledWith('[arizona] worker error:', 'boom');
        expect(worker().terminate).not.toHaveBeenCalled();
    });

    it('of a retired connection announces nothing', () => {
        connect();
        const retired = worker();
        disconnect();
        retired.fails();
        expect(events).toEqual([]);
        connect();
        retired.fails();
        expect(events).toEqual([]);
        expect(worker().terminate).not.toHaveBeenCalled();
    });

    it('lets a listener connect again', () => {
        connect();
        document.addEventListener('arizona:disconnected', () => connect(), { once: true });
        vi.spyOn(console, 'warn').mockImplementation(() => {});
        worker().fails();
        expect(workers).toHaveLength(2);
        worker().mounts();
        expect(events.at(-1)).toEqual(['arizona:connected', { reconnect: false }]);
    });
});

describe('a Worker constructor that throws', () => {
    const boom = new Error('SecurityError');

    it('is announced to a listener added right after connect(), and rethrown', () => {
        document.removeEventListener('arizona:disconnected', record);
        ctorError = boom;
        expect(connect).not.toThrow();
        document.addEventListener('arizona:disconnected', record);
        expect(events).toEqual([]);
        // The timer's own throw is what reaches `window`'s `error` event.
        expect(() => vi.runAllTimers()).toThrow(boom);
        expect(events).toEqual([['arizona:disconnected', FAILED]]);
    });

    it('is only rethrown when disconnect() came first', () => {
        ctorError = boom;
        connect();
        disconnect();
        expect(() => vi.runAllTimers()).toThrow(boom);
        expect(events).toEqual([]);
    });

    it('leaves alone a worker a pageshow spawned meanwhile', () => {
        ctorError = boom;
        connect();
        hide();
        ctorError = null;
        restore();
        expect(() => vi.runAllTimers()).toThrow(boom);
        expect(events).toEqual([]);
        expect(worker().terminate).not.toHaveBeenCalled();
    });

    it('has a navigation run right after connect() load its page', async () => {
        ctorError = boom;
        connect();
        const made = await loads(() => mod.applyEffects([[JS_NAVIGATE, '/next', {}]]));
        expect(made).toEqual([['assign', '/next']]);
        expect(() => vi.runAllTimers()).toThrow(boom);
    });
});

describe('after a failed start', () => {
    /** The first worker fails, or one a bfcache restore spawned on a mounted page. */
    const failed = (/** @type {boolean} */ mounted) => {
        connect();
        if (mounted) {
            worker().mounts();
            hide();
            restore();
        }
        worker().fails();
    };

    for (const mounted of [false, true]) {
        describe(mounted ? 'of a respawn' : 'of the first connect', () => {
            it('an effect navigate loads its page', async () => {
                failed(mounted);
                const made = await loads(() => mod.applyEffects([[JS_NAVIGATE, '/next', {}]]));
                expect(made).toEqual([['assign', '/next']]);
            });

            it('a link is left to the browser', () => {
                failed(mounted);
                expect(clickLeftToBrowser()).toBe(true);
            });

            it('Back loads the page', async () => {
                failed(mounted);
                history.replaceState(null, '', '/other');
                const made = await loads(() => {
                    window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
                    // Once the traversal is over.
                    vi.advanceTimersByTime(0);
                });
                expect(made).toEqual([['replace', '/other']]);
            });

            it('a navigate-only submit loads its page', async () => {
                failed(mounted);
                const form = /** @type {HTMLFormElement} */ (document.getElementById('f'));
                form.setAttribute('az-submit', JSON.stringify([JS_NAVIGATE, '/next', {}]));
                const made = await loads(() =>
                    form.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true })),
                );
                expect(made).toEqual([['assign', '/next']]);
            });
        });
    }

    it('loads the navigation a respawn was to carry', async () => {
        connect();
        worker().mounts();
        mod.applyEffects([[JS_NAVIGATE, '/next', {}]]); // owed its reply
        hide();
        restore();
        const made = await loads(() => worker().fails());
        expect(made).toEqual([['replace', '/next']]);
        expect(disconnects()).toEqual([FAILED]);
    });

    it('leaves a page load already under way alone', async () => {
        connect();
        worker().mounts();
        mod.applyEffects([[JS_NAVIGATE, '/next', {}]]); // owed its reply
        hide();
        restore();
        const made = await loads(async () => {
            mod.applyEffects([[JS_NAVIGATE, '/other', { full: true }]]);
            await Promise.resolve(); // a load starts in a microtask
            worker().fails();
        });
        expect(made).toEqual([['assign', '/other']]);
    });

    it('voids a mount whose view transition runs only afterwards', async () => {
        /** @type {Array<() => void>} */
        const updates = [];
        /** @type {any} */ (document).startViewTransition = (/** @type {any} */ arg) => {
            updates.push(typeof arg === 'object' ? arg.update : arg);
            return { ready: Promise.resolve(), finished: Promise.resolve() };
        };
        vi.stubGlobal('matchMedia', () => ({ matches: false }));
        try {
            connect();
            worker().says(4, false);
            worker().says(1, false);
            mod.applyEffects([[JS_TRANSITION, {}, [[JS_NAVIGATE, '/next', {}]]]]);
            worker().says(0, [[OP_REPLACE, 'page', PAGE]], null, false, null, null);
            expect(updates).toHaveLength(1);
            hide();
            restore();
            worker().fails();
            for (const update of updates) update();
            expect(events).toEqual([['arizona:disconnected', FAILED]]);
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
    });

    it('a pagehide saves what was typed, for the respawn to restore', () => {
        failed(false);
        /** @type {any} */ (document.querySelector('[name=x]')).value = 'typed';
        hide();
        restore();
        worker().mounts(true);
        expect(/** @type {any} */ (document.querySelector('[name=x]')).value).toBe('typed');
        expect(events.at(-1)).toEqual(['arizona:connected', { reconnect: false }]);
    });

    it('each failed respawn is announced', () => {
        failed(true);
        hide();
        restore();
        worker().fails();
        expect(disconnects()).toEqual([FAILED, FAILED]);
    });
});

describe('willReconnect', () => {
    it('turns true when a respawn starts and its attempts fail, once', () => {
        connect();
        worker().fails();
        hide();
        restore();
        worker().says(4, false);
        worker().says(2, 1006);
        worker().says(2, 1006);
        expect(disconnects()).toEqual([
            FAILED,
            { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
        ]);
    });

    it('turns false when the server ends the page during an announced outage', () => {
        connect();
        worker().mounts();
        worker().says(2, 1006);
        worker().says(1, true);
        worker().says(2, 1000);
        expect(disconnects()).toEqual([
            { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            { code: 1000, reloadInMs: null, willReconnect: false, requestId: null },
        ]);
    });

    it('stays true while a mount-failure reload is pending', () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        connect();
        worker().says(4, false);
        worker().says(1, false);
        worker().says(2, 4501);
        worker().says(1, true);
        worker().says(2, 1000);
        expect(disconnects()).toEqual([
            { code: 4501, reloadInMs: 7500, willReconnect: true, requestId: null },
        ]);
    });
});
