import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { embedAttrs } from './test-proofs.js';

// The first socket of a page to open may open as a reconnect: its first attempt
// failed, or a bfcache restore spawned the worker. The layout, which no frame ever
// renders, must come alive all the same.

// Op codes (must match include/arizona_wire.hrl / include/arizona_effect.hrl).
const OP_REPLACE = 8;
const JS_DISPATCH_EVENT = 9;

const VIEW = '<main id="page" az-view><p id="inview" az-hook="Log"></p></main>';
const LAYOUT =
    '<div id="layout" az-hook="Log"></div>' +
    '<select id="sel" value="b"><option value="a">a</option><option value="b">b</option>' +
    `<option value="c">c</option></select>${VIEW}`;

/** @type {any} */
let mod = null;
/** @type {any} */
let worker = null;
/** @type {Array<string>} */
let log = [];
/** @type {() => void} */
let disconnect = () => {};

const says = (/** @type {...*} */ ...data) => worker.onmessage({ data });
const connect = () => {
    const unembed = embedAttrs();
    disconnect = mod.connect('/ws');
    unembed();
};
const resync = (/** @type {*} */ effects = null) =>
    says(0, [[OP_REPLACE, 'page', VIEW]], effects, true, null, null);
/** The first attempt fails; the next one opens, flagged a reconnect. */
const openLate = () => {
    says(2, 1006);
    says(1, true);
};
const select = () => /** @type {HTMLSelectElement} */ (document.getElementById('sel'));

beforeEach(async () => {
    vi.resetModules();
    mod = await import('./arizona.js');
    log = [];
    vi.stubGlobal(
        'Worker',
        class {
            constructor() {
                worker = this;
            }
            postMessage() {}
            terminate() {}
        },
    );
    mod.hooks.Log = {
        mounted() {
            log.push(`mounted ${this.el.id}`);
            this.off = new AbortController();
            const { signal } = this.off;
            document.addEventListener('ping', () => log.push(`ping ${this.el.id}`), { signal });
        },
        destroyed() {
            this.off.abort();
            log.push(`destroyed ${this.el.id}`);
        },
    };
    document.body.innerHTML = LAYOUT;
});

afterEach(() => {
    disconnect();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('hooks, when the first socket to open is a reconnect', () => {
    it('mount once each, with the resync', () => {
        connect();
        openLate();
        says(0, null, null, false, [], null, false); // the declared names, ahead of it
        expect(log).toEqual([]);
        resync();
        expect(log.sort()).toEqual(['mounted inview', 'mounted layout']);
    });

    it('are mounted before the effects of that frame', () => {
        connect();
        openLate();
        resync([[JS_DISPATCH_EVENT, 'ping', {}]]);
        expect(log).toContain('ping layout');
    });

    it('in the layout are not mounted again by a later reconnect', () => {
        connect();
        openLate();
        resync();
        log = [];
        openLate();
        resync();
        expect(log).toEqual(['destroyed inview', 'mounted inview']);
    });

    it('mount again on a second connect()', () => {
        connect();
        openLate();
        resync();
        disconnect();
        log = [];
        connect();
        openLate();
        resync();
        expect(log.sort()).toEqual(['mounted inview', 'mounted layout']);
    });

    it.each([true, false])('mount in a popped-out view (late open: %s)', async (late) => {
        // Kept across the resync, so only the page's own mount reaches it.
        const kept = '<p id="kept" az-nodiff="T" az-hook="Log"></p>';
        const view = (/** @type {string} */ inner) => `<main id="out" az-view>${inner}</main>`;
        const { _viewDocs } = await import('./arizona-docs.js');
        const pip = document.implementation.createHTMLDocument('pip');
        pip.body.innerHTML = view(kept);
        _viewDocs.set('out', pip);
        connect();
        if (late) {
            openLate();
            says(0, [[OP_REPLACE, 'out', view(kept)]], null, true, null, null);
        } else says(1, false);
        expect(log.filter((l) => l.endsWith('kept'))).toEqual(['mounted kept']);
        _viewDocs.delete('out');
    });

    it('still mount at the open of a first connect that succeeds', () => {
        connect();
        says(1, false);
        expect(log.sort()).toEqual(['mounted inview', 'mounted layout']);
        says(0, null, null, false, null, null);
        expect(log).toHaveLength(2);
    });
});

describe('a select in the layout', () => {
    it('shows the option its value names with no socket', () => {
        connect();
        expect(select().value).toBe('b');
    });

    it('keeps what the user picked before the page mounted', () => {
        connect();
        select().value = 'c';
        // A browser drops the pick when a script marks another option after it, which
        // jsdom may not: the marks must not move either.
        const marks = () => [...select().options].map((o) => o.defaultSelected);
        const before = marks();
        openLate();
        resync();
        expect(select().value).toBe('c');
        expect(marks()).toEqual(before);
    });

    it('is left alone when disconnect() comes before the document is parsed', () => {
        const state = vi.spyOn(document, 'readyState', 'get').mockReturnValue('loading');
        connect();
        disconnect();
        state.mockReturnValue('interactive');
        document.dispatchEvent(new Event('DOMContentLoaded'));
        expect(select().value).toBe('a');
    });

    it('parsed after connect() is applied once the document is', () => {
        document.body.innerHTML = VIEW;
        const state = vi.spyOn(document, 'readyState', 'get').mockReturnValue('loading');
        connect();
        document.body.insertAdjacentHTML('afterbegin', LAYOUT.replace(VIEW, ''));
        state.mockReturnValue('interactive');
        document.dispatchEvent(new Event('DOMContentLoaded'));
        expect(select().value).toBe('b');
    });
});
