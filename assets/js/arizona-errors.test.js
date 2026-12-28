import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { catchErrors } from './test-errors.js';

// A throw the client contains, so the rest of its batch still runs, reaches
// `window`'s `error` event as an uncaught one does: the very object thrown.

// Op codes (must match include/arizona_wire.hrl / include/arizona_effect.hrl).
const OP_TEXT = 0;
const OP_SET_ATTR = 1;
const OP_ITEM_PATCH = 7;
const JS_PUSH_EVENT = 0;
const JS_SET_TITLE = 14;
const JS_TRANSITION = 20;
const JS_FETCH = 22;

/** @type {any} */
let mod = null;
/** @type {any} */
let worker = null;
/** @type {() => void} */
let disconnect = () => {};
/** The reply ref of the last event sent. */
/** @type {*} */
let ref = null;
/** @type {import('vitest').MockInstance} */
let log;
/** @type {import('vitest').MockInstance} */
let warn;

/** What setting the title to a key throws: a command that fails with a known object. */
/** @type {Record<string, unknown>} */
const THROWS = { a: new Error('a'), b: new Error('b'), text: 'no Error' };
const fails = (/** @type {string} */ key) => [JS_SET_TITLE, key];

const says = (/** @type {...*} */ ...data) => worker.onmessage({ data });
const frame = (/** @type {*} */ ops, /** @type {*} */ effects = null) =>
    says(0, ops, effects, false, null, null);
const later = () => new Promise((resolve) => setTimeout(resolve, 0));
const el = (/** @type {string} */ id) => /** @type {HTMLElement} */ (document.getElementById(id));
const attr = (/** @type {*} */ cmds) => JSON.stringify(cmds).replaceAll('"', '&quot;');

/** Put `html` in the view and prove its `az-*` names. */
function page(/** @type {string} */ html) {
    document.body.innerHTML = `<main id="page" az-view>${html}</main>`;
    disconnect = mod.connect('/ws');
    says(1, false);
    mod.mountHooks(document);
}

beforeEach(async () => {
    vi.resetModules();
    mod = await import('./arizona.js');
    vi.stubGlobal(
        'Worker',
        class {
            constructor() {
                worker = this;
            }
            postMessage(/** @type {*} */ data) {
                if (data[0] === 1) ref = JSON.parse(data[1]).at(-1);
            }
            terminate() {}
        },
    );
    vi.spyOn(document, 'title', 'set').mockImplementation((key) => {
        if (key in THROWS) throw THROWS[key];
    });
    log = vi.spyOn(console, 'error').mockImplementation(() => {});
    warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
});

afterEach(() => {
    disconnect();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('a contained throw reaches window as an error', () => {
    for (const thrown of [new TypeError('hook'), 'no Error']) {
        it(`of a hook, throwing ${typeof thrown}`, async () => {
            const errors = catchErrors();
            mod.hooks.Bad = {
                mounted() {
                    throw thrown;
                },
            };
            page('<p az-hook="Bad"></p>');
            await later();
            expect(errors).toEqual([thrown]);
            expect(errors[0]).toBe(thrown);
            // The site, in the static format the console reads a name through.
            expect(log.mock.calls).toEqual([['[arizona] hook %s %s() threw', 'Bad', 'mounted']]);
        });
    }

    it('of an op, once the rest of the batch is done', async () => {
        const seen = [];
        const errors = catchErrors(() => seen.push(el('b').title));
        page('<p id="a" az="0"></p><p id="b" az="1"></p>');
        const boom = new Error('op');
        el('a').setAttribute = () => {
            throw boom;
        };
        frame([
            [OP_SET_ATTR, 'page:0', 'title', 'x'],
            [OP_SET_ATTR, 'page:1', 'title', 'x'],
        ]);
        await later();
        expect(errors).toEqual([boom]);
        expect(seen).toEqual(['x']);
        expect(log.mock.calls).toEqual([['[arizona] op %s failed; skipping', OP_SET_ATTR]]);
    });

    it('of an op on a stream item', async () => {
        const errors = catchErrors();
        page('<ul az="0"><li az-key="k"><b id="a" az="1"></b></li></ul>');
        const boom = new Error('item op');
        el('a').setAttribute = () => {
            throw boom;
        };
        frame([[OP_ITEM_PATCH, 'page:0', 'k', [[OP_SET_ATTR, '1', 'title', 'x']]]]);
        await later();
        expect(errors).toEqual([boom]);
        expect(log.mock.calls).toEqual([['[arizona] item op %s failed; skipping', OP_SET_ATTR]]);
    });

    it('of an effect, every time it fails', async () => {
        const errors = catchErrors();
        page('');
        frame(null, [fails('a'), fails('b')]);
        frame(null, [fails('a')]);
        await later();
        expect(errors).toEqual([THROWS.a, THROWS.b, THROWS.a]);
        expect(log).toHaveBeenCalledWith('[arizona] effect %s failed; skipping', JS_SET_TITLE);
    });

    it('of a transition effect, every time it fails', async () => {
        const errors = catchErrors();
        page('');
        frame(null, [[JS_TRANSITION, {}, fails('a')]]);
        frame(null, [[JS_TRANSITION, {}, fails('b')]]);
        frame(null, [[JS_TRANSITION, {}, fails('b')]]);
        await later();
        expect(errors).toEqual([THROWS.a, THROWS.b, THROWS.b]);
    });

    it('of a frame held behind another that threw', async () => {
        const errors = catchErrors();
        page('<p id="a" az="0"></p>');
        /** @type {(() => void)|null} */
        let run = null;
        /** @type {any} */ (document).startViewTransition = (/** @type {*} */ arg) => {
            run = typeof arg === 'function' ? arg : arg.update;
            return { ready: Promise.resolve(), finished: Promise.resolve() };
        };
        try {
            mod.executeJS(document.body, null, [JS_TRANSITION, {}, [JS_PUSH_EVENT, 'e']]);
            // Nothing contains the log's own throw: it is what the frame throws.
            for (const key of ['a', 'b', 'text'])
                log.mockImplementationOnce(() => {
                    throw THROWS[key];
                });
            says(0, [[OP_TEXT, 'page:0', 'x']], [fails('a')], false, null, ref);
            frame(null, [fails('a')]);
            frame(null, [fails('a')]);
            expect(run).not.toBeNull();
            // The first is rethrown, as before; the others had nowhere to go.
            expect(run).toThrow(/** @type {Error} */ (THROWS.a));
        } finally {
            delete (/** @type {any} */ (document).startViewTransition);
        }
        await later();
        expect(errors).toEqual([THROWS.b, THROWS.text]);
    });
});

describe('a contained throw of a fetch', () => {
    const answer = (/** @type {number} */ status, /** @type {string} */ body) =>
        vi.stubGlobal(
            'fetch',
            vi.fn(async () => ({
                ok: status < 300,
                status,
                url: '',
                headers: new Headers({ 'content-type': 'application/json' }),
                text: async () => body,
            })),
        );
    const post = (/** @type {*} */ opts = {}) =>
        mod.executeJS(el('b'), null, [JS_FETCH, '/x', { method: 'post', ...opts }]);

    it('response effect', async () => {
        const errors = catchErrors();
        page('<b id="b"></b>');
        answer(200, JSON.stringify({ e: [fails('a')] }));
        post();
        await later();
        await later();
        expect(errors).toEqual([THROWS.a]);
        expect(log.mock.calls).toEqual([['[arizona] fetch response effect threw']]);
    });

    it('on_error, the failed request itself being no error', async () => {
        const errors = catchErrors();
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed, { once: true });
        page('<b id="b"></b>');
        answer(500, '');
        post({ on_error: fails('a') });
        await later();
        await later();
        expect(errors).toEqual([THROWS.a]);
        expect(failed).toHaveBeenCalledTimes(1);
        expect(log.mock.calls).toEqual([['[arizona] fetch on_error threw']]);
    });

    it('form reset', async () => {
        const errors = catchErrors();
        page(
            `<form id="f" az-form-reset az-submit="${attr([JS_FETCH, '/x', { method: 'post' }])}">` +
                '<input name="q"></form>',
        );
        answer(200, '');
        const boom = new Error('reset');
        vi.spyOn(HTMLFormElement.prototype, 'reset').mockImplementation(() => {
            throw boom;
        });
        el('f').dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        await later();
        await later();
        expect(errors).toEqual([boom]);
        expect(log.mock.calls).toEqual([['[arizona] az-form-reset failed']]);
    });
});

describe('a contained throw of an event attribute', () => {
    const click = (/** @type {string} */ id) => el(id).click();

    it('is reported once per element, whatever failed on another first', async () => {
        const errors = catchErrors();
        page(
            `<b id="data" az-click="plain text"></b><b id="a" az-click="${attr(fails('a'))}"></b>` +
                `<b id="b" az-click="${attr(fails('b'))}"></b>`,
        );
        for (const id of ['data', 'a', 'a', 'b', 'b']) click(id);
        await later();
        // App data under the name is no command that failed.
        expect(errors).toEqual([THROWS.a, THROWS.b]);
        expect(warn).toHaveBeenCalledTimes(1);
    });

    it('is reported per event type of an element, in a transition too', async () => {
        const errors = catchErrors();
        page(
            `<b id="a" az-click="${attr(fails('a'))}" az-dblclick="${attr(fails('b'))}"></b>` +
                `<b id="t" az-transition az-click="${attr(fails('a'))}"` +
                ` az-dblclick="${attr(fails('b'))}"></b>`,
        );
        for (const id of ['a', 't']) {
            for (const type of ['click', 'dblclick', 'click'])
                el(id).dispatchEvent(new Event(type, { bubbles: true }));
        }
        await later();
        expect(errors).toEqual([THROWS.a, THROWS.b, THROWS.a, THROWS.b]);
    });

    it('is only a warning when a transition wraps a value that is no command list', async () => {
        const errors = catchErrors();
        page(`<b id="a" az-transition az-click="${attr([fails('a'), ['foo']])}"></b>`);
        click('a');
        await later();
        expect(errors).toEqual([]);
        expect(warn).toHaveBeenCalledTimes(1);
    });

    it('is reported at every submit', async () => {
        const errors = catchErrors();
        page(`<form id="f" az-submit="${attr(fails('a'))}"></form>`);
        for (let i = 0; i < 2; i++)
            el('f').dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        el('f').setAttribute('az-submit', 'plain text');
        el('f').dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        await later();
        expect(errors).toEqual([THROWS.a, THROWS.a]);
    });

    it('is reported at every drop', async () => {
        const errors = catchErrors();
        page(`<ul id="u" az-drop="${attr(fails('a'))}"><li id="i" az-key="k"></li></ul>`);
        const drag = (/** @type {string} */ type) => {
            const e = new Event(type, { bubbles: true, cancelable: true });
            const dataTransfer = { setData() {}, getData: () => 'k' };
            Object.defineProperty(e, 'dataTransfer', { value: dataTransfer });
            el('i').dispatchEvent(e);
        };
        for (const value of [null, null, 'plain text']) {
            if (value) el('u').setAttribute('az-drop', value);
            drag('dragstart');
            drag('drop');
        }
        await later();
        expect(errors).toEqual([THROWS.a, THROWS.a]);
    });
});

describe('the report itself', () => {
    it('waits for the frame: a listener that disconnects cuts nothing', async () => {
        const errors = catchErrors(() => disconnect());
        page('<p id="a" az="0"></p>');
        frame([[OP_TEXT, 'page:0', 'new']], [fails('a'), [4, '#a', 'late']]);
        expect(errors).toEqual([]);
        expect(el('a').textContent).toBe('new');
        expect(el('a').className).toBe('late');
        await later();
        expect(errors).toEqual([THROWS.a]);
    });

    it('does not feed itself: a listener whose own work fails is told once', async () => {
        let budget = 50;
        const errors = catchErrors(() => {
            if (budget-- > 0) mod.applyEffects([fails('b')]);
        });
        page('');
        frame(null, [fails('a')]);
        await later();
        expect(errors).toEqual([THROWS.a]);
        // Said in the console instead, and the next failure is reported again.
        expect(log).toHaveBeenCalledWith(THROWS.b);
        frame(null, [fails('a')]);
        await later();
        expect(errors).toHaveLength(2);
    });

    it('goes to the console where reportError is missing', async () => {
        vi.stubGlobal('reportError', undefined);
        page('');
        frame(null, [fails('a')]);
        await later();
        expect(log).toHaveBeenLastCalledWith(THROWS.a);
    });

    it('is not made for a refusal, nor for a warning', async () => {
        const errors = catchErrors();
        page('<b id="b">x</b>');
        vi.stubGlobal('navigator', {
            clipboard: { writeText: async () => Promise.reject(new Error('denied')) },
        });
        const pip = { requestWindow: () => Promise.reject(new Error('no gesture')) };
        vi.stubGlobal('documentPictureInPicture', pip);
        /** @type {any} */ (globalThis).__arizona_os__ = {
            invoke: () => Promise.reject(new Error('refused')),
        };
        try {
            frame(
                [[OP_TEXT, 'page:none', 'x']],
                [
                    [27, '#b'],
                    [18, 'page'],
                    [23, 'focus'],
                ],
            );
            await later();
        } finally {
            delete (/** @type {any} */ (globalThis).__arizona_os__);
        }
        expect(errors).toEqual([]);
        expect(log).toHaveBeenCalledTimes(3);
    });
});
