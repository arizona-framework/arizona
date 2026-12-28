import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { embedAttrs } from './test-proofs.js';

const OP_REPLACE = 8;
const OP_TEXT = 0;
const JS_PUSH_EVENT = 0;
const JS_ADD_CLASS = 4;
const JS_NAVIGATE = 10;
const JS_SET_TITLE = 14;
const JS_FETCH = 22;
const JS_PATCH = 24;

// A fetch response whose page was replaced before it arrived applies nothing, as a
// full page load would: no response effects, no on_error or arizona:fetch-error, no
// az-form-reset. The request is still released. A patch keeps the page, so its
// responses apply.
//
// Page A: a login form whose submit fetches. Page B: a different page sharing the
// root id `page`, a `.banner` and a form with the same id.
const A =
    '<main id="page" az-view><div class="banner"></div>' +
    `<form id="f" az-form-reset az-submit='[[22,"/login",{"method":"post"}]]'>` +
    '<input name="email" value=""></form></main>';
const B =
    '<main id="page" az-view><div class="banner"></div>' +
    '<form id="f" az-form-reset><input name="email" value=""></form></main>';

/** @type {any} */ let mod = null;
/** @type {any} */ let mock = null;
/** @type {Array<{resolve: (r: any) => void, reject: (e: any) => void}>} */
let pending = [];

function setupMockWorker() {
    /** @type {Array<Array<*>>} */ const posted = [];
    /** @type {any} */ let onmessage = null;
    const worker = {
        postMessage: (/** @type {any} */ d) => posted.push(d),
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

async function connected() {
    vi.resetModules();
    mod = await import('./arizona.js');
    document.body.innerHTML = A;
    document.title = 'A';
    mock = setupMockWorker();
    mock.open();
}

const events = () =>
    mock.sent().filter((/** @type {any} */ m) => m[0] !== 'navigate' && m[0] !== 'patch');
const navs = () =>
    mock.sent().filter((/** @type {any} */ m) => m[0] === 'navigate' || m[0] === 'patch');
const submit = () => {
    const f = /** @type {HTMLFormElement} */ (document.getElementById('f'));
    /** @type {HTMLInputElement} */ (f.elements.namedItem('email')).value = 'typed';
    f.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
};
const respond = async (/** @type {any} */ body, status = 200) => {
    const p = /** @type {any} */ (pending.shift());
    p.resolve({
        ok: status < 300,
        status,
        headers: new Headers({ 'content-type': 'application/json' }),
        text: () => Promise.resolve(body),
    });
    await new Promise((r) => setTimeout(r, 0));
    await new Promise((r) => setTimeout(r, 0));
};
const effects = (/** @type {any} */ e) => JSON.stringify({ e });
const banner = () => document.querySelector('.banner')?.className;
const email = () => /** @type {HTMLInputElement} */ (document.querySelector('[name=email]')).value;

beforeEach(() => {
    history.replaceState(null, '', '/a');
    vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
    pending = [];
    vi.stubGlobal(
        'fetch',
        vi.fn(() => new Promise((resolve, reject) => pending.push({ resolve, reject }))),
    );
});

afterEach(() => {
    if (mock) mock.restore();
    mock = null;
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
    history.replaceState(null, '', '/');
});

/** Submit A's form, then navigate to B and land it. */
async function submitThenNavigate() {
    await connected();
    submit();
    mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
    mock.answer([[OP_REPLACE, 'page', B]]);
}

describe('a fetch response whose page was replaced', () => {
    it('applies on the page it was raised on', async () => {
        await connected();
        submit();
        await respond(effects([[JS_PUSH_EVENT, 'logged_in', {}]]));
        expect(events()).toEqual([['page', 'logged_in', {}]]);
    });

    it('sends no push_event to the new page', async () => {
        await submitThenNavigate();
        await respond(effects([[JS_PUSH_EVENT, 'old_intent', {}]]));
        expect(events()).toEqual([]);
    });

    it('does not redirect away from the new page', async () => {
        await submitThenNavigate();
        await respond(effects([[JS_NAVIGATE, '/dashboard', {}]]));
        expect(navs()).toEqual([['navigate', { path: '/b', qs: '' }, 1]]);
        expect(location.pathname).toBe('/b');
    });

    it('runs no selector or title effect on the new page, even on a 4xx', async () => {
        await submitThenNavigate();
        document.title = 'B';
        await respond(
            effects([
                [JS_ADD_CLASS, '.banner', 'error'],
                [JS_SET_TITLE, 'Login failed'],
            ]),
            422,
        );
        expect(banner()).toBe('banner');
        expect(document.title).toBe('B');
    });

    it.each([
        [
            'a non-JSON page',
            (/** @type {any} */ p) =>
                p.resolve({
                    ok: false,
                    status: 500,
                    headers: new Headers({ 'content-type': 'text/html' }),
                    text: () => Promise.resolve('<html>500</html>'),
                }),
        ],
        ['a network failure', (/** @type {any} */ p) => p.reject(new TypeError('Failed to fetch'))],
    ])('runs no on_error and reports no fetch-error after %s', async (_label, settle) => {
        await connected();
        /** @type {HTMLElement} */ (document.getElementById('f')).setAttribute(
            'az-submit',
            JSON.stringify([
                [
                    JS_FETCH,
                    '/login',
                    { method: 'post', on_error: [[JS_ADD_CLASS, '.banner', 'oops']] },
                ],
            ]),
        );
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        try {
            submit();
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            settle(pending.shift());
            await new Promise((r) => setTimeout(r, 0));
            await new Promise((r) => setTimeout(r, 0));
            expect(banner()).toBe('banner');
            expect(failed).not.toHaveBeenCalled();
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    it('warns naming the URL only, and dispatches no arizona:fetch-dropped', async () => {
        await connected();
        /** @type {HTMLElement} */ (document.getElementById('f')).setAttribute(
            'az-submit',
            JSON.stringify([[JS_FETCH, '/login', { method: 'get' }]]),
        );
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const dropped = vi.fn();
        document.addEventListener('arizona:fetch-dropped', dropped);
        try {
            submit();
            expect(/** @type {any} */ (globalThis.fetch).mock.calls[0][0]).toBe(
                '/login?email=typed',
            );
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            await respond(effects([]));
            const said = warn.mock.calls.map((c) => String(c[0]));
            expect(said.some((m) => m.includes('/login'))).toBe(true);
            expect(said.some((m) => m.includes('typed'))).toBe(false);
            expect(dropped).not.toHaveBeenCalled();
        } finally {
            document.removeEventListener('arizona:fetch-dropped', dropped);
        }
    });

    it('releases its slot', async () => {
        await connected();
        // A form in the layout, which a navigate keeps: with no id, its node holds
        // the request.
        document.body.insertAdjacentHTML(
            'beforeend',
            `<form method="post" az-submit='[[22,"/track",{"on_repeat":"drop"}]]'></form>`,
        );
        const layout = /** @type {HTMLFormElement} */ (document.querySelector('body > form'));
        const send = () =>
            layout.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        send();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mock.answer([[OP_REPLACE, 'page', B]]);
        expect(layout.hasAttribute('az-busy')).toBe(true);
        await respond(effects([]));
        expect(layout.hasAttribute('az-busy')).toBe(false);
        send();
        expect(/** @type {any} */ (globalThis.fetch).mock.calls).toHaveLength(2);
    });

    // A navigate issued while a reconnect is due is sent once the resync has put the
    // page on screen back; its reply is the new page.
    it("never resets the new page's form with the same id (navigate while disconnected)", async () => {
        await connected();
        mock.frame(null);
        submit();
        mock.close(1006);
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', A]], null, true);
        mock.answer([[OP_REPLACE, 'page', B]]);
        /** @type {HTMLInputElement} */ (document.querySelector('[name=email]')).value = 'typed';
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(email()).toBe('typed');
        expect(banner()).toBe('banner');
    });

    it("never resets the new page's form with the same id (live navigate)", async () => {
        await submitThenNavigate();
        /** @type {HTMLInputElement} */ (document.querySelector('[name=email]')).value = 'typed';
        await respond(effects([]));
        expect(email()).toBe('typed');
    });

    // The reply lost with the socket, the navigate is sent again after the resync.
    it('applies nothing on the new page when the socket drops mid-navigate', async () => {
        await connected();
        mock.frame(null);
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mock.close(1006);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', A]], null, true);
        mock.frame([[OP_REPLACE, 'page', B]], null, false, navs().at(-1)[2]);
        await respond(
            effects([
                [JS_PUSH_EVENT, 'old_intent', {}],
                [JS_ADD_CLASS, '.banner', 'w'],
            ]),
        );
        expect(events()).toEqual([]);
        expect(banner()).toBe('banner');
    });

    it('applies nothing when it lands inside the swap window', async () => {
        await connected();
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        await respond(
            effects([
                [JS_PUSH_EVENT, 'x', {}],
                [JS_ADD_CLASS, '.banner', 'w'],
                [JS_NAVIGATE, '/dashboard', {}],
            ]),
        );
        expect(events()).toEqual([]);
        expect(navs()).toEqual([['navigate', { path: '/b', qs: '' }, 1]]);
        expect(banner()).toBe('banner');
    });

    // Raised on the page being replaced, its response belongs to that page even when
    // it lands before the swap does.
    it('applies nothing of a fetch raised inside the swap window whose response lands there', async () => {
        await connected();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_FETCH, '/x', { body: {} }]]);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'hit']]));
        expect(banner()).toBe('banner');
    });

    it('runs no effect of a keep_alive fetch fired before the navigate', async () => {
        await connected();
        mod.applyEffects([
            [JS_FETCH, '/track', { method: 'post', keep_alive: true, body: {} }],
            [JS_NAVIGATE, '/b', {}],
        ]);
        mock.answer([[OP_REPLACE, 'page', B]]);
        await respond(effects([[JS_SET_TITLE, 'tracked']]));
        expect(document.title).toBe('A');
    });

    it('applies nothing after a patch the server degraded to a replace', async () => {
        await connected();
        submit();
        mod.applyEffects([[JS_PATCH, '/b', {}]]);
        mock.answer([[OP_REPLACE, 'page', B]]);
        await respond(
            effects([
                [JS_PUSH_EVENT, 'old_intent', {}],
                [JS_SET_TITLE, 'Stale'],
            ]),
        );
        expect(events()).toEqual([]);
        expect(document.title).toBe('A');
    });

    it('applies after a patch, which keeps the page', async () => {
        await connected();
        submit();
        mod.applyEffects([[JS_PATCH, '/a?tab=2', {}]]);
        mock.answer([[OP_TEXT, 'page:0', 'x']]);
        await respond(effects([[JS_PUSH_EVENT, 'logged_in', {}]]));
        expect(events()).toEqual([['page', 'logged_in', {}]]);
    });
    it('applies on the page on screen when the user came back to it during an outage', async () => {
        // A navigate cut by an outage awaits the resync; coming back to the page on
        // screen drops it, so that page is never replaced and its fetch applies.
        await connected();
        mock.frame(null);
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mock.close(1006);
        mod.applyEffects([[JS_NAVIGATE, '/a', {}]]);
        submit();
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', A]], null, true);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner w');
    });
});

// A navigate the server answers with a full load replaces no page: the old one stays
// on screen, live, until the load unloads it -- after the failsafe delay, or never,
// when a `beforeunload` prompt cancels it -- so what it raised applies meanwhile, as
// on a page a plain full load leaves.
describe('a fetch response on a page a full load has not left', () => {
    beforeEach(() => sessionStorage.clear());
    afterEach(() => sessionStorage.clear());

    /** Answer the navigate with a full load that does not unload (`location` stubbed). */
    async function fullLoadReply() {
        const { origin, href, pathname, search, hash } = window.location;
        const l = { reload: vi.fn(), replace: vi.fn(), assign: vi.fn() };
        vi.stubGlobal('location', { ...l, origin, href, pathname, search, hash });
        mock.answer(null, [[JS_NAVIGATE, '/next', { full: true, replace: true }]]);
        await Promise.resolve();
        vi.unstubAllGlobals();
        vi.stubGlobal(
            'fetch',
            vi.fn(() => new Promise((resolve, reject) => pending.push({ resolve, reject }))),
        );
        return (
            l.reload.mock.calls.length + l.replace.mock.calls.length + l.assign.mock.calls.length
        );
    }

    it('applies after a load the user cancelled', async () => {
        await connected();
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        expect(await fullLoadReply()).toBe(1);
        await respond(
            effects([
                [JS_PUSH_EVENT, 'logged_in', {}],
                [JS_ADD_CLASS, '.banner', 'w'],
            ]),
        );
        expect(events()).toEqual([['page', 'logged_in', {}]]);
        expect(banner()).toBe('banner w');
        expect(email()).toBe('');
    });

    it('applies when raised while the navigate was owed and the answer was a full load', async () => {
        await connected();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_FETCH, '/x', { body: {} }]]);
        expect(await fullLoadReply()).toBe(1);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner w');
    });

    it('applies nothing when raised while the navigate was owed and the answer replaced the page', async () => {
        await connected();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_FETCH, '/x', { body: {} }]]);
        mock.answer([[OP_REPLACE, 'page', B]]);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner');
    });

    it('applies when raised while the navigate was owed and a redirect ended in a full load', async () => {
        await connected();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_FETCH, '/x', { body: {} }]]);
        mock.answer(null, [[JS_NAVIGATE, '/login', { replace: true }]]);
        expect(await fullLoadReply()).toBe(1);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner w');
    });

    it('applies when raised while the navigate was owed, an outage cut it and the user came back', async () => {
        await connected();
        mock.frame(null);
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_FETCH, '/x', { body: {} }]]);
        mock.close(1006);
        mod.applyEffects([[JS_NAVIGATE, '/a', {}]]);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', A]], null, true);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner w');
    });

    it('applies nothing when raised while the navigate was owed and the navigate an outage lost replaced the page', async () => {
        await connected();
        mock.frame(null);
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_FETCH, '/x', { body: {} }]]);
        mock.close(1006);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', A]], null, true);
        mock.answer([[OP_REPLACE, 'page', B]]);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner');
    });

    it('resets its form when submitted while the navigate was owed and the answer was a full load', async () => {
        await connected();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        submit();
        expect(await fullLoadReply()).toBe(1);
        await respond(effects([]));
        expect(email()).toBe('');
    });

    it('applies nothing after back-to-back navigates whose last one replaced the page', async () => {
        await connected();
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mod.applyEffects([[JS_NAVIGATE, '/c', {}]]);
        await fullLoadReply();
        mock.answer([[OP_REPLACE, 'page', B]]);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner');
    });

    it('applies nothing after a redirect that ends in a replace', async () => {
        await connected();
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mock.answer(null, [[JS_NAVIGATE, '/login', { replace: true }]]);
        mock.answer([[OP_REPLACE, 'page', B]]);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner');
    });

    it('runs on_error after a load the user cancelled', async () => {
        await connected();
        /** @type {Array<*>} */ const errors = [];
        document.addEventListener('arizona:fetch-error', (e) => errors.push(e));
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        await fullLoadReply();
        await respond('', 500);
        expect(errors).toHaveLength(1);
        expect(email()).toBe('typed');
    });

    it('applies while the load waits out the failsafe', async () => {
        const now = Date.now();
        sessionStorage.setItem(
            'arizona:nav-loads',
            JSON.stringify(Array.from({ length: 10 }, (_, i) => ({ t: now - i, slow: false }))),
        );
        vi.spyOn(console, 'error').mockImplementation(() => {});
        await connected();
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        expect(await fullLoadReply()).toBe(0);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'invalid']]), 422);
        expect(banner()).toBe('banner invalid');
        expect(email()).toBe('typed');
    });

    // A `latest` request queued behind one that settles while the navigate's reply is
    // owed: the page is still on screen and may stay, so it goes out; its response
    // is judged as any response is, by the page it lands on.
    describe('a latest request queued behind one settled while the navigate was owed', () => {
        const calls = () => /** @type {any} */ (globalThis.fetch).mock.calls.length;
        const twice = () => {
            /** @type {HTMLElement} */ (document.getElementById('f')).setAttribute(
                'az-submit',
                JSON.stringify([[JS_FETCH, '/save', { method: 'post', on_repeat: 'latest' }]]),
            );
            submit();
            /** @type {HTMLInputElement} */ (document.querySelector('[name=email]')).value =
                'newest';
            /** @type {HTMLFormElement} */ (document.getElementById('f')).dispatchEvent(
                new Event('submit', { bubbles: true, cancelable: true }),
            );
        };

        it('is sent, and applies after a full load that leaves the page', async () => {
            await connected();
            twice();
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            await respond(effects([]));
            expect(calls()).toBe(2);
            expect(/** @type {any} */ (globalThis.fetch).mock.calls[1][1].body.toString()).toBe(
                'email=newest',
            );
            expect(await fullLoadReply()).toBe(1);
            await respond(effects([[JS_ADD_CLASS, '.banner', 'saved']]));
            expect(banner()).toBe('banner saved');
        });

        it('is sent, and applies nothing after an answer that replaced the page', async () => {
            await connected();
            twice();
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            await respond(effects([]));
            expect(calls()).toBe(2);
            mock.answer([[OP_REPLACE, 'page', B]]);
            await respond(effects([[JS_ADD_CLASS, '.banner', 'saved']]));
            expect(banner()).toBe('banner');
        });

        it.each([
            [
                'superseded',
                async () => {
                    /** @type {HTMLFormElement} */ (document.getElementById('f')).dispatchEvent(
                        new Event('submit', { bubbles: true, cancelable: true }),
                    );
                },
            ],
            [
                'failed',
                async () => {
                    /** @type {any} */ (pending.shift()).reject(new TypeError('Failed to fetch'));
                    await new Promise((r) => setTimeout(r, 0));
                    await new Promise((r) => setTimeout(r, 0));
                },
            ],
        ])('reports one %s on the page while the navigate is owed', async (reason, lose) => {
            await connected();
            /** @type {Array<CustomEvent>} */ const dropped = [];
            const on = (/** @type {Event} */ e) => dropped.push(/** @type {CustomEvent} */ (e));
            document.addEventListener('arizona:fetch-dropped', on);
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            try {
                twice();
                mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
                await lose();
                expect(dropped.map((e) => e.detail.reason)).toEqual([reason]);
                expect(warn.mock.calls.some((c) => String(c[0]).includes(reason))).toBe(false);
            } finally {
                document.removeEventListener('arizona:fetch-dropped', on);
            }
        });
    });

    it('applies when raised before a navigate an outage lost, the user back on its page', async () => {
        await connected();
        mock.frame(null);
        submit();
        mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
        mock.close(1006);
        mod.applyEffects([[JS_NAVIGATE, '/a', {}]]);
        mock.open(true);
        mock.frame([[OP_REPLACE, 'page', A]], null, true);
        await respond(effects([[JS_ADD_CLASS, '.banner', 'w']]));
        expect(banner()).toBe('banner w');
    });
});

// A replace puts the new page on screen between the old page's hooks going and the
// new page's coming: a fetch an old-page `destroyed()` raises belongs to the page
// being replaced, one a new-page `mounted()` raises to the new one.
describe('a fetch a hook raises across a replace', () => {
    const HOOKED =
        '<main id="page" az-view><div id="w" az-hook="Loader"></div><div class="banner"></div></main>';
    const load = (/** @type {Element} */ el) =>
        mod.executeJS(el, null, [[JS_FETCH, '/load', { method: 'get' }]]);

    for (const [label, cmd] of /** @type {Array<[string, number]>} */ ([
        ['a navigate', JS_NAVIGATE],
        ['a patch the server degraded to a replace', JS_PATCH],
    ])) {
        it(`applies the one a new-page mounted() raises, after ${label}`, async () => {
            await connected();
            mod.hooks.Loader = {
                mounted() {
                    load(this.el);
                },
            };
            mod.applyEffects([[cmd, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', HOOKED]]);
            expect(pending).toHaveLength(1);
            expect(document.getElementById('w')?.hasAttribute('az-busy')).toBe(true);
            await respond(effects([[JS_ADD_CLASS, '.banner', 'loaded']]));
            expect(banner()).toBe('banner loaded');
        });

        it(`applies nothing of the one an old-page destroyed() raises, after ${label}`, async () => {
            vi.resetModules();
            mod = await import('./arizona.js');
            document.body.innerHTML = HOOKED.replace('Loader', 'Leaving');
            document.title = 'A';
            mod.hooks.Leaving = {
                destroyed() {
                    load(this.el);
                },
            };
            mock = setupMockWorker();
            mock.open();
            mod.applyEffects([[cmd, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            expect(pending).toHaveLength(1);
            await respond(effects([[JS_ADD_CLASS, '.banner', 'loaded']]));
            expect(banner()).toBe('banner');
        });
    }
});

// Under `on_repeat: 'latest'` a request may be queued, aborted or left unsent behind
// one that failed after its page was replaced. What it would report belongs to that
// page: an `arizona:fetch-dropped` would reach the new page's listeners (on the
// document, or bubbling from a holder a navigate keeps), so it is only warned.
describe('a latest fetch whose page was replaced', () => {
    const LATEST = { method: 'post', on_repeat: 'latest' };
    const urls = () => /** @type {any} */ (globalThis.fetch).mock.calls.map((c) => c[0]);

    /** Run `fn`, returning the fetch-dropped events and the warnings it raised. */
    async function watched(/** @type {() => Promise<void>} */ fn) {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        /** @type {Array<Event>} */ const dropped = [];
        const on = (/** @type {Event} */ e) => dropped.push(e);
        document.addEventListener('arizona:fetch-dropped', on);
        try {
            await fn();
        } finally {
            document.removeEventListener('arizona:fetch-dropped', on);
        }
        return { dropped, said: warn.mock.calls.map((c) => String(c[0])) };
    }

    /** Make A's form submit `/save` under `latest`, with `extra` options. */
    function latestForm(extra = {}) {
        /** @type {HTMLElement} */ (document.getElementById('f')).setAttribute(
            'az-submit',
            JSON.stringify([[JS_FETCH, '/save', { ...LATEST, ...extra }]]),
        );
    }

    it('drops a request queued on it with a warning, and no arizona:fetch-dropped', async () => {
        await connected();
        latestForm();
        const { dropped, said } = await watched(async () => {
            submit();
            submit();
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            await respond(effects([]));
        });
        expect(urls()).toEqual(['/save']);
        expect(dropped).toEqual([]);
        // One for the response of the request in flight, one for the queued request.
        expect(said.filter((m) => m.includes('/save') && m.includes('replaced'))).toHaveLength(2);
        expect(said.some((m) => m.includes('typed'))).toBe(false);
    });

    it('warns of the request left unsent behind one that failed, dispatching nothing', async () => {
        await connected();
        latestForm();
        const { dropped, said } = await watched(async () => {
            submit();
            submit();
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            /** @type {any} */ (pending.shift()).reject(new TypeError('Failed to fetch'));
            await new Promise((r) => setTimeout(r, 0));
            await new Promise((r) => setTimeout(r, 0));
        });
        expect(urls()).toEqual(['/save']);
        expect(dropped).toEqual([]);
        expect(said.some((m) => m.includes('/save') && m.includes('failed'))).toBe(true);
    });

    it('warns of a queued server-effect request the new page replaces, dispatching nothing', async () => {
        await connected();
        const save = (/** @type {string} */ v) =>
            mod.applyEffects([[JS_FETCH, '/save', { ...LATEST, body: { v } }]]);
        const { dropped, said } = await watched(async () => {
            save('old-1');
            save('old-2');
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            save('new');
            await respond(effects([]));
        });
        expect(dropped).toEqual([]);
        expect(said.some((m) => m.includes('/save') && m.includes('superseded'))).toBe(true);
        // The new page's request is the one sent, after the one in flight.
        const calls = /** @type {any} */ (globalThis.fetch).mock.calls;
        expect(calls.map((/** @type {any} */ c) => c[1].body)).toEqual([
            '{"v":"old-1"}',
            '{"v":"new"}',
        ]);
    });

    it('warns of a server-effect GET the new page aborts, dispatching nothing', async () => {
        await connected();
        const poll = () =>
            mod.applyEffects([[JS_FETCH, '/poll', { method: 'get', on_repeat: 'latest' }]]);
        const { dropped, said } = await watched(async () => {
            poll();
            mod.applyEffects([[JS_NAVIGATE, '/b', {}]]);
            mock.answer([[OP_REPLACE, 'page', B]]);
            poll();
        });
        const calls = /** @type {any} */ (globalThis.fetch).mock.calls;
        expect(calls[0][1].signal.aborted).toBe(true);
        expect(dropped).toEqual([]);
        expect(said.some((m) => m.includes('/poll') && m.includes('superseded'))).toBe(true);
    });

    it('still reports a request superseded on the page on screen', async () => {
        await connected();
        const poll = () =>
            mod.applyEffects([[JS_FETCH, '/poll', { method: 'get', on_repeat: 'latest' }]]);
        const { dropped, said } = await watched(async () => {
            poll();
            poll();
        });
        expect(dropped.map((e) => /** @type {CustomEvent} */ (e).detail.reason)).toEqual([
            'superseded',
        ]);
        expect(said).toEqual([]);
    });
});
