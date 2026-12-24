import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

// Which navigations the static client answers and which pages it swaps in, against a
// Navigation API reduced to what it calls. The browsers' own part (history, scroll,
// focus) is e2e/parallel/arizona_static_nav.spec.js's.

const SHELL = 'shell-1';

/**
 * A generated page.
 * @param {string} title
 * @param {{head?: string, view?: string, shell?: string|null, attrs?: string[]}} [opts]
 */
function pageHtml(title, { head = '', view = '', shell = SHELL, attrs = [] } = {}) {
    const mark = shell === null ? '' : ` data-shell="${shell}"`;
    return (
        `<!DOCTYPE html><html><head><title>${title}</title>` +
        `<meta name="description" content="${title}">${head}</head><body>` +
        `<a id="link" az-navigate href="/b/"><i>B</i></a>` +
        `<div id="v" az-view><h1>${title}</h1>${view}</div>` +
        `<script type="application/json" id="arizona-attrs"${mark}>${JSON.stringify(attrs)}</script>` +
        '</body></html>'
    );
}

/** @param {string} html */
function show(html) {
    const doc = new DOMParser().parseFromString(html, 'text/html');
    document.head.replaceChildren(...doc.head.childNodes);
    document.body.replaceChildren(...doc.body.childNodes);
}

/** @type {any} */
let nav;
/** @type {{replace: any, assign: any}} */
let loads;
/** The answer of the host. @type {{body: string, init: ResponseInit, redirected: boolean}} */
let answer;
/** @type {typeof import('./arizona-static.js')} */
let mod;
/** @type {() => void} */
let stop;

/** The page `/b/` answers with. @param {string} body @param {ResponseInit} [init] */
function serve(body, init = {}, redirected = false) {
    answer = {
        body,
        init: { headers: { 'content-type': 'text/html; charset=utf-8' }, ...init },
        redirected,
    };
}

/** Back to an entry a swap made, whose page is fetched by the handler. */
const BACK = { navigationType: 'traverse', destination: { sameDocument: true, key: 'back' } };

/** How often a load was started, or a navigation begun. */
const outcomes = () =>
    nav.navigate.mock.calls.length +
    loads.assign.mock.calls.length +
    loads.replace.mock.calls.length;

/**
 * Dispatch a `navigate` event and run the handler it is given, if any. One cancelled
 * for a page to be fetched first gives the event of the navigation that follows.
 * @param {string} url
 * @param {Record<string, any>} [props]
 */
async function go(url, { destination = {}, ...props } = {}) {
    const controller = new AbortController();
    const before = outcomes();
    const e = Object.assign(new Event('navigate', { cancelable: true }), {
        canIntercept: true,
        downloadRequest: null,
        formData: null,
        hashChange: false,
        navigationType: 'push',
        signal: controller.signal,
        sourceElement: null,
        destination: { url: new URL(url, location.href).href, key: '', sameDocument: false },
        intercept: vi.fn(),
        scroll: vi.fn(),
        ...props,
        abort: () => controller.abort(),
    });
    Object.assign(e.destination, destination);
    nav.dispatchEvent(e);
    if (e.defaultPrevented && !props.hold) {
        await vi.waitFor(() => expect(outcomes()).toBeGreaterThan(before));
        return (await nav.begun) ?? e;
    }
    const options = e.intercept.mock.calls[0]?.[0];
    const done = options?.handler();
    if (!props.hold) await done;
    return Object.assign(e, { options, done });
}

const link = () => document.querySelector('#link i');
const title = () => document.querySelector('h1')?.textContent;

beforeEach(async () => {
    vi.resetModules();
    history.replaceState(null, '', '/a/');
    nav = Object.assign(new EventTarget(), {
        currentEntry: { key: 'a' },
        begun: undefined,
        navigate: vi.fn((url, { history, info }) => {
            nav.begun = go(url, {
                info,
                navigationType: history === 'replace' ? 'replace' : 'push',
            });
            return { committed: Promise.reject(), finished: Promise.reject() };
        }),
    });
    vi.stubGlobal('navigation', nav);
    loads = { replace: vi.fn(), assign: vi.fn() };
    const real = window.location;
    vi.stubGlobal('location', {
        get href() {
            return real.href;
        },
        get origin() {
            return real.origin;
        },
        get pathname() {
            return real.pathname;
        },
        get search() {
            return real.search;
        },
        ...loads,
    });
    serve(pageHtml('B'));
    vi.stubGlobal(
        'fetch',
        vi.fn(async () =>
            Object.defineProperty(new Response(answer.body, answer.init), 'redirected', {
                value: answer.redirected,
            }),
        ),
    );
    show(pageHtml('A'));
    mod = await import('./arizona-static.js');
    stop = mod.start();
});

afterEach(() => {
    stop();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
    document.head.innerHTML = '';
    document.body.innerHTML = '';
});

describe('the pages swapped in', () => {
    it('swaps a page with the same shell and head', async () => {
        const e = await go('/b/', { sourceElement: link() });
        expect(title()).toBe('B');
        expect(document.title).toBe('B');
        expect(document.querySelector('meta')?.getAttribute('content')).toBe('B');
        expect(e.options.scroll).toBe('after-transition');
        expect(e.scroll).toHaveBeenCalledOnce();
        expect(loads.replace).not.toHaveBeenCalled();
    });

    it('applies a select value the page could not mark', async () => {
        const view = '<select value="b"><option>a</option><option>b</option></select>';
        serve(pageHtml('B', { view }));
        await go('/b/', { sourceElement: link() });
        expect(/** @type {HTMLSelectElement} */ (document.querySelector('select')).value).toBe('b');
    });

    // Each is a page whose head or view a scripting browser reads as the first one's.
    for (const [what, opts] of /** @type {Array<[string, any]>} */ ([
        ['data in the head', { head: '<script type="application/ld+json">{"b":1}</script>' }],
        ['a <noscript> style', { head: '<noscript><style>b{}</style></noscript>' }],
        ['data in the view', { view: '<script type="application/json">{}</script>' }],
        [
            'a script no browser with scripts runs',
            { view: '<noscript><script></script></noscript>' },
        ],
    ]))
        it(`swaps past ${what}`, async () => {
            serve(pageHtml('B', opts));
            await go('/b/', { sourceElement: link() });
            expect(title()).toBe('B');
        });

    for (const [what, opts] of /** @type {Array<[string, any]>} */ ([
        ['another shell', { shell: 'shell-2' }],
        ['no shell', { shell: null }],
        ['another script in the head', { head: '<script src="/x.js"></script>' }],
        ['another style', { head: '<style>b{}</style>' }],
        ['another stylesheet', { head: '<link rel="preload stylesheet" href="/x.css">' }],
        ['another base', { head: '<base href="/x/">' }],
        ['a refresh', { head: '<meta http-equiv="refresh" content="0;url=/c/">' }],
        ['a script in the view', { view: '<script>1</script>' }],
        ['a declarative shadow root', { view: '<template shadowrootmode="open"></template>' }],
    ]))
        it(`loads a page with ${what}`, async () => {
            serve(pageHtml('B', opts));
            await go('/b/#x', { sourceElement: link() });
            expect(title()).toBe('A');
            // No entry was made for it, so the browser makes one.
            expect(nav.navigate).not.toHaveBeenCalled();
            expect(loads.assign).toHaveBeenCalledExactlyOnceWith(`${location.origin}/b/#x`);
        });

    it('loads an answer that is no page of its own URL', async () => {
        const html = pageHtml('B');
        const answers = /** @type {Array<[ResponseInit, boolean]>} */ ([
            [{ status: 404 }, false],
            [{ status: 203 }, false],
            [{ headers: { 'content-type': 'text/plain' } }, false],
            [{ headers: {} }, false],
            [{}, true],
        ]);
        for (const [init, redirected] of answers) {
            serve(html, init, redirected);
            await go('/b/', { sourceElement: link() });
        }
        /** @type {any} */ (fetch).mockRejectedValueOnce(new TypeError('offline'));
        await go('/b/', { sourceElement: link() });
        expect(loads.assign).toHaveBeenCalledTimes(answers.length + 1);
        expect(title()).toBe('A');
    });

    it('loads with the entry back at the URL of the page on screen', async () => {
        serve('', { status: 404 });
        history.pushState({ by: 'the browser' }, '', '/b/');
        loads.replace.mockImplementation(() => {
            expect(location.pathname).toBe('/a/');
        });
        await go('/b/', BACK);
        expect(loads.replace).toHaveBeenCalledOnce();
    });

    // A download, or a load the user cancels, leaves the page on screen.
    it('leaves fragments to the browser when the load came to nothing', async () => {
        serve('', { headers: { 'content-type': 'application/zip' } });
        await go('/b/', BACK);
        const e = await go('/a/#x', { destination: { sameDocument: true } });
        expect(e.intercept).not.toHaveBeenCalled();
    });

    // Left for another page while B, whose entry was made, was still on its way.
    it('loads the page of the address when kept for Back without it', () => {
        const shown = (/** @type {boolean} */ persisted) =>
            window.dispatchEvent(Object.assign(new Event('pageshow'), { persisted }));
        shown(true);
        expect(loads.replace).not.toHaveBeenCalled();
        history.pushState(null, '', '/b/#x');
        shown(false);
        expect(loads.replace).not.toHaveBeenCalled();
        shown(true);
        expect(loads.replace).toHaveBeenCalledExactlyOnceWith(`${location.origin}/b/#x`);
        expect(location.pathname).toBe('/a/');
    });

    it('loads when the root view is popped out', async () => {
        document.getElementById('v')?.remove();
        await go('/b/', { sourceElement: link() });
        expect(loads.assign).toHaveBeenCalledOnce();
    });
});

describe('the navigations answered', () => {
    it('leaves the rest to the browser', async () => {
        const plain = document.createElement('a');
        const sourceElement = link();
        const left = [
            await go('/b/', { sourceElement: plain }),
            await go('/b/'),
            await go('/b/', { sourceElement, canIntercept: false }),
            await go('/b/', { sourceElement, downloadRequest: 'b.zip' }),
            await go('/b/', { sourceElement, formData: new FormData() }),
            await go('/a/', { navigationType: 'reload' }),
            await go('/a/#x', { sourceElement, destination: { sameDocument: true } }),
            await go('/a/?tab=2', { destination: { sameDocument: true } }),
        ];
        for (const e of left) {
            expect(e.intercept).not.toHaveBeenCalled();
            expect(e.defaultPrevented).toBe(false);
        }
        expect(fetch).not.toHaveBeenCalled();
    });

    it('does nothing on a page with no shell', async () => {
        stop();
        show(pageHtml('A', { shell: null }));
        stop = mod.start();
        const e = await go('/b/', { sourceElement: link() });
        expect(e.intercept).not.toHaveBeenCalled();
        expect(e.defaultPrevented).toBe(false);
    });

    // What a hook puts in the head of the first page is in no fetched page.
    it('compares the head as it was before the hooks mounted', async () => {
        stop();
        mod.hooks.Styled = {
            mounted: () => document.head.append(document.createElement('style')),
        };
        show(pageHtml('A', { view: '<p az-hook="Styled"></p>' }));
        stop = mod.start();
        await go('/b/', { sourceElement: link() });
        expect(title()).toBe('B');
    });

    it('answers Back to another page, not within the page on screen', async () => {
        const back = (/** @type {string} */ url, /** @type {string} */ key) =>
            go(url, { navigationType: 'traverse', destination: { sameDocument: true, key } });
        // App code pushes an entry for page A, then a link swaps B in.
        await go('/a/?tab=2', { destination: { sameDocument: true } });
        nav.currentEntry = { key: 'a-tab' };
        nav.dispatchEvent(new Event('currententrychange'));
        expect((await back('/a/', 'a')).intercept).not.toHaveBeenCalled();
        nav.dispatchEvent(new Event('currententrychange'));
        expect((await back('/a/?tab=2', 'a-tab')).intercept).not.toHaveBeenCalled();
        nav.dispatchEvent(new Event('currententrychange'));
        await go('/b/', { sourceElement: link() });
        serve(pageHtml('A'));
        expect((await back('/a/?tab=2', 'a-tab')).intercept).toHaveBeenCalled();
        expect(title()).toBe('A');
        // Which is page A again, whatever its URL.
        expect((await back('/a/', 'a')).intercept).not.toHaveBeenCalled();
    });

    it('forgets whose an entry was once a page replaces it', async () => {
        await go('/a/#x', { destination: { sameDocument: true } });
        nav.currentEntry = { key: 'k' };
        nav.dispatchEvent(new Event('currententrychange'));
        await go('/b/', { info: { az: {} }, navigationType: 'replace' });
        serve(pageHtml('C'));
        await go('/c/', { sourceElement: link() });
        serve(pageHtml('B'));
        await go('/b/', {
            navigationType: 'traverse',
            destination: { sameDocument: true, key: 'k' },
        });
        // Page A again: an entry still taken for A's would leave B on screen.
        const e = await go('/a/', {
            navigationType: 'traverse',
            destination: { sameDocument: true, key: 'a' },
        });
        expect(e.intercept).toHaveBeenCalled();
    });

    it('drops a page a newer navigation overtook', async () => {
        const e = await go('/b/', { ...BACK, hold: true });
        e.abort();
        await e.done;
        expect(title()).toBe('A');
        expect(loads.replace).not.toHaveBeenCalled();
    });

    it('drops one overtaken as its transition starts', async () => {
        /** @type {any} */ (document).startViewTransition = (/** @type {() => void} */ update) => {
            e.abort();
            update();
        };
        const e = await go('/b/', { info: { az: { transition: {} } }, hold: true });
        await e.done;
        delete (/** @type {any} */ (document).startViewTransition);
        expect(title()).toBe('A');
    });

    it('lets a hook navigate on as it mounts', async () => {
        serve(pageHtml('B', { view: '<p az-hook="Onward"></p>' }));
        const e = await go('/b/', { ...BACK, hold: true });
        mod.hooks.Onward = { mounted: () => e.abort() };
        await e.done;
        expect(title()).toBe('B');
        expect(e.scroll).not.toHaveBeenCalled();
    });

    it('loads a page asked for before start() was undone', async () => {
        await go('/b/', { sourceElement: link(), hold: true });
        stop();
        await vi.waitFor(() => expect(loads.assign).toHaveBeenCalledOnce());
        expect(title()).toBe('A');
    });
});

describe('commands', () => {
    const run = (/** @type {any[]} */ cmd) => mod.executeJS(document.body, null, cmd);
    const microtask = () => Promise.resolve();

    it('navigates through the Navigation API', async () => {
        const started = async (/** @type {any[]} */ cmd) => {
            nav.navigate.mockClear();
            nav.begun = undefined;
            run(cmd);
            await vi.waitFor(() => expect(nav.navigate).toHaveBeenCalledOnce());
            await nav.begun;
            const [url, { history, info }] = nav.navigate.mock.calls[0];
            expect(url).toBe(`${location.origin}/b/`);
            return [history, Boolean(info.az.noscroll)];
        };
        expect(await started([10, '/b/', {}])).toEqual(['auto', false]);
        expect(await started([10, '/b/', { replace: true }])).toEqual(['replace', true]);
        expect(await started([10, '/b/', { noscroll: true }])).toEqual(['auto', true]);
    });

    it('navigates inside its transition, not the other way round', async () => {
        /** @type {any[]} */
        const seen = [];
        const doc = /** @type {any} */ (document);
        doc.startViewTransition = (/** @type {any} */ arg) => {
            seen.push(nav.navigate.mock.calls.length);
            (arg.update ?? arg)();
            // Swapped in by the time the callback returns, when the page is captured.
            seen.push(nav.navigate.mock.calls.length, title());
        };
        run([20, { types: ['slide'] }, [10, '/b/', {}]]);
        await vi.waitFor(() => expect(seen).toHaveLength(3));
        delete doc.startViewTransition;
        expect(seen).toEqual([0, 1, 'B']);
    });

    it('drops a page overtaken before its transition runs', async () => {
        const doc = /** @type {any} */ (document);
        /** @type {(() => void)|undefined} */
        let update;
        doc.startViewTransition = (/** @type {() => void} */ fn) => {
            update = fn;
        };
        run([20, {}, [10, '/b/', {}]]);
        await vi.waitFor(() => expect(update).toBeDefined());
        run([20, {}, [10, '/c/', {}]]);
        update?.();
        delete doc.startViewTransition;
        expect(nav.navigate).not.toHaveBeenCalled();
        expect(title()).toBe('A');
    });

    it('loads a page it cannot swap in, in the entry the command asked for', async () => {
        serve('', { status: 404 });
        run([10, '/b/', { replace: true }]);
        await vi.waitFor(() => expect(loads.replace).toHaveBeenCalledOnce());
        run([10, '/b/', {}]);
        await vi.waitFor(() => expect(loads.assign).toHaveBeenCalledOnce());
        expect(nav.navigate).not.toHaveBeenCalled();
    });

    it('swaps without scrolling where its info says so', async () => {
        const e = await go('/b/', { info: { az: { noscroll: true } } });
        expect(title()).toBe('B');
        expect(e.options.scroll).toBe('manual');
        expect(e.scroll).not.toHaveBeenCalled();
    });

    it('loads another origin, a fragment, and any page once stopped', async () => {
        run([10, 'https://example.com/b/', {}]);
        run([10, '#x', {}]);
        stop();
        run([10, '/b/', {}]);
        await microtask();
        expect(nav.navigate).not.toHaveBeenCalled();
        expect(loads.assign.mock.calls).toEqual([
            ['https://example.com/b/'],
            [`${location.origin}/a/#x`],
            [`${location.origin}/b/`],
        ]);
    });
});

describe('a page fetched before its navigation', () => {
    /** @type {() => void} */
    let arrive;

    beforeEach(() => {
        const slow = new Promise((done) => {
            arrive = () => done(undefined);
        });
        const answerNow = /** @type {any} */ (fetch).getMockImplementation();
        /** @type {any} */ (fetch).mockImplementation(async () => {
            await slow;
            return answerNow();
        });
        vi.useFakeTimers();
    });
    afterEach(() => vi.useRealTimers());

    const ask = () => go('/b/', { sourceElement: link(), hold: true });
    /** Let the answer come and everything it leads to happen. */
    async function land() {
        arrive();
        vi.useRealTimers();
        await new Promise((done) => setTimeout(done, 20));
        await nav.begun;
    }

    it('starts it once the page is here, or after a while without it', async () => {
        const e = await ask();
        expect(e.defaultPrevented).toBe(true);
        vi.advanceTimersByTime(199);
        expect(nav.navigate).not.toHaveBeenCalled();
        vi.advanceTimersByTime(1);
        expect(nav.navigate).toHaveBeenCalledOnce();
        expect(title()).toBe('A');
        await land();
        expect(title()).toBe('B');
        expect(nav.navigate).toHaveBeenCalledOnce();
        expect(fetch).toHaveBeenCalledOnce();
    });

    it('starts it once', async () => {
        await ask();
        await land();
        await new Promise((done) => setTimeout(done, 250));
        expect(nav.navigate).toHaveBeenCalledOnce();
    });

    it('drops the fetch of one overtaken after it started', async () => {
        const events = [];
        nav.addEventListener('navigate', (/** @type {any} */ e) => events.push(e));
        await ask();
        vi.advanceTimersByTime(200);
        const { signal } = /** @type {any} */ (fetch).mock.calls[0][1];
        expect(signal.aborted).toBe(false);
        /** @type {any} */ (events.at(-1)).abort();
        expect(signal.aborted).toBe(true);
    });

    for (const [what, url, props] of /** @type {Array<[string, string, any]>} */ ([
        ['a plain link', '/c/', {}],
        ['another origin', 'https://example.com/', { canIntercept: false }],
        ['a form', '/c/', { formData: new FormData() }],
        ['a reload', '/a/', { navigationType: 'reload' }],
        ['a fragment', '/a/#x', { hashChange: true, destination: { sameDocument: true } }],
        ['Back', '/', { navigationType: 'traverse' }],
        [
            'Back within the page',
            '/a/',
            { navigationType: 'traverse', destination: { sameDocument: true, key: 'a' } },
        ],
    ]))
        it(`gives way to ${what}`, async () => {
            await ask();
            const { signal } = /** @type {any} */ (fetch).mock.calls[0][1];
            await go(url, props);
            expect(signal.aborted).toBe(true);
            vi.advanceTimersByTime(1000);
            await land();
            expect(nav.navigate).not.toHaveBeenCalled();
            expect(loads.assign).not.toHaveBeenCalled();
            expect(title()).toBe('A');
        });

    for (const [what, cmd] of /** @type {Array<[string, any]>} */ ([
        ['a command', [10, '/c/', {}]],
        ['another link', null],
    ]))
        it(`gives way to ${what}`, async () => {
            await ask();
            if (cmd) mod.executeJS(document.body, null, cmd);
            else await go('/c/', { sourceElement: link(), hold: true });
            vi.advanceTimersByTime(1000);
            await land();
            expect(nav.navigate.mock.calls.map((/** @type {any[]} */ c) => c[0])).toEqual([
                `${location.origin}/c/`,
            ]);
        });

    it('gives way to the page being left', async () => {
        await ask();
        window.dispatchEvent(new Event('pagehide'));
        await land();
        expect(nav.navigate).not.toHaveBeenCalled();
    });

    // None of these takes the user anywhere.
    for (const [what, url, props] of /** @type {Array<[string, string, any]>} */ ([
        ['an entry app code writes', '/a/?y=9', { destination: { sameDocument: true } }],
        ['a download', '/x.zip', { downloadRequest: '' }],
    ]))
        it(`survives ${what}`, async () => {
            await ask();
            await go(url, props);
            await land();
            expect(title()).toBe('B');
        });

    it('leaves alone what app code cancelled', async () => {
        nav.addEventListener('navigate', (/** @type {Event} */ e) => e.preventDefault(), {
            capture: true,
        });
        await ask();
        expect(fetch).not.toHaveBeenCalled();
    });
});

// An answer to what the old page asked for is not the new page's.
it('applies nothing of a fetch the swapped-out page raised', async () => {
    /** @type {(r: Response) => void} */
    let respond = () => {};
    /** @type {any} */ (fetch).mockReturnValueOnce(
        new Promise((done) => {
            respond = done;
        }),
    );
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    mod.executeJS(document.body, null, [22, '/api', { method: 'post', body: {} }]);
    expect(fetch).toHaveBeenCalledOnce();
    await go('/b/', { sourceElement: link() });
    respond(new Response(JSON.stringify([[1, '#v']]), { status: 200 }));
    await vi.waitFor(() => expect(console.warn).toHaveBeenCalled());
    expect(document.getElementById('v')?.hidden).toBe(false);
});
