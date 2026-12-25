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
/** @type {{replace: any, assign: any, reload: any}} */
let loads;
/** The fetches of pages, and what the page asks for its own policy answers. */
/** @type {any} */
let pages;
/** @type {any} */
let own;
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

/** @param {typeof answer} a */
const respond = ({ body, init, redirected }) =>
    Object.defineProperty(new Response(body, init), 'redirected', { value: redirected });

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
    const { navigationType, destination: to } = e;
    // The browser moves on to the entry before the handler runs.
    if (!e.defaultPrevented && (to.sameDocument || e.intercept.mock.calls.length > 0)) {
        if (navigationType === 'traverse') enter(to.key);
        else enter(navigationType === 'replace' ? nav.currentEntry.key : `entry ${++entries}`);
    }
    const options = e.intercept.mock.calls[0]?.[0];
    const done = options?.handler();
    if (!props.hold) await done;
    return Object.assign(e, { options, done });
}

let entries = 0;

/** Make the entry `key` the current one. @param {string} key */
function enter(key) {
    nav.currentEntry = { key };
    nav.dispatchEvent(new Event('currententrychange'));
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
    loads = { replace: vi.fn(), assign: vi.fn(), reload: vi.fn() };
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
    pages = vi.fn(async () => respond(answer));
    own = vi.fn(async () => respond({ body: '', init: {}, redirected: false }));
    vi.stubGlobal('fetch', (/** @type {any} */ url, /** @type {any} */ init) =>
        (init?.cache === 'force-cache' ? own : pages)(url, init),
    );
    const write = history.replaceState.bind(history);
    vi.spyOn(history, 'replaceState').mockImplementation((state, unused, url) => {
        write(state, unused, url);
        go(location.href, {
            navigationType: 'replace',
            destination: { sameDocument: true },
            hold: true,
        });
    });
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
        [
            'the links and items of the page',
            {
                head:
                    '<link rel="canonical" href="/b/"><link rel="alternate" href="/b.rss">' +
                    '<link rel="prev" href="/a/"><link rel="next" href="/c/">' +
                    '<meta itemprop="name" content="B">',
            },
        ],
        ['a <noscript> image in the view', { view: '<noscript><img src="/p.gif"></noscript>' }],
        ['microdata in the view', { view: '<meta itemprop="name" content="B">' }],
        ['an SVG title in the view', { view: '<svg><title>B</title></svg>' }],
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
        ['another icon', { head: '<link rel="icon" href="/b.svg">' }],
        ['anything new in the head', { head: '<link rel="preload" href="/x">' }],
        ['two root views', { view: '</div><div az-view>' }],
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

    // An <img> ends the head for a parser that takes no script to run.
    for (const late of [
        '<meta name="late" content="B">',
        '<meta property="og:late" content="B">',
        '<link rel="canonical" href="/b/">',
        '<link rel="alternate" href="/b.rss">',
        '<title>late</title>',
    ])
        it(`loads a page whose head loses ${late} to a <noscript> image`, async () => {
            serve(pageHtml('B', { head: `<noscript><img src="/p.gif"></noscript>${late}` }));
            await go('/b/', { sourceElement: link() });
            expect(title()).toBe('A');
            expect(document.head.querySelector('[name=description]')).not.toBeNull();
            expect(loads.assign).toHaveBeenCalledOnce();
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
        pages.mockRejectedValueOnce(new TypeError('offline'));
        await go('/b/', { sourceElement: link() });
        expect(loads.assign).toHaveBeenCalledTimes(answers.length + 1);
        expect(title()).toBe('A');
    });

    it('loads with the entry back at the URL of the page on screen', async () => {
        serve('', { status: 404 });
        history.pushState(null, '', '/b/');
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
        const e = await go('/a/#x', { hashChange: true, destination: { sameDocument: true } });
        expect(e.intercept).not.toHaveBeenCalled();
    });

    // A reload keeps it, but gives the entry no document of its own, so only a page
    // with a client to answer Back may be reloaded.
    it('reloads an entry with a history.state, for a page with a client', async () => {
        serve(pageHtml('B', { shell: 'shell-2' }));
        await go('/b/', { ...BACK, destination: { sameDocument: true, key: 'no state' } });
        expect(loads.reload).not.toHaveBeenCalled();
        const state = { filter: 'x' };
        history.replaceState(state, '', '/a/');
        loads.replace.mockClear();
        await go('/b/', BACK);
        expect(loads.reload).toHaveBeenCalledOnce();
        expect(loads.replace).not.toHaveBeenCalled();
        for (const [key, body, init] of /** @type {Array<[string, string, ResponseInit]>} */ ([
            ['no client', pageHtml('B', { shell: null }), {}],
            ['no page', '', { status: 404 }],
        ])) {
            loads.replace.mockClear();
            serve(body, init);
            await go('/b/', { ...BACK, destination: { sameDocument: true, key } });
            expect(loads.replace).toHaveBeenCalledOnce();
            // Still there if the load comes to nothing.
            expect(history.state).toEqual(state);
        }
        expect(loads.reload).toHaveBeenCalledOnce();
    });

    // Left for another page while B, whose entry was made, was still on its way.
    it('loads the page of the address when kept for Back without it', () => {
        const shown = (/** @type {boolean} */ persisted) =>
            window.dispatchEvent(Object.assign(new Event('pageshow'), { persisted }));
        shown(true);
        expect(loads.replace).not.toHaveBeenCalled();
        history.pushState(null, '', '/b/#x');
        nav.currentEntry = { key: 'left' };
        shown(false);
        expect(loads.replace).not.toHaveBeenCalled();
        shown(true);
        expect(loads.replace).toHaveBeenCalledExactlyOnceWith(`${location.origin}/b/#x`);
        expect(location.pathname).toBe('/a/');
    });

    it('loads when the root view is popped out', async () => {
        // Another view, of the page's own code, is not it.
        document
            .getElementById('v')
            ?.replaceWith(
                Object.assign(document.createElement('div'), { innerHTML: '<p az-view></p>' }),
            );
        await go('/b/', { sourceElement: link() });
        expect(loads.assign).toHaveBeenCalledOnce();
    });
});

describe('the policy a document was loaded with', () => {
    const CSP = 'content-security-policy';
    /** @param {Record<string, string>} headers */
    const from = (headers, status = 200, redirected = false) =>
        own.mockImplementation(async () =>
            respond({ body: '', init: { status, headers }, redirected }),
        );
    /** Whether B, answered with `headers`, is swapped in. @param {Record<string, string>} headers */
    async function swaps(headers) {
        serve(pageHtml('B'), { headers: { 'content-type': 'text/html', ...headers } });
        await go('/b/', { sourceElement: link() });
        return title() === 'B';
    }

    for (const name of [CSP, 'permissions-policy']) {
        it(`${name}: swaps under the same`, async () => {
            from({ [name]: 'x' });
            expect(await swaps({ [name]: 'x' })).toBe(true);
        });
        it(`${name}: loads under another`, async () => {
            from({ [name]: 'x' });
            expect(await swaps({ [name]: 'y' })).toBe(false);
        });
        it(`${name}: loads the page without it`, async () => {
            from({ [name]: 'x' });
            expect(await swaps({})).toBe(false);
        });
        it(`${name}: loads the page with it from one without`, async () => {
            expect(await swaps({ [name]: 'x' })).toBe(false);
        });
    }

    it('tells one policy from the other', async () => {
        from({ [CSP]: 'x' });
        expect(await swaps({ 'permissions-policy': 'x' })).toBe(false);
    });

    for (const [what, fail] of /** @type {Array<[string, () => void]>} */ ([
        ['offline', () => own.mockRejectedValue(new TypeError('offline'))],
        ['not a 200', () => from({ [CSP]: 'x' }, 404)],
        ['redirected', () => from({ [CSP]: 'x' }, 200, true)],
    ]))
        it(`cannot be told (${what}): loads every page`, async () => {
            fail();
            expect(await swaps({ [CSP]: 'x' })).toBe(false);
            expect(await swaps({})).toBe(false);
        });

    // Neither an entry app code wrote, nor a client started again, nor a swap changes it.
    it('is asked for once, of the URL the document was loaded from', async () => {
        history.pushState(null, '', '/written/');
        stop();
        stop = mod.start();
        expect(own).not.toHaveBeenCalled();
        await go('/b/', { sourceElement: link() });
        serve(pageHtml('C'));
        await go('/c/', { sourceElement: link() });
        expect(title()).toBe('C');
        expect(own).toHaveBeenCalledExactlyOnceWith(`${location.origin}/a/`, {
            cache: 'force-cache',
        });
    });

    it('outlives the navigation that asked for it', async () => {
        await go('/b/', { sourceElement: link(), hold: true });
        await go('/x/', {});
        await go('/b/', { sourceElement: link() });
        expect(title()).toBe('B');
        expect(own).toHaveBeenCalledOnce();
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
            await go('/a/#x', {
                sourceElement,
                hashChange: true,
                destination: { sameDocument: true },
            }),
            await go('/a/?tab=2', { destination: { sameDocument: true } }),
        ];
        for (const e of left) {
            expect(e.intercept).not.toHaveBeenCalled();
            expect(e.defaultPrevented).toBe(false);
        }
        expect(pages).not.toHaveBeenCalled();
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

    const back = (/** @type {string} */ url, /** @type {string} */ key) =>
        go(url, { navigationType: 'traverse', destination: { sameDocument: true, key } });

    it('answers Back to another page, not within the page on screen', async () => {
        // App code pushes an entry for page A, then a link swaps B in.
        await go('/a/?tab=2', { destination: { sameDocument: true } });
        const { key } = nav.currentEntry;
        expect((await back('/a/', 'a')).intercept).not.toHaveBeenCalled();
        expect((await back('/a/?tab=2', key)).intercept).not.toHaveBeenCalled();
        await go('/b/', { sourceElement: link() });
        serve(pageHtml('A'));
        expect((await back('/a/?tab=2', key)).intercept).toHaveBeenCalled();
        expect(title()).toBe('A');
        // Which is page A again, whatever its URL.
        expect((await back('/a/', 'a')).intercept).not.toHaveBeenCalled();
    });

    // `updateCurrentEntry` changes it with no navigation.
    it('counts the address as reached once the page is here', async () => {
        await go('/b/', { sourceElement: link() });
        nav.dispatchEvent(new Event('currententrychange'));
        const e = await go('/b/#x', { hashChange: true, destination: { sameDocument: true } });
        expect(e.intercept).not.toHaveBeenCalled();
    });

    it('forgets whose an entry was once a page replaces it', async () => {
        await go('/a/#x', { hashChange: true, destination: { sameDocument: true } });
        const { key } = nav.currentEntry;
        mod.executeJS(document.body, null, [10, '/b/', { replace: true }]);
        await vi.waitFor(() => expect(title()).toBe('B'));
        expect(nav.currentEntry.key).toBe(key);
        serve(pageHtml('C'));
        await go('/c/', { sourceElement: link() });
        expect(title()).toBe('C');
        serve(pageHtml('B'));
        await back('/b/', key);
        // Page A again: an entry still taken for A's would leave B on screen.
        expect((await back('/a/', 'a')).intercept).toHaveBeenCalled();
    });

    // One cancelled made no entry, so the next entry is not of the page it was on.
    it('records no entry of a navigation another listener cancels', async () => {
        const cancel = (/** @type {Event} */ e) => e.preventDefault();
        nav.addEventListener('navigate', cancel);
        await go('/a/?tab=2', { destination: { sameDocument: true }, hold: true });
        nav.removeEventListener('navigate', cancel);
        await go('/b/', { sourceElement: link() });
        const { key } = nav.currentEntry;
        serve(pageHtml('A'));
        await back('/a/', 'a');
        expect(title()).toBe('A');
        expect((await back('/b/', key)).intercept).toHaveBeenCalled();
    });

    it('drops a page a newer navigation overtook', async () => {
        const e = await go('/b/', { ...BACK, hold: true });
        e.abort();
        await e.done;
        expect(title()).toBe('A');
        expect(loads.replace).not.toHaveBeenCalled();
    });

    // Any `history` write ends the navigation as the browser counts it, and the new page
    // is shown all the same.
    it('scrolls a page whose hook ends its navigation as it mounts', async () => {
        serve(pageHtml('B', { view: '<p az-hook="Writes"></p>' }));
        const e = await go('/b/', { ...BACK, hold: true });
        mod.hooks.Writes = { mounted: () => e.abort() };
        await e.done;
        expect(title()).toBe('B');
        expect(e.scroll).toHaveBeenCalledOnce();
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
        run([10, '/b/', { noscroll: true }]);
        await vi.waitFor(() => expect(title()).toBe('B'));
        const e = await nav.begun;
        expect(e.options.scroll).toBe('manual');
        expect(e.scroll).not.toHaveBeenCalled();
    });

    // Its origin is this page's.
    it('refuses a blob: URL', async () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        run([10, `blob:${location.origin}/0-1-2`, {}]);
        await microtask();
        expect(warn).toHaveBeenCalledOnce();
        expect(pages).not.toHaveBeenCalled();
        expect(loads.assign).not.toHaveBeenCalled();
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
        const answerNow = pages.getMockImplementation();
        pages.mockImplementation(async (/** @type {any} */ _, init) => {
            await slow;
            init.signal.throwIfAborted();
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
        expect(pages).toHaveBeenCalledOnce();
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
        const { signal } = pages.mock.calls[0][1];
        expect(signal.aborted).toBe(false);
        /** @type {any} */ (events.at(-1)).abort();
        vi.advanceTimersByTime(0);
        expect(signal.aborted).toBe(true);
    });

    // A scroll-spy writes to the entry already made for the page on its way.
    it('goes on under an entry app code writes meanwhile', async () => {
        /** @type {any[]} */
        const events = [];
        nav.addEventListener('navigate', (/** @type {any} */ e) => events.push(e));
        await ask();
        vi.advanceTimersByTime(200);
        for (const hash of ['#one', '#two']) {
            events.at(-1).abort();
            await go(`/b/${hash}`, {
                navigationType: 'replace',
                destination: { sameDocument: true },
                hold: true,
            });
        }
        vi.advanceTimersByTime(0);
        await land();
        expect(pages).toHaveBeenCalledOnce();
        expect(title()).toBe('B');
        // By the navigation of the page: the entry's own scroll, on Back.
        expect(events.map((e) => e.scroll.mock.calls.length)).toEqual([0, 1, 0, 0]);
        expect(events.at(-1).intercept.mock.calls[0][0].scroll).toBe('manual');
    });

    // A slow A has its entry when C is asked for: a write then is still of A's entry.
    it("leaves A's entry to A while another page is waited for", async () => {
        /** @type {any[]} */
        const events = [];
        nav.addEventListener('navigate', (/** @type {any} */ e) => events.push(e));
        await go('/slow/', { sourceElement: link(), hold: true });
        vi.advanceTimersByTime(200);
        const { key } = nav.currentEntry;
        events.at(-1).abort();
        await go('/c/', { sourceElement: link(), hold: true });
        const write = await go('/slow/#one', {
            navigationType: 'replace',
            destination: { sameDocument: true },
            hold: true,
        });
        expect(write.intercept).not.toHaveBeenCalled();
        serve(pageHtml('C'));
        await land();
        expect(title()).toBe('C');
        serve(pageHtml('SLOW'));
        const back = await go('/slow/#one', {
            navigationType: 'traverse',
            destination: { sameDocument: true, key },
        });
        expect(back.intercept).toHaveBeenCalled();
        expect(title()).toBe('SLOW');
        // And it is that page on screen now, not the one the write was made on.
        const first = await go('/a/', { ...BACK, destination: { sameDocument: true, key: 'a' } });
        expect(first.intercept).toHaveBeenCalled();
    });

    it('keeps the page asked for next when the browser ends the last one', async () => {
        /** @type {any[]} */
        const events = [];
        nav.addEventListener('navigate', (/** @type {any} */ e) => events.push(e));
        await ask();
        vi.advanceTimersByTime(200);
        events.at(-1).abort();
        await go('/c/', { sourceElement: link(), hold: true });
        vi.advanceTimersByTime(0);
        await land();
        expect(nav.navigate.mock.calls.at(-1)[0]).toBe(`${location.origin}/c/`);
        expect(title()).toBe('B');
    });

    it('loads nothing when the page is left after it started', async () => {
        await ask();
        vi.advanceTimersByTime(200);
        window.dispatchEvent(new Event('pagehide'));
        await land();
        expect(loads.replace).not.toHaveBeenCalled();
        expect(title()).toBe('A');
    });

    it('stays stopped when app code writes an entry after', async () => {
        /** @type {any[]} */
        const events = [];
        nav.addEventListener('navigate', (/** @type {any} */ e) => events.push(e));
        await ask();
        vi.advanceTimersByTime(200);
        events.at(-1).abort();
        vi.advanceTimersByTime(0);
        const e = await go('/b/#one', {
            navigationType: 'replace',
            destination: { sameDocument: true },
        });
        expect(e.intercept).not.toHaveBeenCalled();
        await land();
        expect(title()).toBe('A');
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
            const { signal } = pages.mock.calls[0][1];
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
        expect(pages).not.toHaveBeenCalled();
    });
});

// An answer to what the old page asked for is not the new page's.
it('applies nothing of a fetch the swapped-out page raised', async () => {
    /** @type {(r: Response) => void} */
    let respond = () => {};
    pages.mockReturnValueOnce(
        new Promise((done) => {
            respond = done;
        }),
    );
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    mod.executeJS(document.body, null, [22, '/api', { method: 'post', body: {} }]);
    expect(pages).toHaveBeenCalledOnce();
    await go('/b/', { sourceElement: link() });
    respond(new Response(JSON.stringify([[1, '#v']]), { status: 200 }));
    await vi.waitFor(() => expect(console.warn).toHaveBeenCalled());
    expect(document.getElementById('v')?.hidden).toBe(false);
});
