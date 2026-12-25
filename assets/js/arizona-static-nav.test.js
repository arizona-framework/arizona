import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

// Which navigations the static client answers and which pages it swaps in, against a
// Navigation API reduced to what it calls. The browsers' own part (history, scroll,
// focus) is e2e/parallel/arizona_static_nav.spec.js's.

const SHELL = 'shell-1';

/**
 * A generated page.
 * @param {string} title
 * @param {{head?: string, body?: string, view?: string, shell?: string|null, attrs?: string[]}} [opts]
 */
function pageHtml(title, { head = '', body = '', view = '', shell = SHELL, attrs = [] } = {}) {
    const mark = shell === null ? '' : ` data-shell="${shell}"`;
    return (
        `<!DOCTYPE html><html><head><title>${title}</title>` +
        `<meta name="description" content="${title}">${head}</head><body>${body}` +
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
        if (navigationType === 'traverse') enter(to.key, to.url);
        else
            enter(
                navigationType === 'replace' ? nav.currentEntry.key : `entry ${++entries}`,
                to.url,
            );
    }
    const options = e.intercept.mock.calls[0]?.[0];
    const done = options?.handler();
    if (!props.hold) await done;
    return Object.assign(e, { options, done });
}

let entries = 0;
/** The entries of the tab, by key. @type {Map<string, any>} */
let tab;

/**
 * Make the entry `key` the current one, of this document as any is here.
 * @param {string} key
 * @param {string} url
 */
function enter(key, url) {
    nav.currentEntry = { key, url, sameDocument: true };
    tab.set(key, nav.currentEntry);
    nav.dispatchEvent(new Event('currententrychange'));
}

const link = () => document.querySelector('#link i');
const title = () => document.querySelector('h1')?.textContent;

beforeEach(async () => {
    vi.resetModules();
    history.replaceState(null, '', '/a/');
    nav = Object.assign(new EventTarget(), {
        currentEntry: { key: 'a', url: location.href, sameDocument: true },
        entries: () => [...tab.values()],
        begun: undefined,
        navigate: vi.fn((url, { history, info }) => {
            nav.begun = go(url, {
                info,
                navigationType: history === 'replace' ? 'replace' : 'push',
            });
            return { committed: Promise.reject(), finished: Promise.reject() };
        }),
    });
    tab = new Map([['a', nav.currentEntry]]);
    vi.stubGlobal('navigation', nav);
    // None of one test runs in the next.
    vi.stubGlobal('requestAnimationFrame', () => 0);
    document.documentElement.removeAttribute('style');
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
    sessionStorage.clear();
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

    for (const early of ['<noscript><img src="/p.gif"></noscript>', '<img src="/p.gif">'])
        for (const late of [
            '<style>b{}</style>',
            '<link rel="stylesheet" href="/x.css">',
            '<script src="/x.js"></script>',
            '',
        ])
            it(`loads a page whose head ends at ${early}, before ${late || 'nothing'}`, async () => {
                serve(pageHtml('B', { head: early + late }));
                await go('/b/', { sourceElement: link() });
                expect(title()).toBe('A');
                expect(loads.assign).toHaveBeenCalledOnce();
            });

    // The layout's, the same in both: `data-shell` covers it.
    it('swaps past a style and a script the layout has in the body', async () => {
        const body = '<style>b{}</style><script>1</script><header>x</header>';
        stop();
        show(pageHtml('A', { body }));
        stop = mod.start();
        serve(pageHtml('B', { body }));
        await go('/b/', { sourceElement: link() });
        expect(title()).toBe('B');
    });

    // What followed the image is in the body on screen, where no swap takes it out.
    it('loads every page from one whose own head ended early', async () => {
        own.mockImplementation(async () =>
            respond({
                body: pageHtml('A', { head: '<img src="/p.gif"><style>b{}</style>' }),
                init: {},
                redirected: false,
            }),
        );
        await go('/b/', { sourceElement: link() });
        expect(title()).toBe('A');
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

    // As in a sandboxed frame; one with no entries left may still get a `pageshow`.
    it('does nothing in a document with no entries', async () => {
        nav.currentEntry = null;
        const failed = vi.fn((/** @type {Event} */ e) => e.preventDefault());
        window.addEventListener('error', failed);
        window.dispatchEvent(Object.assign(new Event('pageshow'), { persisted: false }));
        window.removeEventListener('error', failed);
        expect(failed).not.toHaveBeenCalled();
        stop = mod.start();
        const e = await go('/b/', { sourceElement: link(), hold: true });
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

    it('takes the page fetched for an entry app code made for the one shown', async () => {
        await go('/c/', { destination: { sameDocument: true } });
        const { key } = nav.currentEntry;
        await go('/b/', { sourceElement: link() });
        serve(pageHtml('C'));
        await back('/c/', key);
        expect(title()).toBe('C');
        serve(pageHtml('A'));
        await back('/a/', 'a');
        expect(title()).toBe('A');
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

// Firefox goes to a fragment once in a document, so a second time is the client's.
describe('the fragment of a page that came', () => {
    /** @type {any} */
    let seen;
    beforeEach(() => {
        seen = vi.fn(function (/** @type {any} */ options) {
            const { id, localName } = /** @type {any} */ (this);
            return [id || localName, options];
        });
        Element.prototype.scrollIntoView = seen;
        serve(
            pageHtml('B', {
                view:
                    '<h2 id="sec">S</h2><h2 id="caf\u00e9">C</h2><h2 id="%41">%</h2><h2 id="A">A</h2>' +
                    '<a name="">-</a><input name="old"><a name="old">O</a>' +
                    '<details><summary><i id="sum">S</i></summary><p hidden="until-found"><i id="in">I</i></p>' +
                    '<p hidden id="off">H</p></details>',
            }),
        );
    });
    afterEach(() => {
        delete (/** @type {any} */ (Element.prototype).scrollIntoView);
    });
    const at = () => seen.mock.results.map((/** @type {any} */ r) => r.value);

    it('is scrolled to at once', async () => {
        await go('/b/#sec', { sourceElement: link() });
        await go('/b/?q#caf%C3%A9', { sourceElement: link() });
        // As written first, then unescaped.
        await go('/b/?r#%41', { sourceElement: link() });
        await go('/b/?s#old', { sourceElement: link() });
        expect(at()).toEqual(
            ['sec', 'caf\u00e9', '%41', 'a'].map((id) => [id, { behavior: 'instant' }]),
        );
    });

    it('is shown with what holds it', async () => {
        const held = () => [
            document.querySelector('details')?.open,
            document.querySelector('details p')?.hasAttribute('hidden'),
            document.getElementById('off')?.hidden,
        ];
        await go('/b/#in', { sourceElement: link() });
        expect(held()).toEqual([true, false, true]);
        await go('/b/?q#off', { sourceElement: link() });
        expect(held()).toEqual([true, true, true]);
        // Seen without: a `<details>` shows its summary.
        await go('/b/?r#sum', { sourceElement: link() });
        expect(held()).toEqual([false, true, true]);
    });

    it('is left alone when nothing has it, on a Back and under az-noscroll', async () => {
        await go('/b/', { sourceElement: link() });
        await go('/b/#none', { sourceElement: link() });
        await go('/b/?q#%E0%A4%A', { sourceElement: link() });
        await go('/a/#sec', BACK);
        link()?.closest('a')?.setAttribute('az-noscroll', '');
        await go('/b/?r#sec', { sourceElement: link() });
        expect(title()).toBe('B');
        expect(seen).not.toHaveBeenCalled();
    });
});

// No `navigate` comes for it.
it('reloads on a Back to another page once the browser has lost its entry', async () => {
    await go('/b/', { sourceElement: link() });
    const pop = (/** @type {string} */ url) => {
        History.prototype.replaceState.call(history, null, '', url);
        window.dispatchEvent(new PopStateEvent('popstate'));
    };
    // App code's, on page B.
    await go('/tab/', { destination: { sameDocument: true } });
    pop('/a/');
    expect(loads.reload).not.toHaveBeenCalled();
    nav.currentEntry = null;
    for (const url of ['/b/#x', '/tab/', '/tab/#x', '/unknown/']) pop(url);
    expect(loads.reload).not.toHaveBeenCalled();
    pop('/a/');
    expect(loads.reload).toHaveBeenCalledOnce();
});

it('leaves a page kept for Back alone once the browser has lost its entry', () => {
    nav.currentEntry = null;
    const failed = vi.fn((/** @type {Event} */ e) => e.preventDefault());
    window.addEventListener('error', failed);
    window.dispatchEvent(Object.assign(new Event('pageshow'), { persisted: true }));
    window.removeEventListener('error', failed);
    expect(failed).not.toHaveBeenCalled();
});

// WebKit after a fragment, another site and Back twice: every navigation the client
// starts or answers is aborted, while the browser's own loads work.
it('leaves the page to loads once the browser has lost its entry', async () => {
    nav.currentEntry = null;
    const e = await go('/b/', { sourceElement: link(), hold: true });
    expect(e.defaultPrevented).toBe(false);
    expect(e.intercept).not.toHaveBeenCalled();
    expect(pages).not.toHaveBeenCalled();
    mod.executeJS(document.body, null, [10, '/b/']);
    await Promise.resolve();
    expect(loads.assign).toHaveBeenCalledWith(`${location.origin}/b/`);
    expect(nav.navigate).not.toHaveBeenCalled();
});

// The browser's own scroll follows the stylesheet, and takes no behavior.
describe('the scroll of a page that came, under a smooth scroll-behavior', () => {
    const { style } = document.documentElement;
    const behavior = () =>
        `${style.getPropertyValue('scroll-behavior')} ${style.getPropertyPriority('scroll-behavior')}`.trim();
    /** What waits for the next frame. @type {(() => void)[]} */
    let waiting;
    const frames = (/** @type {number} */ n) => {
        for (let i = 0; i < n; i++) for (const run of waiting.splice(0)) run();
    };
    /** What each scroll went by. @type {string[]} */
    let by;
    beforeEach(() => {
        by = [];
        waiting = [];
        vi.stubGlobal('requestAnimationFrame', (/** @type {() => void} */ run) =>
            waiting.push(run),
        );
        style.setProperty('scroll-behavior', 'smooth');
        nav.addEventListener('navigate', (/** @type {any} */ e) => {
            e.scroll = vi.fn(() => {
                by.push(behavior());
            });
        });
    });
    afterEach(() => document.documentElement.removeAttribute('style'));

    it('is at once, and the behavior put back', async () => {
        await go('/b/', { sourceElement: link() });
        expect(by).toEqual(['auto important']);
        frames(2);
        expect(behavior()).toBe('smooth');
    });

    // The first one's wait ends while the second's scroll may still be on.
    it('is at once right after another', async () => {
        await go('/b/', { sourceElement: link() });
        frames(1);
        serve(pageHtml('C'));
        await go('/c/', { sourceElement: link() });
        frames(1);
        expect(behavior()).toBe('auto important');
        frames(1);
        expect(behavior()).toBe('smooth');
    });

    // Firefox starts for the place of a Back before its page is here.
    it('is at once from the start of a Back', async () => {
        await go('/b/', { sourceElement: link() });
        frames(2);
        const e = await go('/a/', { ...BACK, hold: true });
        expect(e.scroll).not.toHaveBeenCalled();
        expect(behavior()).toBe('auto important');
        await e.done;
    });

    it('leaves what app code sets between the start of a Back and its page', async () => {
        await go('/b/', { sourceElement: link() });
        frames(2);
        const answered = pages.getMockImplementation();
        pages.mockImplementation(async (/** @type {any} */ ...args) => {
            await Promise.resolve();
            style.removeProperty('scroll-behavior');
            return answered(...args);
        });
        await go('/a/', BACK);
        expect(by).toEqual(['auto important', 'auto important']);
        frames(2);
        expect(behavior()).toBe('');
    });

    // It is what the client sets too.
    it('puts back an important one of the page', async () => {
        await go('/b/', { sourceElement: link() });
        frames(2);
        style.setProperty('scroll-behavior', 'auto', 'important');
        await go('/a/', { sourceElement: link() });
        frames(2);
        expect(behavior()).toBe('auto important');
    });

    it('leaves what app code sets meanwhile', async () => {
        await go('/b/', { sourceElement: link() });
        style.setProperty('scroll-behavior', 'auto');
        frames(2);
        expect(behavior()).toBe('auto');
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
        const write = await go('/slow/?one', {
            navigationType: 'replace',
            destination: { sameDocument: true },
            hold: true,
        });
        expect(write.intercept).not.toHaveBeenCalled();
        serve(pageHtml('C'));
        await land();
        expect(title()).toBe('C');
        serve(pageHtml('SLOW'));
        const back = await go('/slow/?one', {
            navigationType: 'traverse',
            destination: { sameDocument: true, key },
        });
        expect(back.intercept).toHaveBeenCalled();
        expect(title()).toBe('SLOW');
        // Under the page's own URL, which another entry of it may have.
        const same = await go('/slow/', { ...BACK, destination: { sameDocument: true, key: 'x' } });
        expect(same.intercept).not.toHaveBeenCalled();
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

    describe.each([
        ['a download', '/x.zip', { downloadRequest: '' }],
        ['a link another program opens', 'mailto:a@example.com', {}],
    ])('over %s, which ends its navigation as the browser counts it', (_what, url, props) => {
        /** @type {any[]} */
        let events;
        const download = async () => {
            events.at(-1).abort();
            await go(url, props);
            vi.advanceTimersByTime(0);
        };
        beforeEach(async () => {
            events = [];
            nav.addEventListener('navigate', (/** @type {any} */ e) => events.push(e));
            await ask();
            vi.advanceTimersByTime(200);
            await download();
        });

        it('comes all the same', async () => {
            expect(pages.mock.calls[0][1].signal.aborted).toBe(false);
            await land();
            expect(title()).toBe('B');
            expect(events[1].scroll).toHaveBeenCalledOnce();
        });

        it('comes once when app code writes its entry too', async () => {
            const write = () =>
                go('/b/#one', {
                    navigationType: 'replace',
                    destination: { sameDocument: true },
                    hold: true,
                });
            await write();
            await download();
            await write();
            await land();
            expect(title()).toBe('B');
            expect(events.map((e) => e.scroll.mock.calls.length)).toEqual([0, 1, 0, 0, 0, 0]);
        });

        // Two handlers wait for the page by then: only the last puts it on screen.
        it('comes once under an entry app code wrote', async () => {
            await go('/b/#one', {
                navigationType: 'replace',
                destination: { sameDocument: true },
                hold: true,
            });
            await download();
            await land();
            expect(title()).toBe('B');
            const scrolls = events.reduce((n, e) => n + e.scroll.mock.calls.length, 0);
            expect(scrolls).toBe(1);
            expect(outcomes()).toBe(1);
            expect(loads.reload).not.toHaveBeenCalled();
        });

        it('is still given up when the browser stops it after', async () => {
            await go('/b/#one', {
                navigationType: 'replace',
                destination: { sameDocument: true },
                hold: true,
            });
            events.at(-1).abort();
            vi.advanceTimersByTime(0);
            await land();
            expect(title()).toBe('A');
        });

        it('still gives way to a newer navigation', async () => {
            await go('/c/', {});
            await land();
            expect(title()).toBe('A');
        });
    });

    // The address is not the page's on screen yet.
    it('leaves its entry its own when the client is started again', async () => {
        await ask();
        vi.advanceTimersByTime(200);
        const { key, url } = nav.currentEntry;
        stop();
        stop = mod.start();
        const to = (/** @type {string} */ key, /** @type {string} */ url) =>
            go(url, {
                navigationType: 'traverse',
                destination: { sameDocument: true, key },
                hold: true,
            });
        await to('a', '/a/');
        expect((await to(key, url)).intercept).toHaveBeenCalled();
        await land();
        expect(title()).toBe('B');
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
        ['a link another program opens', 'mailto:a@example.com', {}],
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

// The document changes, the entries stay.
describe('the entries of a page loaded again', () => {
    const KEY = 'arizona:pages';
    const write = (/** @type {string} */ url) => go(url, { destination: { sameDocument: true } });
    const to = (/** @type {string} */ key) =>
        go(tab.get(key).url, {
            navigationType: 'traverse',
            destination: { sameDocument: true, key },
        });
    /** Load the current entry again, and run `early` before the client starts. */
    async function reload(early = async () => {}) {
        stop();
        const { url } = nav.currentEntry;
        history.replaceState(null, '', url);
        vi.spyOn(performance, 'getEntriesByType').mockReturnValue([
            /** @type {any} */ ({ name: url }),
        ]);
        vi.resetModules();
        show(pageHtml('again'));
        await early();
        mod = await import('./arizona-static.js');
        stop = mod.start();
    }
    const fetches = async (/** @type {string} */ key) =>
        (await to(key)).intercept.mock.calls.length > 0;

    it('are still of the page', async () => {
        await write('/a/?q=1');
        const { key } = nav.currentEntry;
        await write('/step/');
        const step = nav.currentEntry.key;
        await to(key);
        await reload();
        for (const entry of ['a', step, key, 'a']) expect(await fetches(entry)).toBe(false);
    });

    it('are of the page they were swapped in for', async () => {
        await go('/b/', { sourceElement: link() });
        await reload();
        serve(pageHtml('A'));
        expect(await fetches('a')).toBe(true);
        expect(title()).toBe('A');
    });

    // The host answers its URL now, not what app code made it of.
    it('are of the page of their URL, for one that is another', async () => {
        await write('/c/');
        const { key } = nav.currentEntry;
        await write('/c/#x');
        const fragment = nav.currentEntry.key;
        await to(key);
        await reload();
        expect(await fetches(fragment)).toBe(false);
        serve(pageHtml('A'));
        expect(await fetches('a')).toBe(true);
    });

    // Its hooks may read the query.
    it('keep apart two pages of one file', async () => {
        await go('/a/?p=2', { sourceElement: link() });
        await reload();
        expect(await fetches('a')).toBe(true);
    });

    it('keep them apart when app code pushed the one loaded again', async () => {
        history.replaceState(null, '', '/a/?p=1');
        await go('/b/', { sourceElement: link() });
        await write('/a/?p=2');
        await reload();
        expect(await fetches('a')).toBe(true);
    });

    // A `location.replace` keeps the entry's key.
    it('take the name of a page loaded in their place', async () => {
        nav.currentEntry.url = `${location.origin}/a/?p=2`;
        await reload();
        await go('/a/', { sourceElement: link() });
        expect(await fetches('a')).toBe(true);
    });

    it('tell the page by the one loaded when app code pushed another since', async () => {
        await go('/a/?p=2', { sourceElement: link() });
        await reload(async () => enter('early', `${location.origin}/early/`));
        expect(await fetches('a')).toBe(true);
    });

    // An iframe of the site, or a page the browser kept for Back, writes there too.
    it('are kept beside those of another document of the tab', async () => {
        await write('/step/');
        const kept = () => new Map(JSON.parse(sessionStorage.getItem(KEY) ?? '[]'));
        const mine = kept();
        sessionStorage.setItem(KEY, JSON.stringify([...mine, ['other', '/x/']]));
        await write('/a/?q=1');
        expect(kept().get('other')).toBe('/x/');
        sessionStorage.setItem(KEY, JSON.stringify([...kept(), ['other', '/y/']]));
        await reload();
        sessionStorage.setItem(KEY, JSON.stringify([...kept(), ['other', '/z/']]));
        await write('/a/?q=2');
        expect(kept().get('other')).toBe('/z/');
        for (const [key, [page]] of mine) expect(kept().get(key)[0]).toBe(page);
    });

    it('may be made before the client starts', async () => {
        await write('/a/?q=1');
        const { key } = nav.currentEntry;
        await reload(async () => enter('early', `${location.origin}/early/`));
        for (const entry of [key, 'a', 'early']) expect(await fetches(entry)).toBe(false);
    });

    // A page of the same file, left for this one by a plain link.
    it("are no other document's", async () => {
        await go('/a/?p=2', { sourceElement: link() });
        await write('/a/');
        for (const entry of tab.values()) entry.sameDocument = false;
        enter('new', `${location.origin}/a/`);
        sessionStorage.setItem(
            KEY,
            JSON.stringify(
                JSON.parse(sessionStorage.getItem(KEY) ?? '[]').filter(
                    (/** @type {string[]} */ [key]) => key !== 'new',
                ),
            ),
        );
        await reload();
        const kept = new Map(JSON.parse(sessionStorage.getItem(KEY) ?? '[]'));
        expect(kept.get('new')?.[0]).toBe(`${location.origin}/a/`);
    });

    it('are told apart from newer ones with the same URL', async () => {
        await go('/a/?p=1', { sourceElement: link() });
        await write('/a/');
        const { key } = nav.currentEntry;
        await to('a');
        await reload();
        expect(await fetches(key)).toBe(true);
    });

    it('are told apart from older ones when app code pushed another since', async () => {
        await go('/a/?p=1', { sourceElement: link() });
        await write('/a/');
        const { key } = nav.currentEntry;
        await reload(async () => enter('early', `${location.origin}/early/`));
        expect(await fetches(key)).toBe(false);
    });

    // Its key is that of the page it took the place of.
    it('have no name under a URL app code wrote before the client starts', async () => {
        nav.currentEntry.url = `${location.origin}/a/?p=1`;
        await reload(async () => {
            nav.currentEntry.url = `${location.origin}/a/?q=2`;
            enter('early', `${location.origin}/early/`);
        });
        await go('/a/', { sourceElement: link() });
        expect(await fetches('a')).toBe(true);
    });

    it('may be made while the client is stopped', async () => {
        stop();
        enter('stopped', `${location.origin}/step/`);
        stop = mod.start();
        expect(await fetches('a')).toBe(false);
        expect(await fetches('stopped')).toBe(false);
    });

    it('are told by their URLs without what was kept', async () => {
        await write('/a/?q=1');
        for (const kept of [null, '{', '5', JSON.stringify([[nav.currentEntry.key, 5]])]) {
            if (kept === null) sessionStorage.removeItem(KEY);
            else sessionStorage.setItem(KEY, kept);
            await reload();
            expect(await fetches('a')).toBe(false);
            await to([...tab.keys()].at(-1));
        }
    });

    // An older record would name the wrong page for an entry another took since.
    it('leave no older record behind when the storage is full', async () => {
        await write('/a/?q=1');
        expect(sessionStorage.getItem(KEY)).not.toBeNull();
        const set = vi.spyOn(Storage.prototype, 'setItem').mockImplementation(() => {
            throw new Error('full');
        });
        await write('/a/?q=2');
        set.mockRestore();
        expect(sessionStorage.getItem(KEY)).toBeNull();
    });

    it('are recorded up to a limit, the newest kept', async () => {
        for (let i = 0; i < 120; i++) await write(`/a/?q=${i}`);
        const kept = JSON.parse(sessionStorage.getItem(KEY) ?? '[]');
        expect(kept).toHaveLength(100);
        expect(kept.at(-1)[0]).toBe(nav.currentEntry.key);
    });

    // A scroll-spy writes at every scroll.
    it('are written only when they change', async () => {
        await write('/a/?q=1');
        const set = vi.spyOn(Storage.prototype, 'setItem');
        await go('/a/?q=1#x', { navigationType: 'replace', destination: { sameDocument: true } });
        expect(set).not.toHaveBeenCalled();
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
