/**
 * Navigation between the pages of a generated site: fetch the next page's file and
 * swap its view in, or load the page when a swap could show something a load would
 * not. The browser's Navigation API keeps the history entries, each one's scroll
 * position, the fragment jump, the focus and what cancels what; without it a link
 * is a link.
 *
 * The page is fetched before the browser is told of the navigation: until its handler
 * settles, the browser shows the tab as loading, which a page already here need not.
 */
import { applyChoosers } from './arizona-attrs.js';
import { reconcilePipWindows, retireStaleCopies } from './arizona-docs.js';
import { embeddedAttrs, embedOf, noteAzAttrs, whenParsed } from './arizona-events.js';
import { destroyHooks, mountHooks } from './arizona-hooks.js';
import { host } from './arizona-host.js';
import { parseTransitionAttr, runTransition } from './arizona-transitions.js';
import { isFragmentOfPage, loadPage, pageUrl } from './arizona-util.js';

/** The head elements that go with the page: a swap puts the new page's in. */
const PAGE_HEAD =
    'title,meta[name],meta[property],meta[itemprop],script[type$=json],' +
    'link:is([rel=canonical],[rel=alternate],[rel=prev],[rel=next])';

/** What only the browser's own parser runs or attaches. */
const NEEDS_LOAD = 'script:not([type$=json]),template[shadowrootmode]';

/**
 * How long, in ms, a page may take before the navigation starts without it, so the
 * browser shows the new address and the tab as loading: past this a click that shows
 * nothing feels ignored.
 */
const PATIENCE = 200;

/** Where `_pageOf` crosses a reload, in sessionStorage. */
const PAGES_KEY = 'arizona:pages';

/** How many entries are kept there: about what a browser keeps in a tab's history. */
const PAGES_MAX = 100;

/** What `arizona_static` rendered around the view, hashed: none while not bound. */
let _shell = /** @type {string|undefined} */ (undefined);
let _head = '';

/** The URL this document was loaded from: a swap changes the address, not its policy. */
let _loadedFrom = '';

/** The policy this document runs under, once asked for: null when it cannot be told. */
let _policy = /** @type {Promise<string|null>|null} */ (null);

/** The fetched pages only a load can show, whatever they hold. @type {WeakSet<Document>} */
const _needLoad = new WeakSet();

/** The root view on screen, wherever it is now. @type {Element|null} */
let _view = null;

/** The page on screen, without its fragment. */
let _shown = '';

/** Whether the address names a page still being fetched, `_shown` being on screen. */
let _ahead = false;

/**
 * A page on its way: `doc` once it is here, `id` its URL without a fragment, `event`
 * the navigation to it once that started.
 * @typedef {{id: string, page: Promise<Document|null>, doc?: Document, event?: any,
 *   fetching: AbortController, noscroll?: boolean,
 *   transition?: {types?: string[]}|null}} Coming
 */

/** @type {Coming|null} */
let _coming = null;

/** Of the navigation answered last. @type {AbortSignal|null} */
let _signal = null;

/** A URL the browser opens as a page; any other it hands to a program (`mailto:`). */
const PAGE_URL = /^(https?|blob|data|file|about):/;

/** Whether what ended that navigation opens no page (a download, a `mailto:`). */
let _outlived = false;

/** The page the entry of the navigation starting now is of, when not the one on screen. */
let _answer = /** @type {{id: string}|null} */ (null);

/**
 * The page each entry shows, by its key, as app code may push any URL for one; beside
 * it the URL the entry had then. A page loaded in the place of another keeps the key.
 */
const _pageOf = /** @type {Map<string, [page: string, url: string]>} */ (new Map());

/** @returns {any} */
const navigation = () => /** @type {any} */ (window).navigation;

/**
 * WebKit may lose the page's entry (Back twice, over a fragment, from another site).
 * It then aborts whatever the client starts or answers, but still loads a link.
 */
const lostEntry = () => navigation().currentEntry === null;

/** @param {URL|Location} u */
const withoutHash = (u) => u.origin + u.pathname + u.search;

/** @param {string} url */
const bare = (url) => withoutHash(new URL(url));

/**
 * Whether two URLs are of one file of the site, whatever their queries.
 * @param {string|undefined} a
 * @param {string} b
 */
const sameFile = (a, b) => a?.split(/[?#]/)[0] === b.split(/[?#]/)[0];

/** The `scroll-behavior` `<html>` has of its own, while one is set over it. */
let _ownBehavior = ['', ''];

/** The calls of `scrollAtOnce` whose scroll may still be on. */
let _atOnce = 0;

/**
 * Run `scroll`, the browser's own to where a page that just came is to be, as a load
 * does: at once, whatever `scroll-behavior` the stylesheet gives the page. The browser's
 * takes no behavior.
 * @param {() => void} scroll
 */
function scrollAtOnce(scroll) {
    const name = 'scroll-behavior';
    const { style } = document.documentElement;
    const current = () => [style.getPropertyValue(name), style.getPropertyPriority(name)];
    /** Whether what is set is ours: app code may set its own over it at any time. */
    const isOurs = () => current().join() === 'auto,important';
    if (_atOnce++ === 0 || !isOurs()) _ownBehavior = current();
    style.setProperty(name, 'auto', 'important');
    // The browser goes by the style it last laid the page out with.
    document.documentElement.getBoundingClientRect();
    scroll();
    // Put back once the next frame is drawn: Chromium restores the scroll of a Back in it.
    requestAnimationFrame(() =>
        requestAnimationFrame(() => {
            if (--_atOnce === 0 && isOurs())
                style.setProperty(name, _ownBehavior[0], _ownBehavior[1]);
        }),
    );
}

/**
 * What a fragment names in the page: an element by its id, else an `<a>` by its name.
 * @param {string} id
 */
const named = (id) =>
    document.getElementById(id) ??
    Array.from(document.getElementsByName(id)).find((el) => el.localName === 'a');

/**
 * Scroll to what the fragment of `url` names, as the browser does the first time.
 * @param {string} url
 */
function scrollToFragment(url) {
    const id = new URL(url).hash.slice(1);
    if (!id) return;
    let el = named(id);
    try {
        el ??= named(decodeURIComponent(id));
    } catch {
        /* a `%` in it escapes nothing */
    }
    if (!el) return;
    // The browser shows it, too: a `<details>` hides all it holds but its summary.
    for (let at = /** @type {HTMLElement|null} */ (el); at; at = at.parentElement) {
        if (at.getAttribute('hidden') === 'until-found') at.hidden = false;
        const box = at.parentElement;
        if (box instanceof HTMLDetailsElement && at.localName !== 'summary') box.open = true;
    }
    el.scrollIntoView({ behavior: 'instant' });
}

/** @param {Document} doc */
const shellOf = (doc) => embedOf(doc)?.dataset.shell;

/** @param {Document} doc */
const headOf = (doc) =>
    Array.from(doc.head.children)
        .filter((el) => !el.matches(`${PAGE_HEAD},noscript`))
        .map((el) => el.outerHTML)
        .join('');

/**
 * The root view of a page: the one no other holds. Of two, neither is known to be it.
 * @param {Document} doc
 */
function rootOf(doc) {
    const all = Array.from(doc.querySelectorAll('[az-view]'));
    const roots = all.filter((el) => !el.parentElement?.closest('[az-view]'));
    return roots.length === 1 ? roots[0] : null;
}

/**
 * Whether a `navigate`/`patch` command to `url` is one to answer with a swap.
 * @param {string} url
 */
export function canSwap(url) {
    const u = pageUrl(url);
    // `loadPage` refuses any other scheme: a `blob:` URL has this page's origin.
    if (!/^https?:$/.test(u.protocol)) return false;
    if (_shell === undefined || lostEntry()) return false;
    return u.origin === location.origin && !isFragmentOfPage(u);
}

/**
 * Run a `navigate`/`patch` command.
 * @param {string} url
 * @param {{replace?: boolean, noscroll?: boolean}} opts
 * @param {'navigate'|'patch'} _kind
 * @param {{types?: string[]}} [transition]
 */
export function navigate(url, opts, _kind, transition) {
    if (!canSwap(url)) {
        loadPage(url, opts.replace);
        return;
    }
    fetchFirst(pageUrl(url), opts.replace, {
        // As on a live page, a replace keeps the scroll position.
        noscroll: opts.noscroll || opts.replace,
        transition,
    });
}

/**
 * Fetch a page, on its way from here on.
 * @param {URL} to
 * @param {string} id
 * @param {{noscroll?: boolean, transition?: {types?: string[]}|null}} [how]
 * @returns {Coming}
 */
function fetchComing(to, id, how) {
    giveUp();
    const fetching = new AbortController();
    _coming = { ...how, id, fetching, page: fetchPage(to, fetching.signal) };
    return _coming;
}

/**
 * Fetch the page at `to`, then navigate there, or load it when it cannot be swapped
 * in: the page on screen and its entry are untouched until then, but for a page that
 * takes longer than `PATIENCE`.
 * @param {URL} to
 * @param {boolean|undefined} replace
 * @param {{noscroll?: boolean, transition?: {types?: string[]}|null}} how
 */
function fetchFirst(to, replace, how) {
    const coming = fetchComing(to, withoutHash(to), how);
    let started = false;
    const start = () => {
        started = true;
        const { committed, finished } = navigation().navigate(to.href, {
            history: replace ? 'replace' : 'auto',
            info: { az: coming },
        });
        // Both reject when a newer navigation takes over.
        committed.catch(() => {});
        finished.catch(() => {});
    };
    const timer = setTimeout(start, PATIENCE);
    coming.fetching.signal.addEventListener('abort', () => clearTimeout(timer));
    coming.page.then((doc) => {
        if (started || _coming !== coming) return;
        clearTimeout(timer);
        if (doc && fits(doc)) {
            // The transition starts first and the navigation inside it: one waiting for
            // the transition to capture the page would show the tab loading.
            const go = () => {
                if (_coming !== coming) return;
                coming.doc = doc;
                coming.transition = null;
                start();
            };
            if (coming.transition) runTransition(coming.transition, go);
            else go();
        } else if (replace) location.replace(to.href);
        else location.assign(to.href);
    });
}

/** Give up the page on its way: a newer navigation takes over. */
function giveUp() {
    _coming?.fetching.abort();
    _coming = null;
}

/**
 * Answer the navigations that are ours with a swap: an `az-navigate`/`az-patch`
 * link, a command, Back or Forward to a page a swap showed, and a fragment of the
 * page being fetched, which the browser would look for in the one on screen.
 * @param {any} e
 */
function onNavigate(e) {
    if (e.defaultPrevented || lostEntry()) return;
    if (e.downloadRequest !== null || !PAGE_URL.test(e.destination.url)) {
        // The browser ended the navigation under way for it, though it takes the user
        // nowhere: the page on its way still comes.
        _outlived = true;
        return;
    }
    _answer = null;
    const { key, sameDocument, url } = e.destination;
    const traverse = e.navigationType === 'traverse';
    const command = e.info?.az;
    // An entry app code writes, which a scroll may do at any time: it takes the user
    // nowhere. The browser ends the navigation under way for it all the same, so one
    // whose page is still on its way goes on under this one.
    const written = sameDocument && !traverse && !e.hashChange;
    if (!written && !command) giveUp();
    if (!e.canIntercept || e.formData) return;
    const to = new URL(url);
    const link = e.sourceElement?.closest('a:is([az-navigate],[az-patch])');
    if (link && !sameDocument) {
        e.preventDefault();
        fetchFirst(to, false, {
            noscroll: link.hasAttribute('az-noscroll'),
            transition: parseTransitionAttr(link),
        });
        return;
    }
    const id = (traverse && _pageOf.get(key)?.[0]) || withoutHash(to);
    const ours = traverse ? id !== _shown : _ahead && !(written && !_coming);
    if (!command && !(sameDocument && ours)) return;
    if (written && !_coming?.event) {
        // The page on its way gets an entry of its own: this one is still of the page
        // it was made for.
        _answer = { id: _pageOf.get(navigation().currentEntry.key)?.[0] ?? id };
        return;
    }
    /** @type {Coming} */
    const coming =
        command ?? (written ? _coming : fetchComing(to, sameFile(id, url) ? id : withoutHash(to)));
    coming.event ??= e;
    _answer = coming;
    // Ended with no navigation in its place: the browser's Stop, or an app listener.
    e.signal.addEventListener('abort', () =>
        setTimeout(() => {
            if (_coming === coming && _signal === e.signal && !_outlived) giveUp();
        }),
    );
    _signal = e.signal;
    _outlived = false;
    // Firefox starts for the scroll of a Back now, before its page is here: a slide would
    // still be on its way there when it is.
    if (traverse) scrollAtOnce(() => {});
    e.intercept({
        // A write has no scroll position of its own, where Back has one to restore.
        scroll: coming.noscroll || written ? 'manual' : 'after-transition',
        handler: async () => {
            // Nothing to await with the page at hand: a transition around this
            // captures the new page as soon as its callback returns.
            const doc = coming.doc ?? (await coming.page);
            // Neither when the browser stops it, nor when the page is left.
            const over = () =>
                _coming !== coming || (e.signal.aborted && !(_outlived && _signal === e.signal));
            if (over()) return;
            if (!doc || !fits(doc)) {
                leaveFor(to, doc);
                return;
            }
            const put = () => {
                if (over()) return;
                swap(doc, coming.id);
                if (coming.noscroll) return;
                scrollAtOnce(() => coming.event.scroll());
                // Firefox goes to a fragment only once in a document.
                if (!traverse) scrollToFragment(coming.event.destination.url);
            };
            const { transition } = coming;
            if (!transition) put();
            else
                await new Promise((done) =>
                    runTransition(transition, () => {
                        put();
                        done(undefined);
                    }),
                );
        },
    });
}

/** An entry was made or gone to: of the page it was answered with, or the one here. */
function onEntryChange() {
    _ahead = _answer !== null;
    const { key, url } = navigation().currentEntry;
    const page = /** @type {[string, string]} */ ([_answer?.id ?? _shown, bare(url)]);
    // A scroll-spy writes the same entry over and over.
    if (String(_pageOf.get(key)) === String(page)) return;
    _pageOf.set(key, page);
    keepPages();
}

/** The entries this document made, or has after a reload. @returns {any[]} */
const ownEntries = () =>
    navigation()
        .entries()
        .filter((/** @type {any} */ e) => e.sameDocument);

/** What was kept of `_pageOf`, by this document or another of the tab. */
function keptPages() {
    try {
        return /** @type {typeof _pageOf} */ (
            new Map(JSON.parse(sessionStorage.getItem(PAGES_KEY) ?? '[]'))
        );
    } catch {
        /* no storage, or not ours */
        return new Map();
    }
}

/**
 * Keep `_pageOf` for a reload. Of this document's entries only: an iframe of the site
 * keeps its own beside them, as does a document that came after this one.
 */
function keepPages() {
    const pages = keptPages();
    for (const { key } of ownEntries()) {
        const page = _pageOf.get(key);
        pages.delete(key);
        if (page) pages.set(key, page);
    }
    try {
        // Not left as it was when the write is refused (a full storage): it would name
        // the wrong page for an entry another took since.
        sessionStorage.removeItem(PAGES_KEY);
        sessionStorage.setItem(PAGES_KEY, JSON.stringify([...pages].slice(-PAGES_MAX)));
    } catch {
        /* no storage: after a reload, an entry is of the page its URL names */
    }
}

/**
 * Take up the history as this page finds it. After a reload the document has the entries
 * of the one before it, and app code may have pushed some before `start()`.
 */
function recallPages() {
    const { currentEntry } = navigation();
    const entries = ownEntries();
    if (!_loadedFrom) {
        // Not `location`, which app code may have written since.
        const [load] = performance.getEntriesByType?.('navigation') ?? [];
        _loadedFrom = bare(load?.name ?? location.href);
        const kept = keptPages();
        for (const { key, url } of entries) {
            const page = kept.get(key);
            if (page?.[1] === bare(url)) _pageOf.set(key, page);
        }
        // The entry loaded is this one, or the last one before what app code pushed since.
        // What it was of holds only when the host answers both with one file.
        _shown =
            [currentEntry, ...entries.reverse()]
                .map(({ key }) => kept.get(key))
                .find((page) => page?.[1] === _loadedFrom && sameFile(page[0], _loadedFrom))?.[0] ??
            _loadedFrom;
    }
    if (!_ahead) _pageOf.set(currentEntry.key, [_shown, bare(currentEntry.url)]);
    for (const { key, url } of entries)
        if (sameFile(url, _shown) && !sameFile(_pageOf.get(key)?.[0], url))
            _pageOf.set(key, [_shown, bare(url)]);
    keepPages();
}

/**
 * Load `to` in the entry the browser already made for it. The entry first takes back
 * the URL of the page on screen, so the load is one even to a fragment, and gets a
 * document of its own. A reload would not give it one: Back from there would only
 * change the URL, on a page that may have no client to answer it (a 404).
 *
 * But only a reload keeps the entry's `history.state`, so one that has any is reloaded
 * when `doc`, its page, has a client.
 * @param {URL} to
 * @param {Document|null} [doc]
 */
function leaveFor(to, doc) {
    _coming = null;
    if (history.state !== null && doc && shellOf(doc)) {
        location.reload();
        return;
    }
    history.replaceState(history.state, '', _shown);
    location.replace(to.href);
}

/**
 * A page kept for Back returns as it was left. When it was left for a third page with
 * the address already ahead, that is under the address of the page that never came.
 * @param {PageTransitionEvent} e
 */
function onPageShow(e) {
    if (!e.persisted || lostEntry()) return;
    const page = _pageOf.get(navigation().currentEntry.key)?.[0] || withoutHash(location);
    if (page !== _shown) leaveFor(new URL(location.href));
}

/** The headers that decide what a page may do. @param {Response} r */
const policyOf = (r) =>
    ['content-security-policy', 'permissions-policy']
        .map((name) => r.headers.get(name) ?? '')
        .join('\n');

/**
 * The policy of this document, which cannot read its own headers. They are asked for
 * once, of the HTTP cache at any age: what it holds is the answer the document was
 * loaded from, where the host may have another by now. A HEAD request would go to the
 * host each time, and some hosts answer one with other headers.
 */
function ownPolicy() {
    _policy ??= fetch(_loadedFrom, { cache: 'force-cache' })
        .then(async (r) => {
            // A head that ended early left in the body what no swap takes out.
            const told = r.status === 200 && !r.redirected && !headEndsEarly(await r.text());
            return told ? policyOf(r) : null;
        })
        .catch(() => null);
    return _policy;
}

/** @param {string} html */
const parse = (html) => new DOMParser().parseFromString(html, 'text/html');

/**
 * Whether an element of the head (an <img>, one in a <noscript> too for a parser with
 * scripting off) ends it for the parser: what follows, a style or a script, is then in
 * the body, where a swap leaves it behind and a layout may have some of its own. Cut
 * where `data-shell` starts to cover the document, so what comes after is the same.
 * @param {string} html
 */
function headEndsEarly(html) {
    const end = html.search(/<\/head/i);
    return end >= 0 && parse(html.slice(0, end)).body.hasChildNodes();
}

/**
 * The page at `url`, or null when there is none of that URL.
 * @param {URL} url
 * @param {AbortSignal} signal
 * @returns {Promise<Document|null>}
 */
async function fetchPage(url, signal) {
    try {
        const own = ownPolicy();
        const r = await fetch(url, { signal });
        const type = r.headers.get('content-type') || '';
        if (r.status !== 200 || r.redirected || !/^text\/html\b/i.test(type)) return null;
        const html = await r.text();
        const doc = parse(html);
        // Parsed with scripting off, which makes elements of what a page with scripts
        // holds as text.
        for (const el of doc.querySelectorAll('noscript')) el.replaceChildren();
        // Nor is one that cannot be told the same as any.
        if (policyOf(r) !== (await own) || headEndsEarly(html)) _needLoad.add(doc);
        return doc;
    } catch {
        return null;
    }
}

/**
 * Whether putting `doc`'s view in the place of the one on screen shows what loading
 * the page would.
 * @param {Document} doc
 */
function fits(doc) {
    const view = rootOf(doc);
    return (
        shellOf(doc) === _shell &&
        headOf(doc) === _head &&
        !_needLoad.has(doc) &&
        view !== null &&
        !view.querySelector(NEEDS_LOAD) &&
        // A popped-out root is not in this document to swap.
        document.contains(_view)
    );
}

/**
 * Put `doc`'s view in the place of the one on screen, as an `OP_REPLACE` does.
 * @param {Document} doc
 * @param {string} id
 */
function swap(doc, id) {
    const old = /** @type {Element} */ (_view);
    const view = /** @type {Element} */ (rootOf(doc));
    noteAzAttrs(embeddedAttrs(doc));
    destroyHooks(old);
    old.replaceWith(view);
    retireStaleCopies();
    host.newPage();
    _view = view;
    _shown = id;
    _ahead = false;
    _answer = null;
    for (const el of document.head.querySelectorAll(PAGE_HEAD)) el.remove();
    document.head.append(...doc.head.querySelectorAll(PAGE_HEAD));
    mountHooks(view);
    reconcilePipWindows(true);
    applyChoosers(view);
}

/**
 * With its entry lost, a Back to another page changes the address alone: nothing asks for
 * the page. A URL app code gave this one, or that nothing recorded, is this page's.
 */
function onPopState() {
    if (!lostEntry()) return;
    const here = withoutHash(location);
    const pages = Array.from(keptPages().values())
        .filter(([, url]) => url === here)
        .map(([page]) => page);
    if (pages.length > 0 && !pages.includes(_shown)) location.reload();
}

/**
 * Answer navigations until `signal` aborts, on a page `arizona_static` marked as
 * one of a site.
 * @param {AbortSignal} signal
 */
export function bindNavigation(signal) {
    whenParsed(() => {
        // Nor in a sandboxed frame, whose document has no entries.
        if (!navigation()?.currentEntry) return;
        _shell = shellOf(document);
        if (_shell === undefined) return;
        _head = headOf(document);
        _view = rootOf(document);
        recallPages();
        navigation().addEventListener('navigate', onNavigate, { signal });
        navigation().addEventListener('currententrychange', onEntryChange, { signal });
        // Else a page kept for Back would come back to a click made before it left.
        window.addEventListener('pagehide', giveUp, { signal });
        window.addEventListener('pageshow', onPageShow, { signal });
        window.addEventListener('popstate', onPopState, { signal });
        signal.addEventListener('abort', () => {
            _shell = undefined;
        });
    }, signal);
}
