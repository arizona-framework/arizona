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
const PAGE_HEAD = 'meta[name],meta[property],link[rel=canonical],script[type$=json]';

/** The head elements a swap leaves alone, so both pages must hold the same. */
const SHARED_HEAD = 'script:not([type$=json]),style,link[rel~=stylesheet],base,meta[http-equiv]';

/** What only the browser's own parser runs or attaches. */
const NEEDS_LOAD = 'script:not([type$=json]),template[shadowrootmode]';

/**
 * How long, in ms, a page may take before the navigation starts without it, so the
 * browser shows the new address and the tab as loading: past this a click that shows
 * nothing feels ignored.
 */
const PATIENCE = 200;

/** What `arizona_static` rendered around the view, hashed: none while not bound. */
let _shell = /** @type {string|undefined} */ (undefined);
let _head = '';

/** The page on screen, without its fragment. */
let _shown = '';

/** Whether the address names a page still being fetched, `_shown` being on screen. */
let _ahead = false;

/**
 * Aborts the fetch of the page a navigation not started yet waits for.
 * @type {AbortController|null}
 */
let _waiting = null;

/**
 * The page an entry shows, for an entry made while it was on screen: a fragment of
 * it, or one app code pushed, whose URL may name anything.
 * @type {Map<string, string>}
 */
const _pageOf = new Map();

/** @returns {any} */
const navigation = () => /** @type {any} */ (window).navigation;

/** @param {URL|Location} u */
const withoutHash = (u) => u.origin + u.pathname + u.search;

/** @param {Document} doc */
const shellOf = (doc) => embedOf(doc)?.dataset.shell;

/** @param {Document} doc */
const headOf = (doc) =>
    Array.from(doc.head.querySelectorAll(SHARED_HEAD), (el) => el.outerHTML).join('');

/**
 * Whether a `navigate`/`patch` command to `url` is one to answer with a swap.
 * @param {string} url
 */
export function canSwap(url) {
    const u = pageUrl(url);
    return _shell !== undefined && u.origin === location.origin && !isFragmentOfPage(u);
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
    // As on a live page, a replace keeps the scroll position.
    const how = { replace: opts.replace, noscroll: opts.noscroll || opts.replace, transition };
    fetchFirst(pageUrl(url), how);
}

/**
 * How to show a page: `page`, when it was fetched first, is its answer, and `doc` the
 * page itself when it came before the navigation started.
 * @typedef {{replace?: boolean, noscroll?: boolean, transition?: {types?: string[]}|null,
 *   page?: Promise<Document|null>, doc?: Document, fetching?: AbortController}} How
 */

/**
 * Start a navigation `onNavigate` answers.
 * @param {URL} to
 * @param {How} how
 */
function begin(to, how) {
    const { committed, finished } = navigation().navigate(to.href, {
        history: how.replace ? 'replace' : 'auto',
        info: { az: how },
    });
    // Both reject when a newer navigation takes over.
    committed.catch(() => {});
    finished.catch(() => {});
}

/**
 * Fetch the page at `to`, then navigate there, or load it when it cannot be swapped
 * in: the page on screen and its entry are untouched until then, but for a page that
 * takes longer than `PATIENCE`.
 * @param {URL} to
 * @param {How} how
 */
function fetchFirst(to, how) {
    stopWaiting();
    const fetching = new AbortController();
    const page = fetchPage(to, fetching.signal);
    /** @param {How} so */
    const start = (so) => {
        _waiting = null;
        begin(to, { ...so, page, fetching });
    };
    const timer = setTimeout(() => start(how), PATIENCE);
    fetching.signal.addEventListener('abort', () => clearTimeout(timer));
    _waiting = fetching;
    page.then((doc) => {
        // Started without it, or overtaken.
        if (_waiting !== fetching) return;
        clearTimeout(timer);
        if (doc) {
            // The transition starts first and the navigation inside it: one waiting for
            // the transition to capture the page would show the tab loading.
            const go = () => {
                if (_waiting === fetching) start({ ...how, doc, transition: null });
            };
            if (how.transition) runTransition(how.transition, go);
            else go();
        } else if (how.replace) location.replace(to.href);
        else location.assign(to.href);
    });
}

/** Give up a navigation not started yet: a newer one takes over. */
function stopWaiting() {
    _waiting?.abort();
    _waiting = null;
}

/**
 * Answer the navigations that are ours with a swap: an `az-navigate`/`az-patch`
 * link, a command, Back or Forward to a page a swap showed, and a fragment of the
 * page being fetched, which the browser would look for in the one on screen.
 * @param {any} e
 */
function onNavigate(e) {
    if (e.defaultPrevented || e.downloadRequest !== null) return;
    const { key, sameDocument, url } = e.destination;
    const traverse = e.navigationType === 'traverse';
    // Not for an entry app code writes, which a scroll may do at any time.
    if (!sameDocument || traverse || e.hashChange) stopWaiting();
    if (!e.canIntercept || e.formData) return;
    const to = new URL(url);
    const page = (traverse && _pageOf.get(key)) || withoutHash(to);
    const link = e.sourceElement?.closest('a:is([az-navigate],[az-patch])');
    if (!(sameDocument ? (traverse ? page !== _shown : _ahead) : link || e.info?.az)) {
        if (sameDocument) staysOn();
        return;
    }
    /** @type {How} */
    const how = link
        ? { noscroll: link.hasAttribute('az-noscroll'), transition: parseTransitionAttr(link) }
        : (e.info?.az ?? {});
    if (link) {
        e.preventDefault();
        fetchFirst(to, how);
        return;
    }
    if (e.navigationType === 'replace') _pageOf.delete(navigation().currentEntry.key);
    const { fetching, noscroll, transition } = how;
    if (fetching) e.signal.addEventListener('abort', () => fetching.abort());
    _ahead = true;
    e.intercept({
        scroll: noscroll ? 'manual' : 'after-transition',
        handler: async () => {
            // Nothing to await with the page at hand: a transition around this
            // captures the new page as soon as its callback returns.
            const doc = how.doc ?? (await (how.page ?? fetchPage(to, e.signal)));
            if (e.signal.aborted) return;
            if (!doc) {
                leaveFor(to);
                return;
            }
            const put = () => {
                if (e.signal.aborted) return;
                swap(doc, page);
                // A hook may navigate on as it mounts.
                if (!noscroll && !e.signal.aborted) e.scroll();
            };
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

/** The entry this navigation makes or goes to shows the page on screen. */
function staysOn() {
    _ahead = false;
    navigation().addEventListener(
        'currententrychange',
        () => _pageOf.set(navigation().currentEntry.key, _shown),
        { once: true },
    );
}

/**
 * Load `to` in the entry the browser already made for it. The entry first takes back
 * the URL of the page on screen, so the load is one even to a fragment, and gets a
 * document of its own. A reload would not give it one: Back from there would only
 * change the URL, on a page that may have no client to answer it (a 404).
 * @param {URL} to
 */
function leaveFor(to) {
    _ahead = false;
    history.replaceState(null, '', _shown);
    location.replace(to.href);
}

/**
 * A page kept for Back returns as it was left. When it was left for a third page with
 * the address already ahead, that is under the address of the page that never came.
 * @param {PageTransitionEvent} e
 */
function onPageShow(e) {
    const page = _pageOf.get(navigation().currentEntry.key) || withoutHash(location);
    if (e.persisted && page !== _shown) leaveFor(new URL(location.href));
}

/**
 * The page at `url` when its view can be swapped in, else null.
 * @param {URL} url
 * @param {AbortSignal} signal
 * @returns {Promise<Document|null>}
 */
async function fetchPage(url, signal) {
    try {
        const r = await fetch(url, { signal });
        const type = r.headers.get('content-type') || '';
        if (r.status !== 200 || r.redirected || !/^text\/html\b/i.test(type)) return null;
        const doc = new DOMParser().parseFromString(await r.text(), 'text/html');
        // Parsed with scripting off, which makes elements of what a page with
        // scripts holds as text.
        for (const el of doc.querySelectorAll('noscript')) el.replaceChildren();
        const view = doc.querySelector('[az-view]');
        const same = shellOf(doc) === _shell && headOf(doc) === _head;
        // A popped-out root leaves no view in this document to swap.
        return same &&
            view &&
            !view.querySelector(NEEDS_LOAD) &&
            document.querySelector('[az-view]')
            ? doc
            : null;
    } catch {
        return null;
    }
}

/**
 * Put `doc`'s view in the place of the one on screen, as an `OP_REPLACE` does.
 * @param {Document} doc
 * @param {string} page
 */
function swap(doc, page) {
    const old = /** @type {Element} */ (document.querySelector('[az-view]'));
    const view = /** @type {Element} */ (doc.querySelector('[az-view]'));
    noteAzAttrs(embeddedAttrs(doc));
    destroyHooks(old);
    old.replaceWith(view);
    retireStaleCopies();
    host.newPage();
    _shown = page;
    _ahead = false;
    document.title = doc.title;
    for (const el of document.head.querySelectorAll(PAGE_HEAD)) el.remove();
    document.head.append(...doc.head.querySelectorAll(PAGE_HEAD));
    mountHooks(view);
    reconcilePipWindows(true);
    applyChoosers(view);
}

/**
 * Answer navigations until `signal` aborts, on a page `arizona_static` marked as
 * one of a site.
 * @param {AbortSignal} signal
 */
export function bindNavigation(signal) {
    whenParsed(() => {
        if (!navigation()) return;
        _shell = shellOf(document);
        if (_shell === undefined) return;
        _head = headOf(document);
        _shown = withoutHash(location);
        navigation().addEventListener('navigate', onNavigate, { signal });
        // Else a page kept for Back would come back to a click made before it left.
        window.addEventListener('pagehide', stopWaiting, { signal });
        window.addEventListener('pageshow', onPageShow, { signal });
        signal.addEventListener('abort', () => {
            _shell = undefined;
        });
    }, signal);
}
