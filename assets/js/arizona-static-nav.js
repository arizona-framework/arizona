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

/** Head elements that go with the page and belong nowhere else. */
const HEAD_ONLY =
    'title:not(svg *),meta[name],meta[property],' +
    'link:is([rel=canonical],[rel=alternate],[rel=prev],[rel=next])';

/** The head elements that go with the page: a swap puts the new page's in. */
const PAGE_HEAD = `${HEAD_ONLY},meta[itemprop],script[type$=json]`;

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

/** The URL this document was loaded from: a swap changes the address, not its policy. */
let _loadedFrom = '';

/** The policy this document runs under, once asked for: null when it cannot be told. */
let _policy = /** @type {Promise<string|null>|null} */ (null);

/** The fetched pages that came with another policy. @type {WeakSet<Document>} */
const _otherPolicy = new WeakSet();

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

/** The page the entry of the navigation starting now is of, when not the one on screen. */
let _answer = /** @type {{id: string}|null} */ (null);

/** The page each entry shows, by its key: app code may push any URL for one. */
const _pageOf = /** @type {Map<string, string>} */ (new Map());

/** @returns {any} */
const navigation = () => /** @type {any} */ (window).navigation;

/** @param {URL|Location} u */
const withoutHash = (u) => u.origin + u.pathname + u.search;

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
    if (e.defaultPrevented || e.downloadRequest !== null) return;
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
    const id = (traverse && _pageOf.get(key)) || withoutHash(to);
    const ours = traverse ? id !== _shown : _ahead && !(written && !_coming);
    if (!command && !(sameDocument && ours)) return;
    if (written && !_coming?.event) {
        // The page on its way gets an entry of its own: this one is still of the page
        // it was made for.
        _answer = { id: _pageOf.get(navigation().currentEntry.key) ?? id };
        return;
    }
    /** @type {Coming} */
    const coming = command ?? (written ? _coming : fetchComing(to, id));
    coming.event ??= e;
    _answer = coming;
    // Ended with no navigation in its place: the browser's Stop, or an app listener.
    e.signal.addEventListener('abort', () =>
        setTimeout(() => {
            if (_coming === coming && _signal === e.signal) giveUp();
        }),
    );
    _signal = e.signal;
    e.intercept({
        // A write has no scroll position of its own, where Back has one to restore.
        scroll: coming.noscroll || written ? 'manual' : 'after-transition',
        handler: async () => {
            // Nothing to await with the page at hand: a transition around this
            // captures the new page as soon as its callback returns.
            const doc = coming.doc ?? (await coming.page);
            // Neither when the browser stops it, nor when the page is left.
            const over = () => e.signal.aborted || _coming !== coming;
            if (over()) return;
            if (!doc || !fits(doc)) {
                leaveFor(to, doc);
                return;
            }
            const put = () => {
                if (over()) return;
                swap(doc, coming.id);
                if (!coming.noscroll) coming.event.scroll();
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
    _pageOf.set(navigation().currentEntry.key, _answer?.id ?? _shown);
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
    const page = _pageOf.get(navigation().currentEntry.key) || withoutHash(location);
    if (e.persisted && page !== _shown) leaveFor(new URL(location.href));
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
    _policy ??= fetch(_loadedFrom, { cache: 'force-cache' }).then(
        (r) => {
            r.body?.cancel();
            return r.status === 200 && !r.redirected ? policyOf(r) : null;
        },
        () => null,
    );
    return _policy;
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
        const doc = new DOMParser().parseFromString(await r.text(), 'text/html');
        // Parsed with scripting off, which makes elements of what a page with scripts
        // holds as text.
        for (const el of doc.querySelectorAll('noscript')) el.replaceChildren();
        // Nor is one that cannot be told the same as any.
        if (policyOf(r) !== (await own)) _otherPolicy.add(doc);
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
        !_otherPolicy.has(doc) &&
        // An <img> in a head's <noscript> (a tracking pixel) ends the head for a parser
        // with scripting off: a swap would lose what follows it.
        !doc.body.querySelector(HEAD_ONLY) &&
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
        _view = rootOf(document);
        _shown = withoutHash(location);
        _loadedFrom ||= _shown;
        navigation().addEventListener('navigate', onNavigate, { signal });
        navigation().addEventListener('currententrychange', onEntryChange, { signal });
        // Else a page kept for Back would come back to a click made before it left.
        window.addEventListener('pagehide', giveUp, { signal });
        window.addEventListener('pageshow', onPageShow, { signal });
        signal.addEventListener('abort', () => {
            _shell = undefined;
        });
    }, signal);
}
