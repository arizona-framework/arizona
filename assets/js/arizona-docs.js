import { pageText } from './arizona-attrs.js';
import { _eventDocs, _passiveBound, bindDocumentEvents } from './arizona-events.js';
import { destroyHooks } from './arizona-hooks.js';
import { host } from './arizona-host.js';

// --------------------------------------------------------------------------
// Multi-document support (Document Picture-in-Picture)
// --------------------------------------------------------------------------
// A view's root element normally lives in the main `document`, but `requestPip`
// can move it into a floating PiP window with its own `document`. Patches are
// applied by resolving the view root in its OWNING document, so server diffs
// keep flowing after the move. Registers the popped view's id against its PiP
// Document so `allDocs` knows which windows to search; resolution itself goes
// by DOM containment (see `findViewRoot`), not this map's keys.
/** @type {Map<string, Document>} */
export const _viewDocs = new Map();

// The PiP window and inline placeholder per popped-out view, keyed by the id of
// the view the window shows, so each op batch can bring the window in line with
// what it did (`reconcilePipWindows`). An entry is mutable: a navigate inside
// the window re-keys it, a re-render inline moves a fresh placeholder in. Entries
// live and die with `_viewDocs` (set in requestPip, removed by the window's
// pagehide handler).
/** @typedef {{id: string, win: Window, placeholder: Comment}} PipEntry */
/** @type {Map<string, PipEntry>} */
export const _pipWindows = new Map();

/**
 * Close every floating (PiP) view window and forget them; each window's pagehide
 * handler moves its view back inline first. A page's teardown.
 */
export function closeAllPip() {
    for (const d of [..._viewDocs.values()]) {
        try {
            d.defaultView?.close();
        } catch {
            /* window already gone */
        }
    }
    _viewDocs.clear();
    _pipWindows.clear();
}

/**
 * The views a PiP document holds: the `az-view` elements of its body, not
 * whatever else a hook may have put there.
 * @param {Document} doc
 * @returns {Element[]}
 */
function viewsIn(doc) {
    return Array.from(doc.body.children).filter((e) => e.hasAttribute('az-view'));
}

/**
 * The root of the view `id` in `root`: the element under that id marked `az-view`,
 * since an id can come from user input and any earlier element of the app carrying
 * it would win. An unmarked one stands only when no view has the id, as a view whose
 * root is written in a helper carries no mark. `id` is as the page holds it
 * (`pageText`). A single `getElementById` unless the first match is unmarked, and no
 * selector built from the id, so no `CSS.escape` is needed.
 * @param {Document|DocumentFragment} root
 * @param {string} id
 * @returns {Element|null}
 */
export function viewIn(root, id) {
    const el = root.getElementById(id);
    if (!el || el.hasAttribute('az-view')) return el;
    for (const v of root.querySelectorAll('[az-view]')) if (v.getAttribute('id') === id) return v;
    return el;
}

/**
 * The window whose document is `doc`, or null for the main document or a window
 * no longer registered.
 * @param {Document} doc
 * @returns {PipEntry|null}
 */
function windowOf(doc) {
    for (const e of _pipWindows.values()) if (e.win.document === doc) return e;
    return null;
}

/**
 * The windows `entry`'s placeholder sits under: each window's placeholder can lie
 * inside another window's copy (a child popped out before its parent), up to the
 * main document. Null when the chain is broken -- a placeholder gone, or lying
 * in a window no longer registered -- so the view is stale: the copy in its
 * window no longer stands for anything the page holds.
 * @param {PipEntry} entry
 * @returns {PipEntry[]|null}
 */
function homeChain(entry) {
    const chain = [];
    for (let e = entry; ; ) {
        if (!e.placeholder.isConnected || chain.length > _pipWindows.size) return null;
        const home = e.placeholder.ownerDocument;
        if (home === document) return chain;
        const up = windowOf(home);
        if (!up) return null;
        chain.push(up);
        e = up;
    }
}

/**
 * Whether the view in `entry`'s window is stale: see `homeChain`.
 * @param {PipEntry} entry
 * @returns {boolean}
 */
export function isStale(entry) {
    return homeChain(entry) === null;
}

/**
 * The view `id` a batch rendered again outside `own` (its window): in the page,
 * or in another window when an ancestor is popped out too. A view, not just an
 * element under its id: anything else stays where it was rendered. A copy in a
 * stale window is not one: it lies inside a copy the batch superseded, so two
 * re-renders in one batch hand over the newer.
 * @param {string} id
 * @param {Document} own
 * @returns {Element|null}
 */
function renderedAgain(id, own) {
    for (const doc of allDocs()) {
        if (doc === own) continue;
        const el = viewIn(doc, id);
        if (!el?.hasAttribute('az-view')) continue;
        const pip = windowOf(doc);
        if (!pip || !isStale(pip)) return el;
    }
    return null;
}

/**
 * Tear down the hooks of every stale window's copy (see `homeChain`), before an
 * op mounts its new content. Inline, a re-render destroys the old content before
 * the new mounts; a popped-out view's old content is in its window, and the op
 * that took its placeholder is the one that would have destroyed it. Staleness
 * never reverts, so the copy is gone either way -- replaced by a fresh one or
 * closed with its window once the batch ends (`reconcilePipWindows`), whose own
 * teardown then finds nothing left to run.
 */
export function retireStaleCopies() {
    if (_pipWindows.size === 0) return;
    for (const entry of _pipWindows.values()) {
        if (!isStale(entry)) continue;
        for (const e of viewsIn(entry.win.document)) destroyHooks(e);
    }
}

/**
 * Bring each popped-out (PiP) window in line with the op batch just applied:
 * - A replace in the window under a new id (a navigate of a popped-out root)
 *   re-keys it, so `exit_pip`/`request_pip` from the new page name it.
 * - A stale window (see `homeChain`) whose view the batch rendered again (a
 *   reconnect's resync, a wholesale re-render of an ancestor) gets the fresh
 *   element, found in the page or in an ancestor's window: it moves in place of
 *   the stale one and leaves a new placeholder, as a pop-out does.
 * - Otherwise the view is gone (removed, or the page navigated: a new page's
 *   views are new, whatever their ids), so the window closes; its pagehide
 *   handler discards the stale view.
 * Order does not matter: staleness follows the chain of windows up to the page,
 * so a child is judged right whether its parent's window is settled yet or not,
 * and a stale parent copy holds only the child's placeholder, never a copy of it.
 * @param {boolean} navigated -- the batch replaced the page (a navigate)
 */
export function reconcilePipWindows(navigated) {
    if (_pipWindows.size === 0) return;
    for (const entry of [..._pipWindows.values()]) {
        const doc = entry.win.document;
        if (!isStale(entry)) {
            if (viewIn(doc, entry.id)?.hasAttribute('az-view')) continue;
            const id = viewsIn(doc)[0]?.getAttribute('id');
            if (!id) continue;
            _viewDocs.delete(entry.id);
            _pipWindows.delete(entry.id);
            entry.id = id;
            _viewDocs.set(id, doc);
            _pipWindows.set(id, entry);
            continue;
        }
        const fresh = navigated ? null : renderedAgain(entry.id, doc);
        if (fresh) {
            for (const e of viewsIn(doc)) {
                destroyHooks(e);
                e.remove();
            }
            entry.placeholder = fresh.ownerDocument.createComment(`az-pip:${entry.id}`);
            fresh.before(entry.placeholder);
            doc.body.append(fresh);
            continue;
        }
        closeStale(entry);
    }
}

/**
 * Close a stale window and forget it now: its pagehide may come after `close()`
 * returns, and until then a later batch must neither hand it a view nor count
 * it as a home for the placeholders in it.
 * @param {PipEntry} entry
 */
function closeStale(entry) {
    forget(entry);
    try {
        entry.win.close();
    } catch {
        /* window already gone */
    }
}

/**
 * Unregister `entry`, unless a newer window took its id since.
 * @param {PipEntry} entry
 */
function forget(entry) {
    if (_pipWindows.get(entry.id) !== entry) return;
    _pipWindows.delete(entry.id);
    _viewDocs.delete(entry.id);
}

/**
 * Every document currently hosting Arizona views: the main document plus any
 * popped-out PiP documents. Used by document-wide local-slot ops.
 * @returns {Set<Document>}
 */
export function allDocs() {
    const docs = new Set([document]);
    for (const d of _viewDocs.values()) docs.add(d);
    return docs;
}

/**
 * Find a view's root element by id, searching the main document first and then
 * any popped-out PiP windows, returning whichever one actually owns it.
 * Resolving by DOM containment -- rather than a flat viewId -> Document map --
 * is what routes a NESTED stateful child correctly: `requestPip` registers only
 * the popped root's id, but a stateful child inside the moved subtree emits ops
 * under its own view id and gets physically moved into the PiP document with the
 * subtree. Containment finds it there with no per-child bookkeeping (and the
 * same for children inserted after pop-out). The PiP scan is skipped entirely
 * when no window is open, so the common (main-document) path stays a single
 * allocation-free `getElementById` -- this runs per diff op. An unmarked element
 * (see `viewIn`) in the page gives way to a view a window holds. The id may be the
 * server's raw one: the page holds a NUL as U+FFFD. Returns null when no hosting
 * document holds the element.
 * @param {string} viewId
 * @returns {Element|null}
 */
export function findViewRoot(viewId) {
    const id = pageText(viewId);
    const el = viewIn(document, id);
    if (_viewDocs.size === 0 || el?.hasAttribute('az-view')) return el;
    // Between a re-render that takes a popped-out view's placeholder and the
    // batch's end (`reconcilePipWindows`), its window still holds the stale copy,
    // with every view inside it, while the fresh one sits in another window: a
    // stale window is searched last.
    let found = el;
    for (const doc of _viewDocs.values()) {
        const e = viewIn(doc, id);
        if (!e || (el && !e.hasAttribute('az-view'))) continue;
        const pip = windowOf(doc);
        if (!pip || !isStale(pip)) return e;
        found = e;
    }
    return found;
}

/**
 * Copy <style> and <link rel="stylesheet"> from `src` into `dst`'s <head> so a
 * Picture-in-Picture document (which starts empty) renders with the page styles.
 * @param {Document} src
 * @param {Document} dst
 */
function copyStyles(src, dst) {
    for (const sheet of src.styleSheets) {
        try {
            const css = Array.from(sheet.cssRules, (r) => r.cssText).join('');
            const style = dst.createElement('style');
            style.textContent = css;
            dst.head.appendChild(style);
        } catch {
            // Cross-origin sheet: rules aren't readable -- re-link it by href.
            const href = /** @type {any} */ (sheet).href;
            if (!href) continue;
            const link = dst.createElement('link');
            link.rel = 'stylesheet';
            link.href = href;
            dst.head.appendChild(link);
        }
    }
}

/**
 * Move a view's root element into a floating Document Picture-in-Picture window,
 * keeping it live: server diffs keep patching it (resolved in the PiP document)
 * and az-* / form / drag events fired inside it are delegated there too. Page
 * styles are copied in. Must be called from a user gesture. Resolves to the PiP
 * `Window`, or `null` if the browser lacks Document PiP, the view isn't found,
 * or it's already popped out.
 * @param {string} viewId
 * @param {{width?: number, height?: number, onClose?: () => void}} [opts]
 * @returns {Promise<Window|null>}
 */
export async function requestPip(viewId, opts = {}) {
    const pipApi = /** @type {any} */ (window).documentPictureInPicture;
    if (!pipApi) return null;
    viewId = pageText(viewId);
    if (_viewDocs.has(viewId)) return null;
    const view = viewIn(document, viewId);
    if (!view) return null;

    // Open the floating window FIRST. requestWindow rejects without a user
    // gesture (a server-pushed request_pip has none); await before touching the
    // DOM so a rejection leaves no orphaned placeholder behind.
    // Forward the caller's options straight to the browser (no framework defaults);
    // requestWindow ignores dictionary members it doesn't know (e.g. onClose).
    const pip = await pipApi.requestWindow(opts);

    // Remember where the view sat so it can be restored in place on close.
    const placeholder = document.createComment(`az-pip:${viewId}`);
    view.before(placeholder);

    copyStyles(document, pip.document);
    pip.document.body.append(view);
    _viewDocs.set(viewId, pip.document);
    /** @type {PipEntry} */
    const entry = { id: viewId, win: pip, placeholder };
    _pipWindows.set(viewId, entry);

    // Delegate events fired inside the floating window; torn down on close.
    const controller = new AbortController();
    bindDocumentEvents(pip.document, controller.signal, () => controller.abort());
    // A person acting in the floating window is a person acting on the page.
    host.watchInput?.(pip, controller.signal);

    pip.addEventListener(
        'pagehide',
        () => {
            controller.abort();
            forget(entry);
            _eventDocs.delete(pip.document);
            _passiveBound.delete(pip.document);
            // The views the window holds now, not the element moved out: a replace
            // there swaps it for a fresh one, under a new id when it navigates a
            // popped-out root to another page.
            const current = viewsIn(pip.document);
            // Not just isConnected: a replaced (navigate) outgoing subtree is
            // detached wholesale, and a placeholder can sit in another window's
            // stale copy, still connected there (see `homeChain`).
            if (!isStale(entry)) {
                entry.placeholder.replaceWith(...current);
            } else {
                // The view's inline home was destroyed while it was popped out
                // (a navigate swapped the page, a removal took it): the page has
                // its own content there now, so discard the stale element --
                // appending it to the body would resurrect dead server state.
                // Tear its hooks down like any removed subtree.
                for (const e of current) {
                    destroyHooks(e);
                    e.remove();
                }
            }
            if (opts.onClose) opts.onClose();
        },
        { once: true },
    );

    return pip;
}

/**
 * Close a view's floating window (if open); its pagehide handler moves the view
 * back inline. No-op when the view isn't popped out.
 * @param {string} viewId
 */
export function exitPip(viewId) {
    const doc = _viewDocs.get(pageText(viewId));
    doc?.defaultView?.close();
}
