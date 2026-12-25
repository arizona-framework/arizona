// --------------------------------------------------------------------------
// Scroll on SPA navigation
// --------------------------------------------------------------------------
// Semantics:
//   push (az-navigate click, arizona_js:navigate/1,2 without replace)
//     -> save outgoing scroll to history entry; scroll to top (or #hash)
//        after OP_REPLACE. Opt out with az-noscroll / {noscroll: true}.
//   replace (arizona_js:navigate with #{replace => true})
//     -> in-place URL swap; do NOT save outgoing scroll; do NOT reset.
//   popstate (back)
//     -> restore the saved scroll stored on the destination entry.
//   popstate (forward, after back)
//     -> destination entry has no saved scroll (we only save on push),
//        so falls through to #hash-or-top. Restoring forward-nav scroll
//        is a deliberate non-goal for this release; adding it later
//        should use a state-ID-keyed Map + sessionStorage, not
//        replaceState-on-scroll.
//   full-document load of an existing entry (reload, Back without bfcache)
//     -> 'manual' disables the browser's restore here too, so the unload
//        stamps the scroll onto the entry it leaves and `connect` restores it.

/**
 * Pending scroll intent set when az-navigate/az-patch/popstate is handled. A
 * navigate applies it after its OP_REPLACE; a patch (`patch: true`) applies it
 * on its own reply, the frame carrying the patch's reply ref (`ref`), when that
 * reply carries a diff, and is dropped by that reply either way (see the worker
 * message handler), so a no-op patch can't leave it armed for an unrelated diff.
 * @type {{kind: 'push'|'pop', hash: string, saved?: {x:number,y:number}|null, patch?: boolean, ref?: number}|null}
 */
export let _pendingScroll = null;

/**
 * Arm (or, with `null`, drop) the pending scroll intent.
 * @param {typeof _pendingScroll} intent
 */
export function setPendingScroll(intent) {
    _pendingScroll = intent;
}

/**
 * Apply a scroll intent. pop+saved restores prior position; otherwise scroll
 * to #hash target if present, else to top. On a page that just came it is
 * `instant`, as a load's is; within a page it follows the stylesheet (`auto`).
 * @param {{kind: 'push'|'pop', hash: string, saved?: {x:number,y:number}|null}} p
 * @param {ScrollBehavior} [behavior]
 */
export function applyScroll(p, behavior = 'auto') {
    if (p.kind === 'pop' && p.saved) {
        window.scrollTo({ left: p.saved.x, top: p.saved.y, behavior });
        return;
    }
    if (p.hash) {
        const el = document.getElementById(p.hash);
        if (el) {
            el.scrollIntoView({ behavior });
            return;
        }
    }
    window.scrollTo({ left: 0, top: 0, behavior });
}
