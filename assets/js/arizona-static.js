/**
 * @module arizona/static
 *
 * Arizona's client for a page with no server: a page `arizona_static` generated,
 * served as plain files. `start()` binds the same event delegation `connect()`
 * binds, so every command that runs in the browser works -- `?local` updates
 * (`arizona_js:set/2,3`, `set_all/2`), toggling, classes and attributes, dialogs,
 * view transitions, Picture-in-Picture, `copy_to_clipboard`, `focus`,
 * `dispatch_event`, `on_key`, an HTTP `fetch` -- and `az-hook`s mount. There is no
 * Worker and no WebSocket: a `push_event` has nobody to reach, so it warns and is
 * dropped, and a `navigate`/`patch` fetches the page's file and swaps its view in,
 * or loads the page (`arizona-static-nav.js`).
 *
 * Which `az-*` attributes are events is never guessed from the markup (a data
 * value such as `az-select="[1,2,3]"` would otherwise run as a command):
 * `arizona_static` embeds the proven names in the page, as the socket's connect
 * frame carries them on a live one.
 */

import { applyChoosers } from './arizona-attrs.js';
import { flushKeepAlive } from './arizona-commands.js';
import { closeAllPip } from './arizona-docs.js';
import {
    bindDocumentEvents,
    noteAzAttrs,
    noteEmbeddedAttrs,
    unbindDocuments,
} from './arizona-events.js';
import { destroyAllHooks, mountHooks } from './arizona-hooks.js';
import { setHost } from './arizona-host.js';
import { bindNavigation, canSwap, navigate } from './arizona-static-nav.js';
import { loadPage, warnOnce } from './arizona-util.js';

export { executeJS } from './arizona-commands.js';
export { exitPip, requestPip } from './arizona-docs.js';
export { mountHooksPublic as mountHooks } from './arizona-events.js';
export { hooks } from './arizona-hooks.js';
export { get, set, setAll } from './arizona-locals.js';

let _epoch = 0;

setHost({
    // Nothing to wait for: commands run whenever an event fires.
    ready: () => true,
    epoch: () => _epoch,
    // Until the next page's file is here, the one on screen stays.
    swapping: () => false,
    // Never sent, so no reply comes.
    sendEvent: (name) => {
        warnOnce(`[arizona] push_event "${name}" dropped: this page has no server`, name);
        return false;
    },
    // A swap runs under the transition its command is given; a load runs inside it.
    awaitsReply: canSwap,
    armTransition: () => {},
    // No server writes a control here.
    carry: () => null,
    release: () => {},
    unsent: () => {},
    holds: () => false,
    ctlEvent: () => {},
    keepOrigin: () => (fn) => fn(),
    navigate,
    leavePage: loadPage,
    newPage: () => {
        _epoch++;
    },
});

/** @type {(() => void) | null} */
let _stop = null;

/**
 * Bind Arizona to this page: delegate its `az-*` events and mount its hooks.
 * `opts.attrs` names the page's proven `az-*` attributes; by default they are
 * read from what `arizona_static` embedded (`<script type="application/json"
 * id="arizona-attrs">`). Returns a `stop` function that unbinds everything,
 * closes popped-out windows and destroys the hooks. Calling `start` again stops
 * the previous one first.
 * @param {{attrs?: string[]}} [opts]
 * @returns {() => void}
 */
function start(opts = {}) {
    if (_stop) {
        console.warn('[arizona] start() called twice; stopping the previous start');
        _stop();
    }
    const controller = new AbortController();
    bindDocumentEvents(document, controller.signal);
    // A queued keep_alive fetch goes out as the page is left, not after a settle
    // that never runs.
    window.addEventListener('pagehide', flushKeepAlive, { signal: controller.signal });
    if (opts.attrs) noteAzAttrs(opts.attrs);
    else noteEmbeddedAttrs(controller.signal);
    // Before the hooks: one may add a style to the head, which no other page has.
    bindNavigation(controller.signal);
    mountHooks(document);
    applyChoosers(document);
    let stopped = false;
    const stop = () => {
        if (stopped) return;
        stopped = true;
        _stop = null;
        controller.abort();
        closeAllPip();
        unbindDocuments();
        destroyAllHooks();
    };
    _stop = stop;
    return stop;
}

export { start };
