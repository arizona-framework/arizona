/**
 * What the runtime shared by every way of serving a page (event delegation,
 * the command interpreter, hooks) asks of whatever serves it: whether a live
 * socket is open, how an event reaches the server, how a navigation happens.
 *
 * The shared modules call only through `host` and never import the connection,
 * which is what keeps them usable without one. `arizona-connection.js` installs
 * the live implementations when it is loaded.
 *
 * @typedef {object} Host
 * @property {() => boolean} ready whether delegated commands run now: on a live
 *   page while its socket is open, on a page with no server always
 * @property {() => number} epoch the page epoch a deferred event or a fetch captures:
 *   it moves only when a new page goes on screen
 * @property {() => boolean} swapping whether a navigate's reply is owed, so whether
 *   the page on screen is about to be replaced is not known yet
 * @property {(name: string, frame: Array<*>, opts?: {epoch?: number,
 *   transition?: {types?: string[], kind: 'any'|'replace'}|null,
 *   ctls?: Array<[Element, string|boolean]>|null,
 *   onReply?: (() => void)|null}) => boolean} sendEvent send the view event `frame`
 *   (`[target, event, payload]`) raised in `epoch` (default: the current one), under
 *   the view transition that waits for its reply, if any, carrying the state of the
 *   server-owned controls `ctls` as it was raised; `onReply` runs once its reply lands
 *   or no longer can. Returns whether a reply will come: when not, `onReply` is never
 *   run
 * @property {(el: Element, event: Event|null) => Array<[Element, string|boolean]>|null} carry
 *   the server-owned controls an event raised on `el` sends the state of, with that state
 * @property {(ctls: Array<[Element, string|boolean]>) => void} release a raised event
 *   carrying `ctls` will not be sent (a later raise replaced it)
 * @property {(transition: {types?: string[], kind: 'any'|'replace'}|null,
 *   ctls: Array<[Element, string|boolean]>|null) => void} unsent a raised event will
 *   never be sent (a repeat `on_repeat: 'drop'` refused): let go of the controls it
 *   carries, and give the pending view transition back to the one its transition
 *   displaced, or, with none displaced, leave its own armed for a command beside it
 * @property {(el: Element, name: string, val: string|null) => boolean|'defer'} holds
 *   whether a server write of `name` to `el` (a control, or an option of one) must leave
 *   its live state alone, or (`'defer'`) not happen yet
 * @property {(e: Event) => void} ctlEvent a focusout, input or IME composition event
 * @property {(url: string) => boolean} awaitsReply whether a navigate/patch to `url`
 *   is answered by a frame, so a view transition can wait for it
 * @property {(t: {types?: string[], kind: 'any'|'replace'}) => void} armTransition arm a view
 *   transition for the reply a command just sent awaits
 * @property {(nav?: boolean) => (fn: () => void) => void} keepOrigin keep the origin of
 *   the command running now (a server frame's or the user's) for work it runs later;
 *   with `nav` (a transition), also the navigation reply it answers
 * @property {(url: string, opts: Object<string, *>, kind: 'navigate'|'patch',
 *   transition?: {types?: string[], kind: 'any'|'replace'}) => void} navigate
 *   a navigate or patch effect, under the view transition running it, if any
 * @property {(url: string, replace?: boolean) => void} leavePage load `url` as a real page
 * @property {() => void} reload a `reload` command
 * @property {() => void} newPage a new page is on screen (a non-resync `OP_REPLACE`), the
 *   old page's hooks gone and its own not yet mounted: move the epoch
 * @property {(win: Window, signal: AbortSignal) => void} [watchInput] watch a Picture-in-
 *   Picture window for a person's input, until `signal` aborts
 */

/** @type {Host} */
export const host = /** @type {Host} */ ({});

/**
 * Install the implementations `host` calls.
 * @param {Host} impl
 */
export function setHost(impl) {
    Object.assign(host, impl);
}
