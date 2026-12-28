import { applyRemAttrOp, applySetAttrOp, shownDefault } from './arizona-attrs.js';
import { allDocs, exitPip, requestPip } from './arizona-docs.js';
import { noteAzAttr } from './arizona-events.js';
import { notifyUpdated } from './arizona-hooks.js';
import { host } from './arizona-host.js';
import { set, setAll } from './arizona-locals.js';
import { runTransition } from './arizona-transitions.js';
import {
    closestForm,
    formControls,
    isForm,
    pageUrl,
    reloadPage,
    reportCaught,
    reportCaughtOnce,
    resetForm,
    warnOnce,
} from './arizona-util.js';

/**
 * Append an encoded query to a URL, before its fragment: everything after the first
 * `#` is the fragment, which fetch() never sends, so a query appended there is lost.
 * Spliced rather than rebuilt through `URL`, which would make a relative URL absolute
 * and re-serialize a query the caller already encoded.
 * @param {string} url
 * @param {string} qs
 * @returns {string}
 */
function appendQuery(url, qs) {
    const at = url.indexOf('#');
    const base = at < 0 ? url : url.slice(0, at);
    const sep = !base.includes('?') ? '?' : /[?&]$/.test(base) ? '' : '&';
    return base + sep + qs + (at < 0 ? '' : url.slice(at));
}

/**
 * A GET/HEAD `fetch` body as query parameters: one per map key, a list repeating
 * its key, a `null` left out, and a nested map (or a map inside a list) JSON-encoded
 * since a query has no nesting. Anything but a map has no keys to name parameters
 * by, so it is refused loudly rather than guessed at.
 * @param {unknown} body
 * @returns {URLSearchParams}
 */
function bodyQuery(body) {
    const params = new URLSearchParams();
    if (body === null || typeof body !== 'object' || Array.isArray(body)) {
        console.warn('[arizona] GET fetch body is not a map, not sent:', body);
        return params;
    }
    for (const [key, value] of Object.entries(body)) {
        for (const item of Array.isArray(value) ? value : [value]) {
            if (item == null) continue;
            params.append(key, typeof item === 'object' ? JSON.stringify(item) : String(item));
        }
    }
    return params;
}

/**
 * Process server-side effects. Same op codes as JS commands (arizona_js.hrl).
 * Each effect is executed through the unified executeJS interpreter.
 * @param {Array<Array<*>>} effects
 */
export function applyEffects(effects) {
    for (const eff of effects) {
        // Isolate each effect: `applyOps` already isolates per op, so this is the only
        // step that can throw out of the worker's message handler, where it would skip
        // the `restoreFormState()` queued behind it and discard the user's typed input
        // on the very reconnect meant to preserve it.
        try {
            executeJS(document.documentElement, null, eff);
        } catch (err) {
            console.error(
                '[arizona] effect %s failed; skipping',
                Array.isArray(eff?.[0]) ? eff[0][0] : eff?.[0],
            );
            reportCaught(err);
        }
    }
}

/**
 * Determine which server-side view handles this element's events.
 * Explicit az-target takes priority; otherwise walk up to the nearest az-view.
 * @param {Element} el
 * @returns {string|null}
 */
export function resolveTarget(el) {
    // The attribute: a view root that is a <form> holding a control named `id` has
    // that control as its `id` property.
    return el.getAttribute('az-target') || el.closest('[az-view]')?.getAttribute('id') || null;
}

/**
 * The submit button that initiated a submit event, or null. Passed as the
 * second arg to `new FormData(form, submitter)` so a form with multiple named
 * submit buttons reports which one fired (its name/value in the field data),
 * matching a native form POST. A non-submit event (a click) has no submitter,
 * so a plain button never drags the form's fields along -- gathering stays a
 * property of submitting the form, not of the trigger element.
 * @param {Event|null} event
 * @returns {HTMLElement|null}
 */
function submitter(event) {
    return /** @type {any} */ (event)?.submitter ?? null;
}

/**
 * The names in `form` that hold a list by their markup: a `<select multiple>`,
 * a checkbox name shared by more than one box (a group), and any field whose
 * name ends in `[]` -- the convention for a list whose rendered size can be one
 * (a data-driven group showing a single box), which markup alone cannot tell
 * apart from a single field. Only enabled ones, since FormData leaves a
 * disabled control out entirely; buttons never count (only the submitter is
 * submitted, and it is a single value).
 * @param {HTMLFormElement} form
 * @returns {Set<string>}
 */
function multiValuedNames(form) {
    /** @type {Set<string>} */
    const names = new Set();
    /** @type {Map<string, {boxes: number, enabled: boolean}>} */
    const groups = new Map();
    for (const el of formControls(form)) {
        const f = /** @type {any} */ (el);
        const name = f.name;
        if (!name) continue;
        // `:disabled` is a selector match, asked only of a field that can hold a
        // list: a form payload runs this walk on every event the form raises.
        if (name.endsWith('[]') ? isSubmittableField(el) : el.tagName === 'SELECT' && f.multiple) {
            if (!el.matches(':disabled')) names.add(name);
        } else if (el.tagName === 'INPUT' && f.type === 'checkbox') {
            const g = groups.get(name) || { boxes: 0, enabled: false };
            g.boxes += 1;
            g.enabled ||= !el.matches(':disabled');
            groups.set(name, g);
        }
    }
    for (const [name, g] of groups) if (g.boxes > 1 && g.enabled) names.add(name);
    return names;
}

/**
 * Whether `el` contributes its own value to FormData: an input other than a
 * button-like one, a select or a textarea.
 * @param {Element} el
 * @returns {boolean}
 */
function isSubmittableField(el) {
    if (el.tagName === 'SELECT' || el.tagName === 'TEXTAREA') return true;
    if (el.tagName !== 'INPUT') return false;
    const t = /** @type {HTMLInputElement} */ (el).type;
    return t !== 'submit' && t !== 'button' && t !== 'image' && t !== 'reset';
}

/**
 * Collect a form's fields, keeping a duplicate name as an array. A checkbox
 * group and a `<select multiple>` each submit one entry per selected value, so
 * the flat `Object.fromEntries` shape silently keeps only the last of them --
 * and those two, plus any `name[]` field, are arrays even with one value or
 * none (`[]`), chosen by the field's markup rather than by how many values
 * happen to be selected, so a handler sees one shape. The key is the name as
 * written, brackets included, as a native form POST sends it.
 * @param {FormData} fd
 * @param {HTMLFormElement} form
 * @returns {Object<string, string|string[]>}
 */
export function formFields(fd, form) {
    // Prototype-less: a field name is author data, and on a plain object one named
    // `constructor` or `toString` would read back the inherited method (`in` is
    // true, so the value became `[fn, v]`) and `__proto__` would hit the setter.
    /** @type {Object<string, string|string[]>} */
    const data = Object.create(null);
    for (const name of multiValuedNames(form)) data[name] = [];
    for (const [k, v] of fd.entries()) {
        if (k in data) {
            const prev = data[k];
            // Every array here was built by this function, so it is extended in
            // place: a long list (a big multiple select) stays linear.
            if (Array.isArray(prev)) prev.push(/** @type {string} */ (v));
            else data[k] = [prev, /** @type {string} */ (v)];
        } else {
            data[k] = /** @type {string} */ (v);
        }
    }
    return data;
}

/**
 * Auto-collect payload from an element based on its type and event context.
 * Drop -> {data_transfer, drop_index}, Forms -> FormData (incl. the submitter),
 * inputs/selects/textareas -> {value}, otherwise -> {}.
 * @param {Element} el
 * @param {Event|null} event
 * @returns {Object<string, *>}
 */
function autoPayload(el, event) {
    if (event && /** @type {any} */ (event).dataTransfer) {
        // The container's own child the drop landed in -- not the nearest
        // [az-key], which may be a keyed descendant of an item (a nested list)
        // or, on an empty container, an ancestor of the container itself.
        let item = /** @type {Element|null} */ (event.target);
        while (item && item.parentElement !== el) item = item.parentElement;
        const children = Array.from(el.querySelectorAll(':scope > [az-key]'));
        return {
            data_transfer: /** @type {any} */ (event).dataTransfer.getData('text/plain'),
            drop_index: item ? children.indexOf(item) : -1,
        };
    }
    const tag = el.tagName;
    if (tag === 'FORM')
        return withAllControls(el, () =>
            formFields(
                new FormData(/** @type {HTMLFormElement} */ (el), submitter(event)),
                /** @type {HTMLFormElement} */ (el),
            ),
        );
    if (tag === 'INPUT' || tag === 'SELECT' || tag === 'TEXTAREA') {
        const field = /** @type {any} */ (el);
        // A checkbox/radio reports what it WOULD submit, which is the same string
        // whether or not it is on, so its state has to ride alongside the value.
        if (field.type === 'checkbox' || field.type === 'radio')
            return { value: field.value || '', checked: field.checked };
        // `HTMLSelectElement.value` is only the FIRST selected option, so a multiple
        // select would report one of its values and silently drop the rest.
        if (tag === 'SELECT' && field.multiple)
            return { value: Array.from(field.selectedOptions, (o) => o.value) };
        return { value: field.value || '' };
    }
    return {};
}

// JS command op codes -- must match include/arizona_effect.hrl
export const JS_PUSH_EVENT = 0,
    JS_TOGGLE = 1,
    JS_SHOW = 2,
    JS_HIDE = 3,
    JS_ADD_CLASS = 4,
    JS_REMOVE_CLASS = 5,
    JS_TOGGLE_CLASS = 6,
    JS_SET_ATTR = 7,
    JS_REMOVE_ATTR = 8,
    JS_DISPATCH_EVENT = 9,
    JS_NAVIGATE = 10,
    JS_FOCUS = 11,
    JS_BLUR = 12,
    JS_SCROLL_TO = 13,
    JS_SET_TITLE = 14,
    JS_RELOAD = 15,
    JS_ON_KEY = 16,
    JS_SET_LOCAL = 17,
    JS_REQUEST_PIP = 18,
    JS_EXIT_PIP = 19,
    JS_TRANSITION = 20,
    JS_TOGGLE_ATTR = 21,
    JS_FETCH = 22,
    JS_OS = 23,
    JS_PATCH = 24,
    JS_RESET_FORM = 25,
    JS_SELECT = 26,
    JS_COPY_TO_CLIPBOARD = 27,
    JS_SHOW_MODAL = 28,
    JS_CLOSE_MODAL = 29;

/**
 * The fewest elements each command the server encoder builds has, its opcode
 * included (`arizona_js`, `arizona_effect`, `arizona_os`): what `isCommandList`
 * holds a command to. Keyed by the opcodes above, so a new command is added here
 * beside its code.
 * @type {Map<number, number>}
 */
export const COMMAND_ARITY = new Map([
    [JS_PUSH_EVENT, 2],
    [JS_TOGGLE, 2],
    [JS_SHOW, 2],
    [JS_HIDE, 2],
    [JS_ADD_CLASS, 3],
    [JS_REMOVE_CLASS, 3],
    [JS_TOGGLE_CLASS, 3],
    [JS_SET_ATTR, 4],
    [JS_REMOVE_ATTR, 3],
    [JS_DISPATCH_EVENT, 3],
    [JS_NAVIGATE, 2],
    [JS_FOCUS, 2],
    [JS_BLUR, 2],
    [JS_SCROLL_TO, 2],
    [JS_SET_TITLE, 2],
    [JS_RELOAD, 1],
    [JS_ON_KEY, 3],
    [JS_SET_LOCAL, 3],
    [JS_REQUEST_PIP, 2],
    [JS_EXIT_PIP, 2],
    [JS_TRANSITION, 3],
    [JS_TOGGLE_ATTR, 3],
    [JS_FETCH, 3],
    [JS_OS, 2],
    [JS_PATCH, 2],
    [JS_RESET_FORM, 2],
    [JS_SELECT, 2],
    [JS_COPY_TO_CLIPBOARD, 2],
    [JS_SHOW_MODAL, 2],
    [JS_CLOSE_MODAL, 2],
]);

/**
 * Whether `value` is a command list as the server encoder emits one: a command
 * (`[OpCode, ...Args]`, a known opcode with at least its arity), or an array of
 * commands, `[]` included (the encoder flattens nested lists and drops `[]`
 * items, so it never emits either inside a list). The commands a `transition` or
 * an `on_key` runs and a `fetch`'s `on_error` are command lists too.
 * @param {*} value
 * @returns {boolean}
 */
export function isCommandList(value) {
    if (!Array.isArray(value)) return false;
    if (value.length === 0) return true;
    return Array.isArray(value[0]) ? value.every(isCommand) : isCommand(value);
}

/**
 * @param {*} cmd
 * @returns {boolean}
 */
function isCommand(cmd) {
    if (!Array.isArray(cmd)) return false;
    const arity = COMMAND_ARITY.get(cmd[0]);
    if (arity === undefined || cmd.length < arity) return false;
    if (cmd[0] === JS_TRANSITION || cmd[0] === JS_ON_KEY) return isCommandList(cmd[2]);
    if (cmd[0] === JS_FETCH) {
        const opts = cmd[2];
        if (opts === null || typeof opts !== 'object' || Array.isArray(opts)) return false;
        return opts.on_error === undefined || isCommandList(opts.on_error);
    }
    return true;
}

// arizona_js credentials atoms -> fetch() credentials mode
/** @type {Record<string, RequestCredentials>} */
const CREDENTIALS = { same_origin: 'same-origin', include: 'include', omit: 'omit' };

/**
 * The native-shell bridge the embedding shell (Electron/Tauri/...) installs on
 * the page before connect(); `undefined` in a plain browser, where every OS
 * command/capability is a safe no-op.
 * @returns {{
 *   capabilities?: Record<string, unknown>,
 *   invoke?: (name: string, args: unknown[]) => Promise<unknown>,
 *   onEvent?: (cb: (name: string, payload: any) => void) => void,
 * } | undefined}
 */
export function osHost() {
    return /** @type {any} */ (globalThis).__arizona_os__;
}

/**
 * What a form control shows that the user can change: a checkbox or radio's
 * checkedness, a select's selected options, a file input's files, else its value.
 * `undefined` for a listed element with nothing to edit (a button, a fieldset).
 * @param {Element} el
 * @returns {unknown}
 */
function shownState(el) {
    const c = /** @type {any} */ (el);
    switch (el.localName) {
        case 'select':
            return Array.from(c.selectedOptions);
        case 'textarea':
        case 'output':
            return c.value;
        case 'input':
            if (c.type === 'checkbox' || c.type === 'radio') return c.checked;
            return c.type === 'file' ? Array.from(c.files ?? []) : c.value;
        default:
            return undefined;
    }
}

/**
 * What a field shows as its value: an input's, textarea's, select's or output's, or a
 * custom element's string `value`. Anything else has none here -- an <li>'s `value` is
 * its ordinal, a <button>'s the data it submits, and a form's a control named `value`.
 * @param {Element} el
 * @returns {string|undefined}
 */
function fieldValue(el) {
    const v = /** @type {any} */ (el).value;
    switch (el.localName) {
        case 'input':
        case 'textarea':
        case 'select':
        case 'output':
            return v;
        default:
            return el.localName.includes('-') && typeof v === 'string' ? v : undefined;
    }
}

/**
 * @param {unknown} a
 * @param {unknown} b
 */
const sameState = (a, b) =>
    Array.isArray(a) && Array.isArray(b)
        ? a.length === b.length && a.every((x, i) => x === b[i])
        : a === b;

/**
 * What each of a form's controls shows as a `fetch` sends it, so its `az-form-reset`
 * can tell the controls the user changed while the request was in flight.
 * @param {HTMLFormElement} form
 * @returns {Map<Element, unknown>}
 */
function formSnapshot(form) {
    return new Map(Array.from(formControls(form), (c) => [c, shownState(c)]));
}

/**
 * Does a control added after the request went out show what a reset would give it?
 * Anything else the user put there. A listed element with nothing to edit (a button,
 * a custom element) is at its default.
 * @param {Element} el
 * @returns {boolean}
 */
function atDefault(el) {
    const c = /** @type {any} */ (el);
    switch (el.localName) {
        case 'select': {
            /** @type {any[]} */
            const opts = Array.from(c.options);
            if (c.multiple || c.size > 1)
                return opts.every((o) => o.selected === o.defaultSelected);
            // One shown option: the last default-selected one, else the first enabled
            // (one in a disabled optgroup is disabled too).
            const dflt = opts.filter((o) => o.defaultSelected);
            const want = dflt.length
                ? dflt[dflt.length - 1]
                : opts.find((o) => !o.matches(':disabled'));
            return c.selectedOptions[0] === want;
        }
        case 'output':
            return c.value === c.defaultValue;
        case 'textarea':
            return c.value === shownDefault(el, c.defaultValue);
        case 'input':
            if (c.type === 'checkbox' || c.type === 'radio') return c.checked === c.defaultChecked;
            // The default as the input's type sanitizes it (a range with none shows its
            // midpoint, a color black).
            return c.type === 'file'
                ? !c.files?.length
                : c.value === shownDefault(el, c.defaultValue);
        default:
            return true;
    }
}

/** @param {Element} c a named radio's name, else `''` */
const radioName = (c) =>
    c.localName === 'input' && /** @type {any} */ (c).type === 'radio'
        ? /** @type {any} */ (c).name
        : '';

/** A kept control, as `maybeResetForm` took it out of its form. */
/** @typedef {{ctl: Element, owner: string|null, name: string|null, token: string, temp: string|null}} Detached */

/**
 * The form `maybeResetForm` is resetting, and the controls it set aside, while its
 * native `reset()` runs: a `reset` listener (an `az-reset` push_event) still reads
 * them as the form's.
 * @type {{form: Element, detached: Detached[]}|null}
 */
let _resetting = null;

/** @param {Detached[]} detached */
function detach(detached) {
    // Renamed before it leaves the form, so it never joins a formless group.
    for (const d of detached) {
        if (d.temp !== null) d.ctl.setAttribute('name', d.temp);
        d.ctl.setAttribute('form', d.token);
    }
}

/** @param {Detached[]} detached */
function attach(detached) {
    for (const d of [...detached].reverse()) {
        if (d.owner === null) d.ctl.removeAttribute('form');
        else d.ctl.setAttribute('form', d.owner);
        if (d.name !== null) d.ctl.setAttribute('name', d.name);
    }
}

/**
 * Run `fn` with every control of `form` in it: a form `maybeResetForm` is resetting
 * gets the controls it set aside back for the call (an `az-reset` push_event's
 * payload, the server-owned controls it carries).
 * @template T
 * @param {Element} form
 * @param {() => T} fn
 * @returns {T}
 */
export function withAllControls(form, fn) {
    const r = _resetting;
    if (r?.form !== form) return fn();
    attach(r.detached);
    try {
        return fn();
    } finally {
        detach(r.detached);
    }
}

/**
 * Reset a form after a successful az-submit, when it opted in with `az-form-reset`.
 * Shared by `az-submit` (`closeSubmit`/`finishSubmit`: as its
 * commands run, or deferred until a throttled send is judged) and the `fetch`
 * command (deferred to a 2xx response, so the fields survive a validation error).
 * A deferred reset passes `sent`, what the controls showed as the request went out
 * or, for a throttled submit, as its commands ran: one the user changed since, or
 * added since and filled, keeps what it shows -- the next chat message typed while
 * the last one was in flight -- with its whole radio
 * group. The rest get the browser's own `form.reset()` (its trusted `reset` event,
 * defaults, dirty and user-validity flags): the kept controls sit outside the form
 * for that call, a `form` attribute naming no element taking them out with their
 * value, focus and caret untouched. A kept radio group also takes a name no other
 * radio has, so it never joins a formless group of its own name meanwhile, where
 * a checked one would uncheck the radios there.
 * @param {Element} form
 * @param {Map<Element, unknown>} [sent]
 */
export function maybeResetForm(form, sent) {
    if (!form.hasAttribute('az-form-reset')) return;
    const f = /** @type {HTMLFormElement} */ (form);
    const ctls = Array.from(formControls(f));
    const kept = sent
        ? ctls.filter((c) => (sent.has(c) ? !sameState(shownState(c), sent.get(c)) : !atDefault(c)))
        : [];
    // A radio group is kept whole: resetting a member the user left would check its
    // default and uncheck the one they picked.
    const groups = new Set(kept.map(radioName).filter(Boolean));
    for (const c of ctls) if (!kept.includes(c) && groups.has(radioName(c))) kept.push(c);
    // An id no element has, and a name prefix no element carries, in each root.
    const roots = new Set(kept.map((c) => /** @type {any} */ (c.getRootNode())));
    let token = 'az-form-reset-detached';
    while (
        [...roots].some((r) => r.getElementById?.(token) || r.querySelector?.(`[name^="${token}"]`))
    )
        token += '-';
    const temp = new Map(Array.from(groups, (g, i) => [g, `${token}-${i}`]));
    /** @type {Detached[]} */
    const detached = kept.map((c) => {
        const group = radioName(c);
        return {
            ctl: c,
            owner: c.getAttribute('form'),
            name: group ? c.getAttribute('name') : null,
            token,
            temp: group ? /** @type {string} */ (temp.get(group)) : null,
        };
    });
    // A reset started straight from the `reset` listener is locked to a no-op, but
    // reset() runs custom element reactions once the lock is released: a reset a
    // form-associated element's formResetCallback starts fires a real `reset`,
    // whose listener still reads the outer reset's set-aside controls. Each hands
    // `_resetting` back when it ends.
    const prev = _resetting;
    const outer = prev?.form === form ? prev.detached : [];
    try {
        detach(detached);
        _resetting = { form, detached: [...outer, ...detached] };
        resetForm(f);
    } finally {
        _resetting = prev;
        attach(detached);
    }
}

/**
 * What a parsed command (single or list) needs the WebSocket for, so a submit made
 * while it is down can be settled up front: `event` (a `push_event`), `fetch`, and
 * `nav`, the first SPA `navigate`/`patch` that runs unconditionally (a `full`
 * navigate is a plain page load and needs no socket). A navigation under `on_key`
 * runs only on a matching key, so it counts as `event`: it cannot be degraded to a
 * page load that may never have been asked for. `fetch` also tells the submit
 * listener to leave `az-form-reset` to the fetch's own response, wherever the fetch
 * sits (a transition runs it inside its callback, an on_key on a matching key).
 * @param {Array<*>} cmds
 * @param {{event?: boolean, fetch?: boolean, nav?: Array<*>}} acc
 * @param {boolean} conditional
 * @returns {{event?: boolean, fetch?: boolean, nav?: Array<*>}}
 */
export function socketNeeds(cmds, acc, conditional) {
    const list = Array.isArray(cmds[0]) ? cmds : [cmds];
    for (const c of list) {
        if (c[0] === JS_PUSH_EVENT) acc.event = true;
        else if (c[0] === JS_FETCH) acc.fetch = true;
        else if (c[0] === JS_PATCH || (c[0] === JS_NAVIGATE && !c[2]?.full)) {
            if (conditional) acc.event = true;
            else acc.nav ??= c;
        } else if (c[0] === JS_TRANSITION) socketNeeds(c[2], acc, conditional);
        else if (c[0] === JS_ON_KEY) socketNeeds(c[2], acc, true);
    }
    return acc;
}

/**
 * A holder's requests in flight: the count of each slot -- `METHOD url` for a fetch
 * (see `JS_FETCH`), `event [view, name]` for a push_event under `on_repeat: 'drop'`
 * awaiting its reply (see `sendPush`) -- and the node holding them now. A fetch slot
 * under `on_repeat: 'latest'` also names its newest request issued (`latest`) and
 * the one request queued behind those in flight (`queued`), which counts in the
 * slot until it is sent, so the holder stays busy and a resync moves it along.
 * @typedef {{holder: Element, slots: Map<string, number>,
 *   latest: Map<string, FetchRequest>, queued: Map<string, FetchRequest>}} Flight
 */

/**
 * A fetch as it was raised: what it sends, built then (the URL with any GET query,
 * the init with its body and headers), and what its settle runs against.
 * `latest` marks one under `on_repeat: 'latest'`; `ctl` aborts it (a GET or HEAD
 * under `latest`) and `superseded` says a newer repeat replaced it, so its settle
 * runs nothing. A queued one holds its slot count (`release`) in its `flight`.
 * @typedef {{url: string, method: string, target: string, init: RequestInit,
 *   el: Element, view: string|null, event: Event|null, opts: Object<string, *>, prefix: string,
 *   index: number, reset: PendingReset|null, later: (fn: () => void) => void,
 *   epoch: number, latest: boolean, ctl: AbortController|null, superseded: boolean,
 *   flight?: Flight, release?: () => void}} FetchRequest
 */

/**
 * The header carrying a request's place in the page's order of `latest` fetches,
 * `<page>:<n>`: `<page>` names this document and `<n>` counts its `latest`
 * requests, so a server can tell an older write that arrives late from the newer
 * one it already applied -- between two values of one page only. The page is 16
 * random bytes as unpadded base64url (22 characters, never a `:`), made once per
 * document and never stored, so a reload or a new tab is another page.
 * (`crypto.randomUUID` would need a secure context; `getRandomValues` does not.)
 */
const SEQ_HEADER = 'az-fetch-seq';
const PAGE_ID = btoa(String.fromCharCode(...crypto.getRandomValues(new Uint8Array(16))))
    .replace(/\+/g, '-')
    .replace(/\//g, '_')
    .replace(/=+$/, '');
let _fetchSeq = 0;

/**
 * The flights, per holder. Keyed by the node, so a holder a re-render replaces is
 * a new one with nothing in flight -- except across a reconnect resync, which the
 * app never chose: `rehome` moves the flight onto the node that took its place.
 * @type {WeakMap<Element, Flight>}
 */
const _inFlight = new WeakMap();

/**
 * Every flight until its last request settles, for `heldNodes`. A push_event's slot
 * never outlives a close (the connection releases every reply it waited for), so
 * only a fetch's is ever rehomed.
 * @type {Set<Flight>}
 */
const _flights = new Set();

/**
 * A form reset waiting on what a submit sent: a `fetch` form's, for its response,
 * or a throttled az-submit's, for its paced push_events to be judged
 * (`closeSubmit`). The form it resets now, and what its controls showed as the
 * request went out or the commands ran.
 * @typedef {{form: Element, sent: Map<Element, unknown>|undefined}} PendingReset
 */

/**
 * Every pending reset until it is decided -- its request settles, or its submit's
 * last push_event is judged (`finishSubmit`) -- for `heldNodes`.
 * @type {Set<PendingReset>}
 */
const _resets = new Set();

/**
 * Whether `holder` carries `az-busy` while a request it holds is in flight (a fetch,
 * or a push_event under `drop` awaiting its reply): a
 * page element, never the page root (a server effect's holder) or a detached one
 * (a response's stand-in), which no app styles.
 * @param {Element} holder
 * @returns {boolean}
 */
function busyMarks(holder) {
    return holder.isConnected && holder !== holder.ownerDocument.documentElement;
}

/** @param {Element} holder */
function markBusy(holder) {
    if (busyMarks(holder) && !holder.hasAttribute('az-busy')) {
        holder.setAttribute('az-busy', '');
        notifyUpdated(holder);
    }
}

/**
 * A fetch response's commands with every **full** navigate's URL made absolute
 * against `base`, the URL the response came from: that is the `Location` of a
 * `reply_redirect/1`, which an HTTP 3xx resolves against its request, so a
 * relative one names a page beside the endpoint. Every other URL is the page's
 * own (an SPA navigate or patch, a fetch the response holds and that fetch's own
 * `on_error`), resolving against the document base as anywhere else, so one
 * response never mixes bases. A transition or an `on_key` runs its commands as
 * part of the response, so a full navigate there resolves the same way. A URL
 * that does not parse is kept as written, for the navigate to refuse.
 * @param {*} cmds
 * @param {string} base
 * @returns {*}
 */
function responseNavs(cmds, base) {
    if (!Array.isArray(cmds)) return cmds;
    if (cmds.length === 0 || Array.isArray(cmds[0])) {
        return cmds.map((c) => responseNavs(c, base));
    }
    const [op, a, b, ...rest] = cmds;
    switch (op) {
        case JS_NAVIGATE: {
            if (!b?.full || typeof a !== 'string') return cmds;
            try {
                return [op, new URL(a, base).href, b, ...rest];
            } catch {
                return cmds;
            }
        }
        case JS_TRANSITION:
        case JS_ON_KEY:
            return [op, a, responseNavs(b, base), ...rest];
        default:
            return cmds;
    }
}

/**
 * A fetch's URL as a slot names it: resolved against the page, so a relative and
 * an absolute spelling of one endpoint are the same slot, and without its fragment,
 * which fetch() never sends. A URL that does not parse is taken as written; the
 * request itself reports it.
 * @param {Element} holder
 * @param {string} url
 * @returns {string}
 */
function fetchHref(holder, url) {
    try {
        const u = new URL(url, holder.ownerDocument.baseURI);
        u.hash = '';
        return u.href;
    } catch {
        return url;
    }
}

/**
 * Count a request in `slot` of `holder` as in flight, marking the holder busy.
 * Returns its release, which takes effect once however often it is called, on the
 * node holding the flight by then.
 * @param {Element} holder
 * @param {string} slot
 * @returns {() => void}
 */
function enterSlot(holder, slot) {
    let flight = _inFlight.get(holder);
    if (!flight) {
        flight = { holder, slots: new Map(), latest: new Map(), queued: new Map() };
        _inFlight.set(holder, flight);
        _flights.add(flight);
    }
    const { slots } = flight;
    slots.set(slot, (slots.get(slot) ?? 0) + 1);
    markBusy(holder);
    let settled = false;
    return () => {
        if (settled) return;
        settled = true;
        const n = /** @type {number} */ (slots.get(slot)) - 1;
        if (n > 0) slots.set(slot, n);
        else slots.delete(slot);
        if (slots.size > 0) return;
        const now = /** @type {Flight} */ (flight).holder;
        _inFlight.delete(now);
        _flights.delete(/** @type {Flight} */ (flight));
        if (now.hasAttribute('az-busy')) {
            now.removeAttribute('az-busy');
            notifyUpdated(now);
        }
    };
}

/**
 * Report a fetch that was not sent, or no longer counts: `in_flight` for a repeat
 * `on_repeat: 'drop'` refused, `superseded` for one a newer `latest` repeat aborted
 * or replaced in the queue, `failed` for one queued behind a request that got no
 * response. On the holder while it is a page element, else on the
 * document, which every listener can reach.
 * @param {Element} holder
 * @param {string} url
 * @param {string} method
 * @param {'in_flight'|'superseded'|'failed'} reason
 */
function reportDropped(holder, url, method, reason) {
    (busyMarks(holder) ? holder : document).dispatchEvent(
        new CustomEvent('arizona:fetch-dropped', {
            bubbles: true,
            detail: { url, method, reason },
        }),
    );
}

/**
 * Whether the page a request was raised on at `epoch` was replaced: a navigate, or
 * a patch the server degraded to a replace, put another on screen since. Its send
 * and its report are judged by it: while a navigate's reply is owed the page is
 * still on screen and may stay (the answer may be a full load that is held back or
 * cancelled), so what it queued goes out and what it reports reaches it.
 * @param {number} epoch
 * @returns {boolean}
 */
function replaced(epoch) {
    return epoch !== host.epoch();
}

/**
 * Whether a response to a request raised at `epoch` lands on a page no longer on
 * screen (`replaced`), or possibly being replaced as it lands (a navigate's reply
 * still owed): it applies nothing either way, as a full load would.
 * @param {number} epoch
 * @returns {boolean}
 */
function pageLeft(epoch) {
    return host.swapping() || replaced(epoch);
}

/**
 * Report `req`, superseded or unsent behind a failed request, where `reportDropped`
 * does -- unless its page was replaced: the event would reach the new page's
 * listeners (on the document, or bubbling from a holder outside the view), so it is
 * only warned, named by URL only (a GET's query carries the form's fields).
 * @param {Element} holder
 * @param {FetchRequest} req
 * @param {'superseded'|'failed'} reason
 */
function reportLost(holder, req, reason) {
    if (replaced(req.epoch)) {
        console.warn(`[arizona] dropped fetch "${req.url}" (${reason}): its page was replaced`);
    } else reportDropped(holder, req.url, req.method, reason);
}

/**
 * Whether `resp` came from the origin `target` was sent to. The browser follows a
 * redirect by itself, so an endpoint that redirects where a request parameter says
 * would let another site answer, with effects that run in this page as the app's own.
 * A cross-origin endpoint the app aims at itself answers from its own origin, or
 * from the https one of the same host when the browser upgraded the request.
 * @param {Response} resp
 * @param {URL|null} sentTo
 * @returns {boolean}
 */
function cameFrom(resp, sentTo) {
    if (!resp.url || !sentTo) return true;
    const from = new URL(resp.url);
    return (
        from.origin === sentTo.origin ||
        (sentTo.protocol === 'http:' && from.protocol === 'https:' && from.host === sentTo.host)
    );
}

/**
 * Whether `resp` says its body is JSON, as `arizona_controller:reply_effects/1` does.
 * Without the check any body that parses would run as commands, an uploaded file
 * served back from this origin included.
 * @param {Response} resp
 * @returns {boolean}
 */
function isJson(resp) {
    return /^application\/json\s*(;|$)/i.test(resp.headers.get('content-type') ?? '');
}

/**
 * Issue `req` in `slot` of `holder` (a queued one, of the flight it waited in) and
 * settle it: release, then its effects or `on_error`, its form reset, and the
 * request queued behind it. Under `latest` a GET or HEAD is abortable, and issuing
 * it aborts the one it repeats. A synchronous throw from `fetch()` leaves nothing in
 * flight: the slot is taken once the request is out.
 * @param {Element} holder
 * @param {string} slot
 * @param {FetchRequest} req
 */
function issueFetch(holder, slot, req) {
    const { url, method, el, view, event, opts, reset, later, epoch } = req;
    const stale = () => {
        if (!pageLeft(epoch)) return false;
        console.warn(`[arizona] dropped the response of fetch "${url}": its page was replaced`);
        return true;
    };
    const abortable = req.latest && (method === 'GET' || method === 'HEAD');
    if (abortable) {
        req.ctl = new AbortController();
        req.init.signal = req.ctl.signal;
    }
    // Read now: a `<base>` may change before the response lands. One that does not
    // parse gets no response: fetch rejects it, and on_error runs.
    /** @type {URL|null} */
    let sentTo = null;
    try {
        sentTo = pageUrl(String(req.target));
    } catch {
        /* fetch reports it */
    }
    const sent = fetch(req.target, req.init);
    const release = req.release ?? enterSlot(holder, slot);
    const flight = req.flight ?? /** @type {Flight} */ (_inFlight.get(holder));
    if (reset) _resets.add(reset);
    if (req.latest) {
        const prev = flight.latest.get(slot);
        flight.latest.set(slot, req);
        if (prev?.ctl) {
            prev.superseded = true;
            prev.ctl.abort();
            reportLost(flight.holder, prev, 'superseded');
        }
    }
    const onError = (/** @type {object} */ detail) => {
        // Contained: a throw from the response leg would fall into the
        // network .catch and run on_error a second time, and the DOM event
        // must still report the failure.
        try {
            if (opts.on_error) runCommands(el, event, opts.on_error, `${req.prefix}${req.index}e.`);
        } catch (err) {
            console.error('[arizona] fetch on_error threw');
            reportCaught(err);
        }
        document.dispatchEvent(new CustomEvent('arizona:fetch-error', { detail }));
    };
    // Settled before its effects or on_error run, so either (or the user, at
    // once) may issue the same request again -- as a new request, which this
    // finished one is no longer the newest of; the request queued behind it goes
    // out after them. One that got no response (`failed`) may still be running on
    // the server, so the request queued behind it is not sent: it is taken out
    // before on_error runs (a retry there is a new request, not its repeat) and
    // reported after it -- unless it is keep_alive, whose contract is to go out.
    const settle = (/** @type {() => void} */ fn, failed = false) =>
        later(() => {
            release();
            if (reset) _resets.delete(reset);
            if (flight.latest.get(slot) === req) flight.latest.delete(slot);
            const lost = failed ? unqueueFetch(flight, slot) : null;
            if (!req.superseded && !stale()) fn();
            if (lost) reportLost(flight.holder, lost, 'failed');
            drainFetch(flight, slot);
        });
    // The response, once one came: a body that then fails to read still names the
    // request the server logged.
    /** @type {Response|null} */
    let received = null;
    const requestIdOf = (/** @type {Response|null} */ resp) =>
        resp ? resp.headers.get('x-request-id') : null;
    sent.then((resp) => {
        received = resp;
        return resp.text().then((text) =>
            settle(() => {
                // Apply the effects body whatever its status -- even on a 4xx, so
                // the server can drive inline validation with a real status. The
                // effects run against a stand-in for the trigger that names the view
                // its own events go to (its az-target, else its enclosing view), so a
                // `push_event` in the response re-renders that view via handle_event
                // (no pubsub) -- without scraping the form's fields into the event
                // payload (the stand-in is no form or field, so autoPayload is
                // empty; the controller passes any result explicitly). An empty 2xx
                // body (a cookie-only response) applies nothing. on_error runs only
                // when there is no usable effects body: a body that is not
                // JSON, an empty non-2xx, or anything a redirect took to another origin.
                let effects = null;
                const own = cameFrom(resp, sentTo);
                if (!own) {
                    console.warn(
                        `[arizona] ignored the response of fetch "${url}": it was redirected to another origin (${new URL(resp.url).origin})`,
                    );
                } else if (text && !isJson(resp)) {
                    console.warn(
                        `[arizona] ignored the response of fetch "${url}": its content-type is not application/json`,
                    );
                } else if (text) {
                    try {
                        effects = JSON.parse(text).e || [];
                    } catch {
                        effects = null;
                    }
                } else if (resp.ok) {
                    effects = [];
                }
                // Effect application is isolated from the trailing network
                // .catch: a throw here is an app bug on a request that
                // SUCCEEDED (the body parsed), so it is reported -- letting it
                // flow into the .catch would fire on_error/arizona:fetch-error
                // as a phantom network failure, after effects partially applied.
                if (effects !== null) {
                    // A detached stand-in carrying the trigger's target, never
                    // a live element: as a push_event trigger a form or a field
                    // would put what was typed in the payload, and any element
                    // inside a <form> (a view nested in one too) would hand a
                    // fetch in the response that form's fields to post.
                    let trigger = el;
                    if (el) {
                        trigger = el.ownerDocument.createElement('div');
                        if (view) trigger.setAttribute('az-target', view);
                    }
                    try {
                        const from = resp.url || pageUrl(req.target).href;
                        executeJS(trigger, null, responseNavs(effects, from));
                    } catch (err) {
                        console.error('[arizona] fetch response effect threw');
                        reportCaught(err);
                    }
                } else {
                    // The ID the server's log lines name for this request (a
                    // cross-origin one only when its cors `expose` lists it).
                    onError({ url, status: resp.status, requestId: requestIdOf(resp) });
                }
                // Honor az-form-reset only on a 2xx success, so a validation
                // error (a non-2xx) keeps the typed fields, as does an answer
                // nothing of which was usable (a login page), and only the
                // fields still showing what was sent -- and only for the last
                // request of its slot: one queued behind it sends the form again,
                // and so, under `latest`, does any request of the slot on the
                // holder by now (one these effects raised included). Same
                // isolation as the effects above.
                const last = req.latest
                    ? !_inFlight.get(flight.holder)?.slots.has(slot)
                    : !flight.queued.has(slot);
                if (effects !== null && resp.ok && reset && last) {
                    try {
                        // The form as it is now: a reconnect resync may have
                        // re-homed the reset onto the form that replaced it.
                        maybeResetForm(reset.form, reset.sent);
                    } catch (err) {
                        console.error('[arizona] az-form-reset failed');
                        reportCaught(err);
                    }
                }
            }),
        );
    }).catch((error) =>
        settle(() => onError({ url, error, requestId: requestIdOf(received) }), true),
    );
}

/**
 * Take the request queued in `slot` of `flight` out of it, unsent, letting go of
 * its count and its reset -- unless it is keep_alive, which stays to be sent.
 * @param {Flight} flight
 * @param {string} slot
 * @returns {FetchRequest|null} the request taken out
 */
function unqueueFetch(flight, slot) {
    const next = flight.queued.get(slot);
    if (!next || next.init.keepalive) return null;
    flight.queued.delete(slot);
    if (next.reset) _resets.delete(next.reset);
    /** @type {() => void} */ (next.release)();
    return next;
}

/**
 * Queue `req`, a `latest` repeat of a request other than GET/HEAD, behind those in
 * flight in `slot` of `flight`: never aborted, as one may already have reached the
 * server. It replaces a request queued there before, which is reported superseded,
 * and takes over its count in the slot; else it takes one of its own, keeping the
 * holder busy until it is sent and settles.
 * @param {Flight} flight
 * @param {string} slot
 * @param {FetchRequest} req
 */
function queueFetch(flight, slot, req) {
    const prev = flight.queued.get(slot);
    if (prev) {
        prev.superseded = true;
        if (prev.reset) _resets.delete(prev.reset);
        req.release = prev.release;
        reportLost(flight.holder, prev, 'superseded');
    } else req.release = enterSlot(flight.holder, slot);
    req.flight = flight;
    flight.queued.set(slot, req);
    if (req.reset) _resets.add(req.reset);
}

/**
 * Send the request queued in `slot` of `flight` once nothing else there is in
 * flight. One whose page was replaced (`replaced`) is dropped with a warning and
 * no `arizona:fetch-dropped`, which would reach the new page's listeners -- unless
 * it is `keep_alive`, which goes out with nothing of its answer applied.
 * @param {Flight} flight
 * @param {string} slot
 */
function drainFetch(flight, slot) {
    const next = flight.queued.get(slot);
    if (!next || /** @type {number} */ (flight.slots.get(slot)) > 1) return;
    flight.queued.delete(slot);
    const release = /** @type {() => void} */ (next.release);
    if (replaced(next.epoch)) {
        if (next.reset) _resets.delete(next.reset);
        release();
        if (next.init.keepalive) sendDetached(next);
        else console.warn(`[arizona] dropped queued fetch "${next.url}": its page was replaced`);
        return;
    }
    try {
        issueFetch(flight.holder, slot, next);
    } catch (err) {
        if (next.reset) _resets.delete(next.reset);
        release();
        console.error('[arizona] queued fetch threw');
        reportCaught(err);
    }
}

/**
 * Send `req` with nothing waiting on its answer: a `keep_alive` request queued on a
 * page being left, which no effect, `on_error` or reset of it may touch.
 * @param {FetchRequest} req
 */
function sendDetached(req) {
    try {
        fetch(req.target, req.init).catch(() =>
            console.warn(`[arizona] keep_alive fetch "${req.url}" got no response`),
        );
    } catch (err) {
        console.error('[arizona] keep_alive fetch threw');
        reportCaught(err);
    }
}

/**
 * Whether a fetch is in flight or queued, which a page load would cancel or lose.
 * (With the socket down no push_event holds a slot: the close let them go.)
 */
export function fetchInFlight() {
    return _flights.size > 0;
}

/**
 * Send every `keep_alive` request still queued, as the page is hidden (`pagehide`):
 * the browser lets a keepalive request outlive the page, but a queued one would
 * otherwise wait for a settle that never runs. It goes out beside the request it
 * was queued behind, so both may reach the server, in either order; its
 * `az-fetch-seq` is the higher.
 */
export function flushKeepAlive() {
    for (const flight of Array.from(_flights)) {
        for (const [slot, req] of flight.queued) {
            if (!req.init.keepalive) continue;
            flight.queued.delete(slot);
            if (req.reset) _resets.delete(req.reset);
            /** @type {() => void} */ (req.release)();
            sendDetached(req);
        }
    }
}

/**
 * Send a push_event raised on `holder`. With a `slot` (`on_repeat: 'drop'`) it is
 * judged here, as it goes out -- after any pacing, so a raise a debounce replaced is
 * no repeat: while a send in the slot awaits its reply it is not sent, and
 * `arizona:event-dropped` is reported where a dropped fetch is; otherwise it takes
 * the slot until its reply lands, which the connection runs before the reply's
 * effects, or until the socket closes. One the host does not send (a stale or
 * disconnected page, a page with no server) awaits no reply, so it lets go at once.
 * Returns whether the frame went out on a live socket, as `host.sendEvent` reports
 * it: a frame posted while the socket is down is dropped by the worker, so for an
 * az-submit's reset (`judgeSubmit`) it was never sent.
 * @param {Element} holder
 * @param {string|null} slot
 * @param {string} name
 * @param {Array<*>} frame
 * @param {{epoch?: number, transition: *, ctls: Array<[Element, string|boolean]>|null}} opts
 * @returns {boolean}
 */
function sendPush(holder, slot, name, frame, opts) {
    if (slot === null) return host.sendEvent(name, frame, opts);
    if (_inFlight.get(holder)?.slots.has(slot)) {
        host.unsent(opts.transition, opts.ctls);
        (busyMarks(holder) ? holder : document).dispatchEvent(
            new CustomEvent('arizona:event-dropped', {
                bubbles: true,
                detail: { event: name, reason: 'in_flight' },
            }),
        );
        return false;
    }
    const release = enterSlot(holder, slot);
    const sent = host.sendEvent(name, frame, { ...opts, onReply: release });
    if (!sent) release();
    return sent;
}

/**
 * An az-submit's push_events -- those it raised with its form as holder -- and what
 * became of them, which decides its `az-form-reset` (`openSubmit`/`closeSubmit`).
 * `raised` counts them as its commands run, `judged` as each send is judged (at
 * once, or when its throttle fires) or replaced by a later raise, `sent` whether one
 * went out on a live socket -- not refused as a repeat, nor posted while the socket
 * was down, stale or with no server. `reset` is the reset its pacing
 * deferred -- the form and what its controls showed as its commands ran -- held in
 * `_resets` meanwhile, so a reconnect resync moves it onto the form that replaced
 * this one (`rehome`), as it moves a fetch's.
 * @typedef {{form: Element, raised: number, judged: number, sent: boolean,
 *   ran: boolean, reset?: PendingReset}} Submission
 */

/**
 * The submissions under way, by their submit event.
 * @type {WeakMap<Event, Submission>}
 */
const _submissions = new WeakMap();

/**
 * Start tracking the push_events `form`'s submit `event` raises, ahead of its
 * commands. A submit whose fetch resets the form itself is never closed.
 * @param {Element} form
 * @param {Event} event
 */
export function openSubmit(form, event) {
    _submissions.set(event, {
        form,
        raised: 0,
        judged: 0,
        sent: false,
        ran: false,
    });
}

/**
 * The submit's commands have run: reset its `az-form-reset` form now when it raised
 * no push_event of its own or every one was judged, else once the last is -- as long
 * as one of them was sent. A submit that sent nothing -- its events refused as
 * repeats, or posted while the socket was down -- keeps its fields, as a dropped
 * fetch does. A reset waiting on a paced send keeps a
 * control the user changed meanwhile, as a fetch's reset does.
 * @param {Element} form
 * @param {Event} event
 */
export function closeSubmit(form, event) {
    const sub = /** @type {Submission} */ (_submissions.get(event));
    sub.ran = true;
    if (sub.raised === 0) {
        maybeResetForm(form);
    } else if (sub.judged < sub.raised) {
        sub.reset = {
            form,
            sent: withAllControls(form, () => formSnapshot(/** @type {HTMLFormElement} */ (form))),
        };
        _resets.add(sub.reset);
    } else {
        finishSubmit(sub);
    }
}

/**
 * One of a submission's push_events was judged: `sent`, or refused or replaced.
 * @param {Submission|null} sub
 * @param {boolean} sent
 */
function judgeSubmit(sub, sent) {
    if (!sub) return;
    sub.judged++;
    if (sent) sub.sent = true;
    if (sub.ran) finishSubmit(sub);
}

/** @param {Submission} sub */
function finishSubmit(sub) {
    if (sub.judged < sub.raised) return;
    if (sub.reset) _resets.delete(sub.reset);
    if (sub.sent) maybeResetForm(sub.reset?.form ?? sub.form, sub.reset?.sent);
}

/**
 * The page nodes holding a request in flight or a pending form reset, for a
 * reconnect resync to find again once it has replaced them (see `rehome`).
 * @returns {Set<Element>}
 */
export function heldNodes() {
    /** @type {Set<Element>} */
    const nodes = new Set();
    for (const f of _flights) if (f.holder.isConnected) nodes.add(f.holder);
    for (const r of _resets) if (r.form.isConnected) nodes.add(r.form);
    return nodes;
}

/**
 * Move what `from` holds onto `to`, the node a reconnect resync rendered in its
 * place: its flight (and `az-busy`), and the resets pending on it as a form, whose
 * sent snapshot is matched to the new form's controls by name and position among
 * the same-named ones (unnamed ones by position), the way a field is found again
 * for focus. A control with no counterpart is left out, so the reset judges it as
 * one added since.
 * @param {Element} from
 * @param {Element} to
 */
export function rehome(from, to) {
    const flight = _inFlight.get(from);
    if (flight && !_inFlight.has(to)) {
        _inFlight.delete(from);
        flight.holder = to;
        _inFlight.set(to, flight);
        markBusy(to);
    }
    for (const r of _resets) {
        if (r.form !== from) continue;
        r.form = to;
        if (r.sent) r.sent = remapSent(r.sent, /** @type {HTMLFormElement} */ (to));
    }
}

/**
 * @param {Element} c
 * @returns {string}
 */
const ctlName = (c) => c.getAttribute('name') ?? '';

/**
 * @param {Map<Element, unknown>} sent
 * @param {HTMLFormElement} form
 * @returns {Map<Element, unknown>}
 */
function remapSent(sent, form) {
    /** @type {Map<string, Element[]>} */
    const byName = new Map();
    for (const c of Array.from(formControls(form))) {
        const list = byName.get(ctlName(c)) ?? [];
        list.push(c);
        byName.set(ctlName(c), list);
    }
    /** @type {Map<string, number>} */
    const seen = new Map();
    /** @type {Map<Element, unknown>} */
    const out = new Map();
    for (const [old, state] of sent) {
        const name = ctlName(old);
        const i = seen.get(name) ?? 0;
        seen.set(name, i + 1);
        const c = byName.get(name)?.[i];
        if (!c || c.localName !== old.localName) continue;
        // A select's state is its selected options: the new select's at the same
        // positions.
        out.set(
            c,
            c.localName === 'select'
                ? /** @type {any[]} */ (state).map(
                      (o) => /** @type {any} */ (c).options[o.index] ?? o,
                  )
                : state,
        );
    }
    return out;
}

/**
 * The `push_event`s a reconnect replays of a form's `az-change` (single or list),
 * looked for through `transition` wrappers only. The replay rebuilds the view
 * state a remount discarded, which only an event holds; every other command acts
 * on the page or beyond it (a fetch repeats its request), so it is not re-run.
 * @param {Array<*>} cmds
 * @param {Array<Array<*>>} [out]
 * @returns {Array<Array<*>>}
 */
export function replayEvents(cmds, out = []) {
    const list = Array.isArray(cmds[0]) ? cmds : [cmds];
    for (const c of list) {
        if (c[0] === JS_PUSH_EVENT) out.push(c);
        else if (c[0] === JS_TRANSITION) {
            // Read as `execOne` reads it before running any of its commands, so a
            // wrapper whose scan cannot read an item replays none, as it runs none.
            // One that waits for no reply runs its commands inside the view
            // transition, where a throw ends only them (`runTransition`'s
            // containment), so the items after it still run.
            if (transitionKind(c[2])) replayEvents(c[2], out);
            else {
                try {
                    replayEvents(c[2], out);
                } catch {
                    // Contained, as a live change contains it: no warning here.
                }
            }
        }
    }
    return out;
}

/**
 * What a transition wrapping `inner` (one command or a list) waits for: `'replace'`
 * for a navigate that asks the server, `'any'` for a push_event or a patch that
 * does, else `null` (it wraps in place). Throws on an item it cannot read, before
 * any of the commands run.
 * @param {Array<*>} inner
 * @returns {'replace'|'any'|null}
 */
function transitionKind(inner) {
    const innerCmds = /** @type {Array<Array<*>>} */ (Array.isArray(inner[0]) ? inner : [inner]);
    // A navigate/patch that sends no frame (a hash jump, a page load)
    // has no reply to wait for; a hash jump then wraps in place.
    const toServer = (/** @type {Array<*>} */ c) => !c[2]?.full && host.awaitsReply(c[1]);
    return innerCmds.some((c) => c[0] === JS_NAVIGATE && toServer(c))
        ? 'replace'
        : innerCmds.some((c) => c[0] === JS_PUSH_EVENT || (c[0] === JS_PATCH && toServer(c)))
          ? 'any'
          : null;
}

/**
 * Call `fn` with the FIRST element matching `sel` (cast to `HTMLElement`),
 * searched across the main document and any PiP documents. First-match only --
 * the single-target effects `focus`/`blur`/`scroll_to` use this, since those act
 * on one element by definition. The broadcast effects use `withQueryAll`.
 * @param {string} sel
 * @param {(el: HTMLElement) => void} fn
 */
function withQuery(sel, fn) {
    for (const doc of allDocs()) {
        const t = /** @type {HTMLElement|null} */ (doc.querySelector(sel));
        if (t) {
            fn(t);
            return;
        }
    }
}

/**
 * Call `fn` for EVERY element matching `sel`, across the main document and any
 * PiP documents. Used by the broadcast effects (`toggle`/`show`/`hide`/
 * `*_class`/`*_attr`), so a selector matching several elements affects them all
 * -- honoring the builders' "all elements matching the selector" contract.
 * @param {string} sel
 * @param {(el: HTMLElement) => void} fn
 */
function withQueryAll(sel, fn) {
    for (const doc of allDocs()) {
        for (const t of doc.querySelectorAll(sel)) {
            fn(/** @type {HTMLElement} */ (t));
        }
    }
}

/**
 * Command JSON in one text form, or null when it is not a command array: a
 * single command and a list holding only it run the same (runCommands), so both
 * become the list, without the empty items a list may carry.
 * @param {*} value
 * @returns {string|null}
 */
function canonicalCmds(value) {
    if (!Array.isArray(value)) return null;
    const list = value.length === 0 || Array.isArray(value[0]) ? value : [value];
    return JSON.stringify(list.filter((c) => !Array.isArray(c) || c.length > 0));
}

/**
 * Does an attribute value written under an `az-*` name prove it: a command array
 * holding a command. A string is data, and an empty list (`set_attr(Sel, Name,
 * [])` clearing a handler) runs nothing, so it proves the name for nothing.
 * @param {*} value
 * @returns {boolean}
 */
function provesName(value) {
    return Array.isArray(value) && canonicalCmds(value) !== '[]';
}

/**
 * Attribute text as `canonicalCmds` writes it, or null when it is not JSON.
 * @param {string} text
 * @returns {string|null}
 */
function canonicalCmdsText(text) {
    try {
        return canonicalCmds(JSON.parse(text));
    } catch {
        return null;
    }
}

/**
 * Execute JS commands from an az-* attribute value.
 * Single command: [opcode, ...args]
 * Multiple commands: [[opcode, ...args], [opcode, ...args]]
 * @param {Element} el - the element that triggered the event
 * @param {Event|null} event - the DOM event (null for programmatic dispatch)
 * @param {Array<*>} cmds - parsed JSON command(s)
 */
export function executeJS(el, event, cmds) {
    runCommands(el, event, cmds, '');
}

// The view transition whose inner commands are running now, if it waits for a
// reply. A push_event among them captures it, so the transition settles on that
// event's own reply even when the event is sent later (debounced) and other
// events go out first.
/** @type {{types?: string[], kind: 'any'|'replace'}|null} */
let _transitionScope = null;

/**
 * `executeJS` with the position of `cmds` in the attribute's command tree: `prefix`
 * is the index path of the wrapper (transition/on_key) holding them, '' at the
 * top level. A debounced/throttled push_event keys its timer by that position.
 * @param {Element} el
 * @param {Event|null} event
 * @param {Array<*>} cmds
 * @param {string} prefix
 */
function runCommands(el, event, cmds, prefix) {
    const commands = Array.isArray(cmds[0]) ? cmds : [cmds];
    for (let i = 0; i < commands.length; i++) execOne(el, event, commands[i], prefix, i);
}

/**
 * Execute a single JS command (the per-command body extracted from executeJS).
 * @param {Element} el
 * @param {Event|null} event
 * @param {Array<*>} cmd
 * @param {string} [prefix] index path of the wrapper holding `cmd` (see runCommands)
 * @param {number} [index] position of `cmd` in its list
 */
function execOne(el, event, cmd, prefix = '', index = 0) {
    const op = cmd[0];
    switch (op) {
        case JS_TRANSITION: {
            // Wrap the inner command(s)' DOM change in a view transition. A sync
            // effect (toggle/add_class/...) wraps in place; navigate/push_event
            // produce a future server diff, so stash the intent and let the
            // worker message handler wrap the matching batch.
            const opts = cmd[1] || {};
            const inner = cmd[2];
            const kind = transitionKind(inner);
            if (kind) {
                /** @type {{types?: string[], kind: 'any'|'replace'}} */
                const t = { types: opts.types, kind };
                host.armTransition(t);
                const outer = _transitionScope;
                _transitionScope = t;
                try {
                    runCommands(el, event, inner, `${prefix}${index}.`);
                } finally {
                    _transitionScope = outer;
                }
            } else {
                // The update callback runs inside startViewTransition, OUTSIDE
                // every caller's containment -- a throwing command would become
                // one unhandled rejection per dispatch. Same contract as
                // runDelegated for an event; a server effect is reported each time.
                const later = host.keepOrigin(true);
                runTransition(opts, () =>
                    later(() => {
                        try {
                            runCommands(el, event, inner, `${prefix}${index}.`);
                        } catch (err) {
                            const detail = err instanceof Error ? err.message : String(err);
                            warnOnce(
                                `[arizona] az-transition command failed: ${detail}`,
                                'az-transition',
                            );
                            if (!event) reportCaught(err);
                            else if (isCommandList(inner))
                                reportCaughtOnce(el, `az-transition ${event.type}`, err);
                        }
                    }),
                );
            }
            break;
        }
        case JS_PUSH_EVENT: {
            const evt = cmd[1];
            const payload =
                cmd.length > 2 ? { ...autoPayload(el, event), ...cmd[2] } : autoPayload(el, event);
            const frame = [resolveTarget(el), evt, payload];
            const transition = _transitionScope;
            const ctls = host.carry(el, event);
            // Under `drop`, what a repeat is: the same event to the same view from the
            // same holder, the trigger (the form for az-submit, the page root for a
            // server effect). Lower-case, so no fetch slot (`METHOD href`) is one.
            const slot =
                cmd[3]?.on_repeat === 'drop' ? `event ${JSON.stringify([frame[0], evt])}` : null;
            if (event) {
                const epoch = host.epoch();
                // An az-submit's own event: what becomes of it decides its form reset.
                const sub = _submissions.get(event);
                const own = sub?.form === el ? sub : null;
                if (own) own.raised++;
                const send = () =>
                    judgeSubmit(own, sendPush(el, slot, evt, frame, { epoch, transition, ctls }));
                // A later raise replacing it in its slot means it is never sent.
                scheduleSend(
                    el,
                    event,
                    prefix,
                    index,
                    Object.assign(send, {
                        drop: () => {
                            if (ctls) host.release(ctls);
                            judgeSubmit(own, false);
                        },
                    }),
                );
            } else {
                sendPush(el, slot, evt, frame, { transition, ctls });
            }
            break;
        }
        // The attribute, not the `hidden` property: a form's control named `hidden`
        // is the form's `hidden`.
        case JS_TOGGLE:
            withQueryAll(cmd[1], (t) => {
                t.toggleAttribute('hidden');
                notifyUpdated(t);
            });
            break;
        case JS_SHOW:
            withQueryAll(cmd[1], (t) => {
                t.removeAttribute('hidden');
                notifyUpdated(t);
            });
            break;
        case JS_HIDE:
            withQueryAll(cmd[1], (t) => {
                t.setAttribute('hidden', '');
                notifyUpdated(t);
            });
            break;
        case JS_ADD_CLASS:
            withQueryAll(cmd[1], (t) => {
                t.classList.add(cmd[2]);
                notifyUpdated(t);
            });
            break;
        case JS_REMOVE_CLASS:
            withQueryAll(cmd[1], (t) => {
                t.classList.remove(cmd[2]);
                notifyUpdated(t);
            });
            break;
        case JS_TOGGLE_CLASS:
            withQueryAll(cmd[1], (t) => {
                t.classList.toggle(cmd[2]);
                notifyUpdated(t);
            });
            break;
        case JS_SET_ATTR:
            // A runtime `arizona_js:set_attr(sel, "az-toggle", Cmd)` writes a name
            // no template contains, and this command was itself proven (it ran from
            // a proven name or a handler), so it proves the name -- when the value
            // is a command, which the server ships as an array (an empty one runs
            // nothing and proves nothing). A string is data,
            // as are a diff op's string value and a `?local` value, and the server
            // proves a command a diff ships on that frame. Before the write: a
            // custom element's attributeChangedCallback may synchronously dispatch
            // the very event the attribute names.
            noteAzAttr(cmd[2], provesName(cmd[3]));
            withQueryAll(cmd[1], (t) => applySetAttrOp(t, cmd[2], cmd[3]));
            break;
        case JS_REMOVE_ATTR:
            withQueryAll(cmd[1], (t) => applyRemAttrOp(t, cmd[2]));
            break;
        case JS_TOGGLE_ATTR: {
            // 3 args: presence toggle (remove if present, else set bare). 5 args:
            // value toggle (cmd[3] <-> cmd[4]; any other current value -> cmd[3]).
            // Each match is toggled on its own current state. Like set_attr, it
            // proves the name only when it writes a command, per match and before
            // the write: a bare value is data, and toggling a handler off (to `[]`)
            // proves nothing.
            // Commands compare re-serialized on both sides: the server renders
            // them with Erlang's encoder (`2.0`, binary-sorted keys), whose text
            // JSON.stringify need not reproduce, so raw text may never match.
            // Both are taken as a list, since `Cmd` and `[Cmd]` are written in
            // their own shapes and run the same.
            const cmds = Array.isArray(cmd[3]);
            noteAzAttr(cmd[2], false);
            const a = cmds ? canonicalCmds(cmd[3]) : cmd[3];
            withQueryAll(cmd[1], (t) => {
                if (cmd.length === 3) {
                    if (t.hasAttribute(cmd[2])) applyRemAttrOp(t, cmd[2]);
                    else applySetAttrOp(t, cmd[2], '');
                } else {
                    const cur = t.getAttribute(cmd[2]);
                    const isA = cmds ? cur !== null && canonicalCmdsText(cur) === a : cur === a;
                    const value = isA ? cmd[4] : cmd[3];
                    if (provesName(value)) noteAzAttr(cmd[2]);
                    applySetAttrOp(t, cmd[2], value);
                }
            });
            break;
        }
        case JS_DISPATCH_EVENT:
            // Every hosting document, like the selector effects: a popped-out
            // (PiP) view is a first-class Arizona document (it gets the same
            // event delegation and the same server patches), so a listener there
            // is as legitimate a target as one on the main document. A fresh
            // event per document -- an Event carries its own dispatch state.
            for (const doc of allDocs()) {
                doc.dispatchEvent(new CustomEvent(cmd[1], { detail: cmd[2] || {} }));
            }
            break;
        case JS_NAVIGATE: {
            const opts = cmd[2] || {};
            if (opts.full) {
                // Full-page navigation: let the browser load the URL normally.
                // Used when the target isn't a live route (a controller/asset
                // path, or a 404) and so can't be SPA-navigated.
                host.leavePage(cmd[1], opts.replace);
                break;
            }
            host.navigate(cmd[1], opts, 'navigate', _transitionScope ?? undefined);
            break;
        }
        case JS_PATCH:
            // In-place SPA navigation: keep the view, re-render via handle_update.
            host.navigate(cmd[1], cmd[2] || {}, 'patch', _transitionScope ?? undefined);
            break;
        case JS_FETCH: {
            // HTTP request via fetch() with no page reload. Unlike push_event (WS,
            // can't set cookies), the response can carry a real Set-Cookie, applied
            // natively by the browser. The controller returns the {e:[...]} effects
            // wire payload; we apply it against a stand-in for the trigger below, so a
            // push_event in the response resolves to (and re-renders) the view the
            // trigger's events go to without scraping the form -- pubsub is for
            // broadcasting to other views.
            const url = cmd[1];
            const opts = cmd[2] || {};
            const form = el ? closestForm(el) : null;
            // Every field, those a reset in progress set aside included (a fetch its
            // `reset` listener runs).
            const formData = (/** @type {HTMLFormElement} */ f) =>
                withAllControls(f, () => new FormData(f, submitter(event)));
            const method = (opts.method || form?.getAttribute('method') || 'post').toUpperCase();
            // What a repeat is: the same method and URL from the same holder -- the
            // form the request posts, else the trigger (the page root for a server
            // effect's, a response's detached stand-in for one it carries).
            const holder =
                opts.body === undefined && form ? form : (el ?? document.documentElement);
            const slot = `${method} ${fetchHref(holder, url)}`;
            const busy = _inFlight.get(holder)?.slots.has(slot) === true;
            if (opts.on_repeat === 'drop' && busy) {
                // Dropped, not queued: a queued repeat is the duplicate request.
                reportDropped(holder, url, method, 'in_flight');
                break;
            }
            const latest = opts.on_repeat === 'latest';
            // `az-*` request headers are the framework's (`az-fetch-seq`): an app's,
            // in any case, is left out -- a header name is case-insensitive, so one
            // beside the framework's would be sent as a single combined value.
            /** @type {Record<string, string>} */
            const headers = { accept: 'application/json' };
            for (const [name, value] of Object.entries(opts.headers || {})) {
                if (!/^az-/i.test(name)) headers[name] = value;
            }
            let target = url;
            let body;
            if (method === 'GET' || method === 'HEAD') {
                // No request body for GET/HEAD -- carry the payload in the query string
                // instead (fetch is otherwise POST-oriented: it sets cookies). The same
                // precedence as a body: an explicit `body` wins over the form's fields.
                let params = null;
                if (opts.body !== undefined) params = bodyQuery(opts.body);
                else if (form) {
                    params = new URLSearchParams(/** @type {any} */ (formData(form)));
                }
                const qs = params ? params.toString() : '';
                if (qs) target = appendQuery(url, qs);
            } else if (opts.body !== undefined) {
                body = JSON.stringify(opts.body);
                headers['content-type'] = 'application/json';
            } else if (form) {
                // Mirror a normal form POST: application/x-www-form-urlencoded.
                // (multipart / file uploads are a documented non-goal.)
                body = new URLSearchParams(/** @type {any} */ (formData(form)));
            }
            // Stamped as raised, so a queued request keeps its place in the order.
            if (latest) headers[SEQ_HEADER] = `${PAGE_ID}:${++_fetchSeq}`;
            /** @type {FetchRequest} */
            const req = {
                url,
                method,
                target,
                init: {
                    method,
                    body,
                    credentials: CREDENTIALS[opts.credentials] || 'same-origin',
                    headers,
                    keepalive: opts.keep_alive === true,
                },
                el,
                // The view the trigger's events go to, as the request is raised.
                view: el ? resolveTarget(el) : null,
                event,
                opts,
                prefix,
                index,
                // What the form showed as it was sent, for a reset on the 2xx to keep
                // what the user changed while the request was in flight.
                reset: form && {
                    form,
                    sent: form.hasAttribute('az-form-reset')
                        ? withAllControls(form, () => formSnapshot(form))
                        : undefined,
                },
                later: host.keepOrigin(),
                epoch: host.epoch(),
                latest,
                ctl: null,
                superseded: false,
            };
            if (latest && busy && method !== 'GET' && method !== 'HEAD') {
                // Never aborted: the request in flight may already have reached the
                // server, so the repeat waits its turn.
                queueFetch(/** @type {Flight} */ (_inFlight.get(holder)), slot, req);
            } else issueFetch(holder, slot, req);
            break;
        }
        case JS_FOCUS:
            withQuery(cmd[1], (t) => t.focus());
            break;
        case JS_BLUR:
            withQuery(cmd[1], (t) => t.blur());
            break;
        case JS_RESET_FORM:
            // Broadcast (all matches, main + PiP docs), like the class/visibility
            // effects: reset every matching form. A non-form match (no reset()) is
            // a safe no-op. Fires updated() so a hook observes it like a diff. A form
            // is reset through the prototype: a control named `reset` is its `reset`.
            withQueryAll(cmd[1], (t) => {
                const f = /** @type {any} */ (t);
                if (isForm(t)) resetForm(t);
                else if (typeof f.reset === 'function') f.reset();
                else return;
                notifyUpdated(t);
            });
            break;
        case JS_SELECT:
            // First match only, like focus/blur/scroll_to. Selection is not a DOM
            // mutation, so no notifyUpdated. A non-input/textarea match (no
            // select()) is a safe no-op.
            withQuery(cmd[1], (t) => {
                const f = /** @type {any} */ (t);
                if (typeof f.select === 'function') f.select();
            });
            break;
        case JS_COPY_TO_CLIPBOARD:
            // First match only. Copy the matched element's value (form control) or
            // textContent to the clipboard. Requires a secure context + user gesture
            // (event command only); a missing/blocked clipboard is a safe no-op. Not
            // a DOM mutation, so no notifyUpdated.
            withQuery(cmd[1], (t) => {
                const text = fieldValue(t) ?? t.textContent ?? '';
                // writeText rejects without permission / a secure context; catch it
                // (like JS_OS) so a blocked copy is a logged no-op, not an unhandled
                // rejection.
                navigator.clipboard
                    ?.writeText?.(text)
                    ?.catch?.((err) => console.error('[arizona] copy_to_clipboard failed:', err));
            });
            break;
        case JS_SHOW_MODAL:
            // First match only. Open the matched <dialog> as a true modal (top
            // layer, ::backdrop, ESC-to-close). A non-dialog match (no showModal())
            // is a safe no-op. Fires updated() so a hook observes it like a diff.
            withQuery(cmd[1], (t) => {
                const f = /** @type {any} */ (t);
                if (typeof f.showModal === 'function') {
                    f.showModal();
                    notifyUpdated(t);
                }
            });
            break;
        case JS_CLOSE_MODAL:
            // First match only. Close the matched <dialog>. A non-dialog match (no
            // close()) is a safe no-op. Fires updated() so a hook observes it.
            withQuery(cmd[1], (t) => {
                const f = /** @type {any} */ (t);
                if (typeof f.close === 'function') {
                    f.close();
                    notifyUpdated(t);
                }
            });
            break;
        case JS_SCROLL_TO:
            // Smooth is the default, and opts merge onto it rather than replacing
            // it: passing only an alignment (`#{block => center}`) would otherwise
            // fall back to scrollIntoView's own `behavior: 'auto'` and scroll
            // instantly. An explicit `behavior` still wins.
            withQuery(cmd[1], (t) => t.scrollIntoView({ behavior: 'smooth', ...cmd[2] }));
            break;
        case JS_SET_TITLE:
            document.title = cmd[1];
            break;
        case JS_RELOAD:
            reloadPage();
            break;
        case JS_ON_KEY: {
            const f = cmd[1];
            const lk =
                event && /** @type {any} */ (event).key
                    ? /** @type {any} */ (event).key.toLowerCase()
                    : '';
            if (Array.isArray(f) ? f.includes(lk) : new RegExp(f).test(lk))
                runCommands(el, event, cmd[2], `${prefix}${index}.`);
            break;
        }
        case JS_SET_LOCAL: {
            // Client-owned slot update -- never sent to the server. cmd[3]:
            // absent => closest view (the trigger); a viewId string => that
            // view; true => all views.
            const scope = cmd[3];
            if (scope === true) {
                setAll(cmd[1], cmd[2]);
            } else {
                const viewId = scope ?? resolveTarget(el);
                if (viewId) set(viewId, cmd[1], cmd[2]);
            }
            break;
        }
        case JS_REQUEST_PIP:
            // requestWindow rejects without a user gesture; catch it (like JS_OS)
            // so a server-pushed request_pip is a logged no-op, not an unhandled
            // rejection.
            requestPip(cmd[1], cmd[2] || {}).catch((err) =>
                console.error('[arizona] request_pip failed:', cmd[1], err),
            );
            break;
        case JS_EXIT_PIP:
            exitPip(cmd[1]);
            break;
        case JS_OS: {
            // Native-shell (OS) command -- delegate to the embedding shell's
            // invoke if one is present (Electron/Tauri/...). A plain browser has
            // no `__arizona_os__`, so this is a safe no-op. invoke() is async;
            // log (don't crash) on rejection so a failing OS command is visible.
            const args = cmd.slice(2);
            const r = osHost()?.invoke?.(cmd[1], args);
            r?.catch?.((err) => console.error('[arizona] OS command failed:', cmd[1], args, err));
            break;
        }
    }
}

/**
 * One deferred send's state. An element holds one per (event type, command
 * position), so two push_events in one command list, or `az-input` beside
 * `az-keydown`, each keep their own timer instead of the later one replacing the
 * earlier.
 * @typedef {{
 *   id?: ReturnType<typeof setTimeout>,
 *   pending?: Function|null,
 *   prevKey?: string
 * }} TimerState
 */

/**
 * Per-element timer state, keyed by DOM element. WeakMap so entries are
 * GC'd when elements are removed from the document.
 * @type {WeakMap<Element, {slots: Map<string, TimerState>, eventBound?: boolean, blurBound?: boolean}>}
 */
const _timers = new WeakMap();

/**
 * Three send modes controlled by az-debounce and az-throttle attributes:
 *
 * 1. Immediate -- no attributes: send fires right away.
 *
 * 2. Numeric debounce/throttle -- az-debounce="300" or az-throttle="300":
 *    debounce resets the timer on every event; throttle sends immediately
 *    then suppresses for the interval (trailing send if events arrived).
 *    For keydown throttle, a different key resets the interval so each
 *    distinct key gets through promptly.
 *
 * 3. Event-name debounce -- az-debounce="blur": stores the latest send
 *    but only flushes when the named DOM event fires on the element.
 *    Useful for sending input values only when the field loses focus.
 *
 * For modes 2 and 3, blur auto-flushes pending sends so data isn't lost
 * when the user tabs away or clicks elsewhere.
 *
 * Timing is per (event type, command position), not per element: two commands
 * in one list, or two event types on one element, each keep their own timer,
 * while a repeat at the same position collapses -- including one whose command
 * the server re-rendered mid-window (a changed payload), which is why the slot is
 * the position and not the command's value. A deferred send is dropped when it
 * fires after a new page went on screen or after `disconnect()`: `send` carries
 * the `_navEpoch` of the event, which both move.
 * @param {Element} el
 * @param {Event|KeyboardEvent} event
 * @param {string} prefix index path of the wrapper holding the command
 * @param {number} index the command's position in its list
 * @param {Function} send
 */
function scheduleSend(el, event, prefix, index, send) {
    const debounceAttr = event.type === 'submit' ? '' : el.getAttribute('az-debounce') || '';
    const debounceMs = parseInt(debounceAttr, 10);
    const debounceEvent = Number.isNaN(debounceMs) && debounceAttr !== '' ? debounceAttr : '';
    const throttleMs = parseInt(el.getAttribute('az-throttle') || '', 10);
    // A submit is not debounced: a form's `az-debounce` paces the field events it
    // delegates, and a blur debounce would never send the form's submit at all.
    // `az-throttle` still paces a submit: a second one inside the window becomes its
    // trailing send, and no flush cuts that window short (flushTimer).
    if (!debounceMs && !throttleMs && !debounceEvent) {
        send();
        return;
    }
    let rec = _timers.get(el);
    if (!rec) {
        rec = { slots: new Map() };
        _timers.set(el, rec);
    }
    const slotKey = `${event.type} ${prefix}${index}`;
    let t = rec.slots.get(slotKey);
    if (!t) {
        t = {};
        rec.slots.set(slotKey, t);
    }
    const slot = t;
    // Event-name debounce: just store the latest send, flush on the named event.
    if (debounceEvent) {
        // A timer a former mode armed (the server changed az-debounce) must not
        // send it.
        clearTimeout(slot.id);
        slot.id = undefined;
        replacePending(slot, send);
        if (!rec.eventBound) {
            rec.eventBound = true;
            el.addEventListener(debounceEvent, () => flushTimer(el));
        }
        return;
    }
    if (debounceMs > 0) {
        // Classic debounce: reset timer on every event.
        clearTimeout(slot.id);
        replacePending(slot, send);
        slot.id = setTimeout(() => {
            // The slot's latest: a later raise in another mode may have replaced it.
            const pending = slot.pending;
            slot.id = undefined;
            slot.pending = null;
            pending?.();
        }, debounceMs);
    } else {
        // Throttle: send immediately, suppress duplicates for the interval.
        // For keydown, a different key resets the cooldown so the new key
        // isn't swallowed by the previous key's throttle window.
        if (event.type === 'keydown' && slot.prevKey !== /** @type {KeyboardEvent} */ (event).key) {
            clearTimeout(slot.id);
            slot.id = undefined;
        }
        if (event.type === 'keydown') slot.prevKey = /** @type {KeyboardEvent} */ (event).key;
        replacePending(slot, send);
        if (slot.id) return;
        send();
        slot.pending = null;
        // The tick re-arms itself while events are still arriving, and only goes
        // idle when it finds nothing pending. Clearing the window BEFORE the
        // trailing send instead left the throttle idle the instant that send
        // landed, so the very next event took the leading edge with no gap at
        // all -- on a pointer drag, two sends stamped at the same millisecond,
        // the first already stale when it left.
        const tick = () => {
            const pending = slot.pending;
            slot.pending = null;
            if (pending) {
                pending();
                slot.id = setTimeout(tick, throttleMs);
            } else {
                slot.id = undefined;
            }
        };
        slot.id = setTimeout(tick, throttleMs);
    }
    // Auto-flush on blur so pending data isn't lost when focus leaves.
    if (!rec.blurBound) {
        rec.blurBound = true;
        el.addEventListener('blur', () => flushTimer(el));
    }
}

/**
 * Make `send` the slot's pending send: the one it replaces is never sent, so it lets
 * go of what it held pending (`drop`).
 * @param {{pending?: any}} slot
 * @param {Function} send
 */
function replacePending(slot, send) {
    slot.pending?.drop?.();
    slot.pending = send;
}

/**
 * Immediately send every pending debounced/throttled message for this element.
 * Used by blur auto-flush, an event-name debounce and form submit (to capture
 * in-flight input values).
 *
 * A submit's own slots are never flushed, whichever flush runs: a submit is only
 * ever throttled, so its pending send is a trailing submission its tick delivers
 * on time, and a flush would only clear the window -- letting the next submit
 * out at once. On a form the submit, blur and event-name flushes all reach them.
 * @param {Element} el
 */
export function flushTimer(el) {
    const rec = _timers.get(el);
    if (!rec) return;
    for (const [k, t] of rec.slots) {
        if (k.startsWith('submit ')) continue;
        if (t.id) clearTimeout(t.id);
        const pending = t.pending;
        t.id = undefined;
        t.pending = null;
        if (pending) pending();
    }
}
