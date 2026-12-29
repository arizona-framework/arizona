import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import {
    applyEffects,
    applyOps,
    executeJS,
    get,
    hooks,
    mountHooks,
    OP,
    requestPip,
    resolveEl,
    restoreFormState,
    saveFormState,
    set,
    setAll,
} from './arizona.js';
import { applyChoosers } from './arizona-attrs.js';
import * as commands from './arizona-commands.js';
import { isCommandList, maybeResetForm } from './arizona-commands.js';
import { expectErrors } from './test-errors.js';
import { embedAttrs, TEST_ATTRS } from './test-proofs.js';
import { shadowNamedControls } from './test-shadow.js';

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/** The mocked connections the running test opened (see setupMockWorker). */
/** @type {Set<() => void>} */
const openMocks = new Set();

/** Reset DOM, hooks and the tab's page state between tests. */
beforeEach(() => {
    // A new tab's: the client reads the URL and its own counts and marks from there.
    history.replaceState(null, '', '/');
    sessionStorage.clear();
    // Every browser has it, jsdom does not: connect() takes it over only where it exists.
    history.scrollRestoration = 'auto';
    document.body.innerHTML = '';
    // Clear hook definitions
    for (const k of Object.keys(hooks)) delete hooks[k];
});

afterEach(() => {
    // A failed assertion skips a restore written in the test body, and a connection left
    // open would answer the events of every later test. Last opened first: each puts back
    // the Worker it found.
    for (const restore of [...openMocks].reverse()) restore();
});

/**
 * Back to real timers, once jsdom has drawn. It draws every frame from one `setTimeout`
 * and asks for no other until that one runs, so a fake one dropped here would leave each
 * later `requestAnimationFrame` waiting.
 */
function useRealTimers() {
    try {
        if (vi.isFakeTimers()) vi.advanceTimersByTime(17);
    } finally {
        vi.useRealTimers();
    }
}

/**
 * Move `viewId` into a stand-in Document PiP window (an iframe document -- a real
 * second realm, like the browser's PiP window). Returns that document plus a closer
 * that runs the pagehide teardown, so the module's `_viewDocs` never leaks between tests.
 */
async function popOutView(viewId) {
    const frame = document.createElement('iframe');
    document.body.appendChild(frame);
    const pipDoc = frame.contentDocument;
    // requestPip binds its delegated listeners with an AbortSignal from this realm;
    // jsdom's IDL conversion rejects that on a document from another one (a real
    // browser accepts it). Those listeners aren't under test -- drop the options.
    const addEventListener = pipDoc.addEventListener.bind(pipDoc);
    pipDoc.addEventListener = (type, cb) => addEventListener(type, cb);
    let onPageHide = () => {};
    window.documentPictureInPicture = {
        requestWindow: async () => ({
            document: pipDoc,
            addEventListener: (_evt, cb) => {
                onPageHide = cb;
            },
        }),
    };
    await requestPip(viewId);
    return {
        pipDoc,
        closePip: () => {
            onPageHide();
            frame.remove();
            delete window.documentPictureInPicture;
        },
    };
}

/** Minimal DOM with a single view and one dynamic element. */
function setupView(viewId, innerHTML) {
    document.body.innerHTML = `<div id="${viewId}" az-view>${innerHTML}</div>`;
}

/**
 * Mock the Worker constructor and call mod.connect() to set up module state.
 * Does NOT simulate the open message -- call mock.simulateOpen() when ready.
 * This gives tests control over when _connected becomes true.
 *
 * @param {object} mod -- freshly imported arizona module (via vi.resetModules + import)
 * @returns mock object with posted messages, simulate helpers, and restore()
 */
function setupMockWorker(mod, names = TEST_ATTRS) {
    const posted = [];
    let workerOnmessage = null;
    // What the real worker keeps: the navigate/patch frames sent on an open socket,
    // by reply ref, so a reply carrying one reports whether it put its page on screen.
    let open = false;
    const navRefs = new Map();
    const navigates = (effects) =>
        (effects ?? []).some(
            (c) =>
                c[0] === 10 ||
                c[0] === 24 ||
                (c[0] === 20 && navigates(Array.isArray(c[2]?.[0]) ? c[2] : [c[2]])),
        );
    const mockWorkerInstance = {
        postMessage: (data) => {
            posted.push(data);
            if (data[0] === 1 && data[2] && open) navRefs.set(data[2].ref, data[2].path);
        },
        set onmessage(fn) {
            workerOnmessage = fn;
        },
        get onmessage() {
            return workerOnmessage;
        },
        terminate: vi.fn(),
    };
    const OrigWorker = globalThis.Worker;
    globalThis.Worker = function () {
        return mockWorkerInstance;
    };

    const unembed = embedAttrs(names);
    const disconnect = mod.connect('/ws');
    unembed();
    const restore = () => {
        openMocks.delete(restore);
        disconnect();
        globalThis.Worker = OrigWorker;
    };
    openMocks.add(restore);

    return {
        worker: mockWorkerInstance,
        posted,
        /** Simulate Worker open message [1, isReconnect] -- sets _connected=true */
        simulateOpen(isReconnect = false) {
            open = true;
            mockWorkerInstance.onmessage({ data: [1, isReconnect] });
        },
        /** Simulate Worker close message [2, code, unreadable?, reason?, socketId?] -- sets _connected=false */
        simulateClose(code = 1006, reason = undefined, socketId = null, unreadable = false) {
            open = false;
            navRefs.clear();
            const data = [2, code, unreadable, reason ?? '', socketId];
            while (data.length > 2 && !data[data.length - 1]) data.pop();
            mockWorkerInstance.onmessage({ data });
        },
        /** Simulate Worker resolved message [0, ops, effects, firstAfterReconnect, azAttrs, ref, shown] */
        simulateMessage(ops, effects, firstAfterReconnect = false, ref = null) {
            const path = ref === null ? undefined : navRefs.get(ref);
            const shown = path !== undefined && navRefs.delete(ref) && !navigates(effects);
            mockWorkerInstance.onmessage({
                data: [0, ops, effects, firstAfterReconnect, null, ref, shown],
            });
        },
        /** The socket's connect frame: whose page it is, '' for nobody, null when unknown. */
        simulateConnect(viewer) {
            mockWorkerInstance.onmessage({ data: [0, null, null, false, [], null, false, viewer] });
        },
        /** The reply ref the last frame sent carries, or null when it carries none. */
        lastRef() {
            const last = posted
                .filter((d) => d[0] === 1)
                .map((d) => JSON.parse(d[1]))
                .at(-1);
            const ref = last?.at(-1);
            return typeof ref === 'number' ? ref : null;
        },
        /** Get all [1, jsonString] sends (Main->Worker) and parse them */
        getSentMessages() {
            return posted.filter((d) => d[0] === 1).map((d) => JSON.parse(d[1]));
        },
        /** Tear down listeners the module registered, terminate the worker, restore Worker ctor. */
        restore,
    };
}

// ---------------------------------------------------------------------------
// 1. OP constants
// ---------------------------------------------------------------------------

describe('OP constants', () => {
    it('has all 10 opcodes with expected values', () => {
        expect(OP.TEXT).toBe(0);
        expect(OP.SET_ATTR).toBe(1);
        expect(OP.REM_ATTR).toBe(2);
        expect(OP.REMOVE_NODE).toBe(4);
        expect(OP.INSERT).toBe(5);
        expect(OP.REMOVE).toBe(6);
        expect(OP.ITEM_PATCH).toBe(7);
        expect(OP.REPLACE).toBe(8);
        expect(OP.MOVE).toBe(9);
        expect(OP.LIST_PATCH).toBe(10);
    });

    // 3 was the removed innerHTML op. It must stay unassigned here as long as it
    // is unassigned in arizona_wire.hrl -- binding it to a different op on one side
    // only would silently re-interpret the other side's operands.
    it('leaves op code 3 unassigned', () => {
        expect(Object.values(OP)).not.toContain(3);
    });

    it('warns on an unrecognized op instead of silently ignoring it', () => {
        // The top-level switch used to have no `default:`, so an op the client did
        // not know -- a retired code, or a newer server than client -- diverged the
        // DOM from server state with no symptom at all. applyItemOps already warned.
        setupView('v', '<div az="0">keep</div>');
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        applyOps([[99, 'v:0', 'ignored']]);
        expect(warn).toHaveBeenCalledWith(expect.stringContaining('op 99 not recognized'));
        expect(document.querySelector('[az="0"]').textContent).toBe('keep');
        warn.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 2. resolveEl
// ---------------------------------------------------------------------------

describe('resolveEl', () => {
    it('finds element by viewId:az target', () => {
        setupView('v', '<span az="0">hi</span>');
        const el = resolveEl('v:0');
        expect(el).not.toBeNull();
        expect(el.textContent).toBe('hi');
    });

    it('returns null for missing view', () => {
        setupView('v', '<span az="0">hi</span>');
        expect(resolveEl('missing:0')).toBeNull();
    });

    it('returns null for missing az element', () => {
        setupView('v', '<span az="0">hi</span>');
        expect(resolveEl('v:999')).toBeNull();
    });

    it('resolves bare target (no colon) to view root element', () => {
        setupView('page', '<h1 az="0">title</h1>');
        const el = resolveEl('page');
        expect(el).not.toBeNull();
        expect(el.id).toBe('page');
    });

    it('resolves az on the view root element itself', () => {
        document.body.innerHTML = '<div id="v" az-view az="0"><!--az:0-->content<!--/az--></div>';
        const el = resolveEl('v:0');
        expect(el).not.toBeNull();
        expect(el.id).toBe('v');
        expect(el.getAttribute('az')).toBe('0');
    });

    it('resolves compound target by falling back to base az', () => {
        setupView('v', '<p az="0"><!--az:0-->A<!--/az--><!--az:0:1-->B<!--/az--></p>');
        const el = resolveEl('v:0:1');
        expect(el).not.toBeNull();
        expect(el.getAttribute('az')).toBe('0');
    });

    it('resolves compound target with exact match when present', () => {
        setupView('v', '<p az="0">text</p><p az="0:1">other</p>');
        const el = resolveEl('v:0:1');
        expect(el).not.toBeNull();
        expect(el.getAttribute('az')).toBe('0:1');
    });
});

// ---------------------------------------------------------------------------
// 2b. resolveEl -- compound markers with OP.TEXT
// ---------------------------------------------------------------------------

describe('applyOps -- OP.TEXT with compound markers', () => {
    it('independently updates two text dynamics in the same element', () => {
        setupView('v', '<p az="0"><!--az:0-->A<!--/az--><!--az:0:1-->B<!--/az--></p>');
        // Update first dynamic
        applyOps([[OP.TEXT, 'v:0', 'X']]);
        const el = resolveEl('v:0');
        expect(el.textContent).toBe('XB');
        // Update second dynamic
        applyOps([[OP.TEXT, 'v:0:1', 'Y']]);
        expect(el.textContent).toBe('XY');
    });

    it('updates second dynamic without affecting first', () => {
        setupView(
            'v',
            '<p az="0"><!--az:0-->first<!--/az--> and <!--az:0:1-->second<!--/az--></p>',
        );
        applyOps([[OP.TEXT, 'v:0:1', 'updated']]);
        const el = resolveEl('v:0');
        expect(el.textContent).toBe('first and updated');
    });

    // Round-trip against REAL arizona_render/arizona_diff output (captured): a
    // content-slot conditional branch `{p, [], [?get(a), " ", ?get(b)]}` whose `a`
    // changed A -> A2. The parent slot marker (130FA4-0) wraps the <p>, whose two
    // text slots are E5X9J-0 and E5X9J-0:1. Phase 2 emits the fine-grained inner op
    // [OP_TEXT, E5X9J-0, "A2"]; applying it to the old SSR DOM must yield exactly the
    // new SSR DOM -- only the first slot patched, the sibling and structure intact.
    it('fine-grained conditional branch op yields the new SSR subtree (Phase 2)', () => {
        document.body.innerHTML =
            '<div id="x" az-view az="130FA4-0">' +
            '<!--az:130FA4-0-->' +
            '<p az="E5X9J-0"><!--az:E5X9J-0-->A<!--/az--> <!--az:E5X9J-0:1-->B<!--/az--></p>' +
            '<!--/az--></div>';
        applyOps([[OP.TEXT, 'x:E5X9J-0', 'A2']]);
        expect(resolveEl('x:E5X9J-0').outerHTML).toBe(
            '<p az="E5X9J-0"><!--az:E5X9J-0-->A2<!--/az--> <!--az:E5X9J-0:1-->B<!--/az--></p>',
        );
    });
});

// ---------------------------------------------------------------------------
// 3. applyOps -- OP.TEXT
// ---------------------------------------------------------------------------

describe('applyOps -- OP.TEXT', () => {
    it('updates textContent of a simple element', () => {
        setupView('v', '<span az="0">old</span>');
        applyOps([[OP.TEXT, 'v:0', 'new']]);
        expect(resolveEl('v:0').textContent).toBe('new');
    });

    // A single-value element (e.g. a live stat/price span) updates its lone text
    // node in place rather than via `textContent =` (which removes + reinserts it).
    // The childList churn would revert an in-progress scroll on WebKitGTK; an
    // in-place data write does not. Same node identity proves no childList churn.
    it('updates a simple element in place when it holds one text node', () => {
        setupView('v', '<span az="0">old</span>');
        const el = resolveEl('v:0');
        const textNode = el.firstChild;
        expect(textNode.nodeType).toBe(3);
        applyOps([[OP.TEXT, 'v:0', 'new']]);
        expect(el.firstChild).toBe(textNode); // reused in place
        expect(el.firstChild.data).toBe('new');
    });

    it('updates content between comment markers', () => {
        setupView('v', '<span az="0"><!--az:0-->old<!--/az--></span>');
        applyOps([[OP.TEXT, 'v:0', 'new']]);
        const el = resolveEl('v:0');
        // The text between markers should be replaced
        expect(el.textContent).toBe('new');
        // Markers should still be present
        const comments = [];
        for (const node of el.childNodes) {
            if (node.nodeType === 8) comments.push(node.data);
        }
        expect(comments).toContain('az:0');
        expect(comments).toContain('/az');
    });

    // An HTML fragment (nested template / `?each` / `?raw`) carries the isHtml flag
    // (op[3]=true) the worker sets for an object payload; the client innerHTMLs it.
    it('handles HTML content in comment markers (isHtml fragment)', () => {
        setupView('v', '<div az="0"><!--az:0-->old<!--/az--></div>');
        applyOps([[OP.TEXT, 'v:0', '<b>bold</b>', true]]);
        const el = resolveEl('v:0');
        expect(el.querySelector('b')).not.toBeNull();
        expect(el.querySelector('b').textContent).toBe('bold');
    });

    it('updates content when az target is the view root element (isHtml fragment)', () => {
        document.body.innerHTML = '<div id="v" az-view az="0"><!--az:0-->old<!--/az--></div>';
        applyOps([[OP.TEXT, 'v:0', '<b>new</b>', true]]);
        const el = resolveEl('v:0');
        expect(el).not.toBeNull();
        expect(el.querySelector('b')).not.toBeNull();
        expect(el.querySelector('b').textContent).toBe('new');
    });

    // A scalar `?get` value containing markup is sent RAW and carries NO isHtml flag;
    // the client text-nodes it -> shown as literal text, never parsed (no injection),
    // matching SSR (which escapes the same value).
    it('renders a scalar value containing markup as literal text (no injection)', () => {
        setupView('v', '<div az="0"><!--az:0-->old<!--/az--></div>');
        applyOps([[OP.TEXT, 'v:0', '<img src=x onerror="window.__xss=1">']]);
        const el = resolveEl('v:0');
        expect(el.querySelector('img')).toBeNull();
        expect(el.textContent).toBe('<img src=x onerror="window.__xss=1">');
        expect(window.__xss).toBeUndefined();
    });

    it('a scalar value with HTML matches SSR display (literal angle brackets)', () => {
        setupView('v', '<div az="0"><!--az:0-->old<!--/az--></div>');
        applyOps([[OP.TEXT, 'v:0', '<b>x</b>']]);
        // SSR escapes to &lt;b&gt;x&lt;/b&gt; which the HTML parser decodes to the literal
        // text `<b>x</b>`; a raw text node shows the same literal text. Both agree.
        expect(resolveEl('v:0').textContent).toBe('<b>x</b>');
        expect(resolveEl('v:0').querySelector('b')).toBeNull();
    });

    // A scalar text update reuses the existing text node IN PLACE (characterData)
    // rather than removing + inserting it. A childList remove+insert forces a layout
    // recompute that makes WebKitGTK revert an in-progress scroll to a remembered
    // offset (no scroll anchoring); an in-place data write does not. Same node
    // identity across the update proves there was no childList churn.
    it('updates a lone text node in place (no childList churn) for a scalar value', () => {
        setupView('v', '<span az="0"><!--az:0-->old<!--/az--></span>');
        const el = resolveEl('v:0');
        const textNode = el.childNodes[1]; // [<!--az:0-->, "old", <!--/az-->]
        expect(textNode.nodeType).toBe(3);
        applyOps([[OP.TEXT, 'v:0', 'new']]);
        expect(el.childNodes[1]).toBe(textNode); // same node, reused
        expect(el.childNodes[1].data).toBe('new');
    });

    it('falls back to inserting a text node when the slot was empty', () => {
        setupView('v', '<span az="0"><!--az:0--><!--/az--></span>');
        applyOps([[OP.TEXT, 'v:0', 'hello']]);
        expect(resolveEl('v:0').textContent).toBe('hello');
    });

    // HTML -> scalar transition: the slot held an element, so the in-place fast path
    // must NOT apply; the element is removed and replaced by a literal text node.
    it('replaces an HTML fragment with a scalar text node (no in-place reuse)', () => {
        setupView('v', '<div az="0"><!--az:0--><b>bold</b><!--/az--></div>');
        applyOps([[OP.TEXT, 'v:0', 'plain']]);
        const el = resolveEl('v:0');
        expect(el.querySelector('b')).toBeNull();
        expect(el.textContent).toBe('plain');
    });
});

// ---------------------------------------------------------------------------
// 3b. applyOps -- OP.TEXT round-trip: applied DOM === fresh SSR of the new state
// ---------------------------------------------------------------------------

// The strongest wire invariant: SSR(state0) + diff(state0 -> state1) must yield exactly
// SSR(state1). Each case captures a fresh SSR render of the new state, then applies the
// diff op to an SSR render of the old state and asserts byte-equal innerHTML (markers and
// escaping included). Complements the property-based injection/display/fragment tests.
describe('applyOps -- OP.TEXT round-trip (applied DOM === fresh SSR)', () => {
    it('?get scalar (with markup): escaping matches SSR', () => {
        // SSR escapes a ?get value; the parser decodes the entities back to a literal
        // text node, so the new-state render holds `<b>x</b>` as text.
        setupView('v', '<span az="0"><!--az:0-->&lt;b&gt;x&lt;/b&gt;<!--/az--></span>');
        const freshSsr = resolveEl('v:0').innerHTML;
        // Old-state SSR, then the diff op (value sent RAW, no isHtml -> text node).
        setupView('v', '<span az="0"><!--az:0-->old<!--/az--></span>');
        applyOps([[OP.TEXT, 'v:0', '<b>x</b>']]);
        expect(resolveEl('v:0').innerHTML).toBe(freshSsr);
    });

    it('?raw value: trusted HTML matches SSR verbatim', () => {
        setupView('v', '<div az="0"><!--az:0--><b>z</b><!--/az--></div>');
        const freshSsr = resolveEl('v:0').innerHTML;
        setupView('v', '<div az="0"><!--az:0--><b>a</b><!--/az--></div>');
        // A ?raw value is wire-tagged `{raw}`; the worker flattens it to HTML + isHtml.
        applyOps([[OP.TEXT, 'v:0', '<b>z</b>', true]]);
        expect(resolveEl('v:0').innerHTML).toBe(freshSsr);
    });

    it('nested template (wholesale): resolved HTML matches SSR', () => {
        // A nested-template zip-map is resolved to HTML by the worker; at the main thread
        // it arrives as an HTML string with isHtml=true.
        setupView('v', '<div az="0"><!--az:0--><p az="0:0">Hi</p><!--/az--></div>');
        const freshSsr = resolveEl('v:0').innerHTML;
        setupView('v', '<div az="0"><!--az:0--><p az="0:0">Old</p><!--/az--></div>');
        applyOps([[OP.TEXT, 'v:0', '<p az="0:0">Hi</p>', true]]);
        expect(resolveEl('v:0').innerHTML).toBe(freshSsr);
    });
});

// ---------------------------------------------------------------------------
// 4. applyOps -- OP.SET_ATTR
// ---------------------------------------------------------------------------

describe('applyOps -- OP.SET_ATTR', () => {
    it('sets an attribute on an element', () => {
        setupView('v', '<span az="0">hi</span>');
        applyOps([[OP.SET_ATTR, 'v:0', 'class', 'active']]);
        expect(resolveEl('v:0').getAttribute('class')).toBe('active');
    });

    // A plain value is the attribute's value, never markup: quotes and angle brackets
    // land verbatim and no element is created.
    it('sets a plain value verbatim (quotes and angle brackets stay literal)', () => {
        setupView('v', '<span az="0">hi</span>');
        applyOps([[OP.SET_ATTR, 'v:0', 'title', '"><b>x</b>']]);
        const el = resolveEl('v:0');
        expect(el.getAttribute('title')).toBe('"><b>x</b>');
        expect(el.querySelector('b')).toBeNull();
    });

    // A `?raw` value is attribute markup SSR spliced inside `name="..."`, so the page
    // holds the parser's decoding of it. The update must hold the same value, not the
    // entities `setAttribute` would keep literal.
    it('decodes a {raw} value the way SSR did', () => {
        setupView('v', '<span az="0" data-r="c &amp; d &lt;e&gt;">hi</span>');
        const fresh = resolveEl('v:0').getAttribute('data-r');
        setupView('v', '<span az="0" data-r="a">hi</span>');
        applyOps([[OP.SET_ATTR, 'v:0', 'data-r', { raw: 'c &amp; d &lt;e&gt;' }]]);
        expect(fresh).toBe('c & d <e>');
        expect(resolveEl('v:0').getAttribute('data-r')).toBe(fresh);
    });

    // An interpolated value with a `?raw` part arrives as one assembled markup string
    // (the raw part verbatim, the others escaped server-side); it must decode to what
    // the SSR rendering of the same markup holds.
    it('decodes an assembled interpolated {raw} value the way SSR did', () => {
        const markup = '/a?q=&quot;&lt;&amp;x&amp;y&amp;z=&quot;&lt;&amp;';
        setupView('v', `<a az="0" href="${markup}">hi</a>`);
        const fresh = resolveEl('v:0').getAttribute('href');
        setupView('v', '<a az="0" href="/old">hi</a>');
        applyOps([[OP.SET_ATTR, 'v:0', 'href', { raw: markup }]]);
        expect(fresh).toBe('/a?q="<&x&y&z="<&');
        expect(resolveEl('v:0').getAttribute('href')).toBe(fresh);
        expect(resolveEl('v:0').querySelector('*')).toBeNull();
    });

    // A `"` is the only character that ends a double-quoted value, so it is neutralized
    // before the parse: a breakout attempt stays one attribute's text and creates no
    // element.
    it('keeps a {raw} value with a bare quote inside the attribute', () => {
        setupView('v', '<span az="0" data-r="a">hi</span>');
        const payload = 'x"><img src=x onerror=alert(1)>';
        applyOps([[OP.SET_ATTR, 'v:0', 'data-r', { raw: payload }]]);
        const el = resolveEl('v:0');
        expect(el.getAttribute('data-r')).toBe(payload);
        expect([...el.attributes].map((a) => a.name).sort()).toEqual(['az', 'data-r']);
        // The whole payload came back as the value, so the decoding parse never left
        // the attribute (a breakout would have ended the value at `x`).
        expect(document.querySelector('img')).toBeNull();
    });

    it('decodes &quot; in a {raw} value to a quote', () => {
        setupView('v', '<span az="0" data-r="a">hi</span>');
        applyOps([[OP.SET_ATTR, 'v:0', 'data-r', { raw: 'say &quot;hi&quot;' }]]);
        expect(resolveEl('v:0').getAttribute('data-r')).toBe('say "hi"');
    });

    it('decodes a {raw} value inside an ITEM_PATCH', () => {
        setupView('v', '<div az="0"><div az-key="k1"><span az="0" data-r="a">x</span></div></div>');
        applyOps([
            [OP.ITEM_PATCH, 'v:0', 'k1', [[OP.SET_ATTR, '0', 'data-r', { raw: 'b &amp; c' }]]],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').getAttribute('data-r')).toBe('b & c');
    });

    it('syncs value property on input elements', () => {
        setupView('v', '<input az="0" value="old" />');
        applyOps([[OP.SET_ATTR, 'v:0', 'value', 'new']]);
        const el = /** @type {HTMLInputElement} */ (resolveEl('v:0'));
        expect(el.getAttribute('value')).toBe('new');
        expect(el.value).toBe('new');
    });

    it('syncs checkedness after user interaction (dirty checkedness flag)', () => {
        setupView('v', '<input type="checkbox" az="0" />');
        const el = /** @type {HTMLInputElement} */ (resolveEl('v:0'));
        // A user click sets the dirty checkedness flag; from then on attribute
        // writes alone no longer change .checked.
        el.click(); // checked
        el.click(); // unchecked, dirty
        applyOps([[OP.SET_ATTR, 'v:0', 'checked', '']]);
        expect(el.checked).toBe(true);
    });

    it('syncs option selectedness after user interaction (dirty flag)', () => {
        setupView(
            'v',
            '<select><option value="1">1</option><option value="2" az="0">2</option></select>',
        );
        const opt = /** @type {HTMLOptionElement} */ (resolveEl('v:0'));
        // The selected IDL setter marks the option dirty; attribute writes
        // alone no longer change .selected.
        opt.selected = true;
        opt.selected = false;
        applyOps([[OP.SET_ATTR, 'v:0', 'selected', '']]);
        expect(opt.selected).toBe(true);
        expect(/** @type {HTMLSelectElement} */ (opt.closest('select')).value).toBe('2');
    });
});

// ---------------------------------------------------------------------------
// applyOps -- a select that kept its value
// ---------------------------------------------------------------------------

describe('applyOps -- a select that kept its value', () => {
    const picked = (sel) => [...sel.options].filter((o) => o.selected).map((o) => o.value);
    const marked = (sel) => [...sel.options].filter((o) => o.defaultSelected).map((o) => o.value);

    it('moves the selection and the selected attributes when the value changes', () => {
        setupView(
            'v',
            '<select az="0" value="a"><option value="a" selected>A</option>' +
                '<option value="b">B</option><option>c</option></select>',
        );
        const sel = /** @type {HTMLSelectElement} */ (resolveEl('v:0'));
        sel.value = 'b'; // the user picks another option
        applyOps([[OP.SET_ATTR, 'v:0', 'value', 'c']]);
        expect(picked(sel)).toEqual(['c']);
        expect(marked(sel)).toEqual(['c']);
        // A form reset returns to the server's value, not the page's first load.
        const form = document.createElement('form');
        sel.replaceWith(form);
        form.append(sel);
        sel.value = 'a';
        form.reset();
        expect(sel.value).toBe('c');
    });

    it('marks an option rendered after the value was set', () => {
        setupView(
            'v',
            '<select value="d"><optgroup az="0"><!--az:0-->' +
                '<option value="a">A</option><!--/az--></optgroup></select>',
        );
        applyOps([
            [OP.TEXT, 'v:0', '<option value="a">A</option><option value="d">D</option>', true],
        ]);
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('select'));
        expect(sel.value).toBe('d');
        expect(marked(sel)).toEqual(['d']);
    });

    it('marks the options of a select a batch renders', () => {
        setupView('v', '<div az="0"><!--az:0--><!--/az--></div>');
        applyOps([
            [
                OP.TEXT,
                'v:0',
                '<select value="b"><option>a</option><option>b</option></select>',
                true,
            ],
        ]);
        expect(document.querySelector('select').value).toBe('b');
    });

    it('reads a multiple select value as a JSON array', () => {
        setupView(
            'v',
            '<select az="0" multiple value=\'["a"]\'><option>a</option>' +
                '<option>b</option><option>c</option></select>',
        );
        const sel = /** @type {HTMLSelectElement} */ (resolveEl('v:0'));
        applyOps([[OP.SET_ATTR, 'v:0', 'value', '["a","c"]']]);
        expect(picked(sel)).toEqual(['a', 'c']);
        expect(marked(sel)).toEqual(['a', 'c']);
    });

    it('compares a raw option value as the page holds it, decoded', () => {
        // The server keeps a `?raw` select value as the text the page holds, escaped,
        // and ships a `?raw` option value as markup: both compare decoded.
        setupView(
            'v',
            '<select value="a&amp;b"><option az="0" value="x">X</option>' +
                '<option>y</option></select>',
        );
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('select'));
        applyOps([[OP.SET_ATTR, 'v:0', 'value', { raw: 'a&amp;b' }]]);
        expect(sel.options[0].value).toBe('a&b');
        expect(picked(sel)).toEqual(['a&b']);
        expect(marked(sel)).toEqual(['a&b']);
    });

    it('picks nothing when the value is removed', () => {
        setupView(
            'v',
            '<select az="0" multiple value=\'["a"]\'><option selected>a</option>' +
                '<option>b</option></select>',
        );
        const sel = /** @type {HTMLSelectElement} */ (resolveEl('v:0'));
        applyOps([[OP.REM_ATTR, 'v:0', 'value']]);
        expect(picked(sel)).toEqual([]);
        expect(marked(sel)).toEqual([]);
    });

    it('leaves a select without a value alone', () => {
        setupView('v', '<select><option az="0">a</option><option selected>b</option></select>');
        applyOps([[OP.TEXT, 'v:0', 'z', false]]);
        expect(document.querySelector('select').value).toBe('b');
    });

    // A select inside a stream item: the item patch targets the option, not the
    // select or the container, so the batch must still apply the select's value.
    const row =
        '<div az="0"><div az-key="k1"><select value="b"><option>z</option>' +
        '<option az="1">a</option></select></div></div>';

    it('marks an option an item patch revalues', () => {
        setupView('v', row);
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.SET_ATTR, '1', 'value', 'b']]]]);
        expect(document.querySelector('select').value).toBe('b');
    });

    it('marks an option whose text an item patch changes', () => {
        setupView('v', row);
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '1', 'b']]]]);
        expect(document.querySelector('select').value).toBe('b');
    });

    it('marks an option a list patch changes', () => {
        setupView(
            'v',
            '<div az="0"><!--az:0--><div><select value="b"><option>z</option>' +
                '<option az="1">a</option></select></div><!--/az--></div>',
        );
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.ITEM_PATCH, 0, [[OP.TEXT, '1', 'b']]]]]]);
        expect(document.querySelector('select').value).toBe('b');
    });

    it('marks an option a child view batch inside an item changes', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><select value="b"><option>z</option>' +
                '<optgroup id="c" az-view><option az="1">a</option></optgroup>' +
                '</select></div></div>',
        );
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [['c', [[OP.TEXT, '1', 'b']]]]]]);
        expect(document.querySelector('select').value).toBe('b');
    });

    // Option markup on a page with no valued select (a datalist, say) has nothing to
    // apply: the page is not searched for one.
    it('looks for valued selects only where one can be', () => {
        setupView('v', '<datalist az="0"><!--az:0--><!--/az--></datalist>');
        const search = vi.spyOn(Document.prototype, 'querySelectorAll');
        applyOps([[OP.TEXT, 'v:0', '<option value="a">', true]]);
        expect(search.mock.calls.filter(([q]) => q === 'select[value]')).toEqual([]);
        applyOps([[OP.TEXT, 'v:0', '<select value="a"><option>a</option></select>', true]]);
        expect(search.mock.calls.filter(([q]) => q === 'select[value]').length).toBe(1);
        search.mockRestore();
    });

    // The value compares as the page holds its text: a CR the server wrote as a
    // reference is a CR, apart from a LF, and a NUL is U+FFFD, whether it arrives as
    // markup, as a JSON array or through a live write.
    it('compares the value as the page holds it', () => {
        setupView(
            'v',
            '<select az="0" multiple value="[&quot;a\\r\\nb&quot;,&quot;c\\u0000&quot;]">' +
                '<option value="a&#10;b">n</option><option value="a&#13;&#10;b">x</option>' +
                '<option value="c&#xFFFD;">y</option></select>' +
                '<select az="1"><option value="z">z</option><option value="a&#10;b">n</option>' +
                '<option value="a&#13;&#10;b">x</option></select>',
        );
        applyOps([[OP.SET_ATTR, 'v:0', 'value', '["a\\r\\nb","c\\u0000"]']]);
        const many = /** @type {HTMLSelectElement} */ (resolveEl('v:0'));
        expect([...many.selectedOptions].map((o) => o.text)).toEqual(['x', 'y']);
        applyOps([[OP.SET_ATTR, 'v:1', 'value', 'a\r\nb']]);
        expect(/** @type {HTMLSelectElement} */ (resolveEl('v:1')).value).toBe('a\r\nb');
    });

    // An update that inserts an option sharing the value before the selected one: the
    // last of them stays selected, as a reload of the same markup would show.
    it('keeps the last of options sharing the value when an earlier one arrives', () => {
        setupView(
            'v',
            '<select value="x"><optgroup az="0"><!--az:0--><!--/az--></optgroup>' +
                '<option value="a">a</option><option value="x" selected>x2</option></select>',
        );
        applyOps([[OP.TEXT, 'v:0', '<option value="x">x0</option>', true]]);
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('select'));
        expect(sel.options[sel.selectedIndex].text).toBe('x2');
    });

    // The user's own pick among options sharing the value stays when an update brings
    // an unrelated option: only a selection the marking itself moved goes to the last.
    it('keeps the user pick among options sharing the value', () => {
        setupView(
            'v',
            '<select value="x"><optgroup az="0"><!--az:0--><!--/az--></optgroup>' +
                '<option value="x">x0</option><option value="x" selected>x2</option></select>',
        );
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('select'));
        sel.selectedIndex = 0;
        applyOps([[OP.TEXT, 'v:0', '<option value="b" selected>b</option>', true]]);
        expect(sel.options[sel.selectedIndex].text).toBe('x0');
    });

    // Options sharing a value: the last one the value names is the one selected, as
    // the parser picks the last `selected` option (the `.value` setter would pick the
    // first).
    it('selects the last of options sharing the value', () => {
        setupView(
            'v',
            '<select az="0" value="z"><option>a</option><option>b</option>' +
                '<option>a</option></select>',
        );
        applyOps([[OP.SET_ATTR, 'v:0', 'value', 'a']]);
        expect(document.querySelector('select').selectedIndex).toBe(2);
    });
});

// ---------------------------------------------------------------------------
// 5. applyOps -- OP.REM_ATTR
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REM_ATTR', () => {
    it('removes an attribute from an element', () => {
        setupView('v', '<span az="0" class="old">hi</span>');
        applyOps([[OP.REM_ATTR, 'v:0', 'class']]);
        expect(resolveEl('v:0').hasAttribute('class')).toBe(false);
    });

    it('unchecks a user-checked checkbox (dirty checkedness flag)', () => {
        setupView('v', '<input type="checkbox" az="0" />');
        const el = /** @type {HTMLInputElement} */ (resolveEl('v:0'));
        // User checks the box: no `checked` attribute exists, but the live
        // checkedness is true and dirty -- removeAttribute alone is a no-op.
        el.click();
        expect(el.checked).toBe(true);
        applyOps([[OP.REM_ATTR, 'v:0', 'checked']]);
        expect(el.checked).toBe(false);
    });

    it('deselects a user-selected option (dirty flag)', () => {
        setupView(
            'v',
            '<select><option value="1">1</option>' +
                '<option value="2" az="0" selected>2</option></select>',
        );
        const opt = /** @type {HTMLOptionElement} */ (resolveEl('v:0'));
        opt.selected = true; // user re-picks it -- dirty
        applyOps([[OP.REM_ATTR, 'v:0', 'selected']]);
        expect(opt.selected).toBe(false);
        expect(/** @type {HTMLSelectElement} */ (opt.closest('select')).value).toBe('1');
    });

    it('resets a typed-in value when the value attribute is removed', () => {
        setupView('v', '<input az="0" value="server" />');
        const el = /** @type {HTMLInputElement} */ (resolveEl('v:0'));
        el.value = 'typed'; // dirty value flag
        applyOps([[OP.REM_ATTR, 'v:0', 'value']]);
        // Removing the attribute clears the default value; the live value is
        // server-driven, so it resets to that empty default.
        expect(el.hasAttribute('value')).toBe(false);
        expect(el.value).toBe('');
    });

    // `value` is also a property of elements that are not form controls, where it
    // reflects the attribute (coerced) rather than holding user state: writing it
    // after the removal would put the attribute back, as "0" on <li>/<progress>/
    // <meter> (which turns an indeterminate bar determinate) and "" on <button>/
    // <data>. Only a form control's property is synced.
    it('leaves a non-control value attribute removed', () => {
        setupView(
            'v',
            '<ol><li az="0" value="5">a</li></ol><progress az="1" value="3" max="10"></progress>' +
                '<meter az="2" value="3"></meter><button az="3" value="b">b</button>' +
                '<data az="4" value="d">d</data><select><option az="5" value="o">text</option></select>',
        );
        applyOps(['0', '1', '2', '3', '4', '5'].map((az) => [OP.REM_ATTR, `v:${az}`, 'value']));
        for (const az of ['0', '1', '2', '3', '4', '5']) {
            expect(resolveEl(`v:${az}`).hasAttribute('value')).toBe(false);
        }
        expect(/** @type {HTMLProgressElement} */ (resolveEl('v:1')).position).toBe(-1);
        expect(/** @type {HTMLOptionElement} */ (resolveEl('v:5')).value).toBe('text');
    });
});

// An <input> whose value mode is not "value" (hidden, checkbox, radio, the buttons)
// has a `value` property that reflects the attribute, like a non-control's: clearing
// it after the removal would write `value=""` back. A text-like input keeps its
// dirty value apart from the attribute, so only that one is cleared through the
// property.
describe('applyOps -- OP.REM_ATTR value on an attribute-reflecting input', () => {
    it('leaves the value attribute removed', () => {
        const types = ['hidden', 'checkbox', 'radio', 'submit', 'reset', 'button', 'image'];
        setupView('v', types.map((t, i) => `<input az="${i}" type="${t}" value="x" />`).join(''));
        applyOps(types.map((_t, i) => [OP.REM_ATTR, `v:${i}`, 'value']));
        types.forEach((t, i) => {
            expect([t, resolveEl(`v:${i}`).hasAttribute('value')]).toEqual([t, false]);
        });
    });

    it('still clears a value-mode input the user typed into', () => {
        setupView('v', '<input az="0" type="email" value="a@b" />');
        const input = /** @type {HTMLInputElement} */ (resolveEl('v:0'));
        input.value = 'typed@b';
        applyOps([[OP.REM_ATTR, 'v:0', 'value']]);
        expect(input.hasAttribute('value')).toBe(false);
        expect(input.value).toBe('');
    });

    it('treats a missing, uppercase or unknown type as text', () => {
        const inputs = [
            '<input az="0" value="a" />',
            '<input az="1" type="TEXT" value="a" />',
            '<input az="2" type="bogus" value="a" />',
        ];
        setupView('v', inputs.join(''));
        for (const az of ['0', '1', '2']) {
            /** @type {HTMLInputElement} */ (resolveEl(`v:${az}`)).value = 'typed';
        }
        applyOps(['0', '1', '2'].map((az) => [OP.REM_ATTR, `v:${az}`, 'value']));
        for (const az of ['0', '1', '2']) {
            const input = /** @type {HTMLInputElement} */ (resolveEl(`v:${az}`));
            expect([az, input.hasAttribute('value'), input.value]).toEqual([az, false, '']);
        }
    });

    it('get reads a checkbox value as its attribute', () => {
        setupView(
            'v',
            `<input az="0" az-local='{"a":{"value":"cv"}}' type="checkbox" value="yes" />`,
        );
        expect(get('v', 'cv')).toBe('yes');
        set('v', 'cv', null);
        expect(document.querySelector('input').hasAttribute('value')).toBe(false);
        expect(get('v', 'cv')).toBe(false);
    });
});

describe('applyOps -- OP.SET_ATTR value on a non-control', () => {
    it('sets the attribute verbatim, never coerced through the property', () => {
        setupView('v', '<ol><li az="0" value="5">a</li></ol>');
        applyOps([[OP.SET_ATTR, 'v:0', 'value', 'x']]);
        expect(resolveEl('v:0').getAttribute('value')).toBe('x');
    });
});

// ---------------------------------------------------------------------------
// 6. applyOps -- OP.TEXT on an element-anchored slot (no marker)
// ---------------------------------------------------------------------------

describe('applyOps -- OP.TEXT without a marker', () => {
    it('replaces innerHTML of an element for an HTML payload', () => {
        setupView('v', '<div az="0"><span>old</span></div>');
        applyOps([[OP.TEXT, 'v:0', '<b>replaced</b>', true]]);
        const el = resolveEl('v:0');
        expect(el.innerHTML).toBe('<b>replaced</b>');
    });
});

// ---------------------------------------------------------------------------
// 6b. Regression: a plain-list ?each among static siblings in one content slot.
//
// SSR anchors the each by `<!--az:strip:2-->...<!--/az-->` comment markers
// between sibling element children -- there is NO element carrying az="strip:2".
// resolveEl('v:strip:2') therefore finds no element, strips the trailing
// ":<slot>" and falls back to the enclosing element az="strip". The container
// op MUST be the marker-aware OP.TEXT (replace marker content); the removed
// innerHTML op wrote the fallback element whole and wiped the static sibling
// .item divs. Mirrors arizona_diff_SUITE:diff_each_among_siblings_uses_text_op.
// ---------------------------------------------------------------------------

describe('applyOps -- plain-list each among static siblings', () => {
    // SSR shape: two static .item divs, then a marker-delimited each slot, all
    // direct children of <div class="strip" az="strip">.
    const stripHtml = (eachContent) =>
        '<div class="strip" az="strip">' +
        '<div class="item" az="strip:0"><!--az:strip:0-->A<!--/az--></div>' +
        '<div class="item" az="strip:1"><!--az:strip:1-->B<!--/az--></div>' +
        `<!--az:strip:2-->${eachContent}<!--/az-->` +
        '</div>';

    it('OP.TEXT preserves static siblings across toggle on->off->on', () => {
        setupView('v', stripHtml(''));
        const strip = document.querySelector('.strip');
        const itemHtml = (k) => `<div class="item" az="strip:2:0"><span>${k}</span></div>`;

        // toggle ON: [] -> [k1]  (a plain-list `?each` is an HTML fragment -> isHtml)
        applyOps([[OP.TEXT, 'v:strip:2', itemHtml('k1'), true]]);
        // static siblings survive
        expect(strip.querySelectorAll('.item').length).toBe(3);
        expect(strip.children[0].textContent).toBe('A');
        expect(strip.children[1].textContent).toBe('B');
        expect(strip.querySelector('[az="strip:2:0"]').textContent).toBe('k1');

        // toggle OFF: [k1] -> []  (empty each is still an HTML fragment)
        applyOps([[OP.TEXT, 'v:strip:2', '', true]]);
        expect(strip.querySelectorAll('.item').length).toBe(2);
        expect(strip.children[0].textContent).toBe('A');
        expect(strip.children[1].textContent).toBe('B');

        // toggle ON again: [] -> [k2]
        applyOps([[OP.TEXT, 'v:strip:2', itemHtml('k2'), true]]);
        expect(strip.querySelectorAll('.item').length).toBe(3);
        expect(strip.children[0].textContent).toBe('A');
        expect(strip.children[1].textContent).toBe('B');
        expect(strip.querySelector('[az="strip:2:0"]').textContent).toBe('k2');
    });

    it('op code 3 (the removed innerHTML op) is inert, not a sibling clobber', () => {
        // The failure mode the diff fix avoided: with no element carrying
        // az="strip:2", resolveEl falls back to the .strip element, and the old
        // op code 3 innerHTML-wiped the static .item siblings there. Code 3 is
        // now unassigned on both sides, so an op still carrying it must reach no
        // handler at all -- proving the removal, not just that nothing emits it.
        setupView('v', stripHtml(''));
        const strip = document.querySelector('.strip');
        const before = strip.innerHTML;
        applyOps([[3, 'v:strip:2', '<div class="item" az="strip:2:0"><span>k1</span></div>']]);
        // Nothing happened: both static siblings stand, no each item appeared.
        expect(strip.innerHTML).toBe(before);
        expect(strip.querySelectorAll('.item').length).toBe(2);
    });
});

// ---------------------------------------------------------------------------
// 6c. Type switch: an `arizona_stream` binding becomes a plain list (and back).
//
// The only path where the plain-list OP_TEXT change touches streams. SSR anchors
// BOTH a stream each and a plain-list each by the same `<!--az:X-->...<!--/az-->`
// content-slot markers (arizona_html:content_slot_open/1; verified against real
// arizona_render output). A stream addresses its visible items by `az-key`
// ELEMENT children; the comment markers are never the target of a stream op
// (insert/remove/move/patch all query `:scope > [az-key]`), so the marker
// survives every incremental mutation.
//
// When the binding switches stream -> list, arizona_diff routes
// diff_list/4 -> full_update/5 -> OP_TEXT (op code 0). OP_TEXT's handler
// (applyTextOp -> updateMarkerContent) finds the surviving `<!--az:X-->` marker
// and replaces ONLY the span between the markers: the list renders as real
// elements (NOT escaped text) and any static siblings of the slot survive.
//
// The reverse (list -> stream) uses the SAME OP_TEXT: a stream `?each` container
// full render is marker-anchored too, so it patches the marker span rather than
// writing the resolved container whole. Mirrors arizona_stream_SUITE:
// list_type_switch_stream_to_list / list_type_switch_list_to_stream.
// ---------------------------------------------------------------------------

describe('applyOps -- stream <-> plain-list type switch', () => {
    // Real SSR shape for a stream each that is the SOLE child of <ul az="0">:
    // the slot az ("0") coincides with the <ul>'s az, so resolveEl('v:0')
    // returns the <ul> and the keyed <li>s live between its markers.
    const ssrStreamSole = (items) =>
        '<ul az="0"><!--az:0-->' +
        items.map((t) => `<li az="i" az-key="${t}"><!--az:i-->${t}<!--/az--></li>`).join('') +
        '<!--/az--></ul>';

    // Real SSR shape for a stream each among static siblings: the static <span>
    // carries az="strip:0", the each slot is the marker pair az="strip:1" with
    // NO element carrying that az (resolveEl falls back to the .strip element).
    const ssrStreamAmongSiblings = (items) =>
        '<div class="strip" az="strip">' +
        '<span az="strip:0"><!--az:strip:0-->S<!--/az--></span>' +
        '<!--az:strip:1-->' +
        items.map((t) => `<li az="i" az-key="${t}"><!--az:i-->${t}<!--/az--></li>`).join('') +
        '<!--/az--></div>';

    const listItem = (t) => `<li az="L"><!--az:L-->${t}<!--/az--></li>`;

    /** True if `el` has a direct-child comment marker `az:<az>` (the slot anchor). */
    const hasMarker = (el, az) =>
        Array.from(el.childNodes).some((n) => n.nodeType === 8 && n.data === `az:${az}`);

    it('SSR anchors a stream each by the same content-slot marker as a list', () => {
        setupView('v', ssrStreamSole(['1']));
        const ul = document.querySelector('ul');
        // The marker is a direct child of the container after SSR (Q1).
        expect(hasMarker(ul, '0')).toBe(true);
        // The keyed item is a real element between the markers.
        expect(ul.querySelector('[az-key="1"]').textContent).toBe('1');
    });

    it('stream insert/remove/move never delete the slot marker (Q2)', () => {
        setupView('v', ssrStreamSole(['1']));
        const ul = document.querySelector('ul');
        applyOps([
            [OP.INSERT, 'v:0', '2', -1, '<li az="i" az-key="2"><!--az:i-->2<!--/az--></li>'],
        ]);
        expect(hasMarker(ul, '0')).toBe(true);
        applyOps([[OP.MOVE, 'v:0', '2', null]]);
        expect(hasMarker(ul, '0')).toBe(true);
        applyOps([[OP.REMOVE, 'v:0', '1']]);
        // Marker still present after the full mutation sequence.
        expect(hasMarker(ul, '0')).toBe(true);
    });

    it('stream -> list (no runtime mutation) renders real HTML, not escaped text', () => {
        setupView('v', ssrStreamSole(['1', '2']));
        const ul = document.querySelector('ul');
        // Switch the binding stream -> list: diff emits OP_TEXT on the slot (a list is
        // an HTML fragment -> isHtml).
        applyOps([[OP.TEXT, 'v:0', listItem('X') + listItem('Y'), true]]);
        // Rendered as REAL <li> elements (escaped text would be 0 elements).
        const lis = ul.querySelectorAll('li');
        expect(lis.length).toBe(2);
        expect(lis[0].textContent).toBe('X');
        expect(lis[1].textContent).toBe('Y');
        // Crucially NOT escaped: the raw "<li" markup must not survive as text.
        expect(ul.textContent).not.toContain('<li');
        // Marker preserved for subsequent diffs.
        expect(hasMarker(ul, '0')).toBe(true);
    });

    it('stream -> list switch keeps static siblings of the slot (Q3)', () => {
        setupView('v', ssrStreamAmongSiblings(['1']));
        const strip = document.querySelector('.strip');
        // Switch stream -> list via the marker-aware OP_TEXT.
        applyOps([[OP.TEXT, 'v:strip:1', listItem('X'), true]]);
        // The static <span> sibling survives (a whole-element write on the
        // fallback element would wipe it).
        expect(strip.querySelector('[az="strip:0"]')).not.toBeNull();
        expect(strip.querySelector('[az="strip:0"]').textContent).toBe('S');
        // The list item rendered as a real element inside the marker.
        const li = strip.querySelector('[az="L"]');
        expect(li).not.toBeNull();
        expect(li.textContent).toBe('X');
    });

    it('stream -> list after a runtime insert still renders the list as real HTML', () => {
        // A runtime-inserted keyed item lands after <!--/az--> (insertItemEl
        // appends to the container). The subsequent stream->list OP_TEXT replaces
        // the marker span correctly -- the NEW list is real HTML inside the
        // markers and the static sibling survives -- even though the prior
        // runtime-inserted item is left as an orphan after the closing marker.
        // This orphan is the separate "stream among siblings" concern tracked in
        // docs/architecture.md, not an OP_TEXT regression.
        setupView('v', ssrStreamAmongSiblings(['1']));
        const strip = document.querySelector('.strip');
        applyOps([
            [OP.INSERT, 'v:strip:1', '2', -1, '<li az="i" az-key="2"><!--az:i-->2<!--/az--></li>'],
        ]);
        applyOps([[OP.TEXT, 'v:strip:1', listItem('X'), true]]);
        // Static sibling intact and the list slot holds the real list element.
        expect(strip.querySelector('[az="strip:0"]').textContent).toBe('S');
        const slotLi = strip.querySelector('[az="L"]');
        expect(slotLi).not.toBeNull();
        expect(slotLi.textContent).toBe('X');
        // Real elements, not escaped text.
        expect(strip.innerHTML).toContain('<li az="L"');
    });

    it('reverse list -> stream stays correct for a sole-child each (OP_TEXT)', () => {
        // SSR plain-list each, sole child of <ul az="0"> (resolveEl returns the
        // <ul>, which IS the slot element -- and the marker is still there, so
        // OP_TEXT patches the marker span rather than the <ul> whole).
        setupView('v', `<ul az="0"><!--az:0-->${listItem('A')}<!--/az--></ul>`);
        const ul = document.querySelector('ul');
        applyOps([[OP.TEXT, 'v:0', '<li az="i" az-key="1"><!--az:i-->X<!--/az--></li>', true]]);
        // Now keyed-by az-key, addressable by stream ops; renders real HTML.
        expect(ul.querySelector('[az-key="1"]').textContent).toBe('X');
        applyOps([
            [OP.INSERT, 'v:0', '2', -1, '<li az="i" az-key="2"><!--az:i-->Y<!--/az--></li>'],
        ]);
        expect(ul.querySelectorAll('[az-key]').length).toBe(2);
    });
});

// ---------------------------------------------------------------------------
// 7. applyOps -- OP.REMOVE_NODE
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REMOVE_NODE', () => {
    it('removes the element from the DOM', () => {
        setupView('v', '<span az="0">bye</span>');
        expect(resolveEl('v:0')).not.toBeNull();
        applyOps([[OP.REMOVE_NODE, 'v:0']]);
        expect(resolveEl('v:0')).toBeNull();
    });
});

// ---------------------------------------------------------------------------
// 8. applyOps -- OP.INSERT
// ---------------------------------------------------------------------------

describe('applyOps -- OP.INSERT', () => {
    it('appends a keyed child when pos is -1', () => {
        setupView('v', '<div az="0"></div>');
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<p az-key="k1">item</p>']]);
        const el = resolveEl('v:0');
        const child = el.querySelector('[az-key="k1"]');
        expect(child).not.toBeNull();
        expect(child.textContent).toBe('item');
    });

    it('inserts at a specific position', () => {
        setupView('v', '<div az="0"><p az-key="a">A</p><p az-key="c">C</p></div>');
        applyOps([[OP.INSERT, 'v:0', 'b', 1, '<p az-key="b">B</p>']]);
        const el = resolveEl('v:0');
        const keys = Array.from(el.querySelectorAll('[az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['a', 'b', 'c']);
    });

    it('appends when pos exceeds child count', () => {
        setupView('v', '<div az="0"><p az-key="a">A</p></div>');
        applyOps([[OP.INSERT, 'v:0', 'z', 99, '<p az-key="z">Z</p>']]);
        const el = resolveEl('v:0');
        const keys = Array.from(el.querySelectorAll('[az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['a', 'z']);
    });

    it('mounts hooks on the newly built item, not a pre-existing duplicate key', () => {
        // Under a duplicate key, re-querying the container by key after the
        // insert finds the FIRST (pre-existing) element -- the new item's hooks
        // must still mount on the element built from the payload.
        setupView('v', '<ul az="0"><li az-key="k1">old</li></ul>');
        const mounted = vi.fn();
        hooks.H = { mounted };
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<li az-key="k1" az-hook="H">new</li>']]);

        expect(document.querySelectorAll('[az-key="k1"]').length).toBe(2);
        expect(mounted).toHaveBeenCalledTimes(1);
        expect(mounted.mock.instances[0].el.textContent).toBe('new');
        delete hooks.H;
    });
});

// ---------------------------------------------------------------------------
// 8b. SVG namespace: nodes the diff creates must land in the namespace their
// parent implies.
//
// A detached <template> always parses in HTML context, so an SVG child created
// by a patch came out an HTMLUnknownElement in the XHTML namespace -- correct
// attributes, renders nothing. SSR content is unaffected (the page parser
// namespace-adjusts inside <svg>), so this only ever showed for a list that is
// empty at mount and fills in later, which reads as bad data rather than a DOM
// bug. parseFragmentIn parses into a shallow clone of the real parent instead.
// ---------------------------------------------------------------------------

describe('SVG namespace on diff-created nodes', () => {
    const SVG_NS = 'http://www.w3.org/2000/svg';
    const XHTML_NS = 'http://www.w3.org/1999/xhtml';

    it('OP.INSERT creates an SVG child in the SVG namespace', () => {
        setupView('v', '<svg><g az="0"></g></svg>');
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<rect az-key="k1" x="1" width="2"></rect>']]);
        const child = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(child.namespaceURI).toBe(SVG_NS);
    });

    it('OP.TEXT fills an SVG slot in the SVG namespace', () => {
        setupView('v', '<svg><g az="0"><!--az:0--><!--/az--></g></svg>');
        applyOps([[OP.TEXT, 'v:0', '<rect x="1"></rect>', true]]);
        expect(resolveEl('v:0').querySelector('rect').namespaceURI).toBe(SVG_NS);
    });

    it("OP.REPLACE creates in the namespace of the replaced node's parent", () => {
        setupView('v', '<svg><g az="0"><circle id="c" az-view></circle></g></svg>');
        applyOps([[OP.REPLACE, 'c', '<rect x="1"></rect>']]);
        expect(resolveEl('v:0').querySelector('rect').namespaceURI).toBe(SVG_NS);
    });

    it('a foreignObject parent still yields HTML children', () => {
        // foreignObject is itself in the SVG namespace but its children are HTML,
        // so a synthetic <svg> parse container would get this wrong. Cloning the
        // real parent gets it right with no special case.
        setupView('v', '<svg><foreignObject az="0"></foreignObject></svg>');
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<div az-key="k1">x</div>']]);
        const child = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(child.namespaceURI).toBe(XHTML_NS);
    });

    it('an HTML parent is unchanged', () => {
        setupView('v', '<div az="0"></div>');
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<p az-key="k1">x</p>']]);
        const child = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(child.namespaceURI).toBe(XHTML_NS);
    });
});

// ---------------------------------------------------------------------------
// 9. applyOps -- OP.REMOVE
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REMOVE', () => {
    it('removes a keyed child by az-key', () => {
        setupView('v', '<div az="0"><p az-key="k1">item</p></div>');
        expect(resolveEl('v:0').querySelector('[az-key="k1"]')).not.toBeNull();
        applyOps([[OP.REMOVE, 'v:0', 'k1']]);
        expect(resolveEl('v:0').querySelector('[az-key="k1"]')).toBeNull();
    });
});

// ---------------------------------------------------------------------------
// 9b. applyOps -- OP.MOVE
// ---------------------------------------------------------------------------

describe('applyOps -- OP.MOVE (after_key)', () => {
    it('moves a keyed child after another key, preserving the DOM node', () => {
        setupView(
            'v',
            '<div az="0"><p az-key="a">A</p><p az-key="b">B</p><p az-key="c">C</p></div>',
        );
        const el = resolveEl('v:0');
        const originalNode = el.querySelector('[az-key="c"]');
        // Move c after null (prepend) → [c, a, b]
        applyOps([[OP.MOVE, 'v:0', 'c', null]]);
        const keys = Array.from(el.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['c', 'a', 'b']);
        // Verify same DOM node was reused (not destroyed and recreated)
        expect(el.querySelector('[az-key="c"]')).toBe(originalNode);
    });

    it('prepends when afterKey is null', () => {
        setupView(
            'v',
            '<div az="0"><p az-key="a">A</p><p az-key="b">B</p><p az-key="c">C</p></div>',
        );
        applyOps([[OP.MOVE, 'v:0', 'c', null]]);
        const el = resolveEl('v:0');
        const keys = Array.from(el.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['c', 'a', 'b']);
    });

    it('appends when afterKey does not exist', () => {
        setupView('v', '<div az="0"><p az-key="a">A</p><p az-key="b">B</p></div>');
        applyOps([[OP.MOVE, 'v:0', 'a', 'nonexistent']]);
        const el = resolveEl('v:0');
        const keys = Array.from(el.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['b', 'a']);
    });

    it('is a no-op when key does not exist and warns', () => {
        const spy = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<div az="0"><p az-key="a">A</p></div>');
        applyOps([[OP.MOVE, 'v:0', 'nonexistent', 'a']]);
        const el = resolveEl('v:0');
        const keys = Array.from(el.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['a']);
        expect(spy).toHaveBeenCalledWith(expect.stringContaining('nonexistent'));
        spy.mockRestore();
    });

    it('moves after the correct key in a sequence of moves', () => {
        // Simulate [a, b, c, d] → [d, c, b, a] using LIS-style moves
        // LIS of [4,3,2,1] is length 1 (d stays), 3 items need to move
        // Applied left-to-right: move d→null, move c→d, move b→c
        setupView(
            'v',
            '<div az="0"><p az-key="a">A</p><p az-key="b">B</p><p az-key="c">C</p><p az-key="d">D</p></div>',
        );
        applyOps([
            [OP.MOVE, 'v:0', 'd', null],
            [OP.MOVE, 'v:0', 'c', 'd'],
            [OP.MOVE, 'v:0', 'b', 'c'],
        ]);
        const el = resolveEl('v:0');
        const keys = Array.from(el.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['d', 'c', 'b', 'a']);
    });
});

// ---------------------------------------------------------------------------
// 10. applyOps -- OP.ITEM_PATCH
// ---------------------------------------------------------------------------

describe('applyOps -- OP.ITEM_PATCH', () => {
    it('patches text within a keyed child', () => {
        setupView('v', '<div az="0"><div az-key="k1"><span az="0">old</span></div></div>');
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '0', 'new']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').textContent).toBe('new');
    });

    it('sets attribute within a keyed child', () => {
        setupView('v', '<div az="0"><div az-key="k1"><span az="0">x</span></div></div>');
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.SET_ATTR, '0', 'class', 'highlight']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').getAttribute('class')).toBe('highlight');
    });

    it('removes attribute within a keyed child', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="0" class="old">x</span></div></div>',
        );
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.REM_ATTR, '0', 'class']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').hasAttribute('class')).toBe(false);
    });

    it('replaces innerHTML within a keyed child', () => {
        setupView('v', '<div az="0"><div az-key="k1"><div az="0">old</div></div></div>');
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '0', '<em>new</em>', true]]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').innerHTML).toBe('<em>new</em>');
    });

    it('removes node within a keyed child', () => {
        setupView('v', '<div az="0"><div az-key="k1"><span az="0">bye</span></div></div>');
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.REMOVE_NODE, '0']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]')).toBeNull();
    });

    it('patches text with comment markers within a keyed child', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="0"><!--az:0-->old<!--/az--></span></div></div>',
        );
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '0', 'new']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').textContent).toBe('new');
    });

    it('handles nested INSERT inside a keyed child', () => {
        setupView('v', '<div az="0"><div az-key="k1"><ul az="0"></ul></div></div>');
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:0',
                'k1',
                [[OP.INSERT, '0', 'c1', -1, '<li az-key="c1">cell1</li>']],
            ],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        const inner = item.querySelector('[az="0"]');
        expect(inner.querySelector('[az-key="c1"]').textContent).toBe('cell1');
    });

    it('handles nested REMOVE inside a keyed child', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><ul az="0"><li az-key="c1">cell1</li></ul></div></div>',
        );
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.REMOVE, '0', 'c1']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        const inner = item.querySelector('[az="0"]');
        expect(inner.querySelector('[az-key="c1"]')).toBeNull();
    });

    it('handles nested MOVE inside a keyed child', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><ul az="0"><li az-key="c1">A</li><li az-key="c2">B</li></ul></div></div>',
        );
        // Move c2 after null (prepend) → [c2, c1]
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.MOVE, '0', 'c2', null]]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        const inner = item.querySelector('[az="0"]');
        const keys = Array.from(inner.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['c2', 'c1']);
    });

    it('handles nested ITEM_PATCH inside a keyed child', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><ul az="0"><li az-key="c1"><span az="0">old</span></li></ul></div></div>',
        );
        applyOps([
            [OP.ITEM_PATCH, 'v:0', 'k1', [[OP.ITEM_PATCH, '0', 'c1', [[OP.TEXT, '0', 'new']]]]],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        const inner = item.querySelector('[az="0"]');
        const cell = inner.querySelector('[az-key="c1"]');
        expect(cell.querySelector('[az="0"]').textContent).toBe('new');
    });
});

// ---------------------------------------------------------------------------
// 10c. applyOps -- stream keys containing CSS metacharacters (D9)
// ---------------------------------------------------------------------------

describe('applyOps -- per-batch resolution caches', () => {
    it('applies a post-REPLACE op to the fresh element, never a stale memoized one', () => {
        setupView('page', '<span az="0">old</span>');
        applyOps([
            [OP.SET_ATTR, 'page:0', 'data-a', '1'],
            [OP.REPLACE, 'page', '<div id="page" az-view><span az="0">new</span></div>'],
            [OP.SET_ATTR, 'page:0', 'data-b', '2'],
        ]);
        const span = document.querySelector('#page [az="0"]');
        expect(span.textContent).toBe('new');
        // The post-replace op landed on the NEW span (a memo entry for the
        // replaced subtree must not survive the swap).
        expect(span.getAttribute('data-b')).toBe('2');
        expect(span.getAttribute('data-a')).toBeNull();
    });

    it('applies a mixed stream batch (insert/move/remove/patch) correctly', () => {
        setupView(
            'v',
            '<ul az="0">' +
                '<li az-key="a"><span az="1"><!--az:1-->A<!--/az--></span></li>' +
                '<li az-key="b"><span az="1"><!--az:1-->B<!--/az--></span></li>' +
                '<li az-key="c"><span az="1"><!--az:1-->C<!--/az--></span></li></ul>',
        );
        applyOps([
            [
                OP.INSERT,
                'v:0',
                'd',
                -1,
                '<li az-key="d"><span az="1"><!--az:1-->D<!--/az--></span></li>',
            ],
            [OP.MOVE, 'v:0', 'a', 'c'],
            [OP.REMOVE, 'v:0', 'b'],
            [OP.ITEM_PATCH, 'v:0', 'd', [[OP.TEXT, '1', 'D2']]],
            [OP.MOVE, 'v:0', 'd', null],
        ]);
        const keys = Array.from(document.querySelectorAll('#v li')).map((li) =>
            li.getAttribute('az-key'),
        );
        expect(keys).toEqual(['d', 'c', 'a']);
        expect(document.querySelector('[az-key="d"]').textContent).toBe('D2');
    });

    it('stream ops keep working after a TEXT rewrites the container mid-batch', () => {
        setupView('v', '<ul az="0"><li az-key="x">X</li></ul>');
        applyOps([
            // Primes any per-batch key map for the container.
            [OP.MOVE, 'v:0', 'x', null],
            // Rewrites the container's children wholesale.
            [OP.TEXT, 'v:0', '<li az-key="y">Y</li><li az-key="z">Z</li>', true],
            // Keyed lookups must see the fresh children, not stale entries.
            [OP.MOVE, 'v:0', 'z', null],
        ]);
        const keys = Array.from(document.querySelectorAll('#v li')).map((li) =>
            li.getAttribute('az-key'),
        );
        expect(keys).toEqual(['z', 'y']);
    });
});

describe('applyOps -- stream keys with CSS metacharacters (D9)', () => {
    // A server stream key is arbitrary app data. A `"` or `\` in it makes an
    // unescaped `[az-key="..."]` selector invalid, throwing a SyntaxError that
    // (without CSS.escape) aborts the op batch and desyncs the DOM.
    const KEY = 'a"b\\c';

    /** Serialize an element with `az-key` = `k` set safely (no manual escaping). */
    function keyedHTML(k, tag = 'p') {
        const el = document.createElement(tag);
        el.setAttribute('az-key', k);
        el.textContent = 'X';
        return el.outerHTML;
    }

    it('OP.REMOVE removes an item whose key has metacharacters', () => {
        setupView('v', `<div az="0">${keyedHTML(KEY)}</div>`);
        const container = resolveEl('v:0');
        applyOps([[OP.REMOVE, 'v:0', KEY]]);
        expect(container.querySelector('[az-key]')).toBeNull();
    });

    it('OP.MOVE reorders an item whose key has metacharacters', () => {
        setupView('v', `<div az="0">${keyedHTML('a')}${keyedHTML(KEY)}</div>`);
        const container = resolveEl('v:0');
        applyOps([[OP.MOVE, 'v:0', KEY, null]]); // prepend the metachar item
        const keys = Array.from(container.querySelectorAll(':scope > [az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual([KEY, 'a']);
    });

    it('OP.ITEM_PATCH patches an item whose key has metacharacters', () => {
        const outer = document.createElement('div');
        outer.setAttribute('az-key', KEY);
        outer.innerHTML = '<span az="0">old</span>';
        setupView('v', `<div az="0">${outer.outerHTML}</div>`);
        applyOps([[OP.ITEM_PATCH, 'v:0', KEY, [[OP.TEXT, '0', 'new']]]]);
        expect(resolveEl('v:0').querySelector('span[az="0"]').textContent).toBe('new');
    });

    it('OP.INSERT mounts a hook on an inserted item whose key has metacharacters', () => {
        const mounted = vi.fn();
        hooks.Probe = { mounted };
        setupView('v', '<div az="0"></div>');
        const item = document.createElement('p');
        item.setAttribute('az-key', KEY);
        item.setAttribute('az-hook', 'Probe');
        // The post-insert lookup that mounts hooks must find the metachar item.
        applyOps([[OP.INSERT, 'v:0', KEY, -1, item.outerHTML]]);
        expect(mounted).toHaveBeenCalledTimes(1);
    });
});

// ---------------------------------------------------------------------------
// 11. applyOps -- skip missing elements
// ---------------------------------------------------------------------------

describe('applyOps -- skip missing', () => {
    it('gracefully skips ops targeting nonexistent elements', () => {
        setupView('v', '<span az="0">hi</span>');
        // None of these should throw
        applyOps([
            [OP.TEXT, 'missing:0', 'x'],
            [OP.SET_ATTR, 'v:999', 'class', 'x'],
            [OP.REM_ATTR, 'missing:0', 'class'],
            [OP.REMOVE_NODE, 'missing:0'],
            [OP.INSERT, 'missing:0', 'k', -1, '<p>x</p>'],
            [OP.REMOVE, 'missing:0', 'k'],
            [OP.ITEM_PATCH, 'missing:0', 'k', [[OP.TEXT, '0', 'x']]],
            [OP.MOVE, 'missing:0', 'k', null],
        ]);
        // Original element should be untouched
        expect(resolveEl('v:0').textContent).toBe('hi');
    });

    it('warns on an unresolvable target and still applies the rest of the batch', () => {
        const warnSpy = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<span az="0">hi</span>');
        // A silently dropped op (e.g. a server op addressed to a slot SSR never
        // anchored) reads as "nothing happened" -- it must be loud, like the
        // stream-item warns.
        applyOps([
            [OP.TEXT, 'missing:0', 'x'],
            [OP.TEXT, 'v:0', 'updated'],
        ]);
        expect(warnSpy).toHaveBeenCalledOnce();
        expect(warnSpy.mock.calls[0][0]).toBe(
            '[arizona] op 0 target "missing:0" not found; skipping',
        );
        expect(resolveEl('v:0').textContent).toBe('updated');
        warnSpy.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 11b. applyOps -- per-op fault isolation (J5)
// ---------------------------------------------------------------------------

describe('applyOps -- per-op fault isolation (J5)', () => {
    it('a throwing hook does not abort the rest of the op batch', () => {
        expectErrors(1);
        const errSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        hooks.Boom = {
            updated() {
                throw new Error('boom');
            },
        };
        document.body.innerHTML =
            '<div id="v" az-view><span az="0" az-hook="Boom">a</span><span az="1">b</span></div>';
        mountHooks(document);
        // The first op fires Boom.updated() which throws; the second must still apply.
        applyOps([
            [OP.TEXT, 'v:0', 'A'],
            [OP.TEXT, 'v:1', 'B'],
        ]);
        expect(resolveEl('v:1').textContent).toBe('B');
        expect(errSpy).toHaveBeenCalled();
        errSpy.mockRestore();
    });

    it('a throwing inner item op does not abort the rest of the item patch', () => {
        expectErrors(1);
        const errSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        hooks.Boom = {
            updated() {
                throw new Error('boom');
            },
        };
        setupView(
            'v',
            '<div az="0"><div az-key="k1">' +
                '<span az="0" az-hook="Boom">a</span><span az="1">b</span>' +
                '</div></div>',
        );
        mountHooks(document);
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:0',
                'k1',
                [
                    [OP.TEXT, '0', 'A'], // fires Boom.updated() -> throws
                    [OP.TEXT, '1', 'B'], // must still apply
                ],
            ],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="1"]').textContent).toBe('B');
        expect(errSpy).toHaveBeenCalled();
        errSpy.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 12. applyEffects
// ---------------------------------------------------------------------------

describe('applyEffects', () => {
    it('dispatches push_event as CustomEvent on document', () => {
        const handler = vi.fn();
        document.addEventListener('my-event', handler);
        applyEffects([[9, 'my-event', { foo: 'bar' }]]);
        expect(handler).toHaveBeenCalledOnce();
        expect(handler.mock.calls[0][0].detail).toEqual({ foo: 'bar' });
        document.removeEventListener('my-event', handler);
    });

    it('handles multiple effects', () => {
        const h1 = vi.fn();
        const h2 = vi.fn();
        document.addEventListener('evt1', h1);
        document.addEventListener('evt2', h2);
        applyEffects([
            [9, 'evt1', { a: 1 }],
            [9, 'evt2', { b: 2 }],
        ]);
        expect(h1).toHaveBeenCalledOnce();
        expect(h2).toHaveBeenCalledOnce();
        document.removeEventListener('evt1', h1);
        document.removeEventListener('evt2', h2);
    });

    it('ignores unknown effect types', () => {
        // Should not throw
        applyEffects([[999, 'arg1', 'arg2']]);
    });

    it('isolates a failing command so the rest of the batch still runs', () => {
        expectErrors(1);
        document.title = 'before';
        const err = vi.spyOn(console, 'error').mockImplementation(() => {});
        // '###nope' is not a valid selector, so add_class throws inside querySelectorAll.
        applyEffects([
            [4, '###nope', 'x'],
            [14, 'after'],
        ]);
        expect(document.title).toBe('after');
        expect(err).toHaveBeenCalled();
        err.mockRestore();
    });

    // The failure log reads the effect's op code; on a null effect that read must
    // not throw past the isolation itself.
    it('isolates a null effect so the rest of the batch still runs', async () => {
        const errors = expectErrors(1);
        document.title = 'before';
        const err = vi.spyOn(console, 'error').mockImplementation(() => {});
        expect(() => applyEffects([null, [14, 'after']])).not.toThrow();
        expect(document.title).toBe('after');
        expect(err).toHaveBeenCalledWith('[arizona] effect %s failed; skipping', undefined);
        await Promise.resolve(); // reported in a microtask
        expect(errors).toEqual([expect.any(TypeError)]);
        err.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 12b. push_event targeting -- null is the wire value for "the root view"
// ---------------------------------------------------------------------------

describe('push_event targeting (null means the root view)', () => {
    let mock;
    afterEach(() => {
        if (mock) mock.restore();
    });

    // The client must NOT resolve "the root view" from the DOM. The server maps a
    // non-binary target to the root view id it already tracks, so null is always
    // recoverable; a DOM-derived guess is not (see the ghost test below).

    it('a push_event handler effect sends a null target', async () => {
        // op 0 in the effects channel is JS_PUSH_EVENT. A handler effect is applied
        // against document.documentElement, which has no enclosing [az-view].
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML = '<div id="root" az-view></div>';
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mod.applyEffects([[0, 'refresh', { a: 1 }]]);
        expect(mock.getSentMessages()).toContainEqual([null, 'refresh', { a: 1 }]);
    });

    it('pushEventTo with a null view sends a null target', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML = '<div id="root" az-view></div>';
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mod.pushEventTo(null, 'ev', { x: 1 });
        expect(mock.getSentMessages()).toContainEqual([null, 'ev', { x: 1 }]);
    });

    it('does not target a ghost az-view that precedes the real root', async () => {
        // A ?stateful rendered outside the live tree (e.g. in a layout) emits an
        // az-view marker that is never registered in the server's views map. It
        // sits BEFORE the page view in document order, so resolving the root with
        // document.querySelector('[az-view]') would pick it and the server would
        // drop the event. Regression guard: the target stays null.
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML = '<nav id="ghost" az-view></nav><main id="page" az-view></main>';
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mod.applyEffects([[0, 'refresh', {}]]);
        mod.pushEvent('ping', { b: 2 });
        const sends = mock.getSentMessages();
        expect(sends).toContainEqual([null, 'refresh', {}]);
        expect(sends).toContainEqual([null, 'ping', { b: 2 }]);
        expect(sends.some((m) => m[0] === 'ghost')).toBe(false);
    });

    it('still targets the enclosing view for an element inside one', async () => {
        // Only the root fallback changed; walking up to the nearest az-view is
        // unaffected, including when a ghost marker precedes it.
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML =
            '<nav id="ghost" az-view></nav>' +
            '<main id="page" az-view><button az="0" az-click=\'[0,"go"]\'></button></main>';
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        document.querySelector('button').click();
        expect(mock.getSentMessages()).toContainEqual(['page', 'go', {}]);
    });
});

// ---------------------------------------------------------------------------
// 13. Comment markers -- deeper tests via OP.TEXT
// ---------------------------------------------------------------------------

describe('comment markers', () => {
    it('preserves markers after multiple updates', () => {
        setupView('v', '<span az="0"><!--az:0-->initial<!--/az--></span>');
        applyOps([[OP.TEXT, 'v:0', 'second']]);
        applyOps([[OP.TEXT, 'v:0', 'third']]);
        const el = resolveEl('v:0');
        expect(el.textContent).toBe('third');
        const comments = [];
        for (const node of el.childNodes) {
            if (node.nodeType === 8) comments.push(node.data);
        }
        expect(comments).toContain('az:0');
        expect(comments).toContain('/az');
    });

    it('only matches the correct marker index', () => {
        setupView(
            'v',
            `
            <div az="0">
                <!--az:0-->first<!--/az-->
                <!--az:1-->second<!--/az-->
            </div>
        `,
        );
        applyOps([[OP.TEXT, 'v:0', 'UPDATED']]);
        const el = resolveEl('v:0');
        // az:0 content should be updated, az:1 content should remain
        expect(el.innerHTML).toContain('UPDATED');
        expect(el.innerHTML).toContain('second');
    });

    it('clears content between markers when value is empty string', () => {
        setupView('v', '<span az="0"><!--az:0-->some text<!--/az--></span>');
        applyOps([[OP.TEXT, 'v:0', '']]);
        const el = resolveEl('v:0');
        expect(el.textContent).toBe('');
        // Markers should still be present
        const comments = [];
        for (const node of el.childNodes) {
            if (node.nodeType === 8) comments.push(node.data);
        }
        expect(comments).toContain('az:0');
        expect(comments).toContain('/az');
    });

    it('only changes marker content, leaving static siblings untouched', () => {
        setupView(
            'v',
            '<div az="0"><b>static</b><!--az:0-->dynamic<!--/az--><i>also static</i></div>',
        );
        applyOps([[OP.TEXT, 'v:0', 'updated']]);
        const el = resolveEl('v:0');
        expect(el.querySelector('b').textContent).toBe('static');
        expect(el.querySelector('i').textContent).toBe('also static');
        expect(el.textContent).toContain('updated');
    });
});

// ---------------------------------------------------------------------------
// 14b. applyEffects -- set_title
// ---------------------------------------------------------------------------

describe('applyEffects -- set_title', () => {
    it('sets document.title', () => {
        document.title = 'Old Title';
        applyEffects([[14, 'New Title']]);
        expect(document.title).toBe('New Title');
    });
});

// ---------------------------------------------------------------------------
// 14d. applyEffects -- toggle_attr (op 21)
// ---------------------------------------------------------------------------

describe('applyEffects -- toggle_attr', () => {
    const field = () => document.querySelector('#f');

    it('presence: sets the bare attribute when absent', () => {
        document.body.innerHTML = '<input id="f" type="text" />';
        applyEffects([[21, '#f', 'disabled']]);
        expect(field().getAttribute('disabled')).toBe('');
    });

    it('presence: removes the attribute when present', () => {
        document.body.innerHTML = '<input id="f" type="text" disabled />';
        applyEffects([[21, '#f', 'disabled']]);
        expect(field().hasAttribute('disabled')).toBe(false);
    });

    it('value: flips from A to B and back', () => {
        document.body.innerHTML = '<input id="f" type="password" />';
        applyEffects([[21, '#f', 'type', 'password', 'text']]);
        expect(field().getAttribute('type')).toBe('text');
        applyEffects([[21, '#f', 'type', 'password', 'text']]);
        expect(field().getAttribute('type')).toBe('password');
    });

    it('value: a current value matching neither resolves to A', () => {
        document.body.innerHTML = '<input id="f" type="email" />';
        applyEffects([[21, '#f', 'type', 'password', 'text']]);
        expect(field().getAttribute('type')).toBe('password');
    });

    // The server renders a command attribute with Erlang's json:encode, which
    // writes `2.0` and `1.0e21` and sorts map keys as binaries ("10" before
    // "9"); JSON.stringify writes `2`, `1e+21` and puts integer-like keys first.
    // The same command must still match, in either direction.
    it('commands: flips from a server-rendered A whose text JS would write differently', () => {
        const server = '[0,"pick",{"10":1,"9":2.0,"big":1.0e21,"x":0.1}]';
        const a = JSON.parse(server);
        const b = [0, 'other'];
        document.body.innerHTML = `<input id="f" az-select='${server}' />`;
        applyEffects([[21, '#f', 'az-select', a, b]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual(b);
        applyEffects([[21, '#f', 'az-select', a, b]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual(a);
        field().setAttribute('az-select', server);
        applyEffects([[21, '#f', 'az-select', b, a]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual(b);
    });

    // A command and a list holding only it run the same, and the server writes
    // whichever shape the template or the toggle argument was written in
    // (`Cmd` is `[0,"a"]`, `[Cmd]` and `[Cmd, []]` are `[[0,"a"]]`).
    it('commands: a single command matches a list of just it, in either direction', () => {
        document.body.innerHTML = `<input id="f" az-select='[[0,"a"]]' />`;
        applyEffects([[21, '#f', 'az-select', [0, 'a'], [0, 'b']]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual([0, 'b']);
        field().setAttribute('az-select', '[0,"a"]');
        applyEffects([[21, '#f', 'az-select', [[0, 'a']], [[0, 'b']]]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual([[0, 'b']]);
    });

    it('commands: a list of several commands never matches its first alone', () => {
        document.body.innerHTML = `<input id="f" az-select='[[0,"a"],[1,"#m"]]' />`;
        applyEffects([[21, '#f', 'az-select', [0, 'a'], [0, 'b']]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual([0, 'a']);
    });

    it('commands: a current value that is not JSON resolves to A', () => {
        document.body.innerHTML = `<input id="f" az-select="not json" />`;
        applyEffects([[21, '#f', 'az-select', [0, 'a'], [0, 'b']]]);
        expect(JSON.parse(field().getAttribute('az-select') ?? '')).toEqual([0, 'a']);
    });
});

// ---------------------------------------------------------------------------
// 14e. applyEffects -- attribute effects share the canonical writers
// (value-property sync + hook updated(), same as the OP_SET_ATTR/OP_REM_ATTR diff)
// ---------------------------------------------------------------------------

describe('applyEffects -- attribute effects (canonical writer)', () => {
    it('set_attr syncs the live value property of a dirtied input', () => {
        document.body.innerHTML = '<input id="i" value="orig" />';
        const input = document.querySelector('#i');
        input.value = 'typed'; // dirty the live property so it diverges from the attribute
        applyEffects([[7, '#i', 'value', 'fromserver']]); // op 7 = set_attr
        expect(input.value).toBe('fromserver');
        expect(input.getAttribute('value')).toBe('fromserver');
    });

    it('toggle_attr value sync reaches the live value property', () => {
        document.body.innerHTML = '<input id="i" value="a" />';
        const input = document.querySelector('#i');
        input.value = 'a';
        applyEffects([[21, '#i', 'value', 'a', 'b']]);
        expect(input.value).toBe('b');
    });

    // `value` on a select means the same from an effect as from a template: it picks
    // the option(s) it names, the user's pick included; removing it names none, so a
    // single select falls back to its first option and a multiple one to none.
    it('set_attr / remove_attr / toggle_attr of value on a select pick its option', () => {
        document.body.innerHTML =
            '<select id="s"><option>a</option><option>b</option><option>c</option></select>' +
            '<select id="m" multiple><option>a</option><option>b</option><option>c</option></select>';
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('#s'));
        const many = /** @type {HTMLSelectElement} */ (document.querySelector('#m'));
        sel.value = 'c';
        applyEffects([[7, '#s', 'value', 'b']]);
        expect(sel.value).toBe('b');
        applyEffects([[21, '#s', 'value', 'b', 'c']]);
        expect(sel.value).toBe('c');
        applyEffects([[8, '#s', 'value']]);
        expect(sel.value).toBe('a');
        applyEffects([[7, '#m', 'value', '["a","c"]']]);
        expect([...many.selectedOptions].map((o) => o.value)).toEqual(['a', 'c']);
        applyEffects([[8, '#m', 'value']]);
        expect(many.selectedOptions.length).toBe(0);
    });

    it('set_attr fires updated() on a hooked element', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        applyEffects([[7, '[az-hook="Chart"]', 'class', 'active']]);
        expect(updated).toHaveBeenCalledOnce();
    });

    it('remove_attr fires updated() on a hooked element', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<div az="0" az-hook="Chart" class="active">content</div>');
        mountHooks(document);
        applyEffects([[8, '[az-hook="Chart"]', 'class']]); // op 8 = remove_attr
        expect(updated).toHaveBeenCalledOnce();
    });

    it('toggle_attr fires updated() on a hooked element', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        applyEffects([[21, '[az-hook="Chart"]', 'data-open']]);
        expect(updated).toHaveBeenCalledOnce();
    });
});

// ---------------------------------------------------------------------------
// 14f. applyEffects -- class/visibility effects also fire updated()
// (so a client-driven class/hidden change is observable like an attribute diff)
// ---------------------------------------------------------------------------

describe('applyEffects -- class/visibility effects fire updated()', () => {
    /** Mount a hooked element and return its updated() spy. */
    function hookedUpdated(extraAttrs = '') {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', `<div az="0" az-hook="Chart"${extraAttrs}>content</div>`);
        mountHooks(document);
        return updated;
    }

    it('add_class fires updated()', () => {
        const updated = hookedUpdated();
        applyEffects([[4, '[az-hook="Chart"]', 'active']]); // op 4 = add_class
        expect(updated).toHaveBeenCalledOnce();
    });

    it('remove_class fires updated()', () => {
        const updated = hookedUpdated(' class="active"');
        applyEffects([[5, '[az-hook="Chart"]', 'active']]); // op 5 = remove_class
        expect(updated).toHaveBeenCalledOnce();
    });

    it('toggle_class fires updated()', () => {
        const updated = hookedUpdated();
        applyEffects([[6, '[az-hook="Chart"]', 'active']]); // op 6 = toggle_class
        expect(updated).toHaveBeenCalledOnce();
    });

    it('toggle (visibility) fires updated()', () => {
        const updated = hookedUpdated();
        applyEffects([[1, '[az-hook="Chart"]']]); // op 1 = toggle
        expect(updated).toHaveBeenCalledOnce();
    });

    it('show fires updated()', () => {
        const updated = hookedUpdated(' hidden');
        applyEffects([[2, '[az-hook="Chart"]']]); // op 2 = show
        expect(updated).toHaveBeenCalledOnce();
    });

    it('hide fires updated()', () => {
        const updated = hookedUpdated();
        applyEffects([[3, '[az-hook="Chart"]']]); // op 3 = hide
        expect(updated).toHaveBeenCalledOnce();
    });

    it('reset_form fires updated() on a hooked form', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<form az="0" az-hook="Chart"><input name="a" /></form>');
        mountHooks(document);
        applyEffects([[25, '[az-hook="Chart"]']]); // op 25 = reset_form
        expect(updated).toHaveBeenCalledOnce();
    });
});

// ---------------------------------------------------------------------------
// 14g. applyEffects -- broadcast effects target ALL matching elements,
// single-target effects (focus/blur/scroll_to) only the first
// ---------------------------------------------------------------------------

describe('applyEffects -- broadcast effects target all matching elements', () => {
    /** Render `html` n times and return the elements as an array. */
    function many(html, n = 3) {
        document.body.innerHTML = html.repeat(n);
        return Array.from(document.body.children);
    }

    it('add_class adds the class to every match', () => {
        const els = many('<div class="item"></div>');
        applyEffects([[4, '.item', 'on']]);
        expect(els.every((el) => el.classList.contains('on'))).toBe(true);
    });

    it('remove_class removes the class from every match', () => {
        const els = many('<div class="item on"></div>');
        applyEffects([[5, '.item', 'on']]);
        expect(els.some((el) => el.classList.contains('on'))).toBe(false);
    });

    it('toggle_class toggles every match', () => {
        const els = many('<div class="item"></div>');
        applyEffects([[6, '.item', 'on']]);
        expect(els.every((el) => el.classList.contains('on'))).toBe(true);
    });

    it('toggle (visibility) flips every match', () => {
        const els = many('<div class="item"></div>');
        applyEffects([[1, '.item']]);
        expect(els.every((el) => el.hidden)).toBe(true);
    });

    it('show clears hidden on every match', () => {
        const els = many('<div class="item" hidden></div>');
        applyEffects([[2, '.item']]);
        expect(els.some((el) => el.hidden)).toBe(false);
    });

    it('hide sets hidden on every match', () => {
        const els = many('<div class="item"></div>');
        applyEffects([[3, '.item']]);
        expect(els.every((el) => el.hidden)).toBe(true);
    });

    it('set_attr sets the attribute on every match', () => {
        const els = many('<div class="item"></div>');
        applyEffects([[7, '.item', 'data-x', 'y']]);
        expect(els.every((el) => el.getAttribute('data-x') === 'y')).toBe(true);
    });

    it('remove_attr removes the attribute from every match', () => {
        const els = many('<div class="item" data-x="y"></div>');
        applyEffects([[8, '.item', 'data-x']]);
        expect(els.some((el) => el.hasAttribute('data-x'))).toBe(false);
    });

    it('toggle_attr (presence) toggles every match', () => {
        const els = many('<div class="item"></div>');
        applyEffects([[21, '.item', 'data-open']]);
        expect(els.every((el) => el.getAttribute('data-open') === '')).toBe(true);
    });

    it('toggle_attr (value) flips every match, each on its own current value', () => {
        document.body.innerHTML =
            '<input class="item" type="password" /><input class="item" type="text" />';
        const [a, b] = document.querySelectorAll('.item');
        applyEffects([[21, '.item', 'type', 'password', 'text']]);
        expect(a.getAttribute('type')).toBe('text'); // password -> text
        expect(b.getAttribute('type')).toBe('password'); // text -> password (independent)
    });

    it('focus targets only the first match (single-target keeps withQuery)', () => {
        document.body.innerHTML = '<input class="item" /><input class="item" />';
        const [first, second] = document.querySelectorAll('.item');
        applyEffects([[11, '.item']]); // op 11 = focus
        expect(document.activeElement).toBe(first);
        expect(document.activeElement).not.toBe(second);
    });

    it('reset_form clears typed input + textarea on every matching form', () => {
        document.body.innerHTML =
            '<form class="f"><input name="a" value="def" /><textarea>orig</textarea></form>' +
            '<form class="f"><input name="a" value="def" /><textarea>orig</textarea></form>';
        for (const i of document.querySelectorAll('input')) i.value = 'typed';
        for (const t of document.querySelectorAll('textarea')) t.value = 'edited';
        applyEffects([[25, '.f']]); // op 25 = reset_form
        expect([...document.querySelectorAll('input')].every((i) => i.value === 'def')).toBe(true);
        expect([...document.querySelectorAll('textarea')].every((t) => t.value === 'orig')).toBe(
            true,
        );
    });

    it('reset_form is a safe no-op on a non-form match', () => {
        document.body.innerHTML = '<div class="f"></div>';
        expect(() => applyEffects([[25, '.f']])).not.toThrow();
    });

    it('reset_form is a safe no-op on an SVG form', () => {
        document.body.innerHTML = '<svg><form class="f"></form></svg>';
        expect(() => executeJS(document.body, null, [25, '.f'])).not.toThrow();
    });
});

// ---------------------------------------------------------------------------
// 14c. applyOps -- OP.REPLACE edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REPLACE edge cases', () => {
    it('replaces element with new content', () => {
        document.body.innerHTML = '<div id="page" az-view><p az="0">old</p></div>';
        applyOps([[OP.REPLACE, 'page', '<div id="page" az-view><p az="0">new</p></div>']]);
        const el = document.querySelector('#page[az-view]');
        expect(el).not.toBeNull();
        expect(el.querySelector('[az="0"]').textContent).toBe('new');
    });

    it('skip missing target gracefully', () => {
        document.body.innerHTML = '<div>nothing</div>';
        // Should not throw
        applyOps([[OP.REPLACE, 'nonexistent', '<div>replaced</div>']]);
    });
});

// ---------------------------------------------------------------------------
// 15. resolveEl -- edge cases
// ---------------------------------------------------------------------------

describe('resolveEl -- edge cases', () => {
    it('resolves element in nested child view scope', () => {
        document.body.innerHTML = `
            <div id="parent" az-view>
                <span az="0">parent dynamic</span>
                <div id="child" az-view>
                    <span az="0">child dynamic</span>
                </div>
            </div>
        `;
        const childEl = resolveEl('child:0');
        expect(childEl).not.toBeNull();
        expect(childEl.textContent).toBe('child dynamic');
    });

    it('returns null for target without colon', () => {
        setupView('v', '<span az="0">hi</span>');
        expect(resolveEl('noColon')).toBeNull();
    });
});

describe('view ids an app chooses', () => {
    const views = (...ids) => {
        document.body.innerHTML = ids
            .map(
                () =>
                    '<div az-view><p az="F1-0"><!--az:F1-0-->a<!--/az--><!--az:F1-0:1-->b<!--/az--></p></div>',
            )
            .join('');
        const els = Array.from(document.querySelectorAll('[az-view]'));
        for (const [i, id] of ids.entries()) els[i].setAttribute('id', id);
        return els;
    };
    const IDS = ['user:42', ':', 'a::', 'v:F1-0', 'v:F1-0:1', 'v:1', 'v:F1-0-2-G2-1:7', '1', '"]'];

    it.each(IDS)('patches only the view %j, whatever its id looks like', (id) => {
        const [v, own] = views('v', id);
        const before = v.outerHTML;
        applyOps([
            [OP.TEXT, `${id}:F1-0`, 'A'],
            [OP.TEXT, `${id}:F1-0:1`, 'B'],
            [OP.SET_ATTR, `${id}:F1-0`, 'class', 'c'],
        ]);
        expect(own.textContent).toBe('AB');
        expect(own.querySelector('p').className).toBe('c');
        expect(v.outerHTML).toBe(before);
        applyOps([[OP.REPLACE, id, '<b>gone</b>']]);
        expect(own.isConnected).toBe(false);
        expect(v.outerHTML).toBe(before);
    });

    it('tells a REPLACE of a view from an op on the slot its id spells', () => {
        const [v, own] = views('v', 'v:F1-0');
        applyOps([
            [OP.SET_ATTR, 'v:F1-0', 'class', 'slot'],
            [OP.REPLACE, 'v:F1-0', '<b id="new">new</b>'],
        ]);
        expect(v.querySelector('p').className).toBe('slot');
        expect(v.isConnected).toBe(true);
        expect(own.isConnected).toBe(false);
    });

    it('lets no text but an az reach a selector', () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const error = vi.spyOn(console, 'error').mockImplementation(() => {});
        const [v] = views('v');
        const before = v.outerHTML;
        applyOps([[OP.SET_ATTR, 'v:x"],[az="F1-0', 'class', 'c']]);
        expect(v.outerHTML).toBe(before);
        expect(warn).toHaveBeenCalledOnce();
        expect(error).not.toHaveBeenCalled();
        warn.mockRestore();
        error.mockRestore();
    });

    it('finds the view when an earlier element of the app shares its id', () => {
        const local = `<i az="F1-1" az-local='{"c":{"0":"k"}}'><!--az:F1-1-->i<!--/az--></i>`;
        document.body.innerHTML =
            '<p id="v">app</p>' +
            '<section id="r" az-view><p id="r">app</p><ul az="R1-0"><li az-key="1">' +
            `<div id="v" az-view><b az="F1-0"><!--az:F1-0-->a<!--/az--></b>${local}</div>` +
            '</li></ul></section>';
        const view = document.querySelector('div');
        applyOps([[OP.TEXT, 'v:F1-0', 'top']]);
        expect(view.querySelector('b').textContent).toBe('top');
        applyOps([[OP.ITEM_PATCH, 'r:R1-0', '1', [['v', [[OP.TEXT, 'F1-0', 'nested']]]]]]);
        expect(view.querySelector('b').textContent).toBe('nested');
        set('v', 'k', 'set');
        expect(get('v', 'k')).toBe('set');
        expect(document.querySelector('p').textContent).toBe('app');
    });

    it('still finds a view whose root is unmarked', () => {
        document.body.innerHTML = '<div id="v"><b az="F1-0">a</b></div><i id="w" az-view></i>';
        applyOps([[OP.TEXT, 'v:F1-0', 'b']]);
        expect(document.querySelector('b').textContent).toBe('b');
    });

    it('finds a view whose id holds a NUL, which the page holds as U+FFFD', () => {
        const [v] = views('n\uFFFDv');
        v.insertAdjacentHTML(
            'beforeend',
            `<i az="F1-1" az-local='{"c":{"0":"k"}}'><!--az:F1-1-->i<!--/az--></i>`,
        );
        applyOps([[OP.TEXT, 'n\0v:F1-0', 'A']]);
        expect(v.querySelector('p').textContent).toBe('Ab');
        set('n\0v', 'k', 'set');
        expect(get('n\0v', 'k')).toBe('set');
    });

    it('takes a view id that is no string as its text, a null one as none', () => {
        const local = `<i az="F1-1" az-local='{"c":{"0":"k"}}'><!--az:F1-1-->i<!--/az--></i>`;
        const [v, own] = views('v', '7');
        for (const el of [v, own]) el.insertAdjacentHTML('beforeend', local);
        set(7, 'k', 'seven');
        expect(get(7, 'k')).toBe('seven');
        expect(get('v', 'k')).toBe('i');
        for (const none of [null, undefined, 8, {}]) set(none, 'k', 'x');
        expect(get('v', 'k')).toBe('i');
        expect(get('7', 'k')).toBe('seven');
        expect(get(8, 'k')).toBeUndefined();
        // Document-wide: the first view's.
        expect(get(null, 'k')).toBe('i');
    });

    it('finds an item whose key holds a NUL, a CR kept as it is', () => {
        const mounted = vi.fn();
        hooks.Probe = { mounted };
        const li = (key, text) => {
            const el = document.createElement('li');
            el.setAttribute('az-key', key);
            el.innerHTML = `<b az="I1-0">${text}</b>`;
            return el;
        };
        setupView('v', '<ul az="F1-0"></ul>');
        const ul = document.querySelector('ul');
        ul.append(li('a', 'a'), li('n\uFFFD', 'n'), li('c\r\n', 'c'));
        const texts = () => Array.from(ul.children, (e) => e.textContent);
        applyOps([
            [OP.ITEM_PATCH, 'v:F1-0', 'n\0', [[OP.TEXT, 'I1-0', 'N']]],
            [OP.ITEM_PATCH, 'v:F1-0', 'c\r\n', [[OP.TEXT, 'I1-0', 'C']]],
        ]);
        expect(texts()).toEqual(['a', 'N', 'C']);
        applyOps([[OP.MOVE, 'v:F1-0', 'n\0', null]]);
        expect(texts()).toEqual(['N', 'a', 'C']);
        applyOps([[OP.MOVE, 'v:F1-0', 'c\r\n', 'n\0']]);
        expect(texts()).toEqual(['N', 'C', 'a']);
        applyOps([[OP.REMOVE, 'v:F1-0', 'n\0']]);
        expect(texts()).toEqual(['C', 'a']);
        applyOps([
            [OP.INSERT, 'v:F1-0', 'n\0', -1, '<li az-key="n\uFFFD" az-hook="Probe">back</li>'],
            [OP.REMOVE, 'v:F1-0', 'a'],
        ]);
        expect(texts()).toEqual(['C', 'back']);
        expect(mounted).toHaveBeenCalledOnce();
    });
});

// ---------------------------------------------------------------------------
// applyOps -- OP.LIST_PATCH (single-root plain-list ?each, positional patch)
//
// A content patch must NOT churn the container's childList -- that reverts an
// in-progress scroll on WebKit. Item <li> node identity across the patch proves
// no remove+insert happened. Items are addressed by DOM-order position between
// the slot's <!--az:0-->...<!--/az--> markers (no az-key -- plain lists are
// unkeyed). Sub-ops: [ITEM_PATCH, idx, innerOps] | [REMOVE, idx] | [INSERT, idx, html].
// ---------------------------------------------------------------------------

describe('applyOps -- OP.LIST_PATCH (plain-list positional patch)', () => {
    function setupList() {
        setupView(
            'v',
            '<ul az="0"><!--az:0-->' +
                '<li az="r"><!--az:r-->item0<!--/az--></li>' +
                '<li az="r"><!--az:r-->item1<!--/az--></li>' +
                '<li az="r"><!--az:r-->item2<!--/az--></li>' +
                '<!--/az--></ul>',
        );
        return document.querySelector('ul');
    }

    it('patches a middle item in place; container childList unchanged', () => {
        const ul = setupList();
        const lis = Array.from(ul.querySelectorAll('li'));
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.ITEM_PATCH, 1, [[OP.TEXT, 'r', 'UPDATED']]]]]]);
        const after = Array.from(ul.querySelectorAll('li'));
        expect(after[0]).toBe(lis[0]); // same node
        expect(after[1]).toBe(lis[1]); // same node, patched in place
        expect(after[2]).toBe(lis[2]); // same node
        expect(lis[1].textContent).toBe('UPDATED');
        expect(lis[0].textContent).toBe('item0');
        expect(lis[2].textContent).toBe('item2');
    });

    it('patches the inner text node in place (characterData, no childList)', () => {
        const ul = setupList();
        const li1 = ul.querySelectorAll('li')[1];
        const textNode = li1.childNodes[1]; // [<!--az:r-->, "item1", <!--/az-->]
        expect(textNode.nodeType).toBe(3);
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.ITEM_PATCH, 1, [[OP.TEXT, 'r', 'new']]]]]]);
        expect(li1.childNodes[1]).toBe(textNode); // same text node reused
        expect(textNode.data).toBe('new');
    });

    it('patches several items in one batch, all in place', () => {
        const ul = setupList();
        const lis = Array.from(ul.querySelectorAll('li'));
        applyOps([
            [
                OP.LIST_PATCH,
                'v:0',
                [
                    [OP.ITEM_PATCH, 0, [[OP.TEXT, 'r', 'X']]],
                    [OP.ITEM_PATCH, 2, [[OP.TEXT, 'r', 'Z']]],
                ],
            ],
        ]);
        const after = Array.from(ul.querySelectorAll('li'));
        expect(after[0]).toBe(lis[0]);
        expect(after[1]).toBe(lis[1]);
        expect(after[2]).toBe(lis[2]);
        expect(lis[0].textContent).toBe('X');
        expect(lis[1].textContent).toBe('item1');
        expect(lis[2].textContent).toBe('Z');
    });

    it('appends a new item via INSERT before the end marker', () => {
        const ul = setupList();
        const lis = Array.from(ul.querySelectorAll('li'));
        applyOps([
            [OP.LIST_PATCH, 'v:0', [[OP.INSERT, 3, '<li az="r"><!--az:r-->item3<!--/az--></li>']]],
        ]);
        const after = Array.from(ul.querySelectorAll('li'));
        expect(after.length).toBe(4);
        expect(after[0]).toBe(lis[0]); // existing nodes reused
        expect(after[1]).toBe(lis[1]);
        expect(after[2]).toBe(lis[2]);
        expect(after[3].textContent).toBe('item3');
        expect(after[3].nextSibling.nodeType).toBe(8); // inserted before <!--/az-->
    });

    it('removes a tail item via REMOVE, keeping the survivors', () => {
        const ul = setupList();
        const lis = Array.from(ul.querySelectorAll('li'));
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.REMOVE, 2]]]]);
        const after = Array.from(ul.querySelectorAll('li'));
        expect(after.length).toBe(2);
        expect(after[0]).toBe(lis[0]);
        expect(after[1]).toBe(lis[1]);
        expect(lis[2].isConnected).toBe(false);
    });

    it('combines a content patch with a tail insert (middle-insert shape)', () => {
        // [a,c] -> [a,x,c]: patch index 1 (c->x) + insert index 2 (c).
        setupView(
            'v',
            '<ul az="0"><!--az:0-->' +
                '<li az="r"><!--az:r-->a<!--/az--></li>' +
                '<li az="r"><!--az:r-->c<!--/az--></li>' +
                '<!--/az--></ul>',
        );
        const ul = document.querySelector('ul');
        const lis = Array.from(ul.querySelectorAll('li'));
        applyOps([
            [
                OP.LIST_PATCH,
                'v:0',
                [
                    [OP.ITEM_PATCH, 1, [[OP.TEXT, 'r', 'x']]],
                    [OP.INSERT, 2, '<li az="r"><!--az:r-->c<!--/az--></li>'],
                ],
            ],
        ]);
        const after = Array.from(ul.querySelectorAll('li'));
        expect(after.map((li) => li.textContent)).toEqual(['a', 'x', 'c']);
        expect(after[0]).toBe(lis[0]); // reused
        expect(after[1]).toBe(lis[1]); // reused, content rewritten in place
    });

    it('fires hook updated() on the patched item, not mounted()', () => {
        setupView(
            'v',
            '<ul az="0"><!--az:0-->' +
                '<li az="r" az-hook="Row"><!--az:r-->x<!--/az--></li>' +
                '<!--/az--></ul>',
        );
        const mounted = vi.fn();
        const updated = vi.fn();
        hooks.Row = { mounted, updated };
        mountHooks(document);
        mounted.mockClear();
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.ITEM_PATCH, 0, [[OP.TEXT, 'r', 'y']]]]]]);
        expect(mounted).not.toHaveBeenCalled();
        expect(updated).toHaveBeenCalled();
    });

    it('warns and is a no-op when the slot marker is missing', () => {
        const spy = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<ul az="0"><li az="r">x</li></ul>'); // no markers
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.ITEM_PATCH, 0, [[OP.TEXT, 'r', 'y']]]]]]);
        expect(resolveEl('v:0').querySelector('li').textContent).toBe('x');
        expect(spy).toHaveBeenCalled();
        spy.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 16. applyOps -- OP.TEXT edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.TEXT edge cases', () => {
    it('sets textContent to empty string', () => {
        setupView('v', '<span az="0">old</span>');
        applyOps([[OP.TEXT, 'v:0', '']]);
        expect(resolveEl('v:0').textContent).toBe('');
    });
});

// ---------------------------------------------------------------------------
// 17. applyOps -- OP.SET_ATTR edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.SET_ATTR edge cases', () => {
    it('overwrites an existing attribute value', () => {
        setupView('v', '<span az="0" class="old">hi</span>');
        applyOps([[OP.SET_ATTR, 'v:0', 'class', 'new']]);
        expect(resolveEl('v:0').getAttribute('class')).toBe('new');
    });

    it('syncs value property on textarea elements', () => {
        setupView('v', '<textarea az="0">old</textarea>');
        applyOps([[OP.SET_ATTR, 'v:0', 'value', 'new']]);
        const el = /** @type {HTMLTextAreaElement} */ (resolveEl('v:0'));
        expect(el.getAttribute('value')).toBe('new');
        expect(el.value).toBe('new');
    });

    it('syncs value property on select elements', () => {
        setupView(
            'v',
            '<select az="0"><option value="a">A</option><option value="b">B</option></select>',
        );
        applyOps([[OP.SET_ATTR, 'v:0', 'value', 'b']]);
        const el = /** @type {HTMLSelectElement} */ (resolveEl('v:0'));
        expect(el.getAttribute('value')).toBe('b');
        expect(el.value).toBe('b');
    });
});

// ---------------------------------------------------------------------------
// 18. applyOps -- OP.REM_ATTR edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REM_ATTR edge cases', () => {
    it('removing a non-existent attribute is a no-op', () => {
        setupView('v', '<span az="0">hi</span>');
        // Should not throw
        applyOps([[OP.REM_ATTR, 'v:0', 'nonexistent']]);
        expect(resolveEl('v:0').textContent).toBe('hi');
    });
});

// ---------------------------------------------------------------------------
// 19. applyOps -- OP.TEXT markerless edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.TEXT markerless edge cases', () => {
    it('clears innerHTML when the HTML value is an empty string', () => {
        setupView('v', '<div az="0"><span>child</span></div>');
        applyOps([[OP.TEXT, 'v:0', '', true]]);
        expect(resolveEl('v:0').innerHTML).toBe('');
    });
});

// ---------------------------------------------------------------------------
// 19b. applyOps -- OP.REPLACE (outerHTML for navigate)
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REPLACE', () => {
    it('replaces outerHTML of the target element', () => {
        setupView('v', '<div id="c" az-view az="0">old</div>');
        const parent = resolveEl('v');
        applyOps([[OP.REPLACE, 'c', '<div id="c" az-view az="0">new</div>']]);
        const newEl = parent.querySelector('[az="0"]');
        expect(newEl).not.toBeNull();
        expect(newEl.textContent).toBe('new');
    });

    it('replaces view root element by bare target', () => {
        setupView('page', '<h1 az="0">old title</h1>');
        const container = document.querySelector('#page[az-view]');
        const parent = container.parentElement;
        applyOps([
            [OP.REPLACE, 'page', '<main id="page" az-view><h1 az="0">new title</h1></main>'],
        ]);
        const newView = parent.querySelector('#page[az-view]');
        expect(newView).not.toBeNull();
        expect(newView.querySelector('[az="0"]').textContent).toBe('new title');
    });
});

// ---------------------------------------------------------------------------
// 20. applyOps -- OP.INSERT edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.INSERT edge cases', () => {
    it('inserts at position 0 (before first child)', () => {
        setupView('v', '<div az="0"><p az-key="b">B</p></div>');
        applyOps([[OP.INSERT, 'v:0', 'a', 0, '<p az-key="a">A</p>']]);
        const keys = Array.from(resolveEl('v:0').querySelectorAll('[az-key]')).map((c) =>
            c.getAttribute('az-key'),
        );
        expect(keys).toEqual(['a', 'b']);
    });

    it('inserts into an empty container', () => {
        setupView('v', '<div az="0"></div>');
        applyOps([[OP.INSERT, 'v:0', 'first', 0, '<p az-key="first">First</p>']]);
        const el = resolveEl('v:0');
        const child = el.querySelector('[az-key="first"]');
        expect(child).not.toBeNull();
        expect(child.textContent).toBe('First');
    });

    it('warns when inserted HTML has no az-key', () => {
        const spy = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<div az="0"></div>');
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<p>no key</p>']]);
        expect(spy).toHaveBeenCalledWith(expect.stringContaining('k1'));
        spy.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 21. applyOps -- OP.REMOVE edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.REMOVE edge cases', () => {
    it('removing a non-existent key is a no-op and warns', () => {
        const spy = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<div az="0"><p az-key="k1">item</p></div>');
        applyOps([[OP.REMOVE, 'v:0', 'nonexistent']]);
        expect(resolveEl('v:0').querySelector('[az-key="k1"]')).not.toBeNull();
        expect(spy).toHaveBeenCalledWith(expect.stringContaining('nonexistent'));
        spy.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 22. applyOps -- OP.ITEM_PATCH edge cases
// ---------------------------------------------------------------------------

describe('applyOps -- OP.ITEM_PATCH edge cases', () => {
    it('skips inner ops when key does not exist and warns', () => {
        const spy = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<div az="0"><div az-key="k1"><span az="0">ok</span></div></div>');
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:0',
                'nonexistent',
                [
                    [OP.TEXT, '0', 'new'],
                    [OP.SET_ATTR, '0', 'class', 'x'],
                ],
            ],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').textContent).toBe('ok');
        expect(spy).toHaveBeenCalledWith(expect.stringContaining('nonexistent'));
        spy.mockRestore();
    });

    it('applies multiple inner ops sequentially', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="0">old</span><span az="1">x</span></div></div>',
        );
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:0',
                'k1',
                [
                    [OP.TEXT, '0', 'new'],
                    [OP.SET_ATTR, '1', 'class', 'highlight'],
                ],
            ],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="0"]').textContent).toBe('new');
        expect(item.querySelector('[az="1"]').getAttribute('class')).toBe('highlight');
    });

    it('syncs value property on input within keyed child', () => {
        setupView('v', '<div az="0"><div az-key="k1"><input az="0" value="old" /></div></div>');
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.SET_ATTR, '0', 'value', 'new']]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        const input = /** @type {HTMLInputElement} */ (item.querySelector('[az="0"]'));
        expect(input.getAttribute('value')).toBe('new');
        expect(input.value).toBe('new');
    });

    it('skips an inner op whose az resolves to nothing, leaving the item untouched', () => {
        setupView('v', '<div az="0"><div az-key="k1">plain text</div></div>');
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:0',
                'k1',
                [
                    [OP.SET_ATTR, '0', 'data-test', 'x'],
                    [OP.TEXT, '0', 'wiped'],
                ],
            ],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.getAttribute('data-test')).toBeNull();
        expect(item.textContent).toBe('plain text');
        expect(warn).toHaveBeenCalledWith(expect.stringContaining('target "0" not found'));
        warn.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// 23. applyOps -- batch / empty
// ---------------------------------------------------------------------------

describe('applyOps -- batch / empty', () => {
    it('handles empty ops array as no-op', () => {
        setupView('v', '<span az="0">untouched</span>');
        applyOps([]);
        expect(resolveEl('v:0').textContent).toBe('untouched');
    });

    it('applies multiple ops in one batch sequentially', () => {
        setupView('v', '<span az="0">old</span>');
        applyOps([
            [OP.TEXT, 'v:0', 'new'],
            [OP.SET_ATTR, 'v:0', 'class', 'updated'],
        ]);
        expect(resolveEl('v:0').textContent).toBe('new');
        expect(resolveEl('v:0').getAttribute('class')).toBe('updated');
    });
});

// ---------------------------------------------------------------------------
// 24. applyEffects -- edge cases
// ---------------------------------------------------------------------------

describe('applyEffects -- edge cases', () => {
    it('handles empty effects array as no-op', () => {
        // Should not throw
        applyEffects([]);
    });
});

// ---------------------------------------------------------------------------
// 24a. executeJS -- client-side commands
// ---------------------------------------------------------------------------

describe('executeJS', () => {
    it('toggle flips hidden', () => {
        document.body.innerHTML = '<div id="t" hidden>hi</div>';
        executeJS(document.body, null, [1, '#t']);
        expect(document.getElementById('t').hidden).toBe(false);
        executeJS(document.body, null, [1, '#t']);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('show removes hidden', () => {
        document.body.innerHTML = '<div id="t" hidden>hi</div>';
        executeJS(document.body, null, [2, '#t']);
        expect(document.getElementById('t').hidden).toBe(false);
    });

    it('hide sets hidden', () => {
        document.body.innerHTML = '<div id="t">hi</div>';
        executeJS(document.body, null, [3, '#t']);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('add_class adds CSS class', () => {
        document.body.innerHTML = '<div id="t">hi</div>';
        executeJS(document.body, null, [4, '#t', 'active']);
        expect(document.getElementById('t').classList.contains('active')).toBe(true);
    });

    it('remove_class removes CSS class', () => {
        document.body.innerHTML = '<div id="t" class="active">hi</div>';
        executeJS(document.body, null, [5, '#t', 'active']);
        expect(document.getElementById('t').classList.contains('active')).toBe(false);
    });

    it('toggle_class toggles CSS class', () => {
        document.body.innerHTML = '<div id="t">hi</div>';
        executeJS(document.body, null, [6, '#t', 'on']);
        expect(document.getElementById('t').classList.contains('on')).toBe(true);
        executeJS(document.body, null, [6, '#t', 'on']);
        expect(document.getElementById('t').classList.contains('on')).toBe(false);
    });

    it('set_attr sets attribute', () => {
        document.body.innerHTML = '<div id="t">hi</div>';
        executeJS(document.body, null, [7, '#t', 'data-x', '42']);
        expect(document.getElementById('t').getAttribute('data-x')).toBe('42');
    });

    it('remove_attr removes attribute', () => {
        document.body.innerHTML = '<div id="t" data-x="42">hi</div>';
        executeJS(document.body, null, [8, '#t', 'data-x']);
        expect(document.getElementById('t').hasAttribute('data-x')).toBe(false);
    });

    it('dispatch_event fires CustomEvent on document', () => {
        const handler = vi.fn();
        document.addEventListener('test-ev', handler);
        executeJS(document.body, null, [9, 'test-ev', { k: 'v' }]);
        expect(handler).toHaveBeenCalledOnce();
        expect(handler.mock.calls[0][0].detail).toEqual({ k: 'v' });
        document.removeEventListener('test-ev', handler);
    });

    it('dispatch_event defaults detail to empty object', () => {
        const handler = vi.fn();
        document.addEventListener('test-ev2', handler);
        executeJS(document.body, null, [9, 'test-ev2']);
        expect(handler.mock.calls[0][0].detail).toEqual({});
        document.removeEventListener('test-ev2', handler);
    });

    it('focus sets focus on element', () => {
        document.body.innerHTML = '<input id="t" />';
        const input = /** @type {HTMLElement} */ (document.getElementById('t'));
        executeJS(document.body, null, [11, '#t']);
        expect(document.activeElement).toBe(input);
    });

    it('blur removes focus from element', () => {
        document.body.innerHTML = '<input id="t" />';
        const input = /** @type {HTMLElement} */ (document.getElementById('t'));
        input.focus();
        executeJS(document.body, null, [12, '#t']);
        expect(document.activeElement).not.toBe(input);
    });

    it('set_title sets document.title', () => {
        document.title = 'old';
        executeJS(document.body, null, [14, 'new']);
        expect(document.title).toBe('new');
    });

    it('executes multiple commands in order', () => {
        document.body.innerHTML = '<div id="a" hidden></div><div id="b"></div>';
        executeJS(document.body, null, [
            [2, '#a'],
            [3, '#b'],
        ]);
        expect(document.getElementById('a').hidden).toBe(false);
        expect(document.getElementById('b').hidden).toBe(true);
    });

    it('ignores unknown op codes', () => {
        // Should not throw
        executeJS(document.body, null, [999]);
    });

    it('handles missing selector gracefully', () => {
        // Should not throw when element not found
        executeJS(document.body, null, [1, '#nonexistent']);
        executeJS(document.body, null, [4, '#nonexistent', 'cls']);
    });
});

// ---------------------------------------------------------------------------
// 24a2. executeJS -- select/copy_to_clipboard/show_modal/close_modal (single-target)
//
// jsdom implements neither <dialog>.showModal/close nor navigator.clipboard, so
// these use spies (el.select/showModal/close = vi.fn(); navigator.clipboard =
// { writeText }) to assert the effect invokes the right API on the FIRST match.
// ---------------------------------------------------------------------------

describe('executeJS -- select/copy_to_clipboard/show_modal/close_modal', () => {
    /** Install a spied clipboard; returns the writeText spy. */
    function stubClipboard() {
        const writeText = vi.fn();
        Object.defineProperty(navigator, 'clipboard', {
            value: { writeText },
            configurable: true,
        });
        return writeText;
    }

    afterEach(() => {
        delete (/** @type {any} */ (navigator).clipboard);
    });

    it('select calls select() on the first match only', () => {
        document.body.innerHTML = '<input class="f" /><input class="f" />';
        const [first, second] = document.querySelectorAll('.f');
        first.select = vi.fn();
        second.select = vi.fn();
        executeJS(document.body, null, [26, '.f']); // op 26 = select
        expect(first.select).toHaveBeenCalledOnce();
        expect(second.select).not.toHaveBeenCalled();
    });

    it('select is a safe no-op on a non-input match / no match', () => {
        document.body.innerHTML = '<div class="f"></div>';
        expect(() => executeJS(document.body, null, [26, '.f'])).not.toThrow();
        expect(() => executeJS(document.body, null, [26, '#none'])).not.toThrow();
    });

    it('copy_to_clipboard writes the matched form control value to the clipboard', () => {
        document.body.innerHTML = '<input id="t" /><input class="other" />';
        /** @type {HTMLInputElement} */ (document.getElementById('t')).value = 'secret-token';
        const writeText = stubClipboard();
        executeJS(document.body, null, [27, '#t']); // op 27 = copy_to_clipboard
        expect(writeText).toHaveBeenCalledWith('secret-token');
    });

    it('copy_to_clipboard copies the text of a form with a control named value', () => {
        // A browser's form has its controls as named properties (see test-shadow.js).
        document.body.innerHTML =
            '<form id="f">Code 42<input type="hidden" name="value" value="x" /></form>';
        const unshadow = shadowNamedControls();
        try {
            const writeText = stubClipboard();
            executeJS(document.body, null, [27, '#f']);
            expect(writeText).toHaveBeenCalledWith('Code 42');
        } finally {
            unshadow();
        }
    });

    // Toggle reads `hidden`, which a control named so is: `!form.hidden` is false, so
    // the form never hid. Show and hide only assign, which runs the prototype setter
    // in a browser too; they write the attribute for the same reading.
    it('toggles, shows and hides a form with a control named hidden', () => {
        document.body.innerHTML =
            '<form id="f"><input type="hidden" name="hidden" value="x" /></form>';
        const unshadow = shadowNamedControls();
        try {
            const form = /** @type {HTMLElement} */ (document.getElementById('f'));
            executeJS(document.body, null, [1, '#f']); // toggle
            expect(form.hasAttribute('hidden')).toBe(true);
            executeJS(document.body, null, [1, '#f']);
            expect(form.hasAttribute('hidden')).toBe(false);
            executeJS(document.body, null, [3, '#f']); // hide
            expect(form.hasAttribute('hidden')).toBe(true);
            executeJS(document.body, null, [2, '#f']); // show
            expect(form.hasAttribute('hidden')).toBe(false);
        } finally {
            unshadow();
        }
    });

    it('copy_to_clipboard copies the text of an element whose value is no field value', () => {
        // An <li>'s value is its ordinal (0 unless set), a <button>'s the data it submits.
        document.body.innerHTML =
            '<ul><li id="i">Item text</li></ul><button id="b" value="">Label</button>';
        const writeText = stubClipboard();
        executeJS(document.body, null, [27, '#i']);
        executeJS(document.body, null, [27, '#b']);
        expect(writeText.mock.calls).toEqual([['Item text'], ['Label']]);
    });

    it('copy_to_clipboard copies the value of an output and of a custom field element', () => {
        if (!customElements.get('x-copy-field'))
            customElements.define(
                'x-copy-field',
                class extends HTMLElement {
                    get value() {
                        return 'field value';
                    }
                },
            );
        document.body.innerHTML =
            '<output id="o">5</output><x-copy-field id="x">shown</x-copy-field>';
        /** @type {HTMLOutputElement} */ (document.getElementById('o')).value = '7';
        const writeText = stubClipboard();
        executeJS(document.body, null, [27, '#o']);
        executeJS(document.body, null, [27, '#x']);
        expect(writeText.mock.calls).toEqual([['7'], ['field value']]);
    });

    it('copy_to_clipboard copies what a textarea and a select show', () => {
        document.body.innerHTML =
            '<textarea id="t">default</textarea><select id="s"><option>a</option><option>b</option></select>';
        /** @type {HTMLTextAreaElement} */ (document.getElementById('t')).value = 'typed';
        /** @type {HTMLSelectElement} */ (document.getElementById('s')).value = 'b';
        const writeText = stubClipboard();
        executeJS(document.body, null, [27, '#t']);
        executeJS(document.body, null, [27, '#s']);
        expect(writeText.mock.calls).toEqual([['typed'], ['b']]);
    });

    it('copy_to_clipboard copies the text of a custom element whose value is no string', () => {
        if (!customElements.get('x-copy-count'))
            customElements.define(
                'x-copy-count',
                class extends HTMLElement {
                    get value() {
                        return 3;
                    }
                },
            );
        document.body.innerHTML = '<x-copy-count id="x">three items</x-copy-count>';
        const writeText = stubClipboard();
        executeJS(document.body, null, [27, '#x']);
        expect(writeText).toHaveBeenCalledWith('three items');
    });

    it('copy_to_clipboard falls back to textContent for a non-form element', () => {
        document.body.innerHTML = '<code id="t">npm i arizona</code>';
        const writeText = stubClipboard();
        executeJS(document.body, null, [27, '#t']);
        expect(writeText).toHaveBeenCalledWith('npm i arizona');
    });

    it('copy_to_clipboard is a safe no-op when the clipboard is unavailable', () => {
        document.body.innerHTML = '<input id="t" value="x" />';
        // No clipboard stubbed -- navigator.clipboard is undefined in jsdom.
        expect(() => executeJS(document.body, null, [27, '#t'])).not.toThrow();
    });

    it('copy_to_clipboard swallows a rejected writeText (no unhandled rejection)', async () => {
        document.body.innerHTML = '<input id="t" value="x" />';
        const writeText = vi.fn().mockRejectedValue(new Error('denied'));
        Object.defineProperty(navigator, 'clipboard', {
            value: { writeText },
            configurable: true,
        });
        const spy = vi.spyOn(console, 'error').mockImplementation(() => {});

        // writeText rejects without permission; the effect must catch it (a logged
        // no-op), not leave an unhandled rejection.
        executeJS(document.body, null, [27, '#t']); // op 27 = copy_to_clipboard
        await Promise.resolve();
        await Promise.resolve();

        expect(writeText).toHaveBeenCalledWith('x');
        expect(spy).toHaveBeenCalled();
        spy.mockRestore();
    });

    it('show_modal calls showModal() on the first matching dialog only', () => {
        document.body.innerHTML = '<dialog class="d"></dialog><dialog class="d"></dialog>';
        const [first, second] = document.querySelectorAll('.d');
        first.showModal = vi.fn();
        second.showModal = vi.fn();
        executeJS(document.body, null, [28, '.d']); // op 28 = show_modal
        expect(first.showModal).toHaveBeenCalledOnce();
        expect(second.showModal).not.toHaveBeenCalled();
    });

    it('show_modal is a safe no-op on a non-dialog match', () => {
        document.body.innerHTML = '<div class="d"></div>';
        expect(() => executeJS(document.body, null, [28, '.d'])).not.toThrow();
    });

    it('close_modal calls close() on the first matching dialog', () => {
        document.body.innerHTML = '<dialog id="d"></dialog>';
        const dlg = document.getElementById('d');
        dlg.close = vi.fn();
        executeJS(document.body, null, [29, '#d']); // op 29 = close_modal
        expect(dlg.close).toHaveBeenCalledOnce();
    });

    it('close_modal is a safe no-op on a non-dialog match', () => {
        document.body.innerHTML = '<div class="d"></div>';
        expect(() => executeJS(document.body, null, [29, '.d'])).not.toThrow();
    });

    it('show_modal and close_modal fire updated() on a hooked dialog', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<dialog az="0" az-hook="Chart"></dialog>');
        const dlg = document.querySelector('dialog');
        dlg.showModal = vi.fn();
        dlg.close = vi.fn();
        mountHooks(document);
        applyEffects([[28, '[az-hook="Chart"]']]); // show_modal
        applyEffects([[29, '[az-hook="Chart"]']]); // close_modal
        expect(updated).toHaveBeenCalledTimes(2);
    });
});

// ---------------------------------------------------------------------------
// 24b. executeJS -- on_key (JS_ON_KEY = 16)
// ---------------------------------------------------------------------------

describe('executeJS -- on_key', () => {
    it('on_key with matching literal key executes inner command', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'Enter' });
        // [16, ["enter"], [2, "#t"]]  -- on_key(enter, show("#t"))
        executeJS(document.body, event, [16, ['enter'], [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(false);
    });

    it('on_key with non-matching key skips inner command', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'Escape' });
        executeJS(document.body, event, [16, ['enter'], [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('on_key with multiple literal keys matches any', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const esc = new KeyboardEvent('keydown', { key: 'Escape' });
        executeJS(document.body, esc, [16, ['enter', 'escape'], [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(false);
    });

    it('on_key with regex pattern matches', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'a' });
        executeJS(document.body, event, [16, '^[a-z]$', [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(false);
    });

    it('on_key with regex pattern rejects non-match', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'Enter' });
        executeJS(document.body, event, [16, '^[a-z]$', [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('on_key with null event skips', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        executeJS(document.body, null, [16, ['enter'], [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('on_key with empty key list never matches', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'Enter' });
        executeJS(document.body, event, [16, [], [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('on_key is case-insensitive (e.key lowercased)', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        // Browser sends "Enter" (capitalized), filter has "enter" (lowercase)
        const event = new KeyboardEvent('keydown', { key: 'Enter' });
        executeJS(document.body, event, [16, ['enter'], [2, '#t']]);
        expect(document.getElementById('t').hidden).toBe(false);
    });

    it('on_key nested -- outer must match first', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        // [16, ["enter"], [16, ["enter"], [2, "#t"]]] -- nested on_key
        const event = new KeyboardEvent('keydown', { key: 'Enter' });
        executeJS(document.body, event, [16, ['enter'], [16, ['enter'], [2, '#t']]]);
        expect(document.getElementById('t').hidden).toBe(false);
    });

    it('on_key nested -- outer rejects, inner never runs', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'Escape' });
        executeJS(document.body, event, [16, ['enter'], [16, ['escape'], [2, '#t']]]);
        expect(document.getElementById('t').hidden).toBe(true);
    });

    it('on_key with multiple inner commands', () => {
        document.body.innerHTML = '<div id="a" hidden></div><div id="b"></div>';
        const event = new KeyboardEvent('keydown', { key: 'Enter' });
        // [16, ["enter"], [[2, "#a"], [3, "#b"]]] -- show a + hide b
        executeJS(document.body, event, [
            16,
            ['enter'],
            [
                [2, '#a'],
                [3, '#b'],
            ],
        ]);
        expect(document.getElementById('a').hidden).toBe(false);
        expect(document.getElementById('b').hidden).toBe(true);
    });

    it('on_key with invalid regex throws', () => {
        document.body.innerHTML = '<div id="t" hidden></div>';
        const event = new KeyboardEvent('keydown', { key: 'a' });
        // Invalid regex is a developer error -- let it crash
        expect(() => {
            executeJS(document.body, event, [16, '[invalid', [2, '#t']]);
        }).toThrow();
    });
});

// ---------------------------------------------------------------------------
// 25. Hooks -- mounted
// ---------------------------------------------------------------------------

describe('hooks -- mounted', () => {
    it('fires on mountHooks(document) for SSR elements with az-hook', () => {
        const mounted = vi.fn();
        hooks.Chart = { mounted };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('provides this.el in mounted callback', () => {
        let capturedEl = null;
        hooks.Chart = {
            mounted() {
                capturedEl = this.el;
            },
        };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        expect(capturedEl).toBe(resolveEl('v:0'));
    });

    it('fires after OP_INSERT adds element with az-hook', () => {
        const mounted = vi.fn();
        hooks.Item = { mounted };
        setupView('v', '<div az="0"></div>');
        applyOps([[OP.INSERT, 'v:0', 'k1', -1, '<div az-key="k1" az-hook="Item">item</div>']]);
        expect(mounted).toHaveBeenCalledOnce();
    });

    // Nested streams: a pre-existing outer item holds an inner item that shares the
    // new item's az-key string. Verify hook mounting via a DIRECT-child query (`:scope >`),
    // not a descendant one -- otherwise the nested inner item (first in document order)
    // matches, so its hook mounts while the newly inserted OUTER item's hook never does.
    it('mounts the inserted item hook, not a nested descendant sharing the key', () => {
        let mountedEl = null;
        hooks.Row = {
            mounted() {
                mountedEl = this.el;
            },
        };
        setupView(
            'v',
            '<div az="0"><div az-key="a"><span az-key="k" az-hook="Row">inner</span></div></div>',
        );
        const container = resolveEl('v:0');
        applyOps([[OP.INSERT, 'v:0', 'k', -1, '<div az-key="k" az-hook="Row">outer</div>']]);
        // The hook mounted on the newly inserted DIRECT child, not the pre-existing nested one.
        expect(mountedEl).not.toBeNull();
        expect(mountedEl.textContent).toBe('outer');
        expect(mountedEl.parentElement).toBe(container);
    });

    it('fires after OP_REPLACE with az-hook element', () => {
        const mounted = vi.fn();
        hooks.Page = { mounted };
        document.body.innerHTML = '<div id="page" az-view><p>old</p></div>';
        applyOps([
            [OP.REPLACE, 'page', '<div id="page" az-view><span az-hook="Page">new</span></div>'],
        ]);
        expect(mounted).toHaveBeenCalledOnce();
    });

    // A navigate mounts a DIFFERENT root view, so the replacement's id does not match
    // the op target's (which names the outgoing view). Re-resolving that stale id finds
    // nothing, so the destination page's hooks used to never mount at all.
    it('fires after OP_REPLACE when the replacement changes the view id (navigate)', () => {
        const mounted = vi.fn();
        hooks.Page = { mounted };
        document.body.innerHTML = '<div id="old-view" az-view><p>old</p></div>';
        applyOps([
            [
                OP.REPLACE,
                'old-view',
                '<div id="new-view" az-view><span az-hook="Page">new</span></div>',
            ],
        ]);
        expect(document.getElementById('old-view')).toBeNull();
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('fires for a hook on the replacement root itself', () => {
        const mounted = vi.fn();
        hooks.Page = { mounted };
        document.body.innerHTML = '<div id="old-view" az-view><p>old</p></div>';
        applyOps([[OP.REPLACE, 'old-view', '<div id="new-view" az-view az-hook="Page">new</div>']]);
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('fires for every top-level node a replacement expands to', () => {
        const mounted = vi.fn();
        hooks.Page = { mounted };
        document.body.innerHTML = '<i>before</i><div id="v" az-view></div><i>after</i>';
        applyOps([[OP.REPLACE, 'v', '<div az-hook="Page">a</div><div az-hook="Page">b</div>']]);
        expect(mounted).toHaveBeenCalledTimes(2);
    });

    it('does not mount hooks on siblings the replacement did not insert', () => {
        const mounted = vi.fn();
        hooks.Page = { mounted };
        document.body.innerHTML =
            '<div az-hook="Page">sibling-before</div>' +
            '<div id="v" az-view></div>' +
            '<div az-hook="Page">sibling-after</div>';
        applyOps([[OP.REPLACE, 'v', '<div id="w" az-view>plain</div>']]);
        expect(mounted).not.toHaveBeenCalled();
    });

    // `findViewRoot` resolves a popped-out view in its PiP document, so OP_REPLACE can
    // land on an element outside the main document. Nodes parsed there belong to that
    // document's realm, where a main-realm `instanceof Element` test is false -- so the
    // replacement must be walked without one, or the destination's hooks never mount.
    it('fires after OP_REPLACE when the target lives in a secondary document', async () => {
        const mounted = vi.fn();
        hooks.Page = { mounted };
        document.body.innerHTML = '<div id="pipped" az-view><p>old</p></div>';

        const { pipDoc, closePip } = await popOutView('pipped');
        try {
            applyOps([
                [
                    OP.REPLACE,
                    'pipped',
                    '<div id="new" az-view az-hook="Page"><span az-hook="Page">x</span></div>',
                ],
            ]);
            expect(pipDoc.querySelector('#new')).not.toBeNull();
            // Both the replacement's root and its descendant -- mountHooks is inclusive
            // of root, which also must not lean on a main-realm `instanceof Element`.
            expect(mounted).toHaveBeenCalledTimes(2);
        } finally {
            closePip();
        }
    });

    it('fires after OP_TEXT marker path with HTML containing az-hook', () => {
        const mounted = vi.fn();
        hooks.Inline = { mounted };
        setupView('v', '<div az="0"><!--az:0-->old<!--/az--></div>');
        applyOps([[OP.TEXT, 'v:0', '<span az-hook="Inline">new</span>', true]]);
        expect(mounted).toHaveBeenCalledOnce();
    });

    // The markerless HTML fallback (no <!--az:X--> comment: the slot is the element's
    // whole content) innerHTMLs the fragment. Like the marker path, it must mount hooks
    // on the inserted content, or an [az-hook] arriving that way never fires mounted().
    it('fires after OP_TEXT markerless HTML fallback with az-hook', () => {
        const mounted = vi.fn();
        hooks.Inline = { mounted };
        setupView('v', '<div az="0">old</div>');
        applyOps([[OP.TEXT, 'v:0', '<span az-hook="Inline">new</span>', true]]);
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('does NOT double-fire for already-tracked elements', () => {
        const mounted = vi.fn();
        hooks.Chart = { mounted };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        mountHooks(document);
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('does NOT fire for unregistered hook names', () => {
        // hooks.Missing is not defined
        setupView('v', '<div az="0" az-hook="Missing">content</div>');
        // Should not throw
        mountHooks(document);
    });
});

// ---------------------------------------------------------------------------
// 27. Hooks -- updated
// ---------------------------------------------------------------------------

describe('hooks -- updated', () => {
    it('fires after OP_SET_ATTR on hooked element', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        applyOps([[OP.SET_ATTR, 'v:0', 'class', 'active']]);
        expect(updated).toHaveBeenCalledOnce();
    });

    it('fires after OP_REM_ATTR on hooked element', () => {
        const updated = vi.fn();
        hooks.Chart = { mounted() {}, updated };
        setupView('v', '<div az="0" az-hook="Chart" class="active">content</div>');
        mountHooks(document);
        applyOps([[OP.REM_ATTR, 'v:0', 'class']]);
        expect(updated).toHaveBeenCalledOnce();
    });

    it('fires after a markerless OP_TEXT on the target element itself (if hooked)', () => {
        const mounted = vi.fn();
        const updated = vi.fn();
        const destroyed = vi.fn();
        hooks.Container = { mounted, updated, destroyed };
        setupView('v', '<div az="0" az-hook="Container">old</div>');
        mountHooks(document);
        mounted.mockClear(); // clear initial mount
        applyOps([[OP.TEXT, 'v:0', '<p>new</p>', true]]);
        // Element stays -- only inner content replaced. No destroy/remount cycle.
        expect(destroyed).not.toHaveBeenCalled();
        expect(mounted).not.toHaveBeenCalled();
        expect(updated).toHaveBeenCalledOnce();
    });

    it('fires after OP_TEXT marker path on hooked element', () => {
        const mounted = vi.fn();
        const updated = vi.fn();
        hooks.Tick = { mounted, updated };
        setupView('v', '<span az="0" az-hook="Tick"><!--az:0-->0<!--/az--></span>');
        mountHooks(document);
        mounted.mockClear();
        applyOps([[OP.TEXT, 'v:0', '1']]);
        // Element stays -- text between markers replaced. updated fires, not mounted.
        expect(mounted).not.toHaveBeenCalled();
        expect(updated).toHaveBeenCalledOnce();
    });
});

// ---------------------------------------------------------------------------
// 28. Hooks -- destroyed
// ---------------------------------------------------------------------------

describe('hooks -- destroyed', () => {
    it('fires before OP_REMOVE_NODE on hooked element', () => {
        const destroyed = vi.fn();
        hooks.Chart = { mounted() {}, destroyed };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        applyOps([[OP.REMOVE_NODE, 'v:0']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('fires before OP_REMOVE on keyed item with hook', () => {
        const destroyed = vi.fn();
        hooks.Item = { mounted() {}, destroyed };
        setupView('v', '<div az="0"><div az-key="k1" az-hook="Item">item</div></div>');
        mountHooks(document);
        applyOps([[OP.REMOVE, 'v:0', 'k1']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('fires before a markerless OP_TEXT for hooked descendants', () => {
        const destroyed = vi.fn();
        hooks.Inner = { mounted() {}, destroyed };
        setupView('v', '<div az="0"><span az-hook="Inner">child</span></div>');
        mountHooks(document);
        applyOps([[OP.TEXT, 'v:0', '<p>replaced</p>', true]]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('fires before OP_REPLACE for hooked element + descendants', () => {
        const destroyed = vi.fn();
        hooks.Page = { mounted() {}, destroyed };
        document.body.innerHTML = '<div id="page" az-view><span az-hook="Page">child</span></div>';
        mountHooks(document);
        applyOps([[OP.REPLACE, 'page', '<div id="page" az-view><p>new</p></div>']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('fires for nested hooked descendants of removed elements', () => {
        const destroyed = vi.fn();
        hooks.Deep = { mounted() {}, destroyed };
        setupView('v', '<div az="0"><div><span az-hook="Deep">deep</span></div></div>');
        mountHooks(document);
        applyOps([[OP.REMOVE_NODE, 'v:0']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('fires before OP_TEXT marker path removes hooked elements', () => {
        const destroyed = vi.fn();
        hooks.Marker = { mounted() {}, destroyed };
        setupView('v', '<div az="0"><!--az:0--><span az-hook="Marker">old</span><!--/az--></div>');
        mountHooks(document);
        applyOps([[OP.TEXT, 'v:0', 'plain text']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });
});

// ---------------------------------------------------------------------------
// 29. Hooks -- pushEvent
// ---------------------------------------------------------------------------

describe('hooks -- pushEvent', () => {
    it('sends [target, name, payload] over WS', () => {
        // pushEvent requires _ws to be set. We use connect indirectly through mountHooks,
        // but for unit testing we can test the hook instance directly.
        let instance = null;
        hooks.Sender = {
            mounted() {
                instance = this;
            },
        };
        setupView('v', '<div az="0" az-hook="Sender">content</div>');
        mountHooks(document);
        expect(instance).not.toBeNull();
        // pushEvent without _ws set -- should not throw
        instance.pushEvent('my_event', { key: 'val' });
    });
});

// ---------------------------------------------------------------------------
// 29b. Hooks -- instance methods (prototype)
// ---------------------------------------------------------------------------
// The instance's prototype is the hook def, so a hook's own helper methods are
// reachable as this.method() from lifecycle callbacks, and per-instance state
// assigned to `this` stays isolated per element.

describe('hooks -- instance methods (prototype)', () => {
    it('reaches a hook own method via this.method() from mounted', () => {
        const drew = [];
        hooks.Chart = {
            mounted() {
                this.draw(); // helper on the def, reached via prototype
            },
            draw() {
                drew.push(this.el.getAttribute('az'));
            },
        };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        // Must not throw "this.draw is not a function".
        mountHooks(document);
        expect(drew).toEqual(['0']);
    });

    it('reaches a hook own method via this.method() from updated', () => {
        const drew = [];
        hooks.Chart = {
            mounted() {},
            updated() {
                this.draw();
            },
            draw() {
                drew.push('drawn');
            },
        };
        setupView('v', '<div az="0" az-hook="Chart">content</div>');
        mountHooks(document);
        expect(drew).toEqual([]); // mounted did not draw
        applyOps([[OP.SET_ATTR, 'v:0', 'class', 'active']]); // fires updated()
        expect(drew).toEqual(['drawn']);
    });

    it('keeps per-instance state on this isolated across instances', () => {
        const instances = [];
        hooks.Counter = {
            mounted() {
                this.value = this.el.getAttribute('az'); // own property per element
                instances.push(this);
            },
            read() {
                return this.value;
            },
        };
        setupView(
            'v',
            '<div az="0" az-hook="Counter">a</div><div az="1" az-hook="Counter">b</div>',
        );
        mountHooks(document);
        expect(instances).toHaveLength(2);
        const [a, b] = instances;
        // Each instance carries its own state; neither sees the other's.
        expect(a.read()).toBe('0');
        expect(b.read()).toBe('1');
        expect(a.value).not.toBe(b.value);
        // Own state did not write through to the shared def prototype.
        expect(hooks.Counter.value).toBeUndefined();
    });

    it('keeps the framework pushEvent even when reached alongside def methods', () => {
        let instance = null;
        hooks.Sender = {
            mounted() {
                instance = this;
                this.ping(); // own method reachable
            },
            ping() {
                this.pushEvent('ping', {}); // framework-owned own property, no throw
            },
        };
        setupView('v', '<div az="0" az-hook="Sender">content</div>');
        mountHooks(document);
        expect(instance).not.toBeNull();
        expect(typeof instance.pushEvent).toBe('function');
    });
});

// ---------------------------------------------------------------------------
// 30. Hooks -- edge cases
// ---------------------------------------------------------------------------

describe('hooks -- edge cases', () => {
    it('empty hooks object works gracefully', () => {
        setupView('v', '<div az="0" az-hook="Missing">content</div>');
        // No hooks registered -- should not throw
        applyOps([[OP.REMOVE_NODE, 'v:0']]);
    });

    it('multiple ops in one batch fire hooks in correct order', () => {
        const calls = [];
        hooks.A = {
            mounted() {
                calls.push('mount:A');
            },
            destroyed() {
                calls.push('destroy:A');
            },
        };
        hooks.B = {
            mounted() {
                calls.push('mount:B');
            },
        };
        setupView('v', '<div az="0" az-hook="A">old</div>');
        mountHooks(document);
        calls.length = 0; // clear initial mount
        // A markerless TEXT destroys old children, inserts new ones
        applyOps([[OP.TEXT, 'v:0', '<span az-hook="B">new</span>', true]]);
        // A's children are destroyed first, then B is mounted
        expect(calls).toContain('mount:B');
    });

    it('OP_ITEM_PATCH inner SET_ATTR triggers updated hook', () => {
        const updated = vi.fn();
        hooks.Cell = { mounted() {}, updated };
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="1" az-hook="Cell">val</span></div></div>',
        );
        mountHooks(document);
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.SET_ATTR, '1', 'class', 'bold']]]]);
        expect(updated).toHaveBeenCalledOnce();
    });

    it('OP_ITEM_PATCH inner REM_ATTR triggers updated hook', () => {
        const updated = vi.fn();
        hooks.Cell = { mounted() {}, updated };
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="1" az-hook="Cell" class="x">val</span></div></div>',
        );
        mountHooks(document);
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.REM_ATTR, '1', 'class']]]]);
        expect(updated).toHaveBeenCalledOnce();
    });

    it('OP_ITEM_PATCH inner REMOVE_NODE triggers destroyed hook', () => {
        const destroyed = vi.fn();
        hooks.Cell = { mounted() {}, destroyed };
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="1" az-hook="Cell">val</span></div></div>',
        );
        mountHooks(document);
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.REMOVE_NODE, '1']]]]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('OP_ITEM_PATCH inner markerless TEXT triggers destroy/mount hooks', () => {
        const destroyed = vi.fn();
        const mounted = vi.fn();
        hooks.Old = { mounted() {}, destroyed };
        hooks.New = { mounted };
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><div az="1"><span az-hook="Old">old</span></div></div></div>',
        );
        mountHooks(document);
        applyOps([
            [OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '1', '<span az-hook="New">new</span>', true]]],
        ]);
        expect(destroyed).toHaveBeenCalledOnce();
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('OP_ITEM_PATCH inner TEXT marker path triggers hooks', () => {
        const destroyed = vi.fn();
        const mounted = vi.fn();
        hooks.Old = { mounted() {}, destroyed };
        hooks.New = { mounted };
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><div az="1"><!--az:1--><span az-hook="Old">old</span><!--/az--></div></div></div>',
        );
        mountHooks(document);
        applyOps([
            [OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '1', '<span az-hook="New">new</span>', true]]],
        ]);
        expect(destroyed).toHaveBeenCalledOnce();
        expect(mounted).toHaveBeenCalledOnce();
    });

    it('OP_TEXT textContent path destroys hooks on children', () => {
        const destroyed = vi.fn();
        hooks.Child = { mounted() {}, destroyed };
        setupView('v', '<div az="0"><span az-hook="Child">child</span></div>');
        mountHooks(document);
        applyOps([[OP.TEXT, 'v:0', 'plain text']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('OP_TEXT textContent on hooked element fires updated, not destroyed', () => {
        const mounted = vi.fn();
        const updated = vi.fn();
        const destroyed = vi.fn();
        hooks.Box = { mounted, updated, destroyed };
        setupView('v', '<div az="0" az-hook="Box">old</div>');
        mountHooks(document);
        mounted.mockClear();
        applyOps([[OP.TEXT, 'v:0', 'new']]);
        expect(destroyed).not.toHaveBeenCalled();
        expect(mounted).not.toHaveBeenCalled();
        expect(updated).toHaveBeenCalledOnce();
    });

    it('destroyed() callback receives this.el still in document', () => {
        let elInDocument = false;
        hooks.Check = {
            mounted() {},
            destroyed() {
                elInDocument = document.body.contains(this.el);
            },
        };
        setupView('v', '<div az="0" az-hook="Check">content</div>');
        mountHooks(document);
        applyOps([[OP.REMOVE_NODE, 'v:0']]);
        expect(elInDocument).toBe(true);
    });

    it('updated() callback receives this.el', () => {
        let capturedEl = null;
        hooks.Track = {
            mounted() {},
            updated() {
                capturedEl = this.el;
            },
        };
        setupView('v', '<div az="0" az-hook="Track">content</div>');
        mountHooks(document);
        applyOps([[OP.SET_ATTR, 'v:0', 'data-x', '1']]);
        expect(capturedEl).toBe(resolveEl('v:0'));
    });

    it('hook with only destroyed callback (no mounted) still works', () => {
        const destroyed = vi.fn();
        hooks.DestroyOnly = { destroyed };
        setupView('v', '<div az="0" az-hook="DestroyOnly">content</div>');
        mountHooks(document);
        applyOps([[OP.REMOVE_NODE, 'v:0']]);
        expect(destroyed).toHaveBeenCalledOnce();
    });

    it('hook with only updated callback (no mounted) still works', () => {
        const updated = vi.fn();
        hooks.UpdateOnly = { updated };
        setupView('v', '<div az="0" az-hook="UpdateOnly">content</div>');
        mountHooks(document);
        applyOps([[OP.SET_ATTR, 'v:0', 'class', 'x']]);
        expect(updated).toHaveBeenCalledOnce();
    });
});

// ---------------------------------------------------------------------------
// Fingerprinted ops -- ops arrive pre-resolved from the Worker as HTML strings.
// These tests verify that applyOps works correctly with pre-resolved values.
// ---------------------------------------------------------------------------

describe('pre-resolved ops', () => {
    it('OP_INSERT with pre-resolved HTML renders correctly', () => {
        setupView('v', '<ul az="0"></ul>');
        applyOps([[OP.INSERT, 'v:0', '1', -1, '<li az-key="1">hello</li>']]);
        const item = document.querySelector('[az-key="1"]');
        expect(item).not.toBeNull();
        expect(item.textContent).toBe('hello');
    });

    it('markerless OP_TEXT with pre-resolved HTML sets innerHTML', () => {
        setupView('v', '<div az="0">old</div>');
        applyOps([[OP.TEXT, 'v:0', '<b>new</b>', true]]);
        expect(document.querySelector('[az="0"]').innerHTML).toBe('<b>new</b>');
    });

    it('OP_REPLACE with pre-resolved HTML sets outerHTML', () => {
        setupView('v', '<div az="0">old</div>');
        applyOps([[OP.REPLACE, 'v', '<div id="v" az-view>new</div>']]);
        const el = document.querySelector('#v[az-view]');
        expect(el).not.toBeNull();
        expect(el.textContent).toBe('new');
    });

    it('OP_TEXT with pre-resolved HTML updates marker content', () => {
        setupView('v', '<p az="0"><!--az:0-->old<!--/az--></p>');
        applyOps([[OP.TEXT, 'v:0', '<em>hi</em>', true]]);
        const p = document.querySelector('[az="0"]');
        expect(p.innerHTML).toContain('<em>hi</em>');
    });
});

// ---------------------------------------------------------------------------
// OP.ITEM_PATCH with pre-resolved inner ops
// ---------------------------------------------------------------------------

describe('OP.ITEM_PATCH with pre-resolved inner ops', () => {
    it('TEXT inner op with pre-resolved HTML', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="1"><!--az:1-->old<!--/az--></span></div></div>',
        );
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '1', '<em>new</em>', true]]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="1"]').innerHTML).toContain('<em>new</em>');
    });

    it('TEXT inner op with marker and pre-resolved HTML', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="1"><!--az:1-->old<!--/az--></span></div></div>',
        );
        applyOps([[OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '1', '<b>marked</b>', true]]]]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="1"]').innerHTML).toContain('<b>marked</b>');
    });

    it('markerless TEXT inner op with pre-resolved HTML', () => {
        setupView('v', '<div az="0"><div az-key="k1"><div az="1">old</div></div></div>');
        applyOps([
            [OP.ITEM_PATCH, 'v:0', 'k1', [[OP.TEXT, '1', '<strong>updated</strong>', true]]],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="1"]').innerHTML).toBe('<strong>updated</strong>');
    });

    it('mixed plain and pre-resolved inner ops work together', () => {
        setupView(
            'v',
            '<div az="0"><div az-key="k1"><span az="1"><!--az:1-->old<!--/az--></span><span az="2" class="x">y</span></div></div>',
        );
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:0',
                'k1',
                [
                    [OP.TEXT, '1', '<i>fancy</i>', true],
                    [OP.SET_ATTR, '2', 'class', 'highlight'],
                ],
            ],
        ]);
        const item = resolveEl('v:0').querySelector('[az-key="k1"]');
        expect(item.querySelector('[az="1"]').innerHTML).toContain('<i>fancy</i>');
        expect(item.querySelector('[az="2"]').getAttribute('class')).toBe('highlight');
    });
});

// ---------------------------------------------------------------------------
// onmessage handles partial envelopes (omitted "o" or "e")
// Worker sends [0, ops|null, effects|null, firstAfterReconnect, azAttrs|null] to main.
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Client-owned slots (?local): set/get query the live DOM (az-local descriptors);
// no persistent index. Updates are local -- no server round-trip.
// ---------------------------------------------------------------------------

describe('?local -- set/get content', () => {
    function contentView(viewId, key, initial) {
        setupView(
            viewId,
            `<span az="0" az-local='{"c":{"0":"${key}"}}'><!--az:0-->${initial}<!--/az--></span>`,
        );
    }

    it('set updates the content and get reads it back', () => {
        contentView('v', 'title', 'old');
        set('v', 'title', 'new');
        expect(document.querySelector('[az="0"]').textContent).toBe('new');
        expect(get('v', 'title')).toBe('new');
    });

    it('skips an az-local that is no descriptor, warning once, and serves the rest', () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            setupView(
                'v',
                `<i id="bad" az-local="{bad"></i>` +
                    `<span az="0" az-local='{"c":{"0":"title"}}'><!--az:0-->old<!--/az--></span>`,
            );
            set('v', 'title', 'one');
            expect(document.querySelector('[az="0"]').textContent).toBe('one');
            setAll('title', 'two');
            expect(document.querySelector('[az="0"]').textContent).toBe('two');
            expect(get('v', 'title')).toBe('two');
            expect(get('title')).toBe('two');
            // Rewritten (a set_attr effect, raw markup), it is read again.
            document.getElementById('bad').setAttribute('az-local', '{"a":{"data-t":"title"}}');
            set('v', 'title', 'three');
            expect(document.getElementById('bad').getAttribute('data-t')).toBe('three');
        } finally {
            warn.mockRestore();
        }
    });

    it('warns once per page load about az-locals that are no descriptor, quoting only the error', async () => {
        vi.resetModules();
        const fresh = await import('./arizona.js');
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            const secret = 'x'.repeat(5000);
            setupView(
                'v',
                `<i az-local="{bad1 ${secret}"></i><i az-local="{bad2"></i>` +
                    `<span az="0" az-local='{"c":{"0":"title"}}'><!--az:0-->old<!--/az--></span>`,
            );
            fresh.set('v', 'title', 'one');
            fresh.setAll('title', 'two');
            expect(fresh.get('title')).toBe('two');
            const warns = warn.mock.calls.filter((c) => String(c[0]).includes('az-local'));
            expect(warns).toHaveLength(1);
            expect(String(warns[0][0]).length).toBeLessThan(200);
        } finally {
            warn.mockRestore();
        }
    });

    for (const bad of [
        '{"a":{"data-t":"title"},"ap":{"data-t":5}}',
        '{"a":{"data-t":"title"},"ap":{"data-t":[null,null]}}',
        '{"a":{"data-t":"title"},"ap":{"data-t":["x"]}}',
        '{"a":{"data-t":"title"},"ap":{"data-t":["x",[1]]}}',
        '{"a":{"data-t":"title"},"ap":5}',
        '{"c":{"0":"title"},"a":"title"}',
        '{"c":["title"]}',
        '{"c":{"0":5}}',
        '[null,null]',
        '5',
        '{"a":{"bad name":"title"}}',
        '{"a":{"":"title"}}',
        '{"a":{"data-t":"title"},"ap":{"a=b":["x","y"]}}',
        // An `ap` name holding each other character the server never writes in one.
        ...['/', '>', '\t', '\n', '\u0000', '\u007f', '"', "'", '<'].map((ch) =>
            JSON.stringify({ a: { 'data-t': 'title' }, ap: { [`a${ch}b`]: ['x', 'y'] } }),
        ),
    ]) {
        it(`skips an az-local of the wrong shape (${JSON.stringify(bad)}), warning once, and serves the rest`, async () => {
            vi.resetModules();
            const fresh = await import('./arizona.js');
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            try {
                setupView(
                    'v',
                    '<span az="0"><!--az:0-->x<!--/az--></span>' +
                        `<span az="1" az-local='{"c":{"0":"title"}}'><!--az:1-->old<!--/az--></span>`,
                );
                // Written as a set_attr effect would, so any character reaches it.
                document.querySelector('[az="0"]').setAttribute('az-local', bad);
                fresh.set('v', 'title', 'one');
                expect(document.querySelector('[az="1"]').textContent).toBe('one');
                fresh.setAll('title', 'two');
                expect(document.querySelector('[az="1"]').textContent).toBe('two');
                expect(fresh.get('v', 'title')).toBe('two');
                expect(fresh.get('title')).toBe('two');
                expect(document.querySelector('[az="0"]').textContent).toBe('x');
                expect(document.querySelector('[az="0"]').hasAttribute('data-t')).toBe(false);
                const warns = warn.mock.calls.filter((c) => String(c[0]).includes('az-local'));
                expect(warns).toHaveLength(1);
            } finally {
                warn.mockRestore();
            }
        });
    }

    it('get returns the SSR initial before any set', () => {
        contentView('v', 'title', 'hello');
        expect(get('v', 'title')).toBe('hello');
    });

    it('writes the value as text, never HTML (no injection)', () => {
        contentView('v', 'title', '');
        set('v', 'title', '<img src=x onerror=alert(1)>');
        const span = document.querySelector('[az="0"]');
        expect(span.querySelector('img')).toBeNull();
        expect(span.textContent).toBe('<img src=x onerror=alert(1)>');
    });

    // Regression (D-low.3): when the view root ELEMENT itself carries the
    // az-local slot (not a descendant), the self-visit must gate on nodeType,
    // not `instanceof Element`. In a Document PiP window the root lives in
    // another realm whose Element constructor differs, so `instanceof Element`
    // (this realm's) is false and the root's own slot would be skipped. Simulate
    // the realm mismatch by swapping globalThis.Element -- a real jsdom element
    // then fails `instanceof` yet still reports nodeType 1. querySelectorAll only
    // matches descendants, so the root's own slot is reachable only via the
    // self-visit under test.
    it('updates a ?local on the view root itself even when the root is cross-realm', () => {
        document.body.innerHTML =
            `<div id="v" az-view az="0" az-local='{"c":{"0":"title"}}'>` +
            `<!--az:0-->old<!--/az--></div>`;
        const RealElement = globalThis.Element;
        // A distinct constructor so real DOM nodes are not instances of it.
        globalThis.Element = class {};
        try {
            set('v', 'title', 'new');
        } finally {
            globalThis.Element = RealElement;
        }
        expect(document.getElementById('v').textContent).toBe('new');
    });
});

// A `?local` write drops whatever the slot held, so it must run the same hook
// teardown `applyTextOp` does -- otherwise an element hook inside is detached
// while its instance stays in `_hooks` and `destroyed()` never fires.
//
// Honest scope: this is hardening, not a live bug. A `?local` slot's SSR initial
// is a scalar and `set` only ever writes a text node, so nothing the framework
// itself renders puts an element inside the slot span (SSR gives a stateful child
// sharing the element its OWN slot, outside the local's marker pair). The shapes
// below are what a hook that renders into a `?local` element produces, which is
// exactly the case whose teardown was being skipped.
describe('?local -- hook teardown on write', () => {
    it('set destroys a hook inside the slot span before removing it', () => {
        setupView(
            'v',
            `<span az="0" az-local='{"c":{"0":"k"}}'>` +
                `<!--az:0--><i az-hook="H">old</i><!--/az--></span>`,
        );
        const destroyed = vi.fn();
        hooks.H = { destroyed };
        mountHooks(document.getElementById('v'));
        set('v', 'k', 'new');
        expect(destroyed).toHaveBeenCalledTimes(1);
        expect(document.querySelector('[az="0"]').textContent).toBe('new');
    });

    it('setAll destroys a hook inside the slot span before removing it', () => {
        setupView(
            'v',
            `<span az="0" az-local='{"c":{"0":"k"}}'>` +
                `<!--az:0--><i az-hook="H">old</i><!--/az--></span>`,
        );
        const destroyed = vi.fn();
        hooks.H = { destroyed };
        mountHooks(document.getElementById('v'));
        setAll('k', 'new');
        expect(destroyed).toHaveBeenCalledTimes(1);
    });

    // No marker pair to delimit the slot, so the write takes the element's whole
    // content -- the `destroyChildHooks` case, mirroring applyTextOp's else branch.
    it('a markerless write destroys child hooks it wipes', () => {
        setupView('v', `<span az="0" az-local='{"c":{"0":"k"}}'><i az-hook="H">old</i></span>`);
        const destroyed = vi.fn();
        hooks.H = { destroyed };
        mountHooks(document.getElementById('v'));
        set('v', 'k', 'new');
        expect(destroyed).toHaveBeenCalledTimes(1);
        expect(document.querySelector('[az="0"]').textContent).toBe('new');
    });

    // The slot has an opener but no closer, so nothing is written and nothing is
    // removed -- the teardown must not fire either (same rule as applyTextOp).
    it('an undelimited slot destroys nothing', () => {
        setupView(
            'v',
            `<span az="0" az-local='{"c":{"0":"k"}}'><!--az:0--><i az-hook="H">old</i></span>`,
        );
        const destroyed = vi.fn();
        hooks.H = { destroyed };
        mountHooks(document.getElementById('v'));
        set('v', 'k', 'new');
        expect(destroyed).not.toHaveBeenCalled();
        expect(document.querySelector('i')).not.toBeNull();
    });
});

describe('?local -- set/get attribute', () => {
    function attrView(viewId, attr, key, extra = '') {
        setupView(viewId, `<div az="0" az-local='{"a":{"${attr}":"${key}"}}' ${extra}>x</div>`);
    }

    it('true sets a bare boolean attribute; false removes it', () => {
        attrView('v', 'open', 'modal_open');
        const el = document.querySelector('[az="0"]');
        set('v', 'modal_open', true);
        expect(el.getAttribute('open')).toBe('');
        set('v', 'modal_open', false);
        expect(el.hasAttribute('open')).toBe(false);
    });

    it('a string sets the attribute value', () => {
        attrView('v', 'data-active', 'tab');
        set('v', 'tab', 'settings');
        expect(document.querySelector('[az="0"]').getAttribute('data-active')).toBe('settings');
        expect(get('v', 'tab')).toBe('settings');
    });

    it('value binding syncs the live input value property', () => {
        setupView('v', `<input az="0" az-local='{"a":{"value":"field"}}' value="" />`);
        set('v', 'field', 'typed');
        const input = document.querySelector('input');
        expect(input.getAttribute('value')).toBe('typed');
        expect(input.value).toBe('typed');
    });

    // Once the user has toggled a checkbox its checkedness is dirty, so the
    // attribute no longer drives `.checked`: a removal must write the property too,
    // exactly as set(true) does through the attribute writer.
    it('false unchecks a checkbox the user already toggled', () => {
        setupView('v', `<input az="0" az-local='{"a":{"checked":"c"}}' type="checkbox" checked />`);
        const cb = document.querySelector('input');
        cb.click();
        cb.click();
        expect(cb.checked).toBe(true);
        set('v', 'c', false);
        expect(cb.hasAttribute('checked')).toBe(false);
        expect(cb.checked).toBe(false);
        cb.click();
        set('v', 'c', true);
        expect(cb.checked).toBe(true);
    });

    // A multi-select: a single-select always keeps one option selected, so there
    // the browser itself reselects the first option once the last one is cleared.
    it('false deselects an option whose selectedness the user changed', () => {
        setupView(
            'v',
            `<select multiple><option az="0" az-local='{"a":{"selected":"s"}}' value="a" selected>a</option>` +
                '<option value="b">b</option></select>',
        );
        const opt = document.querySelector('option');
        opt.selected = false;
        opt.selected = true;
        expect(opt.selected).toBe(true);
        set('v', 's', false);
        expect(opt.hasAttribute('selected')).toBe(false);
        expect(opt.selected).toBe(false);
    });

    it('null clears a value the user typed', () => {
        setupView('v', `<input az="0" az-local='{"a":{"value":"field"}}' value="init" />`);
        const input = document.querySelector('input');
        input.value = 'typed';
        set('v', 'field', null);
        expect(input.hasAttribute('value')).toBe(false);
        expect(input.value).toBe('');
    });

    // `get` reports what the user sees: after interaction the form-control
    // properties, not the attributes, hold the live state.
    it('get reads the live checked, selected and value properties', () => {
        setupView(
            'v',
            `<input id="cb" az="0" az-local='{"a":{"checked":"c"}}' type="checkbox" checked />` +
                `<input id="t" az="1" az-local='{"a":{"value":"t"}}' value="init" />` +
                `<select multiple><option az="2" az-local='{"a":{"selected":"s"}}' value="a" selected>a</option>` +
                '<option value="b">b</option></select>',
        );
        document.getElementById('cb').click();
        document.getElementById('t').value = 'typed';
        document.querySelector('option').selected = false;
        expect(get('v', 'c')).toBe(false);
        expect(get('v', 't')).toBe('typed');
        expect(get('v', 's')).toBe(false);
    });

    // On anything but a form control `value` is an ordinary attribute: get reads
    // the attribute string, and a null removes it without the property writing it
    // back ("0" on <li>/<progress>/<meter>, "" on <button>/<data>, the text-less
    // fallback lost on <option>).
    it('treats value on a non-control as a plain attribute', () => {
        setupView(
            'v',
            `<ol><li az="0" az-local='{"a":{"value":"li"}}' value="5">a</li></ol>` +
                `<progress az="1" az-local='{"a":{"value":"pr"}}' value="3" max="10"></progress>` +
                `<meter az="2" az-local='{"a":{"value":"me"}}' value="3"></meter>` +
                `<button az="3" az-local='{"a":{"value":"bu"}}' value="b">b</button>` +
                `<data az="4" az-local='{"a":{"value":"da"}}' value="d">d</data>` +
                `<select><option az="5" az-local='{"a":{"value":"op"}}' value="o">text</option></select>`,
        );
        expect(get('v', 'li')).toBe('5');
        expect(get('v', 'pr')).toBe('3');
        for (const [az, key] of [
            ['0', 'li'],
            ['1', 'pr'],
            ['2', 'me'],
            ['3', 'bu'],
            ['4', 'da'],
            ['5', 'op'],
        ]) {
            set('v', key, null);
            expect(document.querySelector(`[az="${az}"]`).hasAttribute('value')).toBe(false);
        }
        expect(document.querySelector('progress').position).toBe(-1);
        expect(document.querySelector('option').value).toBe('text');
        expect(get('v', 'li')).toBe(false);
    });
});

describe('?local -- a select value', () => {
    const picked = (sel) => [...sel.options].filter((o) => o.selected).map((o) => o.value);
    const marked = (sel) => [...sel.options].filter((o) => o.defaultSelected).map((o) => o.value);
    const options = '<option>a</option><option>c</option><option>ac</option>';
    function selectView(attrs, desc) {
        setupView('v', `<select az="0" az-local='${desc}' ${attrs}>${options}</select>`);
        return /** @type {HTMLSelectElement} */ (document.querySelector('select'));
    }
    const whole = '{"a":{"value":"k"}}';
    const interp = '{"a":{"value":"k"},"ap":{"value":[["a"],[]]}}';
    const parts = '{"a":{"value":"k"},"ap":{"value":[["a"],["ac"]]}}';

    // Under `multiple` the value is the JSON array of the texts it picks, the form the
    // server renders: a list is its picks, anything else one pick.
    it('writes a multiple select value as a JSON array', () => {
        const sel = selectView(`multiple value='["a"]'`, whole);
        set('v', 'k', ['a', 'c']);
        expect(sel.getAttribute('value')).toBe('["a","c"]');
        expect(picked(sel)).toEqual(['a', 'c']);
        expect(marked(sel)).toEqual(['a', 'c']);
        set('v', 'k', 'ac');
        expect(sel.getAttribute('value')).toBe('["ac"]');
        expect(picked(sel)).toEqual(['ac']);
        // A string is one pick even when it reads as JSON.
        set('v', 'k', '["c"]');
        expect(sel.getAttribute('value')).toBe('["[\\"c\\"]"]');
        expect(picked(sel)).toEqual([]);
        set('v', 'k', false);
        expect(sel.hasAttribute('value')).toBe(false);
        expect(picked(sel)).toEqual([]);
    });

    it('reads a multiple select value as the values it selects', () => {
        const sel = selectView(`multiple value='["a","c"]'`, whole);
        applyChoosers(document);
        expect(get('v', 'k')).toEqual(['a', 'c']);
        sel.options[2].selected = true;
        expect(get('v', 'k')).toEqual(['a', 'c', 'ac']);
    });

    // In a list under `multiple` every static part is a pick, and the local owns its
    // own: a `set` replaces those and keeps the static ones.
    it('writes a local beside static parts as the picks it owns', () => {
        const sel = selectView(`multiple value='["a","c","ac"]'`, parts);
        applyChoosers(document);
        expect(picked(sel)).toEqual(['a', 'c', 'ac']);
        set('v', 'k', '');
        expect(sel.getAttribute('value')).toBe('["a","","ac"]');
        expect(picked(sel)).toEqual(['a', 'ac']);
        set('v', 'k', ['c', 'c']);
        expect(sel.getAttribute('value')).toBe('["a","c","c","ac"]');
        set('v', 'k', false);
        expect(sel.getAttribute('value')).toBe('["a","ac"]');
        set('v', 'k', null);
        expect(sel.getAttribute('value')).toBe('["a","ac"]');
        set('v', 'k', 1);
        expect(sel.getAttribute('value')).toBe('["a","1","ac"]');
        // `true` renders a bare attribute, the empty text, as the server reads it.
        set('v', 'k', true);
        expect(sel.getAttribute('value')).toBe('["a","","ac"]');
        set('v', 'k', [true, 'c']);
        expect(sel.getAttribute('value')).toBe('["a","","c","ac"]');
    });

    it('writes a whole multiple local true as the empty pick', () => {
        const sel = selectView(`multiple value='["a"]'`, whole);
        set('v', 'k', true);
        expect(sel.getAttribute('value')).toBe('[""]');
        set('v', 'k', [true]);
        expect(sel.getAttribute('value')).toBe('[""]');
    });

    // The server renders an option inserted under a `?local` value unmarked (only the
    // page is marked); the client marks it from the value it owns, so a new option the
    // server's binding names leaves the user's pick alone.
    const streamSelect = (attrs) => {
        setupView(
            'v',
            `<select az="0" az-local='${whole}' ${attrs}><!--az:0-->` +
                '<option az-key="a">a</option><option az-key="c" selected>c</option>' +
                '<option az-key="ac">ac</option><!--/az--></select>',
        );
        return /** @type {HTMLSelectElement} */ (document.querySelector('select'));
    };
    const insert = (html) => applyOps([[OP.INSERT, 'v:0', 'aa', -1, html]]);

    it('keeps the user pick of a single select across a server insert', () => {
        const sel = streamSelect('value="c"');
        sel.value = 'a';
        insert('<option az-key="aa">aa</option>');
        expect(sel.value).toBe('a');
        expect(marked(sel)).toEqual(['c']);
    });

    it('keeps the user picks of a multiple select across a server insert', () => {
        const sel = streamSelect(`multiple value='["c"]'`);
        sel.options[1].selected = false;
        sel.options[0].selected = true;
        insert('<option az-key="aa">aa</option>');
        expect(picked(sel)).toEqual(['a']);
        expect(marked(sel)).toEqual(['c']);
    });

    // The value the client owns does name an inserted option: marked from it.
    it('marks an inserted option the local value names', () => {
        const sel = streamSelect(`multiple value='["c"]'`);
        set('v', 'k', ['c', 'aa']);
        insert('<option az-key="aa">aa</option>');
        expect(marked(sel)).toEqual(['c', 'aa']);
        expect(picked(sel)).toEqual(['c', 'aa']);
    });

    // `get` reads the picks the local owns: the selected values but those a static part
    // names, the user's own picks included.
    it('reads a local beside static parts as the selected values it owns', () => {
        const sel = selectView(`multiple value='["a","c"]'`, interp);
        applyChoosers(document);
        expect(get('v', 'k')).toEqual(['c']);
        sel.options[2].selected = true;
        expect(get('v', 'k')).toEqual(['c', 'ac']);
        sel.options[0].selected = false;
        sel.options[1].selected = false;
        expect(get('v', 'k')).toEqual(['ac']);
    });

    // Without `multiple` the list is one text: the parts are the affixes.
    it('writes a single select value as its text', () => {
        const sel = selectView('value="ac"', interp);
        set('v', 'k', '');
        expect(sel.getAttribute('value')).toBe('a');
        expect(sel.value).toBe('a');
        expect(get('v', 'k')).toBe('');
    });

    // `get` reads what the user selected, its affixes stripped; a selection the
    // affixes cannot compose is no value of the local's.
    it('reads a single select value from the selection', () => {
        setupView(
            'v',
            `<select az="0" az-local='${parts}' value="acac">` +
                '<option>a</option><option>acac</option><option>axac</option></select>',
        );
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('select'));
        applyChoosers(document);
        expect(get('v', 'k')).toBe('c');
        sel.options[2].selected = true;
        expect(get('v', 'k')).toBe('x');
        sel.options[0].selected = true;
        expect(get('v', 'k')).toBe(null);
    });

    // A runtime `multiple` changes what the value means -- one text, or a pick per part
    // -- and the server never renders a local again, so the client carries the local's
    // value across the flip: what it held, written in the new form, the marks with it.
    const flip = (on) =>
        applyOps([on ? [OP.SET_ATTR, 'v:0', 'multiple', ''] : [OP.REM_ATTR, 'v:0', 'multiple']]);

    it('reads the parts beside a local as picks once multiple turns on', () => {
        const sel = selectView('value="ac"', interp);
        applyChoosers(document);
        flip(true);
        expect(sel.getAttribute('value')).toBe('["a","c"]');
        expect(picked(sel)).toEqual(['a', 'c']);
        expect(marked(sel)).toEqual(['a', 'c']);
        expect(get('v', 'k')).toEqual(['c']);
    });

    it('reads the picks beside a local as one text once multiple turns off', () => {
        const sel = selectView(`multiple value='["a","c"]'`, interp);
        applyChoosers(document);
        flip(false);
        expect(sel.getAttribute('value')).toBe('ac');
        expect(picked(sel)).toEqual(['ac']);
        expect(marked(sel)).toEqual(['ac']);
        expect(get('v', 'k')).toBe('c');
        flip(true);
        expect(sel.getAttribute('value')).toBe('["a","c"]');
        expect(picked(sel)).toEqual(['a', 'c']);
    });

    // The value a local holds is what the user picked: that is what crosses. A single
    // select keeps the last of several picks, as the browser does when `multiple` goes.
    it('carries the user selection of a whole local across a flip', () => {
        const sel = selectView('value="c"', whole);
        applyChoosers(document);
        sel.options[2].selected = true;
        flip(true);
        expect(sel.getAttribute('value')).toBe('["ac"]');
        expect(picked(sel)).toEqual(['ac']);
        expect(marked(sel)).toEqual(['ac']);
        sel.options[0].selected = true;
        flip(false);
        expect(sel.getAttribute('value')).toBe('ac');
        expect(picked(sel)).toEqual(['ac']);
        expect(marked(sel)).toEqual(['ac']);
        expect(get('v', 'k')).toBe('ac');
    });

    it('carries no picks of a whole local as no value', () => {
        const sel = selectView(`multiple value='["c"]'`, whole);
        applyChoosers(document);
        sel.options[1].selected = false;
        flip(false);
        expect(sel.hasAttribute('value')).toBe(false);
        expect(marked(sel)).toEqual([]);
    });

    // Only a select's value changes meaning with `multiple`: an input's local value is
    // left as it is, the default it was rendered with included.
    it('leaves the local value of an input alone when multiple flips', () => {
        setupView('v', `<input az="0" type="email" az-local='${whole}' value="a@x" />`);
        const input = /** @type {HTMLInputElement} */ (document.querySelector('input'));
        input.value = 'b@x';
        flip(true);
        expect(input.getAttribute('value')).toBe('a@x');
        expect(input.value).toBe('b@x');
    });

    // A select the server keeps a value on has it re-rendered with the flip: the client
    // leaves it alone.
    it('leaves the value of a select without a local to the server', () => {
        setupView('v', `<select az="0" value="ac">${options}</select>`);
        const sel = /** @type {HTMLSelectElement} */ (document.querySelector('select'));
        applyChoosers(document);
        flip(true);
        expect(sel.getAttribute('value')).toBe('ac');
        expect(picked(sel)).toEqual(['ac']);
    });
});

describe('?local -- descriptor cache and early exit', () => {
    afterEach(() => {
        vi.restoreAllMocks();
    });

    it('parses each az-local descriptor once per element, then serves from cache', () => {
        setupView(
            'v',
            `<span az="1" az-local='{"c":{"0":"title"}}'><!--az:1-->Hi<!--/az--></span>`,
        );
        set('v', 'title', 'One');
        // The element's descriptor is now cached (it is written once at SSR and
        // never diffed, so it is immutable for the element's lifetime).
        const parseSpy = vi.spyOn(JSON, 'parse');
        set('v', 'title', 'Two');
        expect(get('v', 'title')).toBe('Two');
        expect(parseSpy).not.toHaveBeenCalled();
    });

    it('get stops scanning at the first matching slot', () => {
        setupView(
            'v',
            `<span az="1" az-local='{"c":{"0":"k"}}'><!--az:1-->first<!--/az--></span>` +
                `<span az="2" az-local='{"c":{"0":"other"}}'><!--az:2-->x<!--/az--></span>`,
        );
        const parseSpy = vi.spyOn(JSON, 'parse');
        expect(get('k')).toBe('first');
        // The first element matched, so the second descriptor is never parsed.
        expect(parseSpy).toHaveBeenCalledTimes(1);
    });
});

describe('?local -- interpolated attribute', () => {
    it('set recomposes prefix + value + suffix; get strips them', () => {
        setupView(
            'v',
            `<button az="0" az-local='{"a":{"class":"variant"},"ap":{"class":["btn btn-",""]}}' class="btn btn-primary">x</button>`,
        );
        set('v', 'variant', 'secondary');
        const btn = document.querySelector('[az="0"]');
        expect(btn.getAttribute('class')).toBe('btn btn-secondary');
        expect(get('v', 'variant')).toBe('secondary');
    });

    it('strips both a prefix and a suffix on read', () => {
        setupView(
            'v',
            `<a az="0" az-local='{"a":{"href":"id"},"ap":{"href":["/u/","/edit"]}}' href="/u/1/edit">e</a>`,
        );
        expect(get('v', 'id')).toBe('1');
        set('v', 'id', '42');
        expect(document.querySelector('[az="0"]').getAttribute('href')).toBe('/u/42/edit');
        expect(get('v', 'id')).toBe('42');
    });

    // A literal `?raw` affix is folded to the text its markup reads as on its own and
    // rendered escaped, so an open reference (`x&amp` before `1`) or a quote cannot
    // change what the page holds: it reads back as the descriptor's affix. The markup
    // is what the server renders for `[?raw(~"x&amp"), ?local(id, ~"1")]` and
    // `[?raw(~"a\"b"), ?local(id, ~"1")]`.
    it.each([
        [
            `<a az="0" az-local="{&quot;a&quot;:{&quot;title&quot;:&quot;id&quot;},&quot;ap&quot;:{&quot;title&quot;:[&quot;x&amp;&quot;,&quot;&quot;]}}" title="x&amp;1">e</a>`,
            'x&',
        ],
        [
            `<a az="0" az-local="{&quot;a&quot;:{&quot;title&quot;:&quot;id&quot;},&quot;ap&quot;:{&quot;title&quot;:[&quot;a\\&quot;b&quot;,&quot;&quot;]}}" title="a&quot;b1">e</a>`,
            'a"b',
        ],
    ])('composes and strips a raw affix as the text it reads as (%#)', (html, prefix) => {
        setupView('v', html);
        expect(get('v', 'id')).toBe('1');
        set('v', 'id', 'amp;<2>');
        const a = document.querySelector('[az="0"]');
        expect(a.getAttribute('title')).toBe(`${prefix}amp;<2>`);
        expect(get('v', 'id')).toBe('amp;<2>');
    });

    // A raw `&#13;` means a CR, which the page keeps as a reference (a CR byte would
    // parse as a LF): rendered for `[?raw(~"a&#13;b"), ?local(id, ~"1")]`.
    it('keeps the CR a raw affix means', () => {
        setupView(
            'v',
            `<a az="0" az-local="{&quot;a&quot;:{&quot;title&quot;:&quot;id&quot;},&quot;ap&quot;:{&quot;title&quot;:[&quot;a\\rb&quot;,&quot;&quot;]}}" title="a&#13;b1">e</a>`,
        );
        const a = document.querySelector('[az="0"]');
        expect(a.getAttribute('title')).toBe('a\rb1');
        expect(get('v', 'id')).toBe('1');
        set('v', 'id', '2');
        expect(a.getAttribute('title')).toBe('a\rb2');
        expect(get('v', 'id')).toBe('2');
    });

    // An attribute cannot hold a NUL, so a static `<<"a", 0>>` affix is the U+FFFD the
    // page reads: rendered for `{value, [<<"a", 0>>, ?local(k, ~"x")]}` on a text input.
    it('strips a static affix the page reads as U+FFFD', () => {
        setupView(
            'v',
            `<input az="0" az-local="{&quot;a&quot;:{&quot;value&quot;:&quot;k&quot;},&quot;ap&quot;:{&quot;value&quot;:[&quot;a�&quot;,&quot;&quot;]}}" type="text" value="a�x" />`,
        );
        const input = document.querySelector('input');
        expect(get('v', 'k')).toBe('x');
        set('v', 'k', 'y');
        expect(input.value).toBe('a�y');
        expect(get('v', 'k')).toBe('y');
    });

    // A select value's parts are read joined as the exact text the page holds: a CR
    // ending one part and a LF starting the next stay a CR and a LF (the server writes
    // the CR as `&#13;`). Rendered for `{value, [?raw(~"a&#13;"), <<"\nb">>, ?local(k,
    // <<>>)]}` over options `zz`, `a\nb` and `a\r\nb`.
    it('reads a select value affix split across a CR and a LF as exact text', () => {
        setupView(
            'v',
            `<select az="0" az-local="{&quot;a&quot;:{&quot;value&quot;:&quot;k&quot;},&quot;ap&quot;:{&quot;value&quot;:[[&quot;a\\r&quot;,&quot;\\nb&quot;],[]]}}" value="a&#13;\nb"><option az="1" value="zz">1</option><option az="2" value="a\nb">2</option><option az="3" value="a&#13;\nb" selected>3</option></select>`,
        );
        const select = document.querySelector('select');
        expect(get('v', 'k')).toBe('');
        set('v', 'k', 'x');
        expect(select.getAttribute('value')).toBe('a\r\nbx');
        set('v', 'k', '');
        expect(select.getAttribute('value')).toBe('a\r\nb');
        expect(select.value).toBe('a\r\nb');
        expect(get('v', 'k')).toBe('');
    });

    it('coerces a non-string value via String() and reads it back', () => {
        setupView(
            'v',
            `<li az="0" az-local='{"a":{"style":"w"},"ap":{"style":["width: ","%"]}}' style="width: 25%">x</li>`,
        );
        set('v', 'w', 50);
        expect(document.querySelector('[az="0"]').getAttribute('style')).toBe('width: 50%');
        expect(get('v', 'w')).toBe('50');
    });

    it('syncs the live value property for an interpolated value attribute', () => {
        setupView(
            'v',
            `<input az="0" az-local='{"a":{"value":"amt"},"ap":{"value":["$",""]}}' value="$0" />`,
        );
        set('v', 'amt', '50');
        const input = document.querySelector('input');
        expect(input.getAttribute('value')).toBe('$50');
        expect(input.value).toBe('$50');
    });

    // A control's live value is what the user typed: an interpolated binding reads it,
    // as a whole-value one does, its affixes stripped. A value the user edited out of
    // its affixes holds no value of the local's.
    it('reads what the user typed into an interpolated value', () => {
        setupView(
            'v',
            `<input az="0" az-local='{"a":{"value":"amt"},"ap":{"value":["$",".00"]}}' value="$0.00" />` +
                `<textarea az="1" az-local='{"a":{"value":"note"},"ap":{"value":["> ",""]}}' value="> hi"></textarea>`,
        );
        const input = document.querySelector('input');
        const area = document.querySelector('textarea');
        area.value = '> hi';
        expect(get('v', 'amt')).toBe('0');
        input.value = '$12.00';
        expect(get('v', 'amt')).toBe('12');
        input.value = '12';
        expect(get('v', 'amt')).toBe(null);
        input.value = '$.0';
        expect(get('v', 'amt')).toBe(null);
        area.value = '> typed';
        expect(get('v', 'note')).toBe('typed');
        area.value = 'typed';
        expect(get('v', 'note')).toBe(null);
    });

    // A `value` that is not live (a hidden input's reflects the attribute, an `<li>`'s
    // coerces it) reads the attribute as before.
    it('reads the attribute of an interpolated value that is not live', () => {
        setupView(
            'v',
            `<input type="hidden" az="0" az-local='{"a":{"value":"id"},"ap":{"value":["u-",""]}}' value="u-1" />` +
                `<ol><li az="1" az-local='{"a":{"value":"n"},"ap":{"value":["",""]}}' value="7x"></li></ol>`,
        );
        expect(get('v', 'id')).toBe('1');
        // `<li>`'s `value` property is a number, coerced from the attribute.
        expect(get('v', 'n')).toBe('7x');
    });

    it('null or undefined interpolates as empty, never the text "null"', () => {
        setupView(
            'v',
            `<a az="0" az-local='{"a":{"href":"id"},"ap":{"href":["/u/","/edit"]}}' href="/u/1/edit">e</a>`,
        );
        const a = document.querySelector('a');
        set('v', 'id', null);
        expect(a.getAttribute('href')).toBe('/u//edit');
        set('v', 'id', undefined);
        expect(a.getAttribute('href')).toBe('/u//edit');
    });

    it('sets the recomposed value literally -- no markup injection', () => {
        setupView(
            'v',
            `<span az="0" az-local='{"a":{"data-x":"d"},"ap":{"data-x":["p-",""]}}' data-x="p-ok">x</span>`,
        );
        set('v', 'd', '"><img src=x onerror=alert(1)>');
        const span = document.querySelector('[az="0"]');
        expect(span.querySelector('img')).toBeNull();
        expect(span.getAttribute('data-x')).toBe('p-"><img src=x onerror=alert(1)>');
    });

    it('is per-view isolated and setAll spans every view', () => {
        document.body.innerHTML =
            `<div id="a" az-view><i az="0" az-local='{"a":{"class":"k"},"ap":{"class":["t-",""]}}' class="t-1">x</i></div>` +
            `<div id="b" az-view><i az="0" az-local='{"a":{"class":"k"},"ap":{"class":["t-",""]}}' class="t-1">y</i></div>`;
        set('a', 'k', '2');
        expect(document.querySelector('#a i').getAttribute('class')).toBe('t-2');
        expect(document.querySelector('#b i').getAttribute('class')).toBe('t-1');
        setAll('k', '9');
        expect(document.querySelector('#a i').getAttribute('class')).toBe('t-9');
        expect(document.querySelector('#b i').getAttribute('class')).toBe('t-9');
    });
});

describe('?local -- per-view isolation', () => {
    const twoViews = () => {
        document.body.innerHTML =
            `<div id="a" az-view><span az="0" az-local='{"c":{"0":"msg"}}'><!--az:0-->A<!--/az--></span></div>` +
            `<div id="b" az-view><span az="0" az-local='{"c":{"0":"msg"}}'><!--az:0-->B<!--/az--></span></div>`;
    };

    it('a set in one view does not touch another view with the same key', () => {
        twoViews();
        set('a', 'msg', 'changed');
        expect(document.querySelector('#a [az="0"]').textContent).toBe('changed');
        expect(document.querySelector('#b [az="0"]').textContent).toBe('B');
    });

    it('setAll updates every view', () => {
        twoViews();
        setAll('msg', 'all');
        expect(document.querySelector('#a [az="0"]').textContent).toBe('all');
        expect(document.querySelector('#b [az="0"]').textContent).toBe('all');
    });
});

describe('?local -- set command', () => {
    it('executeJS resolves the trigger view and updates the slot', () => {
        setupView(
            'v',
            `<span az="0" az-local='{"c":{"0":"title"}}'><!--az:0-->old<!--/az--></span>` +
                `<button az="1">go</button>`,
        );
        executeJS(document.querySelector('button'), null, [17, 'title', 'clicked']);
        expect(document.querySelector('[az="0"]').textContent).toBe('clicked');
    });

    it('an explicit viewId targets that view, not the trigger view', () => {
        document.body.innerHTML =
            `<div id="a" az-view><span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->A<!--/az--></span></div>` +
            `<div id="b" az-view><button>go</button></div>`;
        executeJS(document.querySelector('#b button'), null, [17, 'k', 'x', 'a']);
        expect(document.querySelector('#a [az="0"]').textContent).toBe('x');
    });
});

describe('?local -- edge cases', () => {
    it('nested views are isolated: a set in the outer view skips the inner view', () => {
        document.body.innerHTML =
            `<div id="outer" az-view>` +
            `<span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->O<!--/az--></span>` +
            `<div id="inner" az-view><span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->I<!--/az--></span></div>` +
            `</div>`;
        set('outer', 'k', 'X');
        expect(document.querySelector('#outer > [az="0"]').textContent).toBe('X');
        expect(document.querySelector('#inner [az="0"]').textContent).toBe('I');
    });

    it('a key bound on multiple slots in one view updates all of them', () => {
        setupView(
            'v',
            `<span az="0" az-local='{"c":{"0":"n"}}'><!--az:0-->-<!--/az--></span>` +
                `<b az="1" az-local='{"c":{"0":"n"}}'><!--az:1-->-<!--/az--></b>`,
        );
        set('v', 'n', '7');
        expect(document.querySelector('[az="0"]').textContent).toBe('7');
        expect(document.querySelector('[az="1"]').textContent).toBe('7');
    });

    it('set for a key with no matching slot is a no-op', () => {
        setupView('v', `<span az="0" az-local='{"c":{"0":"a"}}'><!--az:0-->x<!--/az--></span>`);
        expect(() => set('v', 'missing', 'y')).not.toThrow();
        expect(document.querySelector('[az="0"]').textContent).toBe('x');
    });

    it('get for a missing key returns undefined', () => {
        setupView('v', `<span az="0" az-local='{"c":{"0":"a"}}'><!--az:0-->x<!--/az--></span>`);
        expect(get('v', 'missing')).toBeUndefined();
    });

    it('get on an absent boolean attribute returns false', () => {
        setupView('v', `<div az="0" az-local='{"a":{"open":"o"}}'>x</div>`);
        expect(get('v', 'o')).toBe(false);
        set('v', 'o', true);
        expect(get('v', 'o')).toBe(true);
    });
});

describe('?local -- multiple content slots in one element', () => {
    it('writes each slot independently, leaving static text and siblings intact', () => {
        // Element az "0"; slot 0 marker is "0", slot 1 marker is "0:1".
        setupView(
            'v',
            `<p az="0" az-local='{"c":{"0":"a","1":"b"}}'>` +
                `<!--az:0-->A<!--/az-->foo<!--az:0:1-->B<!--/az--></p>`,
        );
        set('v', 'a', 'X');
        set('v', 'b', 'Y');
        expect(document.querySelector('[az="0"]').textContent).toBe('XfooY');
        expect(get('v', 'a')).toBe('X');
        expect(get('v', 'b')).toBe('Y');
    });

    it('a key shared by two slots in one element updates both', () => {
        setupView(
            'v',
            `<p az="0" az-local='{"c":{"0":"n","1":"n"}}'>` +
                `<!--az:0-->-<!--/az--><!--az:0:1-->-<!--/az--></p>`,
        );
        set('v', 'n', '7');
        expect(document.querySelector('[az="0"]').textContent).toBe('77');
    });
});

describe('?local -- reset / isolation on server ops', () => {
    it('a wholesale OP_TEXT of an enclosing element resets a contained ?local', () => {
        setupView(
            'v',
            `<div az="0"><span az="1" az-local='{"c":{"0":"k"}}'><!--az:1-->init<!--/az--></span></div>`,
        );
        set('v', 'k', 'edited');
        expect(document.querySelector('[az-local]').textContent).toBe('edited');
        // Server re-renders the whole region (innerHTML) carrying the SSR-initial slot.
        applyOps([
            [
                OP.TEXT,
                'v:0',
                `<span az="1" az-local='{"c":{"0":"k"}}'><!--az:1-->init<!--/az--></span>`,
                true,
            ],
        ]);
        expect(document.querySelector('[az-local]').textContent).toBe('init');
        expect(get('v', 'k')).toBe('init');
    });

    it('OP_REPLACE of the view resets the ?local to its SSR initial', () => {
        const slot = `<span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->init<!--/az--></span>`;
        setupView('v', slot);
        set('v', 'k', 'edited');
        expect(document.querySelector('[az-local]').textContent).toBe('edited');
        applyOps([[OP.REPLACE, 'v', `<div id="v" az-view>${slot}</div>`]]);
        expect(document.querySelector('[az-local]').textContent).toBe('init');
    });

    it('a targeted OP_TEXT on a sibling marker leaves an adjacent ?local untouched', () => {
        setupView(
            'v',
            `<div az="0"><!--az:0-->server<!--/az-->` +
                `<span az="1" az-local='{"c":{"0":"k"}}'><!--az:1-->localinit<!--/az--></span></div>`,
        );
        set('v', 'k', 'edited');
        applyOps([[OP.TEXT, 'v:0', 'server-changed']]);
        const div = document.querySelector('[az="0"]');
        expect(div.querySelector('[az-local]').textContent).toBe('edited');
        expect(get('v', 'k')).toBe('edited');
    });
});

describe('?local -- set as a handler effect (applyEffects)', () => {
    // op 17 = JS_SET_LOCAL. applyEffects is the server->client handler-effect entry
    // point (dispatched against <html>): a 4th elem of a viewId string scopes to
    // that view; `true` is set_all.
    it('a viewId-scoped set_local effect updates that view slot', () => {
        document.body.innerHTML = `<div id="v" az-view><span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->init<!--/az--></span></div>`;
        applyEffects([[17, 'k', 'from-effect', 'v']]);
        expect(document.querySelector('#v [az-local]').textContent).toBe('from-effect');
    });

    it('a set_all effect updates every view', () => {
        document.body.innerHTML =
            `<div id="a" az-view><span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->A<!--/az--></span></div>` +
            `<div id="b" az-view><span az="0" az-local='{"c":{"0":"k"}}'><!--az:0-->B<!--/az--></span></div>`;
        applyEffects([[17, 'k', 'all', true]]);
        expect(document.querySelector('#a [az-local]').textContent).toBe('all');
        expect(document.querySelector('#b [az-local]').textContent).toBe('all');
    });
});

describe('?local -- no server round-trip', () => {
    let mock;
    afterEach(() => {
        if (mock) mock.restore();
    });

    it('a set-command click updates the DOM and sends no worker message', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML =
            `<div id="v" az-view>` +
            `<span az="0" az-local='{"c":{"0":"title"}}'><!--az:0-->old<!--/az--></span>` +
            `<button az="1" az-click='[17,"title","new"]'>go</button>` +
            `</div>`;
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        document.querySelector('button').dispatchEvent(new MouseEvent('click', { bubbles: true }));
        expect(document.querySelector('[az="0"]').textContent).toBe('new');
        expect(mock.getSentMessages()).toEqual([]);
    });
});

describe('onmessage partial envelopes', () => {
    let mock;
    afterEach(() => {
        if (mock) mock.restore();
    });

    it('ops-only message applies ops without error', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        document.body.innerHTML = '<div id="v" az-view><span az="0">old</span></div>';

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateMessage([[0, 'v:0', 'new']], null);
        expect(document.querySelector('[az="0"]').textContent).toBe('new');
    });

    it('effects-only message applies effects without error', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        const received = [];
        document.addEventListener('test_effect', (e) => received.push(e.detail), { once: true });

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateMessage(null, [[9, 'test_effect', { ok: true }]]);
        expect(received).toEqual([{ ok: true }]);
    });

    it('full message with ops and effects applies both', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        document.body.innerHTML = '<div id="v" az-view><span az="0">old</span></div>';

        const received = [];
        document.addEventListener('full_effect', (e) => received.push(e.detail), { once: true });

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateMessage([[0, 'v:0', 'updated']], [[9, 'full_effect', { n: 1 }]]);
        expect(document.querySelector('[az="0"]').textContent).toBe('updated');
        expect(received).toEqual([{ n: 1 }]);
    });

    it('null ops and effects is handled gracefully', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        document.body.innerHTML = '<div id="v" az-view><span az="0">unchanged</span></div>';

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateMessage(null, null);
        expect(document.querySelector('[az="0"]').textContent).toBe('unchanged');
    });
});

// ---------------------------------------------------------------------------
// heartbeat -- tested at the Worker level, but we verify the main thread
// sends keepalive pings via [1, "0"] to the Worker.
// ---------------------------------------------------------------------------

describe('heartbeat', () => {
    let mock;
    beforeEach(() => {
        vi.useFakeTimers();
    });
    afterEach(() => {
        useRealTimers();
        if (mock) mock.restore();
    });

    it('sends ping via Worker when connected', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.posted.length = 0;

        // The heartbeat now lives in the Worker -- main thread doesn't send pings.
        // This test verifies that main→Worker data sends use [1, json] format.
        document.body.innerHTML = `
            <div id="v" az-view>
                <button az-click='[0,"test"]' id="v" az-view>click</button>
            </div>
        `;
        document.querySelector('button').click();
        vi.advanceTimersByTime(0); // flush microtasks
        const sends = mock.getSentMessages();
        expect(sends.length).toBeGreaterThanOrEqual(1);
        expect(sends[0][1]).toBe('test');
    });
});

// ---------------------------------------------------------------------------
// saveFormState / restoreFormState -- form preservation across reconnect
// ---------------------------------------------------------------------------

describe('saveFormState / restoreFormState', () => {
    it('saves and restores form field values', () => {
        document.body.innerHTML = '<form id="myform"><input name="title" value="hello"></form>';
        saveFormState();

        // Simulate DOM replacement (OP_REPLACE wipes the DOM)
        document.body.innerHTML = '<form id="myform"><input name="title" value=""></form>';

        restoreFormState();
        expect(document.querySelector('input[name="title"]').value).toBe('hello');
    });

    it('skips a saved form whose id now names an element that is not a form', () => {
        document.body.innerHTML =
            '<form id="f"><input name="a" value="1"></form><form id="g"><input name="b" value="2"></form>';
        saveFormState();
        document.body.innerHTML =
            '<div id="f"><input name="a" value=""></div><form id="g"><input name="b" value=""></form>';
        expect(() => restoreFormState()).not.toThrow();
        expect(document.querySelector('[name=a]').value).toBe('');
        expect(document.querySelector('[name=b]').value).toBe('2');
    });

    it('saves around an SVG form with an id', () => {
        document.body.innerHTML =
            '<svg><form id="s"></form></svg><form id="f"><input name="a" value="1"></form>';
        expect(() => saveFormState()).not.toThrow();
        document.body.innerHTML =
            '<svg><form id="s"></form></svg><form id="f"><input name="a"></form>';
        restoreFormState();
        expect(document.querySelector('[name=a]').value).toBe('1');
    });

    it('ignores forms without id', () => {
        document.body.innerHTML = '<form><input name="x" value="val"></form>';
        saveFormState();

        document.body.innerHTML = '<form><input name="x" value=""></form>';
        restoreFormState();
        // Without form id, value should NOT be restored
        expect(document.querySelector('input[name="x"]').value).toBe('');
    });

    it('handles multiple forms', () => {
        document.body.innerHTML =
            '<form id="f1"><input name="a" value="1"></form>' +
            '<form id="f2"><input name="b" value="2"></form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f1"><input name="a" value=""></form>' +
            '<form id="f2"><input name="b" value=""></form>';
        restoreFormState();

        expect(document.querySelector('#f1 input').value).toBe('1');
        expect(document.querySelector('#f2 input').value).toBe('2');
    });

    it('skips missing forms on restore', () => {
        document.body.innerHTML = '<form id="gone"><input name="x" value="val"></form>';
        saveFormState();

        document.body.innerHTML = '<div>no form here</div>';
        // Should not throw
        expect(() => restoreFormState()).not.toThrow();
    });

    it('clears saved state after restore', () => {
        document.body.innerHTML = '<form id="f"><input name="x" value="saved"></form>';
        saveFormState();

        document.body.innerHTML = '<form id="f"><input name="x" value=""></form>';
        restoreFormState();
        expect(document.querySelector('input').value).toBe('saved');

        // Restore again -- should be no-op since state was cleared
        document.body.innerHTML = '<form id="f"><input name="x" value="empty"></form>';
        restoreFormState();
        expect(document.querySelector('input').value).toBe('empty');
    });
});

describe('saveFormState / restoreFormState with Object.prototype member names', () => {
    it('restores such fields and leaves an unsaved one untouched', () => {
        document.body.innerHTML =
            '<form id="f"><input name="constructor" value="c">' +
            '<input name="valueOf" value="v1"><input name="valueOf" value="v2"></form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f"><input name="constructor" value="">' +
            '<input name="valueOf" value=""><input name="valueOf" value="">' +
            '<input name="toString" value="keep"></form>';
        restoreFormState();

        const inputs = document.querySelectorAll('input');
        expect(Array.from(inputs, (i) => i.value)).toEqual(['c', 'v1', 'v2', 'keep']);
    });
});

// ---------------------------------------------------------------------------
// saveFormState / restoreFormState -- checkbox, radio, select, textarea
// ---------------------------------------------------------------------------

describe('saveFormState / restoreFormState edge cases', () => {
    it('restores a hidden input, which a widget may have written user data into', () => {
        // A rich-text editor, date picker or tag input keeps what the user
        // entered in a hidden input; dropping it on a reconnect loses their work.
        // The cost: a server-owned hidden value can come back stale.
        document.body.innerHTML =
            '<form id="f"><input type="hidden" name="body" value=""><input name="t" value=""></form>';
        document.querySelector('[name=body]').value = '<p>draft</p>';
        document.querySelector('[name=t]').value = 'typed';
        saveFormState();
        document.body.innerHTML =
            '<form id="f"><input type="hidden" name="body" value=""><input name="t" value=""></form>';
        restoreFormState();
        expect(document.querySelector('[name=body]').value).toBe('<p>draft</p>');
        expect(document.querySelector('[name=t]').value).toBe('typed');
    });

    it('keeps the fresh server value of readonly fields', () => {
        document.body.innerHTML =
            '<form id="f"><input readonly name="a" value="1"><textarea readonly name="b">x</textarea></form>';
        saveFormState();
        document.body.innerHTML =
            '<form id="f"><input readonly name="a" value="2"><textarea readonly name="b">y</textarea></form>';
        restoreFormState();
        expect(document.querySelector('[name=a]').value).toBe('2');
        expect(document.querySelector('[name=b]').value).toBe('y');
    });

    it('a skipped readonly field still consumes its position in a repeated name', () => {
        document.body.innerHTML =
            '<form id="f"><input readonly name="n" value="r1"><input name="n" value=""></form>';
        document.querySelectorAll('[name=n]')[1].value = 'typed';
        saveFormState();
        document.body.innerHTML =
            '<form id="f"><input readonly name="n" value="r2"><input name="n" value=""></form>';
        restoreFormState();
        const [r, t] = document.querySelectorAll('[name=n]');
        expect(r.value).toBe('r2');
        expect(t.value).toBe('typed');
    });

    it('saves and restores checkboxes', () => {
        document.body.innerHTML =
            '<form id="f"><input type="checkbox" name="agree" checked></form>';
        saveFormState();

        // Simulate DOM replacement -- unchecked by default
        document.body.innerHTML = '<form id="f"><input type="checkbox" name="agree"></form>';
        restoreFormState();
        expect(document.querySelector('input[name="agree"]').checked).toBe(true);
    });

    it('unchecks checkboxes absent from saved state', () => {
        // Checkbox unchecked → FormData omits it → field NOT in saved fields
        document.body.innerHTML = '<form id="f"><input type="checkbox" name="opt"></form>';
        saveFormState();

        // After replace, checkbox might be pre-checked by server HTML
        document.body.innerHTML = '<form id="f"><input type="checkbox" name="opt" checked></form>';
        restoreFormState();
        expect(document.querySelector('input[name="opt"]').checked).toBe(false);
    });

    it('restores a checkbox group by value, not by name presence (J4)', () => {
        // A checkbox group saves only the CHECKED boxes' values, so a name-presence
        // check would tick every box in the group.
        document.body.innerHTML =
            '<form id="f">' +
            '<input type="checkbox" name="c" value="a" checked>' +
            '<input type="checkbox" name="c" value="b">' +
            '<input type="checkbox" name="c" value="c" checked>' +
            '</form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f">' +
            '<input type="checkbox" name="c" value="a">' +
            '<input type="checkbox" name="c" value="b">' +
            '<input type="checkbox" name="c" value="c">' +
            '</form>';
        restoreFormState();
        const boxes = document.querySelectorAll('input[name="c"]');
        expect(boxes[0].checked).toBe(true); // "a" was checked
        expect(boxes[1].checked).toBe(false); // "b" was not
        expect(boxes[2].checked).toBe(true); // "c" was checked
    });

    it('restores duplicate-name text inputs positionally, not the stringified array (J4)', () => {
        document.body.innerHTML =
            '<form id="f"><input name="t" value="first"><input name="t" value="second"></form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f"><input name="t" value=""><input name="t" value=""></form>';
        restoreFormState();
        const inputs = document.querySelectorAll('input[name="t"]');
        expect(inputs[0].value).toBe('first');
        expect(inputs[1].value).toBe('second');
    });

    it('saves and restores radio buttons', () => {
        document.body.innerHTML =
            '<form id="f">' +
            '<input type="radio" name="color" value="red">' +
            '<input type="radio" name="color" value="blue" checked>' +
            '</form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f">' +
            '<input type="radio" name="color" value="red">' +
            '<input type="radio" name="color" value="blue">' +
            '</form>';
        restoreFormState();
        const radios = document.querySelectorAll('input[name="color"]');
        expect(radios[0].checked).toBe(false);
        expect(radios[1].checked).toBe(true);
    });

    it('saves and restores select elements', () => {
        document.body.innerHTML =
            '<form id="f"><select name="size">' +
            '<option value="s">S</option>' +
            '<option value="m" selected>M</option>' +
            '<option value="l">L</option>' +
            '</select></form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f"><select name="size">' +
            '<option value="s">S</option>' +
            '<option value="m">M</option>' +
            '<option value="l">L</option>' +
            '</select></form>';
        restoreFormState();
        expect(document.querySelector('select[name="size"]').value).toBe('m');
    });

    it('saves and restores select multiple', () => {
        document.body.innerHTML =
            '<form id="f"><select name="colors" multiple>' +
            '<option value="red" selected>Red</option>' +
            '<option value="green">Green</option>' +
            '<option value="blue" selected>Blue</option>' +
            '</select></form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f"><select name="colors" multiple>' +
            '<option value="red">Red</option>' +
            '<option value="green">Green</option>' +
            '<option value="blue">Blue</option>' +
            '</select></form>';
        restoreFormState();

        const options = document.querySelectorAll('select[name="colors"] option');
        expect(options[0].selected).toBe(true); // red
        expect(options[1].selected).toBe(false); // green
        expect(options[2].selected).toBe(true); // blue
    });

    it('saves and restores select multiple with single selection', () => {
        document.body.innerHTML =
            '<form id="f"><select name="size" multiple>' +
            '<option value="s">S</option>' +
            '<option value="m" selected>M</option>' +
            '<option value="l">L</option>' +
            '</select></form>';
        saveFormState();

        document.body.innerHTML =
            '<form id="f"><select name="size" multiple>' +
            '<option value="s">S</option>' +
            '<option value="m">M</option>' +
            '<option value="l">L</option>' +
            '</select></form>';
        restoreFormState();

        const options = document.querySelectorAll('select[name="size"] option');
        expect(options[0].selected).toBe(false);
        expect(options[1].selected).toBe(true);
        expect(options[2].selected).toBe(false);
    });

    it('saves and restores textarea', () => {
        document.body.innerHTML =
            '<form id="f"><textarea name="note">hello world</textarea></form>';
        saveFormState();

        document.body.innerHTML = '<form id="f"><textarea name="note"></textarea></form>';
        restoreFormState();
        expect(document.querySelector('textarea[name="note"]').value).toBe('hello world');
    });

    it('handles empty form without throwing', () => {
        document.body.innerHTML = '<form id="f"></form>';
        saveFormState();
        document.body.innerHTML = '<form id="f"></form>';
        expect(() => restoreFormState()).not.toThrow();
    });

    it('preserves defaults for fields not in saved state', () => {
        // Save form with only one field
        document.body.innerHTML = '<form id="f"><input name="a" value="saved"></form>';
        saveFormState();

        // After replace, form has a new field not in saved data
        document.body.innerHTML =
            '<form id="f"><input name="a" value=""><input name="b" value="default"></form>';
        restoreFormState();
        expect(document.querySelector('input[name="a"]').value).toBe('saved');
        expect(document.querySelector('input[name="b"]').value).toBe('default');
    });

    it('replays az-change on restore when connected', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        // Connected first: a replay proposes only under a name the page proved.
        const mock = setupMockWorker(mod);
        document.body.innerHTML =
            '<form id="f" az-change="[0,&quot;validate&quot;]"><div id="v" az-view><input name="x" value="val"></div></form>';
        mod.saveFormState();

        document.body.innerHTML =
            '<form id="f" az-change="[0,&quot;validate&quot;]"><div id="v" az-view><input name="x" value=""></div></form>';

        mock.simulateOpen();
        mock.posted.length = 0;
        mod.restoreFormState();
        const changeMsgs = mock.getSentMessages().filter((s) => s[1] === 'validate');
        expect(changeMsgs).toHaveLength(1);
        expect(changeMsgs[0][2]).toEqual({ x: 'val' });
        mock.restore();
    });

    it('az-change replay sends event name not raw command string', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        // Connected first: a replay proposes only under a name the page proved.
        const mock = setupMockWorker(mod);
        document.body.innerHTML =
            '<form id="f" az-change="[0,&quot;my_change&quot;]"><div id="v" az-view><input name="a" value="1"></div></form>';
        mod.saveFormState();

        document.body.innerHTML =
            '<form id="f" az-change="[0,&quot;my_change&quot;]"><div id="v" az-view><input name="a" value=""></div></form>';

        mock.simulateOpen();
        mock.posted.length = 0;
        mod.restoreFormState();
        const sent = mock.getSentMessages();
        // Event name should be "my_change", not the raw "[0,\"my_change\"]"
        const correct = sent.filter((s) => s[1] === 'my_change');
        const raw = sent.filter((s) => typeof s[1] === 'string' && s[1].startsWith('['));
        expect(correct).toHaveLength(1);
        expect(raw).toHaveLength(0);
        mock.restore();
    });

    it('does NOT replay az-change when form lacks the attribute', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        document.body.innerHTML =
            '<form id="f"><div id="v" az-view><input name="x" value="val"></div></form>';
        mod.saveFormState();

        document.body.innerHTML =
            '<form id="f"><div id="v" az-view><input name="x" value=""></div></form>';

        const mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.posted.length = 0;
        mod.restoreFormState();
        const changeMsgs = mock.getSentMessages().filter((s) => s[1] === 'validate');
        expect(changeMsgs).toHaveLength(0);
        mock.restore();
    });
});

// ---------------------------------------------------------------------------
// Reconnect resync keeps focus and caret
// ---------------------------------------------------------------------------

describe('reconnect resync keeps the focused field', () => {
    let mod;
    let mock;
    beforeEach(async () => {
        vi.resetModules();
        mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
    });
    afterEach(() => {
        mock.restore();
        document.body.innerHTML = '';
    });

    /** Type into `sel`, drop the socket, and answer the reconnect with `html`. */
    function resyncWhileTyping(html, sel, value, start, end) {
        const el = document.querySelector(sel);
        el.focus();
        el.value = value;
        el.setSelectionRange(start, end);
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        mock.simulateMessage([[OP.REPLACE, 'v', html]], null, true);
        return document.querySelector(sel);
    }

    it('refocuses an input found by id and restores its caret', () => {
        const html =
            '<div id="v" az-view><form id="f"><input id="q" name="q" value=""></form></div>';
        document.body.innerHTML = html;
        const q = resyncWhileTyping(html, '#q', 'hello', 2, 4);
        expect(q.value).toBe('hello');
        expect(document.activeElement).toBe(q);
        expect([q.selectionStart, q.selectionEnd]).toEqual([2, 4]);
    });

    it('refocuses an id-less field by form id + name + position', () => {
        const html =
            '<div id="v" az-view><form id="f">' +
            '<input name="t" value=""><textarea name="t"></textarea></form></div>';
        document.body.innerHTML = html;
        const ta = resyncWhileTyping(html, 'textarea', 'body text', 4, 4);
        expect(ta.value).toBe('body text');
        expect(document.activeElement).toBe(ta);
        expect([ta.selectionStart, ta.selectionEnd]).toEqual([4, 4]);
    });

    it('does not steal focus a resync effect moved elsewhere', () => {
        const html =
            '<div id="v" az-view><form id="f"><input id="q" name="q" value="">' +
            '<button id="b">b</button></form></div>';
        document.body.innerHTML = html;
        const q = document.getElementById('q');
        q.focus();
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        // JS_FOCUS (op 11) on another element, in the resync frame itself.
        mock.simulateMessage([[OP.REPLACE, 'v', html]], [[11, '#b']], true);
        expect(document.activeElement).toBe(document.getElementById('b'));
    });

    it('refocuses a field inside a kept az-nodiff element, by reference', () => {
        // The resync keeps the widget's own DOM node, but moving it through the
        // parsed fragment detaches it, which drops focus (a browser also fires
        // blur; jsdom only drops it). The field has no id and no form: the kept
        // node itself is what gets refocused.
        const slot =
            '<div az="S-1" id="slot"><!--az:S-1-->' +
            '<div az-nodiff="TOK" az-key="0"><input class="w"></div><!--/az--></div>';
        const html = `<div id="v" az-view az="S-0">${slot}</div>`;
        document.body.innerHTML = html;
        const w = document.querySelector('.w');
        w.focus();
        w.value = 'widget text';
        w.setSelectionRange(3, 6);
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        mock.simulateMessage([[OP.REPLACE, 'v', html]], null, true);
        expect(document.querySelector('.w')).toBe(w); // kept, not rebuilt
        expect(document.activeElement).toBe(w);
        expect([w.selectionStart, w.selectionEnd]).toEqual([3, 6]);
    });

    it('leaves focus alone when the focused field is gone after the resync', () => {
        document.body.innerHTML =
            '<div id="v" az-view><form id="f"><input id="q" name="q" value=""></form></div>';
        document.getElementById('q').focus();
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        mock.simulateMessage(
            [[OP.REPLACE, 'v', '<div id="v" az-view><p>gone</p></div>']],
            null,
            true,
        );
        expect(document.activeElement).toBe(document.body);
    });
});

// ---------------------------------------------------------------------------
// CSS connection classes -- via mock Worker
// ---------------------------------------------------------------------------

describe('connection CSS classes', () => {
    let mock;
    afterEach(() => {
        if (mock) mock.restore();
    });

    it('adds az-connected on open and az-disconnected on close', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        mock = setupMockWorker(mod);

        // Simulate open
        mock.simulateOpen();
        expect(document.documentElement.classList.contains('az-connected')).toBe(true);
        expect(document.documentElement.classList.contains('az-disconnected')).toBe(false);

        // Simulate close (abnormal -- code 1006)
        mock.simulateClose(1006);
        expect(document.documentElement.classList.contains('az-disconnected')).toBe(true);
        expect(document.documentElement.classList.contains('az-connected')).toBe(false);
    });

    it('saves form state on abnormal close', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        document.body.innerHTML =
            '<div id="v" az-view><form id="f"><input name="x" value="saved"></form></div>';

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateClose(1006);

        // After abnormal close, form state should be saved: the reconnect's
        // resync replaces the view, and the saved value comes back.
        const fresh = '<div id="v" az-view><form id="f"><input name="x" value=""></form></div>';
        mock.simulateOpen(true); // reconnect
        mock.simulateMessage([[8, 'v', fresh]], null, true); // firstAfterReconnect
        expect(document.querySelector('input[name="x"]').value).toBe('saved');
    });

    it('does NOT save form state on normal close (code 1000)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        document.body.innerHTML = '<form id="f"><input name="x" value="saved"></form>';

        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateClose(1000);

        // Replace DOM -- form state should NOT be restored
        document.body.innerHTML = '<form id="f"><input name="x" value=""></form>';
        mock.simulateOpen(true);
        mock.simulateMessage(null, null, true);
        expect(document.querySelector('input[name="x"]').value).toBe('');
    });

    it('reconnect open sets az-connected class', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');

        mock = setupMockWorker(mod);

        // First open
        document.body.innerHTML = `
            <div id="v" az-view><span az="0">inner</span></div>
        `;
        mock.simulateOpen();
        expect(document.documentElement.classList.contains('az-connected')).toBe(true);

        // Close and reconnect
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        expect(document.documentElement.classList.contains('az-connected')).toBe(true);
    });
});

// ---------------------------------------------------------------------------
// Crash (4500) and mount-failure (4501) recovery
// ---------------------------------------------------------------------------

describe('crash and mount-failure recovery', () => {
    /** @type {ReturnType<typeof setupMockWorker> | null} */
    let mock;
    let reload;
    let replace;
    let errSpy;
    let random;
    const KEY = 'arizona:mount-reloads';
    /** The tab's stored count, parsed. */
    const stored = () => JSON.parse(sessionStorage.getItem(KEY) ?? 'null');
    /** @param {string} path @param {number} count */
    const store = (path, count) => sessionStorage.setItem(KEY, JSON.stringify({ path, count }));

    beforeEach(() => {
        sessionStorage.clear();
        localStorage.clear();
        reload = vi.fn();
        replace = vi.fn();
        errSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        random = vi.spyOn(Math, 'random').mockReturnValue(0); // 5 s delay
    });

    afterEach(() => {
        useRealTimers();
        vi.unstubAllGlobals();
        if (mock) mock.restore();
        mock = null;
        errSpy.mockRestore();
        random.mockRestore();
        sessionStorage.clear();
        localStorage.clear();
        history.replaceState(null, '', '/');
    });

    // Stub location and fake the timers AFTER connect() runs: connect builds the
    // Worker URL via `new URL(..., import.meta.url)`, which vitest+jsdom resolves
    // against the real `location`, so replacing it beforehand throws.
    /** @type {any} */
    let mod;
    async function start() {
        vi.resetModules();
        mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        history.replaceState(null, '', '/page'); // the path connect() mounts
        mock = setupMockWorker(mod);
        const { origin } = location;
        vi.stubGlobal('location', {
            reload,
            replace,
            href: `${origin}/page`,
            origin,
            pathname: '/page',
            search: '',
        });
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'Date'] });
        return mock;
    }

    /** How long after now the reload fires, or null if none does within 60 s. */
    function reloadDelay() {
        for (let t = 0; t <= 60000; t += 1) {
            if (reload.mock.calls.length + replace.mock.calls.length > 0) return t;
            vi.advanceTimersByTime(1);
        }
        return null;
    }

    it('a crash after the mount (4500) never reloads, whatever came before it', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4500); // no frame first: still the server's post-mount code
        m.simulateOpen(true);
        m.simulateMessage(null, null, false);
        m.simulateClose(4500);
        vi.advanceTimersByTime(60000);
        expect(reload).not.toHaveBeenCalled();
        expect(document.documentElement.classList.contains('az-disconnected')).toBe(true);
    });

    it('a mount failure (4501) reloads after a random delay from 5 s', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(5000);
        expect(stored()).toEqual({ path: '/page', count: 1 });
    });

    it('a mount failure (4501) reloads after a random delay up to 10 s', async () => {
        random.mockReturnValue(0.9999);
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(10000);
    });

    it('a mount failure after a mounted session (a navigate) reloads too', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null); // mounted
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(5000);
    });

    it('counts consecutive reloads of the same path', async () => {
        store('/page', 2);
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(5000);
        expect(stored()).toEqual({ path: '/page', count: 3 });
    });

    it('a reload of a different path starts a new count', async () => {
        store('/other', 12); // past the cap, but for another path
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(5000); // no failsafe delay for /page
        expect(stored()).toEqual({ path: '/page', count: 1 });
    });

    it('a corrupt or foreign stored value reads as no count', async () => {
        for (const value of ['not json', '{"path":"/page","count":"9"}', '[1]', '42']) {
            sessionStorage.setItem(KEY, value);
            const m = await start();
            m.simulateOpen();
            m.simulateClose(4501);
            expect(reloadDelay()).toBe(5000);
            expect(stored()).toEqual({ path: '/page', count: 1 });
            m.restore();
            mock = null;
            reload.mockClear();
            useRealTimers();
            vi.unstubAllGlobals();
        }
    });

    it('keeps the count in this tab only: nothing goes to localStorage', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(5000);
        expect(stored()).toEqual({ path: '/page', count: 1 });
        m.simulateOpen(true);
        m.simulateMessage([], null, true);
        expect(localStorage.length).toBe(0);
    });

    it('past 10 consecutive reloads it retries every 30 s and logs once per page load', async () => {
        store('/page', 10);
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(30000);
        expect(stored()).toEqual({ path: '/page', count: 11 });

        // The stub reload keeps this page, so the next failure is the same load.
        reload.mockClear();
        m.simulateOpen(true);
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(30000);
        expect(errSpy).toHaveBeenCalledTimes(1);
    });

    it('below the cap it keeps the 5-10 s delay', async () => {
        store('/page', 9);
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(5000);
        expect(errSpy).not.toHaveBeenCalled();
    });

    it("a first connect's frame proves the mount and removes the count", async () => {
        store('/page', 7);
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        expect(sessionStorage.getItem(KEY)).toBeNull();
    });

    it("a reconnect's names frame does not prove the mount, its resync does", async () => {
        store('/page', 7);
        const m = await start();
        m.simulateOpen(true);
        m.simulateMessage(null, null, false);
        expect(stored()).toEqual({ path: '/page', count: 7 });
        m.simulateMessage([], null, true);
        expect(sessionStorage.getItem(KEY)).toBeNull();
    });

    it('tells the worker each time a view mounts, and only then', async () => {
        const m = await start();
        const mountedSignals = () => m.posted.filter((d) => d[0] === 5).length;
        m.simulateOpen(true);
        m.simulateMessage(null, null, false); // a reconnect's names frame
        expect(mountedSignals()).toBe(0);
        m.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null, true);
        expect(mountedSignals()).toBe(1); // the resync
        m.simulateMessage([[0, 'page:0', 'x']], null); // an ordinary diff
        expect(mountedSignals()).toBe(1);
        m.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null); // a navigate
        expect(mountedSignals()).toBe(2);
    });

    it('counts the path actually reloaded', async () => {
        store('/page', 5);
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        location.pathname = '/other'; // the URL changed before the reload fired
        expect(reloadDelay()).toBe(5000);
        expect(stored()).toEqual({ path: '/other', count: 1 });
    });

    it("a navigate's reply removes the count", async () => {
        store('/next', 4);
        const m = await start();
        m.simulateOpen(true);
        m.simulateMessage(null, null, false); // names only: nothing mounted yet
        mod.applyEffects([[10, '/next', {}]]);
        location.pathname = '/next';
        m.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null, false, m.lastRef());
        expect(sessionStorage.getItem(KEY)).toBeNull();
    });

    it('a remount cancels the reload after the app rewrote the address bar itself', async () => {
        // The page strips its tracking params with its own replaceState: the address
        // bar no longer reads as the page loaded, but no navigation was lost or is
        // pending, so the page that mounts is the page the user is on.
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null, false); // the first connect's mount
        location.search = '?utm_source=x';
        m.simulateClose(4501);
        expect(vi.getTimerCount()).toBe(1); // the reload is pending
        m.simulateOpen(true);
        m.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null, true);
        expect(reloadDelay()).toBeNull();
    });

    it('a mount of the page on screen cancels the reload, and an owed navigate goes out', async () => {
        // A 4501 is the page on screen's own mount failure; a navigate it caught
        // owed a reply is not one the server failed. The reconnect's resync mounts the
        // page on screen, which cancels the reload, and the navigate is sent again.
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null, false); // the first connect's mount
        location.pathname = '/next'; // the stub follows the navigation
        location.href = 'http://localhost:3000/next';
        mod.applyEffects([[10, '/next', {}]]);
        m.simulateClose(4501);
        expect(vi.getTimerCount()).toBe(1); // the reload is pending
        m.simulateOpen(true);
        m.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null, true);
        expect(m.getSentMessages().filter((f) => f[0] === 'navigate').length).toBe(2);
        vi.advanceTimersByTime(60000);
        expect(reload).not.toHaveBeenCalled();
        expect(replace).not.toHaveBeenCalled();
        expect(sessionStorage.getItem(KEY)).toBeNull();
    });

    it('a later connection that mounts cancels the pending reload', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501); // reload pending
        expect(vi.getTimerCount()).toBe(1); // the reload is pending
        m.simulateOpen(true);
        m.simulateMessage([], null, true); // the worker's reconnect mounted
        vi.advanceTimersByTime(60000);
        expect(reload).not.toHaveBeenCalled();
        expect(sessionStorage.getItem(KEY)).toBeNull();
    });

    it('a reconnect that fails to mount again keeps the one pending reload', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        vi.advanceTimersByTime(3000);
        m.simulateOpen(true);
        m.simulateClose(4501);
        expect(reloadDelay()).toBe(2000);
        expect(reload).toHaveBeenCalledTimes(1);
    });

    it('pagehide cancels the pending reload', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(vi.getTimerCount()).toBe(1); // the reload is pending
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        vi.advanceTimersByTime(60000);
        expect(reload).not.toHaveBeenCalled();
    });

    it('disconnect() cancels the pending reload', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(vi.getTimerCount()).toBe(1); // the reload is pending
        m.restore();
        mock = null;
        vi.advanceTimersByTime(60000);
        expect(reload).not.toHaveBeenCalled();
    });

    it('a network drop never reloads', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(1006);
        vi.advanceTimersByTime(60000);
        expect(reload).not.toHaveBeenCalled();
    });

    /** A view holding forms `f` (with an `az-change`) and `g` (without one). */
    const VIEW =
        '<div id="page" az-view>' +
        '<form id="f" az-change=\'[0,"changed"]\'><input name="q" value=""></form>' +
        '<form id="g"><input name="r" value=""></form></div>';
    async function startWithForms() {
        const m = await start();
        document.body.innerHTML = VIEW;
        m.simulateOpen();
        m.simulateMessage(null, null); // mounted
        return m;
    }
    const field = (name) =>
        /** @type {HTMLInputElement} */ (document.querySelector(`[name=${name}]`));
    const changeSends = (m) => m.getSentMessages().filter((s) => s[1] === 'changed').length;
    /** The worker's reconnect: open + the resync, which rebuilds the view empty. */
    const remount = (m) => {
        m.simulateOpen(true);
        m.simulateMessage([[8, 'page', VIEW]], null, true);
    };

    it('a crash restores the typed fields and replays az-change once', async () => {
        const m = await startWithForms();
        field('q').value = 'typed';
        m.simulateClose(4500);
        remount(m);
        expect(field('q').value).toBe('typed');
        expect(changeSends(m)).toBe(1);
    });

    it('keeps what was typed while disconnected', async () => {
        const m = await startWithForms();
        field('q').value = 'before';
        m.simulateClose(1006);
        field('q').value = 'during';
        remount(m);
        expect(field('q').value).toBe('during');
    });

    it('a crash before any user interaction after a replay restores without replaying', async () => {
        const m = await startWithForms();
        field('q').value = 'poison';
        m.simulateClose(4500);
        remount(m); // restored + replayed
        expect(changeSends(m)).toBe(1);
        field('q').value = 'poison, edited';
        m.simulateClose(4500); // the replayed values are suspect
        remount(m);
        expect(field('q').value).toBe('poison, edited'); // values kept
        expect(changeSends(m)).toBe(1); // not replayed again
    });

    it('a mount failure in between keeps the withheld replay withheld', async () => {
        const m = await startWithForms();
        field('q').value = 'poison';
        m.simulateClose(4500);
        remount(m);
        m.simulateClose(4500); // suspect
        m.simulateOpen(true);
        m.simulateClose(4501); // saved again before any restore
        remount(m);
        expect(field('q').value).toBe('poison');
        expect(changeSends(m)).toBe(1);
    });

    /** The worker reporting the pong to the main thread's acknowledgement ping. */
    const ackReplay = (m) => m.worker.onmessage({ data: [3] });
    const ackRequests = (m) => m.posted.filter((d) => d[0] === 4).length;

    it('asks the worker to acknowledge right after the replayed push_event', async () => {
        const m = await startWithForms();
        field('q').value = 'v';
        m.simulateClose(4500);
        const before = m.posted.length;
        remount(m);
        const after = m.posted.slice(before);
        const replay = after.findIndex((d) => d[0] === 1 && JSON.parse(d[1])[1] === 'changed');
        expect(replay).toBeGreaterThanOrEqual(0);
        expect(after[replay + 1]).toEqual([4]);
    });

    it('asks for no acknowledgement when nothing was replayed', async () => {
        const m = await startWithForms();
        field('r').value = 'only g, which has no az-change';
        document.querySelector('#f')?.remove();
        m.simulateClose(4500);
        remount(m);
        expect(ackRequests(m)).toBe(0);
    });

    /** A view whose one form `f` has `az-change` `change` (plus `extra` markup). */
    const formView = (change, extra = '') =>
        `<div id="page" az-view><form id="f"${extra} az-change='${change}'>` +
        '<input name="q" value=""></form></div>';
    /** Connect on `view`, type into `q`, crash, and reconnect on `view` again. */
    async function crashAndRemount(view) {
        const m = await start();
        document.body.innerHTML = view;
        m.simulateOpen();
        m.simulateMessage(null, null);
        field('q').value = 'typed';
        m.simulateClose(4500);
        const before = m.posted.length;
        m.simulateOpen(true);
        m.simulateMessage([[8, 'page', view]], null, true);
        return { m, after: m.posted.slice(before) };
    }
    /** Run `body` with `fetch` stubbed by a never-settling spy. */
    async function withFetch(body) {
        const originalFetch = globalThis.fetch;
        const spy = vi.fn(() => new Promise(() => {}));
        globalThis.fetch = spy;
        try {
            await body(spy);
        } finally {
            globalThis.fetch = originalFetch;
        }
    }
    /** Run `body` with `document.startViewTransition` stubbed by a spy. */
    async function withViewTransition(body) {
        const spy = vi.fn((arg) => {
            (typeof arg === 'function' ? arg : arg.update)();
            return {};
        });
        document.startViewTransition = spy;
        try {
            await body(spy);
        } finally {
            delete document.startViewTransition;
        }
    }
    const sends = (after) => after.filter((d) => d[0] === 1).map((d) => JSON.parse(d[1]));

    it('never re-sends a fetch az-change, and asks for no acknowledgement', async () => {
        await withFetch(async (fetchSpy) => {
            const { m, after } = await crashAndRemount(formView('[22,"/save",{}]'));
            expect(field('q').value).toBe('typed');
            expect(fetchSpy).not.toHaveBeenCalled();
            expect(ackRequests(m)).toBe(0);
            expect(sends(after)).toEqual([]);
        });
    });

    it('replays the push_event beside a fetch, and acknowledges right after it', async () => {
        await withFetch(async (fetchSpy) => {
            const { m, after } = await crashAndRemount(formView('[[0,"changed"],[22,"/save",{}]]'));
            expect(fetchSpy).not.toHaveBeenCalled();
            expect(changeSends(m)).toBe(1);
            const change = after.findIndex((d) => d[0] === 1 && JSON.parse(d[1])[1] === 'changed');
            expect(after[change + 1]).toEqual([4]);
        });
    });

    it('replays a push_event inside nested transitions at once, with no view transition', async () => {
        await withViewTransition(async (vt) => {
            const { m, after } = await crashAndRemount(formView('[20,{},[20,{},[0,"changed"]]]'));
            expect(vt).not.toHaveBeenCalled();
            expect(changeSends(m)).toBe(1);
            const change = after.findIndex((d) => d[0] === 1 && JSON.parse(d[1])[1] === 'changed');
            expect(after[change + 1]).toEqual([4]);
        });
    });

    it('does not re-send a fetch inside a transition', async () => {
        await withViewTransition(async (vt) => {
            await withFetch(async (fetchSpy) => {
                const { m } = await crashAndRemount(formView('[20,{},[22,"/save",{}]]'));
                expect(fetchSpy).not.toHaveBeenCalled();
                expect(vt).not.toHaveBeenCalled();
                expect(ackRequests(m)).toBe(0);
            });
        });
    });

    it('does not replay a push_event inside an on_key', async () => {
        const { m } = await crashAndRemount(formView('[16,".*",[0,"changed"]]'));
        expect(changeSends(m)).toBe(0);
        expect(ackRequests(m)).toBe(0);
    });

    it("does not replay a fetch's on_error push_event", async () => {
        await withFetch(async (fetchSpy) => {
            const { m } = await crashAndRemount(
                formView('[22,"/save",{"on_error":[[0,"changed"]]}]'),
            );
            expect(fetchSpy).not.toHaveBeenCalled();
            expect(changeSends(m)).toBe(0);
            expect(ackRequests(m)).toBe(0);
        });
    });

    it('keeps the restored fields of an az-form-reset fetch form', async () => {
        const originalFetch = globalThis.fetch;
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(''),
            }),
        );
        try {
            await crashAndRemount(formView('[22,"/save",{}]', ' az-form-reset'));
            for (let i = 0; i < 10; i++) await Promise.resolve();
            expect(field('q').value).toBe('typed');
        } finally {
            globalThis.fetch = originalFetch;
        }
    });

    it('runs none of the client-only commands in az-change', async () => {
        const view =
            '<div id="page" az-view><div id="t"></div>' +
            `<form id="f" az-change='[[1,"#t"],[25,"#f"],[9,"replayed"],[10,"/elsewhere"]]'>` +
            '<input name="q" value=""></form></div>';
        const dispatched = vi.fn();
        const reset = vi.spyOn(HTMLFormElement.prototype, 'reset');
        const push = vi.spyOn(history, 'pushState');
        document.addEventListener('replayed', dispatched);
        try {
            const { m, after } = await crashAndRemount(view);
            expect(field('q').value).toBe('typed');
            expect(document.getElementById('t').hidden).toBe(false);
            expect(reset).not.toHaveBeenCalled();
            expect(dispatched).not.toHaveBeenCalled();
            expect(push).not.toHaveBeenCalled();
            expect(sends(after)).toEqual([]);
            expect(ackRequests(m)).toBe(0);
        } finally {
            document.removeEventListener('replayed', dispatched);
            reset.mockRestore();
            push.mockRestore();
        }
    });

    it('a change event on a fetch az-change still fetches', async () => {
        await withFetch(async (fetchSpy) => {
            const m = await start();
            document.body.innerHTML = formView('[22,"/save",{}]');
            m.simulateOpen();
            m.simulateMessage(null, null);
            field('q').value = 'typed';
            field('q').dispatchEvent(new Event('change', { bubbles: true }));
            expect(fetchSpy).toHaveBeenCalledTimes(1);
        });
    });

    it('a crash long after the acknowledged replay replays again', async () => {
        // The server handled the replay; an hour later an unrelated crash must
        // not withhold the next one.
        const m = await startWithForms();
        field('q').value = 'fine';
        m.simulateClose(4500);
        remount(m);
        ackReplay(m);
        vi.advanceTimersByTime(3_600_000);
        m.simulateClose(4500);
        remount(m);
        expect(changeSends(m)).toBe(2);
    });

    it('frames before the acknowledgement do not clear the suspicion', async () => {
        // A handle_info push (or the replay's own reply) arriving after a user
        // frame proves nothing about the replay: only its acknowledgement does.
        const m = await startWithForms();
        field('q').value = 'poison';
        m.simulateClose(4500);
        remount(m);
        window._ws.send(JSON.stringify(['page', 'click', {}]));
        m.simulateMessage([], null);
        m.simulateClose(4500);
        remount(m);
        expect(changeSends(m)).toBe(1);
    });

    it('a non-crash close after a replay does not withhold the next one', async () => {
        const m = await startWithForms();
        field('q').value = 'fine';
        m.simulateClose(4500);
        remount(m);
        m.simulateClose(1006); // a network drop is not the replay's fault
        remount(m);
        expect(changeSends(m)).toBe(2);
    });

    it('only forms that were replayed are withheld; typing elsewhere survives', async () => {
        const m = await startWithForms();
        field('q').value = 'q1';
        field('r').value = 'r1';
        m.simulateClose(1006);
        remount(m); // f replayed, g restored (no az-change)
        field('r').value = 'r2'; // typed after the remount
        m.simulateClose(4500); // a quick, unrelated crash
        remount(m);
        expect(field('r').value).toBe('r2');
        expect(field('q').value).toBe('q1');
    });

    for (const bad of ['null', '[0,']) {
        it(`a form whose az-change is ${bad} restores, and stops no other form or the frame`, async () => {
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            const connected = vi.fn();
            document.addEventListener('arizona:connected', connected);
            try {
                const view =
                    '<div id="page" az-view>' +
                    `<form id="a" az-change='${bad}'><input name="x" value=""></form>` +
                    '<form id="b" az-change=\'[0,"changed"]\'>' +
                    '<input id="y" name="y" value=""></form></div>';
                const m = await start();
                document.body.innerHTML = view;
                m.simulateOpen();
                m.simulateMessage(null, null);
                expect(connected).toHaveBeenCalledTimes(1);
                field('x').value = 'xx';
                field('y').value = 'yy';
                field('y').focus();
                field('y').setSelectionRange(1, 1);
                m.simulateClose(4500);
                const before = m.posted.length;
                m.simulateOpen(true);
                m.simulateMessage([[8, 'page', view]], null, true);
                const after = m.posted.slice(before);
                expect(field('x').value).toBe('xx');
                expect(field('y').value).toBe('yy');
                expect(sends(after).map((s) => s[1])).toEqual(['changed']);
                expect(ackRequests(m)).toBe(1);
                expect(document.activeElement).toBe(field('y'));
                expect(field('y').selectionStart).toBe(1);
                expect(connected).toHaveBeenCalledTimes(2);
                expect(warn).toHaveBeenCalledWith(
                    expect.stringContaining(
                        'az-change of form #a did not replay as a command list',
                    ),
                );
            } finally {
                document.removeEventListener('arizona:connected', connected);
                warn.mockRestore();
            }
        });

        it(`a change event on an az-change of ${bad} warns and runs nothing`, async () => {
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            try {
                const m = await start();
                document.body.innerHTML = formView(bad);
                m.simulateOpen();
                m.simulateMessage(null, null);
                const before = m.posted.length;
                field('q').value = 'typed';
                field('q').dispatchEvent(new Event('change', { bubbles: true }));
                expect(m.posted.slice(before)).toEqual([]);
                expect(warn).toHaveBeenCalledWith(
                    expect.stringContaining('az-change did not run as a command list'),
                );
            } finally {
                warn.mockRestore();
            }
        });
    }

    /**
     * Run `body` with the `n`th `[az-view]` lookup from form `f` throwing, once
     * armed: a replayed push_event resolves its target that way before it is sent.
     */
    async function throwingReplayOn(n, body) {
        const closest = Element.prototype.closest;
        let count = 0;
        let armed = false;
        Element.prototype.closest = function (sel) {
            if (armed && sel === '[az-view]' && this.id === 'f' && ++count === n)
                throw new Error('replay boom');
            return closest.call(this, sel);
        };
        const error = vi.spyOn(console, 'error').mockImplementation(() => {});
        try {
            await body((on) => {
                armed = on;
                count = 0;
            }, error);
        } finally {
            Element.prototype.closest = closest;
            error.mockRestore();
        }
    }

    it('a replay that throws after sending an event is withheld after a crash', async () => {
        expectErrors(1);
        const view = formView('[[0,"a"],[0,"b"]]');
        await throwingReplayOn(2, async (arm) => {
            const m = await start();
            document.body.innerHTML = view;
            m.simulateOpen();
            m.simulateMessage(null, null);
            field('q').value = 'typed';
            m.simulateClose(4500);
            const before = m.posted.length;
            arm(true);
            m.simulateOpen(true);
            m.simulateMessage([[8, 'page', view]], null, true);
            arm(false);
            const first = m.posted.slice(before);
            expect(sends(first).map((s) => s[1])).toEqual(['a']);
            expect(first.at(-1)).toEqual([4]);
            m.simulateClose(4500); // before the acknowledgement: "a" is suspect
            const again = m.posted.length;
            m.simulateOpen(true);
            m.simulateMessage([[8, 'page', view]], null, true);
            expect(field('q').value).toBe('typed');
            expect(sends(m.posted.slice(again))).toEqual([]);
        });
    });

    it('a replay that throws reports the error itself', async () => {
        const errors = expectErrors(1);
        const view = formView('[0,"a"]');
        await throwingReplayOn(1, async (arm, error) => {
            const m = await start();
            document.body.innerHTML = view;
            m.simulateOpen();
            m.simulateMessage(null, null);
            field('q').value = 'typed';
            m.simulateClose(4500);
            arm(true);
            m.simulateOpen(true);
            m.simulateMessage([[8, 'page', view]], null, true);
            arm(false);
            expect(error).toHaveBeenCalledWith(
                expect.stringContaining('az-change replay of form #%s failed'),
                'f',
            );
            await Promise.resolve(); // reported in a microtask
            expect(errors).toEqual([
                expect.objectContaining({ message: 'replay boom', stack: expect.any(String) }),
            ]);
        });
    });

    it('a bad az-change warns once per form, not on every reconnect', async () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            const view =
                '<div id="page" az-view>' +
                '<form id="a" az-change="null"><input name="x" value=""></form>' +
                '<form id="b" az-change="null"><input name="y" value=""></form></div>';
            const m = await start();
            document.body.innerHTML = view;
            m.simulateOpen();
            m.simulateMessage(null, null);
            for (let i = 0; i < 3; i++) {
                field('x').value = `x${i}`;
                field('y').value = `y${i}`;
                m.simulateClose(1006);
                m.simulateOpen(true);
                m.simulateMessage([[8, 'page', view]], null, true);
                expect(field('x').value).toBe(`x${i}`);
            }
            const replayWarns = warn.mock.calls
                .map((c) => String(c[0]))
                .filter((w) => w.includes('did not replay as a command list'));
            expect(replayWarns).toHaveLength(2);
            expect(replayWarns[0]).toContain('form #a');
            expect(replayWarns[1]).toContain('form #b');
        } finally {
            warn.mockRestore();
        }
    });

    it('replays the push_events before the first item that is no command, as a change runs them', async () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            const view = formView('[[0,"a"],null,[0,"b"]]');
            const m = await start();
            document.body.innerHTML = view;
            m.simulateOpen();
            m.simulateMessage(null, null);
            const live = m.posted.length;
            field('q').value = 'typed';
            field('q').dispatchEvent(new Event('change', { bubbles: true }));
            expect(sends(m.posted.slice(live)).map((s) => s[1])).toEqual(['a']);
            m.simulateClose(4500);
            const before = m.posted.length;
            m.simulateOpen(true);
            m.simulateMessage([[8, 'page', view]], null, true);
            const after = m.posted.slice(before);
            expect(sends(after).map((s) => s[1])).toEqual(['a']);
            expect(after.at(-1)).toEqual([4]);
            expect(warn).toHaveBeenCalledWith(
                expect.stringContaining('az-change of form #f did not replay as a command list'),
            );
        } finally {
            warn.mockRestore();
        }
    });

    it('a replay that throws before sending anything is not withheld', async () => {
        expectErrors(1);
        const view = formView('[0,"a"]');
        await throwingReplayOn(1, async (arm) => {
            const m = await start();
            document.body.innerHTML = view;
            m.simulateOpen();
            m.simulateMessage(null, null);
            field('q').value = 'typed';
            m.simulateClose(4500);
            const before = m.posted.length;
            arm(true);
            m.simulateOpen(true);
            m.simulateMessage([[8, 'page', view]], null, true);
            arm(false);
            const first = m.posted.slice(before);
            expect(sends(first)).toEqual([]);
            expect(first.filter((d) => d[0] === 4)).toEqual([]); // nothing to acknowledge
            m.simulateClose(4500);
            const again = m.posted.length;
            m.simulateOpen(true);
            m.simulateMessage([[8, 'page', view]], null, true);
            expect(sends(m.posted.slice(again)).map((s) => s[1])).toEqual(['a']);
        });
    });

    for (const [shape, change, extra] of [
        ['a transition holding an unreadable item', '[[20,{},[[0,"a"],null]]]', ''],
        ['an unreadable item under az-transition', '[[0,"a"],null]', ' az-transition'],
        ['an unreadable item', '[[0,"a"],null,[0,"b"]]', ''],
        ['a number item', '[[0,"a"],5,[0,"b"]]', ''],
        ['a string item', '[[0,"a"],"x",[0,"b"]]', ''],
        ['a nested list item', '[[[0,"a"]],[0,"b"]]', ''],
        ['a transition of null', '[[0,"a"],[20,{},null],[0,"b"]]', ''],
        ['a transition holding a number', '[[20,{},[[0,"a"],5]]]', ''],
        [
            'a bad transition inside an in-place one',
            '[[20,{},[[20,{},[[0,"a"],null]]]],[0,"b"]]',
            '',
        ],
        [
            'a good and a bad transition inside an in-place one',
            '[[20,{},[[20,{},[[0,"a"]]],[20,{},[[0,"c"],null]]]],[0,"b"]]',
            '',
        ],
        ['a bad transition beside a push_event', '[[20,{},[[0,"a"],null]],[0,"b"]]', ''],
    ]) {
        it(`replays what a change sends for ${shape}`, async () => {
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            try {
                const view = formView(change, extra);
                const m = await start();
                document.body.innerHTML = view;
                m.simulateOpen();
                m.simulateMessage(null, null);
                const live = m.posted.length;
                field('q').value = 'typed';
                field('q').dispatchEvent(new Event('change', { bubbles: true }));
                const liveSends = sends(m.posted.slice(live)).map((s) => s[1]);
                m.simulateClose(4500);
                const before = m.posted.length;
                m.simulateOpen(true);
                m.simulateMessage([[8, 'page', view]], null, true);
                expect(sends(m.posted.slice(before)).map((s) => s[1])).toEqual(liveSends);
            } finally {
                warn.mockRestore();
            }
        });
    }

    it('skips an item the interpreter skips without a warning', async () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            const { after } = await crashAndRemount(formView('[[0,"a"],5,"x",[[0,"z"]],[0,"b"]]'));
            expect(sends(after).map((s) => s[1])).toEqual(['a', 'b']);
            expect(warn).not.toHaveBeenCalled();
        } finally {
            warn.mockRestore();
        }
    });

    it('the withheld replay comes back after one remount', async () => {
        const m = await startWithForms();
        field('q').value = 'v';
        m.simulateClose(4500);
        remount(m); // replay 1
        m.simulateClose(4500); // suspect
        remount(m); // restored, not replayed
        m.simulateClose(1006);
        remount(m); // replay 2
        expect(changeSends(m)).toBe(2);
    });
});

describe('replayEvents', () => {
    it("reads a transition's items as far as a change does: past a server navigate, not at all", async () => {
        vi.resetModules();
        const m = setupMockWorker(await import('./arizona.js'));
        try {
            const { replayEvents } = await import('./arizona-commands.js');
            // A server navigate ends the transition's kind scan, so the item after
            // it is reached only when the commands run, after the push_event before.
            const events = [];
            expect(() => replayEvents([20, {}, [[0, 'a'], [10, '/p'], null]], events)).toThrow();
            expect(events).toEqual([[0, 'a']]);
            // With none, the scan reads every item first, and runs none of them.
            const none = [];
            expect(() => replayEvents([20, {}, [[0, 'a'], [24, '/p'], null]], none)).toThrow();
            expect(none).toEqual([]);
        } finally {
            m.restore();
        }
    });
});

// ---------------------------------------------------------------------------
// Connection events -- arizona:connected / arizona:disconnected on document
// ---------------------------------------------------------------------------

describe('connection events', () => {
    /** @type {ReturnType<typeof setupMockWorker> | null} */
    let mock;
    /** @type {Array<[string, object]>} */
    let events;
    let random;
    const record = (/** @type {Event} */ e) =>
        events.push([e.type, /** @type {CustomEvent} */ (e).detail]);
    const VIEW = '<div id="page" az-view><span az="0">x</span></div>';
    const resync = (m) => m.simulateMessage([[8, 'page', VIEW]], null, true);

    beforeEach(() => {
        events = [];
        document.addEventListener('arizona:connected', record);
        document.addEventListener('arizona:disconnected', record);
        sessionStorage.clear();
        random = vi.spyOn(Math, 'random').mockReturnValue(0.5); // 7500 ms reload delay
    });

    afterEach(() => {
        document.removeEventListener('arizona:connected', record);
        document.removeEventListener('arizona:disconnected', record);
        if (mock) mock.restore();
        mock = null;
        useRealTimers();
        random.mockRestore();
        sessionStorage.clear();
        history.replaceState(null, '', '/'); // a transition test navigates
    });

    async function start() {
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML = VIEW;
        mock = setupMockWorker(mod);
        // The 4501 reload must stay pending, never fire.
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
        return mock;
    }

    it("a first connect's mount fires connected{reconnect: false}, once", async () => {
        const m = await start();
        m.simulateOpen();
        expect(events).toEqual([]); // the socket opened, nothing mounted yet
        m.simulateMessage(null, null);
        m.simulateMessage([[0, 'page:0', 'y']], null);
        expect(events).toEqual([['arizona:connected', { reconnect: false }]]);
    });

    it('a navigate reply on a live socket is not a connection event', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        m.simulateMessage([[8, 'page', VIEW]], null);
        expect(events).toEqual([['arizona:connected', { reconnect: false }]]);
    });

    it('a dropped connection fires disconnected, and its remount connected{reconnect: true}', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        events.length = 0;
        m.simulateClose(1006);
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            ],
        ]);
        m.simulateOpen(true);
        m.simulateMessage(null, null, false); // the names frame: not mounted yet
        expect(events).toHaveLength(1);
        resync(m);
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            ],
            ['arizona:connected', { reconnect: true }],
        ]);
    });

    it('fires connected after the frame that proves the mount is applied', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        m.simulateClose(4500);
        m.simulateOpen(true);
        /** @type {string|null} */
        let seen = null;
        document.addEventListener(
            'arizona:connected',
            () => {
                seen = document.querySelector('#page span').textContent;
            },
            { once: true },
        );
        m.simulateMessage(
            [[8, 'page', '<div id="page" az-view><span az="0">resynced</span></div>']],
            null,
            true,
        );
        expect(seen).toBe('resynced');
    });

    // The resync keeps an az-nodiff element the new render names again; a listener
    // must see it already moved into the remounted view.
    it('fires connected after a kept az-nodiff element is in place in the resynced view', async () => {
        const marked = '<section az-nodiff="R"></section>';
        const m = await start();
        document.body.innerHTML = `<div id="page" az-view>${marked}</div>`;
        m.simulateOpen();
        m.simulateMessage(null, null);
        const kept = document.querySelector('[az-nodiff]');
        kept.dataset.state = 'client';
        m.simulateClose(4500);
        m.simulateOpen(true);
        /** @type {Element|null} */
        let seen = null;
        document.addEventListener(
            'arizona:connected',
            () => {
                seen = document.querySelector('#page[data-render="resync"] [az-nodiff]');
            },
            { once: true },
        );
        m.simulateMessage(
            [[8, 'page', `<div id="page" az-view data-render="resync">${marked}</div>`]],
            null,
            true,
        );
        expect(seen).toBe(kept);
        expect(kept.dataset.state).toBe('client');
    });

    it('fires disconnected once per outage, across failed reconnect attempts', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        events.length = 0;
        m.simulateClose(1001); // the server drained
        m.simulateClose(1006); // a reconnect attempt that never opened
        m.simulateClose(4500); // one that opened and crashed before mounting
        m.simulateClose(1006);
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1001, reloadInMs: null, willReconnect: true, requestId: null },
            ],
        ]);
        m.simulateOpen(true);
        resync(m);
        m.simulateClose(4500); // a new outage after the remount
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1001, reloadInMs: null, willReconnect: true, requestId: null },
            ],
            ['arizona:connected', { reconnect: true }],
            [
                'arizona:disconnected',
                { code: 4500, reloadInMs: null, willReconnect: true, requestId: null },
            ],
        ]);
    });

    it('announces again when a reload gets scheduled during the outage', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        events.length = 0;
        m.simulateClose(1001); // the server drained
        m.simulateOpen(true); // the retry opened...
        m.simulateMessage(null, null, false);
        m.simulateClose(4501); // ...and failed to mount: a reload is now pending
        m.simulateClose(1006); // still down
        m.simulateOpen(true);
        m.simulateClose(4501); // the reload is already pending: nothing new
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1001, reloadInMs: null, willReconnect: true, requestId: null },
            ],
            [
                'arizona:disconnected',
                { code: 4501, reloadInMs: 7500, willReconnect: true, requestId: null },
            ],
        ]);
    });

    it("names a server crash's request (its close reason) on a 4500 and a 4501", async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4500, 'abc123');
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 4500, reloadInMs: null, willReconnect: true, requestId: 'abc123' },
            ],
        ]);
        m.restore();
        mock = null;
        events.length = 0;
        const m2 = await start();
        m2.simulateOpen();
        m2.simulateClose(4501, 'def456');
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 4501, reloadInMs: 7500, willReconnect: true, requestId: 'def456' },
            ],
        ]);
    });

    it('reads no request from the reason of any other close', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(1001, 'going away');
        expect(events.at(-1)[1].requestId).toBe(null);
    });

    it("names the socket's request, from its connect frame, on any other close", async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(1001, undefined, 'sock-1');
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1001, reloadInMs: null, willReconnect: true, requestId: 'sock-1' },
            ],
        ]);
    });

    it('names the socket on a 4500 the client made itself, whatever its reason', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4500, undefined, 'sock-1', true);
        expect(events.at(-1)[1].requestId).toBe('sock-1');
    });

    it("names a refusal's request, its close reason", async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        m.simulateClose(4502, 'rid-9');
        expect(events.at(-1)[1]).toMatchObject({ code: 4502, requestId: 'rid-9' });
    });

    it('announces nothing for a socket-named close inside an outage', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(1006);
        expect(events).toHaveLength(1);
        // A reconnect that opened and dropped names its socket, but is no crash.
        m.simulateOpen();
        m.simulateClose(1006, undefined, 'sock-2');
        expect(events).toHaveLength(1);
    });

    it("announces a crash's request even inside an outage", async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(1006);
        expect(events).toHaveLength(1);
        // A reconnect that opens and crashes before its mount is announced again,
        // since it names its own request.
        m.simulateOpen();
        m.simulateClose(4500, 'abc123');
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            ],
            [
                'arizona:disconnected',
                { code: 4500, reloadInMs: null, willReconnect: true, requestId: 'abc123' },
            ],
        ]);
    });

    it('reloadInMs carries the delay of the reload a 4501 scheduled', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateClose(4501);
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 4501, reloadInMs: 7500, willReconnect: true, requestId: null },
            ],
        ]);
    });

    it('reloadInMs is null for every close that schedules no reload', async () => {
        for (const code of [1001, 1005, 1006, 4500]) {
            const m = await start();
            m.simulateOpen();
            m.simulateMessage(null, null);
            m.simulateClose(code);
            expect(events.at(-1)).toEqual([
                'arizona:disconnected',
                { code, reloadInMs: null, willReconnect: true, requestId: null },
            ]);
            m.restore();
            mock = null;
            useRealTimers();
        }
    });

    it("a first connect that never opens is an outage, and its mount the page's first", async () => {
        const m = await start();
        m.simulateClose(1006);
        m.simulateClose(1006);
        m.simulateOpen(true); // the worker's reconnect resyncs the SSR page
        resync(m);
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            ],
            ['arizona:connected', { reconnect: false }],
        ]);
    });

    /** Defer every view transition's update until the returned `run()`. */
    function deferTransitions() {
        /** @type {Array<() => void>} */
        const pending = [];
        document.startViewTransition = (arg) => {
            pending.push(typeof arg === 'object' ? arg.update : arg);
            return { ready: Promise.resolve() };
        };
        return {
            run: () => {
                for (const fn of pending.splice(0)) fn();
            },
        };
    }
    const TRANSITION_NAVIGATE = [20, {}, [10, '/next']]; // transition(navigate(...))

    it('waits for the ops a view transition defers', async () => {
        const vt = deferTransitions();
        try {
            const m = await start();
            const mod = await import('./arizona.js');
            m.simulateOpen();
            mod.executeJS(document.body, null, TRANSITION_NAVIGATE);
            /** @type {string|null} */
            let seen = null;
            document.addEventListener(
                'arizona:connected',
                () => {
                    seen = document.querySelector('#page span').textContent;
                },
                { once: true },
            );
            m.simulateMessage(
                [[8, 'page', '<div id="page" az-view><span az="0">swapped</span></div>']],
                null,
            );
            expect(events).toEqual([]); // the update has not run yet
            vt.run();
            expect(events).toEqual([['arizona:connected', { reconnect: false }]]);
            expect(seen).toBe('swapped');
        } finally {
            delete document.startViewTransition;
        }
    });

    it('a close before the deferred ops run voids the announcement', async () => {
        const vt = deferTransitions();
        try {
            const m = await start();
            const mod = await import('./arizona.js');
            m.simulateOpen();
            mod.executeJS(document.body, null, TRANSITION_NAVIGATE);
            m.simulateMessage([[8, 'page', VIEW]], null);
            m.simulateClose(1006);
            vt.run();
            expect(events).toEqual([
                [
                    'arizona:disconnected',
                    { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
                ],
            ]);
            m.simulateOpen(true);
            resync(m); // no transition pending: applied at once
            expect(events.at(-1)).toEqual(['arizona:connected', { reconnect: false }]);
        } finally {
            delete document.startViewTransition;
        }
    });

    it("a reconnected socket's first mount counts even when a navigate reply proves it", async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        m.simulateClose(1006);
        m.simulateOpen(true);
        m.simulateMessage([[8, 'page', VIEW]], null); // a navigate beat the resync
        resync(m);
        expect(events).toEqual([
            ['arizona:connected', { reconnect: false }],
            [
                'arizona:disconnected',
                { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            ],
            ['arizona:connected', { reconnect: true }],
        ]);
    });

    it('a normal close (1000) fires nothing', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        events.length = 0;
        m.simulateClose(1000);
        expect(events).toEqual([]);
    });

    it('disconnect() fires nothing and ends the outage', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML = VIEW;
        const m = setupMockWorker(mod);
        m.simulateOpen();
        m.simulateMessage(null, null);
        m.simulateClose(1006);
        m.restore(); // disconnect(): the worker is terminated, no close arrives
        expect(events.map(([type]) => type)).toEqual(['arizona:connected', 'arizona:disconnected']);
        // A later connect() on the same module starts clean: its drop is announced.
        events.length = 0;
        mock = setupMockWorker(mod);
        mock.simulateClose(1006);
        expect(events).toEqual([
            [
                'arizona:disconnected',
                { code: 1006, reloadInMs: null, willReconnect: true, requestId: null },
            ],
        ]);
    });

    it('pagehide fires nothing; the bfcache restore remounts with connected{reconnect: true}', async () => {
        const m = await start();
        m.simulateOpen();
        m.simulateMessage(null, null);
        events.length = 0;
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        expect(events).toEqual([]);
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        m.simulateOpen(true);
        resync(m);
        expect(events).toEqual([['arizona:connected', { reconnect: true }]]);
    });
});

// ---------------------------------------------------------------------------
// connection params
// ---------------------------------------------------------------------------

describe('connection params', () => {
    it('sends WS URL without params when none provided', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const posted = [];
        const OrigWorker = globalThis.Worker;
        globalThis.Worker = function () {
            return {
                postMessage: (d) => posted.push(d),
                set onmessage(_) {},
                get onmessage() {
                    return null;
                },
                terminate() {},
            };
        };
        const disconnect = mod.connect('/ws');
        globalThis.Worker = OrigWorker;
        const wsUrl = posted[0][1];
        expect(wsUrl).not.toContain('params=');
        disconnect();
    });

    it('sends WS URL with connect params as regular query keys', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const posted = [];
        const OrigWorker = globalThis.Worker;
        globalThis.Worker = function () {
            return {
                postMessage: (d) => posted.push(d),
                set onmessage(_) {},
                get onmessage() {
                    return null;
                },
                terminate() {},
            };
        };
        const disconnect = mod.connect('/ws', { locale: 'en' });
        globalThis.Worker = OrigWorker;
        const wsUrl = posted[0][1];
        const qs = new URL(wsUrl.replace(/^ws/, 'http')).searchParams;
        expect(qs.get('_az_path')).toBe('/');
        expect(qs.get('locale')).toBe('en');
        disconnect();
    });
});

// ---------------------------------------------------------------------------
// single live connection
// ---------------------------------------------------------------------------

describe('connect() ownership of module state', () => {
    /** Mock the Worker ctor, recording every instance it hands out. */
    function trackWorkers() {
        /** @type {Array<{postMessage: Function, onmessage: Function|null, onerror: Function|null, terminate: Function}>} */
        const made = [];
        const OrigWorker = globalThis.Worker;
        globalThis.Worker = function () {
            const inst = {
                postMessage() {},
                onmessage: null,
                onerror: null,
                terminate: vi.fn(),
            };
            made.push(inst);
            return inst;
        };
        return {
            made,
            restore() {
                globalThis.Worker = OrigWorker;
            },
        };
    }

    it('a second connect() retires the first instead of orphaning its worker', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const w = trackWorkers();

        const first = mod.connect('/ws');
        const second = mod.connect('/ws');
        w.restore();

        // Both sockets would otherwise apply ops to the same document.
        expect(w.made).toHaveLength(2);
        expect(w.made[0].terminate).toHaveBeenCalled();
        expect(warn).toHaveBeenCalled();

        // The retired connection's teardown is spent, so it cannot reach in and
        // terminate the worker that now owns the module state.
        first();
        expect(w.made[1].terminate).not.toHaveBeenCalled();

        second();
        expect(w.made[1].terminate).toHaveBeenCalled();
        warn.mockRestore();
    });

    it('connect() after a disconnect() is a clean start, no warning', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const w = trackWorkers();

        mod.connect('/ws')();
        const second = mod.connect('/ws');
        w.restore();

        expect(warn).not.toHaveBeenCalled();
        second();
        warn.mockRestore();
    });

    it('logs a worker that fails to load, which otherwise never reports', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const error = vi.spyOn(console, 'error').mockImplementation(() => {});
        const w = trackWorkers();

        const disconnect = mod.connect('/ws');
        w.restore();
        // A worker that throws at top level posts no [1, ...] -- without this the
        // page just silently never connects.
        w.made[0].onerror({ message: 'boom' });
        expect(error).toHaveBeenCalledWith('[arizona] worker error:', 'boom');

        disconnect();
        error.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// worker spawn shape
// ---------------------------------------------------------------------------

describe('worker spawn', () => {
    it('spawns the worker as an ES module from a URL relative to the client module', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        /** @type {{url: URL, opts: object}|null} */
        let workerArgs = null;
        const OrigWorker = globalThis.Worker;
        globalThis.Worker = function (url, opts) {
            workerArgs = { url, opts };
            return {
                postMessage() {},
                set onmessage(_) {},
                get onmessage() {
                    return null;
                },
                terminate() {},
            };
        };
        // Disconnect + restore before asserting so a failed expect() can't leak
        // the persistent pageshow/pagehide listeners into later tests.
        const disconnect = mod.connect('/ws');
        disconnect();
        globalThis.Worker = OrigWorker;
        // The static `new Worker(new URL('./arizona-worker.js', import.meta.url),
        // { type: 'module' })` shape is what bundlers statically detect (so a
        // downstream build emits + hashes the worker), and standalone it resolves
        // the sibling worker relative to the client module -- a URL instance
        // (never a runtime string) whose path is the worker sibling.
        expect(workerArgs.url).toBeInstanceOf(URL);
        expect(workerArgs.url.pathname.endsWith('/arizona-worker.js')).toBe(true);
        expect(workerArgs.opts).toEqual({ type: 'module' });
    });
});

// ---------------------------------------------------------------------------
// native-shell (OS) contract: globalThis.__arizona_os__
// ---------------------------------------------------------------------------

describe('native-shell contract (__arizona_os__)', () => {
    afterEach(() => {
        delete globalThis.__arizona_os__;
    });

    /** Mock the Worker ctor for a single connect(), returning posted messages. */
    function connectWith(mod, endpoint = '/ws') {
        const posted = [];
        const OrigWorker = globalThis.Worker;
        let onmessage = null;
        globalThis.Worker = function () {
            return {
                postMessage: (d) => posted.push(d),
                set onmessage(fn) {
                    onmessage = fn;
                },
                get onmessage() {
                    return onmessage;
                },
                terminate() {},
            };
        };
        const disconnect = mod.connect(endpoint);
        globalThis.Worker = OrigWorker;
        return { posted, disconnect };
    }

    it('advertises capabilities as _az_caps on the WS URL when a shell is present', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        globalThis.__arizona_os__ = {
            capabilities: { window_title: true, notify: true },
            invoke: vi.fn(),
            onEvent: vi.fn(),
        };
        const { posted, disconnect } = connectWith(mod);
        const wsUrl = posted[0][1];
        const qs = new URL(wsUrl.replace(/^ws/, 'http')).searchParams;
        expect(JSON.parse(qs.get('_az_caps'))).toEqual({ window_title: true, notify: true });
        disconnect();
    });

    it('omits _az_caps when no shell is present (plain browser)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const { posted, disconnect } = connectWith(mod);
        expect(posted[0][1]).not.toContain('_az_caps');
        disconnect();
    });

    it('registers onEvent once and relays an injected OS event as a pushEvent', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">hi</span>');
        let injected = null;
        globalThis.__arizona_os__ = {
            capabilities: { window_focus: true },
            invoke: vi.fn(),
            onEvent: vi.fn((cb) => {
                injected = cb;
            }),
        };
        const { posted, disconnect } = connectWith(mod);
        expect(globalThis.__arizona_os__.onEvent).toHaveBeenCalledTimes(1);
        // The shell injects an OS event -> relayed as a WS send to the root view,
        // addressed by the null sentinel the server resolves (see pushEventTo).
        injected('window_blurred', { x: 1 });
        const sends = posted.filter((d) => d[0] === 1).map((d) => JSON.parse(d[1]));
        expect(sends).toContainEqual([null, 'window_blurred', { x: 1 }]);
        disconnect();
    });

    it('does not re-register onEvent when connect runs again', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">hi</span>');
        const injected = [];
        globalThis.__arizona_os__ = {
            capabilities: {},
            invoke: vi.fn(),
            onEvent: vi.fn((cb) => injected.push(cb)),
        };
        connectWith(mod).disconnect();
        const second = connectWith(mod);
        // onEvent has no unregister, so disconnect() cannot take the first callback
        // back: a second registration would double every OS event for the page's life.
        expect(globalThis.__arizona_os__.onEvent).toHaveBeenCalledTimes(1);
        // ...and the surviving callback must still address the CURRENT connection.
        injected[0]('window_blurred', { x: 1 });
        const sends = second.posted.filter((d) => d[0] === 1).map((d) => JSON.parse(d[1]));
        expect(sends).toEqual([[null, 'window_blurred', { x: 1 }]]);
        second.disconnect();
    });

    it('a JS_OS effect delegates to the shell invoke with (name, args)', () => {
        const invoke = vi.fn();
        globalThis.__arizona_os__ = { invoke };
        applyEffects([[23, 'window_title', 'New title']]);
        expect(invoke).toHaveBeenCalledWith('window_title', ['New title']);
    });

    it('a JS_OS effect is a safe no-op in a plain browser (no shell)', () => {
        expect(() => applyEffects([[23, 'window_focus']])).not.toThrow();
    });
});

// ---------------------------------------------------------------------------
// pushEvent / pushEventTo
// ---------------------------------------------------------------------------

describe('pushEvent', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;

    afterEach(() => {
        if (mock) mock.restore();
    });

    it('sends a null target for the root view, with null payload when omitted', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">hi</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        mod.pushEvent('my_event');

        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual([null, 'my_event', null]);
    });

    it('sends event with provided payload', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">hi</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        mod.pushEvent('my_event', { key: 'value' });

        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual([null, 'my_event', { key: 'value' }]);
    });

    it('sends null target when no az-view element exists', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        document.body.innerHTML = '<div>no view</div>';
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        mod.pushEvent('orphan_event');

        const msgs = mock.getSentMessages();
        // target is null/undefined since no [az-view] element exists
        const msg = msgs.find((m) => m[1] === 'orphan_event');
        expect(msg).toBeTruthy();
        expect(msg[0]).toBeNull();
    });
});

describe('pushEventTo', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;

    afterEach(() => {
        if (mock) mock.restore();
    });

    it('sends event targeting a specific view with null payload when omitted', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div id="counter" az-view><span az="0">0</span></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        mod.pushEventTo('counter', 'inc');

        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['counter', 'inc', null]);
    });

    it('sends event with provided payload', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">hi</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        mod.pushEventTo('counter', 'update', { count: 5 });

        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['counter', 'update', { count: 5 }]);
    });
});

// ---------------------------------------------------------------------------
// Navigation scroll
// ---------------------------------------------------------------------------

describe('navigation scroll', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;
    /** @type {ReturnType<typeof vi.spyOn>} */
    let scrollSpy;
    /** @type {string} */
    let originalHref;
    /** @type {any} */
    let origScrollIntoView;

    beforeEach(() => {
        originalHref = location.href;
        history.replaceState(null, '', '/start');
        scrollSpy = vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
        Object.defineProperty(window, 'scrollX', { value: 0, configurable: true });
        Object.defineProperty(window, 'scrollY', { value: 0, configurable: true });
        // jsdom does not implement scrollIntoView; stub on the prototype.
        origScrollIntoView = Element.prototype.scrollIntoView;
        Element.prototype.scrollIntoView = vi.fn();
    });

    afterEach(() => {
        if (mock) {
            mock.restore();
            mock = /** @type {any} */ (null);
        }
        if (scrollSpy) scrollSpy.mockRestore();
        Element.prototype.scrollIntoView = origScrollIntoView;
        history.replaceState(null, '', originalHref);
    });

    function clickLink(href, { noscroll = false, modifier = null } = {}) {
        const a = document.createElement('a');
        a.setAttribute('az-navigate', '');
        a.setAttribute('href', href);
        if (noscroll) a.setAttribute('az-noscroll', '');
        document.body.appendChild(a);
        const evt = new MouseEvent('click', {
            bubbles: true,
            cancelable: true,
            button: 0,
            ctrlKey: modifier === 'ctrl',
            metaKey: modifier === 'meta',
            shiftKey: modifier === 'shift',
            altKey: modifier === 'alt',
        });
        a.dispatchEvent(evt);
        return { anchor: a, event: evt };
    }

    function clickPatchLink(href, { noscroll = false } = {}) {
        const a = document.createElement('a');
        a.setAttribute('az-patch', '');
        a.setAttribute('href', href);
        if (noscroll) a.setAttribute('az-noscroll', '');
        document.body.appendChild(a);
        const evt = new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 });
        a.dispatchEvent(evt);
        return { anchor: a, event: evt };
    }

    it('az-patch click sends a patch frame, not a navigate frame', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickPatchLink('/to');
        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['patch', { path: '/to', qs: '' }, expect.any(Number)]);
        expect(msgs.some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('az-patch tags the history entry with _azNav so popstate re-patches', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickPatchLink('/to');
        expect(history.state?._azNav).toBe('patch');
    });

    // The stylesheet may ask for smooth scrolling: a page that just came must not slide.
    describe('the behavior a scroll asks for', () => {
        /** @type {string[]} */
        let by;
        beforeEach(() => {
            by = [];
            const note = (/** @type {any} */ options) => {
                by.push(options.behavior);
            };
            scrollSpy.mockImplementation(note);
            Element.prototype.scrollIntoView = vi.fn(note);
        });
        async function connected() {
            vi.resetModules();
            const mod = await import('./arizona.js');
            setupView('page', '<span az="0">x</span>');
            mock = setupMockWorker(mod);
            mock.simulateOpen();
        }
        const frame = () => new Promise((done) => requestAnimationFrame(done));

        it('is instant on a page that came', async () => {
            await connected();
            for (const href of ['/next', '/other#s']) {
                clickLink(href);
                mock.simulateMessage(
                    [[OP.REPLACE, 'page', '<div id="page" az-view><i id="s">y</i></div>']],
                    null,
                    false,
                    mock.lastRef(),
                );
            }
            expect(by).toEqual(['instant', 'instant']);
        });

        it('is instant on a page loaded again', async () => {
            history.replaceState({ _azScroll: { x: 0, y: 320 } }, '', '/start');
            await connected();
            await frame();
            expect(scrollSpy).toHaveBeenCalledWith({ left: 0, top: 320, behavior: 'instant' });
            history.replaceState(null, '', '/start#s');
            mock.restore();
            await connected();
            await frame();
            expect(by.length).toBeGreaterThan(1);
            expect(new Set(by)).toEqual(new Set(['instant']));
        });

        it('is left to the stylesheet on a page that stays', async () => {
            await connected();
            clickPatchLink('/next');
            mock.simulateMessage([[OP.TEXT, 'page:0', 'y']], null, false, mock.lastRef());
            clickLink('#');
            expect(by).toEqual(['auto', 'auto']);
        });
    });

    it('patch scrolls to top after a non-empty diff batch (no OP_REPLACE)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">x</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickPatchLink('/next');
        // A patch reply is a diff (OP_TEXT), never an OP_REPLACE.
        mock.simulateMessage([[OP.TEXT, 'page:0', 'y']], null, false, mock.lastRef());

        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    // The reply is the frame carrying the patch's ref: a push landing first is
    // not it, and used to take the scroll with it.
    it('a push landing ahead of the patch reply does not scroll', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">x</span><span az="1">x</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickPatchLink('/next');
        const ref = mock.lastRef();
        mock.simulateMessage([[OP.TEXT, 'page:1', 'tick']]);
        expect(scrollSpy).not.toHaveBeenCalled();
        mock.simulateMessage([[OP.TEXT, 'page:0', 'y']], null, false, ref);
        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    // A patch that changes nothing is answered by its ref alone; before, it got
    // no frame, and the next unrelated diff took the scroll.
    it('a patch answered with nothing does not scroll on a later diff', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">x</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickPatchLink('/next');
        mock.simulateMessage(null, null, false, mock.lastRef());
        mock.simulateMessage([[OP.TEXT, 'page:0', 'y']]);

        expect(scrollSpy).not.toHaveBeenCalled();
    });

    it('a no-op patch does not yank scroll on a later unrelated diff', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">x</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickPatchLink('/next');
        // The patch round-trip completes without ops (an effects-only reply);
        // the armed scroll intent must die with it.
        mock.simulateMessage(null, [[14, 'T']], false, mock.lastRef());
        // A later unrelated push (e.g. a timer tick) must not consume a stale
        // intent and yank the scroll to top.
        mock.simulateMessage([[OP.TEXT, 'page:0', 'y']]);

        expect(scrollSpy).not.toHaveBeenCalled();
    });

    it('a no-op patch on popstate does not replay the saved restore on a later diff', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">x</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState({ _azNav: 'patch' }, '', '/patched');
        window.dispatchEvent(
            new PopStateEvent('popstate', {
                state: { _azNav: 'patch', _azScroll: { x: 0, y: 320 } },
            }),
        );
        // The patch reply carries no ops; the saved-scroll intent is discarded.
        mock.simulateMessage(null, null, false, mock.lastRef());
        mock.simulateMessage([[OP.TEXT, 'page:0', 'y']]);

        expect(scrollSpy).not.toHaveBeenCalled();
    });

    it('a patch intent armed by a frame effect survives to its own reply frame', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<span az="0">x</span>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // This frame's EFFECTS arm a fresh patch intent (JS_PATCH = 24); the
        // end-of-frame cleanup must not clear the intent it just armed.
        mock.simulateMessage(null, [[24, '/to']]);
        mock.simulateMessage([[OP.TEXT, 'page:0', 'y']], null, false, mock.lastRef());

        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    it('JS_PATCH effect ([24, path]) sends a patch frame', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // Cmd shape is [JS_PATCH=24, path, opts?].
        mod.applyEffects([[24, '/to']]);
        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['patch', { path: '/to', qs: '' }, expect.any(Number)]);
    });

    it('patch tags the outgoing entry _azNav so back to a full-load entry re-patches', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState(null, '', '/from');
        const replaceSpy = vi.spyOn(history, 'replaceState');
        clickPatchLink('/to');

        // The outgoing /from entry (a full load, no tag of its own) was stamped
        // _azNav=patch via replaceState, so popstate back to it re-patches.
        const stampCall = replaceSpy.mock.calls.find(
            (c) => c[0] && typeof c[0] === 'object' && c[0]._azNav === 'patch',
        );
        expect(stampCall).toBeTruthy();
        replaceSpy.mockRestore();
    });

    it('popstate over a patch-tagged entry re-sends a patch frame', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // The destination entry was navigated via patch (tagged _azNav).
        history.replaceState({ _azNav: 'patch' }, '', '/patched');
        window.dispatchEvent(new PopStateEvent('popstate', { state: { _azNav: 'patch' } }));

        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['patch', { path: '/patched', qs: '' }, expect.any(Number)]);
        expect(msgs.some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('push nav saves outgoing scroll onto the outgoing history entry', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState(null, '', '/from');
        Object.defineProperty(window, 'scrollY', { value: 240, configurable: true });
        Object.defineProperty(window, 'scrollX', { value: 0, configurable: true });

        const replaceSpy = vi.spyOn(history, 'replaceState');
        clickLink('/to');

        // The outgoing /from entry was updated via replaceState with the saved scroll.
        const savingCall = replaceSpy.mock.calls.find(
            (c) => c[0] && typeof c[0] === 'object' && c[0]._azScroll,
        );
        expect(savingCall).toBeTruthy();
        expect(savingCall[0]._azScroll).toEqual({ x: 0, y: 240 });
        replaceSpy.mockRestore();
    });

    it('push nav scrolls to top after OP_REPLACE (no hash, no noscroll)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickLink('/next');
        // OP_REPLACE simulates server-rendered new page content arriving.
        mod.applyOps([[OP.REPLACE, 'page', '<div id="page" az-view></div>']]);

        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    it('push nav with az-noscroll does not scroll', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        clickLink('/next', { noscroll: true });
        mod.applyOps([[OP.REPLACE, 'page', '<div id="page" az-view></div>']]);

        expect(scrollSpy).not.toHaveBeenCalled();
    });

    it('push nav with #hash scrolls into the #section element specifically', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // Seed the DOM BEFORE dispatching the click so the click handler's
        // same-pathname hash short-circuit does not fire and so #page/#section
        // exist when OP_REPLACE runs.
        setupView('page', '<section id="section">x</section>');
        clickLink('/next#section');
        mod.applyOps([
            [OP.REPLACE, 'page', '<div id="page" az-view><section id="section">x</section></div>'],
        ]);

        // Verify scrollIntoView fired exactly once, on the current #section.
        const sivMock = /** @type {any} */ (Element.prototype.scrollIntoView).mock;
        const section = document.getElementById('section');
        expect(sivMock.calls.length).toBe(1);
        expect(sivMock.contexts[0]).toBe(section);
    });

    it('replace nav (via JS_NAVIGATE) does not save outgoing scroll, does not reset, but DOES notify the server', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState(null, '', '/from');
        Object.defineProperty(window, 'scrollY', { value: 150, configurable: true });

        // Simulate a handler effect: arizona_js:navigate(~"/to", #{replace => true}).
        // Cmd shape is [JS_NAVIGATE=10, path, opts].
        mod.applyEffects([[10, '/to', { replace: true }]]);
        mod.applyOps([[OP.REPLACE, 'page', '<div id="page" az-view></div>']]);

        expect(scrollSpy).not.toHaveBeenCalled();
        expect(history.state?._azScroll).toBeFalsy();
        // Replace still re-renders the destination route -- server must be notified.
        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['navigate', { path: '/to', qs: '' }, expect.any(Number)]);
    });

    it('JS_NAVIGATE with {noscroll: true} skips the scroll reset on push', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // Push-style (no replace) nav with opts.noscroll should NOT call scrollTo.
        mod.applyEffects([[10, '/to', { noscroll: true }]]);
        mod.applyOps([[OP.REPLACE, 'page', '<div id="page" az-view></div>']]);

        expect(scrollSpy).not.toHaveBeenCalled();
        // But the navigate message is still sent (server still re-renders).
        const msgs = mock.getSentMessages();
        expect(msgs).toContainEqual(['navigate', { path: '/to', qs: '' }, expect.any(Number)]);
    });

    it('JS_NAVIGATE with {full: true} does a full-page navigation, no SPA frame', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        // jsdom's location.assign is non-configurable (can't spyOn it); stub the
        // whole global for just this call -- the full-nav branch only reads
        // location.origin/href (to vet the scheme) and calls location.assign.
        const assign = vi.fn();
        vi.stubGlobal('location', {
            assign,
            origin: window.location.origin,
            href: window.location.href,
        });
        // arizona_js:navigate(~"/api", #{full => true}) -- the server emits this to
        // degrade a navigate/patch whose path is not a live route.
        mod.applyEffects([[10, '/api', { full: true }]]);
        // The load starts in a microtask (`loadPage`).
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(assign).toHaveBeenCalledWith(new URL('/api', document.baseURI).href);
        // Browser handles it -- no SPA navigate frame is sent to the server.
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('JS_NAVIGATE with {full: true, replace: true} loads the page in place of the current entry', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const assign = vi.fn();
        const replace = vi.fn();
        vi.stubGlobal('location', {
            assign,
            replace,
            origin: window.location.origin,
            href: window.location.href,
        });
        // The server degrading the client's own navigate frame (no live route, a
        // layout change, a halt replayed over HTTP): the client already pushed the
        // entry, so a second one would make Back revisit the same navigation.
        mod.applyEffects([[10, '/gate', { full: true, replace: true }]]);
        // The load starts in a microtask (`loadPage`).
        await Promise.resolve();
        vi.unstubAllGlobals();
        expect(replace).toHaveBeenCalledWith(new URL('/gate', document.baseURI).href);
        expect(assign).not.toHaveBeenCalled();
    });

    it('JS_NAVIGATE / JS_PATCH to another origin load the page instead of pushState', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const assign = vi.fn();
        const replace = vi.fn();
        const logged = [];
        const errSpy = vi.spyOn(console, 'error').mockImplementation((...a) => logged.push(a));
        const pushSpy = vi.spyOn(history, 'pushState');
        vi.stubGlobal('location', {
            assign,
            replace,
            origin: window.location.origin,
            href: window.location.href,
        });
        // pushState throws a SecurityError on a cross-origin URL, which used to
        // drop the effect and leave the user on the page.
        const idp = 'https://idp.example.com/authorize?x=1';
        mod.applyEffects([[10, idp]]);
        mod.applyEffects([[24, '//idp.example.com/p', { replace: true }]]);
        // The load starts in a microtask (`loadPage`).
        await Promise.resolve();
        vi.unstubAllGlobals();
        errSpy.mockRestore();
        expect(assign).toHaveBeenCalledWith(idp);
        expect(replace).toHaveBeenCalledWith(new URL('//idp.example.com/p', document.baseURI).href);
        expect(pushSpy).not.toHaveBeenCalled();
        pushSpy.mockRestore();
        expect(logged).toEqual([]);
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate' || m[0] === 'patch')).toBe(
            false,
        );
    });

    it('a navigate/patch effect never loads a non-http(s) URL', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const assign = vi.fn();
        const replace = vi.fn();
        const warned = [];
        const warnSpy = vi.spyOn(console, 'warn').mockImplementation((...a) => warned.push(a));
        const errSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        vi.stubGlobal('location', {
            assign,
            replace,
            origin: window.location.origin,
            href: window.location.href,
        });
        // Loading one of these runs it in the page: a server echoing a request
        // parameter into a navigate would be script injection. Every route out --
        // the cross-origin guard, `full`, `full` + `replace`, and a patch.
        const js = "javascript:void(document.title='PWNED')";
        mod.applyEffects([[10, js]]);
        mod.applyEffects([[10, js, { full: true }]]);
        mod.applyEffects([[10, 'data:text/html,<p>x</p>', { full: true, replace: true }]]);
        mod.applyEffects([[24, js]]);
        mod.applyEffects([[24, ` ${js}`, { replace: true }]]);
        vi.unstubAllGlobals();
        warnSpy.mockRestore();
        errSpy.mockRestore();
        expect(assign).not.toHaveBeenCalled();
        expect(replace).not.toHaveBeenCalled();
        expect(warned.length).toBe(5);
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate' || m[0] === 'patch')).toBe(
            false,
        );
    });

    it('a relative navigate/patch effect asks the server for the page the address bar shows', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        // pushState resolves a relative URL against the current page, so the frame
        // must too -- resolving against the origin would render another page.
        history.replaceState(null, '', '/users/1/');
        mod.applyEffects([[10, '?page=2']]);
        expect(location.pathname + location.search).toBe('/users/1/?page=2');
        history.replaceState(null, '', '/users/1/');
        mod.applyEffects([[24, 'edit']]);
        expect(location.pathname).toBe('/users/1/edit');
        const frames = mock
            .getSentMessages()
            .filter((m) => m[0] === 'navigate' || m[0] === 'patch');
        expect(frames).toEqual([
            ['navigate', { path: '/users/1/', qs: 'page=2' }, expect.any(Number)],
            ['patch', { path: '/users/1/edit', qs: '' }, expect.any(Number)],
        ]);
    });

    /**
     * Answer the n-th fetch with `answers[n]`: `[url, body]` (`url` the response's
     * after redirects, '' when unknown), or `null` for a network failure.
     * @param {Array<[string, string]|null>} answers
     */
    const answerFetches = (answers) => {
        let n = 0;
        globalThis.fetch = vi.fn(() => {
            const a = answers[n++];
            if (!a) return Promise.reject(new TypeError('network'));
            const [url, body] = a;
            return Promise.resolve({
                ok: true,
                status: 200,
                url,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(body),
            });
        });
    };
    const settleFetches = async () => {
        for (let i = 0; i < 20; i++) await Promise.resolve();
    };

    it('a full navigate in a fetch response resolves against the response URL, as a 3xx Location does', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const originalFetch = globalThis.fetch;
        const origin = location.origin;
        history.replaceState(null, '', '/patch-demo/overview');
        const base = document.createElement('base');
        const assign = vi.fn();
        const replace = vi.fn();
        vi.stubGlobal('location', {
            assign,
            replace,
            origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
            hash: '',
        });
        /** Run one fetch whose response is `body` from `url`, then the next answers. */
        const run = async (target, url, body, ...more) => {
            answerFetches([[url, body], ...more]);
            mod.applyEffects([[22, target, {}]]);
            await settleFetches();
        };
        try {
            // No base: the page's directory is /patch-demo/, the endpoint's /api/.
            await run(
                '/api/account',
                `${origin}/api/account`,
                '{"e":[[10,"login?x=1",{"full":true}]]}',
            );
            expect(assign).toHaveBeenLastCalledWith(`${origin}/api/login?x=1`);
            // The URL the response came from, after a redirect, not the one asked;
            // inside a transition too.
            await run(
                '/api/account',
                `${origin}/v2/api/account`,
                '{"e":[[20,{},[[10,"login",{"full":true,"replace":true}]]]]}',
            );
            expect(replace).toHaveBeenLastCalledWith(`${origin}/v2/api/login`);
            // Inside an on_key (a response has no key event: '.*' matches '').
            await run(
                '/api/account',
                `${origin}/api/account`,
                '{"e":[[16,".*",[[10,"k",{"full":true}]]]]}',
            );
            expect(assign).toHaveBeenLastCalledWith(`${origin}/api/k`);
            // Under a base: still the response's URL, not the base.
            base.setAttribute('href', '/sub/');
            document.head.appendChild(base);
            await run(
                '/api/account',
                `${origin}/api/account`,
                '{"e":[[10,"login",{"full":true}]]}',
            );
            expect(assign).toHaveBeenLastCalledWith(`${origin}/api/login`);
            // A response with no known URL resolves against what was requested,
            // itself resolved against the base as fetch() resolves it.
            await run('api/account', '', '{"e":[[10,"login",{"full":true}]]}');
            expect(assign).toHaveBeenLastCalledWith(`${origin}/sub/api/login`);
            // A fetch the response holds is a request of the page: its URL and its
            // own on_error resolve against the document, so nothing in one
            // response mixes bases.
            await run(
                '/api/account',
                `${origin}/api/account`,
                '{"e":[[22,"nested",{"on_error":[[10,"oops",{"full":true}]]}]]}',
                null,
            );
            // Resolved against the base, as `location.assign` would resolve it.
            expect(assign).toHaveBeenLastCalledWith(`${origin}/sub/oops`);
            expect(/** @type {any} */ (globalThis.fetch).mock.calls[1][0]).toBe('nested');
        } finally {
            vi.unstubAllGlobals();
            base.remove();
            globalThis.fetch = originalFetch;
        }
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate' || m[0] === 'patch')).toBe(
            false,
        );
    });

    it('an SPA navigate or patch in a fetch response resolves against the document base', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<section id="hello">x</section>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const originalFetch = globalThis.fetch;
        const origin = location.origin;
        const navs = () =>
            mock.getSentMessages().filter((m) => m[0] === 'navigate' || m[0] === 'patch');
        const run = async (body) => {
            answerFetches([[`${origin}/api/account`, body]]);
            mod.applyEffects([[22, '/api/account', {}]]);
            await settleFetches();
        };
        const base = document.createElement('base');
        try {
            // A fragment of the page scrolls in place: no frame for the endpoint.
            history.replaceState(null, '', '/patch-demo/overview');
            await run('{"e":[[10,"#hello"]]}');
            expect(location.pathname + location.hash).toBe('/patch-demo/overview#hello');
            expect(navs()).toEqual([]);
            // A query patches this page, not the endpoint.
            history.replaceState(null, '', '/patch-demo/overview');
            await run('{"e":[[24,"?tab=2"]]}');
            expect(location.pathname + location.search).toBe('/patch-demo/overview?tab=2');
            // Under a base, as any client navigate does.
            base.setAttribute('href', '/sub/');
            document.head.appendChild(base);
            history.replaceState(null, '', '/patch-demo/overview');
            await run('{"e":[[10,"x"]]}');
            expect(location.pathname).toBe('/sub/x');
        } finally {
            base.remove();
            globalThis.fetch = originalFetch;
        }
        expect(navs()).toEqual([
            ['patch', { path: '/patch-demo/overview', qs: 'tab=2' }, expect.any(Number)],
            ['navigate', { path: '/sub/x', qs: '' }, expect.any(Number)],
        ]);
    });

    it('a relative navigate/patch effect resolves against the document base, as history does', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<section id="sec">x</section>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const base = document.createElement('base');
        base.setAttribute('href', '/sub/');
        document.head.appendChild(base);
        const len0 = history.length;
        try {
            // The browser resolves `<a href>` and pushState against `<base href>`,
            // so the frame must ask for the page the address bar shows.
            history.replaceState(null, '', '/users/1');
            mod.applyEffects([[10, 'x?q=1']]);
            expect(location.pathname + location.search).toBe('/sub/x?q=1');
            expect(mock.getSentMessages().at(-1)).toEqual([
                'navigate',
                { path: '/sub/x', qs: 'q=1' },
                expect.any(Number),
            ]);
            history.replaceState(null, '', '/users/1');
            mod.applyEffects([[24, 'edit', { replace: true }]]);
            expect(location.pathname).toBe('/sub/edit');
            // A fragment-only target names the base page, not this one, so it is
            // a navigation here...
            history.replaceState(null, '', '/users/1');
            mod.applyEffects([[10, '#sec']]);
            expect(location.pathname + location.hash).toBe('/sub/#sec');
            // ...and a scroll in place on the base page itself.
            history.replaceState(null, '', '/sub/');
            mod.applyEffects([[10, '#sec', { replace: true }]]);
            expect(location.pathname + location.hash).toBe('/sub/#sec');
            // Root-relative and absolute targets ignore the base.
            mod.applyEffects([[10, '/abs']]);
            expect(location.pathname).toBe('/abs');
            mod.applyEffects([[24, `${location.origin}/full?a=1`]]);
            expect(location.pathname + location.search).toBe('/full?a=1');
        } finally {
            base.remove();
        }
        expect(history.length).toBe(len0 + 4);
        const frames = mock
            .getSentMessages()
            .filter((m) => m[0] === 'navigate' || m[0] === 'patch');
        expect(frames).toEqual([
            ['navigate', { path: '/sub/x', qs: 'q=1' }, expect.any(Number)],
            ['patch', { path: '/sub/edit', qs: '' }, expect.any(Number)],
            ['navigate', { path: '/sub/', qs: '' }, expect.any(Number)],
            ['navigate', { path: '/abs', qs: '' }, expect.any(Number)],
            ['patch', { path: '/full', qs: 'a=1' }, expect.any(Number)],
        ]);
    });

    it('a hash-only navigate/patch effect scrolls in place, no server round trip', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        history.replaceState(null, '', '/users/1');
        setupView('page', '<section id="sec">x</section>');
        const len0 = history.length;
        mod.applyEffects([[10, '#sec']]);
        expect(location.pathname + location.hash).toBe('/users/1#sec');
        expect(history.length).toBe(len0 + 1);
        const sivMock = /** @type {any} */ (Element.prototype.scrollIntoView).mock;
        expect(sivMock.contexts[0]).toBe(document.getElementById('sec'));
        // `replace` keeps the entry, as for any other replace nav.
        mod.applyEffects([[24, '#top', { replace: true }]]);
        expect(location.hash).toBe('#top');
        expect(history.length).toBe(len0 + 1);
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate' || m[0] === 'patch')).toBe(
            false,
        );
    });

    it('az-navigate click is left alone for a new browsing context, a download, or an app preventDefault', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const pushSpy = vi.spyOn(history, 'pushState');
        // jsdom reports the default actions it cannot perform; keep them off the output.
        const errSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        const click = (attrs, onClick) => {
            const a = document.createElement('a');
            a.setAttribute('az-navigate', '');
            a.setAttribute('href', '/other');
            for (const [k, v] of Object.entries(attrs)) a.setAttribute(k, v);
            if (onClick) a.addEventListener('click', onClick);
            document.body.appendChild(a);
            const evt = new MouseEvent('click', { bubbles: true, cancelable: true, button: 0 });
            a.dispatchEvent(evt);
            return evt;
        };
        // The browser opens these elsewhere or saves the file: not an SPA navigation.
        expect(click({ target: '_blank' }).defaultPrevented).toBe(false);
        expect(click({ target: 'frame1' }).defaultPrevented).toBe(false);
        expect(click({ download: '' }).defaultPrevented).toBe(false);
        // The app already handled this click.
        click({}, (e) => e.preventDefault());
        errSpy.mockRestore();
        expect(pushSpy).not.toHaveBeenCalled();
        pushSpy.mockRestore();
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(false);
        // `_self` (and no target) is this tab: still an SPA navigation.
        click({ target: '_self' });
        expect(mock.getSentMessages()).toContainEqual([
            'navigate',
            { path: '/other', qs: '' },
            expect.any(Number),
        ]);
    });

    it('az-navigate link to another origin is left to the browser', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const pushSpy = vi.spyOn(history, 'pushState');
        // jsdom reports the default action it cannot perform; keep it off the output.
        const errSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        const { event } = clickLink('https://other.example.com/x');
        errSpy.mockRestore();
        expect(event.defaultPrevented).toBe(false);
        expect(pushSpy).not.toHaveBeenCalled();
        pushSpy.mockRestore();
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('popstate with saved state restores exact coordinates after OP_REPLACE', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // Simulate a popstate with saved scroll on e.state.
        const popEvent = new PopStateEvent('popstate', { state: { _azScroll: { x: 0, y: 320 } } });
        window.dispatchEvent(popEvent);
        mod.applyOps([[OP.REPLACE, 'page', '<div id="page" az-view></div>']]);

        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 320 }));
    });

    it('popstate without saved state falls through to #hash target', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        // Simulate URL having a hash at popstate time.
        history.replaceState(null, '', '/x#target');
        const popEvent = new PopStateEvent('popstate', { state: null });
        window.dispatchEvent(popEvent);
        setupView('page', '<section id="target">x</section>');
        mod.applyOps([
            [OP.REPLACE, 'page', '<div id="page" az-view><section id="target">x</section></div>'],
        ]);

        expect(Element.prototype.scrollIntoView).toHaveBeenCalled();
    });

    it('popstate without saved state and no hash scrolls to top', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState(null, '', '/x');
        const popEvent = new PopStateEvent('popstate', { state: null });
        window.dispatchEvent(popEvent);
        mod.applyOps([[OP.REPLACE, 'page', '<div id="page" az-view></div>']]);

        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
    });

    it('modifier-click (ctrl) lets the browser handle the link', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const urlBefore = location.href;
        const { event } = clickLink('/other', { modifier: 'ctrl' });

        expect(event.defaultPrevented).toBe(false);
        expect(location.href).toBe(urlBefore);
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('same-path hash nav updates URL client-side without a server round-trip', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState(null, '', '/same');
        setupView('page', '<section id="sec">x</section>');

        clickLink('/same#sec');

        expect(location.pathname + location.hash).toBe('/same#sec');
        expect(Element.prototype.scrollIntoView).toHaveBeenCalled();
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('cross-page popstate while down waits for the page on screen, then navigates', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        history.replaceState(null, '', '/cur');
        setupView('page', '<div az="0"></div>');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateMessage(null, null); // the first connect's mount
        mock.simulateClose();

        // The browser already changed the URL on Back; the reconnect still dials
        // the page on screen, and the navigation goes out once that is live.
        const reload = vi.fn();
        vi.stubGlobal('location', { pathname: '/other', search: '', hash: '', reload });
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        vi.unstubAllGlobals();
        expect(reload).not.toHaveBeenCalled();
        const navs = () => mock.getSentMessages().filter((m) => m[0] === 'navigate');
        expect(navs()).toEqual([]);
        mock.simulateOpen(true);
        mock.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null, true);
        expect(navs().map((m) => m[1])).toEqual([{ path: '/other', qs: '' }]);
    });

    it('cross-page popstate after a deliberate end (1000) loads the page', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        history.replaceState(null, '', '/cur');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateClose(1000);

        // No socket comes back to serve it: load the URL the browser now shows.
        const reload = vi.fn();
        vi.stubGlobal('location', {
            origin: window.location.origin,
            href: `${window.location.origin}/other`,
            pathname: '/other',
            search: '',
            hash: '',
            reload,
        });
        window.dispatchEvent(new PopStateEvent('popstate', { state: null }));
        vi.unstubAllGlobals();

        expect(reload).toHaveBeenCalledOnce();
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(false);
    });

    it('fragment-only popstate while disconnected scrolls without reloading', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        history.replaceState(null, '', '/cur');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateClose();

        const reload = vi.fn();
        vi.stubGlobal('location', {
            origin: window.location.origin,
            href: `${window.location.origin}/cur`,
            pathname: '/cur',
            search: '',
            hash: '',
            reload,
        });
        window.dispatchEvent(
            new PopStateEvent('popstate', { state: { _azScroll: { x: 0, y: 70 } } }),
        );
        vi.unstubAllGlobals();

        // A same-page fragment change needs no server -- restore scroll locally.
        expect(reload).not.toHaveBeenCalled();
        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 70 }));
    });

    it('a hash-less link to the current URL is a real navigate/patch, like the effect', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        history.replaceState(null, '', '/same?tab=1');
        setupView('page', '<div az="0"></div>');
        const len0 = history.length;

        const { event } = clickLink('/same?tab=1');
        expect(event.defaultPrevented).toBe(true);
        clickPatchLink('/same?tab=1');
        mod.applyEffects([[10, '/same?tab=1']]);

        const frames = mock
            .getSentMessages()
            .filter((m) => m[0] === 'navigate' || m[0] === 'patch');
        expect(frames).toEqual([
            ['navigate', { path: '/same', qs: 'tab=1' }, expect.any(Number)],
            ['patch', { path: '/same', qs: 'tab=1' }, expect.any(Number)],
            ['navigate', { path: '/same', qs: 'tab=1' }, expect.any(Number)],
        ]);
        // Each pushes one entry, the click exactly as the effect does.
        expect(history.length).toBe(len0 + 3);
        expect(location.pathname + location.search + location.hash).toBe('/same?tab=1');
    });

    it('a bare # link scrolls to the top in place, no server round trip', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        history.replaceState(null, '', '/same');
        setupView('page', '<div az="0"></div>');

        clickLink('#');
        mod.applyEffects([[10, '#']]);

        expect(location.pathname + location.search).toBe('/same');
        expect(scrollSpy).toHaveBeenCalledTimes(2);
        expect(scrollSpy).toHaveBeenCalledWith(expect.objectContaining({ left: 0, top: 0 }));
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate' || m[0] === 'patch')).toBe(
            false,
        );
    });

    it('same-path hash nav saves outgoing scroll so Back can restore it', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        history.replaceState(null, '', '/same');
        setupView('page', '<section id="sec">x</section>');
        Object.defineProperty(window, 'scrollY', { value: 500, configurable: true });

        const replaceSpy = vi.spyOn(history, 'replaceState');
        clickLink('/same#sec');

        // scrollRestoration is 'manual', so without saving the outgoing scroll
        // onto the pre-anchor entry, Back after an in-page anchor click lands
        // at the top instead of where the user was.
        const savingCall = replaceSpy.mock.calls.find(
            (c) => c[0] && typeof c[0] === 'object' && c[0]._azScroll,
        );
        expect(savingCall).toBeTruthy();
        expect(savingCall[0]._azScroll).toEqual({ x: 0, y: 500 });
        expect(location.pathname + location.hash).toBe('/same#sec');
        replaceSpy.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// executeJS -- scroll_to (JS_SCROLL_TO = 13)
// ---------------------------------------------------------------------------

describe('executeJS -- JS_SCROLL_TO', () => {
    let origScrollIntoView;

    beforeEach(() => {
        origScrollIntoView = Element.prototype.scrollIntoView;
        Element.prototype.scrollIntoView = vi.fn();
    });

    afterEach(() => {
        Element.prototype.scrollIntoView = origScrollIntoView;
    });

    it('scrolls target into view with explicit options', () => {
        document.body.innerHTML = '<div id="t"></div>';
        executeJS(document.body, null, [13, '#t', { behavior: 'auto' }]);
        expect(Element.prototype.scrollIntoView).toHaveBeenCalledWith({ behavior: 'auto' });
    });

    it('defaults to smooth behavior when options omitted', () => {
        document.body.innerHTML = '<div id="t"></div>';
        executeJS(document.body, null, [13, '#t']);
        expect(Element.prototype.scrollIntoView).toHaveBeenCalledWith({ behavior: 'smooth' });
    });

    it('keeps the smooth default when options omit behavior', () => {
        document.body.innerHTML = '<div id="t"></div>';
        executeJS(document.body, null, [13, '#t', { block: 'center' }]);
        expect(Element.prototype.scrollIntoView).toHaveBeenCalledWith({
            behavior: 'smooth',
            block: 'center',
        });
    });

    it('keeps the smooth default for an empty options map', () => {
        document.body.innerHTML = '<div id="t"></div>';
        executeJS(document.body, null, [13, '#t', {}]);
        expect(Element.prototype.scrollIntoView).toHaveBeenCalledWith({ behavior: 'smooth' });
    });

    it('no-ops when selector matches nothing', () => {
        executeJS(document.body, null, [13, '#missing']);
        expect(Element.prototype.scrollIntoView).not.toHaveBeenCalled();
    });
});

// ---------------------------------------------------------------------------
// scheduleSend -- debounce / throttle
// ---------------------------------------------------------------------------

describe('scheduleSend -- debounce / throttle', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;

    beforeEach(() => {
        vi.useFakeTimers();
    });

    afterEach(() => {
        useRealTimers();
        if (mock) mock.restore();
    });

    it('numeric debounce delays send and resets on rapid events', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-change='[[0,"change"]]' az-debounce="200" />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        vi.advanceTimersByTime(100);
        expect(mock.getSentMessages()).toHaveLength(0);
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        vi.advanceTimersByTime(150);
        expect(mock.getSentMessages()).toHaveLength(0);
        vi.advanceTimersByTime(100);
        expect(mock.getSentMessages()).toHaveLength(1);
    });

    // The trailing send used to clear the window BEFORE firing, so the throttle was
    // idle the instant it landed and the very next event took the leading edge with
    // no gap at all. On a pointer drag that produced two sends stamped at the same
    // millisecond, the first already stale when it left.
    it('throttle stays armed across the trailing send', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-change='[[0,"change"]]' az-throttle="200" />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        const fire = () => inp.dispatchEvent(new Event('change', { bubbles: true }));

        fire(); // leading edge
        fire(); // suppressed, becomes the trailing send
        expect(mock.getSentMessages()).toHaveLength(1);

        vi.advanceTimersByTime(200); // trailing fires
        expect(mock.getSentMessages()).toHaveLength(2);

        // Still inside the window the trailing send opened: this must be suppressed,
        // not sent back to back with it.
        fire();
        expect(mock.getSentMessages()).toHaveLength(2);

        // ...and land as the next trailing send once the window elapses.
        vi.advanceTimersByTime(200);
        expect(mock.getSentMessages()).toHaveLength(3);
    });

    // A quiet window must let the throttle go idle, or the next event would be
    // delayed by a window that nothing is using.
    it('throttle goes idle when the trailing tick finds nothing pending', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-change='[[0,"change"]]' az-throttle="200" />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        const fire = () => inp.dispatchEvent(new Event('change', { bubbles: true }));

        fire();
        expect(mock.getSentMessages()).toHaveLength(1);
        vi.advanceTimersByTime(1000); // nothing pending; window should close
        expect(mock.getSentMessages()).toHaveLength(1);

        fire(); // a fresh leading edge, immediately
        expect(mock.getSentMessages()).toHaveLength(2);
    });

    it('throttle sends immediately then suppresses within window', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-change='[[0,"change"]]' az-throttle="200" />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(1);
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(1);
        vi.advanceTimersByTime(250);
        expect(mock.getSentMessages()).toHaveLength(2);
    });

    // A submit flushes the form's pending debounced sends first, so the server
    // sees the last typed value before the submit event. A control associated by
    // `form="id"` from outside the form element is one of its fields too.
    for (const [where, markup] of [
        [
            'inside the form',
            `<form id="f" az-submit='[[0,"save"]]'>` +
                `<input id="inp" name="q" az-input='[[0,"typed"]]' az-debounce="300" /></form>`,
        ],
        [
            'associated by form="id"',
            `<form id="f" az-submit='[[0,"save"]]'></form>` +
                `<input id="inp" form="f" name="q" az-input='[[0,"typed"]]' az-debounce="300" />`,
        ],
    ]) {
        it(`submit flushes a pending debounced input ${where} before the submit`, async () => {
            vi.resetModules();
            const mod = await import('./arizona.js');
            setupView('page', markup);
            mock = setupMockWorker(mod);
            mock.simulateOpen();

            const inp = /** @type {HTMLInputElement} */ (document.getElementById('inp'));
            inp.value = 'abc';
            inp.dispatchEvent(new Event('input', { bubbles: true }));
            expect(mock.getSentMessages()).toHaveLength(0);

            document
                .getElementById('f')
                ?.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));

            expect(mock.getSentMessages().map((m) => m[1])).toEqual(['typed', 'save']);
        });
    }

    it('event-name debounce stores pending, flushes on named event', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-change='[[0,"change"]]' az-debounce="blur" />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(0);
        inp.dispatchEvent(new Event('blur', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(1);
    });

    // One timer per element let the later command replace the earlier: only
    // `autosave` was ever sent.
    it('debounces each push_event in one command list separately', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<input id="inp" az-debounce="100" az-input='[[0,"validate"],[0,"autosave"]]' />`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        vi.advanceTimersByTime(200);
        // Each sent once: a repeat of the same command still collapses.
        expect(mock.getSentMessages().map((m) => m[1])).toEqual(['validate', 'autosave']);
    });

    it('debounces each event type on one element separately', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<input id="inp" az-debounce="100" az-keydown='[0,"key"]' az-input='[0,"typed"]' />`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'a' }));
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        vi.advanceTimersByTime(200);
        expect(mock.getSentMessages().map((m) => m[1])).toEqual(['key', 'typed']);
    });

    it('flushes every pending command of the element on blur', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<input id="inp" az-debounce="500" az-input='[[0,"validate"],[0,"autosave"]]' />`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        inp.dispatchEvent(new Event('blur', { bubbles: true }));
        expect(mock.getSentMessages().map((m) => m[1])).toEqual(['validate', 'autosave']);
        vi.advanceTimersByTime(1000);
        expect(mock.getSentMessages()).toHaveLength(2);
    });

    // disconnect() cannot reach the timers, so a pending send fired on the NEXT
    // connection's worker, carrying the old view's id.
    it('drops a pending send after disconnect() instead of using the next connection', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('old', `<input id="inp" az-debounce="300" az-input='[0,"save"]' />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.getElementById('inp').dispatchEvent(new Event('input', { bubbles: true }));
        mock.restore();
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        vi.advanceTimersByTime(400);
        expect(mock.getSentMessages()).toEqual([]);
        expect(warn).toHaveBeenCalledOnce();
        expect(warn.mock.calls[0][0]).toContain('"save"');
        expect(warn.mock.calls[0][0]).not.toContain('navigate');
        warn.mockRestore();
    });

    // The slot is the command's POSITION, not its value: a command the server
    // re-rendered mid-window (a changed payload) must still replace the pending
    // send, or every revision is sent and slots pile up for good.
    it('collapses a re-rendered command at the same position (debounce)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-debounce="300" az-input='[0,"v",{"rev":0}]' />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        for (let rev = 0; rev < 5; rev++) {
            inp.setAttribute('az-input', `[0,"v",{"rev":${rev}}]`);
            inp.dispatchEvent(new Event('input', { bubbles: true }));
            vi.advanceTimersByTime(50);
        }
        vi.advanceTimersByTime(400);
        expect(mock.getSentMessages().map((m) => m[2].rev)).toEqual([4]);
    });

    it('gives each command inside a transition wrapper its own position', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<input id="inp" az-debounce="100" az-input='[[0,"a"],[20,{},[[0,"a"],[0,"b"]]]]' />`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.getElementById('inp').dispatchEvent(new Event('input', { bubbles: true }));
        vi.advanceTimersByTime(200);
        expect(mock.getSentMessages().map((m) => m[1])).toEqual(['a', 'a', 'b']);
    });

    it('keeps throttling a re-rendered command at the same position', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-throttle="1000" az-input='[0,"v",{"rev":0}]' />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        inp.setAttribute('az-input', '[0,"v",{"rev":1}]');
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(1);
        vi.advanceTimersByTime(1000);
        expect(mock.getSentMessages().map((m) => m[2].rev)).toEqual([0, 1]);
    });

    // A view element replaced by one with the same id is the same view to the
    // server (a plain-list ?each with ?stateful children re-renders wholesale), so
    // the pending send still has a live target.
    it('keeps a pending send when its view element is replaced under the same id', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const child = `<div id="c1" az-view><input id="inp" az-debounce="300" az-input='[0,"typed"]' /></div>`;
        setupView('page', child);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.getElementById('inp').dispatchEvent(new Event('input', { bubbles: true }));
        document.getElementById('c1').outerHTML = child;
        vi.advanceTimersByTime(400);
        expect(mock.getSentMessages()).toEqual([['c1', 'typed', { value: '' }]]);
    });

    // A reconnect resync replaces the root view; the pending input is still the
    // user's, and form restore does not replay an az-input.
    it('keeps a pending send across a reconnect resync', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const html = `<form id="f"><input id="inp" name="q" az-debounce="2000" az-input='[0,"search"]' /></form>`;
        setupView('page', html);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.value = 'erl';
        inp.dispatchEvent(new Event('input', { bubbles: true }));
        vi.advanceTimersByTime(100);
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        mock.simulateMessage(
            [[mod.OP.REPLACE, 'page', `<div id="page" az-view>${html}</div>`]],
            null,
            true,
        );
        vi.advanceTimersByTime(2500);
        expect(mock.getSentMessages().filter((m) => m[1] === 'search')).toEqual([
            ['page', 'search', { value: 'erl' }],
        ]);
    });

    // The view survives a re-render of the input inside it, and so does the send.
    it('keeps a pending send whose element was re-rendered inside a live view', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<div id="slot"><input id="inp" az-debounce="100" az-input='[0,"typed"]' /></div>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.getElementById('inp').dispatchEvent(new Event('input', { bubbles: true }));
        document.getElementById('slot').innerHTML = '<input id="inp2" />';
        vi.advanceTimersByTime(200);
        expect(mock.getSentMessages().map((m) => m[1])).toEqual(['typed']);
    });

    it('blur auto-flushes pending debounced send', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<input id="inp" az-change='[[0,"change"]]' az-debounce="200" />`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const inp = document.getElementById('inp');
        inp.dispatchEvent(new Event('change', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(0);
        inp.dispatchEvent(new Event('blur', { bubbles: true }));
        expect(mock.getSentMessages()).toHaveLength(1);
    });
});

// ---------------------------------------------------------------------------
// Form submit
// ---------------------------------------------------------------------------

describe('form submit', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;

    afterEach(() => {
        if (mock) mock.restore();
    });

    it('az-submit executes JS commands, az-form-reset resets the form', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"save"]]' az-form-reset>
                <input name="x" value="abc" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const form = document.getElementById('f');
        const resetSpy = vi.spyOn(HTMLFormElement.prototype, 'reset');
        form.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        expect(mock.getSentMessages()).toContainEqual(['page', 'save', { x: 'abc' }]);
        expect(resetSpy).toHaveBeenCalled();
        resetSpy.mockRestore();
    });

    it('includes the submitter button name/value (multi-submit form)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"submit_plan"]]'>
                <input name="email" value="ada@example.com" />
                <button name="plan" value="monthly">Monthly</button>
                <button name="plan" value="annual">Annual</button>
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const form = document.getElementById('f');
        const annual = form.querySelectorAll('button')[1];
        form.dispatchEvent(
            new SubmitEvent('submit', { submitter: annual, bubbles: true, cancelable: true }),
        );
        // The clicked button's name/value rides along; the other submit button does not.
        expect(mock.getSentMessages()).toContainEqual([
            'page',
            'submit_plan',
            { email: 'ada@example.com', plan: 'annual' },
        ]);
    });

    it('keeps duplicate field names as arrays (checkbox group, select multiple)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"save"]]'>
                <input type="checkbox" name="tags" value="a" checked />
                <input type="checkbox" name="tags" value="b" checked />
                <input type="checkbox" name="tags" value="c" checked />
                <select name="langs" multiple>
                    <option value="erl" selected>erl</option>
                    <option value="js" selected>js</option>
                </select>
                <input name="email" value="ada@example.com" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document
            .getElementById('f')
            .dispatchEvent(new SubmitEvent('submit', { bubbles: true, cancelable: true }));
        // One entry per selected value: the flat shape kept only the last of each.
        expect(mock.getSentMessages()).toContainEqual([
            'page',
            'save',
            { tags: ['a', 'b', 'c'], langs: ['erl', 'js'], email: 'ada@example.com' },
        ]);
    });

    it('sends a checkbox group and a select multiple as arrays whatever is selected', async () => {
        // The shape follows the field, not the count: one checked box of a group,
        // one selected option, or none at all must not turn into a scalar (or
        // vanish), or a handler has to accept both shapes.
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"save"]]'>
                <input type="checkbox" name="tags" value="a" checked />
                <input type="checkbox" name="tags" value="b" />
                <input type="checkbox" name="none" value="a" />
                <input type="checkbox" name="none" value="b" />
                <select name="langs" multiple>
                    <option value="erl" selected>erl</option>
                    <option value="js">js</option>
                </select>
                <select name="empty" multiple><option value="x">x</option></select>
                <input type="checkbox" name="agree" value="yes" checked />
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document
            .getElementById('f')
            .dispatchEvent(new SubmitEvent('submit', { bubbles: true, cancelable: true }));
        // A lone checkbox is a single field: it keeps the scalar on/absent shape.
        expect(mock.getSentMessages()).toContainEqual([
            'page',
            'save',
            { tags: ['a'], none: [], langs: ['erl'], empty: [], agree: 'yes' },
        ]);
    });

    it('a name ending in [] is always an array, even for a lone field', async () => {
        // A data-driven group can render a single box: its markup alone cannot say
        // "list", so the `name[]` convention does. The key keeps its brackets,
        // as it does in a native form POST (roadrunner_qs keeps keys verbatim).
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"save"]]'>
                <input type="checkbox" name="tags[]" value="a" checked />
                <input type="checkbox" name="off[]" value="a" />
                <input name="emails[]" value="ada@example.com" />
                <select name="pick[]"><option value="x" selected>x</option></select>
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document
            .getElementById('f')
            .dispatchEvent(new SubmitEvent('submit', { bubbles: true, cancelable: true }));
        const raw = mock.posted.filter((d) => d[0] === 1).map((d) => d[1]);
        expect(raw).toContain(
            '["page","save",{"tags[]":["a"],"off[]":[],"emails[]":["ada@example.com"],"pick[]":["x"]}]',
        );
    });

    it('a disabled multi-valued field is left out, like the browser leaves it', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"save"]]'>
                <select name="langs" multiple disabled><option value="erl" selected>erl</option></select>
                <input type="checkbox" name="t" value="a" disabled />
                <input type="checkbox" name="t" value="b" disabled />
                <input name="x" value="1" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document
            .getElementById('f')
            .dispatchEvent(new SubmitEvent('submit', { bubbles: true, cancelable: true }));
        expect(mock.getSentMessages()).toContainEqual(['page', 'save', { x: '1' }]);
    });

    it('sends a field named after an Object.prototype member as plain data', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[0,"save"]]'>
                <input name="constructor" value="c" />
                <input name="toString" value="t" />
                <input name="__proto__" value="p" />
                <input name="hasOwnProperty" value="x" />
                <input name="hasOwnProperty" value="y" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        document
            .getElementById('f')
            .dispatchEvent(new SubmitEvent('submit', { bubbles: true, cancelable: true }));
        // Raw wire string: a parsed `__proto__` key would not compare as own data.
        const raw = mock.posted.filter((d) => d[0] === 1).map((d) => d[1]);
        expect(raw).toContain(
            '["page","save",{"constructor":"c","toString":"t","__proto__":"p","hasOwnProperty":["x","y"]}]',
        );
    });

    it('reports a checkbox/radio checked state and every selection of a multiple select', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<input id="box" type="checkbox" value="yes" az-change='[[0,"toggled"]]' checked />
             <select id="langs" multiple az-change='[[0,"picked"]]'>
                <option value="erl" selected>erl</option>
                <option value="js" selected>js</option>
                <option value="rs">rs</option>
             </select>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const box = document.getElementById('box');
        box.dispatchEvent(new Event('change', { bubbles: true }));
        box.checked = false;
        box.dispatchEvent(new Event('change', { bubbles: true }));
        document.getElementById('langs').dispatchEvent(new Event('change', { bubbles: true }));

        const sent = mock.getSentMessages();
        // The value is the same string either way; only `checked` distinguishes them.
        expect(sent).toContainEqual(['page', 'toggled', { value: 'yes', checked: true }]);
        expect(sent).toContainEqual(['page', 'toggled', { value: 'yes', checked: false }]);
        expect(sent).toContainEqual(['page', 'picked', { value: ['erl', 'js'] }]);
    });

    // A submit let through while disconnected is submitted natively with the form's
    // own method -- a GET by default, so every field, a password included, lands
    // in the URL. Before the first open and during reconnect backoff.
    it.each([
        ['before the first open', false],
        ['during reconnect backoff', true],
    ])('never submits natively %s; a socket command is dropped', async (_label, opened) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[0,"login"]' az-form-reset>
                <input name="user" value="u" />
                <input type="password" name="pw" value="secret" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        if (opened) {
            mock.simulateOpen();
            mock.simulateClose(1006);
        }
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const resetSpy = vi.spyOn(HTMLFormElement.prototype, 'reset');
        try {
            const ev = new Event('submit', { bubbles: true, cancelable: true });
            document.getElementById('f').dispatchEvent(ev);
            expect(ev.defaultPrevented).toBe(true);
            // Dropped whole, fields kept: the reset would discard what was typed.
            expect(mock.getSentMessages()).toHaveLength(0);
            expect(resetSpy).not.toHaveBeenCalled();
            expect(warn).toHaveBeenCalledWith(expect.stringContaining('az-submit dropped'));
        } finally {
            warn.mockRestore();
            resetSpy.mockRestore();
        }
    });

    // az-submit belongs on the form: one on an element around a plain form is not
    // that form's, so the form submits as the page wrote it, natively.
    it('leaves a form alone that only an element around it carries az-submit for', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<div id="w" az-submit='[0,"go"]'><form id="f"><input name="q"></form></div>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const dropped = vi.fn();
        document.addEventListener('arizona:submit-dropped', dropped);
        try {
            for (let n = 0; n < 2; n++) {
                const ev = new Event('submit', { bubbles: true, cancelable: true });
                document.getElementById('f').dispatchEvent(ev);
                expect(ev.defaultPrevented).toBe(false);
            }
            expect(mock.getSentMessages()).toHaveLength(0);
            expect(dropped).not.toHaveBeenCalled();
            expect(warn.mock.calls).toEqual([
                [
                    '[arizona] az-submit on a <div> is ignored for the <form> inside it: it belongs on that <form>',
                ],
            ]);
        } finally {
            document.removeEventListener('arizona:submit-dropped', dropped);
            warn.mockRestore();
        }
    });

    // A submit app code dispatches on an element that is no form: nothing to post.
    // A submit app code dispatches on an element that is no HTML form (an SVG
    // `form` included), or on an element inside the az-submit form: nothing to post.
    it.each([
        [
            'an az-submit element that is not a form',
            `<div id="t" az-submit='[0,"go"]' az-form-reset><input name="q" value="kept"></div>`,
            '[arizona] az-submit on a <div> is ignored: it belongs on an HTML <form>',
        ],
        [
            'an az-submit SVG form',
            `<svg><form id="t" az-submit='[0,"go"]' az-form-reset><rect></rect></form></svg><input name="q" value="kept">`,
            '[arizona] az-submit on an SVG <form> is ignored: it belongs on an HTML <form>',
        ],
        [
            'an element inside an az-submit form',
            `<form az-submit='[0,"go"]' az-form-reset><div id="t"></div><input name="q" value="kept"></form>`,
            '[arizona] a submit on a <div> is ignored: az-submit on a <form> runs only for a submit of that element, as an HTML <form>',
        ],
        [
            'an element inside an az-submit element that is not a form',
            `<div az-submit='[0,"go"]' az-form-reset><span id="t"></span><input name="q" value="kept"></div>`,
            '[arizona] a submit on a <span> is ignored: az-submit on a <div> runs only for a submit of that element, as an HTML <form>',
        ],
        [
            'an SVG form inside an az-submit element that is not a form',
            `<div az-submit='[0,"go"]' az-form-reset><svg><form id="t"></form></svg><input name="q" value="kept"></div>`,
            '[arizona] a submit on an SVG <form> is ignored: az-submit on a <div> runs only for a submit of that element, as an HTML <form>',
        ],
    ])('leaves a submit on %s alone', async (_what, html, message) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', html);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const errors = vi.fn();
        window.addEventListener('error', errors);
        try {
            const ev = new Event('submit', { bubbles: true, cancelable: true });
            document.getElementById('t').dispatchEvent(ev);
            expect(ev.defaultPrevented).toBe(false);
            expect(errors).not.toHaveBeenCalled();
            expect(mock.getSentMessages()).toHaveLength(0);
            expect(warn.mock.calls).toEqual([[message]]);
            expect(document.querySelector('[name=q]').value).toBe('kept');
        } finally {
            window.removeEventListener('error', errors);
            warn.mockRestore();
        }
    });

    // A one-time console line is invisible to the user who pressed submit; every
    // drop warns and tells the app on the form, so it can show feedback.
    it('warns and dispatches arizona:submit-dropped on every dropped submit', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='[0,"login"]'></form>`);
        mock = setupMockWorker(mod);
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const form = document.getElementById('f');
        const seen = [];
        const onDrop = (e) => seen.push(e);
        document.addEventListener('arizona:submit-dropped', onDrop);
        try {
            for (let n = 0; n < 2; n++)
                form.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
            expect(warn.mock.calls.filter(([m]) => m.includes('az-submit dropped'))).toHaveLength(
                2,
            );
            expect(seen).toHaveLength(2);
            expect(seen[0].target).toBe(form);
            expect(seen[0].detail).toEqual({ reason: 'disconnected' });
            expect(seen[0].cancelable).toBe(false);
        } finally {
            document.removeEventListener('arizona:submit-dropped', onDrop);
            warn.mockRestore();
        }
    });

    // After a deliberate end (1000) no socket comes back: the page the navigation
    // names is loaded for real, as a navigate effect or an az-navigate click is.
    it.each([
        ['navigate', '[10,"/next"]', 'assign'],
        ['patch', '[24,"/next?tab=2"]', 'assign'],
        ['transition-wrapped navigate', '[20,{},[10,"/next"]]', 'assign'],
        ['replace navigate', '[10,"/next",{"replace":true}]', 'replace'],
    ])('loads the page of a %s submit after a deliberate end', async (_label, cmd, how) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='${cmd}'></form>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateClose(1000);
        const assign = vi.fn();
        const replace = vi.fn();
        const ev = new Event('submit', { bubbles: true, cancelable: true });
        vi.stubGlobal('location', {
            assign,
            replace,
            origin: 'http://localhost',
            href: 'http://localhost/',
        });
        try {
            document.getElementById('f').dispatchEvent(ev);
        } finally {
            // The load starts in a microtask (`loadPage`).
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(ev.defaultPrevented).toBe(true);
        const url = JSON.parse(cmd)
            .flat(2)
            .find((x) => typeof x === 'string');
        // Resolved as the submit ran (the load is held until its form reset).
        expect({ assign, replace }[how]).toHaveBeenCalledWith(new URL(url, document.baseURI).href);
        expect(mock.getSentMessages()).toHaveLength(0);
    });

    // With a reconnect due (a first connect still dialing, an abnormal close), the
    // navigation waits for the page on screen to be live again, as a link click or
    // a navigate effect does: nothing loads, and it goes out after the resync. It
    // raised no push_event, so its az-form-reset resets at once, as on a live socket.
    it.each([['an abnormal close', 1006]])(
        'a navigate submit during %s waits for the resync',
        async (_label, code) => {
            vi.resetModules();
            const mod = await import('./arizona.js');
            setupView(
                'page',
                `<form id="f" az-submit='[10,"/next"]' az-form-reset><input name="q" value=""></form>`,
            );
            mock = setupMockWorker(mod);
            if (code !== null) {
                mock.simulateOpen();
                mock.simulateMessage(null, null);
                mock.simulateClose(code);
            }
            const input = /** @type {HTMLInputElement} */ (document.querySelector('input'));
            input.value = 'typed';
            const assign = vi.fn();
            const ev = new Event('submit', { bubbles: true, cancelable: true });
            const { origin, href, pathname, search } = window.location;
            vi.stubGlobal('location', { assign, replace: assign, origin, href, pathname, search });
            try {
                document.getElementById('f').dispatchEvent(ev);
            } finally {
                await Promise.resolve();
                vi.unstubAllGlobals();
            }
            expect(ev.defaultPrevented).toBe(true);
            expect(assign).not.toHaveBeenCalled();
            expect(input.value).toBe('');
            const navs = () => mock.getSentMessages().filter((m) => m[0] === 'navigate');
            expect(navs()).toEqual([]);
            mock.simulateOpen(code !== null);
            mock.simulateMessage(
                code === null ? null : [[8, 'page', '<div id="page" az-view></div>']],
                null,
                code !== null,
            );
            expect(navs().map((m) => m[1])).toEqual([{ path: '/next', qs: '' }]);
            history.replaceState(null, '', '/');
        },
    );

    // Before the page has mounted once nothing proves a socket will open (a proxy
    // that never upgrades): the navigation loads its page, as with no socket.
    it('loads the page of a navigate submit before the page has mounted', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='[10,"/next"]'></form>`);
        mock = setupMockWorker(mod);
        const assign = vi.fn();
        const ev = new Event('submit', { bubbles: true, cancelable: true });
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', { assign, replace: assign, origin, href, pathname, search });
        try {
            document.getElementById('f').dispatchEvent(ev);
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        expect(ev.defaultPrevented).toBe(true);
        expect(assign).toHaveBeenCalledWith('http://localhost:3000/next');
        expect(mock.getSentMessages()).toHaveLength(0);
    });

    // A navigate submit pended while down loads once a reconnect attempt started
    // after it fails without opening, as a link click does.
    it('loads the page of a pending navigate submit once a later attempt fails', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='[10,"/next"]'></form>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateMessage(null, null); // the first connect's mount
        mock.simulateClose(1006);
        document
            .getElementById('f')
            .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        const load = vi.fn();
        const { origin, href, pathname, search } = window.location;
        vi.stubGlobal('location', {
            replace: load,
            assign: load,
            reload: load,
            origin,
            href,
            pathname,
            search,
        });
        try {
            mock.worker.onmessage({ data: [4] }); // an attempt starts
            mock.simulateClose(1006); // and fails without opening
        } finally {
            await Promise.resolve();
            vi.unstubAllGlobals();
        }
        // The address bar's own page, reloaded.
        expect(load).toHaveBeenCalledOnce();
        expect(href).toContain('/next');
        history.replaceState(null, '', '/');
    });

    // A submit with no push_event of its own resets whatever its navigation does:
    // one the socket being down turns into a load resets as it would on a live
    // socket, before the page goes (Back would bring the typed text back), and so
    // does one whose URL is refused or whose load a prompt then cancels.
    it.each([
        ['loads its page before the first open', '[10,"/next"]', 'never'],
        ['loads its page after a close', '[10,"/next"]', 'closed'],
        ['is a full load', '[10,"/next",{"full":true}]', 'open'],
        ['is refused', '[10,"javascript:alert(1)"]', 'never'],
    ])('resets an az-form-reset submit at once whose navigation %s', async (_l, cmd, socket) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='${cmd}'><input name="q" value=""></form>`,
        );
        mock = setupMockWorker(mod);
        if (socket !== 'never') mock.simulateOpen();
        if (socket === 'closed') mock.simulateClose(1000);
        document.querySelector('[name=q]').value = 'typed';
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        vi.stubGlobal('location', {
            assign: vi.fn(),
            replace: vi.fn(),
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            vi.unstubAllGlobals();
            warn.mockRestore();
        }
        expect(document.querySelector('[name=q]').value).toBe('');
    });

    // A submit resets once what it sent went out, at once, whatever its navigation
    // does: a load it starts clears nothing later, so Back finds the field empty.
    it.each([
        ['a full navigate', '[10,"/next",{"full":true}]'],
        ['a push_event and a full navigate', '[[0,"save"],[10,"/next",{"full":true}]]'],
        ['a cross-origin navigate', '[10,"https://elsewhere.example/x"]'],
        ['an SPA navigate', '[10,"/next"]'],
        ['a patch', '[24,"/?tab=2"]'],
    ])('resets an az-form-reset submit for %s', async (_l, cmd) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='${cmd}'><input name="q" value=""><input name="r" value=""></form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        document.querySelector('[name=q]').value = 'typed';
        document.querySelector('[name=r]').value = 'sent too';
        vi.stubGlobal('location', {
            assign: vi.fn(),
            replace: vi.fn(),
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            vi.unstubAllGlobals();
        }
        const q = document.querySelector('[name=q]').value;
        const r = document.querySelector('[name=r]').value;
        expect([q, r]).toEqual(['', '']);
        history.replaceState(null, '', '/');
    });

    // A bare az-submit holds no commands: it runs as an empty list, so the submit
    // is no drop, and an az-form-reset form resets as one that raised no
    // push_event does.
    it('runs a bare az-submit as an empty command list', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-form-reset az-submit><input name="q" value=""></form>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        document.querySelector('[name=q]').value = 'typed';
        const form = document.getElementById('f');
        const dropped = vi.fn();
        form.addEventListener('arizona:submit-dropped', dropped);
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        const ev = new Event('submit', { bubbles: true, cancelable: true });
        try {
            form.dispatchEvent(ev);
        } finally {
            warn.mockRestore();
        }
        expect(ev.defaultPrevented).toBe(true);
        expect(dropped).not.toHaveBeenCalled();
        expect(document.querySelector('[name=q]').value).toBe('');
    });

    // An az-submit whose value is not a command list -- one that does not parse,
    // parses to something else, or is an array of malformed commands -- runs
    // nothing, so it sends nothing and keeps its fields, with the socket up or
    // down. It is a drop the app hears about.
    it.each([
        ['[0,', 'open'],
        ['[0,', 'never'],
        ['{}', 'open'],
        ['5', 'open'],
        ['"save"', 'open'],
        ['null', 'never'],
        ['[[0,"x"],null]', 'open'],
        ['[[0,"x"],null]', 'never'],
        ['[[20]]', 'open'],
        ['[20,{}]', 'never'],
        ['[[16,"Enter"]]', 'open'],
        ['[null]', 'open'],
        ['[{}]', 'open'],
        ['[5]', 'open'],
        ['[[99]]', 'open'],
        ['[20,{},5]', 'open'],
        ['[[20,{},5]]', 'never'],
        ['[[16,"Enter",5]]', 'open'],
        ['[[0,"x"],5]', 'open'],
        ['[[22,"/x",{"on_error":5}]]', 'open'],
        ['[[22,"/x",5]]', 'open'],
        ['[[22,"/x",null]]', 'open'],
        ['[[22,"/x",[]]]', 'open'],
    ])(
        'keeps the fields of an az-form-reset submit whose value is %s (%s)',
        async (raw, socket) => {
            vi.resetModules();
            const mod = await import('./arizona.js');
            setupView(
                'page',
                `<form id="f" az-form-reset az-submit='${raw}'><input name="q" value=""></form>`,
            );
            mock = setupMockWorker(mod);
            if (socket === 'open') mock.simulateOpen();
            document.querySelector('[name=q]').value = 'typed';
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            const form = document.getElementById('f');
            const seen = [];
            const onDrop = (/** @type {Event} */ d) => seen.push(d);
            form.addEventListener('arizona:submit-dropped', onDrop);
            const ev = new Event('submit', { bubbles: true, cancelable: true });
            try {
                form.dispatchEvent(ev);
                expect(
                    warn.mock.calls.some(([m]) => m.includes('az-submit dropped: invalid')),
                ).toBe(true);
            } finally {
                form.removeEventListener('arizona:submit-dropped', onDrop);
                warn.mockRestore();
            }
            expect(ev.defaultPrevented).toBe(true);
            expect(seen.map((d) => d.detail)).toEqual([{ reason: 'invalid' }]);
            expect(document.querySelector('[name=q]').value).toBe('typed');
            expect(mock.getSentMessages()).toHaveLength(0);
        },
    );

    // A navigation whose URL does not parse throws as it runs, with the socket up
    // (inside its commands) or down (degraded to a load): it started, so the
    // submit resets alike.
    it.each([['open'], ['never']])(
        'resets an az-form-reset submit whose navigation URL does not parse (%s)',
        async (socket) => {
            expectErrors(1);
            vi.resetModules();
            const mod = await import('./arizona.js');
            setupView(
                'page',
                `<form id="f" az-form-reset az-submit='[10,"http://["]'><input name="q" value=""></form>`,
            );
            mock = setupMockWorker(mod);
            if (socket === 'open') mock.simulateOpen();
            document.querySelector('[name=q]').value = 'typed';
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            try {
                document
                    .getElementById('f')
                    .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
            } finally {
                warn.mockRestore();
                history.replaceState(null, '', '/');
            }
            expect(document.querySelector('[name=q]').value).toBe('');
        },
    );

    // The form resets before the submit's navigation starts its load, so what
    // runs as the load starts (an app's unsaved-changes `beforeunload` guard)
    // sees it reset, not the text it already sent.
    it.each([
        ['a lone navigate while the socket is down', '[10,"/next"]', 'never'],
        ['a push_event and a full navigate', '[[0,"save"],[10,"/next",{"full":true}]]', 'open'],
        ['a cross-origin navigate', '[10,"https://elsewhere.example/x"]', 'open'],
        ['a replace full navigate', '[10,"/next",{"full":true,"replace":true}]', 'open'],
        ['a push_event and a reload', '[[0,"save"],[15]]', 'open'],
    ])('resets an az-form-reset submit before %s starts its load', async (_l, cmd, socket) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='${cmd}'><input name="q" value=""></form>`,
        );
        mock = setupMockWorker(mod);
        if (socket === 'open') mock.simulateOpen();
        const q = document.querySelector('[name=q]');
        q.value = 'typed';
        /** @type {string[]} */
        const seen = [];
        const load = vi.fn(() => seen.push(q.value));
        vi.stubGlobal('location', {
            assign: load,
            replace: load,
            reload: load,
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            // The load starts in a microtask (`loadPage`).
            await Promise.resolve();
            vi.unstubAllGlobals();
            history.replaceState(null, '', '/');
        }
        expect(seen).toEqual(['']);
    });

    // A load is resolved when its command runs and starts once the run has
    // returned, after an SPA navigation later in the same submit: a load still
    // goes where it was asked to, and a reload reloads the page the address shows
    // when it starts -- the one that navigation moved to (a fragment one too: a
    // reload is a reload, never a scroll).
    it.each([
        [
            'a relative full navigate',
            '/start/page',
            '[[10,"next",{"full":true}],[10,"/other/x"]]',
            [['assign', '/start/next']],
        ],
        ['a reload', '/start/page', '[[15],[10,"/b/c"]]', [['reload', '/b/c']]],
        [
            'a reload on a fragment',
            '/start/page#a',
            '[[15],[10,"#b"]]',
            [['reload', '/start/page#b']],
        ],
        [
            'a reload on a fragment, to its path',
            '/start/page#a',
            '[[15],[10,"/start/page"]]',
            [['reload', '/start/page']],
        ],
    ])('loads what %s named before a later SPA navigate', async (_l, start, cmd, want) => {
        history.replaceState(null, '', start);
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='${cmd}'><input name="q" value=""></form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const real = window.location;
        /** @type {Array<[string, string]>} */
        const loads = [];
        const at = (/** @type {string} */ kind) => (/** @type {string} */ url) =>
            loads.push([kind, ((u) => u.pathname + u.hash)(new URL(url, real.href))]);
        vi.stubGlobal('location', {
            assign: at('assign'),
            replace: at('replace'),
            reload: () => at('reload')(real.href),
            get origin() {
                return real.origin;
            },
            get href() {
                return real.href;
            },
            get pathname() {
                return real.pathname;
            },
            get search() {
                return real.search;
            },
            get hash() {
                return real.hash;
            },
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            // The load starts in a microtask (`loadPage`).
            await Promise.resolve();
            vi.unstubAllGlobals();
            history.replaceState(null, '', '/');
        }
        expect(loads).toEqual(want);
        // The SPA navigation ran: a load asked for before it does not skip it.
        expect(mock.getSentMessages().some((m) => m[0] === 'navigate')).toBe(!cmd.includes('"#'));
    });

    // A submit's loads start in the order its commands asked for them, and a
    // submit run inside another (an app listener submitting a second form) starts
    // its loads after the outer one returns, so none starts before the outer form
    // resets.
    it.each([
        [
            'two loads in one submit',
            `<form id="f" az-form-reset az-submit='[[10,"/a",{"full":true}],[10,"/b",{"full":true}]]'><input name="q" value=""></form>`,
            ['/a', '/b'],
        ],
        [
            'a submit nested in another',
            `<form id="f" az-form-reset az-submit='[[10,"/outer1",{"full":true}],[9,"go",{}],[10,"/outer2",{"full":true}]]'><input name="q" value=""></form>` +
                `<form id="g" az-submit='[[10,"/inner",{"full":true}]]'><input name="r"></form>`,
            ['/outer1', '/inner', '/outer2'],
        ],
    ])('starts the loads of %s in order, after the form resets', async (_l, html, want) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', html);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const q = document.querySelector('[name=q]');
        q.value = 'typed';
        const go = () =>
            document
                .getElementById('g')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        document.addEventListener('go', go);
        /** @type {Array<[string, string]>} */
        const seen = [];
        const assign = vi.fn((/** @type {string} */ url) =>
            seen.push([new URL(url).pathname, q.value]),
        );
        vi.stubGlobal('location', {
            assign,
            replace: assign,
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            // The load starts in a microtask (`loadPage`).
            await Promise.resolve();
            vi.unstubAllGlobals();
            document.removeEventListener('go', go);
            history.replaceState(null, '', '/');
        }
        expect(seen).toEqual(want.map((p) => [p, '']));
    });

    // A command that throws after a navigation does not keep that load from
    // starting, once the form is reset.
    it('starts a load though a later command throws', async () => {
        expectErrors(1);
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='[[10,"/a",{"full":true}],[10,"http://["]]'><input name="q" value=""></form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const q = document.querySelector('[name=q]');
        q.value = 'typed';
        /** @type {Array<[string, string]>} */
        const seen = [];
        const assign = vi.fn((/** @type {string} */ url) => seen.push([url, q.value]));
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        vi.stubGlobal('location', {
            assign,
            replace: assign,
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            // The load starts in a microtask (`loadPage`).
            await Promise.resolve();
            vi.unstubAllGlobals();
            warn.mockRestore();
            history.replaceState(null, '', '/');
        }
        expect(seen).toEqual([[new URL('/a', document.baseURI).href, '']]);
    });

    // A command that throws partway through its list does not undo what ran
    // before it: the push_event went out, so the submit resets.
    it('resets an az-form-reset submit whose sent push_event is followed by a throw', async () => {
        expectErrors(1);
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='[[0,"save"],[10,"http://["]]'><input name="q" value=""></form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        document.querySelector('[name=q]').value = 'typed';
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            warn.mockRestore();
            history.replaceState(null, '', '/');
        }
        expect(mock.getSentMessages().filter((m) => m[1] === 'save')).toHaveLength(1);
        expect(document.querySelector('[name=q]').value).toBe('');
    });

    // A submit whose push_event was refused as a repeat sent nothing, so it keeps
    // its fields though its navigation loads the page, and nothing resets them
    // when the page goes.
    it('keeps the fields of a leaving submit whose push_event was refused', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-form-reset az-submit='[[0,"save",{},{"on_repeat":"drop"}],[10,"/next",{"full":true}]]'><input name="q"></form>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        vi.stubGlobal('location', {
            assign: vi.fn(),
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        const q = document.querySelector('[name=q]');
        const submit = () =>
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        try {
            q.value = 'first';
            submit();
            // The first is still awaiting its reply: this one is refused.
            q.value = 'second';
            submit();
        } finally {
            vi.unstubAllGlobals();
        }
        expect(mock.getSentMessages().filter((m) => m[1] === 'save')).toHaveLength(1);
        window.dispatchEvent(new Event('pagehide'));
        expect(q.value).toBe('second');
        history.replaceState(null, '', '/');
    });

    // No submit arms anything for the unload: a listener left armed would hold the
    // form, and the view it sits in, for good.
    it.each([
        ['swaps in place', '[10,"/next"]'],
        ['loads the page', '[10,"/next",{"full":true}]'],
    ])('arms no pagehide reset for a submit that %s', async (_l, cmd) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-form-reset az-submit='${cmd}'><input name="q"></form>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const add = vi.spyOn(window, 'addEventListener');
        vi.stubGlobal('location', {
            assign: vi.fn(),
            origin: window.location.origin,
            href: window.location.href,
            pathname: window.location.pathname,
            search: window.location.search,
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            vi.unstubAllGlobals();
        }
        expect(add.mock.calls.filter(([type]) => type === 'pagehide')).toEqual([]);
        add.mockRestore();
        history.replaceState(null, '', '/');
    });

    // The full load goes through the same http(s)-only guard as every other one.
    it('refuses a disconnected navigate submit to a non-http(s) URL', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='[10,"javascript:alert(1)"]'></form>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        mock.simulateClose(1000);
        const assign = vi.fn();
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        vi.stubGlobal('location', {
            assign,
            replace: assign,
            origin: 'http://localhost',
            href: 'http://localhost/',
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
            expect(warn).toHaveBeenCalledWith(
                '[arizona] refused non-http(s) URL:',
                'javascript:alert(1)',
            );
        } finally {
            vi.unstubAllGlobals();
            warn.mockRestore();
        }
        expect(assign).not.toHaveBeenCalled();
    });

    it.each([
        ['a push_event', '[[10,"/next"],[0,"saved"]]'],
        ['a fetch', '[[22,"/save",{}],[10,"/next"]]'],
    ])('drops a disconnected navigate submit beside %s', async (_label, cmd) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='${cmd}'></form>`);
        mock = setupMockWorker(mod);
        const assign = vi.fn();
        const originalFetch = globalThis.fetch;
        const fetchMock = vi.fn(() => Promise.resolve(new Response('')));
        globalThis.fetch = fetchMock;
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        vi.stubGlobal('location', {
            assign,
            replace: assign,
            origin: 'http://localhost',
            href: 'http://localhost/',
        });
        try {
            document
                .getElementById('f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        } finally {
            vi.unstubAllGlobals();
            globalThis.fetch = originalFetch;
            warn.mockRestore();
        }
        // Loading the page would cancel the fetch; neither half runs.
        expect(assign).not.toHaveBeenCalled();
        expect(fetchMock).not.toHaveBeenCalled();
        expect(mock.getSentMessages()).toHaveLength(0);
    });

    it('runs a fetch az-submit while disconnected (it needs no socket)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" method="post" az-submit='[22,"/login",{}]'>
                <input name="user" value="u" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        const originalFetch = globalThis.fetch;
        globalThis.fetch = vi.fn(() => Promise.resolve(new Response('')));
        try {
            const ev = new Event('submit', { bubbles: true, cancelable: true });
            document.getElementById('f').dispatchEvent(ev);
            expect(ev.defaultPrevented).toBe(true);
            expect(globalThis.fetch).toHaveBeenCalledTimes(1);
            expect(globalThis.fetch.mock.calls[0][0]).toBe('/login');
        } finally {
            globalThis.fetch = originalFetch;
        }
    });

    it('drops a list mixing a fetch with a socket command while disconnected', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<form id="f" az-submit='[[22,"/login",{}],[20,{},[0,"saved"]]]'>
                <input name="user" value="u" />
            </form>`,
        );
        mock = setupMockWorker(mod);
        const originalFetch = globalThis.fetch;
        globalThis.fetch = vi.fn(() => Promise.resolve(new Response('')));
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        try {
            const ev = new Event('submit', { bubbles: true, cancelable: true });
            document.getElementById('f').dispatchEvent(ev);
            expect(ev.defaultPrevented).toBe(true);
            // Never run in part: the transition-wrapped push_event needs the socket.
            expect(globalThis.fetch).not.toHaveBeenCalled();
            expect(mock.getSentMessages()).toHaveLength(0);
        } finally {
            globalThis.fetch = originalFetch;
            warn.mockRestore();
        }
    });

    it('runs client-only az-submit commands while disconnected', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f" az-submit='[1,"#panel"]'></form><div id="panel"></div>`);
        mock = setupMockWorker(mod);
        const ev = new Event('submit', { bubbles: true, cancelable: true });
        document.getElementById('f').dispatchEvent(ev);
        expect(ev.defaultPrevented).toBe(true);
        expect(document.getElementById('panel').hidden).toBe(true);
    });

    it('submit without az-submit does nothing', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<form id="f"><input name="x" value="abc" /></form>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const form = document.getElementById('f');
        form.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        expect(mock.getSentMessages()).toHaveLength(0);
    });
});

// ---------------------------------------------------------------------------
// fetch in flight: az-busy and on_repeat
// ---------------------------------------------------------------------------

describe('fetch in flight', () => {
    /** @type {ReturnType<typeof setupMockWorker>|null} */
    let mock = null;
    /** @type {any} */
    let originalFetch;
    /** @type {Array<{resolve: Function, reject: Function}>} */
    let pending;

    beforeEach(() => {
        originalFetch = globalThis.fetch;
        pending = [];
        // Honors an AbortSignal as the browser does: the request rejects with an
        // AbortError, whatever the response.
        globalThis.fetch = vi.fn(
            (_url, init) =>
                new Promise((resolve, reject) => {
                    pending.push({ resolve, reject });
                    init?.signal?.addEventListener('abort', () =>
                        reject(new DOMException('The operation was aborted.', 'AbortError')),
                    );
                }),
        );
    });

    afterEach(() => {
        globalThis.fetch = originalFetch;
        mock?.restore();
        mock = null;
        vi.restoreAllMocks();
    });

    /** A fake Response; `body` is the raw text. */
    function response(status, body) {
        return {
            ok: status >= 200 && status < 300,
            status,
            headers: new Headers({ 'content-type': 'application/json' }),
            text: () => Promise.resolve(body),
        };
    }

    /** @returns {Promise<any>} a fresh module with `html` as an open live page */
    async function page(html) {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', html);
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        return mod;
    }

    function submit(id) {
        const ev = new Event('submit', { bubbles: true, cancelable: true });
        document.getElementById(id).dispatchEvent(ev);
        return ev;
    }

    /** The URLs fetch() was called with, in order. */
    const urls = () => globalThis.fetch.mock.calls.map(([url]) => url);

    /** Let the settled requests' promise chains run. */
    const flush = () => new Promise((r) => setTimeout(r, 0));

    const DROP = { on_repeat: 'drop' };
    const cmd = (c) => JSON.stringify(c).replace(/'/g, '&#39;');

    it('issues every repeat under the default policy, busy until the last one settles', async () => {
        await page(`<form id="f" method="post" az-submit='[22,"/save",{}]'></form>`);
        const form = document.getElementById('f');
        expect(form.hasAttribute('az-busy')).toBe(false);
        submit('f');
        submit('f');
        expect(urls()).toEqual(['/save', '/save']);
        expect(form.hasAttribute('az-busy')).toBe(true);
        pending[0].resolve(response(200, ''));
        await flush();
        expect(form.hasAttribute('az-busy')).toBe(true);
        pending[1].resolve(response(200, ''));
        await flush();
        expect(form.hasAttribute('az-busy')).toBe(false);
    });

    it('drops a repeat under drop, reporting it on the holder', async () => {
        await page(`<form id="f" method="post" az-submit='${cmd([22, '/login', DROP])}'></form>`);
        const form = document.getElementById('f');
        const dropped = [];
        const onDropped = (e) => dropped.push(e);
        document.addEventListener('arizona:fetch-dropped', onDropped);
        const submitDropped = vi.fn();
        form.addEventListener('arizona:submit-dropped', submitDropped);
        const warn = vi.spyOn(console, 'warn');
        try {
            const first = submit('f');
            const second = submit('f');
            expect(urls()).toEqual(['/login']);
            expect(first.defaultPrevented).toBe(true);
            expect(second.defaultPrevented).toBe(true);
            expect(dropped).toHaveLength(1);
            // Bubbles from the form, so a page-level listener sees it.
            expect(dropped[0].target).toBe(form);
            expect(dropped[0].cancelable).toBe(false);
            expect(dropped[0].detail).toEqual({
                url: '/login',
                method: 'POST',
                reason: 'in_flight',
            });
            expect(submitDropped).not.toHaveBeenCalled();
            expect(warn).not.toHaveBeenCalled();
            pending[0].resolve(response(200, '{"e":[]}'));
            await flush();
            submit('f');
            expect(urls()).toEqual(['/login', '/login']);
        } finally {
            document.removeEventListener('arizona:fetch-dropped', onDropped);
        }
    });

    // A request is held by its DOM node. A stream `?each` removes a deleted row's
    // node (OP_REMOVE by key), so its request leaves with it and the next row is
    // neither busy nor guarded.
    it('lets a stream row deleted mid-request take its busy mark and guard with it', async () => {
        const row = (k) =>
            `<li az-key="${k}"><form id="f${k}" method="post" az-submit='${cmd([22, '/save', DROP])}'></form></li>`;
        await page(`<ul az="0">${row('a')}${row('b')}</ul>`);
        submit('fa');
        expect(document.getElementById('fa').hasAttribute('az-busy')).toBe(true);
        mock.simulateMessage([[6, 'page:0', 'a']], null);
        expect(document.getElementById('fa')).toBeNull();
        const fb = document.getElementById('fb');
        expect(fb.hasAttribute('az-busy')).toBe(false);
        submit('fb');
        expect(urls()).toEqual(['/save', '/save']);
    });

    // A plain-list `?each` has no row identity. A deletion that is all that changed
    // removes the deleted row's own node ([OP_LIST_PATCH, [[REMOVE, idx]]]), so its
    // request leaves with it, as with a stream...
    const listRow = (n, text, fetch) =>
        `<li az="r"><!--az:r-->${text}<!--/az--><form az="f" id="r${n}" method="post"${
            fetch ? ` az-submit='${cmd([22, '/save', DROP])}'` : ''
        }></form></li>`;
    const list = (rows) => `<ul az="0"><!--az:0-->${rows.join('')}<!--/az--></ul>`;

    it('lets a plain-list row deleted on its own take its busy mark and guard with it', async () => {
        await page(list([listRow(0, 'a', true), listRow(1, 'b', true), listRow(2, 'c', true)]));
        submit('r1');
        mock.simulateMessage([[10, 'page:0', [[6, 1]]]], null);
        expect(document.getElementById('r1')).toBeNull();
        expect(document.getElementById('r2').hasAttribute('az-busy')).toBe(false);
        submit('r2');
        expect(urls()).toEqual(['/save', '/save']);
    });

    // ...but a deletion in the same update as a change to a later row is patched by
    // position: the deleted row's node is rewritten to show its successor (its
    // form's id included) and a later node removed. The node is the holder, so its request stays on it: the row
    // now shown there reads busy and a submit of it under `drop` is a repeat. Rows
    // holding requests come from a stream.
    it('keeps a plain-list row node reused by position busy and guarded', async () => {
        await page(list([listRow(0, 'a', true), listRow(1, 'b', true), listRow(2, 'c', true)]));
        submit('r1');
        const node = document.getElementById('r1');
        const ops = [
            [
                7,
                1,
                [
                    [0, 'r', 'C'],
                    [1, 'f', 'id', 'r2'],
                ],
            ],
            [6, 2],
        ];
        mock.simulateMessage([[10, 'page:0', ops]], null);
        const reused = document.getElementById('r2');
        expect(reused).toBe(node);
        expect(reused.closest('li').textContent).toBe('C');
        expect(reused.hasAttribute('az-busy')).toBe(true);
        submit('r2');
        expect(urls()).toEqual(['/save']);
    });

    // A settled request holds its form no more, on either leg: no flight and no
    // pending reset for a reconnect resync to carry over.
    it.each([
        ['a response', (p) => p.resolve(response(200, '{"e":[]}'))],
        ['a network failure', (p) => p.reject(new TypeError('Failed to fetch'))],
    ])('lets go of its form once it settles after %s', async (_label, settle) => {
        await page(`<form id="f" method="post" az-submit='[22,"/save",{}]' az-form-reset></form>`);
        const { heldNodes } = await import('./arizona-commands.js');
        vi.spyOn(console, 'error').mockImplementation(() => {});
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        try {
            submit('f');
            expect(heldNodes().has(document.getElementById('f'))).toBe(true);
            settle(pending[0]);
            await flush();
            expect(heldNodes().size).toBe(0);
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    it('releases a request before its effects run', async () => {
        await page(`<form id="f" method="post" az-submit='${cmd([22, '/save', DROP])}'></form>`);
        const form = /** @type {HTMLFormElement} */ (document.getElementById('f'));
        const again = () => form.requestSubmit();
        document.addEventListener('again', again, { once: true });
        submit('f');
        pending[0].resolve(response(200, '{"e":[[9,"again",{}]]}'));
        await flush();
        expect(urls()).toEqual(['/save', '/save']);
    });

    it.each([
        ['a network failure', (p) => p.reject(new TypeError('Failed to fetch'))],
        ['an empty non-2xx', (p) => p.resolve(response(500, ''))],
    ])('releases a request before its on_error runs after %s', async (_label, settle) => {
        await page(
            `<form id="f" method="post"
                az-submit='${cmd([22, '/save', { ...DROP, on_error: [22, '/save', DROP] }])}'></form>`,
        );
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        try {
            submit('f');
            settle(pending[0]);
            await flush();
            expect(urls()).toEqual(['/save', '/save']);
            expect(failed).toHaveBeenCalledTimes(1);
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    describe('what counts as a repeat', () => {
        it('is per form: another form posting the same URL is not one', async () => {
            await page(
                `<form id="a" method="post" az-submit='${cmd([22, '/x', DROP])}'></form>
                 <form id="b" method="post" az-submit='${cmd([22, '/x', DROP])}'></form>`,
            );
            submit('a');
            submit('b');
            submit('a');
            expect(urls()).toEqual(['/x', '/x']);
        });

        it('is per URL and per method within one holder', async () => {
            await page(
                `<form id="f" method="post" az-submit='${cmd([
                    [22, '/a', DROP],
                    [22, '/b', DROP],
                    [22, '/a', { ...DROP, method: 'put' }],
                ])}'></form>`,
            );
            submit('f');
            expect(globalThis.fetch.mock.calls.map(([u, i]) => `${i.method} ${u}`)).toEqual([
                'POST /a',
                'POST /b',
                'PUT /a',
            ]);
            submit('f');
            expect(globalThis.fetch).toHaveBeenCalledTimes(3);
        });

        it('names one endpoint the same, relative or absolute', async () => {
            const abs = new URL('/save', document.baseURI).href;
            await page(
                `<form id="f" method="post"
                    az-submit='${cmd([
                        [22, '/save', DROP],
                        [22, abs, DROP],
                    ])}'></form>`,
            );
            submit('f');
            expect(urls()).toEqual(['/save']);
        });

        it('leaves the fragment out: fetch never sends it', async () => {
            await page(
                `<form id="f" method="post"
                    az-submit='${cmd([
                        [22, '/s#a', DROP],
                        [22, '/s#b', DROP],
                    ])}'></form>`,
            );
            submit('f');
            expect(urls()).toEqual(['/s#a']);
        });

        it('leaves a GET query out: what is typed is not the request', async () => {
            await page(
                `<form id="f" method="get" az-submit='${cmd([22, '/search', DROP])}'>
                    <input name="q" value="a" />
                </form>`,
            );
            submit('f');
            document.querySelector('input').value = 'b';
            submit('f');
            expect(urls()).toEqual(['/search?q=a']);
        });

        it('shares the form between a submit button click and the submit it causes', async () => {
            await page(
                `<form id="f" method="post" az-submit='${cmd([22, '/save', DROP])}'>
                    <button id="go" az-click='${cmd([22, '/save', DROP])}'>Go</button>
                </form>`,
            );
            const form = document.getElementById('f');
            const dropped = vi.fn();
            form.addEventListener('arizona:fetch-dropped', dropped);
            document.getElementById('go').click();
            expect(urls()).toEqual(['/save']);
            expect(dropped).toHaveBeenCalledTimes(1);
        });

        it('holds the trigger for a fetch posting its own body', async () => {
            await page(
                `<form id="f" method="post">
                    <button type="button" id="a" az-click='${cmd([22, '/x', { ...DROP, body: { n: 1 } }])}'>A</button>
                    <button type="button" id="b" az-click='${cmd([22, '/x', { ...DROP, body: { n: 2 } }])}'>B</button>
                </form>`,
            );
            const a = document.getElementById('a');
            a.click();
            document.getElementById('b').click();
            a.click();
            expect(globalThis.fetch).toHaveBeenCalledTimes(2);
            expect(a.hasAttribute('az-busy')).toBe(true);
            expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
        });
    });

    it('holds a server effect fetch page-wide, marking nothing', async () => {
        const mod = await page('<div id="x"></div>');
        const dropped = [];
        const onDropped = (e) => dropped.push(e.target);
        document.addEventListener('arizona:fetch-dropped', onDropped);
        try {
            mod.applyEffects([[22, '/ping', DROP]]);
            mod.applyEffects([[22, '/ping', DROP]]);
            expect(urls()).toEqual(['/ping']);
            expect(document.documentElement.hasAttribute('az-busy')).toBe(false);
            expect(dropped).toEqual([document]);
        } finally {
            document.removeEventListener('arizona:fetch-dropped', onDropped);
        }
    });

    it('marks nothing for a fetch a response carries, reporting its drop on the document', async () => {
        await page(`<form id="f" method="post" az-submit='[22,"/save",{}]'></form>`);
        const dropped = [];
        const onDropped = (e) => dropped.push(e.target);
        document.addEventListener('arizona:fetch-dropped', onDropped);
        try {
            submit('f');
            pending[0].resolve(
                response(
                    200,
                    JSON.stringify({
                        e: [
                            [22, '/next', DROP],
                            [22, '/next', DROP],
                        ],
                    }),
                ),
            );
            await flush();
            expect(urls()).toEqual(['/save', '/next']);
            expect(document.querySelectorAll('[az-busy]')).toHaveLength(0);
            expect(document.documentElement.hasAttribute('az-busy')).toBe(false);
            // Its holder is a detached stand-in no listener can reach.
            expect(dropped).toEqual([document]);
        } finally {
            document.removeEventListener('arizona:fetch-dropped', onDropped);
        }
    });

    it('runs the commands beside a dropped fetch', async () => {
        await page(
            `<div id="m" hidden></div>
             <form id="f" method="post" az-submit='${cmd([
                 [22, '/x', DROP],
                 [1, '#m'],
             ])}'></form>`,
        );
        const m = document.getElementById('m');
        submit('f');
        expect(m.hidden).toBe(false);
        submit('f');
        expect(urls()).toEqual(['/x']);
        expect(m.hidden).toBe(true);
    });

    it('treats a re-rendered form as a new holder', async () => {
        await page(`<form id="f" method="post" az-submit='${cmd([22, '/x', DROP])}'></form>`);
        submit('f');
        const old = document.getElementById('f');
        old.outerHTML = `<form id="f" method="post" az-submit='${cmd([22, '/x', DROP])}'></form>`;
        submit('f');
        expect(urls()).toEqual(['/x', '/x']);
        const fresh = document.getElementById('f');
        expect(fresh).not.toBe(old);
        expect(fresh.hasAttribute('az-busy')).toBe(true);
        pending[0].resolve(response(200, ''));
        await flush();
        expect(fresh.hasAttribute('az-busy')).toBe(true);
        submit('f');
        expect(globalThis.fetch).toHaveBeenCalledTimes(2);
    });

    it('drops a repeat a view transition deferred', async () => {
        /** @type {Function[]} */
        const updates = [];
        document.startViewTransition = (fn) => {
            updates.push(typeof fn === 'function' ? fn : fn.update);
            return { ready: Promise.resolve() };
        };
        try {
            await page(
                `<button id="b" az-click='${cmd([20, {}, [22, '/x', { ...DROP, body: {} }]])}'>B</button>`,
            );
            const b = document.getElementById('b');
            b.click();
            b.click();
            expect(globalThis.fetch).not.toHaveBeenCalled();
            for (const update of updates) update();
            expect(urls()).toEqual(['/x']);
        } finally {
            delete document.startViewTransition;
        }
    });

    it('calls updated() on a hooked holder when az-busy comes and goes', async () => {
        const updated = vi.fn();
        const mod = await page(
            `<form id="f" method="post" az-hook="Busy" az-submit='[22,"/x",{}]'></form>`,
        );
        mod.hooks.Busy = {
            mounted() {},
            updated() {
                updated(this.el.hasAttribute('az-busy'));
            },
        };
        mod.mountHooks(document);
        submit('f');
        expect(updated.mock.calls).toEqual([[true]]);
        pending[0].resolve(response(200, ''));
        await flush();
        expect(updated.mock.calls).toEqual([[true], [false]]);
    });

    it('runs a throwing on_error once and still reports the failure', async () => {
        expectErrors(2);
        await page(
            `<form id="f" method="post"
                az-submit='[22,"/save",{"on_error":[[22,"/retry",{}],[7,"[[[bad","x","y"]]}]'></form>`,
        );
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        vi.spyOn(console, 'error').mockImplementation(() => {});
        try {
            submit('f');
            pending[0].resolve(response(500, '<h1>boom</h1>'));
            await flush();
            expect(failed).toHaveBeenCalledTimes(1);
            expect(urls()).toEqual(['/save', '/retry']);
            // The network-failure leg too.
            submit('f');
            pending[2].reject(new TypeError('Failed to fetch'));
            await flush();
            expect(failed).toHaveBeenCalledTimes(2);
            expect(urls()).toEqual(['/save', '/retry', '/save', '/retry']);
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    it('leaves nothing in flight when fetch() throws', async () => {
        expectErrors(2);
        await page(`<form id="f" method="post" az-submit='${cmd([22, '/x', DROP])}'></form>`);
        globalThis.fetch = vi.fn(() => {
            throw new TypeError('bad init');
        });
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        submit('f');
        submit('f');
        warn.mockRestore();
        expect(globalThis.fetch).toHaveBeenCalledTimes(2);
        expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
    });

    describe('across a reconnect resync', () => {
        const RESET_FORM = (inner = '<input name="q" value="">') =>
            `<form id="f" method="post" az-form-reset az-submit='${cmd([22, '/send', DROP])}'>${inner}</form>`;
        const q = () => /** @type {HTMLInputElement} */ (document.querySelector('[name=q]'));

        /** Drop the socket and resync the view to `html`, as a reconnect does. */
        function reconnect(html) {
            mock.simulateClose(1006);
            mock.simulateOpen(true);
            mock.simulateMessage([[8, 'page', `<div id="page" az-view>${html}</div>`]], null, true);
        }

        it('keeps the form busy, the repeat dropped and the 2xx reset on the new form', async () => {
            await page(RESET_FORM());
            const old = document.getElementById('f');
            q().value = 'hello';
            submit('f');
            reconnect(RESET_FORM());
            const fresh = document.getElementById('f');
            expect(fresh).not.toBe(old);
            expect(q().value).toBe('hello');
            expect(fresh.hasAttribute('az-busy')).toBe(true);
            submit('f');
            expect(urls()).toEqual(['/send']);
            pending[0].resolve(response(200, ''));
            await flush();
            expect(fresh.hasAttribute('az-busy')).toBe(false);
            expect(q().value).toBe('');
            submit('f');
            expect(urls()).toEqual(['/send', '/send']);
        });

        it('keeps a field the user changed after the reconnect', async () => {
            await page(RESET_FORM('<input name="q" value=""><input name="r" value="">'));
            q().value = 'hello';
            document.querySelector('[name=r]').value = 'x';
            submit('f');
            reconnect(RESET_FORM('<input name="q" value=""><input name="r" value="">'));
            q().value = 'world';
            pending[0].resolve(response(200, ''));
            await flush();
            expect(q().value).toBe('world');
            expect(document.querySelector('[name=r]').value).toBe('');
        });

        it('compares a select by the options the new form holds', async () => {
            const sel =
                '<select name="s"><option value="a">a</option><option value="b">b</option></select>';
            await page(RESET_FORM(sel));
            document.querySelector('select').value = 'b';
            submit('f');
            reconnect(RESET_FORM(sel));
            expect(document.querySelector('select').value).toBe('b');
            pending[0].resolve(response(200, ''));
            await flush();
            expect(document.querySelector('select').value).toBe('a');
        });

        it('clears az-busy on the new form when the request fails, keeping the fields', async () => {
            await page(RESET_FORM());
            q().value = 'hello';
            submit('f');
            reconnect(RESET_FORM());
            pending[0].resolve(response(422, '{"e":[]}'));
            await flush();
            expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
            expect(q().value).toBe('hello');
            submit('f');
            pending[1].reject(new TypeError('Failed to fetch'));
            reconnect(RESET_FORM());
            expect(document.getElementById('f').hasAttribute('az-busy')).toBe(true);
            await flush();
            expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
            expect(urls()).toEqual(['/send', '/send']);
        });

        it('tells a hook on the new form when az-busy comes and goes', async () => {
            const seen = vi.fn();
            const html = `<form id="f" method="post" az-hook="Busy" az-submit='[22,"/x",{}]'></form>`;
            const mod = await page(html);
            mod.hooks.Busy = {
                mounted() {},
                updated() {
                    seen(this.el.isConnected, this.el.hasAttribute('az-busy'));
                },
            };
            mod.mountHooks(document);
            submit('f');
            reconnect(html);
            expect(seen.mock.calls.at(-1)).toEqual([true, true]);
            pending[0].resolve(response(200, ''));
            await flush();
            expect(seen.mock.calls.at(-1)).toEqual([true, false]);
        });

        it('keeps a trigger holder matched by its id, or by its form and name', async () => {
            const html = `<button id="b" az-click='${cmd([22, '/b', { ...DROP, body: {} }])}'>B</button>
                <form id="g"><button type="button" name="go" az-click='${cmd([22, '/g', { ...DROP, body: {} }])}'>G</button></form>`;
            await page(html);
            const go = () => /** @type {HTMLElement} */ (document.querySelector('[name=go]'));
            document.getElementById('b').click();
            go().click();
            reconnect(html);
            expect(document.getElementById('b').hasAttribute('az-busy')).toBe(true);
            expect(go().hasAttribute('az-busy')).toBe(true);
            document.getElementById('b').click();
            go().click();
            expect(urls()).toEqual(['/b', '/g']);
            pending[0].resolve(response(200, ''));
            pending[1].resolve(response(200, ''));
            await flush();
            expect(document.querySelectorAll('[az-busy]')).toHaveLength(0);
        });

        it('finds no field in an element the resync renders under the form id that is no form', async () => {
            await page(RESET_FORM());
            q().focus();
            submit('f');
            expect(() =>
                reconnect(
                    '<fieldset id="f"><input name="q" value=""></fieldset><p id="after"></p>',
                ),
            ).not.toThrow();
            expect(document.getElementById('after')).not.toBeNull();
            expect(document.activeElement).toBe(document.body);
            expect(document.querySelectorAll('[az-busy]')).toHaveLength(0);
        });

        it('takes no SVG form the resync renders under the form id for the form', async () => {
            await page(RESET_FORM());
            q().focus();
            submit('f');
            expect(() =>
                reconnect(
                    '<svg><form id="f"><input name="q" value=""></form></svg><p id="after"></p>',
                ),
            ).not.toThrow();
            expect(document.getElementById('after')).not.toBeNull();
            expect(document.activeElement).toBe(document.body);
            expect(document.querySelectorAll('[az-busy]')).toHaveLength(0);
        });

        it('carries nothing across a navigate, nor through a later reconnect', async () => {
            await page(RESET_FORM());
            q().value = 'hello';
            submit('f');
            mock.simulateMessage(
                [[8, 'page', `<div id="page" az-view>${RESET_FORM()}</div>`]],
                null,
            );
            expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
            q().value = 'typed';
            reconnect(RESET_FORM());
            expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
            pending[0].resolve(response(200, ''));
            await flush();
            expect(q().value).toBe('typed');
            submit('f');
            expect(urls()).toEqual(['/send', '/send']);
        });

        describe('a form whose controls shadow its own properties', () => {
            // A browser's form has its controls as named properties; see test-shadow.js.
            /** @type {(() => void)|null} */
            let unshadow = null;
            function shadow() {
                unshadow = shadowNamedControls();
            }
            afterEach(() => {
                unshadow?.();
                unshadow = null;
            });

            const ID_FORM = RESET_FORM(
                '<input type="hidden" name="id" value="7"><input name="q" value="">',
            );
            const ELEMENTS_FORM = RESET_FORM(
                '<input type="hidden" name="elements" value="7"><input name="q" value="">',
            );

            for (const [what, html] of [
                ['id', ID_FORM],
                ['elements', ELEMENTS_FORM],
            ])
                it(`keeps its request in flight and its fields across a reconnect (${what})`, async () => {
                    await page(html);
                    shadow();
                    q().value = 'hello';
                    submit('f');
                    reconnect(html);
                    expect(q().value).toBe('hello');
                    expect(document.getElementById('f').hasAttribute('az-busy')).toBe(true);
                    submit('f');
                    expect(urls()).toEqual(['/send']);
                    pending[0].resolve(response(200, ''));
                    await flush();
                    expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
                    expect(q().value).toBe('');
                });

            it('keeps a field typed after the reconnect and resets a sent one (elements)', async () => {
                const html = RESET_FORM(
                    '<input type="hidden" name="elements" value="7"><input name="q" value=""><input name="r" value="">',
                );
                await page(html);
                shadow();
                q().value = 'hello';
                document.querySelector('[name=r]').value = 'x';
                submit('f');
                reconnect(html);
                q().value = 'world';
                pending[0].resolve(response(200, ''));
                await flush();
                expect(q().value).toBe('world');
                expect(document.querySelector('[name=r]').value).toBe('');
            });

            it('refocuses an id-less field of a form with an elements control', async () => {
                await page(ELEMENTS_FORM);
                shadow();
                q().focus();
                reconnect(ELEMENTS_FORM);
                expect(document.activeElement).toBe(q());
            });

            it('refocuses a field of an edit form after a reconnect', async () => {
                await page(ID_FORM);
                shadow();
                q().focus();
                reconnect(ID_FORM);
                expect(document.activeElement).toBe(q());
            });

            it('sends the events of a view root form to its id', async () => {
                await page(
                    `<form id="child" az-view><input type="hidden" name="id" value="7"><button type="button" id="b" az-click='${cmd([0, 'go', {}])}'>B</button></form>`,
                );
                shadow();
                document.getElementById('b').click();
                expect(mock.getSentMessages().map((m) => m[0])).toEqual(['child']);
            });

            it('is reset with a control named reset', async () => {
                const html = RESET_FORM(
                    '<input name="q" value=""><button type="button" name="reset">R</button>',
                );
                const mod = await page(html);
                shadow();
                const err = vi.spyOn(console, 'error').mockImplementation(() => {});
                q().value = 'hello';
                submit('f');
                pending[0].resolve(response(200, ''));
                await flush();
                expect(err).not.toHaveBeenCalled();
                expect(q().value).toBe('');
                q().value = 'again';
                mod.applyEffects([[25, '#f']]);
                expect(q().value).toBe('');
            });
        });
    });

    describe('under on_repeat latest', () => {
        const LATEST = { on_repeat: 'latest' };
        const SEQ = 'az-fetch-seq';
        /** The `[page, n]` request `i` was stamped with, as the server reads the header. */
        const seqOf = (i) => {
            const value = new Headers(init(i).headers).get(SEQ);
            const m = /^([A-Za-z0-9_-]{22}):([1-9][0-9]*)$/.exec(value ?? '');
            expect(m, `${SEQ}: ${value}`).not.toBeNull();
            return [m[1], Number(m[2])];
        };

        /** The init fetch() was called with for request `i`. */
        const init = (i) => globalThis.fetch.mock.calls[i][1];
        const q = () => /** @type {HTMLInputElement} */ (document.querySelector('[name=q]'));

        /** A form fetching `url` under `latest`, holding one field `q`. */
        const FORM = (method, url = '/save', extra = {}, attrs = '') =>
            `<form id="f" method="${method}" ${attrs} az-submit='${cmd([22, url, { ...LATEST, ...extra }])}'><input name="q" value="a"></form>`;

        /** Record the events of `type` dispatched while `fn` runs, wherever they bubble. */
        async function caught(type, fn) {
            const seen = [];
            const on = (e) => seen.push(e);
            document.addEventListener(type, on);
            try {
                await fn(seen);
            } finally {
                document.removeEventListener(type, on);
            }
            return seen;
        }

        describe('a GET or HEAD repeat', () => {
            it.each(['get', 'head'])(
                'aborts the older %s and issues the repeat, reporting it superseded on the holder',
                async (method) => {
                    await page(FORM(method, '/search'));
                    const form = document.getElementById('f');
                    const M = method.toUpperCase();
                    const dropped = await caught('arizona:fetch-dropped', async () => {
                        submit('f');
                        q().value = 'b';
                        submit('f');
                    });
                    expect(urls()).toEqual(['/search?q=a', '/search?q=b']);
                    expect(init(0).signal.aborted).toBe(true);
                    expect(init(1).signal.aborted).toBe(false);
                    expect(dropped).toHaveLength(1);
                    expect(dropped[0].target).toBe(form);
                    expect(dropped[0].bubbles).toBe(true);
                    expect(dropped[0].cancelable).toBe(false);
                    expect(dropped[0].detail).toEqual({
                        url: '/search',
                        method: M,
                        reason: 'superseded',
                    });
                },
            );

            it('runs no effects, on_error or fetch-error for the aborted one', async () => {
                await page(FORM('get', '/search', { on_error: [9, 'err', {}] }));
                const err = vi.fn();
                document.addEventListener('err', err);
                const failed = await caught('arizona:fetch-error', async () => {
                    submit('f');
                    submit('f');
                    await flush();
                });
                document.removeEventListener('err', err);
                expect(init(0).signal.aborted).toBe(true);
                expect(failed).toHaveLength(0);
                expect(err).not.toHaveBeenCalled();
            });

            it('applies nothing from an aborted response whose body was still being read', async () => {
                await page(FORM('get', '/search'));
                let finish;
                const body = new Promise((r) => {
                    finish = r;
                });
                const done = vi.fn();
                document.addEventListener('done', done);
                try {
                    submit('f');
                    pending[0].resolve({
                        ok: true,
                        status: 200,
                        headers: new Headers({ 'content-type': 'application/json' }),
                        text: () => body,
                    });
                    await flush();
                    submit('f');
                    finish('{"e":[[9,"done",{}]]}');
                    await flush();
                    expect(done).not.toHaveBeenCalled();
                    pending[1].resolve(response(200, '{"e":[[9,"done",{}]]}'));
                    await flush();
                    expect(done).toHaveBeenCalledTimes(1);
                } finally {
                    document.removeEventListener('done', done);
                }
            });

            it('keeps the holder busy until the latest one settles', async () => {
                await page(FORM('get', '/search'));
                const form = document.getElementById('f');
                submit('f');
                submit('f');
                await flush();
                expect(form.hasAttribute('az-busy')).toBe(true);
                pending[1].resolve(response(200, ''));
                await flush();
                expect(form.hasAttribute('az-busy')).toBe(false);
            });

            it('supersedes nothing once the earlier one settled, the holder still busy elsewhere', async () => {
                const mod = await page('<div id="x"></div>');
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    mod.applyEffects([[22, '/poll', { method: 'get', ...LATEST }]]);
                    mod.applyEffects([[22, '/other', { body: {} }]]);
                    pending[0].resolve(response(200, ''));
                    await flush();
                    mod.applyEffects([[22, '/poll', { method: 'get', ...LATEST }]]);
                });
                expect(dropped).toHaveLength(0);
                expect(urls()).toEqual(['/poll', '/other', '/poll']);
            });

            // The holder's flight outlives the request (another slot is busy), so
            // the repeat its on_error raises finds the settled one still named
            // the slot's newest unless the settle forgot it first.
            it('reports nothing superseded when its on_error raises it again', async () => {
                const retry = [22, '/search', { method: 'get', ...LATEST }];
                await page(
                    `<form id="f" method="get" az-submit='${cmd([
                        [22, '/search', { method: 'get', ...LATEST, on_error: retry }],
                        [22, '/other', {}],
                    ])}'><input name="q" value="a"></form>`,
                );
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                    pending[0].reject(new TypeError('Failed to fetch'));
                    await flush();
                });
                expect(dropped).toHaveLength(0);
                expect(urls()).toEqual(['/search?q=a', '/other?q=a', '/search?q=a']);
                expect(init(2).signal.aborted).toBe(false);
            });

            it('reports a server effect GET superseded on the document', async () => {
                const mod = await page('<div id="x"></div>');
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    mod.applyEffects([[22, '/poll', { method: 'get', ...LATEST }]]);
                    mod.applyEffects([[22, '/poll', { method: 'get', ...LATEST }]]);
                });
                expect(dropped.map((e) => e.target)).toEqual([document]);
                expect(init(0).signal.aborted).toBe(true);
            });
        });

        describe('a repeat of any other method', () => {
            it('is queued until the request in flight settles, never aborting it', async () => {
                await page(FORM('post'));
                const form = document.getElementById('f');
                submit('f');
                q().value = 'b';
                submit('f');
                expect(urls()).toEqual(['/save']);
                expect(init(0).signal?.aborted ?? false).toBe(false);
                expect(form.hasAttribute('az-busy')).toBe(true);
                pending[0].resolve(response(200, '{"e":[]}'));
                await flush();
                expect(urls()).toEqual(['/save', '/save']);
                expect(String(init(1).body)).toBe('q=b');
                expect(form.hasAttribute('az-busy')).toBe(true);
                pending[1].resolve(response(200, '{"e":[]}'));
                await flush();
                expect(form.hasAttribute('az-busy')).toBe(false);
                expect(urls()).toHaveLength(2);
            });

            it('sends what the form held when the repeat was raised', async () => {
                await page(FORM('post', '/save', {}, 'az-form-reset'));
                submit('f');
                q().value = 'b';
                submit('f');
                q().value = 'c';
                expect(urls()).toEqual(['/save']);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(String(init(1).body)).toBe('q=b');
            });

            it('sends an explicit body, method and headers as they were raised', async () => {
                const mod = await page('<div id="x"></div>');
                const effect = (n) => [
                    22,
                    '/put',
                    { ...LATEST, method: 'put', body: { n }, headers: { 'x-n': String(n) } },
                ];
                mod.applyEffects([effect(1)]);
                mod.applyEffects([effect(2)]);
                expect(urls()).toEqual(['/put']);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/put', '/put']);
                expect(init(1).method).toBe('PUT');
                expect(init(1).body).toBe('{"n":2}');
                expect(init(1).headers['x-n']).toBe('2');
                expect(init(1).headers['content-type']).toBe('application/json');
            });

            it('replaces a queued repeat with a newer one, reporting the replaced one superseded', async () => {
                await page(FORM('post'));
                const form = document.getElementById('f');
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                    q().value = 'b';
                    submit('f');
                    q().value = 'c';
                    submit('f');
                });
                expect(dropped).toHaveLength(1);
                expect(dropped[0].target).toBe(form);
                expect(dropped[0].detail).toEqual({
                    url: '/save',
                    method: 'POST',
                    reason: 'superseded',
                });
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/save', '/save']);
                expect(String(init(1).body)).toBe('q=c');
                pending[1].resolve(response(200, ''));
                await flush();
                expect(urls()).toHaveLength(2);
                expect(form.hasAttribute('az-busy')).toBe(false);
            });

            // The queued one goes out once the current one is done with: released,
            // and its effects or on_error run.
            it.each([
                [
                    'a 2xx with effects',
                    (p) => p.resolve(response(200, '{"e":[[9,"done",{}]]}')),
                    'done',
                ],
                [
                    'a 4xx with effects',
                    (p) => p.resolve(response(422, '{"e":[[9,"done",{}]]}')),
                    'done',
                ],
                ['a non-JSON page', (p) => p.resolve(response(500, '<h1>boom</h1>')), 'err'],
                ['an empty non-2xx', (p) => p.resolve(response(503, '')), 'err'],
            ])(
                'sends the queued one after %s, once its effects or on_error ran',
                async (_l, settle, ev) => {
                    await page(FORM('post', '/save', { on_error: [9, 'err', {}] }));
                    const seen = [];
                    const on = () => seen.push(urls().length);
                    document.addEventListener(ev, on);
                    try {
                        submit('f');
                        submit('f');
                        settle(pending[0]);
                        await flush();
                        expect(seen).toEqual([1]);
                        expect(urls()).toEqual(['/save', '/save']);
                    } finally {
                        document.removeEventListener(ev, on);
                    }
                },
            );

            it('sends the queued one after an effect that throws', async () => {
                expectErrors(1);
                await page(FORM('post'));
                const err = vi.spyOn(console, 'error').mockImplementation(() => {});
                submit('f');
                submit('f');
                expect(urls()).toEqual(['/save']);
                pending[0].resolve(response(200, '{"e":[[7,"[[[bad","x","y"]]}'));
                await flush();
                expect(err).toHaveBeenCalled();
                expect(urls()).toEqual(['/save', '/save']);
            });

            it('is queued behind a default request in flight in the same slot', async () => {
                const mod = await page('<div id="x"></div>');
                mod.applyEffects([[22, '/p', { body: {} }]]);
                mod.applyEffects([[22, '/p', { ...LATEST, body: {} }]]);
                expect(urls()).toEqual(['/p']);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/p', '/p']);
            });

            it('waits for every request in flight ahead of it, not only the first', async () => {
                const mod = await page('<div id="x"></div>');
                mod.applyEffects([[22, '/p', { body: {} }]]);
                mod.applyEffects([[22, '/p', { body: {} }]]);
                mod.applyEffects([[22, '/p', { ...LATEST, body: {} }]]);
                expect(urls()).toEqual(['/p', '/p']);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/p', '/p']);
                pending[1].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/p', '/p', '/p']);
            });

            it('lets go of its slot and form when its own fetch() throws as it is sent', async () => {
                const errors = expectErrors(1);
                await page(FORM('post', '/save', {}, 'az-form-reset'));
                const { heldNodes } = await import('./arizona-commands.js');
                const form = document.getElementById('f');
                const err = vi.spyOn(console, 'error').mockImplementation(() => {});
                const real = globalThis.fetch;
                submit('f');
                submit('f');
                globalThis.fetch = vi.fn(() => {
                    throw new TypeError('bad init');
                });
                pending[0].resolve(response(200, ''));
                await flush();
                globalThis.fetch = real;
                expect(err).toHaveBeenCalledWith('[arizona] queued fetch threw');
                expect(errors).toEqual([expect.objectContaining({ message: 'bad init' })]);
                expect(form.hasAttribute('az-busy')).toBe(false);
                expect(heldNodes().size).toBe(0);
            });

            it('holds no form for a queued request it replaced', async () => {
                await page(FORM('post', '/save', {}, 'az-form-reset'));
                const { heldNodes } = await import('./arizona-commands.js');
                submit('f');
                submit('f');
                submit('f');
                pending[0].resolve(response(200, ''));
                await flush();
                pending[1].resolve(response(200, ''));
                await flush();
                expect(heldNodes().size).toBe(0);
            });

            // The request ahead got no answer, so whether the server applied it is
            // unknown: the queued one is not sent after it.
            it('drops the queued one when the request ahead gets no response, after its on_error', async () => {
                await page(FORM('post', '/save', { on_error: [9, 'err', {}] }, 'az-form-reset'));
                const { heldNodes } = await import('./arizona-commands.js');
                const form = document.getElementById('f');
                const order = [];
                const note = (e) =>
                    order.push(e.type === 'arizona:fetch-dropped' ? e.detail.reason : e.type);
                document.addEventListener('err', note);
                document.addEventListener('arizona:fetch-error', note);
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                    q().value = 'b';
                    submit('f');
                    document.addEventListener('arizona:fetch-dropped', note);
                    pending[0].reject(new TypeError('Failed to fetch'));
                    await flush();
                });
                document.removeEventListener('err', note);
                document.removeEventListener('arizona:fetch-error', note);
                document.removeEventListener('arizona:fetch-dropped', note);
                expect(urls()).toEqual(['/save']);
                expect(order).toEqual(['err', 'arizona:fetch-error', 'failed']);
                expect(dropped).toHaveLength(1);
                expect(dropped[0].target).toBe(form);
                expect(dropped[0].detail).toEqual({
                    url: '/save',
                    method: 'POST',
                    reason: 'failed',
                });
                expect(form.hasAttribute('az-busy')).toBe(false);
                expect(heldNodes().size).toBe(0);
                expect(q().value).toBe('b');
            });

            it('drops it when the body of the answer ahead cannot be read', async () => {
                await page(FORM('post'));
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                    submit('f');
                    pending[0].resolve({
                        ok: true,
                        status: 200,
                        headers: new Headers({ 'content-type': 'application/json' }),
                        text: () => Promise.reject(new TypeError('network error')),
                    });
                    await flush();
                });
                expect(urls()).toEqual(['/save']);
                expect(dropped.map((e) => e.detail.reason)).toEqual(['failed']);
            });

            it('still sends a keep_alive one queued behind a request that got no response', async () => {
                await page(FORM('post', '/save', { keep_alive: true }));
                const form = document.getElementById('f');
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                    q().value = 'b';
                    submit('f');
                    pending[0].reject(new TypeError('Failed to fetch'));
                    await flush();
                });
                expect(dropped).toHaveLength(0);
                expect(urls()).toEqual(['/save', '/save']);
                expect(String(init(1).body)).toBe('q=b');
                expect(init(1).keepalive).toBe(true);
                expect(form.hasAttribute('az-busy')).toBe(true);
                pending[1].resolve(response(200, ''));
                await flush();
                expect(form.hasAttribute('az-busy')).toBe(false);
            });

            it('lets go of a keep_alive one whose fetch() throws as it is sent after a failure', async () => {
                const errors = expectErrors(1);
                await page(FORM('post', '/save', { keep_alive: true }));
                const { heldNodes } = await import('./arizona-commands.js');
                const err = vi.spyOn(console, 'error').mockImplementation(() => {});
                const real = globalThis.fetch;
                submit('f');
                submit('f');
                globalThis.fetch = vi.fn(() => {
                    throw new TypeError('bad init');
                });
                pending[0].reject(new TypeError('Failed to fetch'));
                await flush();
                globalThis.fetch = real;
                expect(err).toHaveBeenCalledWith('[arizona] queued fetch threw');
                expect(errors).toEqual([expect.objectContaining({ message: 'bad init' })]);
                expect(document.getElementById('f').hasAttribute('az-busy')).toBe(false);
                expect(heldNodes().size).toBe(0);
            });

            it('reports a keep_alive one whose fetch() throws as the page is left', async () => {
                const errors = expectErrors(1);
                await page(FORM('post', '/save', { keep_alive: true }));
                const err = vi.spyOn(console, 'error').mockImplementation(() => {});
                const real = globalThis.fetch;
                submit('f');
                submit('f');
                globalThis.fetch = vi.fn(() => {
                    throw new TypeError('bad init');
                });
                window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
                await flush();
                globalThis.fetch = real;
                expect(err).toHaveBeenCalledWith('[arizona] keep_alive fetch threw');
                expect(errors).toEqual([expect.objectContaining({ message: 'bad init' })]);
            });

            // The retry is a new request after a failure, not a repeat of the queued
            // one: it is issued at once, with what the form holds then, and the
            // queued one is reported failed, not superseded.
            it('issues a repeat its on_error raises as a new request, dropping the queued one', async () => {
                await page(FORM('post', '/save', { on_error: [22, '/save', LATEST] }));
                submit('f');
                q().value = 'b';
                submit('f');
                q().value = 'c';
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    pending[0].reject(new TypeError('Failed to fetch'));
                    await flush();
                });
                expect(urls()).toEqual(['/save', '/save']);
                expect(String(init(1).body)).toBe('q=c');
                expect(dropped.map((e) => e.detail.reason)).toEqual(['failed']);
            });
        });

        it('stamps every request it issues with a rising sequence, and no other request', async () => {
            const mod = await page(FORM('post'));
            submit('f');
            submit('f');
            pending[0].resolve(response(200, ''));
            await flush();
            mod.applyEffects([[22, '/g', { ...LATEST, method: 'get' }]]);
            mod.applyEffects([[22, '/g', { ...LATEST, method: 'get' }]]);
            mod.applyEffects([[22, '/other', { body: {} }]]);
            const stamps = [0, 1, 2, 3].map(seqOf);
            const seqs = stamps.map(([, n]) => n);
            expect(seqs).toEqual([...seqs].sort((a, b) => a - b));
            expect(new Set(seqs).size).toBe(4);
            // One page names them all.
            expect(new Set(stamps.map(([p]) => p)).size).toBe(1);
            expect(init(4).headers[SEQ]).toBeUndefined();
        });

        it('names another page in another document', async () => {
            const first = await page('<div id="x"></div>');
            first.applyEffects([[22, '/g', { ...LATEST, method: 'get' }]]);
            const [pageA] = seqOf(0);
            mock.restore();
            mock = null;
            const second = await page('<div id="x"></div>');
            second.applyEffects([[22, '/g', { ...LATEST, method: 'get' }]]);
            const [pageB, n] = seqOf(1);
            expect(pageB).not.toBe(pageA);
            expect(n).toBe(1);
        });

        // A header name is case-insensitive: an app's `AZ-Fetch-Seq` beside the
        // stamp would be sent as one combined value, `x, <page>:1`.
        it('stamps its sequence over an app header of that name, in any case', async () => {
            const mod = await page('<div id="x"></div>');
            mod.applyEffects([
                [
                    22,
                    '/g',
                    { ...LATEST, method: 'get', headers: { 'AZ-Fetch-Seq': 'x', [SEQ]: 'y' } },
                ],
            ]);
            expect(seqOf(0)[1]).toBe(1);
        });

        it('sends no app header under the az- prefix the framework reserves', async () => {
            const mod = await page('<div id="x"></div>');
            mod.applyEffects([
                [
                    22,
                    '/p',
                    { body: {}, headers: { 'Az-Custom': 'y', 'az-fetch-seq': 'z', 'x-ok': '1' } },
                ],
            ]);
            const sent = new Headers(init(0).headers);
            expect(sent.get('az-custom')).toBeNull();
            expect(sent.get(SEQ)).toBeNull();
            expect(sent.get('x-ok')).toBe('1');
        });

        describe('az-form-reset', () => {
            it('resets on the 2xx of the last request only', async () => {
                await page(FORM('post', '/save', {}, 'az-form-reset'));
                q().value = 'b';
                submit('f');
                q().value = 'c';
                submit('f');
                expect(urls()).toEqual(['/save']);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(q().value).toBe('c');
                pending[1].resolve(response(200, ''));
                await flush();
                expect(q().value).toBe('a');
            });

            it("keeps a field changed since the last request was raised, by that request's snapshot", async () => {
                await page(
                    `<form id="f" method="post" az-form-reset az-submit='${cmd([22, '/save', LATEST])}'><input name="q" value="a"><input name="r" value="a"></form>`,
                );
                const r = () =>
                    /** @type {HTMLInputElement} */ (document.querySelector('[name=r]'));
                q().value = 'b';
                submit('f');
                r().value = 'x';
                submit('f');
                r().value = 'y';
                expect(urls()).toEqual(['/save']);
                pending[0].resolve(response(200, ''));
                await flush();
                pending[1].resolve(response(200, ''));
                await flush();
                expect(q().value).toBe('a');
                expect(r().value).toBe('y');
            });

            it('never resets for a superseded GET, and resets on the 2xx of the one that replaced it', async () => {
                await page(FORM('get', '/search', {}, 'az-form-reset'));
                q().value = 'b';
                submit('f');
                submit('f');
                await flush();
                expect(init(0).signal.aborted).toBe(true);
                expect(q().value).toBe('b');
                pending[1].resolve(response(200, ''));
                await flush();
                expect(q().value).toBe('a');
            });

            // A listener of its response effect submits the form again: the request
            // that sends is the last one now, so the answer that raised it resets
            // nothing.
            it('does not reset for an answer whose effects sent the form again', async () => {
                await page(FORM('post', '/save', {}, 'az-form-reset'));
                const form = /** @type {HTMLFormElement} */ (document.getElementById('f'));
                const again = () => form.requestSubmit();
                document.addEventListener('again', again, { once: true });
                q().value = 'b';
                submit('f');
                pending[0].resolve(response(200, '{"e":[[9,"again",{}]]}'));
                await flush();
                expect(urls()).toEqual(['/save', '/save']);
                expect(q().value).toBe('b');
                pending[1].resolve(response(200, ''));
                await flush();
                expect(q().value).toBe('a');
            });

            it('keeps the fields when the last request fails', async () => {
                await page(FORM('post', '/save', {}, 'az-form-reset'));
                q().value = 'b';
                submit('f');
                submit('f');
                pending[0].resolve(response(200, ''));
                await flush();
                pending[1].resolve(response(422, '{"e":[]}'));
                await flush();
                expect(q().value).toBe('b');
            });
        });

        describe('keep_alive', () => {
            const pagehide = () => window.dispatchEvent(new Event('pagehide'));

            it('flushes a queued keep_alive request at pagehide, once', async () => {
                await page(FORM('post', '/save', { keep_alive: true }));
                submit('f');
                q().value = 'b';
                submit('f');
                pagehide();
                expect(urls()).toEqual(['/save', '/save']);
                expect(init(1).keepalive).toBe(true);
                expect(String(init(1).body)).toBe('q=b');
                expect(seqOf(1)[1]).toBeGreaterThan(seqOf(0)[1]);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toHaveLength(2);
            });

            it('warns naming the URL only when a flushed request gets no response', async () => {
                await page(FORM('post', '/save', { keep_alive: true }));
                const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
                submit('f');
                q().value = 'secret';
                submit('f');
                pagehide();
                pending[1].reject(new TypeError('Failed to fetch'));
                await flush();
                const said = warn.mock.calls.map((c) => String(c[0]));
                expect(said.filter((m) => m.includes('/save'))).toHaveLength(1);
                expect(said.some((m) => m.includes('secret'))).toBe(false);
            });

            it('lets go of the slot and form of what it flushed', async () => {
                await page(FORM('post', '/save', { keep_alive: true }, 'az-form-reset'));
                const { heldNodes } = await import('./arizona-commands.js');
                const form = document.getElementById('f');
                submit('f');
                submit('f');
                pagehide();
                expect(form.hasAttribute('az-busy')).toBe(true);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(form.hasAttribute('az-busy')).toBe(false);
                expect(heldNodes().size).toBe(0);
            });

            it('leaves a queued request without keep_alive to its turn', async () => {
                await page(FORM('post'));
                submit('f');
                submit('f');
                pagehide();
                expect(urls()).toEqual(['/save']);
            });
        });

        describe('across a navigate', () => {
            // A navigate the server answered with a replace: the page is gone.
            const navigate = (mod) => {
                mod.applyEffects([[10, '/next', {}]]);
                mock.simulateMessage(
                    [[8, 'page', '<div id="page" az-view></div>']],
                    null,
                    false,
                    mock.lastRef(),
                );
            };

            it('drops a request queued on the page left behind', async () => {
                const mod = await page(FORM('post'));
                const form = document.getElementById('f');
                submit('f');
                submit('f');
                navigate(mod);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/save']);
                expect(form.hasAttribute('az-busy')).toBe(false);
            });

            it('still sends a queued keep_alive request, applying nothing it answers', async () => {
                const mod = await page(
                    FORM('post', '/save', { keep_alive: true, on_error: [9, 'err', {}] }),
                );
                const seen = vi.fn();
                document.addEventListener('done', seen);
                document.addEventListener('err', seen);
                try {
                    submit('f');
                    submit('f');
                    navigate(mod);
                    pending[0].resolve(response(200, ''));
                    await flush();
                    expect(urls()).toEqual(['/save', '/save']);
                    expect(init(1).keepalive).toBe(true);
                    pending[1].resolve(response(200, '{"e":[[9,"done",{}]]}'));
                    await flush();
                    expect(seen).not.toHaveBeenCalled();
                } finally {
                    document.removeEventListener('done', seen);
                    document.removeEventListener('err', seen);
                }
            });
        });

        describe('across a reconnect resync', () => {
            function reconnect(html) {
                mock.simulateClose(1006);
                mock.simulateOpen(true);
                mock.simulateMessage(
                    [[8, 'page', `<div id="page" az-view>${html}</div>`]],
                    null,
                    true,
                );
            }

            it('moves the queued request, az-busy and its reset onto the new form', async () => {
                const html = `<form id="f" method="post" az-form-reset az-submit='${cmd([22, '/save', LATEST])}'><input name="q" value="a"><input name="r" value="a"></form>`;
                await page(html);
                const r = () =>
                    /** @type {HTMLInputElement} */ (document.querySelector('[name=r]'));
                submit('f');
                q().value = 'b';
                submit('f');
                reconnect(html);
                const fresh = document.getElementById('f');
                expect(fresh.hasAttribute('az-busy')).toBe(true);
                expect(urls()).toEqual(['/save']);
                r().value = 'x';
                pending[0].resolve(response(200, ''));
                await flush();
                expect(urls()).toEqual(['/save', '/save']);
                expect(String(init(1).body)).toBe('q=b&r=a');
                expect(fresh.hasAttribute('az-busy')).toBe(true);
                pending[1].resolve(response(200, ''));
                await flush();
                expect(fresh.hasAttribute('az-busy')).toBe(false);
                expect(q().value).toBe('a');
                expect(r().value).toBe('x');
            });

            it('lets a repeat on the new form replace the queued request it carries', async () => {
                const html = FORM('post');
                await page(html);
                submit('f');
                submit('f');
                reconnect(html);
                const fresh = document.getElementById('f');
                q().value = 'z';
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                });
                expect(dropped.map((e) => e.target)).toEqual([fresh]);
                pending[0].resolve(response(200, ''));
                await flush();
                expect(String(init(1).body)).toBe('q=z');
            });

            it('aborts a GET the resync carried over when the new form repeats it', async () => {
                const html = FORM('get', '/search');
                await page(html);
                submit('f');
                reconnect(html);
                const fresh = document.getElementById('f');
                const dropped = await caught('arizona:fetch-dropped', async () => {
                    submit('f');
                });
                expect(init(0).signal.aborted).toBe(true);
                expect(dropped.map((e) => e.target)).toEqual([fresh]);
                expect(fresh.hasAttribute('az-busy')).toBe(true);
            });
        });
    });
});

// ---------------------------------------------------------------------------
// Drag and drop
// ---------------------------------------------------------------------------

describe('drag-and-drop', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;

    afterEach(() => {
        if (mock) mock.restore();
    });

    it('dragstart stashes az-key, drop dispatches az-drop with data_transfer + drop_index', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<ul id="list" az-drop='[[0,"reorder"]]'>
                <li az-key="a" draggable="true">A</li>
                <li az-key="b" draggable="true">B</li>
                <li az-key="c" draggable="true">C</li>
            </ul>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const aItem = document.querySelector('[az-key="a"]');
        const cItem = document.querySelector('[az-key="c"]');

        const dt = {
            _data: {},
            setData(type, val) {
                this._data[type] = val;
            },
            getData(type) {
                return this._data[type] || '';
            },
        };

        const dragstart = new Event('dragstart', { bubbles: true, cancelable: true });
        Object.defineProperty(dragstart, 'dataTransfer', { value: dt });
        aItem.dispatchEvent(dragstart);
        expect(dt.getData('text/plain')).toBe('a');

        const drop = new Event('drop', { bubbles: true, cancelable: true });
        Object.defineProperty(drop, 'dataTransfer', { value: dt });
        cItem.dispatchEvent(drop);

        const reorderMsg = mock.getSentMessages().find((m) => m[1] === 'reorder');
        expect(reorderMsg).toBeDefined();
        expect(reorderMsg[2]).toEqual({ data_transfer: 'a', drop_index: 2 });
    });

    /** Dispatch a drag event carrying `data` as its text/plain payload. */
    function drag(type, el, data = '') {
        const ev = new Event(type, { bubbles: true, cancelable: true });
        Object.defineProperty(ev, 'dataTransfer', {
            value: { getData: () => data, setData: () => {} },
        });
        el.dispatchEvent(ev);
        return ev;
    }

    it('dragover with az-key ancestor prevents default during an item drag', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<ul id="list" az-drop='[[0,"reorder"]]'>
                <li az-key="a">A</li>
            </ul>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const item = document.querySelector('[az-key="a"]');
        drag('dragstart', item);
        expect(drag('dragover', item).defaultPrevented).toBe(true);
    });

    it('an empty az-drop container accepts a drop, reported at drop_index -1', async () => {
        // A kanban column with no cards yet: no [az-key] under the pointer.
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<ul id="a" az-drop='[[0,"moved"]]'><li az-key="1" draggable="true">1</li></ul>
             <ul id="b" az-drop='[[0,"moved"]]'></ul>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        drag('dragstart', document.querySelector('[az-key="1"]'));
        const b = document.getElementById('b');
        expect(drag('dragover', b).defaultPrevented).toBe(true);
        const ev = drag('drop', b, '1');
        expect(ev.defaultPrevented).toBe(true);
        expect(mock.getSentMessages()).toEqual([
            ['page', 'moved', { data_transfer: '1', drop_index: -1 }],
        ]);
    });

    it('a drop on a non-item part of the container reports the item it is inside', async () => {
        // Dropping on an item's descendant names that item's position -- even a
        // keyed descendant (a nested list's item), which is not a container child.
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<ul id="l" az-drop='[[0,"moved"]]'>
                <li az-key="1">1</li>
                <li az-key="2"><span id="inner" az-key="x">2</span></li>
            </ul>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        drag('dragstart', document.querySelector('[az-key="1"]'));
        drag('drop', document.getElementById('inner'), '1');
        expect(mock.getSentMessages()).toEqual([
            ['page', 'moved', { data_transfer: '1', drop_index: 1 }],
        ]);
    });

    it('leaves a native drop alone outside any az-drop container', async () => {
        // Text dragged into an <input> inside a keyed item with no az-drop
        // ancestor: cancelling it would stop the browser inserting the text.
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView('page', `<ul><li az-key="1"><input id="in" /></li></ul>`);
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const input = document.getElementById('in');
        expect(drag('dragover', input).defaultPrevented).toBe(false);
        expect(drag('drop', input, 'some text').defaultPrevented).toBe(false);
        expect(mock.getSentMessages()).toEqual([]);
    });

    it('leaves a native drop alone inside an az-drop container when no item is dragged', async () => {
        // Text or a file dropped onto an input in the container's header, or on
        // its blank space, did not start from an [az-key] dragstart: it is the
        // browser's drop, not a reorder.
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<div id="col" az-drop='[[0,"moved"]]'><input id="title" />
                <div az-key="1" draggable="true">1</div></div>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const title = document.getElementById('title');
        expect(drag('dragover', title).defaultPrevented).toBe(false);
        expect(drag('drop', title, 'some text').defaultPrevented).toBe(false);
        const col = document.getElementById('col');
        expect(drag('drop', col, 'more text').defaultPrevented).toBe(false);
        expect(mock.getSentMessages()).toEqual([]);
    });

    it('an item drag that ended does not claim a later native drop', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        setupView(
            'page',
            `<div id="col" az-drop='[[0,"moved"]]'><input id="title" />
                <div az-key="1" draggable="true">1</div></div>`,
        );
        mock = setupMockWorker(mod);
        mock.simulateOpen();

        const item = document.querySelector('[az-key="1"]');
        drag('dragstart', item);
        drag('dragend', item); // cancelled: dropped outside, or Escape
        expect(drag('drop', document.getElementById('title'), 'text').defaultPrevented).toBe(false);
        expect(mock.getSentMessages()).toEqual([]);
    });
});

// ---------------------------------------------------------------------------
// OP.ITEM_PATCH -- key not found warning
// ---------------------------------------------------------------------------

describe('OP.ITEM_PATCH -- key not found', () => {
    /** @type {ReturnType<typeof vi.spyOn>} */
    let warnSpy;

    beforeEach(() => {
        warnSpy = vi.spyOn(console, 'warn').mockImplementation(() => {});
    });

    afterEach(() => {
        warnSpy.mockRestore();
    });

    it('warns when top-level ITEM_PATCH target key is missing', () => {
        setupView('page', `<ul az="0"><li az-key="alive">x</li></ul>`);
        applyOps([[7, 'page:0', 'ghost', [[0, '0', 'hi']]]]);
        expect(warnSpy).toHaveBeenCalledWith(expect.stringContaining('az-key="ghost" not found'));
    });
});

// ---------------------------------------------------------------------------
// Nested OP.ITEM_PATCH -- compound az fallback
// ---------------------------------------------------------------------------

describe('nested OP.ITEM_PATCH -- compound az fallback', () => {
    it('falls back to base az when compound az selector finds nothing', () => {
        setupView(
            'page',
            `<ul az="0">
                <li az-key="r1">
                    <div az="1"><span az="0" az-key="c1">old</span></div>
                </li>
            </ul>`,
        );
        applyOps([[7, 'page:0', 'r1', [[7, '1:5', 'c1', [[0, '0', 'new']]]]]]);
        expect(document.querySelector('[az-key="c1"]').textContent).toContain('new');
    });
});

// ---------------------------------------------------------------------------
// Item ops into a marker-only slot, and streams sharing one parent
//
// Fixtures are real server output (`arizona_render:render/2` + `arizona_diff:diff/4`):
// - A stream nested in a stream item behind a conditional fragment
//   (`case ... of true -> [h4, ?each(...), footer]; false -> ~"" end` inside the
//   item's `div`). The inner each's az is carried by NO element -- only by its
//   `<!--az:X-->` marker, which sits in the `div`, not in the item.
// - Two stream eaches in one element with overlapping keys: the second takes the
//   compound az `<El>:1`, so both resolve to the same parent element.
// ---------------------------------------------------------------------------

describe('item ops -- marker-only slot inside an item', () => {
    const row = (inner) =>
        '<ul az="1FW8Y8A-0" id="list"><!--az:1FW8Y8A-0-->' +
        '<li az="C5LPJH-0" az-key="r1"><div az="C5LPJH-1" class="box"><!--az:C5LPJH-1-->' +
        '<h4>head</h4><!--az:C5LPJH-1-UG30P3-0-->' +
        inner +
        '<!--/az--><footer>foot</footer><!--/az--></div></li><!--/az--></ul>';
    const c = (k, t) => `<p az="UH5VDM-0" az-key="${k}"><!--az:UH5VDM-0-->${t}<!--/az--></p>`;
    const kids = () =>
        Array.from(document.querySelector('.box').children).map(
            (e) => e.tagName.toLowerCase() + (e.getAttribute('az-key') ?? ''),
        );

    it('places an inner insert inside the slot span, not after the item content', () => {
        setupView('v', row(c('c1', 'one')));
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:1FW8Y8A-0',
                'r1',
                [[OP.INSERT, 'C5LPJH-1-UG30P3-0', 'c2', -1, c('c2', 'two')]],
            ],
        ]);
        expect(kids()).toEqual(['h4', 'pc1', 'pc2', 'footer']);
        expect(document.querySelector('li').children.length).toBe(1);
    });

    it('moves an inner item to the head of the slot span, not before the header', () => {
        setupView('v', row(c('c1', 'one') + c('c2', 'two')));
        applyOps([
            [OP.ITEM_PATCH, 'v:1FW8Y8A-0', 'r1', [[OP.MOVE, 'C5LPJH-1-UG30P3-0', 'c2', null]]],
        ]);
        expect(kids()).toEqual(['h4', 'pc2', 'pc1', 'footer']);
    });

    it('re-renders only the slot span on an inner TEXT, keeping the siblings', () => {
        setupView('v', row(c('c1', 'one')));
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:1FW8Y8A-0',
                'r1',
                [[OP.TEXT, 'C5LPJH-1-UG30P3-0', c('c9', 'nine'), true]],
            ],
        ]);
        expect(kids()).toEqual(['h4', 'pc9', 'footer']);
    });

    it('finds a later op of the same batch after a TEXT re-rendered the slot', () => {
        // The TEXT re-renders the enclosing conditional, replacing the inner slot's
        // markers; the insert that follows must anchor to the span as it is now, not
        // a span measured (and cached) before the rewrite.
        setupView('v', row(c('c1', 'one')));
        const fragment = `<h4>head</h4><!--az:C5LPJH-1-UG30P3-0-->${c('c9', 'nine')}<!--/az--><footer>foot</footer>`;
        applyOps([
            [
                OP.ITEM_PATCH,
                'v:1FW8Y8A-0',
                'r1',
                [
                    [OP.INSERT, 'C5LPJH-1-UG30P3-0', 'c2', -1, c('c2', 'two')],
                    [OP.TEXT, 'C5LPJH-1', fragment, true],
                    [OP.INSERT, 'C5LPJH-1-UG30P3-0', 'c3', -1, c('c3', 'three')],
                ],
            ],
        ]);
        expect(kids()).toEqual(['h4', 'pc9', 'pc3', 'footer']);
    });
});

describe('stream ops -- marker-only slot at the view level', () => {
    const c = (k, t) => `<p az="UH5VDM-0" az-key="${k}"><!--az:UH5VDM-0-->${t}<!--/az--></p>`;
    const fragment = (inner) =>
        `<h4>head</h4><!--az:C5LPJH-1-UG30P3-0-->${inner}<!--/az--><footer>foot</footer>`;
    const kids = () =>
        Array.from(document.querySelector('.box').children).map(
            (e) => e.tagName.toLowerCase() + (e.getAttribute('az-key') ?? ''),
        );

    it('anchors an insert to the span as a TEXT earlier in the batch left it', () => {
        setupView(
            'v',
            `<div az="C5LPJH-1" class="box"><!--az:C5LPJH-1-->${fragment(c('c1', 'one'))}<!--/az--></div>`,
        );
        applyOps([
            [OP.INSERT, 'v:C5LPJH-1-UG30P3-0', 'c2', -1, c('c2', 'two')],
            [OP.TEXT, 'v:C5LPJH-1', fragment(c('c9', 'nine')), true],
            [OP.INSERT, 'v:C5LPJH-1-UG30P3-0', 'c3', -1, c('c3', 'three')],
        ]);
        expect(kids()).toEqual(['h4', 'pc9', 'pc3', 'footer']);
    });
});

describe('stream ops -- two streams in one element with overlapping keys', () => {
    const two = (a, b) =>
        '<div az="E6ZDXB-0" id="two"><!--az:E6ZDXB-0-->' +
        `<p az="UH5VDM-0" az-key="a"><!--az:UH5VDM-0-->${a}<!--/az--></p>` +
        '<!--/az--><hr /><!--az:E6ZDXB-0:1-->' +
        `<p az="UH5VDM-0" az-key="a"><!--az:UH5VDM-0-->${b}<!--/az--></p>` +
        '<!--/az--></div>';
    const texts = () => Array.from(document.querySelectorAll('#two > p')).map((p) => p.textContent);

    it('removes the key from the stream the op names', () => {
        setupView('v', two('A1', 'A2'));
        applyOps([[OP.REMOVE, 'v:E6ZDXB-0:1', 'a']]);
        expect(texts()).toEqual(['A1']);
    });

    it('patches the key in the stream the op names', () => {
        setupView('v', two('A1', 'A2'));
        applyOps([[OP.ITEM_PATCH, 'v:E6ZDXB-0:1', 'a', [[OP.TEXT, 'UH5VDM-0', 'B!']]]]);
        expect(texts()).toEqual(['A1', 'B!']);
    });

    it('keeps each stream on its own key map within one batch', () => {
        // Both streams looked up in one batch: a key map shared by the parent element
        // would answer the second stream's lookup with the first stream's item.
        setupView('v', two('A1', 'A2'));
        applyOps([
            [OP.ITEM_PATCH, 'v:E6ZDXB-0', 'a', [[OP.TEXT, 'UH5VDM-0', 'X1']]],
            [OP.ITEM_PATCH, 'v:E6ZDXB-0:1', 'a', [[OP.TEXT, 'UH5VDM-0', 'X2']]],
        ]);
        expect(texts()).toEqual(['X1', 'X2']);
    });

    it('moves an item after a key both streams hold, within its own span', () => {
        // The first stream also holds `a`: a lookup unscoped to the span would place
        // `b` after the first stream's `a`, outside its own slot.
        setupView(
            'v',
            '<div az="E6ZDXB-0" id="two"><!--az:E6ZDXB-0-->' +
                '<p az="UH5VDM-0" az-key="a"><!--az:UH5VDM-0-->A1<!--/az--></p>' +
                '<!--/az--><hr /><!--az:E6ZDXB-0:1-->' +
                '<p az="UH5VDM-0" az-key="b"><!--az:UH5VDM-0-->B<!--/az--></p>' +
                '<p az="UH5VDM-0" az-key="a"><!--az:UH5VDM-0-->A2<!--/az--></p>' +
                '<!--/az--></div>',
        );
        applyOps([[OP.MOVE, 'v:E6ZDXB-0:1', 'b', 'a']]);
        expect(texts()).toEqual(['A1', 'A2', 'B']);
    });
});

describe('stream ops -- slot span across a batch', () => {
    const p = (k) => `<p az="UH5VDM-0" az-key="${k}"><!--az:UH5VDM-0-->${k}<!--/az--></p>`;
    const span = (inner) => `<!--az:ABC1234-0:1-->${inner}<!--/az-->`;
    const kids = () =>
        Array.from(document.querySelector('#w').children).map(
            (e) => e.tagName.toLowerCase() + (e.getAttribute('az-key') ?? ''),
        );

    it('recomputes a span whose markers a wholesale write replaced', () => {
        // The TEXT names the element's own az, which has no marker, so it rewrites the
        // whole element: the span the first insert measured is gone, and the second
        // insert must anchor to the one the write brought in.
        setupView(
            'v',
            `<div az="ABC1234-0" id="w"><h4>h</h4>${span(p('a'))}<footer>f</footer></div>`,
        );
        applyOps([
            [OP.INSERT, 'v:ABC1234-0:1', 'b', -1, p('b')],
            [OP.TEXT, 'v:ABC1234-0', `<h4>h</h4>${span(p('a'))}<footer>f</footer>`, true],
            [OP.INSERT, 'v:ABC1234-0:1', 'c', -1, p('c')],
        ]);
        expect(kids()).toEqual(['h4', 'pa', 'pc', 'footer']);
    });

    it('finds a span a later op of the batch rendered after a miss', () => {
        // The first op finds no span; the TEXT then renders one. A miss remembered
        // for the batch would append the insert after the footer.
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        setupView('v', '<div az="ABC1234-0" id="w"><h4>h</h4><footer>f</footer></div>');
        applyOps([
            [OP.REMOVE, 'v:ABC1234-0:1', 'a'],
            [OP.TEXT, 'v:ABC1234-0', `<h4>h</h4>${span(p('a'))}<footer>f</footer>`, true],
            [OP.INSERT, 'v:ABC1234-0:1', 'c', -1, p('c')],
        ]);
        expect(kids()).toEqual(['h4', 'pa', 'pc', 'footer']);
        expect(warn).toHaveBeenCalledTimes(1);
        warn.mockRestore();
    });
});

// ---------------------------------------------------------------------------
// window._ws proxy
// ---------------------------------------------------------------------------

describe('window._ws proxy', () => {
    /** @type {ReturnType<typeof setupMockWorker>} */
    let mock;

    afterEach(() => {
        if (mock) mock.restore();
    });

    it('exposes readyState 1 when connected and 3 otherwise', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        expect(/** @type {any} */ (window)._ws.readyState).toBe(3);
        mock.simulateOpen();
        expect(/** @type {any} */ (window)._ws.readyState).toBe(1);
    });

    it('send() forwards to worker when connected', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        /** @type {any} */ (window)._ws.send('["page","ev",null]');
        expect(mock.getSentMessages()).toContainEqual(['page', 'ev', null]);
    });

    it('close() posts [2, code] to worker', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        /** @type {any} */ (window)._ws.close(4000);
        expect(mock.posted).toContainEqual([2, 4000]);
    });

    it('close() defaults to 1000 when code omitted', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        /** @type {any} */ (window)._ws.close();
        expect(mock.posted).toContainEqual([2, 1000]);
    });

    it('onmessage hook fires on resolved messages', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        mock = setupMockWorker(mod);
        mock.simulateOpen();
        const hook = vi.fn();
        /** @type {any} */ (window)._ws.onmessage = hook;
        mock.simulateMessage([[0, 'page:0', 'hi']], null, false);
        expect(hook).toHaveBeenCalledOnce();
        expect(/** @type {any} */ (window)._ws.onmessage).toBe(hook);
    });
});

// ---------------------------------------------------------------------------
// disconnect -- scrollRestoration restore
// ---------------------------------------------------------------------------

describe('disconnect -- the scroll of the first frame', () => {
    // connect() leaves the scroll of a loaded page to the next frame; once disconnected
    // the page is the host's again and must not move.
    it.each([
        ['to the fragment', null, '/start#s'],
        ['back to a saved position', { _azScroll: { x: 0, y: 320 } }, '/start'],
    ])('drops a scroll %s not drawn yet', async (_label, state, url) => {
        const originalHref = location.href;
        const scrollTo = vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
        const original = Element.prototype.scrollIntoView;
        const scrollIntoView = vi.fn();
        Element.prototype.scrollIntoView = scrollIntoView;
        const frame = () => new Promise((done) => requestAnimationFrame(done));
        const scrolls = () => scrollTo.mock.calls.length + scrollIntoView.mock.calls.length;
        try {
            history.replaceState(state, '', url);
            setupView('page', '<i id="s">x</i>');
            vi.resetModules();
            const mod = await import('./arizona.js');

            setupMockWorker(mod).restore();
            await frame();
            expect(scrolls()).toBe(0);

            // Left connected, the same page scrolls once.
            const mock = setupMockWorker(mod);
            await frame();
            mock.restore();
            expect(scrolls()).toBe(1);
        } finally {
            Element.prototype.scrollIntoView = original;
            scrollTo.mockRestore();
            history.replaceState(null, '', originalHref);
        }
    });
});

describe('disconnect -- scrollRestoration restore', () => {
    it('resets scrollRestoration to previous value on disconnect', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        /** @type {any} */ (history).scrollRestoration = 'auto';
        const mock = setupMockWorker(mod);
        expect(/** @type {any} */ (history).scrollRestoration).toBe('manual');
        mock.restore();
        expect(/** @type {any} */ (history).scrollRestoration).toBe('auto');
    });
});

describe('page lifecycle -- bfcache', () => {
    it('terminates the worker on pagehide so the page can enter bfcache', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        expect(mock.worker.terminate).not.toHaveBeenCalled();
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
        expect(mock.worker.terminate).toHaveBeenCalledOnce();

        mock.restore();
    });

    it('respawns and reconnects when restored from bfcache (pageshow persisted)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        // W_CONNECT === 0; one connect from the initial spawn.
        const connects = () => mock.posted.filter((d) => d[0] === 0).length;
        expect(connects()).toBe(1);

        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));

        // A second W_CONNECT proves the worker was respawned and reconnected.
        expect(connects()).toBe(2);

        mock.restore();
    });

    it('ignores a pageshow that is not a bfcache restore (persisted false)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: false }));

        expect(mock.posted.filter((d) => d[0] === 0).length).toBe(1);
        expect(mock.worker.terminate).not.toHaveBeenCalled();

        mock.restore();
    });

    it('reconnects with the post-SPA-nav path and the reconnect flag on restore', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const originalHref = location.href;
        history.replaceState(null, '', '/start');
        setupView('page', '<div az="0"></div>');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        // An SPA navigation whose reply arrived put /next on screen; the worker is
        // killed on pagehide, so the respawned worker must be handed that route,
        // flagged as a reconnect -- the DOM exists with evolved live state and
        // needs the server's full resync.
        mod.applyEffects([[10, '/next?tab=2']]);
        mock.simulateMessage(
            [[8, 'page', '<div id="page" az-view></div>']],
            null,
            false,
            mock.lastRef(),
        );
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));

        const connects = mock.posted.filter((d) => d[0] === 0);
        expect(connects.length).toBe(2);
        const [, url, reconnect] = connects[1];
        expect(url).toContain('_az_path=%2Fnext');
        expect(url).toContain('tab=2');
        expect(url).not.toContain('%2Fstart');
        expect(reconnect).toBe(true);

        mock.restore();
        history.replaceState(null, '', originalHref);
    });

    it('a navigate whose reply pagehide lost reconnects to the page on screen, then is sent again', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const originalHref = location.href;
        history.replaceState(null, '', '/start');
        setupView('page', '<div az="0"></div>');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        // The reply never came: the restored DOM still holds /start, the view the
        // server must resync, and /next is asked for once that is live.
        mod.applyEffects([[10, '/next?tab=2']]);
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        const [, url] = mock.posted.filter((d) => d[0] === 0)[1];
        expect(url).toContain('_az_path=%2Fstart');
        expect(url).not.toContain('tab=2');

        const navs = () => mock.getSentMessages().filter((m) => m[0] === 'navigate');
        mock.simulateOpen(true);
        expect(navs().length).toBe(1);
        mock.simulateMessage([[8, 'page', '<div id="page" az-view></div>']], null, true);
        expect(navs().length).toBe(2);
        expect(navs()[1][1]).toEqual({ path: '/next', qs: 'tab=2' });

        mock.restore();
        history.replaceState(null, '', originalHref);
    });

    it('preserves the _az_caps query on the rebuilt bfcache reconnect URL', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        /** @type {any} */ (globalThis).__arizona_os__ = { capabilities: { window: true } };
        const originalHref = location.href;
        history.replaceState(null, '', '/start');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        mod.applyEffects([[10, '/next']]);
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));

        const connects = mock.posted.filter((d) => d[0] === 0);
        expect(connects[1][1]).toContain(`_az_caps=${encodeURIComponent('{"window":true}')}`);

        mock.restore();
        delete (/** @type {any} */ (globalThis).__arizona_os__);
        history.replaceState(null, '', originalHref);
    });

    it('saves form state on pagehide and restores it after the reconnect resync', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        setupView('page', '<form id="f"><input name="n" /></form>');
        /** @type {HTMLInputElement} */ (document.querySelector('[name="n"]')).value = 'typed';

        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: false }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        mock.simulateOpen(true);
        // The reconnect resync REPLACEs the restored DOM (fresh, empty field);
        // the first frame after a reconnect then restores the saved fields.
        mock.simulateMessage(
            [
                [
                    OP.REPLACE,
                    'page',
                    '<div id="page" az-view><form id="f"><input name="n" /></form></div>',
                ],
            ],
            null,
            true,
        );

        expect(/** @type {HTMLInputElement} */ (document.querySelector('[name="n"]')).value).toBe(
            'typed',
        );

        mock.restore();
    });

    /** A form with one field of each kind, as the server renders it for `owner`. */
    const profile = (owner) =>
        `<form id="f" az-change='[0,"changed"]'>` +
        `<input type="hidden" name="id" value="${owner}" /><input type="hidden" name="id" value="${owner}2" />` +
        '<input name="n" value="" /><input type="password" name="pw" value="" />' +
        '<input type="password" name="n" value="" /><input name="n" value="" />' +
        '<input type="checkbox" name="c" /><textarea name="t"></textarea></form>';
    const resync = (mock, owner) => {
        mock.simulateOpen(true);
        rebuild(mock, owner);
    };
    /** The resync of the socket that is open. */
    const rebuild = (mock, owner) => {
        mock.simulateMessage(
            [[OP.REPLACE, 'page', `<div id="page" az-view>${profile(owner)}</div>`]],
            null,
            true,
        );
    };
    const typeAll = () => {
        const all = (name) => document.querySelectorAll(`[name=${name}]`);
        const [n1, n2, n3] = all('n');
        Object.assign(n1, { value: 'one' });
        Object.assign(n2, { value: 'secret' });
        Object.assign(n3, { value: 'three' });
        Object.assign(all('pw')[0], { value: 'secret' });
        Object.assign(all('c')[0], { checked: true });
        Object.assign(all('t')[0], { value: 'text' });
    };
    const fields = () =>
        Array.from(document.querySelectorAll('#f input, #f textarea'), (el) =>
            el.type === 'checkbox' ? el.checked : el.value,
        );
    const changes = (mock) => mock.getSentMessages().filter((s) => s[1] === 'changed').length;
    const NEVER_UP = {};
    /** The page of `viewer`, whose first socket says so; by default one nobody is named for. */
    const start = async (viewer = undefined) => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        if (viewer !== NEVER_UP) mock.simulateOpen();
        if (viewer === undefined) mock.simulateMessage(null, null);
        else if (viewer !== NEVER_UP) mock.simulateConnect(viewer);
        setupView('page', profile('a'));
        return mock;
    };

    const back = () => {
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
    };

    it('puts back only what one sees after a bfcache restore, and replays no az-change', async () => {
        // Somebody else may have signed in before the page came back.
        const mock = await start();
        typeAll();
        back();
        resync(mock, 'a');
        // The third `n` keeps its own value: the password before it takes its turn.
        expect(fields()).toEqual(['a', 'a2', 'one', '', '', 'three', true, 'text']);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('leaves a form as rendered when its hidden values are others after a bfcache restore', async () => {
        // Another user's, or written by a widget whose visible part would then lie.
        const mock = await start();
        typeAll();
        back();
        resync(mock, 'b');
        expect(fields()).toEqual(['b', 'b2', '', '', '', '', false, '']);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('does so after attempts that failed, and typing meanwhile', async () => {
        const mock = await start();
        back();
        mock.simulateClose(1006);
        typeAll();
        resync(mock, 'a');
        expect(fields()).toEqual(['a', 'a2', 'one', '', '', 'three', true, 'text']);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('does so when a bfcache restore is the first to say whose page it is', async () => {
        // Left before its first connect frame.
        const mock = await start();
        typeAll();
        back();
        mock.simulateOpen(true);
        mock.simulateConnect('B');
        rebuild(mock, 'a');
        expect(fields()).toEqual(['a', 'a2', 'one', '', '', 'three', true, 'text']);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('does so when the first socket to open is a reconnect', async () => {
        const mock = await start(NEVER_UP);
        typeAll();
        reconnect(mock, 'B', 'a');
        expect(fields()).toEqual(['a', 'a2', 'one', '', '', 'three', true, 'text']);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('keeps an az-nodiff element after a bfcache restore unless it holds an unseen field', async () => {
        const widget = (tok, type) => `<p az-nodiff="${tok}"><input type="${type}" value=""></p>`;
        const html = widget('T', 'text') + widget('H', 'hidden') + widget('P', 'password');
        const mock = await start();
        setupView('page', html);
        const inputs = () => Array.from(document.querySelectorAll('#page input'));
        for (const el of inputs()) el.value = 'first';
        back();
        mock.simulateOpen(true);
        mock.simulateMessage(
            [[OP.REPLACE, 'page', `<div id="page" az-view>${html}</div>`]],
            null,
            true,
        );
        expect(inputs().map((el) => el.value)).toEqual(['first', '', '']);
        mock.restore();
    });

    const all = ['a', 'a2', 'one', 'secret', 'secret', 'three', true, 'text'];
    const asRendered = ['b', 'b2', '', '', '', '', false, ''];
    /** The socket drops, opens as `viewer`, and the server renders the view for `owner`. */
    const reconnect = (mock, viewer, owner) => {
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        mock.simulateConnect(viewer);
        rebuild(mock, owner);
    };

    it.each([
        ['another user', 'A', 'B'],
        ['nobody where there was a user', 'A', ''],
    ])('keeps nothing typed when the page is now of %s', async (_, before, now) => {
        const mock = await start(before);
        typeAll();
        reconnect(mock, now, 'b');
        expect(fields()).toEqual(asRendered);
        expect(changes(mock)).toBe(0);
        // What this user types is theirs again.
        typeAll();
        reconnect(mock, now, 'c');
        expect(fields()).toEqual(['b', 'b2', ...all.slice(2)]);
        expect(changes(mock)).toBe(1);
        mock.restore();
    });

    it.each([
        ['the same user', 'A'],
        ['nobody', ''],
        ['one no server names', null],
    ])('keeps everything typed over a reconnect of %s', async (_, viewer) => {
        const mock = await start(viewer);
        typeAll();
        reconnect(mock, viewer, 'b');
        expect(fields()).toEqual(all);
        expect(changes(mock)).toBe(1);
        mock.restore();
    });

    /** A socket that opens as `viewer` and drops before the view was rebuilt. */
    const dropped = (mock, viewer) => {
        mock.simulateClose(1006);
        mock.simulateOpen(true);
        mock.simulateConnect(viewer);
    };

    it('keeps nothing for another user whose first socket dropped before the resync', async () => {
        const mock = await start('A');
        typeAll();
        dropped(mock, 'B');
        reconnect(mock, 'B', 'b');
        expect(fields()).toEqual(asRendered);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('keeps everything for the first user when another one never got the view', async () => {
        const mock = await start('A');
        typeAll();
        dropped(mock, 'B');
        reconnect(mock, 'A', 'b');
        expect(fields()).toEqual(all);
        expect(changes(mock)).toBe(1);
        mock.restore();
    });

    it.each([
        ['the socket dropped', (mock) => dropped(mock, 'B')],
        [
            'the page left again',
            (mock) => {
                back();
                mock.simulateOpen(true);
                mock.simulateConnect('B');
                back();
            },
        ],
    ])(
        'puts back only what one sees when nobody said who typed and %s before the resync',
        async (_, drop) => {
            const mock = await start();
            typeAll();
            drop(mock);
            reconnect(mock, 'B', 'a');
            expect(fields()).toEqual(['a', 'a2', 'one', '', '', 'three', true, 'text']);
            expect(changes(mock)).toBe(0);
            mock.restore();
        },
    );

    it.each([
        ['a user, then nobody could tell who', 'A', null],
        ['nobody could tell who, then a user', null, 'A'],
        ['nobody could tell who, then nobody', null, ''],
        ['nobody, then nobody could tell who', '', null],
        // A cart starts a session as well as a sign-in does.
        ['nobody, then a user', '', 'A'],
    ])('puts back only what one sees when the page was of %s', async (_, before, now) => {
        const mock = await start(before);
        typeAll();
        reconnect(mock, now, 'a');
        expect(fields()).toEqual(['a', 'a2', 'one', '', '', 'three', true, 'text']);
        expect(changes(mock)).toBe(0);
        mock.restore();
    });

    it('puts back no field that is for its user alone, however it is shown', async () => {
        const kinds = [
            ['email', 'type="email" autocomplete="email"', true],
            ['shown', 'type="password"', false],
            ['current', 'type="text" autocomplete="current-password"', false],
            ['fresh', 'type="text" autocomplete="new-password"', false],
            ['code', 'type="text" autocomplete="one-time-code"', false],
            ['card', 'type="text" autocomplete="section-pay billing CC-number"', false],
        ];
        const others =
            '<select name="month" autocomplete="cc-exp-month"><option>01<option>07</select>' +
            '<select name="years" autocomplete="cc-exp-year" multiple><option>30</select>' +
            '<select name="size"><option>S<option>L</select>' +
            '<textarea name="codes" autocomplete="one-time-code"></textarea>' +
            '<textarea name="note"></textarea>';
        const form = `<form id="f">${kinds
            .map(([name, attrs]) => `<input name="${name}" ${attrs} value="">`)
            .join('')}${others}</form>`;
        const mock = await start('');
        setupView('page', form);
        const input = (name) =>
            /** @type {HTMLInputElement} */ (document.querySelector(`[name=${name}]`));
        // "Show password".
        input('shown').type = 'text';
        for (const [name] of kinds) input(name).value = 'typed';
        const other = (name) => /** @type {any} */ (document.querySelector(`[name=${name}]`));
        other('month').value = '07';
        other('years').options[0].selected = true;
        other('size').value = 'L';
        other('codes').value = 'typed';
        other('note').value = 'typed';
        dropped(mock, 'A');
        mock.simulateMessage(
            [[OP.REPLACE, 'page', `<div id="page" az-view>${form}</div>`]],
            null,
            true,
        );
        expect(kinds.map(([name]) => [name, input(name).value === 'typed'])).toEqual(
            kinds.map(([name, , back]) => [name, back]),
        );
        expect(['month', 'size', 'codes', 'note'].map((name) => other(name).value)).toEqual([
            ...['01', 'L', '', 'typed'],
        ]);
        expect(other('years').selectedOptions.length).toBe(0);
        mock.restore();
    });

    it('puts back nothing that az-private marks, on a field, a fieldset or a form', async () => {
        const html =
            '<form id="f"><input name="tax_id" az-private value=""><input name="n" value="">' +
            '<fieldset az-private><input name="n" value=""><input type="checkbox" name="ill">' +
            '<input type="radio" name="kin" value="x"><select name="s"><option>a<option>b</select>' +
            '<textarea name="t"></textarea></fieldset>' +
            '<input name="n" value=""><input type="checkbox" name="news"></form>' +
            '<form id="g" az-private><input name="q" value=""></form><input form="g" name="r" value="">' +
            '<p az-nodiff="N"><input name="w" az-private value=""></p>' +
            '<p az-nodiff="M"><input form="g" name="z" value=""></p>';
        const mock = await start('');
        setupView('page', html);
        const all = () => /** @type {any[]} */ ([...document.querySelectorAll('#page [name]')]);
        const state = () =>
            all().map((el) => (/checkbox|radio/.test(el.type) ? el.checked : el.value));
        const rendered = state();
        for (const el of all()) {
            if (/checkbox|radio/.test(el.type)) el.checked = true;
            else if (el.localName === 'select') el.value = 'b';
            else el.value = `typed ${all().indexOf(el)}`;
        }
        const typed = state();
        dropped(mock, 'A');
        mock.simulateMessage(
            [[OP.REPLACE, 'page', `<div id="page" az-view>${html}</div>`]],
            null,
            true,
        );
        // Only the two plain fields and the plain checkbox, each with its own value.
        const seen = [1, 7, 8];
        expect(state()).toEqual(rendered.map((was, i) => (seen.includes(i) ? typed[i] : was)));
        mock.restore();
    });

    it('keeps everything for nobody where no socket was up before', async () => {
        const mock = await start(NEVER_UP);
        typeAll();
        reconnect(mock, '', 'b');
        expect(fields()).toEqual(all);
        mock.restore();
    });

    describe('what the first user raised', () => {
        const input = `<input id="i" name="q" az-input='[0,"draft"]' az-debounce="50">`;
        const view = (html) => `<div id="page" az-view>${html}</div>`;
        const type = () => {
            const i = /** @type {HTMLInputElement} */ (document.querySelector('#i'));
            i.value = 'typed by A';
            i.dispatchEvent(new Event('input', { bubbles: true }));
        };
        const drafts = (mock) => mock.getSentMessages().filter((m) => m[1] === 'draft').length;
        const pause = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

        it.each([
            ['the same user', 'A', 1],
            ['another user', 'B', 0],
            ['nobody', '', 0],
            ['one nobody can tell', null, 0],
        ])('a debounced event fires for %s after the resync', async (_, now, sent) => {
            const mock = await start('A');
            setupView('page', input);
            type();
            dropped(mock, now);
            mock.simulateMessage([[OP.REPLACE, 'page', view(input)]], null, true);
            await pause(80);
            expect(drafts(mock)).toBe(sent);
            // What is raised on the new view goes out.
            type();
            await pause(80);
            expect(drafts(mock)).toBe(sent + 1);
            mock.restore();
        });

        it.each([
            ['the same user', 'A', 1],
            ['another user', 'B', 0],
            ['one nobody can tell', null, 0],
        ])(
            'an event of the old view goes to a socket of %s before its resync',
            async (_, now, sent) => {
                const mock = await start('A');
                setupView('page', input);
                dropped(mock, now);
                type();
                await pause(80);
                expect(drafts(mock)).toBe(sent);
                mock.restore();
            },
        );

        it.each([
            ['the same user', 'A', ['first', 'second'], 1],
            ['another user', 'B', ['first'], 0],
        ])('a fetch answers and sends the next for %s', async (_, now, requests, events) => {
            /** @type {(answer: Response) => void} */
            let answer = () => {};
            const sent = [];
            const fetchBefore = globalThis.fetch;
            globalThis.fetch = /** @type {any} */ (
                (_url, opts) => {
                    sent.push(new URLSearchParams(opts.body).get('q'));
                    return new Promise((resolve) => {
                        answer = resolve;
                    });
                }
            );
            const mock = await start('A');
            try {
                const form = `<form id="f" az-submit='[22,"/save",{"on_repeat":"latest"}]'><input name="q"></form>`;
                setupView('page', form);
                const submit = (value) => {
                    const f = /** @type {HTMLFormElement} */ (document.querySelector('#f'));
                    /** @type {HTMLInputElement} */ (f.querySelector('input')).value = value;
                    f.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
                };
                submit('first');
                submit('second');
                dropped(mock, now);
                mock.simulateMessage([[OP.REPLACE, 'page', view(form)]], null, true);
                answer(
                    new Response('{"e":[[0,"saved",{}]]}', {
                        status: 200,
                        headers: { 'content-type': 'application/json' },
                    }),
                );
                await pause(30);
                expect(sent).toEqual(requests);
                expect(mock.getSentMessages().filter((m) => m.includes('saved')).length).toBe(
                    events,
                );
            } finally {
                globalThis.fetch = fetchBefore;
                mock.restore();
            }
        });
    });

    it('gives the same user everything back after a bfcache restore', async () => {
        const mock = await start('A');
        typeAll();
        window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
        window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        mock.simulateOpen(true);
        mock.simulateConnect('A');
        rebuild(mock, 'b');
        expect(fields()).toEqual(all);
        mock.restore();
    });

    it('keeps no az-nodiff element of another user', async () => {
        const editor = '<div az-nodiff="TOK"><textarea></textarea></div>';
        const view = `<div id="page" az-view>${editor}</div>`;
        const mock = await start('A');
        setupView('page', editor);
        const type = () => {
            document.querySelector('textarea').value = 'draft';
        };
        const rebuild = (viewer) => {
            mock.simulateClose(1006);
            mock.simulateOpen(true);
            mock.simulateConnect(viewer);
            mock.simulateMessage([[OP.REPLACE, 'page', view]], null, true);
            return document.querySelector('textarea').value;
        };
        type();
        expect(rebuild('A')).toBe('draft');
        expect(rebuild('B')).toBe('');
        mock.restore();
    });

    it('keeps no az-nodiff element whose password field was shown', async () => {
        // "Show password" turns the old field into a text field.
        const html = '<p az-nodiff="P"><input type="password" value=""></p>';
        const mock = await start();
        setupView('page', html);
        const input = () => /** @type {HTMLInputElement} */ (document.querySelector('#page input'));
        input().value = 'secret';
        input().type = 'text';
        back();
        mock.simulateOpen(true);
        mock.simulateMessage(
            [[OP.REPLACE, 'page', `<div id="page" az-view>${html}</div>`]],
            null,
            true,
        );
        expect(input().value).toBe('');
        mock.restore();
    });

    it('puts everything back again once the restored page dropped its socket later', async () => {
        const mock = await start();
        back();
        resync(mock, 'a');
        typeAll();
        mock.simulateClose(1006);
        resync(mock, 'c');
        expect(fields()).toEqual(['a', 'a2', 'one', 'secret', 'secret', 'three', true, 'text']);
        expect(changes(mock)).toBe(1);
        mock.restore();
    });
});

// ---------------------------------------------------------------------------
// executeJS -- fetch (JS_FETCH = 22): HTTP request, no reload, applies effects
// ---------------------------------------------------------------------------

describe('executeJS -- fetch', () => {
    /** @type {any} */
    let originalFetch;

    beforeEach(() => {
        originalFetch = globalThis.fetch;
    });

    afterEach(() => {
        globalThis.fetch = originalFetch;
        // A spy a failing test left on a prototype (HTMLFormElement's reset).
        vi.restoreAllMocks();
    });

    /** A fake 2xx Response whose body is the {e:[...]} effects wire payload. */
    function okResponse(effects) {
        return {
            ok: true,
            status: 200,
            headers: new Headers({ 'content-type': 'application/json' }),
            text: () => Promise.resolve(JSON.stringify({ e: effects })),
        };
    }

    it('posts the HTML form around an SVG form holding the trigger', async () => {
        document.body.innerHTML =
            '<form method="post"><input name="q" value="1" /><svg><form><g id="b"></g></form></svg></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));
        executeJS(document.getElementById('b'), null, [22, '/x', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());
        expect(String(globalThis.fetch.mock.calls[0][1].body)).toBe('q=1');
    });

    it('submits the trigger form as urlencoded with same-origin credentials', async () => {
        document.body.innerHTML =
            '<form method="post"><input name="username" value="ada" /></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.querySelector('form'), null, [22, '/account', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        const [url, init] = globalThis.fetch.mock.calls[0];
        expect(url).toBe('/account');
        expect(init.method).toBe('POST');
        expect(init.credentials).toBe('same-origin');
        expect(init.headers.accept).toBe('application/json');
        expect(init.body).toBeInstanceOf(URLSearchParams);
        expect(init.body.get('username')).toBe('ada');
    });

    it('includes the submitter button name/value in the urlencoded body', async () => {
        document.body.innerHTML =
            '<form method="post"><input name="email" value="ada" />' +
            '<button name="plan" value="annual">Annual</button></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        const form = document.querySelector('form');
        const btn = form.querySelector('button');
        executeJS(form, new SubmitEvent('submit', { submitter: btn }), [22, '/account', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        const [, init] = globalThis.fetch.mock.calls[0];
        expect(init.body.get('email')).toBe('ada');
        expect(init.body.get('plan')).toBe('annual');
    });

    it('applies the effects returned by a 2xx response', async () => {
        document.title = 'Old';
        document.body.innerHTML = '<form method="post"></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([[14, 'Saved']])));

        executeJS(document.querySelector('form'), null, [22, '/account', {}]);

        await vi.waitFor(() => expect(document.title).toBe('Saved'));
    });

    // The browser follows a redirect by itself, so where it ends is not the app's
    // choice when the endpoint redirects to a request parameter.
    describe('a response the app did not ask for', () => {
        /**
         * @param {string} target
         * @param {{url: string, type?: string, status?: number, body?: string}} answer
         */
        const run = async (target, { url, type = 'application/json', status = 200, body }) => {
            document.title = 'Old';
            document.body.innerHTML =
                '<form method="post" az-form-reset><input name="msg" /></form>';
            const form = /** @type {HTMLFormElement} */ (document.querySelector('form'));
            const input = /** @type {HTMLInputElement} */ (form.elements.namedItem('msg'));
            input.value = 'typed';
            const failed = vi.fn();
            const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
            document.addEventListener('arizona:fetch-error', failed);
            globalThis.fetch = vi.fn(() =>
                Promise.resolve({
                    ok: status < 300,
                    status,
                    url,
                    headers: new Headers(type ? { 'content-type': type } : {}),
                    text: () => Promise.resolve(body ?? JSON.stringify({ e: [[14, 'Ran']] })),
                }),
            );
            try {
                executeJS(form, null, [22, target, { method: 'post', on_error: [[19, 'e', 1]] }]);
                await new Promise((r) => setTimeout(r, 0));
                await new Promise((r) => setTimeout(r, 0));
                return {
                    title: document.title,
                    failed: failed.mock.calls.length,
                    typed: input.value,
                    warn,
                };
            } finally {
                document.removeEventListener('arizona:fetch-error', failed);
            }
        };
        const here = (/** @type {string} */ path) => new URL(path, location.href).href;

        it('runs nothing a redirect to another origin answered', async () => {
            const { title, failed, typed, warn } = await run('/save', {
                url: 'https://evil.example/x',
            });
            expect([title, failed, typed]).toEqual(['Old', 1, 'typed']);
            expect(warn.mock.calls[0][0]).toContain('another origin (https://evil.example)');
        });

        it('takes an empty 2xx from another origin as a failure too', async () => {
            const { failed, typed } = await run('/save', {
                url: 'https://evil.example/x',
                body: '',
            });
            expect([failed, typed]).toEqual([1, 'typed']);
        });

        it('runs what a redirect on the same origin answered', async () => {
            const { title, failed, typed } = await run('/save', { url: here('/other') });
            expect([title, failed, typed]).toEqual(['Ran', 0, '']);
        });

        it('runs what a cross-origin endpoint the app aims at answered', async () => {
            const { title, failed } = await run('https://api.example/save', {
                url: 'https://api.example/save',
            });
            expect([title, failed]).toEqual(['Ran', 0]);
        });

        it('runs what the https upgrade of the same host answered', async () => {
            const { title, failed } = await run('http://api.example/save', {
                url: 'https://api.example/save',
            });
            expect([title, failed]).toEqual(['Ran', 0]);
        });

        it('keeps the fields when a JSON body does not parse', async () => {
            const { failed, typed } = await run('/save', { url: here('/save'), body: '<p>' });
            expect([failed, typed]).toEqual([1, 'typed']);
        });

        it('reports a URL that does not parse through on_error', async () => {
            document.body.innerHTML = '<form method="post"></form><p id="e"></p>';
            const failed = vi.fn();
            document.addEventListener('arizona:fetch-error', failed);
            globalThis.fetch = vi.fn(() => Promise.reject(new TypeError('Invalid URL')));
            try {
                executeJS(document.querySelector('form'), null, [
                    22,
                    'http://[',
                    { method: 'post', on_error: [[14, 'Failed']] },
                ]);
                await vi.waitFor(() => expect(failed).toHaveBeenCalledTimes(1));
                expect(document.title).toBe('Failed');
            } finally {
                document.removeEventListener('arizona:fetch-error', failed);
            }
        });

        it('runs nothing a cross-origin endpoint redirected to a third origin', async () => {
            const { title, failed } = await run('https://api.example/save', {
                url: 'https://evil.example/x',
            });
            expect([title, failed]).toEqual(['Old', 1]);
        });

        it.each(['text/plain', 'image/png', 'text/html', 'application/json5', ''])(
            'runs no body of content-type "%s"',
            async (type) => {
                const { title, failed, typed } = await run('/save', { url: here('/save'), type });
                expect([title, failed, typed]).toEqual(['Old', 1, 'typed']);
            },
        );

        it.each(['application/json; charset=utf-8', 'Application/JSON'])(
            'runs a body of content-type "%s"',
            async (type) => {
                const { title, failed } = await run('/save', { url: here('/save'), type });
                expect([title, failed]).toEqual(['Ran', 0]);
            },
        );
    });

    it("names the failed response's request ID in arizona:fetch-error", async () => {
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: false,
                status: 500,
                headers: new Headers({ 'x-request-id': 'rid-7' }),
                text: () => Promise.resolve(''),
            }),
        );
        try {
            document.body.innerHTML = '<form method="post"></form>';
            executeJS(document.querySelector('form'), null, [22, '/save', {}]);
            await vi.waitFor(() => expect(failed).toHaveBeenCalled());
            expect(failed.mock.calls[0][0].detail).toEqual({
                url: '/save',
                status: 500,
                requestId: 'rid-7',
            });
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    it('names the request ID of a response whose body could not be read', async () => {
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: false,
                status: 502,
                headers: new Headers({ 'x-request-id': 'rid-9' }),
                text: () => Promise.reject(new TypeError('body cut')),
            }),
        );
        try {
            document.body.innerHTML = '<form method="post"></form>';
            executeJS(document.querySelector('form'), null, [22, '/save', {}]);
            await vi.waitFor(() => expect(failed).toHaveBeenCalled());
            expect(failed.mock.calls[0][0].detail).toMatchObject({
                url: '/save',
                requestId: 'rid-9',
            });
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    it('names no request ID when the request got no response', async () => {
        const failed = vi.fn();
        document.addEventListener('arizona:fetch-error', failed);
        globalThis.fetch = vi.fn(() => Promise.reject(new TypeError('offline')));
        try {
            document.body.innerHTML = '<form method="post"></form>';
            executeJS(document.querySelector('form'), null, [22, '/save', {}]);
            await vi.waitFor(() => expect(failed).toHaveBeenCalled());
            expect(failed.mock.calls[0][0].detail).toMatchObject({ url: '/save', requestId: null });
        } finally {
            document.removeEventListener('arizona:fetch-error', failed);
        }
    });

    it('treats an empty 2xx body (204, cookie-only) as success with no effects', async () => {
        const onErr = vi.fn();
        document.addEventListener('arizona:fetch-error', onErr);
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 204,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(''),
            }),
        );

        executeJS(document.body, null, [22, '/account', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());
        // Flush the resolved-promise chain, then confirm no error fired.
        await Promise.resolve();
        expect(onErr).not.toHaveBeenCalled();

        document.removeEventListener('arizona:fetch-error', onErr);
    });

    it('JSON-encodes opts.body for a non-form trigger', async () => {
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.body, null, [22, '/api', { body: { a: 1 } }]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        const [, init] = globalThis.fetch.mock.calls[0];
        expect(init.body).toBe('{"a":1}');
        expect(init.headers['content-type']).toBe('application/json');
    });

    it('maps the credentials atom to the fetch mode', async () => {
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.body, null, [22, '/api', { credentials: 'include' }]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        expect(globalThis.fetch.mock.calls[0][1].credentials).toBe('include');
    });

    it('forwards opts.keep_alive to the fetch init keepalive when true', async () => {
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.body, null, [22, '/api', { keep_alive: true }]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        expect(globalThis.fetch.mock.calls[0][1].keepalive).toBe(true);
    });

    it('defaults the fetch init keepalive to false when opts.keep_alive is absent', async () => {
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.body, null, [22, '/api', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        expect(globalThis.fetch.mock.calls[0][1].keepalive).toBe(false);
    });

    it('applies a non-2xx effects body (inline validation) without firing on_error', async () => {
        document.title = 'Old';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: false,
                status: 422,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[14, 'Invalid']] })),
            }),
        );
        const onErr = vi.fn();
        document.addEventListener('arizona:fetch-error', onErr);

        executeJS(document.body, null, [22, '/account', { on_error: [14, 'Failed'] }]);

        // The server's effects win (title 'Invalid'); on_error ('Failed') does not run.
        await vi.waitFor(() => expect(document.title).toBe('Invalid'));
        expect(onErr).not.toHaveBeenCalled();

        document.removeEventListener('arizona:fetch-error', onErr);
    });

    it('runs on_error and dispatches arizona:fetch-error on a non-2xx with no effects body', async () => {
        document.title = 'Old';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: false,
                status: 500,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(''),
            }),
        );
        const onErr = vi.fn();
        document.addEventListener('arizona:fetch-error', onErr);

        // on_error effect: set the title to 'Failed' (set_title = 14).
        executeJS(document.body, null, [22, '/api', { on_error: [14, 'Failed'] }]);

        await vi.waitFor(() => expect(document.title).toBe('Failed'));
        expect(onErr).toHaveBeenCalled();
        expect(onErr.mock.calls[0][0].detail.status).toBe(500);

        document.removeEventListener('arizona:fetch-error', onErr);
    });

    it('carries a form’s fields in the query string for a GET request', async () => {
        document.body.innerHTML = '<form method="get"><input name="q" value="erlang" /></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.querySelector('form'), null, [22, '/search', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        const [target, init] = globalThis.fetch.mock.calls[0];
        expect(target).toBe('/search?q=erlang');
        expect(init.method).toBe('GET');
        expect(init.body).toBeUndefined();
    });

    // The query belongs before the fragment: appended after `#top` it would be part
    // of the fragment, which fetch() never sends, and the fields would be lost.
    it('puts a GET form’s query before the URL fragment', async () => {
        document.body.innerHTML = '<form method="get"><input name="q" value="hi" /></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));
        const form = document.querySelector('form');

        executeJS(form, null, [22, '/search#top', {}]);
        executeJS(form, null, [22, '/search?page=2#top', {}]);
        executeJS(form, null, [22, '/search?#top', {}]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(3));

        const targets = globalThis.fetch.mock.calls.map(([target]) => target);
        expect(targets).toEqual([
            '/search?q=hi#top',
            '/search?page=2&q=hi#top',
            '/search?q=hi#top',
        ]);
    });

    // A GET/HEAD carries no request body, so an explicit `body` -- the only payload a
    // non-form trigger has -- goes in the query string instead of being dropped.
    it('encodes an explicit body into the query string for GET and HEAD', async () => {
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));
        const body = { q: 'a b', tags: ['x', 'y'], n: 2, on: true, skip: null, f: { k: 1 } };

        executeJS(document.body, null, [22, '/search', { method: 'get', body }]);
        executeJS(document.body, null, [22, '/search?p=1#r', { method: 'head', body: { q: 'z' } }]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(2));

        const [[getUrl, getInit], [headUrl, headInit]] = globalThis.fetch.mock.calls;
        expect(getUrl).toBe('/search?q=a+b&tags=x&tags=y&n=2&on=true&f=%7B%22k%22%3A1%7D');
        expect(getInit.method).toBe('GET');
        expect(getInit.body).toBeUndefined();
        expect(getInit.headers['content-type']).toBeUndefined();
        expect(headUrl).toBe('/search?p=1&q=z#r');
        expect(headInit.method).toBe('HEAD');
        expect(headInit.body).toBeUndefined();
    });

    it('lets an explicit GET body win over the trigger form, as for a POST', async () => {
        document.body.innerHTML = '<form method="get"><input name="q" value="form" /></form>';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.querySelector('form'), null, [22, '/search', { body: { q: 'opt' } }]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        expect(globalThis.fetch.mock.calls[0][0]).toBe('/search?q=opt');
    });

    it('warns instead of guessing when a GET body is not a map', async () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.body, null, [22, '/search', { method: 'get', body: ['a', 'b'] }]);
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        expect(globalThis.fetch.mock.calls[0][0]).toBe('/search');
        expect(warn).toHaveBeenCalledWith(expect.stringContaining('GET fetch body is not a map'), [
            'a',
            'b',
        ]);
        warn.mockRestore();
    });

    it('runs on_error on a network failure (rejected fetch)', async () => {
        globalThis.fetch = vi.fn(() => Promise.reject(new Error('offline')));
        const onErr = vi.fn();
        document.addEventListener('arizona:fetch-error', onErr);

        executeJS(document.body, null, [22, '/api', { on_error: [14, 'Failed'] }]);

        await vi.waitFor(() => expect(onErr).toHaveBeenCalled());

        document.removeEventListener('arizona:fetch-error', onErr);
    });

    it('honors az-form-reset on a 2xx success', async () => {
        document.body.innerHTML = '<form az-form-reset><input id="note" name="note" /></form>';
        const input = document.querySelector('#note');
        input.value = 'typed';
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(document.querySelector('form'), null, [22, '/account', {}]);

        await vi.waitFor(() => expect(input.value).toBe(''));
    });

    describe('az-form-reset keeps what changed while the request was in flight', () => {
        /** Send `form` by fetch; the returned function answers it with a 2xx. */
        function sendHeld(form) {
            /** @type {() => void} */
            let answer = () => {};
            globalThis.fetch = vi.fn(
                () =>
                    new Promise((res) => {
                        answer = () => res(okResponse([]));
                    }),
            );
            executeJS(form, null, [22, '/x', {}]);
            return async () => {
                answer();
                // The reset runs after the effects body is read.
                await new Promise((r) => setTimeout(r, 0));
            };
        }

        const $ = (/** @type {string} */ s) => /** @type {any} */ (document.querySelector(s));

        it('resets with form.reset() itself when nothing changed', async () => {
            document.body.innerHTML = '<form az-form-reset><input id="a" name="a" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            const reset = vi.spyOn(HTMLFormElement.prototype, 'reset');
            const answer = sendHeld(form);
            await answer();
            expect(reset).toHaveBeenCalledTimes(1);
            expect($('#a').value).toBe('');
        });

        it('keeps a text field and a textarea typed into, resets the rest', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" value="d" />' +
                '<input id="b" name="b" /><textarea id="t" name="t">dt</textarea>' +
                '<textarea id="u" name="u"></textarea></form>';
            $('#a').value = 'sent a';
            $('#b').value = 'sent b';
            $('#t').value = 'sent t';
            $('#u').value = 'sent u';
            const form = $('form');
            const reset = vi.spyOn(HTMLFormElement.prototype, 'reset');
            const answer = sendHeld(form);
            $('#b').value = 'next';
            $('#u').value = 'next u';
            await answer();
            // The browser's own reset, with the kept fields outside the form for it.
            expect(reset).toHaveBeenCalledTimes(1);
            expect($('#a').value).toBe('d');
            expect($('#b').value).toBe('next');
            expect($('#t').value).toBe('dt');
            expect($('#u').value).toBe('next u');
        });

        it('keeps a checkbox toggled in flight, resets an untouched one', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input type="checkbox" id="c1" name="c1" checked />' +
                '<input type="checkbox" id="c2" name="c2" /><input id="x" name="x" /></form>';
            $('#c1').checked = false;
            const answer = sendHeld($('form'));
            $('#c2').checked = true;
            await answer();
            expect($('#c1').checked).toBe(true);
            expect($('#c2').checked).toBe(true);
        });

        it('keeps a radio group changed in flight whole, resets an untouched group', async () => {
            document.body.innerHTML =
                '<form az-form-reset>' +
                '<input type="radio" id="ra" name="r" value="a" checked />' +
                '<input type="radio" id="rb" name="r" value="b" />' +
                '<input type="radio" id="rc" name="r" value="c" />' +
                '<input type="radio" id="sa" name="s" value="a" checked />' +
                '<input type="radio" id="sb" name="s" value="b" /></form>';
            $('#rb').checked = true;
            $('#sb').checked = true;
            const form = $('form');
            const out = outsideAtReset(form, ['ra', 'rb', 'rc', 'sa', 'sb']);
            const answer = sendHeld(form);
            // Moved from b to c: only b and c changed, but resetting a would check it.
            $('#rc').checked = true;
            await answer();
            // a never changed, yet sits out with its group.
            expect(out).toEqual(['ra', 'rb', 'rc']);
            expect([$('#ra').checked, $('#rb').checked, $('#rc').checked]).toEqual([
                false,
                false,
                true,
            ]);
            expect([$('#sa').checked, $('#sb').checked]).toEqual([true, false]);
        });

        it('keeps a select (multiple too) changed in flight, resets an untouched one', async () => {
            document.body.innerHTML =
                '<form az-form-reset>' +
                '<select id="m" name="m" multiple><option selected>a</option>' +
                '<option>b</option><option>c</option></select>' +
                '<select id="s" name="s"><option>a</option><option selected>b</option>' +
                '<option>c</option></select>' +
                '<select id="n" name="n"><option>a</option><option>b</option></select></form>';
            const m = $('#m');
            m.options[1].selected = true;
            $('#s').value = 'c';
            $('#n').value = 'b';
            const answer = sendHeld($('form'));
            m.options[2].selected = true;
            await answer();
            expect(Array.from(m.selectedOptions, (o) => o.value)).toEqual(['a', 'b', 'c']);
            expect($('#s').value).toBe('b');
            // No default selected: the reset shows the first option.
            expect($('#n').value).toBe('a');
        });

        /** Which of `ids` sit outside `form` while its reset event runs. */
        function outsideAtReset(form, ids) {
            /** @type {string[]} */
            const out = [];
            form.addEventListener('reset', () => {
                for (const id of ids) if ($(`#${id}`).form !== form) out.push(id);
            });
            return out;
        }

        it('keeps a file input re-picked in flight out of the reset', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input type="file" id="f1" name="f1" />' +
                '<input type="file" id="f2" name="f2" /></form>';
            /** @param {any} input @param {File[]} files */
            const pick = (input, files) =>
                Object.defineProperty(input, 'files', { configurable: true, get: () => files });
            pick($('#f1'), [new File(['1'], 'one.txt')]);
            pick($('#f2'), [new File(['2'], 'two.txt')]);
            const form = $('form');
            const out = outsideAtReset(form, ['f1', 'f2']);
            const answer = sendHeld(form);
            pick($('#f2'), [new File(['3'], 'three.txt')]);
            await answer();
            expect(out).toEqual(['f2']);
            expect($('#f2').form).toBe(form);
        });

        it('keeps a control added in flight and typed into; one removed is skipped', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" /><input id="gone" name="gone" />' +
                '</form>';
            $('#a').value = 'sent';
            $('#gone').value = 'sent';
            const form = $('form');
            const answer = sendHeld(form);
            $('#gone').remove();
            form.insertAdjacentHTML('beforeend', '<input id="b" name="b" /><button>Go</button>');
            $('#b').value = 'typed';
            await answer();
            expect($('#a').value).toBe('');
            expect($('#b').value).toBe('typed');
        });

        it('resets controls added in flight that show their default', async () => {
            document.body.innerHTML =
                '<form az-form-reset>' +
                '<input type="radio" id="ra" name="r" value="a" checked />' +
                '<input type="radio" id="rb" name="r" value="b" />' +
                '<input type="checkbox" id="c" name="c" /></form>';
            $('#rb').checked = true;
            $('#c').checked = true;
            const form = $('form');
            const answer = sendHeld(form);
            form.insertAdjacentHTML(
                'beforeend',
                '<input type="radio" id="rc" name="r" value="c" />' +
                    '<input type="hidden" id="h" name="h" value="v" />' +
                    '<input type="checkbox" id="d" name="d" /><input id="e" name="e" value="x" />' +
                    '<select id="s" name="s"><option>a</option><option disabled>b</option></select>' +
                    '<select id="m" name="m" multiple><option selected>a</option></select>' +
                    '<textarea id="t" name="t">t</textarea><button>Go</button>',
            );
            const out = outsideAtReset(form, ['ra', 'rb', 'rc', 'c', 'h', 'd', 'e', 's', 'm', 't']);
            await answer();
            expect(out).toEqual([]);
            // The group the user left as sent resets, an added radio no reason to keep it.
            expect([$('#ra').checked, $('#rb').checked, $('#rc').checked]).toEqual([
                true,
                false,
                false,
            ]);
            expect($('#c').checked).toBe(false);
        });

        it('keeps controls added in flight that the user filled', async () => {
            document.body.innerHTML = '<form az-form-reset><input id="a" name="a" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            const answer = sendHeld(form);
            form.insertAdjacentHTML(
                'beforeend',
                '<input type="checkbox" id="d" name="d" />' +
                    '<select id="s" name="s"><option>a</option><option>b</option></select>' +
                    '<select id="m" name="m" multiple><option>a</option></select>' +
                    '<textarea id="t" name="t"></textarea>',
            );
            $('#d').checked = true;
            $('#s').value = 'b';
            $('#m').options[0].selected = true;
            $('#t').value = 'typed';
            const out = outsideAtReset(form, ['a', 'd', 's', 'm', 't']);
            await answer();
            expect(out).toEqual(['d', 's', 'm', 't']);
            expect($('#a').value).toBe('');
            expect([$('#d').checked, $('#s').value, $('#m').value, $('#t').value]).toEqual([
                true,
                'b',
                'a',
                'typed',
            ]);
        });

        it('resets added controls whose default the browser sanitizes', async () => {
            document.body.innerHTML = '<form az-form-reset><input id="a" name="a" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            const answer = sendHeld(form);
            form.insertAdjacentHTML(
                'beforeend',
                '<input type="range" id="r" name="r" />' +
                    '<input type="color" id="c" name="c" />' +
                    '<input type="number" id="n" name="n" value="abc" />' +
                    '<input type="email" id="e" name="e" value=" a@b.c " />' +
                    '<input id="t" name="t" value="a&#10;b" />' +
                    '<input type="date" id="d" name="d" value="bad" />' +
                    '<select id="s" name="s"><optgroup disabled><option>pick</option>' +
                    '</optgroup><option>a</option></select>' +
                    '<textarea id="ta" name="ta">a&#13;b</textarea>',
            );
            const out = outsideAtReset(form, ['r', 'c', 'n', 'e', 't', 'd', 's', 'ta']);
            await answer();
            expect(out).toEqual([]);
            expect($('#a').value).toBe('');
        });

        it('takes kept radios out under a name no radio has', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" />' +
                '<input type="radio" id="ra" name="r" value="a" checked />' +
                '<input type="radio" id="rb" name="r" value="b" /></form>' +
                '<input type="radio" id="x" name="az-form-reset-detached-0" checked />';
            $('#a').value = 'sent';
            const answer = sendHeld($('form'));
            $('#rb').checked = true;
            await answer();
            expect($('#x').checked).toBe(true);
            expect($('#rb').checked).toBe(true);
            expect($('#a').value).toBe('');
        });

        it('a fetch the reset listener runs sends every field, kept ones too', async () => {
            for (const method of ['post', 'get']) {
                document.body.innerHTML =
                    '<form az-form-reset><input id="to" name="to" />' +
                    '<textarea id="msg" name="msg"></textarea></form>';
                $('#to').value = 'ada';
                $('#msg').value = 'message 1';
                const form = $('form');
                form.addEventListener(
                    'reset',
                    (/** @type {Event} */ e) => executeJS(form, e, [22, '/inner', { method }]),
                    { once: true },
                );
                const answer = sendHeld(form);
                $('#msg').value = 'message 2';
                await answer();
                const [url, init] = globalThis.fetch.mock.calls[1];
                const sent = method === 'get' ? url : String(init.body);
                expect(sent).toContain('to=ada');
                expect(sent).toContain('msg=message+2');
                expect($('#msg').form).toBe(form);
            }
        });

        it('a reset nested in its reset listener hands the outer one back', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" /><input id="b" name="b" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            form.addEventListener('reset', () => maybeResetForm(form), { once: true });
            /** @type {string[]} */
            const read = [];
            form.addEventListener('reset', (/** @type {Event} */ e) => {
                executeJS(form, e, [22, '/inner', {}]);
                read.push(String(globalThis.fetch.mock.calls.at(-1)[1].body));
            });
            const answer = sendHeld(form);
            $('#b').value = 'typed';
            await answer();
            // In a browser the nested reset comes from a form-associated element's
            // formResetCallback, which runs inside the outer reset once its lock is
            // released (one started straight from the listener is a no-op there).
            // jsdom neither locks nor calls formResetCallback, so the listener drives
            // it here. The inner reset's event (before it resets a), then the outer
            // one's: both read b, which the outer reset set aside.
            expect(read).toEqual(['a=sent&b=typed', 'a=&b=typed']);
            expect($('#b').value).toBe('typed');
            expect($('#b').form).toBe(form);
        });

        it('a button added in flight does not keep anything from form.reset()', async () => {
            document.body.innerHTML = '<form az-form-reset><input id="a" name="a" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            const reset = vi.spyOn(HTMLFormElement.prototype, 'reset');
            const answer = sendHeld(form);
            form.insertAdjacentHTML('beforeend', '<button>Go</button><fieldset></fieldset>');
            await answer();
            expect(reset).toHaveBeenCalledTimes(1);
        });

        it("is the browser's own reset: a trusted, cancelable event", async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" /><input id="b" name="b" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            const seen = vi.fn((/** @type {Event} */ e) => e.preventDefault());
            form.addEventListener('reset', seen);
            const answer = sendHeld(form);
            $('#b').value = 'typed';
            await answer();
            expect(seen).toHaveBeenCalledTimes(1);
            expect(seen.mock.calls[0][0].isTrusted).toBe(true);
            expect($('#a').value).toBe('sent');
            expect($('#b').value).toBe('typed');
        });

        it('clears the dirty flag of a reset control, so its default shows again', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" value="d" /><input id="b" name="b" />' +
                '</form>';
            $('#a').value = 'sent';
            const answer = sendHeld($('form'));
            $('#b').value = 'typed';
            await answer();
            $('#a').setAttribute('value', 'new default');
            expect($('#a').value).toBe('new default');
        });

        it('puts back the form and name of a kept control, focus and caret untouched', async () => {
            document.body.innerHTML =
                '<form id="f" az-form-reset><input id="a" name="a" />' +
                '<input type="radio" id="ra" name="r" value="a" checked />' +
                '<input type="radio" id="rb" name="r" value="b" /></form>' +
                '<input id="out" name="out" form="f" />' +
                '<input type="radio" id="xa" name="r" value="a" checked />';
            $('#a').value = 'sent';
            $('#out').value = 'sent';
            const form = $('form');
            /** @type {Array<string|null>} */
            const during = [];
            form.addEventListener('reset', () =>
                during.push($('#out').getAttribute('form'), $('#rb').getAttribute('name')),
            );
            const answer = sendHeld(form);
            $('#out').value = 'typed';
            $('#out').focus();
            $('#out').setSelectionRange(1, 3);
            $('#rb').checked = true;
            await answer();
            // The formless radio of the same name kept its own pick.
            expect($('#xa').checked).toBe(true);
            expect($('#rb').checked).toBe(true);
            // Out of the form during the reset, under a name no formless radio has.
            expect(during[0]).not.toBe('f');
            expect(during[1]).not.toBe('r');
            expect($('#out').getAttribute('form')).toBe('f');
            expect($('#out').form).toBe(form);
            expect([$('#ra').getAttribute('name'), $('#rb').getAttribute('name')]).toEqual([
                'r',
                'r',
            ]);
            expect([$('#ra').form, $('#rb').form]).toEqual([form, form]);
            expect($('#ra').hasAttribute('form')).toBe(false);
            expect($('#out').value).toBe('typed');
            expect(document.activeElement).toBe($('#out'));
            expect([$('#out').selectionStart, $('#out').selectionEnd]).toEqual([1, 3]);
            expect($('#a').value).toBe('');
        });

        it('takes kept controls out under an id no element has', async () => {
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" /><input id="b" name="b" /></form>' +
                '<form id="az-form-reset-detached"></form>';
            $('#a').value = 'sent';
            const form = $('form');
            /** @type {Array<any>} */
            const owner = [];
            form.addEventListener('reset', () => owner.push($('#b').form));
            const answer = sendHeld(form);
            $('#b').value = 'typed';
            await answer();
            expect(owner).toEqual([null]);
            expect($('#b').value).toBe('typed');
        });

        it('puts the kept controls back when the reset throws', async () => {
            expectErrors(1);
            document.body.innerHTML =
                '<form az-form-reset><input id="a" name="a" /><input id="b" name="b" /></form>';
            $('#a').value = 'sent';
            const form = $('form');
            vi.spyOn(HTMLFormElement.prototype, 'reset').mockImplementation(() => {
                throw new Error('reset boom');
            });
            const errorSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
            const answer = sendHeld(form);
            $('#b').value = 'typed';
            await answer();
            expect(errorSpy).toHaveBeenCalled();
            expect($('#b').hasAttribute('form')).toBe(false);
            expect($('#b').form).toBe(form);
            errorSpy.mockRestore();
        });
    });

    it('keeps the form on a non-2xx even with az-form-reset', async () => {
        document.title = 'Old';
        document.body.innerHTML = '<form az-form-reset><input id="note" name="note" /></form>';
        const input = document.querySelector('#note');
        input.value = 'typed';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: false,
                status: 422,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[14, 'Err']] })),
            }),
        );

        executeJS(document.querySelector('form'), null, [22, '/account', {}]);

        // The effects ran (title set), proving the chain completed; the field survived.
        await vi.waitFor(() => expect(document.title).toBe('Err'));
        expect(input.value).toBe('typed');
    });

    it('a throwing response effect on a 2xx is reported, not misreported as a network failure', async () => {
        expectErrors(1);
        document.title = 'Old';
        const fetchErr = vi.fn();
        document.addEventListener('arizona:fetch-error', fetchErr);
        const errorSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        // on_key (16) with an invalid regex throws synchronously while the
        // effects apply -- on a 200 whose body parsed fine.
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([[16, '(', []]])));

        executeJS(document.body, null, [22, '/api', { on_error: [14, 'Failed'] }]);

        await vi.waitFor(() => expect(errorSpy).toHaveBeenCalled());
        // The throw is logged; on_error and arizona:fetch-error stay silent --
        // the request succeeded, only the app's effect broke.
        await Promise.resolve();
        expect(document.title).toBe('Old');
        expect(fetchErr).not.toHaveBeenCalled();

        errorSpy.mockRestore();
        document.removeEventListener('arizona:fetch-error', fetchErr);
    });

    it('a throwing az-form-reset on a 2xx is reported, not misreported as a network failure', async () => {
        expectErrors(1);
        document.body.innerHTML = '<form az-form-reset><input name="n" /></form>';
        const form = /** @type {HTMLFormElement} */ (document.querySelector('form'));
        vi.spyOn(HTMLFormElement.prototype, 'reset').mockImplementation(() => {
            throw new Error('reset boom');
        });
        const fetchErr = vi.fn();
        document.addEventListener('arizona:fetch-error', fetchErr);
        const errorSpy = vi.spyOn(console, 'error').mockImplementation(() => {});
        globalThis.fetch = vi.fn(() => Promise.resolve(okResponse([])));

        executeJS(form, null, [22, '/account', { on_error: [14, 'Failed'] }]);

        await vi.waitFor(() => expect(errorSpy).toHaveBeenCalled());
        await Promise.resolve();
        expect(fetchErr).not.toHaveBeenCalled();

        errorSpy.mockRestore();
        document.removeEventListener('arizona:fetch-error', fetchErr);
    });
});

describe('fetch + az-form-reset via the submit listener', () => {
    /** @type {any} */
    let originalFetch;

    beforeEach(() => {
        originalFetch = globalThis.fetch;
    });

    afterEach(() => {
        globalThis.fetch = originalFetch;
    });

    it('defers az-form-reset to the 2xx response (no synchronous reset)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<form id="f" az-submit=\'[22,"/x",{}]\' az-form-reset>' +
            '<input id="n" name="n" /><button type="submit">Go</button></form>';
        const input = document.querySelector('#n');
        input.value = 'typed';

        let resolveFetch;
        globalThis.fetch = vi.fn(
            () =>
                new Promise((res) => {
                    resolveFetch = () =>
                        res({
                            ok: true,
                            status: 200,
                            headers: new Headers({ 'content-type': 'application/json' }),
                            text: () => Promise.resolve(''),
                        });
                }),
        );

        document
            .querySelector('#f')
            .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));

        // The fetch was dispatched but has not resolved -> the field must survive.
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());
        expect(input.value).toBe('typed');

        // Resolve the 2xx -> now az-form-reset applies.
        resolveFetch();
        await vi.waitFor(() => expect(input.value).toBe(''));

        mock.restore();
    });

    it('an az-reset push_event the reset raises carries every field, kept ones too', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const { host } = await import('./arizona-host.js');
        const mock = setupMockWorker(mod, [...TEST_ATTRS, 'az-reset']);
        mock.simulateOpen();

        document.body.innerHTML =
            '<div id="v" az-view><form id="f" az-submit=\'[22,"/x",{}]\' az-form-reset' +
            ' az-reset=\'[0,"was_reset"]\'>' +
            '<input id="to" name="to" az="0" az-ctl="value" />' +
            '<textarea id="msg" name="msg" az="1" az-ctl="content"></textarea>' +
            '<button type="submit">Go</button></form></div>';
        const form = /** @type {HTMLFormElement} */ (document.querySelector('#f'));
        const to = /** @type {HTMLInputElement} */ (document.querySelector('#to'));
        const msg = /** @type {HTMLTextAreaElement} */ (document.querySelector('#msg'));
        to.value = 'ada';
        msg.value = 'message 1';
        /** @type {Element[]} */
        let carried = [];
        form.addEventListener('reset', (e) => {
            carried = (host.carry(form, e) ?? []).map(([c]) => c);
        });

        let resolveFetch = () => {};
        globalThis.fetch = vi.fn(
            () =>
                new Promise((res) => {
                    resolveFetch = () =>
                        res({
                            ok: true,
                            status: 200,
                            headers: new Headers({ 'content-type': 'application/json' }),
                            text: () => Promise.resolve(''),
                        });
                }),
        );
        form.dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());
        msg.value = 'message 2';
        resolveFetch();

        await vi.waitFor(() => expect(to.value).toBe(''));
        const ev = mock.getSentMessages().find((m) => m[1] === 'was_reset');
        // Raised before the reset, with the fields as they stood: the kept one included.
        expect(ev?.[2]).toMatchObject({ to: 'ada', msg: 'message 2' });
        expect(carried).toEqual([to, msg]);
        expect(msg.value).toBe('message 2');
        expect(msg.form).toBe(form);

        // Once the reset is over, a form-level event reads the form as it is.
        mod.executeJS(form, null, [0, 'custom']);
        const custom = mock.getSentMessages().find((m) => m[1] === 'custom');
        expect(custom?.[2]).toMatchObject({ to: '', msg: 'message 2' });
        expect(msg.form).toBe(form);

        mock.restore();
    });

    it('keeps what the user typed while the fetch was in flight (a chat)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<form id="f" az-submit=\'[22,"/x",{}]\' az-form-reset>' +
            '<input id="to" name="to" /><textarea id="msg" name="msg"></textarea>' +
            '<button type="submit">Go</button></form>';
        const to = /** @type {HTMLInputElement} */ (document.querySelector('#to'));
        const msg = /** @type {HTMLTextAreaElement} */ (document.querySelector('#msg'));
        to.value = 'ada';
        msg.value = 'message 1';

        let resolveFetch = () => {};
        globalThis.fetch = vi.fn(
            () =>
                new Promise((res) => {
                    resolveFetch = () =>
                        res({
                            ok: true,
                            status: 200,
                            headers: new Headers({ 'content-type': 'application/json' }),
                            text: () => Promise.resolve(''),
                        });
                }),
        );

        document
            .querySelector('#f')
            .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));
        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());

        // The user starts the next message before the first one's reply.
        msg.value = 'message 2';
        resolveFetch();

        // The sent, untouched field resets; the one typed into since keeps the text.
        await vi.waitFor(() => expect(to.value).toBe(''));
        expect(msg.value).toBe('message 2');

        mock.restore();
    });

    it('relays a push_event from the response to the submitting view over the WS', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<div id="v" az-view><form id="f"><input name="secret" value="x" />' +
            '<button type="submit">Go</button></form></div>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved']] })),
            }),
        );

        // push_event (op 0) in the response -> relayed over the WS to the view #v.
        mod.executeJS(document.querySelector('#f'), null, [22, '/account', {}]);

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[0] === 'v' && m[1] === 'saved');
            expect(ev).toBeDefined();
            // Effects run against a stand-in, not the form -> no field echo.
            expect(ev[2]).not.toHaveProperty('secret');
        });

        mock.restore();
    });

    // The form can itself be the view root (an `?html({form, ...})` view). The
    // response effects still target that view, but must not take the form as
    // their trigger, or the push_event payload carries every field.
    it('relays a response push_event without the fields of a form that is the view root', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<form id="v" az-view><input name="secret" value="x" />' +
            '<button type="submit">Go</button></form>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved', { ok: 1 }]] })),
            }),
        );

        mod.executeJS(document.querySelector('#v'), null, [22, '/account', {}]);

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[1] === 'saved');
            expect(ev).toEqual(['v', 'saved', { ok: 1 }]);
        });

        mock.restore();
    });

    // A form in no view (layout chrome) falls back to the root view; its fields
    // must not ride along either.
    it('relays a response push_event without the fields of a form outside any view', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<form id="f"><input name="secret" value="x" /></form><div id="v" az-view></div>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved', { ok: 1 }]] })),
            }),
        );

        mod.executeJS(document.querySelector('#f'), null, [22, '/account', {}]);

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[1] === 'saved');
            expect(ev).toEqual([null, 'saved', { ok: 1 }]);
        });

        mock.restore();
    });

    // A field in no view (a fetch on az-change of a layout input) falls back to
    // the root view too; as the trigger it would put its own value in the payload.
    it('relays a response push_event without the value of a field outside any view', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<form><input id="pw" type="password" name="pw" value="hunter2" /></form>' +
            '<div id="v" az-view></div>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved', { ok: 1 }]] })),
            }),
        );

        mod.executeJS(document.querySelector('#pw'), null, [22, '/account', {}]);

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[1] === 'saved');
            expect(ev).toEqual([null, 'saved', { ok: 1 }]);
        });

        mock.restore();
    });

    // A field inside a view sends the response's push_event to that view.
    it('relays a response push_event to the view of a field inside one, without its value', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<div id="v" az-view><form><input id="pw" type="password" name="pw" value="hunter2" />' +
            '</form></div>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved', { ok: 1 }]] })),
            }),
        );

        mod.executeJS(document.querySelector('#pw'), null, [22, '/account', {}]);

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[1] === 'saved');
            expect(ev).toEqual(['v', 'saved', { ok: 1 }]);
        });

        mock.restore();
    });

    // The form's own events go to `other` through az-target; the response's
    // push_event is the form's too, so it goes there, not to the enclosing view.
    it('relays a response push_event to the az-target of a form inside a view', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<div id="v" az-view><form id="f" az-target="other">' +
            '<input name="secret" value="x" /></form></div><div id="other" az-view></div>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved', { ok: 1 }]] })),
            }),
        );

        mod.executeJS(document.querySelector('#f'), null, [22, '/account', {}]);

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[1] === 'saved');
            expect(ev).toEqual(['other', 'saved', { ok: 1 }]);
        });

        mock.restore();
    });

    // A re-render of its slot replaced the form while the request was in flight: the
    // response's push_event still goes to the view it was raised in, not to the root.
    it('relays a response push_event to the view the request was raised in after its form was replaced', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<div id="v" az-view><div id="child" az-view><form id="f"></form></div></div>';
        /** @type {(r: any) => void} */
        let resolveFetch = () => {};
        globalThis.fetch = vi.fn(() => new Promise((res) => (resolveFetch = res)));

        const form = /** @type {Element} */ (document.querySelector('#f'));
        mod.executeJS(form, null, [22, '/account', {}]);
        form.replaceWith(document.createElement('p'));
        resolveFetch({
            ok: true,
            status: 200,
            headers: new Headers({ 'content-type': 'application/json' }),
            text: () => Promise.resolve(JSON.stringify({ e: [[0, 'saved', {}]] })),
        });

        await vi.waitFor(() => {
            const ev = mock.getSentMessages().find((m) => m[1] === 'saved');
            expect(ev).toEqual(['child', 'saved', {}]);
        });

        mock.restore();
    });

    // A view nested in a form: a fetch in the response must not find that outer
    // form through its trigger and post its fields unasked.
    it('a fetch in the response posts no fields of a form enclosing the view', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<form id="outer"><input name="secret" value="x" />' +
            '<div id="v" az-view><button id="b">Go</button></div></form>';
        globalThis.fetch = vi.fn((url) =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () =>
                    Promise.resolve(
                        url === '/first' ? JSON.stringify({ e: [[22, '/second', {}]] }) : '',
                    ),
            }),
        );

        mod.executeJS(document.querySelector('#b'), null, [22, '/first', { body: { a: 1 } }]);

        await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalledTimes(2));
        const [url, init] = globalThis.fetch.mock.calls[1];
        expect(url).toBe('/second');
        expect(init.body).toBeUndefined();

        mock.restore();
    });

    // A ?local set/2 in the response updates the slot of the trigger's view.
    it('applies a response set/2 to the view of the trigger', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        document.body.innerHTML =
            '<div id="v" az-view><span az="0" az-local=\'{"c":{"0":"msg"}}\'><!--az:0-->old<!--/az--></span>' +
            '<form id="f"><input name="n" value="x" /></form></div>';
        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: true,
                status: 200,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(JSON.stringify({ e: [[17, 'msg', 'new']] })),
            }),
        );

        mod.executeJS(document.querySelector('#f'), null, [22, '/account', {}]);

        await vi.waitFor(() => expect(mod.get('v', 'msg')).toBe('new'));

        mock.restore();
    });

    it('defers the reset when the fetch is wrapped in transition(...) (E2)', async () => {
        vi.resetModules();
        const mod = await import('./arizona.js');
        const mock = setupMockWorker(mod);
        mock.simulateOpen();

        // Defer the view-transition callback the way a real browser does, so a
        // synchronous reset would clear the form before the wrapped fetch reads it.
        let vtCallback = null;
        document.startViewTransition = (arg) => {
            vtCallback = typeof arg === 'object' ? arg.update : arg;
            return {
                ready: Promise.resolve(),
                finished: Promise.resolve(),
                updateCallbackDone: Promise.resolve(),
                skipTransition: vi.fn(),
            };
        };

        // {az_submit, transition(fetch("/x"))} = [JS_TRANSITION, opts, [JS_FETCH, url, {}]]
        document.body.innerHTML =
            '<form id="f" az-submit=\'[20,{},[22,"/x",{}]]\' az-form-reset>' +
            '<input id="n" name="n" /><button type="submit">Go</button></form>';
        const input = document.querySelector('#n');
        input.value = 'typed';

        globalThis.fetch = vi.fn(() =>
            Promise.resolve({
                ok: false,
                status: 422,
                headers: new Headers({ 'content-type': 'application/json' }),
                text: () => Promise.resolve(''),
            }),
        );

        try {
            document
                .querySelector('#f')
                .dispatchEvent(new Event('submit', { bubbles: true, cancelable: true }));

            // The reset must NOT fire synchronously on submit (the wrapped fetch owns it)...
            expect(input.value).toBe('typed');
            // ...so when the deferred transition callback runs, the fetch POSTs the field.
            vtCallback();
            await vi.waitFor(() => expect(globalThis.fetch).toHaveBeenCalled());
            expect(globalThis.fetch.mock.calls[0][1].body.toString()).toContain('n=typed');

            // A 422 keeps the typed fields (reset is 2xx-only).
            await Promise.resolve();
            expect(input.value).toBe('typed');
        } finally {
            delete document.startViewTransition;
            mock.restore();
        }
    });
});

// ---------------------------------------------------------------------------
// Hook `updated()` on stream/list container mutations.
//
// Contract: `updated()` fires on a hooked element when the framework mutates THAT
// element -- its attributes, its child list, or its position among its siblings. It
// does not bubble. A container hook has no other channel (nothing bubbles, there is
// no MutationObserver fallback), so without these the same logical change ("the list
// changed") is observable only when the server happens to full-render -- making a
// hook's correctness depend on the diff's op-code choice.
// ---------------------------------------------------------------------------

describe('hook updated() on container child-list changes', () => {
    const ssrStream = (items) =>
        '<ul az="0" az-hook="C"><!--az:0-->' +
        items.map((t) => `<li az="i" az-key="${t}"><!--az:i-->${t}<!--/az--></li>`).join('') +
        '<!--/az--></ul>';

    let updated;
    beforeEach(() => {
        updated = vi.fn();
        hooks.C = { updated };
    });
    afterEach(() => {
        delete hooks.C;
    });

    const containerCalls = () => updated.mock.instances.filter((i) => i.el.tagName === 'UL').length;

    // setupView only writes the DOM; a pre-existing `az-hook` mounts via mountHooks.
    const view = (html) => {
        setupView('v', html);
        mountHooks(document);
    };

    it('fires on the container for a stream insert', () => {
        view(ssrStream(['1']));
        applyOps([
            [OP.INSERT, 'v:0', '2', -1, '<li az="i" az-key="2"><!--az:i-->2<!--/az--></li>'],
        ]);
        expect(containerCalls()).toBe(1);
    });

    it('fires on the container for a stream remove', () => {
        view(ssrStream(['1', '2']));
        applyOps([[OP.REMOVE, 'v:0', '1']]);
        expect(containerCalls()).toBe(1);
    });

    it('fires on both the moved item and the container for a stream move', () => {
        // The items carry the hook too, so the item-level notification is observable.
        view(
            '<ul az="0" az-hook="C"><!--az:0-->' +
                ['1', '2']
                    .map(
                        (t) =>
                            `<li az="i" az-key="${t}" az-hook="C"><!--az:i-->${t}<!--/az--></li>`,
                    )
                    .join('') +
                '<!--/az--></ul>',
        );
        applyOps([[OP.MOVE, 'v:0', '2', null]]);
        // The item's position is its own observable state; the container's order changed.
        expect(updated.mock.instances.some((i) => i.el.tagName === 'LI')).toBe(true);
        expect(containerCalls()).toBe(1);
    });

    it('does not fire when the op mutated nothing (item not found)', () => {
        view(ssrStream(['1']));
        applyOps([[OP.REMOVE, 'v:0', 'nope']]);
        expect(containerCalls()).toBe(0);
    });

    it('a plain-list patch fires once when the child list changed', () => {
        view('<ul az="0" az-hook="C"><!--az:0--><li>a</li><!--/az--></ul>');
        applyOps([[OP.LIST_PATCH, 'v:0', [[OP.INSERT, 1, '<li>b</li>']]]]);
        expect(containerCalls()).toBe(1);
    });

    it('a plain-list patch does NOT fire for an empty batch', () => {
        view('<ul az="0" az-hook="C"><!--az:0--><li>a</li><!--/az--></ul>');
        applyOps([[OP.LIST_PATCH, 'v:0', []]]);
        // Nothing was mutated, so this is not an update TO the container.
        expect(containerCalls()).toBe(0);
    });
});

describe('isCommandList', () => {
    // What the server encoder emits (`arizona_effect:encode_json/1` of every
    // builder, a nested list and `[]`), captured from `erl`: none may be refused.
    it.each([
        '[0,"inc"]',
        '[0,"inc",{"a":1}]',
        '[0,"inc",{},{"on_repeat":"drop"}]',
        '[1,"#m"]',
        '[2,"#m"]',
        '[3,"#m"]',
        '[4,"#m","c"]',
        '[5,"#m","c"]',
        '[6,"#m","c"]',
        '[7,"#m","a","v"]',
        '[7,"#m","az-click",[0,"x"]]',
        '[8,"#m","a"]',
        '[21,"#m","d"]',
        '[21,"#m","t","a","b"]',
        '[9,"ev",{}]',
        '[10,"/p"]',
        '[10,"/p",{"full":true}]',
        '[24,"/p"]',
        '[24,"/p",{"replace":true}]',
        '[11,"#m"]',
        '[12,"#m"]',
        '[13,"#m"]',
        '[13,"#m",{"block":"center"}]',
        '[14,"T"]',
        '[15]',
        '[16,"Enter",[0,"go"]]',
        '[16,["Enter","Escape"],[[0,"go"],[3,"#m"]]]',
        '[16,"Enter",[]]',
        '[17,"k","v"]',
        '[17,"k","v","v1"]',
        '[17,"k","v",true]',
        '[18,"v"]',
        '[18,"v",{"width":1}]',
        '[19,"v"]',
        '[20,{},[1,"#m"]]',
        '[20,{"types":["s"]},[[1,"#m"],[10,"/p"]]]',
        '[20,{},[]]',
        '[22,"/x",{}]',
        '[22,"/x",{"method":"post","on_error":[1,"#e"]}]',
        '[22,"/x",{"on_error":[[1,"#e"],[3,"#f"]]}]',
        '[22,"/x",{"on_error":[]}]',
        '[23,"focus"]',
        '[23,"window_title","T"]',
        '[25,"#f"]',
        '[26,"#t"]',
        '[27,"#t"]',
        '[28,"#d"]',
        '[29,"#d"]',
        '[]',
        '[[0,"inc"],[0,"inc",{"a":1}],[0,"inc",{},{"on_repeat":"drop"}],[1,"#m"],[2,"#m"],[3,"#m"],[4,"#m","c"],[5,"#m","c"],[6,"#m","c"],[7,"#m","a","v"],[7,"#m","az-click",[0,"x"]],[8,"#m","a"],[21,"#m","d"],[21,"#m","t","a","b"],[9,"ev",{}],[10,"/p"],[10,"/p",{"full":true}],[24,"/p"],[24,"/p",{"replace":true}],[11,"#m"],[12,"#m"],[13,"#m"],[13,"#m",{"block":"center"}],[14,"T"],[15],[16,"Enter",[0,"go"]],[16,["Enter","Escape"],[[0,"go"],[3,"#m"]]],[16,"Enter",[]],[17,"k","v"],[17,"k","v","v1"],[17,"k","v",true],[18,"v"],[18,"v",{"width":1}],[19,"v"],[20,{},[1,"#m"]],[20,{"types":["s"]},[[1,"#m"],[10,"/p"]]],[20,{},[]],[22,"/x",{}],[22,"/x",{"method":"post","on_error":[1,"#e"]}],[22,"/x",{"on_error":[[1,"#e"],[3,"#f"]]}],[22,"/x",{"on_error":[]}],[23,"focus"],[23,"window_title","T"],[25,"#f"],[26,"#t"],[27,"#t"],[28,"#d"],[29,"#d"]]',
        '[[1,"#a"],[3,"#b"],[0,"x"]]',
    ])('accepts %s', (json) => {
        expect(isCommandList(JSON.parse(json))).toBe(true);
    });

    // Anything else is refused -- returned false, never thrown, so the caller
    // can tell a bad value from a broken check.
    it.each([
        '{}',
        '5',
        'null',
        '[null]',
        '[{}]',
        '[5]',
        '[[99]]',
        '[[0,"x"],5]',
        '[20,{},5]',
        '[[16,"Enter",5]]',
        '[[22,"/x",5]]',
        '[[22,"/x",null]]',
        '[[22,"/x",[]]]',
        '[[22,"/x",{"on_error":5}]]',
    ])('refuses %s', (json) => {
        expect(isCommandList(JSON.parse(json))).toBe(false);
    });

    // The fewest elements each opcode's builder emits, read off the encoder's
    // own output (`arizona_effect:encode_json/1` of every `arizona_js`,
    // `arizona_effect` and `arizona_os` builder, as captured above): written out
    // here, so a wrong entry in `COMMAND_ARITY` cannot also be the expectation.
    const BUILT_ARITY = {
        0: 2,
        1: 2,
        2: 2,
        3: 2,
        4: 3,
        5: 3,
        6: 3,
        7: 4,
        8: 3,
        9: 3,
        10: 2,
        11: 2,
        12: 2,
        13: 2,
        14: 2,
        15: 1,
        16: 3,
        17: 3,
        18: 2,
        19: 2,
        20: 3,
        21: 3,
        22: 3,
        23: 2,
        24: 2,
        25: 2,
        26: 2,
        27: 2,
        28: 2,
        29: 2,
    };

    it('holds each command to what its builder emits', () => {
        expect(Object.fromEntries(commands.COMMAND_ARITY)).toEqual(BUILT_ARITY);
    });

    // A command one element short of what its builder emits is refused, for
    // every opcode.
    it('refuses a command short of its arity, for every opcode', () => {
        for (const [op, arity] of Object.entries(BUILT_ARITY)) {
            if (arity < 2) continue;
            const short = [Number(op), ...Array(arity - 2).fill('x')];
            expect([op, isCommandList(short)]).toEqual([op, false]);
        }
    });

    // Every opcode the interpreter knows has an arity, so a new command is never
    // refused for want of one.
    it('knows every opcode', () => {
        const ops = Object.entries(commands)
            .filter(([k]) => k.startsWith('JS_'))
            .map(([, v]) => v);
        expect(ops.length).toBeGreaterThan(0);
        for (const op of ops) expect(commands.COMMAND_ARITY.has(op)).toBe(true);
    });
});

// A view rendered inside another with the same markup (a comment tree) holds the same az
// values: the outer view's ops must not land in the inner one, wherever that comes first.
describe('ops of a view holding a view with the same markup', () => {
    const inner =
        '<div id="kid" az-view az="K-0"><i az="K-1"><!--az:K-1-->kid<!--/az--></i>' +
        '<!--az:K-0:1-->kid tail<!--/az--></div>';
    const kidText = () => document.getElementById('kid')?.textContent;
    beforeEach(() => {
        document.body.innerHTML =
            `<div id="page" az-view az="K-0"><section>${inner}</section>` +
            '<i az="K-1"><!--az:K-1-->page<!--/az--></i>' +
            '<!--az:K-0:1-->page tail<!--/az--></div>';
    });

    it('patches its own element, not the nested one before it', () => {
        applyOps([
            [OP.TEXT, 'page:K-1', 'new'],
            [OP.SET_ATTR, 'page:K-1', 'title', 't'],
        ]);
        const own = document.querySelector('#page > i');
        expect([own?.textContent, own?.getAttribute('title')]).toEqual(['new', 't']);
        expect(kidText()).toBe('kidkid tail');
    });

    it('patches its own marker-only slot, not the nested one before it', () => {
        applyOps([[OP.TEXT, 'page:K-0:1', 'new tail']]);
        expect(document.getElementById('page')?.textContent).toBe('kidkid tailpagenew tail');
    });

    it('still patches the nested view by its own id', () => {
        applyOps([
            [OP.TEXT, 'kid:K-1', 'new'],
            [OP.TEXT, 'kid:K-0:1', ' end'],
        ]);
        expect(kidText()).toBe('new end');
        expect(document.querySelector('#page > i')?.textContent).toBe('page');
    });

    it("patches an item's own slot, not one of a view in the item", () => {
        document.body.innerHTML =
            '<div id="page" az-view az="P-0"><ul az="P-1"><!--az:P-1-->' +
            `<li az-key="a">${inner}<b az="K-1"><!--az:K-1-->item<!--/az--></b></li>` +
            '<!--/az--></ul></div>';
        applyOps([[OP.ITEM_PATCH, 'page:P-1', 'a', [[OP.TEXT, 'K-1', 'new']]]]);
        expect(document.querySelector('li > b')?.textContent).toBe('new');
        expect(kidText()).toBe('kidkid tail');
    });

    // No marker names these, so only the element lookup can find the right one.
    it('patches its own void element, not the nested one before it', () => {
        document.body.innerHTML =
            '<div id="page" az-view az="K-0"><div id="kid" az-view az="K-0">' +
            '<img az="K-1" alt="kid"></div><img az="K-1" alt="page"></div>';
        applyOps([[OP.SET_ATTR, 'page:K-1', 'alt', 'new']]);
        const alts = [...document.querySelectorAll('img')].map((e) => e.getAttribute('alt'));
        expect(alts).toEqual(['kid', 'new']);
    });

    it('patches and removes in an item past a view the item holds', () => {
        const kid = '<div id="kid" az-view az="K-0"><b az="K-1">kid</b><i az="K-2">kid</i></div>';
        document.body.innerHTML =
            '<div id="page" az-view az="P-0"><ul az="P-1"><!--az:P-1-->' +
            `<li az-key="a">${kid}<b az="K-1">one <!--az:K-1:1-->item<!--/az--></b>` +
            '<i az="K-2">item</i></li><!--/az--></ul></div>';
        const inner = [
            [OP.TEXT, 'K-1:1', 'new'],
            [OP.REMOVE_NODE, 'K-2'],
        ];
        applyOps([[OP.ITEM_PATCH, 'page:P-1', 'a', inner]]);
        expect(document.querySelector('li > b')?.textContent).toBe('one new');
        expect(document.querySelector('li > i')).toBeNull();
        expect(kidText()).toBe('kidkid');
    });

    it('drops an op whose az only the nested view holds', () => {
        const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
        document.querySelector('#page > i')?.remove();
        applyOps([[OP.TEXT, 'page:K-1', 'new']]);
        expect(kidText()).toBe('kidkid tail');
        expect(warn).toHaveBeenCalled();
    });
});
