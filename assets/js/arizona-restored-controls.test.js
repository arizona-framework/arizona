import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { embedAttrs } from './test-proofs.js';

// What the browser put back in a page's controls as it loaded the page again, against
// the server's view, which started over. That each browser puts it back, and before the
// page connects, is e2e/parallel/arizona_restored_controls.spec.js's.

const OP_SET_ATTR = 1;
const OP_REPLACE = 8;

const VIEW = `<main id="page" az-view>
    <input id="box" az="b" type="checkbox" az-ctl="checked">
    <input id="r1" type="radio" name="r" az-ctl="checked" checked>
    <input id="r2" az="r" type="radio" name="r" az-ctl="checked">
    <input id="r3" type="radio" name="r">
    <select id="sel"><option az-ctl="selected" selected>a<option az="o" az-ctl="selected">b</select>
    <input id="text" az-ctl="value" value="x">
    <textarea id="area" az-ctl="content">x</textarea>
    <input id="free" type="checkbox">
    <input id="valued" type="checkbox" az-ctl="value" value="1">
    <select id="own"><option selected>a<option>b</select>
    <form><input id="held" type="checkbox" az-ctl="checked"></form>
    <form id="f"></form><input id="away" type="checkbox" az-ctl="checked" form="f">
</main>`;

const $ = (/** @type {string} */ id) => /** @type {any} */ (document.getElementById(id));

/** Show the other choice everywhere, as a browser puts it back: with no event. */
function restore() {
    for (const id of ['box', 'r2', 'free', 'valued', 'held', 'away']) $(id).checked = true;
    for (const id of ['sel', 'own']) $(id).value = 'b';
    for (const id of ['text', 'area']) $(id).value = 'typed';
}

/** @type {any} */
let mod;
/** @type {any} */
let worker;
/** @type {() => void} */
let disconnect;

const open = (reconnect = false) => worker.onmessage({ data: [1, reconnect] });
const frame = (/** @type {any} */ ops = null, resync = false) =>
    worker.onmessage({ data: [0, ops, null, resync, null, null, false] });

beforeEach(async () => {
    vi.resetModules();
    mod = await import('./arizona.js');
    document.body.innerHTML = VIEW;
    worker = { postMessage: vi.fn(), terminate: vi.fn(), onmessage: null };
    vi.stubGlobal('Worker', function () {
        return worker;
    });
    const unembed = embedAttrs();
    disconnect = mod.connect('/ws');
    unembed();
});
afterEach(() => {
    disconnect();
    vi.unstubAllGlobals();
});

describe('as the page first connects', () => {
    it('shows what the server rendered on the choices it owns', () => {
        restore();
        open();
        expect([$('box').checked, $('r1').checked, $('r2').checked]).toEqual([false, true, false]);
        expect($('sel').value).toBe('a');
    });

    it('leaves text, forms and what the server does not render', () => {
        restore();
        open();
        frame();
        expect([$('text').value, $('area').value]).toEqual(['typed', 'typed']);
        for (const id of ['free', 'valued', 'held', 'away']) expect($(id).checked).toBe(true);
        expect($('own').value).toBe('b');
    });

    it('leaves what an event changed, and the rest of its radio group', () => {
        restore();
        for (const id of ['r2', 'box']) $(id).dispatchEvent(new Event('change', { bubbles: true }));
        $('sel').dispatchEvent(new Event('input', { bubbles: true }));
        open();
        frame();
        expect([$('box').checked, $('r1').checked, $('r2').checked]).toEqual([true, false, true]);
        expect($('sel').value).toBe('b');
    });

    it('leaves an unmarked radio of the group an event chose', () => {
        $('r3').checked = true;
        $('r3').dispatchEvent(new Event('change', { bubbles: true }));
        open();
        expect([$('r1').checked, $('r3').checked]).toEqual([false, true]);
    });

    it('leaves what an event changed that goes no further', () => {
        restore();
        document.body.addEventListener('change', (e) => e.stopPropagation(), {
            capture: true,
            once: true,
        });
        $('box').dispatchEvent(new Event('change', { bubbles: true }));
        open();
        expect($('box').checked).toBe(true);
    });

    it('leaves what a hook shows', () => {
        mod.hooks.Tick = {
            mounted() {
                /** @type {any} */ (this).el.checked = true;
            },
        };
        $('box').setAttribute('az-hook', 'Tick');
        open();
        frame();
        expect($('box').checked).toBe(true);
    });
});

// Chromium puts choices back between the event and the next task.
describe('as the document is done loading after the page connected', () => {
    async function loaded(putBack = () => {}) {
        document.dispatchEvent(new Event('DOMContentLoaded'));
        putBack();
        await new Promise((done) => setTimeout(done, 5));
    }

    it('shows what it showed before', async () => {
        open();
        frame();
        // Chosen meanwhile, the server not having answered.
        $('r3').checked = true;
        $('r3').dispatchEvent(new Event('change', { bubbles: true }));
        await loaded(restore);
        expect([$('box').checked, $('r2').checked, $('r3').checked]).toEqual([false, false, true]);
        expect($('sel').value).toBe('a');
        // Not the server's, or a draft.
        for (const id of ['free', 'valued', 'held']) expect($(id).checked).toBe(true);
        expect([$('own').value, $('text').value]).toEqual(['b', 'typed']);
    });

    it('leaves what an event changes until it is done, and only that', async () => {
        open();
        frame();
        await loaded(() => {
            restore();
            for (const id of ['r2', 'sel'])
                $(id).dispatchEvent(new Event('change', { bubbles: true }));
        });
        expect([$('box').checked, $('r2').checked, $('sel').value]).toEqual([false, true, 'b']);
    });

    it('leaves what the server writes until it is done', async () => {
        open();
        frame();
        await loaded(() => {
            frame([
                [OP_SET_ATTR, 'page:b', 'checked', ''],
                [OP_SET_ATTR, 'page:o', 'selected', ''],
                [OP_SET_ATTR, 'page:r', 'checked', ''],
            ]);
        });
        expect([$('box').checked, $('sel').value, $('r2').checked]).toEqual([true, 'b', true]);
    });

    it('leaves what the browser did not put back', async () => {
        open();
        frame();
        // A hook's, with no event.
        restore();
        await loaded();
        expect([$('box').checked, $('r2').checked, $('sel').value]).toEqual([true, true, 'b']);
    });

    it('touches nothing once disconnected', async () => {
        open();
        disconnect();
        await loaded(restore);
        expect($('box').checked).toBe(true);
    });
});

it('touches nothing on a later frame', () => {
    open();
    frame();
    restore();
    frame();
    expect($('box').checked).toBe(true);
    expect($('sel').value).toBe('b');
});

it('touches nothing when the first socket to open is a reconnect', () => {
    restore();
    open(true);
    expect($('box').checked).toBe(true);
    // Its resync brings the controls anew.
    frame([[OP_REPLACE, 'page', VIEW]], true);
    expect($('box').checked).toBe(false);
});
