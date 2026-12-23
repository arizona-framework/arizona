import { expect, test } from '@playwright/test';

// ---------------------------------------------------------------------------
// Document Picture-in-Picture in a real browser: a popped-out view keeps being
// patched in its window, and what comes back inline when the window closes is
// what the server rendered last, never a stale copy.
//
// WebKit has no Document Picture-in-Picture. "Pop out" does nothing there, so each
// test checks that the view stays in the page, still updating, and goes on from there.
// ---------------------------------------------------------------------------

/** @param {string} browserName */
const hasPip = (browserName) => browserName !== 'webkit';

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

/** Wait until the PiP window holds an element with `id`. */
const inPip = (page, id) =>
    page.waitForFunction((id) => {
        const pip = /** @type {any} */ (window).documentPictureInPicture.window;
        return !!pip?.document.getElementById(id);
    }, id);

const pipOpen = (page) =>
    page.evaluate(() => !!(/** @type {any} */ (window).documentPictureInPicture?.window));

/**
 * Pop view `id` out: it moves into a window. Without the API it stays in the page, with
 * nothing logged and the server's ticks still reaching it.
 */
async function popOut(page, id, browserName) {
    expect(await page.evaluate(() => 'documentPictureInPicture' in window)).toBe(
        hasPip(browserName),
    );
    const errors = [];
    page.on('console', (m) => {
        if (m.type() === 'error' && m.text().includes('[arizona]')) errors.push(m.text());
    });
    await page.locator(`#${id}`).getByRole('button', { name: 'Pop out', exact: true }).click();
    if (hasPip(browserName)) {
        await inPip(page, id);
        await expect(page.locator(`#${id}`)).toHaveCount(0);
    } else {
        const count = page.locator(`#${id} .pip-count`);
        await expect(count).not.toHaveText(String(await count.textContent()));
    }
    expect(errors).toEqual([]);
}

/** Wait until view `id` shows where the popped-out view lives. */
async function shown(page, id, browserName) {
    if (hasPip(browserName)) await inPip(page, id);
    else await expect(page.locator(`#${id}`)).toBeVisible();
}

test('a navigate of a popped-out root comes back inline as the new page', async ({
    page,
    browserName,
}) => {
    await page.goto('/pip');
    await wsReady(page);
    await popOut(page, 'pip_demo', browserName);

    // The root is resolved in the window, so the new page lands there.
    await page.getByRole('link', { name: 'About' }).click();
    await shown(page, 'about-page', browserName);

    await page.evaluate(() => /** @type {any} */ (window).documentPictureInPicture?.window.close());

    await expect(page.locator('#about-page')).toBeVisible();
    await expect(page.locator('#pip_demo')).toHaveCount(0);
});

// Below, the popped-out view is looked for in the window alone where the browser has the
// API, so a window that closed fails the test, and in the page where it has none.

const pipText = (page, selector) =>
    page.evaluate((selector) => {
        const { documentPictureInPicture: api } = /** @type {any} */ (window);
        const home = api ? api.window : window;
        return home?.document.querySelector(selector)?.textContent ?? null;
    }, selector);

/** Has the popped-out child's tick moved on from `before`, in the window? */
const ticked = async (page, before) => {
    const now = await pipText(page, '#pip_child .pip-count');
    return now !== null && now !== before;
};

/** Type into the popped-out child's widget, in the window. */
const typeInWidget = (page, value) =>
    page.evaluate((value) => {
        const { documentPictureInPicture: api } = /** @type {any} */ (window);
        const home = api ? api.window : window;
        home.document.querySelector('#pip_child .widget-input').value = value;
    }, value);

/** The widget input's value in the window, and the Widget hook's mount log. */
const widgetState = (page) =>
    page.evaluate(() => {
        const { documentPictureInPicture: api, _widget } = /** @type {any} */ (window);
        const home = api ? api.window : window;
        const { mounts, destroys } = _widget;
        return {
            value: home?.document.querySelector('#pip_child .widget-input')?.value ?? null,
            mounts,
            destroys,
        };
    });

const exitPip = (page, id) =>
    page.evaluate(async (id) => (await import('/priv/arizona.min.js')).exitPip(id), id);

test('exit_pip from the page a navigate swapped into the window closes it', async ({
    page,
    browserName,
}) => {
    await page.goto('/pip');
    await wsReady(page);
    await popOut(page, 'pip_demo', browserName);
    await page.getByRole('link', { name: 'About' }).click();
    await shown(page, 'about-page', browserName);

    await exitPip(page, 'about-page');

    await expect.poll(() => pipOpen(page)).toBe(false);
    await expect(page.locator('#about-page')).toBeVisible();
});

test('a parent re-render keeps a popped-out child in its window', async ({ page, browserName }) => {
    await page.goto('/pip-parent');
    await wsReady(page);
    await popOut(page, 'pip_child', browserName);
    await typeInWidget(page, 'typed');

    // The swap re-renders the child's slot wholesale, placeholder included: the
    // fresh child moves into the window.
    await page.locator('#swap').click();
    await page.waitForFunction(() => !!document.querySelector('#pip_parent article'));

    expect(await pipOpen(page)).toBe(hasPip(browserName));
    await expect(page.locator('#pip_child')).toHaveCount(hasPip(browserName) ? 0 : 1);
    // Its az-nodiff widget came along, never remounted. In the page it goes with the old
    // wrapper, as in any browser when the child is not popped out.
    expect(await widgetState(page)).toEqual(
        hasPip(browserName)
            ? { value: 'typed', mounts: 1, destroys: 0 }
            : { value: '', mounts: 2, destroys: 1 },
    );
    // Still live in the window: the server's ticks keep reaching it.
    const before = await pipText(page, '#pip_child .pip-count');
    expect(before).toMatch(/^Tick: \d+$/);
    await expect.poll(() => ticked(page, before)).toBe(true);
    expect(await pipOpen(page)).toBe(hasPip(browserName));

    // Closing brings it back into the new wrapper.
    await exitPip(page, 'pip_child');
    await expect(page.locator('#pip_parent article #pip_child')).toBeVisible();
});

test('a reconnect keeps a popped-out child in its window', async ({ page, browserName }) => {
    await page.goto('/pip-parent');
    await wsReady(page);
    await popOut(page, 'pip_child', browserName);
    await typeInWidget(page, 'typed');

    // Mark the root the resync's OP_REPLACE will swap out, to wait for it.
    await page.evaluate(() => {
        /** @type {any} */ (document.getElementById('pip_parent'))._stale = true;
        /** @type {any} */ (window)._ws.close(4000);
    });
    await page.waitForFunction(() => {
        const root = /** @type {any} */ (document.getElementById('pip_parent'));
        return root && !root._stale;
    });

    expect(await pipOpen(page)).toBe(hasPip(browserName));
    await expect(page.locator('#pip_child')).toHaveCount(hasPip(browserName) ? 0 : 1);
    expect(await widgetState(page)).toEqual({ value: 'typed', mounts: 1, destroys: 0 });
    // The remounted child keeps ticking in the window.
    const before = await pipText(page, '#pip_child .pip-count');
    expect(before).toMatch(/^Tick: \d+$/);
    await expect.poll(() => ticked(page, before)).toBe(true);
    expect(await pipOpen(page)).toBe(hasPip(browserName));

    // Playwright's Firefox fails to close a context that still has a PiP window.
    await exitPip(page, 'pip_child');
    await expect.poll(() => pipOpen(page)).toBe(false);
});
