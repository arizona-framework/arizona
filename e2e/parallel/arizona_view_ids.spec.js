import { expect, test } from '@playwright/test';

// View ids and stream keys an app takes from its users: an id holding a `:` (or
// spelled as another view's patch target), an id an element of the app shares, and an
// id or key holding a NUL, which the page can only hold as U+FFFD. Needs a real
// browser for the last: jsdom does not parse as one does.

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

const open = async (page, extra) => {
    await page.goto(`/view-ids${extra ? `?extra=${encodeURIComponent(extra)}` : ''}`);
    await wsReady(page);
};

const kid = (page, id) => page.locator(`.kid[id="${id}"]`);
const count = (page, id) => kid(page, id).locator('.count');
const items = (page) => page.locator('#items > li');

test('an id spelled as another view and its az updates its own view', async ({ page }) => {
    await open(page);
    const az = await count(page, 'balance').getAttribute('az');
    expect(az).toMatch(/^[0-9A-Z]+-\d+$/);

    for (const id of [`balance:${az}`, `balance:${az}:1`, 'balance:1', 'user:42', 'a::']) {
        await open(page, id);
        await kid(page, id).locator('.inc').click();
        await expect(count(page, id)).toHaveText('1');
        await expect(count(page, 'balance')).toHaveText('0');
        await kid(page, id).locator('.set').click();
        await expect(kid(page, id).locator('.local')).toHaveText('set');
        await expect(kid(page, 'balance').locator('.local')).toHaveText('-');
    }
});

test('a view updates when an earlier element of the app shares its id', async ({ page }) => {
    await open(page);
    await kid(page, 'note').locator('.inc').click();
    await expect(count(page, 'note')).toHaveText('1');
    await kid(page, 'note').locator('.set').click();
    await expect(kid(page, 'note').locator('.local')).toHaveText('set');
    await expect(page.locator('p.app')).toHaveText('an element of the app');
});

test('a view whose id holds a NUL takes its events and updates', async ({ page }) => {
    await open(page);
    const id = 'nul\uFFFDview';
    await kid(page, id).locator('.inc').click();
    await expect(count(page, id)).toHaveText('1');
    await kid(page, id).locator('.set').click();
    await expect(kid(page, id).locator('.local')).toHaveText('set');
});

test('a child given another id while the page is live is the view under that id', async ({
    page,
}) => {
    await open(page);
    await kid(page, 'first').locator('.inc').click();
    await expect(count(page, 'first')).toHaveText('1');
    await page.click('#rename');
    // Another view: the old one is gone, its state with it.
    await expect(count(page, 'renamed')).toHaveText('0');
    await expect(kid(page, 'first')).toHaveCount(0);
    for (const n of ['1', '2']) {
        await kid(page, 'renamed').locator('.inc').click();
        await expect(count(page, 'renamed')).toHaveText(n);
    }
    await kid(page, 'renamed').locator('.set').click();
    await expect(kid(page, 'renamed').locator('.local')).toHaveText('set');
    await expect(kid(page, 'second').locator('.local')).toHaveText('-');

    // Two children trading ids trade places, each with its state.
    await page.click('#swap');
    await expect(page.locator('.kid').first()).toHaveAttribute('id', 'second');
    await expect(count(page, 'renamed')).toHaveText('2');
    await kid(page, 'second').locator('.inc').click();
    await expect(count(page, 'second')).toHaveText('1');
    await kid(page, 'renamed').locator('.inc').click();
    await expect(count(page, 'renamed')).toHaveText('3');
});

test('an item whose key holds a NUL or a CR is patched, moved, removed and inserted', async ({
    page,
}) => {
    await open(page);
    await expect(items(page)).toHaveText(['a', 'nul', 'cr']);
    await page.click('#patch');
    await expect(items(page)).toHaveText(['a', 'nul 2', 'cr 2']);
    await page.click('#move');
    await expect(items(page)).toHaveText(['nul 2', 'a', 'cr 2']);
    await page.click('#remove');
    await expect(items(page)).toHaveText(['a']);
    await page.click('#insert');
    await expect(items(page)).toHaveText(['a', 'back']);
    await page.click('#after');
    await expect(items(page)).toHaveText(['back', 'a']);
    await page.click('#remove');
    await expect(items(page)).toHaveText(['a']);
});
