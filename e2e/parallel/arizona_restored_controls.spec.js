import { expect, test } from '@playwright/test';

// A browser puts back what a page's controls showed: every one on a Back that loads the
// page again, Firefox on a reload too. The server starts over, so a control it owns must
// show what it rendered (test/support/arizona_ctl_parity.erl).

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

const shown = (page) =>
    page.evaluate(() => {
        const id = (id) => document.getElementById(id);
        return {
            box: id('ctl').checked,
            radio: document.querySelector('input[name="size3"]:checked').id,
            select: id('color').value,
            many: [...id('multi').selectedOptions].map((o) => o.value),
            unset: id('pick').value,
            form: document.querySelector('input[name="size1"]:checked').id,
            text: id('quiet').value,
            area: id('notes').value,
        };
    });

const RENDERED = {
    box: false,
    radio: 's3-x',
    select: 'red',
    many: ['x'],
    unset: 'one',
    form: 's1-m',
    text: '',
    area: 'first',
};

/** Change every control, the page connected, and leave the server on them. */
async function change(page) {
    await page.goto('/ctl-parity');
    await wsReady(page);
    expect(await shown(page)).toEqual(RENDERED);
    await page.click('#ctl');
    await page.click('#s3-y');
    await page.selectOption('#color', 'green');
    await page.selectOption('#multi', ['y']);
    await page.selectOption('#pick', 'three');
    await page.click('#s1-s');
    await expect(page.locator('#seq')).toHaveText('6');
    await page.fill('#quiet', 'typed');
    await page.fill('#notes', 'typed');
    expect(await shown(page)).toEqual({
        box: true,
        radio: 's3-y',
        select: 'green',
        many: ['y'],
        unset: 'three',
        form: 's1-s',
        text: 'typed',
        area: 'typed',
    });
}

for (const how of ['Back', 'a reload'])
    test(`${how} shows what the server rendered, but for text and forms`, async ({
        page,
        browserName,
    }) => {
        await change(page);
        // Playwright's Back comes from no bfcache: the page is loaded again.
        if (how === 'Back') {
            await page.goto('/static-site/index.html');
            await page.goBack();
        } else await page.reload();
        await wsReady(page);
        const restores = how === 'Back' || browserName === 'firefox';
        await expect
            .poll(() => shown(page))
            .toEqual({
                ...RENDERED,
                ...(restores && { form: 's1-s', text: 'typed', area: 'typed' }),
            });
        // The first click does what it says.
        await page.click('#ctl');
        await expect(page.locator('#seq')).toHaveText('1');
        expect((await shown(page)).box).toBe(true);
    });

test.describe('with a script of the page still loading on a Back', () => {
    let finish;
    test.beforeEach(async ({ page }) => {
        const slow = new Promise((done) => {
            finish = done;
        });
        let loads = 0;
        await page.route('**/ctl-parity', async (route) => {
            const response = await route.fetch();
            const script = '<script defer src="/slow.js"></script></body>';
            await route.fulfill({
                response,
                body: (await response.text()).replace('</body>', script),
            });
        });
        await page.route('**/slow.js', async (route) => {
            if (loads++ > 0) await slow;
            await route.fulfill({ contentType: 'text/javascript', body: 'window.slow = true;' });
        });
        await change(page);
        await page.goto('/static-site/index.html');
        await page.goBack({ waitUntil: 'commit' });
        await wsReady(page);
    });

    test('shows what the server rendered', async ({ page }) => {
        finish();
        await page.waitForFunction(() => window.slow);
        await expect
            .poll(() => shown(page))
            .toEqual({ ...RENDERED, form: 's1-s', text: 'typed', area: 'typed' });
    });

    test('keeps a choice whose event is not answered yet', async ({ page }) => {
        await page.evaluate(() => {
            window.addEventListener('DOMContentLoaded', () => {
                document.getElementById('color').value = 'red';
                document.getElementById('s3-x').click();
            });
        });
        await page.click('#s3-y');
        await expect(page.locator('#seq')).toHaveText('1');
        finish();
        await expect(page.locator('#seq')).toHaveText('2');
        await page.waitForTimeout(300);
        expect(await shown(page)).toMatchObject({ radio: 's3-x', select: 'red' });
    });

    test('keeps the choices made meanwhile', async ({ page }) => {
        // Not what the browser puts back: the server's own, chosen again after another.
        await page.selectOption('#color', 'green');
        await page.selectOption('#color', 'red');
        await page.click('#s3-y');
        await page.click('#s3-x');
        await expect(page.locator('#seq')).toHaveText('4');
        finish();
        await page.waitForFunction(() => window.slow);
        await page.waitForTimeout(300);
        expect(await shown(page)).toMatchObject({ radio: 's3-x', select: 'red', box: false });
    });
});

test('a load with a slow script keeps what the server writes meanwhile', async ({ page }) => {
    let run;
    const connected = new Promise((done) => {
        run = done;
    });
    await page.route('**/ctl-parity', async (route) => {
        const response = await route.fetch();
        const script = '<script defer src="/slow.js"></script></body>';
        await route.fulfill({
            response,
            body: (await response.text()).replace('</body>', script),
        });
    });
    // The answer to the click arrives while the script runs, just before the event.
    await page.route('**/slow.js', async (route) => {
        await connected;
        await route.fulfill({
            contentType: 'text/javascript',
            body: `document.getElementById('ctl').click();
                const end = performance.now() + 600;
                while (performance.now() < end);`,
        });
    });
    await page.goto('/ctl-parity', { waitUntil: 'commit' });
    await wsReady(page);
    run();
    await expect(page.locator('#seq')).toHaveText('1');
    await page.waitForTimeout(100);
    expect((await shown(page)).box).toBe(true);
});

test('a control changed before the page connects keeps the change', async ({ page }) => {
    let connect;
    const held = new Promise((done) => {
        connect = done;
    });
    await page.route('**/arizona-worker.min.js', async (route) => {
        await held;
        await route.continue();
    });
    await page.goto('/ctl-parity');
    await page.click('#s3-y');
    await page.selectOption('#color', 'green');
    connect();
    await wsReady(page);
    await page.waitForTimeout(200);
    expect(await shown(page)).toMatchObject({ radio: 's3-y', select: 'green' });
});
