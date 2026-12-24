import { expect, test } from '@playwright/test';

// A page load that finishes an SPA navigation gives the entry a document of its own.
// Entries that share one would leave the loaded page on screen on Back and Forward
// when it runs no client: nothing there answers the popstate.

const OP_RELOAD = 15;

const heading = (page) => page.locator('h1').first();

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

const back = (page) => page.evaluate(() => history.back()).catch(() => {});

const forward = (page) => page.evaluate(() => history.forward()).catch(() => {});

const path = (page) => () => new URL(page.url()).pathname;

/** Follow an az-navigate link to `href`. */
const follow = (page, href) =>
    page.evaluate((href) => {
        const a = document.createElement('a');
        a.setAttribute('href', href);
        a.setAttribute('az-navigate', '');
        document.body.appendChild(a);
        a.click();
    }, href);

/** Serve `url` as a page with no client from now on. */
const servePlain = (page, url) =>
    page.route(url, (route) =>
        route.request().resourceType() === 'document'
            ? route.fulfill({ contentType: 'text/html', body: '<h1>Plain</h1>' })
            : route.continue(),
    );

for (const [name, href, shows] of [
    ['a 404', '/missing', null],
    ['a controller page', '/_test/slow?ms=0', 'Answered GET'],
    ['a page under other layouts, with no client', '/no-client', 'No client'],
]) {
    test(`Back and Forward across a navigate answered with ${name}`, async ({ page }) => {
        await page.goto('/');
        await wsReady(page);
        await follow(page, '/about');
        await expect(heading(page)).toHaveText('About');

        await Promise.all([page.waitForEvent('load'), follow(page, href)]);
        const target = new URL(href, page.url()).pathname;
        expect(path(page)()).toBe(target);
        const loaded = await page.locator('body').innerText();
        if (shows) await expect(heading(page)).toHaveText(shows);
        const entries = await page.evaluate(() => history.length);

        await back(page);
        await expect.poll(path(page)).toBe('/about');
        await expect(heading(page)).toHaveText('About');
        await wsReady(page);

        await forward(page);
        await expect.poll(path(page)).toBe(target);
        await expect.poll(() => page.locator('body').innerText()).toBe(loaded);

        await back(page);
        await expect(heading(page)).toHaveText('About');
        await wsReady(page);
        await back(page);
        await expect(heading(page)).toHaveText('Welcome');
        expect(await page.evaluate(() => history.length)).toBe(entries);
    });
}

test('a reload answered with a page that has no client leaves Back and Forward right', async ({
    page,
}) => {
    await page.goto('/');
    await wsReady(page);
    await follow(page, '/about');
    await expect(heading(page)).toHaveText('About');
    await servePlain(page, '**/about');
    await page.evaluate(async (op) => {
        const { applyEffects } = await import('/priv/arizona.min.js');
        applyEffects([[op]]);
    }, OP_RELOAD);
    await expect(heading(page)).toHaveText('Plain');
    expect(page.url()).toMatch(/\/about$/);
    await back(page);
    await expect(heading(page)).toHaveText('Welcome');
    await forward(page);
    await expect(heading(page)).toHaveText('Plain');
});

test('Back while disconnected to a page that has no client leaves Forward right', async ({
    page,
}) => {
    await page.goto('/');
    await wsReady(page);
    await follow(page, '/about');
    await expect(heading(page)).toHaveText('About');
    await page.evaluate(() => window._ws.close(1000));
    await page.waitForFunction(() =>
        document.documentElement.classList.contains('az-disconnected'),
    );
    await servePlain(page, (url) => url.pathname === '/');
    await back(page);
    await expect(heading(page)).toHaveText('Plain');
    expect(path(page)()).toBe('/');
    await forward(page);
    await expect(heading(page)).toHaveText('About');
    expect(path(page)()).toBe('/about');
});

test('the entry keeps its state, fragment and scroll when the loaded page has the client', async ({
    page,
}) => {
    await page.goto('/wizard-1');
    await wsReady(page);
    await page.evaluate(() => window.scrollTo(0, 700));
    await Promise.all([
        page.waitForEvent('load'),
        page.evaluate(() => {
            const a = document.getElementById('tofrag');
            a.setAttribute('az-transition', 'slide');
            a.click();
        }),
    ]);
    await expect(page.locator('#step')).toHaveText('2');
    await wsReady(page);
    const entry = () =>
        page
            .evaluate(() => ({
                at: location.pathname + location.hash,
                idx: history.state?._azIdx,
                prev: history.state?._azTransitionPrev?.types,
                y: Math.round(scrollY),
            }))
            .catch(() => null);
    await expect.poll(async () => (await entry())?.y).toBeGreaterThan(1000);
    expect(await entry()).toMatchObject({ at: '/wizard-2#sec', idx: 1, prev: ['slide'] });
    // Handed over once: nothing is left for another page of the tab.
    expect(await page.evaluate(() => sessionStorage.getItem('arizona:entry'))).toBe(null);

    await page.evaluate(() => window.scrollTo(0, 900));
    await back(page);
    await expect(page.locator('#step')).toHaveText('1');
    await expect.poll(entry).toMatchObject({ at: '/wizard-1', idx: 0, y: 700 });
    await wsReady(page);
    await forward(page);
    await expect(page.locator('#step')).toHaveText('2');
    await expect.poll(entry).toMatchObject({ at: '/wizard-2#sec', idx: 1, y: 900 });
});

test('a cancelled load leaves the address naming the page on screen', async ({ page }) => {
    await page.goto('/');
    await wsReady(page);
    await follow(page, '/about');
    await expect(heading(page)).toHaveText('About');
    await page.mouse.click(5, 5); // a beforeunload prompt needs a user gesture
    await page.evaluate(() =>
        window.addEventListener('beforeunload', (e) => {
            e.preventDefault();
            e.returnValue = '';
        }),
    );
    let prompts = 0;
    page.on('dialog', async (d) => {
        prompts++;
        await d.dismiss();
    });
    await follow(page, '/no-client');
    await expect.poll(() => prompts).toBe(1);
    await expect.poll(path(page)).toBe('/about');
    await expect(heading(page)).toHaveText('About');
    // Still live: an SPA navigate is served over the socket.
    await follow(page, '/scroll-home');
    await expect(heading(page)).toHaveText('Scroll Home');
    expect(prompts).toBe(1);
});
