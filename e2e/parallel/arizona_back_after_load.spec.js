import { expect, test } from '@playwright/test';

// A page load that finishes an SPA navigation gives the entry a document of its own.
// Entries that share one would leave the loaded page on screen on Back and Forward
// when it runs no client: nothing there answers the popstate.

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

test('a load answering a navigate to the page on screen leaves the pages behind it right', async ({
    page,
}) => {
    await page.goto('/');
    await wsReady(page);
    // Crashes as a navigate leaves it, one to itself included: answered with a load.
    await follow(page, '/crash-nav-leave');
    await expect(page.locator('#crash_nav')).toBeVisible();
    await servePlain(page, '**/crash-nav-leave');
    await follow(page, '/crash-nav-leave');
    await expect(heading(page)).toHaveText('Plain');
    expect(page.url()).toMatch(/\/crash-nav-leave$/);
    await page.evaluate(() => history.go(-2)).catch(() => {});
    await expect.poll(path(page)).toBe('/');
    await expect(heading(page)).toHaveText('Welcome');
});

// `/`, `/crash-nav-slow` (whose load takes 1.5 s) and `/about`, all SPA pages, the
// socket then ended for good: Back and Forward load pages.
async function threePagesOffline(page) {
    await page.goto('/');
    await wsReady(page);
    await follow(page, '/crash-nav-slow');
    await expect(page.locator('#crash_nav')).toBeVisible();
    await follow(page, '/about');
    await expect(heading(page)).toHaveText('About');
    await page.evaluate(() => window._ws.close(1000));
    await page.waitForFunction(() =>
        document.documentElement.classList.contains('az-disconnected'),
    );
}

/** The three entries still name their pages: Back to the first, then Forward. */
async function keepsEntries(page) {
    const settle = () => page.waitForTimeout(2500); // past a load of the slow page
    for (let i = 0; i < 4 && path(page)() !== '/'; i++) {
        await back(page);
        await settle();
    }
    const seen = [path(page)()];
    for (let i = 0; i < 2; i++) {
        await forward(page);
        await settle();
        seen.push(path(page)());
    }
    expect(seen).toEqual(['/', '/crash-nav-slow', '/about']);
}

for (const [name, leave] of [
    ['Back', back],
    ['Forward', forward],
]) {
    test(`Back to a slow page, then ${name} before it arrives, keeps its entry`, async ({
        page,
        browserName,
    }) => {
        // WebKit puts a page reloading as the user goes Forward in the entry gone to.
        test.skip(browserName === 'webkit' && name === 'Forward');
        test.setTimeout(45000);
        await threePagesOffline(page);
        await back(page);
        await page.waitForTimeout(500);
        // Where this ends is up to the browser: it may finish the load first.
        await leave(page);
        await page.waitForTimeout(2000);
        await keepsEntries(page);
    });
}

test('a cancelled load on Back keeps the entry it was for', async ({ page }) => {
    test.setTimeout(45000);
    await threePagesOffline(page);
    await page.mouse.click(5, 5); // a beforeunload prompt needs a user gesture
    await page.evaluate(() => {
        window.__guard = (e) => {
            e.preventDefault();
            e.returnValue = '';
        };
        window.addEventListener('beforeunload', window.__guard);
    });
    let prompts = 0;
    page.on('dialog', async (d) => {
        prompts++;
        await d.dismiss();
    });
    await back(page);
    await expect.poll(() => prompts).toBe(1);
    await expect.poll(path(page)).toBe('/crash-nav-slow');
    await expect(heading(page)).toHaveText('About');
    await page.evaluate(() => window.removeEventListener('beforeunload', window.__guard));
    await keepsEntries(page);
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

// WebKit gives the entry's `scrollRestoration` to the page that takes it over.
for (const [name, go] of [
    ['answering a navigate', (page) => follow(page, '/no-client')],
    [
        'a full navigate in place of this page',
        (page) =>
            page.evaluate(() => {
                const b = document.createElement('button');
                b.setAttribute('az-click', '[10,"/no-client",{"full":true,"replace":true}]');
                document.body.appendChild(b);
                b.click();
            }),
    ],
]) {
    test(`a loaded page with no client keeps its scroll: ${name}`, async ({ page }) => {
        await page.route('**/no-client', (route) =>
            route.fulfill({
                contentType: 'text/html',
                body: '<h1>Plain</h1><div style="height: 5000px"></div>',
            }),
        );
        await page.goto('/');
        await wsReady(page);
        await go(page);
        await expect(heading(page)).toHaveText('Plain');
        expect(await page.evaluate(() => history.scrollRestoration)).toBe('auto');
        const y = () => page.evaluate(() => Math.round(window.scrollY)).catch(() => null);
        await page.evaluate(() => window.scrollTo(0, 900));
        await page.waitForTimeout(500); // past the browser's own save of it
        await page.goto('/about');
        await page.goBack();
        await expect(heading(page)).toHaveText('Plain');
        await expect.poll(y).toBe(900);
        await page.waitForTimeout(500);
        await page.reload();
        await expect.poll(y).toBe(900);
    });
}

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
    expect(await page.evaluate(() => history.scrollRestoration)).toBe('manual');
    // Still live: an SPA navigate is served over the socket.
    await follow(page, '/scroll-home');
    await expect(heading(page)).toHaveText('Scroll Home');
    expect(prompts).toBe(1);
});
