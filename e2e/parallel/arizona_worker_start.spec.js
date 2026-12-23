import { expect, test } from '@playwright/test';

// The client's worker owns the socket: when its script does not load, no close ever
// reports that the page is not live, so `arizona:disconnected` does.

const FAILED = { code: null, reloadInMs: null, willReconnect: false, requestId: null };
const WORKER = '**/arizona-worker*.js';

/** Record the connection events, and show a banner as an app would. */
async function listen(page) {
    await page.addInitScript(() => {
        const w = /** @type {any} */ (window);
        w.__azConnEvents = [];
        for (const type of ['arizona:connected', 'arizona:disconnected']) {
            document.addEventListener(type, (e) => {
                const { detail } = /** @type {CustomEvent} */ (e);
                w.__azConnEvents.push([type, detail]);
                if (type === 'arizona:disconnected' && !detail.willReconnect) {
                    const p = document.createElement('p');
                    p.id = 'offline';
                    p.textContent = 'Offline';
                    document.body.append(p);
                }
            });
        }
    });
    return () => page.evaluate(() => /** @type {any} */ (window).__azConnEvents);
}

test('a worker script that does not load is announced, and links still navigate', async ({
    page,
}) => {
    await page.route(WORKER, (route) => route.fulfill({ status: 404, body: 'gone' }));
    const events = await listen(page);
    await page.goto('/');
    await expect(page.locator('#offline')).toBeVisible();
    expect(await events()).toEqual([['arizona:disconnected', FAILED]]);

    await page.evaluate(() => {
        const a = document.createElement('a');
        a.id = 'next';
        a.href = '/about';
        a.setAttribute('az-navigate', '');
        a.textContent = 'next';
        document.body.append(a);
    });
    await page.unroute(WORKER);
    await page.locator('#next').click();
    await page.waitForURL('**/about');
    // A page load, whose own worker starts.
    await expect.poll(events).toEqual([['arizona:connected', { reconnect: false }]]);
});

test('a respawned worker that does not load is announced, and the next one recovers', async ({
    page,
}) => {
    const events = await listen(page);
    await page.goto('/');
    await expect.poll(events).toEqual([['arizona:connected', { reconnect: false }]]);

    // A bfcache round trip (see bfcache.spec.js for why it is dispatched).
    const roundTrip = () =>
        page.evaluate(() => {
            window.dispatchEvent(new PageTransitionEvent('pagehide', { persisted: true }));
            window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }));
        });
    await page.route(WORKER, (route) => route.fulfill({ status: 404, body: 'gone' }));
    await roundTrip();
    await expect.poll(events).toEqual([
        ['arizona:connected', { reconnect: false }],
        ['arizona:disconnected', FAILED],
    ]);

    await page.unroute(WORKER);
    await roundTrip();
    await expect.poll(events).toEqual([
        ['arizona:connected', { reconnect: false }],
        ['arizona:disconnected', FAILED],
        ['arizona:connected', { reconnect: true }],
    ]);
});
