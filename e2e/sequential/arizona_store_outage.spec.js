import { expect, test } from '@playwright/test';

const live = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

const useStore = async (request, store) =>
    expect((await request.get(`/_test/session-store?store=${store}`)).status()).toBe(204);

// Sequential: the session store is the whole server's.
test.afterEach(({ request }) => useStore(request, 'none'));

// With the store down the login gate sees no login and redirects. That says nothing
// about the user, so a page reconnecting meanwhile waits and resyncs in place.
test('a session store outage around a reconnect loads nothing', async ({ context, request }) => {
    test.setTimeout(45000);
    await useStore(request, 'ets');
    const user = `user-${crypto.randomUUID()}`;
    expect((await context.request.post(`/members/login?user=${user}`)).status()).toBe(204);
    const page = await context.newPage();
    await page.goto('/members');
    await live(page);
    await page.evaluate(() => {
        window.__same = true;
    });
    let loads = 0;
    let upgrades = 0;
    page.on('load', () => loads++);
    page.on('websocket', () => upgrades++);

    await useStore(request, 'failing');
    await page.evaluate(() => window._ws.close(4000));
    await expect.poll(() => upgrades, { timeout: 10000 }).toBe(2);
    await useStore(request, 'ets');
    await expect.poll(() => upgrades, { timeout: 15000 }).toBeGreaterThan(2);
    await live(page);
    expect(await page.evaluate(() => window.__same)).toBe(true);
    expect(loads).toBe(0);
    await expect(page).toHaveURL(/\/members$/);

    // The store is back and the login is gone from it: that is a refusal.
    expect((await request.post(`/members/ban?user=${user}`)).status()).toBe(200);
    await page.waitForURL('**/login**');
});
