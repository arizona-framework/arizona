import { randomUUID } from 'node:crypto';
import { expect, test } from '@playwright/test';

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

const sessionCookie = async (page) =>
    (await page.context().cookies()).find((c) => c.name === 'az_session')?.value;

// `page.request` shares the browser's cookies, so these stand for another tab.
const post = async (page, action, form = {}) => {
    const response = await page.request.post(`/session-gate/${action}`, { form });
    expect(response.status()).toBe(200);
};

// Signs in and opens the page live, its first click handled. The count is the
// user's on the server, so each test takes a user of its own.
const openSignedIn = async (page, user) => {
    await post(page, 'sign-in', { user });
    await page.goto('/session-gate');
    await wsReady(page);
    await expect(page.locator('#count')).toHaveText('0');
    await page.locator('#inc').click();
    await expect(page.locator('#count')).toHaveText('1');
};

test.describe('on_event hook on a session', () => {
    test('a session revoked on the server refuses the click and lands on /login', async ({
        page,
    }) => {
        const user = randomUUID();
        await openSignedIn(page, user);
        const cookie = await sessionCookie(page);

        await post(page, 'revoke');
        // The browser still holds the cookie: only the server knows.
        expect(await sessionCookie(page)).toBe(cookie);

        await page.locator('#inc').click();
        await expect(page).toHaveURL('/login');
        await expect(page.locator('h1')).toHaveText('Sign in');

        // The refused click never reached the handler.
        await post(page, 'sign-in', { user });
        await page.goto('/session-gate');
        await expect(page.locator('#count')).toHaveText('1');
    });

    test('a rotated session is let back in by the reload', async ({ page }) => {
        await openSignedIn(page, randomUUID());
        const cookie = await sessionCookie(page);

        await post(page, 'rotate');
        expect(await sessionCookie(page)).not.toBe(cookie);

        // The socket holds the old session, so the click is refused; the reload
        // carries the new cookie.
        const reloaded = page.waitForEvent('load');
        await page.locator('#inc').click();
        await reloaded;
        await expect(page).toHaveURL('/session-gate');
        await expect(page.locator('#count')).toHaveText('1');

        await wsReady(page);
        await page.locator('#inc').click();
        await expect(page.locator('#count')).toHaveText('2');
    });
});
