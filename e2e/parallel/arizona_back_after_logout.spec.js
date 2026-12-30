import { randomUUID } from 'node:crypto';
import { expect, test } from '@playwright/test';
import { backAsksFor } from '../utils/back.js';

// A page of a signed-in user must not come back from the browser's cache once the user
// signed out: `/members` sets no cache rule of its own, the framework's `no-store` does it.

const post = (page, url) =>
    page.evaluate(async (to) => (await fetch(to, { method: 'POST' })).status, url);

test('Back after a logout asks the server, which sends the visitor to the login page', async ({
    page,
}) => {
    const user = `back-${randomUUID()}`;
    await page.goto('/login');
    expect(await post(page, `/members/login?user=${user}`)).toBe(204);
    const response = await page.goto('/members');
    expect(response.headers()['cache-control']).toBe('no-store');
    await expect(page.locator('body')).toContainText(user);

    await page.goto('/login');
    expect(await post(page, '/members/logout')).toBe(200);
    expect((await backAsksFor(page, '/members')).status()).toBe(302);
    await expect(page).toHaveURL('/login');
    await expect(page.locator('body')).not.toContainText(user);
});
