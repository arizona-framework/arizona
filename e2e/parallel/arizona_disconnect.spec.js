import { expect, test } from '@playwright/test';

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

const sessionCookie = async (context) =>
    (await context.cookies()).find((c) => c.name === 'az_session');

/** A user of this run alone: the server counts events per user across retries. */
const newUser = () => `user-${crypto.randomUUID()}`;

/** Signs `context` in as `user` and opens `n` members pages. */
async function signedInPages(context, user, n) {
    const res = await context.request.post(`/members/login?user=${user}`);
    expect(res.status()).toBe(204);
    const pages = [];
    for (let i = 0; i < n; i++) {
        const page = await context.newPage();
        await page.goto('/members');
        await wsReady(page);
        await expect(page.locator('#user')).toHaveText(user);
        pages.push(page);
    }
    return pages;
}

/** Bans the user, answering how many events their pages have run so far. */
async function ban(request, user) {
    const res = await request.post(`/members/ban?user=${user}`);
    expect(res.status()).toBe(200);
    return Number(await res.text());
}

test('a ban ends both tabs on the login page, and only that user', async ({
    context,
    browser,
    request,
}) => {
    const user = newUser();
    const [first, second] = await signedInPages(context, user, 2);
    const otherContext = await browser.newContext();
    const [other] = await signedInPages(otherContext, newUser(), 1);
    await first.locator('#inc').click();
    await expect(first.locator('#count')).toHaveText('1');

    expect(await ban(request, user)).toBe(1);

    for (const page of [first, second]) {
        await page.waitForURL('**/login?reason=banned');
        await expect(page.locator('h1')).toHaveText('Sign in');
    }
    // The cookie is still there and opens nothing.
    expect(await sessionCookie(context)).toBeDefined();
    await first.goto('/members');
    await expect(first).toHaveURL(/\/login$/);

    // The other user's page is live.
    await other.locator('#inc').click();
    await expect(other.locator('#count')).toHaveText('1');
    await otherContext.close();
});

test('a page that ignores the effects of a ban can do nothing more', async ({
    context,
    request,
}) => {
    const user = newUser();
    const [page] = await signedInPages(context, user, 1);
    await page.locator('#inc').click();
    await expect(page.locator('#count')).toHaveText('1');
    // A 204 answers the full navigate, so the members page stays on screen.
    const refused = new Promise((resolve) => {
        void page.route('**/login?reason=banned', async (route) => {
            await route.fulfill({ status: 204 });
            resolve(undefined);
        });
    });

    expect(await ban(request, user)).toBe(1);

    await refused;
    await page.waitForFunction(() =>
        document.documentElement.classList.contains('az-disconnected'),
    );
    await page.locator('#inc').click();
    // The count of events the server ran has not moved.
    expect(await ban(request, user)).toBe(1);
    await expect(page.locator('#count')).toHaveText('1');
    await expect(page.locator('html')).toHaveClass(/az-disconnected/);
});

test('a ban that lands while a navigate is owed its reply still ends on the login page', async ({
    context,
}) => {
    const user = newUser();
    const [page] = await signedInPages(context, user, 1);
    // The load is held until the close has reached the page, so it is still under
    // way then. The page says so itself: it runs no evaluation while it loads.
    const closed = page.waitForEvent('console', (m) => m.text() === 'closed');
    await page.evaluate(() => {
        new MutationObserver(() => {
            if (document.documentElement.classList.contains('az-disconnected'))
                console.log('closed');
        }).observe(document.documentElement, { attributeFilter: ['class'] });
    });
    await page.route('**/login?reason=banned', async (route) => {
        await closed;
        await route.continue();
    });

    // The navigate's own middleware bans the user, so its reply never comes.
    await page.locator('#ban').click();

    await expect(page).toHaveURL(/\/login\?reason=banned$/);
    await expect(page.locator('h1')).toHaveText('Sign in');
});

test('Back after a logout does not show the page again', async ({ context }) => {
    const user = newUser();
    const [page] = await signedInPages(context, user, 1);
    await page.locator('#logout-form button').click();
    await page.waitForURL('**/login');

    await page.goBack();

    await expect(page).toHaveURL(/\/login$/);
    await expect(page.locator('h1')).toHaveText('Sign in');
    await expect(page.getByText(user)).toHaveCount(0);
});

test('a logout with a slow response clears the cookie, then ends every tab', async ({
    context,
}) => {
    const [caller, sibling] = await signedInPages(context, newUser(), 2);
    expect(await sessionCookie(context)).toBeDefined();

    await caller.locator('#logout-form button').click();

    for (const page of [caller, sibling]) {
        await page.waitForURL('**/login');
        await expect(page.locator('h1')).toHaveText('Sign in');
    }
    // The URL alone would pass with the response cancelled and the cookie kept.
    expect(await sessionCookie(context)).toBeUndefined();
});

test('a logout whose tab closes before the response still ends the other tabs', async ({
    context,
}) => {
    const [caller, sibling] = await signedInPages(context, newUser(), 2);
    await caller.locator('#logout-form button').click();
    // The server has revoked the login and is holding its response.
    await expect
        .poll(async () => (await context.request.get('/members', { maxRedirects: 0 })).status())
        .not.toBe(200);
    await caller.close();
    // The response never came, so this was not a logout the page relayed.
    expect(await sessionCookie(context)).toBeDefined();

    // Nobody relays `logged_out`: the server's timer ends the sibling.
    await sibling.waitForURL('**/login', { timeout: 10000 });
    await expect(sibling.locator('h1')).toHaveText('Sign in');
});
