import { randomUUID } from 'node:crypto';
import { expect, test } from '@playwright/test';

// What a user typed stays in the page over a reconnect. When somebody else signed in
// meanwhile, in another tab, it must not reach that user's page: the connect frame says
// whose page it is, by the session or by the app's own `arizona_req:put_viewer/2`.

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

/** Signs `user` in by the session, in a tab of its own that is closed again. */
const signInBySession = async (context, user) => {
    const tab = await context.newPage();
    await tab.goto('/login');
    const status = await tab.evaluate(async (name) => {
        const body = new URLSearchParams({ user: name });
        return (await fetch('/session-gate/sign-in', { method: 'POST', body })).status;
    }, user);
    expect(status).toBe(200);
    await tab.close();
};

/** Signs `user` in by a cookie of the app's own. */
const signInByCookie = (context, user, url) =>
    context.addCookies([{ name: 'own_login', value: user, url }]);

const openAndType = async (page, user, path) => {
    await page.goto(path);
    await wsReady(page);
    await expect(page.locator('#user')).toHaveText(user);
    await page.locator('[name=note]').fill('typed by the first user');
    await page.locator('[name=secret]').fill('S3CRET-of-the-first');
    // `change` comes as the field is left.
    await page.locator('[name=secret]').blur();
    await expect(page.locator('#changed')).toContainText('S3CRET-of-the-first');
};

/** Drops the socket as a network failure does, and waits for the resync as `user`. */
const reconnect = async (page, user) => {
    await page.evaluate(() => window._ws.close(4000));
    await expect(page.locator('#user')).toHaveText(user);
    await wsReady(page);
};

/** Runs `change`, by which the page finds another user, and waits for the page it loads. */
const loadsAgain = async (page, change, user) => {
    await page.evaluate(() => {
        window.__before = true;
    });
    const loaded = page.waitForEvent('load');
    await change();
    await loaded;
    expect(await page.evaluate(() => window.__before)).toBeUndefined();
    await expect(page.locator('#user')).toHaveText(user);
    await wsReady(page);
};

const fields = (page) =>
    page.evaluate(() => {
        const value = (name) => document.querySelector(`[name=${name}]`).value;
        return { owner: value('owner'), note: value('note'), secret: value('secret') };
    });

/** What the server received with a submit now. */
const submitted = async (page) => {
    await page.locator('#save').click();
    await expect(page.locator('#saved')).not.toHaveText('');
    return JSON.parse(await page.locator('#saved').textContent());
};

const TYPED = { note: 'typed by the first user', secret: 'S3CRET-of-the-first' };
const EMPTY = { note: '', secret: '' };

/** Everything seen, compared at once: a failure then shows all of it. */
const seen = async (page) => {
    const inFields = await fields(page);
    const replayed = (await page.locator('#changed').textContent()) || null;
    return { inFields, replayed, submitted: await submitted(page) };
};

const nothingOfTheFirst = (second) => ({
    inFields: { owner: second, ...EMPTY },
    replayed: null,
    submitted: { view_of: second, fields: { owner: second, ...EMPTY } },
});

for (const [kind, path, signIn] of [
    ['the session', '/typed-values', signInBySession],
    ["the app's own login", '/typed-values/own-login', signInByCookie],
]) {
    test.describe(`typed values, by ${kind}`, () => {
        test('the same user keeps them over a reconnect', async ({ page, context, baseURL }) => {
            const user = `same-${randomUUID()}`;
            await signIn(context, user, baseURL);
            await openAndType(page, user, path);
            await reconnect(page, user);
            await expect(page.locator('#changed')).toContainText('S3CRET-of-the-first');
            expect(await seen(page)).toMatchObject({
                inFields: { owner: user, ...TYPED },
                submitted: { view_of: user, fields: { owner: user, ...TYPED } },
            });
        });

        test('another user gets none of them on a reconnect', async ({
            page,
            context,
            baseURL,
        }) => {
            const [first, second] = [`first-${randomUUID()}`, `second-${randomUUID()}`];
            await signIn(context, first, baseURL);
            await openAndType(page, first, path);
            await signIn(context, second, baseURL);
            await loadsAgain(page, () => page.evaluate(() => window._ws.close(4000)), second);
            expect(await seen(page)).toEqual(nothingOfTheFirst(second));
        });

        test('another user gets none of them when the page comes back', async ({
            page,
            context,
            baseURL,
        }) => {
            // The events of a bfcache restore, sent by hand: Chromium has none here.
            const show = (type) =>
                page.evaluate(
                    (name) =>
                        window.dispatchEvent(new PageTransitionEvent(name, { persisted: true })),
                    type,
                );
            const [first, second] = [`first-${randomUUID()}`, `second-${randomUUID()}`];
            await signIn(context, first, baseURL);
            await openAndType(page, first, path);
            await show('pagehide');
            await signIn(context, second, baseURL);
            await loadsAgain(page, () => show('pageshow'), second);
            expect(await seen(page)).toEqual(nothingOfTheFirst(second));
        });
    });
}
