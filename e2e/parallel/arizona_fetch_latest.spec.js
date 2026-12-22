import { expect, test } from '@playwright/test';

const wsReady = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));

/** A token no other test (or retry) shares, so its log is this test's alone. */
const newToken = () => `t${Date.now()}${Math.random().toString(36).slice(2)}`;

/** What the save endpoint received for `token`: `value:seq` entries, in order. */
async function log(page, token) {
    const resp = await page.request.get(`/fetch-latest/log?token=${token}`);
    expect(resp.ok()).toBe(true);
    return await resp.text();
}

/** The detail of every `type` event the page sees from now on. */
async function record(page, type) {
    await page.evaluate((t) => {
        window.__seen ??= {};
        window.__seen[t] = [];
        document.addEventListener(t, (e) => window.__seen[t].push(e.detail));
    }, type);
    return () => page.evaluate((t) => window.__seen[t], type);
}

test.describe('arizona_js:fetch on_repeat latest', () => {
    test.beforeEach(async ({ page }) => {
        await page.goto('/fetch-latest');
        await wsReady(page);
    });

    test('a GET repeat aborts the request in flight and applies only its own answer', async ({
        page,
    }) => {
        const failed = [];
        page.on('requestfailed', (r) => {
            if (r.url().includes('/fetch-latest/search')) failed.push(r.url());
        });
        const searched = await record(page, 'searched');
        const dropped = await record(page, 'arizona:fetch-dropped');
        const form = page.locator('#search-form');
        const q = page.locator('#search-q');
        await q.fill('a');
        await q.press('Enter');
        await q.fill('b');
        await q.press('Enter');
        await expect(form).toHaveAttribute('az-busy', '');
        await expect(form).not.toHaveAttribute('az-busy');
        expect(await searched()).toEqual([{ q: 'b', seq: '2' }]);
        expect(await dropped()).toEqual([
            { url: '/fetch-latest/search', method: 'GET', reason: 'superseded' },
        ]);
        await expect.poll(() => failed).toEqual([expect.stringContaining('q=a')]);
    });

    test('a POST repeat waits for the request in flight, the newest replacing the queued one', async ({
        page,
    }) => {
        const token = newToken();
        const saved = await record(page, 'saved');
        const dropped = await record(page, 'arizona:fetch-dropped');
        const form = page.locator('#save-form');
        const value = page.locator('#save-value');
        await page.locator('#save-token').evaluate((el, t) => {
            el.value = t;
        }, token);
        for (const v of ['a', 'b', 'c']) {
            await value.fill(v);
            await value.press('Enter');
        }
        await expect(form).toHaveAttribute('az-busy', '');
        await expect(form).not.toHaveAttribute('az-busy');
        // a went out at once; b was queued and then replaced by c, sent once a
        // settled -- never beside it.
        expect(await log(page, token)).toBe('a:1,c:3');
        expect(await saved()).toEqual([
            { value: 'a', seq: '1' },
            { value: 'c', seq: '3' },
        ]);
        expect(await dropped()).toEqual([
            { url: '/fetch-latest/save', method: 'POST', reason: 'superseded' },
        ]);
    });

    /** Fill the save form with `token`, then submit `a` and, while it is in flight, `b`. */
    async function submitAB(page, token) {
        const value = page.locator('#save-value');
        await page.locator('#save-token').evaluate((el, t) => {
            el.value = t;
        }, token);
        await value.fill('a');
        await value.press('Enter');
        await value.fill('b');
        await value.press('Enter');
    }

    // Leaving the page cancels `a`, which the browser reports as a failure before
    // `pagehide`: `b`, queued behind a request that got no answer, is not sent. `a`
    // reaches the server, and its answer is held until the new page has committed,
    // so it can never land before the unload.
    test('a full page load sends nothing queued behind the request it cancels', async ({
        page,
    }) => {
        const token = newToken();
        /** @type {Array<() => Promise<void>>} */ const held = [];
        let reached;
        const answered = new Promise((r) => {
            reached = r;
        });
        await page.route('**/fetch-latest/save', async (route) => {
            if (held.length > 0) return route.continue();
            const response = await route.fetch();
            held.push(() => route.fulfill({ response }).catch(() => {}));
            reached();
        });
        await submitAB(page, token);
        await answered;
        await page.goto('/fetch-repeat');
        await Promise.all(held.map((release) => release()));
        await page.waitForTimeout(800);
        expect(await log(page, token)).toBe('a:1');
    });

    // `a` reaches the server, then the client loses the connection: the server may
    // still apply it, so `b` is not sent after it, and is reported.
    test('a request ahead that gets no answer drops the one queued behind it', async ({ page }) => {
        const token = newToken();
        const dropped = await record(page, 'arizona:fetch-dropped');
        let first = true;
        await page.route('**/fetch-latest/save', async (route) => {
            if (!first) return route.continue();
            first = false;
            route.fetch().catch(() => {});
            setTimeout(() => route.abort('connectionreset').catch(() => {}), 100);
        });
        await submitAB(page, token);
        const form = page.locator('#save-form');
        await expect(form).not.toHaveAttribute('az-busy');
        await page.waitForTimeout(800);
        expect(await log(page, token)).toBe('a:1');
        expect(await dropped()).toEqual([
            { url: '/fetch-latest/save', method: 'POST', reason: 'failed' },
        ]);
    });
});
