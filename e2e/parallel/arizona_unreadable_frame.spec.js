import { expect, test } from '@playwright/test';

// A frame the worker cannot read is lost: the worker closes the socket and the
// reconnect's resync repairs the page, which would otherwise stay stale.

const WORKER = '**/arizona-worker*.js';

/** Corrupts the first diff frame that reaches the worker, on its first socket only.
 * Block-scoped: a top-level name could clash with the worker's own. */
const PRELUDE = `{
    const Native = self.WebSocket;
    let corrupted = false;
    self.WebSocket = class extends Native {
        set onmessage(fn) {
            super.onmessage = (e) => {
                const diff = !corrupted && e.data.includes('"o"');
                if (diff) corrupted = true;
                fn(diff ? new MessageEvent('message', { data: e.data.slice(0, -1) }) : e);
            };
        }
    };
}
`;

test('a page whose worker cannot read a frame reconnects and stays usable', async ({
    page,
    context,
    browserName,
}) => {
    // Chromium refuses a socket from a fulfilled worker script without it; WebKit has no
    // such permission, nor the need.
    if (browserName !== 'webkit') await context.grantPermissions(['local-network-access']);
    await page.route(WORKER, async (route) => {
        const response = await route.fetch();
        await route.fulfill({ response, body: PRELUDE + (await response.text()) });
    });
    await page.addInitScript(() => {
        const w = /** @type {any} */ (window);
        w.__azConnEvents = [];
        w.__azErrors = 0;
        window.addEventListener('error', () => w.__azErrors++);
        for (const type of ['arizona:connected', 'arizona:disconnected']) {
            document.addEventListener(type, (e) =>
                w.__azConnEvents.push([type, /** @type {CustomEvent} */ (e).detail]),
            );
        }
    });
    // The mount's own message flips the status: that diff is the corrupted frame.
    await page.goto('/');
    await expect
        .poll(() => page.evaluate(() => /** @type {any} */ (window).__azConnEvents.slice(-2)))
        .toEqual([
            [
                'arizona:disconnected',
                // The socket's own ID, from its connect frame: the close is the client's.
                {
                    code: 4500,
                    reloadInMs: null,
                    willReconnect: true,
                    requestId: expect.stringMatching(/^[0-9a-f]{16}$/),
                },
            ],
            ['arizona:connected', { reconnect: expect.any(Boolean) }],
        ]);
    await expect(page.locator('#status')).toHaveText('Connected');
    expect(await page.evaluate(() => /** @type {any} */ (window).__azErrors)).toBe(1);

    await page.getByRole('button', { name: 'Add +1 to both' }).click();
    await expect(page.locator('#counter')).toContainText('1');
});
