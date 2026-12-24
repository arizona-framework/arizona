import { expect, test } from '@playwright/test';
import { NativeClient } from '../utils/json_client.js';

// JSON wire -- a close names its request: a crash's 4500/4501 carries the request's
// ID as its reason, any close of a socket that connected the ID its connect frame
// named, and the reference client hands it to `ondisconnect`, as the web client's
// `arizona:disconnected` does.
test.describe('JSON wire -- crash', () => {
    test('a mount failure names its request', async ({ baseURL }) => {
        const client = new NativeClient(baseURL, '/json/crash');
        const disconnects = [];
        client.ondisconnect = (detail) => disconnects.push(detail);
        client.connect().catch(() => {});
        try {
            await expect
                .poll(() => disconnects[0], { timeout: 5000 })
                .toEqual({
                    code: 4501,
                    requestId: expect.stringMatching(/^[0-9a-f]{16}$/),
                });
        } finally {
            client.close();
        }
    });

    // Any other close names the socket too: the ID its connect frame carried.
    test('a deliberate end names the socket from its connect frame', async ({ baseURL }) => {
        const client = new NativeClient(baseURL, '/json/ender');
        const disconnects = [];
        client.ondisconnect = (detail) => disconnects.push(detail);
        await client.connect();
        try {
            client.pushEvent('end');
            await expect
                .poll(() => disconnects[0], { timeout: 5000 })
                .toEqual({ code: 1000, requestId: expect.stringMatching(/^[0-9a-f]{16}$/) });
        } finally {
            client.close();
        }
    });
});
