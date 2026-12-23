import { expect, test } from '@playwright/test';
import { NativeClient } from '../utils/json_client.js';

// JSON wire -- a crash names its request: the server's 4500/4501 close carries
// the request's ID as its reason, the ID its log line names, and the reference
// client hands it to `ondisconnect`, as the web client's `arizona:disconnected` does.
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
});
