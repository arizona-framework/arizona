// @ts-check
import { defineConfig } from '@playwright/test';

const PORT = process.env.PORT || '4041';
// One TLS listener per HTTP version, on this port and the two after it (e2e/protocols).
const TLS_PORT = process.env.TLS_PORT || String(Number(PORT) + 1);
const BASE_URL = `http://localhost:${PORT}`;

export default defineConfig({
    timeout: 15000,
    fullyParallel: true,
    // One retry on CI, none locally. A retried test is reported as `flaky`
    // rather than passing silently, so a timing-dependent failure still shows
    // up -- it just doesn't fail the whole job on a single bad roll.
    retries: process.env.CI ? 1 : 0,
    use: {
        baseURL: BASE_URL,
        // The CI job uploads `test-results/` when the e2e step fails, which was
        // empty without these: a flake failed the job with nothing to look at.
        // The trace rides the retry (the run that already knows it is suspect),
        // the screenshot is cheap enough to take on every failure.
        trace: 'on-first-retry',
        screenshot: 'only-on-failure',
    },
    projects: [
        {
            name: 'chromium',
            testDir: './e2e/parallel',
            use: { browserName: 'chromium' },
        },
        {
            // The same specs in Firefox, whose history, page loads, forms and socket
            // closes differ from Chromium's.
            name: 'firefox',
            testDir: './e2e/parallel',
            use: { browserName: 'firefox' },
        },
        {
            // And in WebKit, Safari's engine.
            name: 'webkit',
            testDir: './e2e/parallel',
            use: { browserName: 'webkit' },
        },
        {
            // Specs that disturb every connection on the server: the drain spec
            // soft-drains the whole listener, and the reload spec turns the dev
            // reloader on, so every socket opened before it fires closes `1001`
            // and remounts its view, empty. Either one beside another spec resets
            // that spec's page mid-test, so this project waits for the others
            // (`dependencies`) and then runs alone, one spec at a time. Isolation
            // of per-test *state* is not this project's job -- `arizona_chat`
            // scopes its pubsub channel to the room in the URL.
            name: 'sequential',
            testDir: './e2e/sequential',
            fullyParallel: false,
            workers: 1,
            dependencies: ['chromium', 'firefox', 'webkit', 'json', 'protocols'],
        },
        {
            // Native (JSON) wire e2e: a real WebSocket client (no browser),
            // exercising the ?json render target end-to-end.
            name: 'json',
            testDir: './e2e/json',
        },
        {
            // The same walk over TLS with HTTP/1.1, HTTP/2 and HTTP/3. Chromium only: it
            // can be told to speak HTTP/3 to an origin, and which certificate to take.
            name: 'protocols',
            testDir: './e2e/protocols',
            timeout: 60000,
            metadata: { tlsPort: Number(TLS_PORT) },
        },
    ],
    webServer: {
        command: './scripts/start_test_server.sh',
        url: BASE_URL,
        reuseExistingServer: !process.env.CI,
        stdout: 'pipe',
        stderr: 'pipe',
        timeout: 30000,
        env: {
            ERLANG_EXTRA_ARGS: '-noshell',
            PORT,
            TLS_PORT,
        },
    },
});
