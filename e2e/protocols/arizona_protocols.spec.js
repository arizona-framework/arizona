import { createHash, randomUUID } from 'node:crypto';
import { createReadStream } from 'node:fs';
import { connect } from 'node:tls';
import { test as base, chromium, expect } from '@playwright/test';
import { backAsksFor } from '../utils/back.js';

// What a user does on a site, over TLS with each version of HTTP. A browser falls back to
// another version without a word, so every test ends by asking which one each answer took.
// Not a live page's WebSocket: the browser opens that one over HTTP/1.1 beside HTTP/3.

// `version` as Playwright names it.
const VERSIONS = [
    { name: 'HTTP/1.1', offset: 0, version: 'HTTP/1.1' },
    { name: 'HTTP/2', offset: 1, version: 'HTTP/2.0' },
    { name: 'HTTP/3', offset: 2, version: 'h3' },
];

/**
 * The hash Chromium knows the server's key by. The certificate is made when the server
 * starts, so it is asked for rather than kept in a file.
 * @param {number} port
 * @returns {Promise<string>}
 */
const keyHash = (port) =>
    new Promise((resolve, reject) => {
        const socket = connect({ host: 'localhost', port, rejectUnauthorized: false }, () => {
            const key = socket.getPeerX509Certificate()?.publicKey;
            socket.destroy();
            if (key === undefined) return reject(new Error('the server sent no certificate'));
            const spki = key.export({ type: 'spki', format: 'der' });
            resolve(createHash('sha256').update(spki).digest('base64'));
        });
        socket.on('error', reject);
    });

for (const { name, offset, version } of VERSIONS) {
    const test = base.extend({
        // biome-ignore lint/correctness/noEmptyPattern: Playwright reads the pattern
        answers: async ({}, use) => {
            await use([]);
        },
        page: async ({ answers }, use, testInfo) => {
            const port = testInfo.project.metadata.tlsPort + offset;
            const args = [`--ignore-certificate-errors-spki-list=${await keyHash(port)}`];
            if (name === 'HTTP/3') {
                // The server listens on IPv4. Over TCP a browser tries both, over QUIC it
                // gives up where `localhost` is `::1` first.
                args.push('--host-resolver-rules=MAP localhost 127.0.0.1');
                args.push(`--origin-to-force-quic-on=localhost:${port}`);
            }
            const browser = await chromium.launch({ args });
            const context = await browser.newContext({ baseURL: `https://localhost:${port}` });
            context.on('response', (r) => {
                const { pathname } = new URL(r.url());
                answers.push(r.httpVersion().then((used) => [pathname, used]));
            });
            const page = await context.newPage();
            await use(page);
            await browser.close();
        },
    });

    /** All answers so far came over the version under test, those of `paths` among them. */
    const expectAnswers = async (answers, ...paths) => {
        const took = await Promise.all(answers);
        expect(took.filter(([, used]) => used !== version)).toEqual([]);
        expect(took.map(([path]) => path)).toEqual(expect.arrayContaining(paths));
    };

    const post = (page, url) =>
        page.evaluate(async (to) => (await fetch(to, { method: 'POST' })).status, url);

    /** The hash of a body fetched whole, and the one the server gave for it. */
    const fetchLarge = (page, url) =>
        page.evaluate(async (from) => {
            const response = await fetch(from);
            const body = await response.arrayBuffer();
            const hash = new Uint8Array(await crypto.subtle.digest('SHA-256', body)).toHex();
            return { size: body.byteLength, right: hash === response.headers.get('x-sha256') };
        }, url);

    const LARGE = { size: 20_000_000, right: true };

    test.describe(name, () => {
        test('a login, a live page and Back after the logout', async ({ page, answers }) => {
            const user = `tls-${randomUUID()}`;
            await page.goto('/login');
            expect(await post(page, `/members/login?user=${user}`)).toBe(204);
            await page.goto('/members');
            await expect(page.locator('#user')).toHaveText(user);
            await page.locator('#inc').click();
            await expect(page.locator('#count')).toHaveText('1');

            await page.goto('/login');
            expect(await post(page, '/members/logout')).toBe(200);
            expect((await backAsksFor(page, '/members')).status()).toBe(302);
            await expect(page).toHaveURL('/login');
            await expect(page.getByRole('heading', { name: 'Sign in' })).toBeVisible();
            await expect(page.locator('body')).not.toContainText(user);
            await expectAnswers(answers, '/login', '/members/login', '/members', '/members/logout');
        });

        test('a navigate and a form of a live page', async ({ page, answers }) => {
            await page.goto('/about');
            await expect(page.locator('html')).toHaveClass(/az-connected/);
            await page.evaluate(() => {
                /** @type {any} */ (window).sameDocument = true;
            });
            await page.getByRole('link', { name: 'Home' }).click();
            await expect(page).toHaveURL('/');
            await expect(page.locator('#status')).toHaveText('Connected');
            expect(await page.evaluate(() => /** @type {any} */ (window).sameDocument)).toBe(true);

            await page.locator('#add-todo input').fill('over TLS');
            await page.getByRole('button', { name: 'Add Todo' }).click();
            await expect(page.locator('ul input').last()).toHaveValue('over TLS');
            await expectAnswers(answers, '/about');
        });

        for (const way of ['buffered', 'stream', 'sendfile']) {
            test(`a large answer, sent as ${way}`, async ({ page, answers }) => {
                await page.goto('/about');
                expect(await fetchLarge(page, `/large/${way}`)).toEqual(LARGE);
                await expectAnswers(answers, `/large/${way}`);
            });
        }

        test('large answers side by side, with a small one between them', async ({
            page,
            answers,
        }) => {
            await page.goto('/about');
            const all = await Promise.all([
                fetchLarge(page, '/large/buffered?a'),
                fetchLarge(page, '/large/stream?a'),
                fetchLarge(page, '/large/sendfile?a'),
                fetchLarge(page, '/large/stream?b'),
                post(page, `/members/login?user=${randomUUID()}`),
            ]);
            expect(all).toEqual([LARGE, LARGE, LARGE, LARGE, 204]);
            await expectAnswers(
                answers,
                '/large/buffered',
                '/large/stream',
                '/large/sendfile',
                '/members/login',
            );
        });

        test('an answer nobody reads holds up no other', async ({ page, answers }) => {
            await page.goto('/about');
            const got = await page.evaluate(async () => {
                const held = await fetch('/large/stream');
                const reader = /** @type {ReadableStream} */ (held.body).getReader();
                let size = (await reader.read()).value.length;
                const small = (await fetch('/export.csv')).status;
                for (let r = await reader.read(); !r.done; r = await reader.read())
                    size += r.value.length;
                return { small, size };
            });
            expect(got).toEqual({ small: 200, size: LARGE.size });
            await expectAnswers(answers, '/large/stream', '/export.csv');
        });

        test('a large body sent to the server', async ({ page, answers }) => {
            await page.goto('/about');
            const right = await page.evaluate(async () => {
                const body = new Uint32Array(2_000_000).map((_, i) => i);
                const answer = await fetch('/large/upload', { method: 'POST', body });
                const hash = new Uint8Array(await crypto.subtle.digest('SHA-256', body)).toHex();
                return [answer.status, (await answer.text()) === hash];
            });
            expect(right).toEqual([200, true]);
            await expectAnswers(answers, '/large/upload');
        });

        test('a file download', async ({ page, answers }) => {
            await page.goto('/about');
            const [download, sha256] = await Promise.all([
                page.waitForEvent('download'),
                page.evaluate(async () => {
                    const link = document.createElement('a');
                    link.href = '/large.bin';
                    link.click();
                    const head = await fetch('/large/buffered');
                    await head.body?.cancel();
                    return head.headers.get('x-sha256');
                }),
            ]);
            expect(download.suggestedFilename()).toBe('large.bin');
            const hash = createHash('sha256');
            for await (const chunk of createReadStream(await download.path())) hash.update(chunk);
            expect(hash.digest('hex')).toBe(sha256);
            await expectAnswers(answers, '/large.bin', '/large/buffered');
        });
    });
}
