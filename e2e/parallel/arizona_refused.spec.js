import net from 'node:net';
import { test as base, expect } from '@playwright/test';

// The page's user signs out or is banned while its socket is down: the route refuses
// the reconnect, and the page loads itself to show what the refusal says.

/**
 * What stands between the browser and the app: it relays, or answers for the app
 * (`status`), as a load balancer does with the app gone, or answers nothing (`down`).
 * `other-node` relays to an app that has no `/members` route, `no-socket` relays all but
 * the WebSocket upgrades.
 */
async function startGateway(appPort) {
    const open = new Set();
    /** @type {string[]} request lines of the WebSocket upgrades, relayed or not */
    const upgrades = [];
    /** @type {'app'|'other-node'|'no-socket'|'down'|number} */
    let mode = 'app';
    const server = net.createServer((client) => {
        open.add(client);
        client.on('close', () => open.delete(client));
        client.on('error', () => {});
        client.once('data', (head) => {
            const line = head.toString('latin1').split('\r\n')[0];
            if (line.startsWith('GET /ws')) upgrades.push(line);
            if (mode === 'down' || (mode === 'no-socket' && line.startsWith('GET /ws')))
                return client.destroy();
            if (typeof mode === 'number') {
                const body = '<h1>Gateway</h1>';
                return client.end(
                    `HTTP/1.1 ${mode} Gateway\r\ncontent-type: text/html\r\n` +
                        `content-length: ${body.length}\r\nconnection: close\r\n\r\n${body}`,
                );
            }
            const app = net.connect(appPort, 'localhost');
            app.on('error', () => client.destroy());
            app.on('close', () => client.destroy());
            client.on('close', () => app.destroy());
            app.write(
                mode === 'other-node'
                    ? Buffer.from(
                          head
                              .toString('latin1')
                              .replace('_az_path=%2Fmembers', '_az_path=%2Fgone'),
                          'latin1',
                      )
                    : head,
            );
            app.pipe(client);
            client.pipe(app);
        });
    });
    await new Promise((resolve) => server.listen(0, resolve));
    return {
        url: `http://localhost:${/** @type {net.AddressInfo} */ (server.address()).port}`,
        upgrades,
        /** Every connection through it ends, and the next ones get `m`. */
        set(m) {
            mode = m;
            for (const s of open) s.destroy();
        },
        /** The next connections get `m`; the ones it has go on. */
        next(m) {
            mode = m;
        },
        stop: () => {
            for (const s of open) s.destroy();
            return new Promise((resolve) => server.close(resolve));
        },
    };
}

const test = base.extend({
    gateway: async ({ baseURL }, use) => {
        const gateway = await startGateway(Number(new URL(baseURL).port));
        await use(gateway);
        await gateway.stop();
    },
});

const live = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-connected'));
const dead = (page) =>
    page.waitForFunction(() => document.documentElement.classList.contains('az-disconnected'));

const signIn = async (context, user) =>
    expect((await context.request.post(`/members/login?user=${user}`)).status()).toBe(204);
/** Revokes the user's logins; `request` talks to the app itself. */
const ban = async (request, user) =>
    expect((await request.post(`/members/ban?user=${user}`)).status()).toBe(200);

/** A live members page opened through the gateway, and the document loads it asks for. */
async function membersPage(context, gateway, user, path = '/members') {
    await signIn(context, user);
    const page = await context.newPage();
    await page.goto(gateway.url + path);
    await live(page);
    const loads = [];
    page.on('request', (r) => {
        if (r.isNavigationRequest()) loads.push(new URL(r.url()).pathname);
    });
    return { page, loads };
}

const newUser = () => `user-${crypto.randomUUID()}`;

test('a page whose login ended while its socket was down shows the login page', async ({
    context,
    gateway,
    request,
}) => {
    const user = newUser();
    const { page, loads } = await membersPage(context, gateway, user);
    const entries = await page.evaluate(() => {
        document.addEventListener('arizona:disconnected', ({ detail }) => {
            sessionStorage.heard = `${sessionStorage.heard ?? ''}${JSON.stringify(detail)}\n`;
        });
        return history.length;
    });
    gateway.set('down');
    await dead(page);
    await ban(request, user);
    gateway.set('app');

    await page.waitForURL('**/login');
    await expect(page.locator('h1')).toHaveText('Sign in');
    // One load, in place of the page's own history entry.
    expect(loads).toEqual(['/members', '/login']);
    expect(await page.evaluate(() => history.length)).toBe(entries);
    // What the page was told, in time to save its state.
    const heard = await page.evaluate(() => sessionStorage.heard.trim().split('\n'));
    // Each names its own request: the dropped socket's from its connect frame, the
    // refused upgrade's from its close reason.
    const told = heard.map((d) => JSON.parse(d));
    expect(told).toEqual([
        {
            code: 1006,
            reloadInMs: null,
            willReconnect: true,
            requestId: expect.stringMatching(/^[0-9a-f]{16}$/),
        },
        {
            code: 4502,
            reloadInMs: 0,
            willReconnect: true,
            requestId: expect.stringMatching(/^[0-9a-f]{16}$/),
        },
    ]);
    expect(told[0].requestId).not.toBe(told[1].requestId);
});

test('a save in flight, and the one queued behind it, reach the server before the page leaves', async ({
    context,
    gateway,
    request,
}) => {
    test.setTimeout(45000);
    const user = newUser();
    const { page } = await membersPage(context, gateway, user);
    const token = crypto.randomUUID();
    const log = async () => (await request.get(`/fetch-latest/log?token=${token}`)).text();
    expect((await request.post(`/fetch-latest/hold?token=${token}`)).status()).toBe(204);
    gateway.set('no-socket');
    await dead(page);
    await ban(request, user);
    await page.evaluate((token) => {
        const form = document.createElement('form');
        form.method = 'post';
        const save = [22, '/fetch-latest/save', { method: 'post', on_repeat: 'latest' }];
        form.setAttribute('az-submit', JSON.stringify([save]));
        form.innerHTML = `<input name="token" value="${token}"><input name="value" value="one">`;
        document.body.append(form);
        form.requestSubmit();
        form.elements.namedItem('value').value = 'two';
        form.requestSubmit();
    }, token);
    await expect.poll(log).toMatch(/^one:[^,]*$/);
    const before = gateway.upgrades.length;
    gateway.next('app');
    await expect.poll(() => gateway.upgrades.length, { timeout: 8000 }).toBeGreaterThan(before);
    // Refused: a load would show within this.
    await page.waitForTimeout(1000);
    await expect(page).toHaveURL(/\/members$/);
    expect((await request.post(`/fetch-latest/release?token=${token}`)).status()).toBe(204);
    await page.waitForURL('**/login', { timeout: 20000 });
    expect(await log()).toMatch(/^one:[^,]*,two:[^,]*$/);
});

test('the flash a refusal sets shows once', async ({ context, gateway, request }) => {
    const user = newUser();
    const { page } = await membersPage(context, gateway, user, '/members/flash');
    gateway.set('down');
    await dead(page);
    await ban(request, user);
    gateway.set('app');

    await page.waitForURL('**/login');
    await expect(page.getByText('Your login ended.')).toHaveCount(1);
    await page.reload();
    await expect(page.locator('h1')).toHaveText('Sign in');
    await expect(page.getByText('Your login ended.')).toHaveCount(0);
});

test('a page still allowed reconnects in place', async ({ context, gateway }) => {
    const { page, loads } = await membersPage(context, gateway, newUser());
    gateway.set('down');
    await dead(page);
    gateway.set('app');
    await live(page);
    await page.locator('#inc').click();
    await expect(page.locator('#count')).toHaveText('1');
    expect(loads).toEqual([]);
});

// What answers for an app that is gone says nothing about the page, whatever the status:
// a browser shows the page's script none.
test('a 403 answered for the app while it is gone loads nothing', async ({ context, gateway }) => {
    test.setTimeout(30000);
    const { page, loads } = await membersPage(context, gateway, newUser());
    gateway.set(403);
    await dead(page);
    const before = gateway.upgrades.length;
    await expect.poll(() => gateway.upgrades.length, { timeout: 10000 }).toBe(before + 2);
    gateway.set('app');
    await live(page);
    await page.locator('#inc').click();
    await expect(page.locator('#count')).toHaveText('1');
    expect(loads).toEqual([]);
});

test('a node that does not know the route yet loads nothing', async ({ context, gateway }) => {
    test.setTimeout(30000);
    const { page, loads } = await membersPage(context, gateway, newUser());
    await page.evaluate(() => {
        window.__same = true;
    });
    gateway.set('other-node');
    await dead(page);
    const before = gateway.upgrades.length;
    await expect.poll(() => gateway.upgrades.length, { timeout: 10000 }).toBe(before + 2);
    gateway.set('app');
    await live(page);
    expect(await page.evaluate(() => window.__same)).toBe(true);
    expect(loads).toEqual([]);
});

// The browser is already leaving, for an answer a load of ours would throw away. The
// slowest outlives an attempt at the backoff's cap.
for (const [what, method, ms] of [
    ['a native form POST', 'post', 15000],
    ['a plain link', 'get', 4000],
]) {
    test(`${what} under way as the refusal lands gets its answer`, async ({
        context,
        gateway,
        request,
    }) => {
        test.setTimeout(45000);
        const user = newUser();
        const { page, loads } = await membersPage(context, gateway, user);
        gateway.set('down');
        await dead(page);
        await ban(request, user);
        gateway.set('app');
        const before = gateway.upgrades.length;
        await page.evaluate(
            ([method, url]) => {
                const el = document.createElement(method === 'post' ? 'form' : 'a');
                document.body.append(el);
                if (el instanceof HTMLFormElement) {
                    el.method = 'post';
                    el.action = url;
                    el.submit();
                } else {
                    /** @type {HTMLAnchorElement} */ (el).href = url;
                    el.click();
                }
            },
            [method, `/_test/slow?ms=${ms}`],
        );
        await expect(page.locator('h1')).toHaveText(`Answered ${method.toUpperCase()}`, {
            timeout: 30000,
        });
        expect(gateway.upgrades.length).toBeGreaterThan(before);
        expect(loads).toEqual(['/_test/slow']);
    });
}

test('a load the user cancels leaves the page, which goes on retrying without asking again', async ({
    context,
    gateway,
    request,
}) => {
    test.setTimeout(60000);
    const user = newUser();
    const { page } = await membersPage(context, gateway, user);
    let prompts = 0;
    page.on('dialog', (d) => {
        prompts++;
        return d.dismiss();
    });
    // A browser prompts only for a page the user has touched.
    await page.locator('#inc').click();
    await expect(page.locator('#count')).toHaveText('1');
    await page.evaluate(() => {
        window.__same = true;
        window.addEventListener('beforeunload', (e) => {
            e.preventDefault();
            e.returnValue = '';
        });
    });
    gateway.set('down');
    await dead(page);
    await ban(request, user);
    gateway.set('app');

    await expect.poll(() => prompts, { timeout: 10000 }).toBe(1);
    const before = gateway.upgrades.length;
    await expect.poll(() => gateway.upgrades.length, { timeout: 15000 }).toBe(before + 1);
    await dead(page);
    // Signed in again, the same document is live at the next attempt.
    await signIn(context, user);
    await page.waitForFunction(
        () => document.documentElement.classList.contains('az-connected') && window.__same,
        null,
        { timeout: 20000 },
    );
    await expect(page.locator('#count')).toHaveText('0');
    expect(prompts).toBe(1);
});

test('a page whose first connect is refused stays as it is', async ({
    context,
    gateway,
    request,
}) => {
    const user = newUser();
    await signIn(context, user);
    const page = await context.newPage();
    // The login ends between the page and its socket.
    await page.route('**/arizona.min.js', async (route) => {
        await ban(request, user);
        await route.continue();
    });
    let loads = 0;
    page.on('request', (r) => {
        if (r.isNavigationRequest()) loads++;
    });
    await page.goto(`${gateway.url}/members`);
    await expect.poll(() => gateway.upgrades.length, { timeout: 10000 }).toBe(3);
    expect(gateway.upgrades.some((u) => u.includes('_az_refusal'))).toBe(false);
    await expect(page).toHaveURL(/\/members$/);
    expect(loads).toBe(1);
});

test('a page whose own query asks for refusals does not loop', async ({ context, baseURL }) => {
    await context.addCookies([{ name: 'az_e2e_gate', value: '1', url: baseURL }]);
    const page = await context.newPage();
    let loads = 0;
    page.on('request', (r) => {
        if (r.isNavigationRequest()) loads++;
    });
    await page.goto('/upgrade-gate?_az_refusal=1');
    await page.waitForTimeout(3000);
    expect(loads).toBe(1);
});
