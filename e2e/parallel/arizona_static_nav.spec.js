import { test as base, expect } from '@playwright/test';
import { scrollBehavior, scrollOnceShown, scrollSmoothly } from '../utils/scroll.js';
import { serveStatic } from '../utils/static_host.js';

// ---------------------------------------------------------------------------
// az_navigate between the pages of a site arizona_static generated, on a plain
// file host: the static client swaps the next page's view in, and loads the page
// whenever a swap could show something a load would not.
// ---------------------------------------------------------------------------

const SITE = '_build/e2e-static-nav';

const test = base.extend({
    // biome-ignore lint/correctness/noEmptyPattern: Playwright reads the fixtures used off it.
    host: async ({}, use) => {
        const host = await serveStatic(SITE);
        await use(host);
        host.close();
    },
    /** Page A, its document marked so a test can tell a swap from a load. */
    site: async ({ page, host }, use) => {
        const errors = [];
        page.on('pageerror', (e) => errors.push(String(e)));
        await page.goto(`${host.url}/a/`);
        await page.waitForFunction(() => window.stop);
        await page.evaluate(() => {
            window.first = true;
        });
        host.log.length = 0;
        await use(page);
        expect(errors).toEqual([]);
    },
});

const seesPage = (page, title) => expect(page.locator('h1')).toHaveText(title);
const swapped = (page) => page.evaluate(() => window.first === true);
const scrollY = (page) => page.evaluate(() => Math.round(window.scrollY));
const path = (page) => {
    const u = new URL(page.url());
    return u.pathname + u.hash;
};
/**
 * The pages asked for, without the request for page A's own policy, which the first
 * navigation makes before its page's: WebKit asks the host, the others their cache.
 */
const asked = ({ log }) => (log[0] === 'empty /a/' ? log.slice(1) : log);
/** Give the link in the layout another target. */
const pointAt = (page, href) =>
    page.evaluate((href) => document.getElementById('nav-b').setAttribute('href', href), href);
/** Hold back the answer to `pathname` until the returned function is called. */
const holdBack = (host, pathname) => {
    let release;
    host.slow[pathname] = new Promise((done) => {
        release = done;
    });
    return release;
};

test.describe('a swap', () => {
    test('replaces the view and leaves the layout', async ({ site, host }) => {
        await site.fill('#chrome', 'typed');
        await site.click('#nav-b');
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(true);
        expect(path(site)).toBe('/b/');
        await expect(site.locator('#chrome')).toHaveValue('typed');
        expect(asked(host)).toEqual(['empty /b/']);
    });

    test('brings the title and the metadata of the new page', async ({ site }) => {
        await site.click('#nav-b');
        await expect(site).toHaveTitle('B');
        const head = () =>
            site.evaluate(() => [
                Array.from(document.head.querySelectorAll('meta[name],meta[property]'), (m) =>
                    m.getAttribute('content'),
                ),
                Array.from(document.head.querySelectorAll('link'), (l) => l.getAttribute('href')),
                Array.from(document.head.querySelectorAll('script'), (s) => s.textContent),
                document.head.querySelectorAll('meta[charset]').length,
            ]);
        expect(await head()).toEqual([['About B', 'B'], ['/b/'], ['{"name":"B"}'], 1]);
    });

    test('destroys and mounts the hooks, the title in place', async ({ site }) => {
        await site.click('#nav-b');
        await seesPage(site, 'B');
        expect(await site.evaluate(() => window.log)).toEqual([
            'mounted A A',
            'destroyed A',
            'mounted B B',
        ]);
    });

    test('runs the events only the new page proves', async ({ site }) => {
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await expect(site.locator('#hook')).not.toHaveAttribute('hidden');
        await site.dblclick('#dbl');
        await expect(site.locator('#hook')).toHaveAttribute('hidden');
    });

    test('shows the choice of a select and the initial of a ?local', async ({ site }) => {
        await expect(site.locator('#choice')).toHaveValue('1');
        await site.click('#set');
        await expect(site.locator('#local')).toHaveText('changed');
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await expect(site.locator('#choice')).toHaveValue('2');
        await expect(site.locator('#local')).toHaveText('initial');
        await site.click('#set');
        await expect(site.locator('#local')).toHaveText('changed');
    });

    for (const id of ['patch', 'go'])
        test(`answers #${id}`, async ({ site }) => {
            await site.click(`#${id}`);
            await seesPage(site, 'B');
            expect(await swapped(site)).toBe(true);
            await site.goBack();
            await seesPage(site, 'A');
        });

    test('replaces the entry, the scroll kept', async ({ site }) => {
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await site.click('#nav-a');
        await seesPage(site, 'A');
        const entries = await site.evaluate(() => history.length);
        await site.evaluate(() => window.scrollTo(0, 100));
        await site.evaluate(() => document.getElementById('go-replace').click());
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(true);
        expect(await scrollY(site)).toBe(100);
        expect(await site.evaluate(() => history.length)).toBe(entries);
        await site.goBack();
        await seesPage(site, 'B');
        await site.goBack();
        await seesPage(site, 'A');
    });

    test('scrolls to the top, or not under az-noscroll', async ({ site }) => {
        const clickFrom = async (y, id) => {
            await site.evaluate((y) => window.scrollTo(0, y), y);
            await site.evaluate((id) => document.getElementById(id).click(), id);
            await seesPage(site, 'B');
        };
        await clickFrom(500, 'noscroll');
        expect(await scrollY(site)).toBe(500);
        await site.click('#nav-a');
        await seesPage(site, 'A');
        await clickFrom(500, 'nav-b');
        await expect.poll(() => scrollY(site)).toBe(0);
    });

    // As a load does: the page must not slide there under the reader's eyes.
    test('scrolls at once under a smooth scroll-behavior', async ({ site, host }) => {
        await scrollSmoothly(site);
        await site.evaluate(() => window.scrollTo({ top: 900, behavior: 'instant' }));
        await site.evaluate(() => document.getElementById('nav-b').click());
        expect(await scrollOnceShown(site, 'B')).toBe(0);
        // Held back: Firefox starts for the scroll before the page is here.
        const release = holdBack(host, '/a/');
        await site.evaluate(() => history.back());
        await expect.poll(() => path(site)).toBe('/a/');
        setTimeout(release, 50);
        expect(await scrollOnceShown(site, 'A')).toBe(900);
        expect(await swapped(site)).toBe(true);
        await expect.poll(() => scrollBehavior(site)).toBe('smooth');
    });

    // Firefox goes to a fragment once in a document.
    test('scrolls to a fragment of the page each time', async ({ site }) => {
        for (let i = 0; i < 2; i++) {
            await site.evaluate(() => document.getElementById('far').click());
            await seesPage(site, 'B');
            await expect.poll(() => scrollY(site)).toBeGreaterThan(500);
            await site.evaluate(() => document.getElementById('nav-a').click());
            await seesPage(site, 'A');
            await expect.poll(() => scrollY(site)).toBe(0);
        }
        expect(await swapped(site)).toBe(true);
    });

    test('shows a fragment with what holds it each time', async ({ site }) => {
        await site.route('**/b/', async (route) => {
            const response = await route.fetch();
            const held = '<details><p id="held">held</p></details></h1>';
            await route.fulfill({
                response,
                body: (await response.text()).replace('</h1>', held),
            });
        });
        await pointAt(site, '/b/#held');
        for (let i = 0; i < 2; i++) {
            await site.evaluate(() => document.getElementById('nav-b').click());
            await expect(site.locator('#held')).toBeVisible();
            await site.evaluate(() => document.getElementById('nav-a').click());
            await expect(site.locator('#held')).toHaveCount(0);
        }
        expect(await swapped(site)).toBe(true);
    });

    // WebKit loses the page's entry on the way, and aborts what the client navigates to.
    test('a link still goes somewhere after Back over a fragment from another site', async ({
        site,
        host,
    }) => {
        await site.evaluate(() => document.getElementById('near').click());
        await expect.poll(() => path(site)).toBe('/a/#deep');
        await site.goto(`${host.url.replace('127.0.0.1', 'localhost')}/none/`);
        await site.goBack();
        await seesPage(site, 'A');
        await site.waitForFunction(() => window.stop);
        await site.goBack();
        await expect.poll(() => path(site)).toBe('/a/');
        await seesPage(site, 'A');
        await site.waitForFunction(() => window.stop);
        await site.evaluate(() => document.getElementById('nav-b').click());
        await seesPage(site, 'B');
        expect(path(site)).toBe('/b/');
    });

    // On such a page a Back to another page reloads: these are of the page on screen.
    test('Back over a fragment from another site keeps a page app code wrote entries for', async ({
        site,
        host,
    }) => {
        await site.evaluate(() => document.getElementById('near').click());
        await site.goto(`${host.url.replace('127.0.0.1', 'localhost')}/none/`);
        for (const at of ['/a/#deep', '/a/']) {
            await site.goBack();
            await expect.poll(() => path(site)).toBe(at);
            await seesPage(site, 'A');
            await site.waitForFunction(() => window.stop);
        }
        await site.fill('#chrome', 'typed');
        await site.evaluate(() => {
            history.pushState(null, '', '/a/?tab=1');
            document.getElementById('near').click();
        });
        await expect.poll(() => path(site)).toBe('/a/#deep');
        await site.waitForTimeout(200);
        await expect(site.locator('#chrome')).toHaveValue('typed');
    });

    // The same, with the page swapped in before it: no `navigate` asks for the one gone to.
    test('Back over a fragment from another site shows each page', async ({ site, host }) => {
        await site.evaluate(() => document.getElementById('nav-b').click());
        await seesPage(site, 'B');
        await site.evaluate(() => document.getElementById('near').click());
        await expect.poll(() => path(site)).toBe('/b/#deep');
        await site.goto(`${host.url.replace('127.0.0.1', 'localhost')}/none/`);
        for (const [title, at] of [
            ['B', '/b/#deep'],
            ['B', '/b/'],
            ['A', '/a/'],
        ]) {
            await site.goBack();
            await expect.poll(() => path(site)).toBe(at);
            await seesPage(site, title);
            await site.waitForFunction(() => window.stop);
        }
    });

    // Any `history` write ends the navigation as the browser counts it.
    test('scrolls a page whose hook writes its entry as it mounts', async ({ site }) => {
        await site.evaluate(() => {
            window.arizona.hooks.Probe.mounted = () => history.replaceState({}, '', '?seen');
        });
        await site.evaluate(() => window.scrollTo(0, 700));
        await site.evaluate(() => document.getElementById('nav-b').click());
        await seesPage(site, 'B');
        await expect.poll(() => scrollY(site)).toBe(0);
        await site.evaluate(() => window.scrollTo(0, 500));
        await site.evaluate(() => document.getElementById('nav-a').click());
        await seesPage(site, 'A');
        await site.goBack();
        await seesPage(site, 'B');
        await expect.poll(() => scrollY(site)).toBe(500);
    });

    test('Back and Forward restore the page and its scroll', async ({ site }) => {
        await site.evaluate(() => window.scrollTo(0, 700));
        await site.evaluate(() => document.getElementById('nav-b').click());
        await seesPage(site, 'B');
        await expect.poll(() => scrollY(site)).toBe(0);
        await site.goBack();
        await seesPage(site, 'A');
        await expect(site).toHaveTitle('A');
        await expect.poll(() => scrollY(site)).toBe(700);
        await site.goForward();
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(true);
    });

    test('goes to a fragment of another page and of its own', async ({ site, host }) => {
        await site.click('#far');
        await seesPage(site, 'B');
        await expect(site.locator('#deep')).toBeInViewport();
        host.log.length = 0;
        await site.evaluate(() => window.scrollTo(0, 0));
        await site.goBack();
        await seesPage(site, 'A');
        await site.click('#near');
        await expect(site.locator('#deep')).toBeInViewport();
        expect(path(site)).toBe('/a/#deep');
        await site.goBack();
        await expect.poll(() => path(site)).toBe('/a/');
        // The fragment, and Back from it, asked for nothing.
        expect(host.log).toEqual(['empty /a/']);
        expect(await swapped(site)).toBe(true);
    });

    test('runs under the transition of its link or command', async ({ site }) => {
        const watch = () =>
            site.evaluate(() => {
                window.types = [];
                const start = document.startViewTransition?.bind(document);
                if (!start) return false;
                document.startViewTransition = (opts) => {
                    window.types.push(opts.types ?? null);
                    return start(opts);
                };
                return CSS.supports('selector(:active-view-transition-type(x))');
            });
        const types = await watch();
        await site.click('#fade');
        await seesPage(site, 'B');
        await site.click('#nav-a');
        await seesPage(site, 'A');
        await site.click('#go-slide');
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(true);
        if (types) expect(await site.evaluate(() => window.types)).toEqual([['fade'], ['slide']]);
    });

    test('navigates inside the transition, which captures the new page', async ({ site }) => {
        const seen = await site.evaluate(async () => {
            const start = document.startViewTransition?.bind(document);
            if (!start) return null;
            const seen = [];
            const done = new Promise((resolve) => {
                document.startViewTransition = (arg) =>
                    start(() => {
                        seen.push(location.pathname);
                        (arg.update ?? arg)();
                        seen.push(location.pathname, document.title);
                        resolve(undefined);
                    });
            });
            document.getElementById('fade').click();
            await done;
            return seen;
        });
        if (seen) expect(seen).toEqual([expect.stringMatching(/^\/(a\/)?$/), '/b/', 'B']);
    });

    test('closes the window of a view the old page popped out', async ({ site, browserName }) => {
        test.skip(browserName === 'webkit', 'no Document Picture-in-Picture');
        await site.evaluate(() => {
            document.getElementById('chrome').onclick = async () => {
                const child = document.getElementById('child_view');
                child.insertAdjacentHTML('beforeend', '<i az-hook="Probe" data-name="window"></i>');
                window.arizona.mountHooks(child);
                window.pip = await window.arizona.requestPip('child_view');
            };
        });
        await site.click('#chrome');
        await site.waitForFunction(() => window.pip?.document.getElementById('child_view'));
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await site.waitForFunction(() => window.pip.closed);
        await expect(site.locator('#child_view')).toHaveText('B');
        expect(await site.evaluate(() => window.log.slice(-2))).toEqual([
            'destroyed window',
            'mounted B B',
        ]);
    });
});

test.describe('which navigation wins', () => {
    test('the last of two quick clicks', async ({ site, host }) => {
        await site.click('#nav-b');
        await seesPage(site, 'B');
        const release = holdBack(host, '/a/');
        await site.click('#nav-a');
        await expect.poll(() => path(site)).toBe('/a/');
        await site.evaluate(() => document.getElementById('far').click());
        await expect.poll(() => path(site)).toBe('/b/#deep');
        release();
        await expect(site.locator('#deep')).toBeInViewport();
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(true);
        await site.goBack();
        await seesPage(site, 'A');
        await site.goBack();
        await seesPage(site, 'B');
    });

    test('Back while the next page is on its way', async ({ site, host }) => {
        const release = holdBack(host, '/b/');
        await site.click('#nav-b');
        await expect.poll(() => path(site)).toBe('/b/');
        await site.goBack();
        await expect.poll(() => path(site)).toBe('/a/');
        const settled = site.evaluate(() => fetch('/b/').then(() => true));
        release();
        await settled;
        await seesPage(site, 'A');
        await site.click('#near');
        await site.goBack();
        await expect.poll(() => path(site)).toBe('/a/');
        await site.goForward();
        await expect.poll(() => path(site)).toBe('/a/#deep');
        // Nothing was asked for to stay on the page on screen.
        expect(asked(host)).toEqual(['empty /b/', 'empty /b/']);
        await site.click('#nav-b');
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(true);
    });

    test('the page on its way, over the entry a scroll-spy writes', async ({ site, host }) => {
        const release = holdBack(host, '/b/');
        await site.click('#nav-b');
        await expect.poll(() => path(site)).toBe('/b/');
        await site.evaluate(() => {
            history.replaceState(null, '', '#one');
            history.replaceState(null, '', '#two');
        });
        release();
        await seesPage(site, 'B');
        expect(asked(host)).toEqual(['empty /b/']);
        expect(await swapped(site)).toBe(true);
        await site.goBack();
        await seesPage(site, 'A');
    });

    test('the page on its way, over a download', async ({ site, host }) => {
        await site.evaluate(() => {
            const a = Object.assign(document.createElement('a'), { id: 'file', download: '' });
            a.href = '/plain.txt';
            document.body.append(a);
            window.scrollTo(0, 700);
        });
        const release = holdBack(host, '/b/');
        await site.evaluate(() => document.getElementById('nav-b').click());
        await expect.poll(() => path(site)).toBe('/b/');
        const download = site.waitForEvent('download');
        await site.evaluate(() => document.getElementById('file').click());
        await download;
        await seesPage(site, 'A');
        release();
        await seesPage(site, 'B');
        await expect.poll(() => scrollY(site)).toBe(0);
        expect(await swapped(site)).toBe(true);
        expect(path(site)).toBe('/b/');
        await site.goBack();
        await seesPage(site, 'A');
    });

    test('Back restores the scroll, over the entry a scroll-spy writes', async ({ site, host }) => {
        await site.evaluate(() => window.scrollTo(0, 700));
        await site.evaluate(() => document.getElementById('nav-b').click());
        await seesPage(site, 'B');
        await expect.poll(() => scrollY(site)).toBe(0);
        const release = holdBack(host, '/a/');
        await site.goBack();
        await expect.poll(() => path(site)).toBe('/a/');
        await site.evaluate(() => history.replaceState(null, '', '?spied'));
        release();
        await seesPage(site, 'A');
        await expect.poll(() => scrollY(site)).toBe(700);
    });

    test('a page left for another while on its way, over a write', async ({ site, host }) => {
        await pointAt(site, '/style/');
        const release = holdBack(host, '/style/');
        await site.click('#nav-b');
        await expect.poll(() => path(site)).toBe('/style/');
        await site.evaluate(() => {
            document.getElementById('patch').click();
            history.replaceState(null, '', '#one');
        });
        await seesPage(site, 'B');
        release();
        await site.goBack();
        await seesPage(site, 'STYLE');
    });

    test('a fragment clicked while the next page is on its way', async ({ site, host }) => {
        const release = holdBack(host, '/b/');
        await site.click('#nav-b');
        await expect.poll(() => path(site)).toBe('/b/');
        await site.evaluate(() => document.getElementById('near').click());
        await expect.poll(() => path(site)).toBe('/b/#deep');
        release();
        await seesPage(site, 'B');
        await expect(site.locator('#deep')).toBeInViewport();
    });
});

// A page is fetched before the browser hears of the navigation.
test.describe('before the page is here', () => {
    /** Answer `pathname` after `ms`. */
    const delay = (host, pathname, ms) => {
        const release = holdBack(host, pathname);
        setTimeout(release, ms);
    };
    /** Click both in one go, the second before the first can have navigated. */
    const clickBoth = (page, ...ids) =>
        page.evaluate((ids) => {
            for (const id of ids) document.getElementById(id).click();
        }, ids);

    for (const [what, ms, loading] of [
        ['a page that comes soon shows no loading tab', 100, false],
        ['a slow one shows it, and the new address', 700, true],
    ])
        test(what, async ({ site, host, browserName }) => {
            test.skip(browserName !== 'chromium', 'the loading state is read over CDP');
            const cdp = await site.context().newCDPSession(site);
            await cdp.send('Page.enable');
            let since = 0;
            let total = 0;
            cdp.on('Page.frameStartedLoading', () => {
                since = Date.now();
            });
            cdp.on('Page.frameStoppedLoading', () => {
                total += Date.now() - since;
            });
            delay(host, '/b/', ms);
            await site.click('#nav-b');
            if (loading) {
                await expect.poll(() => path(site)).toBe('/b/');
                await seesPage(site, 'A');
            }
            await seesPage(site, 'B');
            // Round trips, so the events of what is on screen are here.
            await site.evaluate(() => new Promise((done) => setTimeout(done, 50)));
            if (loading) expect(total).toBeGreaterThan(300);
            else expect(total).toBeLessThan(50);
            expect(asked(host)).toEqual(['empty /b/']);
        });

    test('a fragment or Back wins: the page on screen stays', async ({ site, host }) => {
        await site.click('#nav-b');
        await seesPage(site, 'B');
        const release = holdBack(host, '/a/');
        await clickBoth(site, 'nav-a', 'near');
        await expect.poll(() => path(site)).toBe('/b/#deep');
        // Back once the browser has told of the click: of two in one task, WebKit may tell of
        // Back first, and then the click is the one that wins.
        await site.evaluate(async () => {
            const told = new Promise((done) =>
                navigation.addEventListener('navigate', done, { once: true }),
            );
            document.getElementById('nav-a').click();
            await told;
            history.back();
        });
        await expect.poll(() => path(site)).toBe('/b/');
        release();
        // Longer than a page is waited for.
        await site.waitForTimeout(400);
        await seesPage(site, 'B');
        expect(path(site)).toBe('/b/');
    });

    test('a plain link wins, and leaves one entry', async ({ site, host }) => {
        await pointAt(site, '/script/');
        const release = holdBack(host, '/script/');
        await clickBoth(site, 'nav-b', 'plain');
        await seesPage(site, 'B');
        release();
        await site.goBack();
        await seesPage(site, 'A');
    });
});

test.describe('the browser keeps', () => {
    test('a plain link, and a full navigate', async ({ site }) => {
        await site.click('#plain');
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(false);
        await site.goBack();
        await seesPage(site, 'A');
        await site.evaluate(() => {
            window.first = true;
        });
        await site.click('#go-full');
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(false);
    });

    test('a click meant for another tab', async ({ site, context }) => {
        const opened = context.waitForEvent('page');
        await site.click('#nav-b', { modifiers: ['ControlOrMeta'] });
        await seesPage(await opened, 'B');
        await seesPage(site, 'A');
        expect(path(site)).toBe('/a/');
    });

    test('the entries app code makes', async ({ site, host }) => {
        await site.evaluate(() => {
            history.replaceState({}, '', '?q=1');
            history.pushState({}, '', '?q=2');
        });
        await site.click('#near');
        await site.goBack();
        await site.goBack();
        await site.goForward();
        await expect.poll(() => new URL(site.url()).search).toBe('?q=2');
        expect(host.log).toEqual([]);
        // Until another page takes the place of the one they belong to.
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await site.goBack();
        await seesPage(site, 'A');
        expect(new URL(site.url()).search).toBe('?q=2');
        await site.goBack();
        await expect.poll(() => new URL(site.url()).search).toBe('?q=1');
        expect(asked(host)).toEqual(['empty /b/', 'empty /a/']);
    });
});

// What is on screen is the document's, whichever page its history was made on.
test.describe('the entries of a page, once it is reloaded', () => {
    const query = (page) => new URL(page.url()).search;
    /** Mark the page, so a test can tell it from one swapped in or loaded. */
    const mark = async (page, host) => {
        await page.waitForFunction(() => window.stop);
        await page.evaluate(() => {
            document.getElementById('local').textContent = 'mine';
        });
        host.log.length = 0;
    };
    const untouched = async (page, host) => {
        await expect(page.locator('#local')).toHaveText('mine');
        // The browser may ask for an icon.
        expect(host.log.filter((asked) => !asked.startsWith('image'))).toEqual([]);
    };

    test('fetch nothing', async ({ site, host }) => {
        await site.evaluate(() => {
            history.pushState({}, '', '?q=1');
            history.pushState({}, '', '?q=2');
        });
        await site.reload();
        await mark(site, host);
        await site.goBack();
        await expect.poll(() => query(site)).toBe('?q=1');
        await site.goBack();
        await expect.poll(() => query(site)).toBe('');
        await site.goForward();
        await expect.poll(() => query(site)).toBe('?q=1');
        await untouched(site, host);
        // Another page is still one to swap in.
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await site.goBack();
        await seesPage(site, 'A');
    });

    test('nor one whose URL is no file of the site', async ({ site, host }) => {
        await site.evaluate(() => {
            history.pushState({}, '', '/a/step/');
            history.back();
        });
        await expect.poll(() => path(site)).toBe('/a/');
        await site.reload();
        await mark(site, host);
        await site.goForward();
        await expect.poll(() => path(site)).toBe('/a/step/');
        await untouched(site, host);
    });

    test('but one whose URL is another page shows that page', async ({ site }) => {
        await site.evaluate(() => {
            history.pushState({}, '', '/b/');
            history.pushState({}, '', '/b/#deep');
            history.back();
        });
        await expect.poll(() => path(site)).toBe('/b/');
        await site.reload();
        await seesPage(site, 'B');
        await site.waitForFunction(() => window.stop);
        await site.goForward();
        await expect.poll(() => path(site)).toBe('/b/#deep');
        await seesPage(site, 'B');
        await site.goBack();
        await site.goBack();
        await seesPage(site, 'A');
    });

    test('with no storage, by their URLs', async ({ page, host }) => {
        await page.addInitScript(() => {
            Object.defineProperty(window, 'sessionStorage', {
                get() {
                    throw new Error('denied');
                },
            });
        });
        await page.goto(`${host.url}/a/`);
        await page.waitForFunction(() => window.stop);
        await page.click('#nav-b');
        await seesPage(page, 'B');
        await page.evaluate(() => history.pushState({}, '', '?q=1'));
        await page.reload();
        await mark(page, host);
        await page.goBack();
        await expect.poll(() => query(page)).toBe('');
        await untouched(page, host);
        await page.goBack();
        await seesPage(page, 'A');
    });

    test('are the ones made before start() too', async ({ page, host }) => {
        await page.addInitScript(() => {
            if (history.state === null) history.pushState({ early: true }, '', '/early/');
        });
        await page.goto(`${host.url}/a/`);
        await mark(page, host);
        // Playwright's own address stays behind in Firefox here.
        const shown = () => page.evaluate(() => location.pathname);
        expect(await shown()).toBe('/early/');
        await page.evaluate(() => history.back());
        await expect.poll(shown).toBe('/a/');
        await page.evaluate(() => history.forward());
        await expect.poll(shown).toBe('/early/');
        await untouched(page, host);
    });
});

// A document runs under the policy it was loaded with, whatever is swapped into it.
test.describe('the policy of a page', () => {
    const NO_HANDLERS = { 'content-security-policy': "script-src-attr 'none'" };

    for (const [what, headers, swaps, runs] of [
        ['only on the next page: loads', { '/b/': NO_HANDLERS }, false, false],
        ['only on the first: loads', { '/a/': NO_HANDLERS }, false, true],
        ['on both: swaps', { '/a/': NO_HANDLERS, '/b/': NO_HANDLERS }, true, false],
        ['on neither: swaps', {}, true, true],
    ])
        test(what, async ({ page, host }) => {
            Object.assign(host.headers, headers);
            await page.goto(`${host.url}/a/`);
            await page.waitForFunction(() => window.stop);
            await page.evaluate(() => {
                window.first = true;
            });
            await page.click('#nav-b');
            await seesPage(page, 'B');
            expect(await swapped(page)).toBe(swaps);
            await page.click('#inline');
            expect(await page.evaluate(() => window.inline === true)).toBe(runs);
        });
});

test.describe('a load, and Back after it', () => {
    for (const [what, href, title, url = href] of [
        ['a 404', '/missing/', 'MISSING'],
        ['a redirect', '/b', 'B', '/b/'],
        ['another layout', '/shell/', 'SHELL'],
        ['a root the compiler did not mark', '/helper/', 'HELPER'],
        ['another style in the head', '/style/', 'STYLE'],
        ['a <noscript> image before a meta in the head', '/pixel/', 'PIXEL'],
        ['a style after a <noscript> image in the head', '/late-style/', 'LATE-STYLE'],
        ['a script after an image in the head', '/late-script/', 'LATE-SCRIPT'],
        ['a script in the view', '/script/', 'SCRIPT'],
        ['another layout, at a fragment', '/shell/#deep', 'SHELL'],
    ])
        test(what, async ({ site }) => {
            await pointAt(site, href);
            await site.click('#nav-b');
            await seesPage(site, title);
            expect(await swapped(site)).toBe(false);
            expect(path(site)).toBe(url);
            if (title.endsWith('SCRIPT')) expect(await site.evaluate(() => window.ran)).toBe(true);
            await site.goBack();
            await seesPage(site, 'A');
            expect(path(site)).toBe('/a/');
            await site.goForward();
            await seesPage(site, title);
        });

    test('a file that is no page', async ({ site }) => {
        await pointAt(site, '/plain.txt');
        await site.click('#nav-b');
        await expect(site.locator('body')).toContainText('just text');
        await site.goBack();
        await seesPage(site, 'A');
    });

    // Every entry before the load is the document's that swapped: going back over them
    // must still show each page.
    test('after swaps', async ({ site }) => {
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await pointAt(site, '/missing/');
        await site.click('#nav-b');
        await seesPage(site, 'MISSING');
        await site.goBack();
        await seesPage(site, 'B');
        await site.waitForFunction(() => window.stop);
        await site.goBack();
        await seesPage(site, 'A');
    });

    test('of the page Back goes to, its history.state kept', async ({ site }) => {
        await site.evaluate(() => history.pushState({ filter: 'x' }, '', '/script/'));
        await site.click('#nav-b');
        await seesPage(site, 'B');
        await site.goBack();
        await seesPage(site, 'SCRIPT');
        await site.waitForFunction(() => window.stop);
        expect(await swapped(site)).toBe(false);
        expect(await site.evaluate(() => history.state)).toEqual({ filter: 'x' });
        await site.goBack();
        await seesPage(site, 'A');
        await site.goForward();
        await seesPage(site, 'SCRIPT');
        // The entries share its document, so going on needs its client.
        await site.waitForFunction(() => window.stop);
        await site.goForward();
        await seesPage(site, 'B');
    });

    // What it shows then is the browser's: its own error page, or nothing new.
    test('offline', async ({ site, context }) => {
        await context.setOffline(true);
        const load = site.waitForEvent('requestfailed', (r) => r.isNavigationRequest());
        await site.click('#nav-b', { noWaitAfter: true });
        expect(new URL((await load).url()).pathname).toBe('/b/');
        await context.setOffline(false);
    });

    test('once stopped', async ({ site }) => {
        await site.evaluate(() => window.stop());
        await site.click('#nav-b');
        await seesPage(site, 'B');
        expect(await swapped(site)).toBe(false);
    });
});

test('a sandboxed frame, with no history entries: starts, and links load', async ({
    page,
    host,
}) => {
    const errors = [];
    page.on('pageerror', (e) => errors.push(String(e)));
    // Its origin is no other's, the script's included.
    host.headers['/js/arizona-static.min.js'] = { 'access-control-allow-origin': '*' };
    await page.setContent(`<iframe sandbox="allow-scripts" src="${host.url}/a/"></iframe>`);
    const frame = page.frameLocator('iframe');
    await expect.poll(() => page.frames()[1]?.evaluate(() => typeof window.stop)).toBe('function');
    await frame.locator('#nav-b').click();
    await expect(frame.locator('h1')).toHaveText('B');
    expect(errors).toEqual([]);
});

test('no Navigation API: links and commands load', async ({ page, host }) => {
    await page.addInitScript(() => {
        Object.defineProperty(window, 'navigation', { value: undefined });
    });
    for (const id of ['nav-b', 'go']) {
        await page.goto(`${host.url}/a/`);
        await page.waitForFunction(() => window.stop);
        await page.evaluate(() => {
            window.first = true;
        });
        await page.click(`#${id}`);
        await seesPage(page, 'B');
        expect(await swapped(page)).toBe(false);
    }
});
