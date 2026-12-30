/**
 * Go back to `pathname`, and wait until the server has been asked for it and the page it
 * answered with is on screen. `goBack` alone may return while the page before is still there.
 * @param {import('@playwright/test').Page} page
 * @param {string} pathname
 * @returns {Promise<import('@playwright/test').Response>} the server's answer
 */
export async function backAsksFor(page, pathname) {
    await page.evaluate(() => {
        /** @type {any} */ (window).beforeBack = true;
    });
    const [answer] = await Promise.all([
        page.waitForResponse((r) => new URL(r.url()).pathname === pathname),
        page.goBack(),
    ]);
    await page.waitForFunction(() => !(/** @type {any} */ (window).beforeBack));
    return answer;
}
