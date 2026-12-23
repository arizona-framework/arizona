import { expect, test } from '@playwright/test';

// A throw the client contains stops nothing else, and still reaches `window`'s
// `error` event, where an app's error monitoring listens.

test('a hook that throws is reported as an uncaught error, and the page works on', async ({
    page,
}) => {
    await page.goto('/');
    await expect(page.locator('#status')).toHaveText('Connected');

    const seen = await page.evaluate(async () => {
        /** @type {Array<*>} */
        const seen = [];
        const boom = new Error('hook boom');
        window.addEventListener('error', ({ error, message }) =>
            seen.push(error === boom, message),
        );
        // @ts-expect-error the page's own client module, by its URL
        const { hooks, mountHooks } = await import('/priv/arizona.min.js');
        hooks.Bad = {
            mounted() {
                throw boom;
            },
        };
        const el = document.createElement('p');
        el.setAttribute('az-hook', 'Bad');
        document.body.append(el);
        mountHooks(el);
        seen.push('mounted');
        await new Promise((resolve) => setTimeout(resolve, 0));
        return seen;
    });
    // After the client was done, once, and the hook's own error.
    expect(seen).toEqual(['mounted', true, expect.stringContaining('hook boom')]);

    await page.getByRole('button', { name: 'Add +1 to both' }).click();
    await expect(page.locator('#counter')).toContainText('1');
});
