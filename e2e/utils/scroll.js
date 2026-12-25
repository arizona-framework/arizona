// A page whose stylesheet asks for smooth scrolling, and where it stands as a page shows.

/** Not a `<style>`, which would be a difference between the heads of two pages. */
export const scrollSmoothly = (page) =>
    page.evaluate(() => {
        const sheet = new CSSStyleSheet();
        sheet.replaceSync('html { scroll-behavior: smooth }');
        document.adoptedStyleSheets = [sheet];
    });

/** The scroll position two frames after the page titled `title` shows: a slide is still on. */
export const scrollOnceShown = (page, title) =>
    page.evaluate(async (title) => {
        const frame = () => new Promise((done) => requestAnimationFrame(done));
        while (document.querySelector('h1').textContent !== title) await frame();
        await frame();
        await frame();
        return Math.round(window.scrollY);
    }, title);

/** What any other scroll of the page goes by. */
export const scrollBehavior = (page) =>
    page.evaluate(() => getComputedStyle(document.documentElement).scrollBehavior);
