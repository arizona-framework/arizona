import { expect, onTestFinished } from 'vitest';

/**
 * Collect what reaches `window`'s `error` event for the rest of the running test,
 * where vitest would fail the run on it. An explicit `removeEventListener`: vitest
 * counts the listeners, and one removed by `signal` or `once` stays counted, which
 * would hide a later uncaught error.
 * @param {(e: ErrorEvent) => void} [also] runs in the listener, after the error is kept
 * @returns {unknown[]} the errors, in order
 */
export function catchErrors(also) {
    /** @type {unknown[]} */
    const errors = [];
    const fn = (/** @type {ErrorEvent} */ e) => {
        e.preventDefault(); // jsdom prints it otherwise
        errors.push(e.error);
        also?.(e);
    };
    window.addEventListener('error', fn);
    onTestFinished(() => window.removeEventListener('error', fn));
    return errors;
}

/**
 * Hold the running test to `n` errors reaching `window`: checked once it finished, so
 * a synchronous test counts the ones reported later too.
 * @param {number} n
 * @returns {unknown[]} the errors, in order
 */
export function expectErrors(n) {
    const errors = catchErrors();
    onTestFinished(() => expect(errors).toHaveLength(n));
    return errors;
}
