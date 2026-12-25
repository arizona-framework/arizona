import { readFile } from 'node:fs/promises';
import http from 'node:http';
import { join } from 'node:path';

const JS = 'priv/static/assets/js';

/**
 * A plain file host for the site at `root`, with the static client under `/js`: a
 * directory is its `index.html`, one asked for without its last slash redirects there.
 * `slow` holds an answer back, by path, until its promise settles; `headers` adds
 * headers to one, by path; `log` names what was asked for.
 * @param {string} root
 */
export async function serveStatic(root) {
    /** @type {{log: string[], slow: Record<string, Promise<void>>,
     *   headers: Record<string, Record<string, string>>}} */
    const ctl = { log: [], slow: {}, headers: {} };
    const server = http.createServer(async (req, res) => {
        const { pathname } = new URL(/** @type {string} */ (req.url), 'http://host');
        ctl.log.push(`${req.headers['sec-fetch-dest']} ${pathname}`);
        await ctl.slow[pathname];
        const send = (status, type, body, headers = {}) =>
            res
                .writeHead(status, { 'content-type': type, ...ctl.headers[pathname], ...headers })
                .end(body);
        const file = async (type, ...path) => {
            try {
                send(200, type, await readFile(join(...path)));
            } catch {
                send(404, 'text/html', '<!DOCTYPE html><title>404</title><h1>MISSING</h1>');
            }
        };
        if (pathname === '/plain.txt') send(200, 'text/plain', 'just text');
        else if (pathname.startsWith('/js/')) file('text/javascript', JS, pathname.slice(4));
        else if (pathname.endsWith('/')) file('text/html', root, pathname, 'index.html');
        else send(301, 'text/plain', '', { location: `${pathname}/` });
    });
    await new Promise((done) => server.listen(0, '127.0.0.1', () => done(undefined)));
    const { port } = /** @type {import('node:net').AddressInfo} */ (server.address());
    return {
        ...ctl,
        url: `http://127.0.0.1:${port}`,
        close: () => {
            server.closeAllConnections();
            server.close();
        },
    };
}
