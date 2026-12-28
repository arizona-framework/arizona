# Contributing to Arizona

How to report a bug, request a feature and submit your changes is in the
[contributing guide of arizona-framework](https://github.com/arizona-framework/.github/blob/main/CONTRIBUTING.md).
This page has what is special here.

## Setup

See `.tool-versions` for required Erlang/OTP and Node versions.

```bash
git clone https://github.com/arizona-framework/arizona.git
cd arizona
npm install
make compile
```

## Workflow

Two commands cover day-to-day development:

- **`make precommit`** -- run before every commit. Formats Erlang/JS,
  recompiles, runs the fast checks (Erlang format check plus the JS
  lint/type checks), and runs the Erlang + JS unit test suites. Skips
  Elvis lint, hank, xref, Dialyzer, and E2E for speed.
- **`make ci`** -- run before pushing. The full pipeline: adds Elvis lint,
  hank, xref, Dialyzer, coverage, E2E, and docs on top of what precommit
  covers. CI re-runs it on the PR.

For everything else (single-suite runs, coverage reports, individual
check stages, doc generation, etc.) see the targets in the project's
`Makefile`.

The JSON-target (`?json`) clients live in their own repos:
[`arizona_android`](https://github.com/arizona-framework/arizona_android)
(Kotlin/Compose) and [`arizona_ios`](https://github.com/arizona-framework/arizona_ios)
(Swift/SwiftUI). The reference native shell for `arizona_os` is
[`arizona_tauri`](https://github.com/arizona-framework/arizona_tauri). Each pins
an arizona release and tests against it, so nothing here depends on them; if you
change the wire protocol or a `/json/*` fixture, the matching client change
lands in the client repo when it moves to the release that carries yours. See [docs/json.md](docs/json.md).
