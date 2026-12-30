<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)" srcset=".github/readme/hero-dark.svg">
  <img alt="haskell-miso.org: the official miso website. Written in miso. Prerendered by GHC, hydrated by WebAssembly." src=".github/readme/hero-light.svg">
</picture>

<br>
<br>

[![Build and deploy](https://img.shields.io/github/actions/workflow/status/haskell-miso/haskell-miso.org/main.yml?branch=new-site&style=flat-square&labelColor=16140f&label=build%20%26%20deploy&logo=githubactions&logoColor=white)](https://github.com/haskell-miso/haskell-miso.org/actions/workflows/main.yml)
[![Built with miso](https://img.shields.io/badge/built%20with-miso-e8890c?style=flat-square&labelColor=16140f&logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHZpZXdCb3g9IjAgMCAyNCAyNCI%2BPGRlZnM%2BPGxpbmVhckdyYWRpZW50IGlkPSJnIiB4MT0iMCIgeTE9IjAiIHgyPSIxIiB5Mj0iMSI%2BPHN0b3Agb2Zmc2V0PSIwIiBzdG9wLWNvbG9yPSIjZmZiODRhIi8%2BPHN0b3Agb2Zmc2V0PSIuNTUiIHN0b3AtY29sb3I9IiNmMDhhMjQiLz48c3RvcCBvZmZzZXQ9IjEiIHN0b3AtY29sb3I9IiNlMjUzMWYiLz48L2xpbmVhckdyYWRpZW50PjwvZGVmcz48cG9seWdvbiBwb2ludHM9IjAuOTMsMjEuNjUgNi4zNywyMS42NSAxMi4yNSwxMy42IDkuMywxMC4xIiBmaWxsPSJub25lIiBzdHJva2U9InVybCgjZykiIHN0cm9rZS13aWR0aD0iMS4xIi8%2BPHBvbHlnb24gcG9pbnRzPSIxLjUsMiA3LjgsMiAyMi41LDIyIDE2LjIsMjIiIGZpbGw9InVybCgjZykiLz48L3N2Zz4%3D)](https://github.com/dmjio/miso)
[![Compiles to WebAssembly](https://img.shields.io/badge/compiles%20to-WebAssembly-e8890c?style=flat-square&labelColor=16140f&logo=webassembly&logoColor=white)](https://webassembly.org)
[![Also builds with MicroHs](https://img.shields.io/badge/also%20builds%20with-MicroHs-e8890c?style=flat-square&labelColor=16140f&logo=haskell&logoColor=white)](https://github.com/augustss/MicroHs)
[![BSD-3-Clause](https://img.shields.io/badge/license-BSD--3--Clause-e8890c?style=flat-square&labelColor=16140f)](LICENSE)

**[Website](https://haskell-miso.org)** &nbsp;·&nbsp;
**[Docs](https://haskell-miso.org/docs/)** &nbsp;·&nbsp;
**[Examples](https://haskell-miso.org/examples/)** &nbsp;·&nbsp;
**[Blog](https://haskell-miso.org/blog/)** &nbsp;·&nbsp;
**[miso](https://github.com/dmjio/miso)** &nbsp;·&nbsp;
**[Discord](https://discord.gg/QVDtfYNSxq)** &nbsp;·&nbsp;
**[Matrix](https://matrix.to/#/#haskell-miso:matrix.org)** &nbsp;·&nbsp;
**[X](https://x.com/haskell_miso)**

<br>

<picture>
  <source media="(prefers-color-scheme: dark)" srcset=".github/readme/screenshot-dark.png">
  <img alt="The haskell-miso.org front page in a browser window, with the front page's live counter demo floating beside it" src=".github/readme/screenshot-light.png">
</picture>

</div>

<br>

This repository is the source of **[haskell-miso.org](https://haskell-miso.org)**,
the website of [miso](https://github.com/dmjio/miso) 🍜, a Haskell framework for
web and native user interfaces. The site is a miso app itself: every page is a
component, every route is prerendered to plain HTML, and the WebAssembly build
hydrates whichever page you land on.

## Highlights

<table>
<tr>
<td width="33%" valign="top">
<img src=".github/readme/icons/static.svg" width="30" height="30" alt=""><br>
<b>Fully static</b><br>
A <code>prerender</code> executable (vanilla GHC + miso's <code>ssr</code> flag) writes every route to <code>public/&lt;path&gt;/index.html</code>. The same code, compiled to WebAssembly, hydrates the page and takes over navigation with <code>Miso.Router</code>.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/package.svg" width="30" height="30" alt=""><br>
<b>One dependency</b><br>
<code>base</code> and <code>miso</code>, plus the <code>directory</code> boot library in the generator. No servant, no aeson, no markdown: the docs are Haskell <code>View</code>s, the syntax highlighter is a small Haskell tokenizer, and JSON and SEO files are printed by hand.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/layers.svg" width="30" height="30" alt=""><br>
<b>Everything is a component</b><br>
Each page is a keyed <code>Component</code> mounted with <code>(+&gt;)</code>. The docs shell receives the current route as props; the language (with its translation table) and the theme live on the app-global context, persisted to <code>localStorage</code>.
</td>
</tr>
<tr>
<td width="33%" valign="top">
<img src=".github/readme/icons/sparkle.svg" width="30" height="30" alt=""><br>
<b>Readable by LLMs</b><br>
The generator also writes <a href="https://llmstxt.org"><code>llms.txt</code></a>, <code>llms-full.txt</code>, and a Markdown copy of each docs page, blog post and the examples page at <code>&lt;path&gt;/index.html.md</code>, rendered from the same <code>View</code>s as the HTML, so they never drift from the site.
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/live.svg" width="30" height="30" alt=""><br>
<b>Live docs</b><br>
Docs pages run their examples next to their source. <code>bun scripts/check-demos.ts</code> verifies that the source on the page is exactly the code that executes (see <code>shared/Site/Demos.hs</code>).
</td>
<td width="33%" valign="top">
<img src=".github/readme/icons/shield.svg" width="30" height="30" alt=""><br>
<b>Checked in CI</b><br>
Every pull request runs the demo check, the MicroHs build with the <a href="https://github.com/haskell-miso/setup-miso">miso CLI</a> that is deployed, a GHC WebAssembly build, and a <a href="https://lychee.cli.rs">lychee</a> check of the built site's links, pages, assets and <code>#anchors</code>. The live site is checked weekly too, and failures open a <code>broken-links</code> issue.
</td>
</tr>
</table>

## How it works

<p>
<picture>
  <source media="(prefers-color-scheme: dark)" srcset=".github/readme/pipeline-dark.svg">
  <img alt="shared/ is compiled twice. GHC with miso -fssr builds the prerenderer (server/Main.hs), which writes index.html for every route plus sitemap.xml, robots.txt, llms.txt, Markdown copies and blog/feed.xml. wasm32-wasi-ghc builds the client (client/Main.hs) into app.wasm; the GHC JavaScript backend or MicroHs can build it instead. In the browser, served from GitHub Pages, the static HTML paints first, app.wasm hydrates the page in place, and Miso.Router takes over navigation." src=".github/readme/pipeline-light.svg">
</picture>
</p>

`shared/` is the whole site: pages, docs, demos, router, search, styles. It is
compiled twice. Vanilla GHC, with miso's `ssr` flag, builds `prerender`, which
renders every route to HTML along with `sitemap.xml`, `robots.txt`,
`manifest.json`, `blog/feed.xml`, `motion.css` and the `llms.txt` files.
`wasm32-wasi-ghc` builds the client, which starts with `misoWithContext` and
hydrates the prerendered page instead of drawing it again.

## Layout

```
assets/logo/        the lambda logo (SVG + rendered PNGs, OG images)
client/Main.hs      WASM/JS entry point (misoWithContext + hydration)
server/Main.hs      static site generator (HTML, sitemap, robots, RSS, manifest, motion.css, llms.txt)
server/Markdown.hs  docs and blog Views rendered to Markdown for llms.txt
shared/Site.hs      root component: top bar, router dispatch, footer
shared/Site/        pages, docs content, demos, i18n, search, styles
static/             style.css, index.js (WASM loader)
scripts/            check-demos.ts
```

## Quick start

Everything runs through the flake, so [nix](https://nixos.org) is all you need:

```bash
git clone https://github.com/haskell-miso/haskell-miso.org
cd haskell-miso.org
make          # build the WASM client, optimise it, prerender every page into public/
make serve    # http://localhost:8080
```

| Command      | What it does                                                       |
| ------------ | ------------------------------------------------------------------ |
| `make`       | `update` + `build` + `optim` + `prerender`, into `public/`         |
| `make serve` | serve `public/` on <http://localhost:8080>                         |
| `make watch` | hot reload via the WASM browser GHCi (`ghciwatch`)                 |
| `make repl`  | the WASM GHCi, in the browser                                      |
| `make js`    | build the client with GHC's JavaScript backend instead of WASM     |
| `make mhs`   | build the client with MicroHs (WebAssembly through emscripten)     |
| `miso build` | the same build with the [miso CLI](https://cli.haskell-miso.org) (`miso.yml`), without nix |
| `make clean` | remove `dist-newstyle`, `public`, `.mcabal` and `.emcache`         |

> [!TIP]
> `PROJECT` picks the cabal project file (default `cabal.project.dev`); both
> files pin a miso release from GitHub. To work on miso and the site together,
> add a sibling `../miso` checkout to the `packages:` of `cabal.project.dev`
> and drop its `source-repository-package` stanza.

## Deploying

Pushes to `new-site` build the site and deploy it to GitHub Pages
(`.github/workflows/main.yml`): the client is built with MicroHs by the
[miso CLI](https://cli.haskell-miso.org) (`miso.yml`), and the pages are
prerendered by GHC (`make prerender`). `public/` is a plain static site, and every
route is a real directory with an `index.html`, so any static file server
works:

```bash
http-server public   # or: netlify / cloudflare pages / nginx / s3 …
```

Configure your host to serve `404.html` for unknown paths.

## Contributing

Found a typo, a dead link or a missing example? Issues and pull requests are
welcome. Every pull request is built with GHC and with MicroHs, and its demos
and links are checked, so the checks on your PR tell you whether the site
still builds.

<br>

<div align="center">
  <a href="https://haskell-miso.org"><img src="assets/logo/miso-mark-gradient.svg" width="40" height="40" alt="miso"></a>
  <br>
  <sub>Made with <a href="https://github.com/dmjio/miso">miso</a> 🍜 &nbsp;·&nbsp; <a href="LICENSE">BSD-3-Clause</a></sub>
</div>
