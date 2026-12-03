# EmptyCup — a Hakyll theme

A clean, bilingual (English / 中文) blog theme for [Hakyll](https://jaspervdj.be/hakyll/), powered by Pandoc. Supports Markdown **and** Org-mode sources.

![license](https://img.shields.io/badge/license-MIT-blue)

## Features

- **Bilingual** — separate Chinese / English sites under one build (English under `/en/`)
- **Markdown + Org** — both `index.md` and `index.org` work as post sources
- **Syntax highlighting** — Pandoc/Skylighting, light & dark themes
- **Mermaid diagrams** — fenced ```` ```mermaid ```` or `#+BEGIN_SRC mermaid`
- **Admonitions** — `> quote` in Markdown, or `#+BEGIN_NOTE` / `#+BEGIN_WARNING` in Org
- **Table of contents** — auto-generated, with scroll-spy highlight in the sidebar
- **Series navigation** — posts sharing a `series` are linked together
- **Tag / category / series** taxonomy pages with counts
- **Image pipeline** — local images are copied and converted to WebP (via ImageMagick)
- **RSS** — separate feeds per language
- **SEO** — Open Graph / Twitter cards, `og:image` from first post image
- **Reading time & word count** — CJK-aware
- **Dark mode**, **layout toggle** (full-width / default), **back-to-top**
- **Comments** — optional [Utterances](https://utteranc.es/)

## Quick start

```bash
# 1. Clone
git clone <this-repo> my-blog && cd my-blog

# 2. Configure
cp config.example.yaml config.yaml
$EDITOR config.yaml          # set title, baseUrl, author, etc.

# 3. Build
export PKG_CONFIG_PATH="/opt/homebrew/opt/zlib/lib/pkgconfig:$PKG_CONFIG_PATH"  # macOS: pandoc needs zlib
stack build
stack exec site -- build     # output in ./public

# 4. Preview
stack exec site -- watch     # http://127.0.0.1:1313
```

Requirements: [Stack](https://docs.haskellstack.org/) (installs GHC automatically), ImageMagick (`magick` or `convert`), and zlib headers (for Pandoc).

## Configuration

All site settings live in `config.yaml` (see `config.example.yaml`):

```yaml
title: My Blog            # Chinese / default site title
enTitle: My Blog (EN)     # English site title
baseUrl: https://example.com

authorName: Your Name
authorEmail: you@example.com
authorLink: https://github.com/you
github: you               # GitHub username (footer/sidebar link)

postsPerPage: 10
includeDrafts: false      # true = also build draft: true posts (local preview)

description: ...          # default description
enDescription: ...        # English description

utterancesRepo: ""        # e.g. "you/blog-comments"; empty disables comments
```

Set the `SITE_CONFIG` environment variable to use a different config path.

## Writing

Each post is a folder under `content/posts/` with an `index.md` (or `index.org`).
Put local images in the same folder and reference them with a relative path.

```
content/posts/my-post/
├── index.md          # Chinese version
├── index.en.md       # English version (optional)
└── screenshot.png
```

### Front matter (Markdown)

```yaml
---
title: "Post title"
date: 2024-06-01T10:00:00+08:00
lastmod: 2024-06-15T12:00:00+08:00   # optional; shows "updated" if later
description: "Short summary for lists/SEO"
tags: ["Hakyll", "Tutorial"]
categories: ["Blog"]
series: ["Getting Started"]          # optional
---
```

### Drafts

Mark unfinished posts with `draft: true` in the front matter (or `#+DRAFT: true` in Org).
Drafts are excluded from pages, lists, taxonomy pages, RSS and pagination. Set
`includeDrafts: true` in `config.yaml` to build them locally.

The post list is scanned when the build starts, so restart `site watch` after adding
a post or changing its draft flag; run `site clean` if stale output remains.

### Org mode source

```org
#+TITLE: Post title
#+DATE: <2024-06-01 周六 10:00>
#+DESCRIPTION: Short summary
#+TAGS[]: Hakyll Tutorial
#+CATEGORIES[]: Blog
#+SERIES[]: Getting Started

* Section
#+BEGIN_NOTE
This renders as an admonition box.
#+END_NOTE
```

## Standalone pages

Put `content/about/index.md` (and `index.en.md`) for `/about/` and `/en/about/`.
Other section pages work the same way (store, links, etc. — just create the folder).

## Directory layout

```
config.yaml          site settings
content/             your posts and pages
templates/           Hakyll templates (HTML)
css/ js/ lib/        theme assets (copied as-is to public/)
src/site.hs          the Hakyll site generator
images/              og-default / logo / avatar
```

## Deployment

The theme builds to `public/` — deploy it anywhere static:

- **Cloudflare Pages / Netlify / Vercel**: run `stack build && stack exec site -- build`, publish `public/`.
- **GitHub Actions + Pages branch**: build then push `public/` to a `deploy` branch (see the bundled `Dockerfile` for an nginx image too).
- **Docker**: `docker build -t my-blog .` (copies `public/` into nginx).

Because Cloudflare Pages' build environment cannot run GHC, the recommended setup is to build in CI and push the `public/` output to a branch that Pages serves directly.

## Customizing

- **Colors / typography**: `css/main.css` (CSS variables at the top).
- **Icons**: inline SVG sprite in `templates/default.html` (`<symbol id="i-...">`).
- **Nav menu**: edit the `<nav class="nav">` block in `templates/default.html` (both `isEn` and default branches).
- **Per-language labels**: handled in `src/site.hs` (`langContext`).

## License

MIT — see [LICENSE](LICENSE). The demo content is CC0.
