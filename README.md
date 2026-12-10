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

- **Colors / typography**: `css/main.css` (CSS variables at the top; see [Design tokens](#design-tokens)).
- **Icons**: inline SVG sprite in `templates/default.html` (`<symbol id="i-...">`).
- **CSS / JS links**: `templates/default.html` links them through `$assetUrl("css/main.css")$`, which adds a hash of the file's content (`/css/main.css?v=…`). After a deploy, browsers fetch the changed file instead of reusing a cached copy. Link new files under `css/` or `js/` the same way.
- **Nav menu**: edit the `<nav class="nav">` block in `templates/default.html` (both `isEn` and default branches).
- **UI text**: labels, button text and the text of generated pages (archive, taxonomy, pagination, 404) are rows in `uiStrings` in `src/site.hs`, Chinese and English side by side. Placeholders such as `{n}` are filled in by `uiTextWith`. Site titles and the language switch come from `langContext`.

### Design tokens

Values shared by several components are CSS variables at the top of
`css/main.css`. Change them there rather than in individual rules.

| Variable | Value | Used by |
|---|---|---|
| `--radius-small` | 8px | small controls (skip link, language switch, code copy button) |
| `--radius` | 12px | code blocks, quotes, images and admonitions in articles; series and previous/next strips |
| `--radius-large` | 16px | sidebar cards, post cards on wide screens, cover images |
| `--radius-pill` | 999px | tag chips, pills, round buttons |
| `--control-size` | 36px (40px on phones) | icon buttons, pagination |
| `--control-size-compact` | 32px | code copy button, layout switch |
| `--card-padding` | 20px | sidebar cards |
| `--card-padding-large` | 28px | post cards on wide screens |
| `--card-padding-compact` | 14px 18px | series and previous/next strips |
| `--page-top` | 72px (40px on phones) | space above list pages, articles and standalone pages, so their titles line up |
| `--page-top-home` | 48px | space above the home page |
| `--floating-offset` | 24px | distance of the back-to-top button from the bottom right corner of the window |
| `--floating-button-size` | 42px | back-to-top button. On phones the footer keeps room for the button at its bottom (offset + size + 12px), so the button doesn't cover the footer links |

The header buttons, the code copy button, back to top and the lightbox close
button all use `.icon-button`. A variant only sets the `--icon-button-*`
variables (size, icon size, colors) and its own position.

### Type scale

| Variable | Size | Used for |
|---|---|---|
| `--text-display-1` | clamp(2.25rem, 4.5vw, 3rem) | article and standalone page titles |
| `--text-display-2` | clamp(2rem, 4vw, 2.75rem) | list page titles (archive, tags, categories, series) |
| `--text-title-1` | 1.75rem | article `h2`, post titles in lists |
| `--text-title-2` | 1.375rem | article `h3`, related posts and comments headings |
| `--text-title-3` | 1.125rem | article `h4` |
| `--text-body` | 1.0625rem | article text, summaries, archive entries |
| `--text-small` | 0.9375rem | tables, admonition titles, previous/next titles, buttons |
| `--text-ui` | 0.875rem | navigation, pagination, table of contents, series list |
| `--text-meta` | 0.8125rem | dates and other metadata, captions, post tags, header text buttons |
| `--text-code` | 0.8125rem | code blocks |
| `--text-caption` | 0.75rem | sidebar headings, tag chips, footer |
| `--text-micro` | 0.6875rem | tag counts in the sidebar |

`rem` follows the reader's default font size (usually 16px); the page body is
18px. Sizes used in only one place, such as the site name, the article subtitle
and the 404 page, stay in their own rules.

## License

MIT — see [LICENSE](LICENSE). The demo content is CC0.
