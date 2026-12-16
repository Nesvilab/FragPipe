# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this repository is

This checkout is the **`gh-pages` branch of `Nesvilab/FragPipe`**: the source of the documentation website https://fragpipe.nesvilab.org (see `CNAME`). It holds Markdown pages, static assets, and the site's own Jekyll layout, styles, and scripts.

The `master` and `develop` branches of the same remote hold the FragPipe application code (`FragPipe-GUI/`, `tools/`, `workflows/`, …) and share almost nothing with this tree. Documentation work branches off `gh-pages`, and pull requests target **`gh-pages`, not `master`**.

## Build, preview, test

Apart from the preview workflow described below, there is no build, lint, or test tooling in this branch. GitHub Pages builds the site with Jekyll whenever `gh-pages` is pushed (the classic build: only the plugins GitHub Pages allows, no custom plugins):
- `_config.yml` uses no theme. `_layouts/default.html` is the layout of every page, and `_layouts/home.html` wraps the README with the homepage hero. Both pull in `_includes/`, `assets/css/fragpipe.css`, and `assets/js/fragpipe.js` (plain JavaScript, no dependencies).
- Pages under `docs/` have no YAML front matter. GitHub Pages takes each page's title from its `#` heading, which must be the page's first line.
- Asset URLs in layouts and includes go through `relative_url`, so the site also works under the preview's `/docs-preview` base URL.
- `search.json` is a Liquid template that builds the search index from every page at build time.
- No Gemfile is checked in. To preview locally, keep a Gemfile outside the repository with `gem "github-pages", group: :jekyll_plugins` and `gem "webrick"`, then run `PAGES_REPO_NWO=Nesvilab/FragPipe bundle exec jekyll build --baseurl ""` with `BUNDLE_GEMFILE` pointing at it, and serve the output folder. To see the branch's own pages and images, rewrite the absolute URLs in the built HTML as the preview workflow does.
- `.travis.yml` is left over from the application branch (it builds `MSFragger-GUI` with Gradle). It does nothing here.

### Password-protected preview

`.github/workflows/docs-preview.yml` publishes unreleased docs as a password-protected preview. It runs on every push to a `gh-pages-updates-*` branch of the private `Nesvilab/FragPipe-dev` repository, and can also be run by hand from the Actions tab. It checks the repository name, so it does nothing in the public `Nesvilab/FragPipe`.
- It builds the site with the image that GitHub Pages uses, adding `baseurl: /docs-preview` at build time.
- It then rewrites the absolute `https://fragpipe.nesvilab.org/` and `https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/` URLs in the built HTML, so the preview serves the branch's own pages and images. The Markdown keeps its absolute URLs.
- It deploys with rsync over SSH, using the repository secrets `DOCS_PREVIEW_SSH_KEY`, `DOCS_PREVIEW_KNOWN_HOSTS`, `DOCS_PREVIEW_HOST`, and `DOCS_PREVIEW_USER`. The server lets that key do nothing but rsync into the preview folder. The run fails if the deployed preview can be opened without a login.
- The login is set in the server's Apache config, not in this repository.
- The workflow file goes public when a docs branch is merged into `gh-pages`. Keep the preview URL, the server address, and the login out of it and out of every other file here.

## Site structure and conventions

- **`_data/navigation.yml` is the index of every page.** It feeds the sidebar, the topic cards on the homepage, the breadcrumbs, and the previous/next links. A new page under `docs/` must be added there, in the matching section, or nobody will find it. Removing a page means removing it there and removing its links from other pages.
- **`README.md` is the site homepage.** The topic cards come from `{% include home-cards.html %}`, not from lists in the README. The README on `master`, the GitHub repository's front page, still has the old lists, so the two are no longer copies. If you change shared content such as references or the format-support table, the `master` README may need the same change in a separate PR. The "Building from scratch" section refers to `FragPipe-GUI/`, which exists only on `master`.
- `docs/<name>.md` is served at `https://fragpipe.nesvilab.org/docs/<name>.html`.
- **Links use absolute URLs**, even links between pages here and links within the same page. Follow that style: `https://fragpipe.nesvilab.org/docs/tutorial_fragpipe.html#configure-fragpipe`, not a relative `.md` link.
- **Images** go in `images/` and are embedded with absolute raw-GitHub URLs: `https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/<file>`. Downloadable example files work the same way (`files/`, and `docs/Tutorial-5-DIA-Fragpipe.pdf`). These URLs resolve only after the change is merged into `gh-pages` on the remote, so new images look broken in a branch or PR preview. When a page needs to set an image's size, it uses inline `<img src="..." width="...">`.
- **Anchors are generated from heading text** by kramdown: lowercase, spaces become hyphens, punctuation is dropped. Other pages and the README link to specific anchors, for example `tutorial_glyco.html#load-a-glyco-workflow`. Before renaming a heading, grep the repo for `<page>.html#` and update the links that point to it. Many recent commits are fixes for broken anchors.
- `docs/workflow-sharing/` holds `.workflow` files contributed by users. `tutorial_fragpipe_workflows.md` links to that folder on GitHub.
- `docs/fragpipe_*_collection.md` are curated lists of papers that use FragPipe, listed under "Papers using FragPipe" in the navigation. Each paper is `**Title**  ` / `Authors; *Journal*. Year.  ` / DOI link, then its description, with `---` between papers.

## Page components

`assets/js/fragpipe.js` enhances the rendered Markdown in the browser, so pages stay readable without it. Most of it needs no markup:
- Paragraphs that hold only an image become framed figures that open in a zoomable viewer; the image's title or alt text is the caption.
- A paragraph that starts with `**Note:**`, `**Tip:**`, `**Important:**`, or `**Warning:**` becomes a callout box.
- A blockquote that starts with `**What's new…**` becomes a collapsed box.
- Tables with 12 or more rows get a filter box and sortable columns; Experiment, Bioreplicate, and Plex columns get colored tags; ✓ matrices get check badges.
- The "On this page" list is built from the `##` and `###` headings.

The rest is HTML written into the Markdown. Add `markdown="1"` to a `<div>` whose content is Markdown. Examples of each are in `docs/tutorial_fragpipe.md` unless noted:
- **Tabs**: `<div class="tabs" markdown="1">` around `<div class="tab-panel" data-label="…" markdown="1">` panels (`data-default` picks the open one; `class="tabs app"` with `data-icon` draws the FragPipe tab strip). Links to a heading inside a closed panel open it.
- **Annotated screenshot**: `<figure class="hotspots" data-size="1280x720">` with the image and an `<ol class="hs-legend">` whose items carry `data-box="x,y,w,h"` and `data-marker="x,y"` in the image's pixels.
- **Flow diagram**: `<ol class="flow">` of `<li>` steps with `flow-kicker`, `flow-tool`, and `flow-desc` spans; `optional`, `is-input`, and `is-output` classes style a step (also in `tutorial_DIA.md`).
- **Section filter**: `<div class="section-filter" data-level="3" data-noun="workflows">` before a run of `###` sections makes them filterable, with one chip per `##` group (`tutorial_fragpipe_workflows.md`).
- **File tree**: `<div class="file-tree">` with nested lists of `ft-file` links and `ft-folder` details (`tutorial_fragpipe_outputs.md`).
- **Paper list**: `<div class="paper-list"></div>` before the first paper of a collection page turns the papers into cards with a filter.
