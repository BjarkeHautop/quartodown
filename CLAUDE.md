# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with
code in this repository.

## What this is

quartodown is an R package that builds Bootstrap 5 package websites with Quarto.
It generates a Quarto website project in `_quarto/` from the package sources,
renders it into `docs/` with `quarto render` (run through `processx`), then
post-processes the HTML. Configuration is the optional
`_quartodown/_quartodown.yml`. The exported API is `use_quartodown()` (one-time
setup, writes `_quartodown/_quartodown.yml` and gitignore entries; in a package
with a `_pkgdown.yml`, `translate_pkgdown()` ([R/pkgdown.R](R/pkgdown.R))
translates it, writing files such as `extra.scss` into `_quartodown/` and
listing what it couldn't translate), `use_quartodown_action()` (writes the
GitHub Pages workflow from
[inst/templates/quartodown.yaml](inst/templates/quartodown.yaml)),
`build_site()` and `preview_site()`.

## Commands

```r
devtools::load_all() # load package for interactive use
devtools::document() # regenerate man/ and NAMESPACE from roxygen
devtools::test() # run all tests
testthat::test_file("tests/testthat/test-tooltips.R") # run one test file
devtools::test(filter = "build-site") # run tests matching a file name
devtools::check() # R CMD check
```

Build this package's own site (needs Quarto installed; CI uses these args):

```r
install.packages(".", repos = NULL, type = "source")
quartodown::build_site() # also previews it when interactive
```

`README.md` is generated from `README.qmd` --- edit the `.qmd` and re-render.

## Architecture

`build_site()` in [R/build_site.R](R/build_site.R) runs three stages:

1. **Before rendering** --- empties `_quarto/` (keeping `_freeze/` with
   `freeze = TRUE`) and writes the whole project into it
   ([R/project.R](R/project.R)): `vignettes/`, `man/figures/`,
   `_quartodown.yml`'s `vignettes: files:` (`vignette_files()`, so vignettes'
   `../` paths resolve; `check_vignette_paths()` warns about uncopied ones, and
   documents in them are kept from rendering by an explicit `project: render:`
   list, `render_list()`, as Quarto ignores a negated `!man/`), `NEWS.md`
   (titled "Changelog", with a source note, `#` headings shifted down a level
   and `#123`/`@user` links, `news_page()`), `LICENSE.md`, `LICENSE` as
   `LICENSE-text.md`, and CODE_OF_CONDUCT/CONTRIBUTING/SUPPORT `.md` from the
   root or `.github/` (pkgdown's layout), plus:
   - These `.md` files and the README go through `github_markdown_to_quarto()`:
     GitHub alerts (`> [!NOTE]`) → callouts; in the README only (written as
     `.qmd`, since Quarto won't run code cells in `.md`), ```` ```mermaid ```` →
     ```` ```{mermaid} ````. Executable ```` ```{r} ```` blocks become plain,
     except in a `.qmd` `home: file:`, and a README.md's code blocks holding a
     chunk's fence become raw HTML (`escape_knitr_blocks()`), since knitr runs
     fences nested in code blocks too.
   - `reference/<topic>.qmd` ([R/rd2qmd.R](R/rd2qmd.R)): each Rd parsed with the
     package's Rd macros ([R/rd-macros.R](R/rd-macros.R)), rendered with
     `tools::Rd2HTML()` running build/install/render `\Sexpr` stages (with the
     package's temp library on `.libPaths()`, so it is installed first, before
     stage 1), then cut into sections (YAML `title:`, `##` headings). `\link`s
     are first rewritten to `\href`s (own topic page, else `href_topic()`,
     [R/links.R](R/links.R)), since Rd2HTML drops link targets; roxygen's R6
     `../../pkg/html/` hrefs likewise. Usage and R6 method usage → fenced
     ```` ```r ````; prose stays HTML except inline `<code>` → Markdown code
     spans, `reqn` → `$`/`$$` math, `$` escaped, language-tagged `<pre>` →
     fenced blocks. Inline `` `r x` `` and blocks holding a chunk's fence stay
     raw HTML (`html_code()`, `html_code_block()`), as knitr would run them. A
     `Source:` line under the title links the files roxygen's
     `% Please edit documentation in` header names (else the `.Rd`) to
     `<GitHub URL>/blob/HEAD/` (`source_note()`, shared with the authors page
     and the vignettes, which `copy_vignettes()` gives one after their front
     matter). The repository's URLs come from `pkg_repo()` (DESCRIPTION's
     GitHub/GitLab/Codeberg `URL`, else its `BugReports`, recognized by
     `repo_host()`, which `site_url()` skips; a `/tree/<branch>/<folder>` URL
     for a package in a subfolder; and `_quartodown.yml`'s pkgdown-style
     `repo:`). Examples are rebuilt from `tools::Rd2ex()` markers into run /
     `\dontrun` (plain block) / `\dontshow` (hidden chunk) blocks, with
     `@examplesIf` conditions as the chunks' `eval=` (evaluated by knitr, with
     the package attached).
   - `_quarto.yml`: fully resolved Quarto config (navbar, footer, theme). User
     overrides from `_quartodown.yml`'s `quarto:` key are applied by
     `merge_quarto_config()` (unnamed lists append, other values replace, `~`
     removes).
   - `index.qmd`: README (or `_quartodown.yml`'s `home: file:`, or without
     either a page from `DESCRIPTION`) + sidebar (unless `home: sidebar: false`,
     which leaves the page as written) ([R/sidebar.R](R/sidebar.R)), whose
     sections `home: sidebar: structure:`/`components:` and `home: links:` set
     as in pkgdown; badges are pulled out of the `<!-- badges: start/end -->`
     block, and `<picture>` light/dark images are rewritten to
     `.light-content`/`.dark-content` `<img>`s.
   - `reference/index.qmd` ([R/reference.R](R/reference.R)): pkgdown-compatible
     `reference:` grouping with selectors (`starts_with()`, `has_concept()`,
     `-`, ...) evaluated against Rd topics. `\keyword{internal}` topics are
     listed (and get a page, see `has_page()`) only when named or selected with
     `internal = TRUE`; `check_internal_links()` warns about `\link{}`s and
     navbar hrefs to pageless ones, which would be plain text or broken. A
     topic's lifecycle stage (`rd_lifecycle()`, from a `lifecycle-<stage>`
     figure leading `\description{}`; one further in, e.g. in an `\item`, is
     ignored) is a badge after its names and `has_lifecycle()`'s key. A section
     titled `internal` (`hidden_block()`) lists topics but isn't shown, as in
     pkgdown.
   - `authors.qmd` ([R/authors.R](R/authors.R)). `_quartodown.yml`'s
     pkgdown-style `authors:` links names or swaps them for HTML
     (`author_display()`, also in the sidebar and footer) and picks the
     sidebar's and footer's roles.
   - Theme files copied verbatim from [inst/quarto/](inst/quarto/)
     (`quartodown.scss`, header/after-body HTML), with `ansi_scss_rules()`
     ([R/ansi.R](R/ansi.R)) appended to `quartodown.scss`. `quarto_theme()`
     builds the light/dark theme lists from `_quartodown.yml`'s `theme:`
     (default `default`, with `quartodown-dark.scss` as the dark theme's last
     layer, so its defaults come first and `extra.scss` can override them);
     `quartodown-fonts.scss` (system fonts, no web fonts) is layered in only
     when the light theme is `default`, so Bootswatch themes keep their fonts.
   - The package's `_quartodown/` folder, copied to `_quarto/_quartodown/` so
     paths in `quarto:` settings resolve the same (Quarto doesn't render `_`
     folders). `extra.scss` is appended to both themes and `extra.css` set as
     `css:`. `docs/.nojekyll` keeps GitHub Pages from dropping it.
   - Then `run_examples()` ([R/examples.R](R/examples.R)) knits every reference
     page with R chunks in one fresh `Rscript` process (split between `workers`
     processes) ([inst/scripts/run-examples.R](inst/scripts/run-examples.R)),
     with the package's envvars, rather than Quarto starting one per page. Its
     hooks copy those of Quarto's knitr engine (`share/rmd/hooks.R`) for the
     options the pages use, and `example_knit_options()` takes Quarto's knitr
     options from the generated `_quarto.yml` (NULL, leaving all pages to
     Quarto, for settings it doesn't handle). Each page is overwritten with the
     executed Markdown, unless knitting fails or leaves `knit_meta`
     (htmlwidgets) or preserved HTML, in which case Quarto runs it. Between
     pages the script clears `globalenv()`, detaches new search-path entries and
     resets the working directory, RNG kind and changed options; options added
     (e.g. by a namespace's `.onLoad()`) and envvars aren't reset. With
     `freeze`, results are cached in
     `_quarto/_freeze/quartodown/reference/<page>/`, keyed by the page's source
     and the knitr options.
2. **Rendering** --- makes the package available to the pages' R processes
   (installed into a temp library prepended via `R_LIBS` and, as profiles such
   as callr's reset `.libPaths()`, a generated `R_PROFILE_USER` profile, or with
   `devel = TRUE` one that runs `pkgload::load_all()`; both first source the
   user's own profile, `profile_envvars()`; plus `R_CLI_NUM_COLORS=256` for
   colored output), renders `_quarto/` into `build_dir()` (`output-dir: _site`,
   i.e. `_quarto/_site/`; with `processx` rather than `quarto::quarto_render()`,
   whose `quiet` passes `--quiet`, which hides errors too, so
   `render_error_log()` can show them; with `workers > 1`, split by
   `shard_pages()` into that many Quarto processes, each on a copy in
   `_quarto/_shards/<k>/` (inside the package, for code that finds it from the
   working directory, e.g. testthat snapshots), whose sites
   `merge_shard_sites()` ([R/workers.R](R/workers.R)) joins, relinking `.qmd`
   hrefs to other shards' pages) and writes `pkgdown.yml` (`urls` + `articles`,
   all that's read of it). The name is fixed: other sites, quartodown's and
   pkgdown's, fetch `<site URL>/pkgdown.yml` to link code to this site, so it
   must not be renamed.
3. **After rendering** --- `postprocess_pages()`
   ([R/code-link.R](R/code-link.R)) reads and writes each page in `build_dir()`
   once. In between, `add_logo_html()` puts `site_logo()`
   (`man/figures/logo.svg`/`.png`, with a `logo-light` variant; off with
   `logo: false`) before the first `<h1>` of every page but 404.html and those
   already showing `man/figures/logo*`, such as the README home page, (on
   `page-columns` grid pages, `wrap_title_block()` makes the title block and
   intro one grid item so text wraps around it), and `link_code_html()` drops
   the other site's `.quartodown-devel`/ `-release` elements
   (`other_site_classes()`) and links its code (replacing Quarto's `code-link`,
   which would wipe code annotations). Code blocks keep Quarto's markup:
   `code_refs()` finds the references in a block's text with R's parser, and
   each is wrapped in a link where Quarto put it; inline code is linked by
   `inline_ref()`. Where a reference links to is decided in
   [R/links.R](R/links.R): the package's own pages, an installed package's site
   (through the `pkgdown.yml` at its root, cached for a week in
   `tools::R_user_dir()`, `cached_download()`) or else rdrr.io. A package that
   isn't installed links only itself, from its `DESCRIPTION` on CRAN
   (`cran_description()`). `_quartodown.yml`'s `links: external:`
   (`link_scope()`, kept as `ctx$external`, and passed to `rd_to_qmd()` for Rd
   `\link`s) narrows this: `sites` (the default) drops the rdrr.io/CRAN
   fallbacks, `all` keeps them, `none` links own pages only. Links to the
   package's own topics get a tooltip ([R/tooltips.R](R/tooltips.R)), whose
   contents go in a hidden `.quartodown-tip-payload`, with signatures
   highlighted with Pandoc's classes (`usage_html()`); the tooltip's style and
   script are in `quartodown.scss` and `quartodown-after-body.html`. xml2 drops
   the ESC of ANSI codes, so `protect_ansi()` ([R/ansi.R](R/ansi.R)) first swaps
   it for a private-use character, and `ansi_to_html()` afterwards converts them
   with `fansi::sgr_to_html()` (not `cli::ansi_html()`, which loses colors of
   nested styles); `strip_search_ansi()` strips them from `search.json`. Then
   `write_llms_txt()` ([R/llms.R](R/llms.R)) strips them from the `.llms.md`
   pages Quarto writes with `website: llms-txt:` (set by `quarto_config()` when
   `quarto_has_llms_txt()`, Quarto ≥ 1.9), drops the second image of light/dark
   pairs, and writes `llms.txt` itself (Quarto's is unordered, and one per
   shard): the home page's text (its sidebar is in an `.llms-hidden-content`
   div, which Quarto leaves out), then links to the vignettes, the reference
   topics grouped as on the index, and the other pages. Then `write_redirects()`
   ([R/redirects.R](R/redirects.R)) writes redirect pages for
   `_quartodown.yml`'s `redirects:` (pkgdown's format; Quarto's `aliases:` needs
   front matter, which generated pages lack). Then `publish_site()`
   ([R/project.R](R/project.R)) moves the finished site to `site_dir()`
   (`docs/`, or `docs/dev/` when `dev_mode()`, from `_quartodown.yml`'s
   pkgdown-style `development: mode:` or `QUARTODOWN_DEV_MODE`, is `devel`,
   which `auto` picks for a `.9000` version of a package `on_cran()`; that also
   puts `site-url` under `dev/` and a `noindex` meta in
   `quartodown-header.html`), by renaming its top-level entries, keeping
   `CNAME`, hidden files and, in `docs/`, `dev/`. So `docs/` keeps the previous
   site during a build and after a failed one. Finally, with
   `preview = interactive()`, `serve_site()` serves `docs/` with nanonext, whose
   native threads keep serving while R builds. The server is kept in the
   package-level `the` environment and reused by later builds. It can't
   live-reload, so on localhost the after-body script re-fetches the page every
   second and reloads when it changed.

### Navbar / articles

[R/articles.R](R/articles.R) finds vignettes: top-level, then every subfolder
(skipping `_`/`.`-prefixed names, as Quarto does). [R/navbar.R](R/navbar.R)
builds the navbar from the `left:`, `right:` and `tools:` lists under
`_quartodown.yml`'s `navbar:`. `tools:` (Quarto's navbar tools, which
`quartodown.scss` moves right of the search box; the theme toggle comes last)
takes only `repo` and items with an `icon:`, and gives `repo` a `text:` as its
tooltip. Each entry is one of:

- A keyword that quartodown expands into a generated item, dropped if the
  package has nothing for it:
  - `intro`: "Get started", linking the vignette named after the package, or the
    only top-level vignette.
  - `reference`: the reference index.
  - `articles`: an "Articles" menu of every vignette no other entry links.
  - `news`: "Changelog", linking `NEWS.md`.
  - `repo`: the repository icon (GitHub, GitLab, else generic), linking the repo
    from `DESCRIPTION`'s `URL`.
- Any other string: a vignette path relative to `vignettes/`, without extension,
  linked with its title.
- A Quarto navbar item (`text:` plus `href:`/`menu:`), passed through. Strings
  in its `menu:` are vignette paths too, and one ending in `/` expands to every
  vignette in that folder.

The default is `left: [intro, reference, articles, news]`, `tools: [repo]`.

With `navbar: style: sidebar`, `quarto_config()` moves the resolved `left` items
into a docked `website: sidebar:` (`sidebar_contents()`): menus become sections,
and the reference item becomes a section listing every topic the index lists
(`sidebar_reference()`, one sub-section per titled group). Labels are plain
text, not code spans, since `link_code_html()` would nest a link in the sidebar
link; `quartodown.scss` sets them in the code font. Pages then have
`body.docked`, which turns off the navbar's width cap and the after-body
script's title alignment, so the title sits above the sidebar.

## Repo layout notes

- `build_site()` parses `man/*.Rd` once with `rd_topics()` (each topic keeps its
  parsed `rd`) and passes the topics to `write_man_pages()`,
  `build_reference_qmd()`, `quarto_config()` and `postprocess_pages()`; their
  `topics = rd_topics(path)` default is for tests. Use `has_page()` for whether
  a topic has a page.

- With `build_site(workers > 1)`, `local_workers()` starts mirai daemons (own
  compute profile, loading the same quartodown, via pkgload when in development)
  and `map_workers()` runs `write_man_page()` and `postprocess_page()` on them,
  re-signalling their warnings and messages. Its `fn` must be a namespace
  function (sent by reference), with data passed as arguments.

- Shared helpers live in [R/utils.R](R/utils.R): `html_escape()`/
  `html_unescape()`, `read_utf8()`/`write_utf8()`, `gsub_fn()` (replace each
  regex match with a function of it and its groups), `cli_escape()`/
  `cli_lines()` (text shown as is in cli messages), `is_string()`, `squish()`,
  `split_lines()`, `code_block_lines()` (Markdown code fences) and
  `split_front_matter()`. Use them rather than re-deriving. Errors and warnings
  about a `_quartodown.yml` field go through `config_abort()`/`config_warn()`
  ([R/build_site.R](R/build_site.R)); checks that need the package's files
  belong in `check_config()`, which runs before the install.

- `_quartodown/_quartodown.yml` configures this package's *own* site
  (dogfooding); `_quarto/` and `docs/` are build outputs.

- Tests create throwaway packages in temp dirs (see `new_pkg()` helper in
  [tests/testthat/helper-pkg.R](tests/testthat/helper-pkg.R)) and test the
  generation functions directly rather than running a full Quarto render; only
  [test-render.R](tests/testthat/test-render.R) runs `build_site()` end to end
  (skipped without Quarto).

- [vignettes/articles/technical.qmd](vignettes/articles/technical.qmd) is a
  user-facing overview of the build (stages, `_quarto/` layout, man pages, code
  links, theme); configuration belongs in `customizing.qmd`. Keep it in sync
  when changing build behavior.

- [vignettes/articles/gallery.qmd](vignettes/articles/gallery.qmd) shows
  screenshots of this site built with each entry in
  `vignettes/articles/gallery/` (its `config.yml` and `_quartodown/` files,
  shown on the page too). Rerun `Rscript tools/gallery.R [entry ...]` (needs
  Quarto and Chrome) after changing the styling.

- Roxygen with markdown. [vignettes/customizing.qmd](vignettes/customizing.qmd)
  is the user-facing reference for `_quartodown.yml`; `@section Configuration:`
  in `build_site()` summarizes each field in a line. Update both when adding
  config keys.
