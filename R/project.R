# ---- the Quarto project ---------------------------------------------------------
#
# build_site() assembles a Quarto website project in _quarto/ from the package
# sources, renders it into _quarto/_site/ and, when that is complete, moves it
# to docs/ (publish_site()). _quarto/ is emptied first on every build, except
# Quarto's _freeze/ when `freeze = TRUE`.

project_dir <- function(path) file.path(path, "_quarto")

# The built site's folder, which may also hold the development site in dev/.
docs_dir <- function(path) file.path(path, "docs")

# The finished site's folder: docs/, or docs/dev/ for the development site.
site_dir <- function(path, config = list()) {
  docs <- docs_dir(path)
  if (dev_mode(path, config) == "devel") file.path(docs, "dev") else docs
}

# Where the site is built, until publish_site(). In the package rather than a
# temporary folder, so it's on the same file system as docs/ and moving it
# takes a rename rather than a copy.
build_dir_name <- "_site"
build_dir <- function(path) file.path(project_dir(path), build_dir_name)

dev_modes <- c("release", "devel", "unreleased", "auto")

# Whether the site is set to have a development version's site, which is
# looked for and linked even from a release build (see dev_mode_meta()).
has_dev_mode <- function(config = list()) {
  !is.null(config$development$mode) ||
    nzchar(Sys.getenv("QUARTODOWN_DEV_MODE"))
}

# _quartodown.yml's `development: mode:` (or the QUARTODOWN_DEV_MODE
# environment variable, which takes precedence): "release" (the
# default), "devel" (a site in dev/ for the development version, alongside
# the released version's), or "unreleased" (in the root, for a package not
# yet released). "auto" picks from the version: a fourth component, or a
# third of 9000 or more, makes it devel, unless it's 0.0.0.* or the package
# isn't on CRAN, which make it unreleased, so the root isn't left without a
# site.
dev_mode <- function(path, config = list()) {
  mode <- Sys.getenv("QUARTODOWN_DEV_MODE")
  if (!nzchar(mode)) {
    mode <- config$development$mode
    if (is.null(mode)) {
      mode <- "release"
    }
    if (!is_string(mode) || !mode %in% dev_modes) {
      config_abort(
        "development: mode",
        "must be one of {.or {.val {dev_modes}}}."
      )
    }
  } else if (!mode %in% dev_modes) {
    cli::cli_abort(
      "{.envvar QUARTODOWN_DEV_MODE} must be one of {.or {.val {dev_modes}}}, not {.val {mode}}."
    )
  }
  if (mode != "auto") {
    return(mode)
  }
  version <- desc::desc_get_field("Version", default = "0.0.0", file = path)
  version <- unclass(package_version(version))[[1]]
  in_dev <- length(version) > 3 ||
    (length(version) == 3 && version[[3]] >= 9000)
  if (!in_dev) {
    "release"
  } else if (all(version[1:3] == 0) || isFALSE(on_cran(pkg_name(path)))) {
    # Offline (NA), the version decides.
    "unreleased"
  } else {
    "devel"
  }
}

pkg_name <- function(path) desc::desc_get_field("Package", file = path)

reset_project <- function(path, freeze = FALSE) {
  dir <- project_dir(path)
  files <- list.files(dir, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  if (freeze) {
    files <- files[basename(files) != "_freeze"]
  }
  unlink(files, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  invisible()
}

# Copies `files` (by default everything) in `from` to the same paths under
# `to`.
copy_dir <- function(
  from,
  to,
  files = list.files(from, recursive = TRUE, all.files = TRUE)
) {
  for (dir in unique(file.path(to, dirname(files)))) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  }
  file.copy(file.path(from, files), file.path(to, files), overwrite = TRUE)
  invisible()
}

# ---- package files ----------------------------------------------------------------

# Vignettes, including vignettes/articles/, are rendered by Quarto itself,
# alongside any images or data files they use. Each gets a source_note() under
# its title, ruled off from the text below like a heading (see
# quartodown.scss), as a reference page's is by its first `##` heading.
copy_vignettes <- function(path, config = list()) {
  out <- file.path(project_dir(path), "vignettes")
  copy_dir(file.path(path, "vignettes"), out)
  source <- pkg_repo(path, config)$source
  for (vignette in find_vignettes(path)) {
    file <- file.path(out, vignette)
    lines <- read_utf8(file)
    # Quarto rejects `#|` chunk options that aren't YAML, such as knitr's
    # `#| label, echo = FALSE`, which R Markdown vignettes may use.
    if (grepl("\\.[Rr]md$", vignette)) {
      parts <- split_front_matter(lines)
      front_matter <- parts$front_matter
      if (length(front_matter) == 0) {
        front_matter <- c("---", "---")
      }
      lines <- c(
        append(front_matter, "validate-yaml: false", length(front_matter) - 1),
        parts$body
      )
    }
    note <- source_note(
      file.path("vignettes", vignette),
      source,
      class = "source-note"
    )
    write_utf8(insert_after_front_matter(lines, c(note, "")), file)
  }
}

# `lines` with `insert` after the YAML front matter (`---` to `---` or `...`),
# or at the top if there's none.
insert_after_front_matter <- function(lines, insert) {
  parts <- split_front_matter(lines)
  front_matter <- parts$front_matter
  c(front_matter, if (length(front_matter) > 0) "", insert, parts$body)
}

# man/figures/ holds the images README.md and `\figure{}` use. README.Rmd's
# knitr figures can land in README_files/ instead. The `vignettes: files:` are
# copied to the same paths, so that a vignette's path out of vignettes/, such
# as a child document `../man/rmd/shared.Rmd`, resolves as in the package.
copy_package_files <- function(path, config = list()) {
  for (file in package_files(path, config)) {
    from <- file.path(path, file)
    to <- file.path(project_dir(path), file)
    if (dir.exists(from)) {
      copy_dir(from, to)
    } else if (file.exists(from)) {
      dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
      file.copy(from, to, overwrite = TRUE)
    }
  }
}

# The files and folders copy_package_files() copies, relative to `path`.
package_files <- function(path, config = list()) {
  c("man/figures", "README_files", vignette_files(path, config))
}

# _quartodown.yml's `vignettes: files:`, paths in the package outside
# vignettes/, without trailing slashes.
vignette_files <- function(path, config = list()) {
  if (!is.null(config$vignettes) && !is.list(config$vignettes)) {
    config_abort(
      "vignettes",
      "must be a list, such as {.code files: [man/rmd/]}."
    )
  }
  files <- config$vignettes$files
  if (is.null(files)) {
    return(character())
  }
  is_path <- function(x) is_string(x) && !is.na(x)
  if (
    !is.list(files) &&
      !is.character(files) ||
      !all(vapply(files, is_path, logical(1)))
  ) {
    config_abort("vignettes: files", "must be a list of paths.")
  }
  files <- sub("/+$", "", unlist(files))
  for (file in files) {
    parts <- strsplit(file, "/", fixed = TRUE)[[1]]
    if (grepl("^([/~\\\\]|[A-Za-z]:)", file) || ".." %in% parts) {
      config_abort(
        "vignettes: files",
        "has {.path {file}}, which isn't a path in the package."
      )
    }
    if (parts[[1]] %in% c(".", "", "vignettes", "_quarto")) {
      config_abort(
        "vignettes: files",
        "has {.path {file}}, which isn't outside {.path vignettes/}."
      )
    }
    if (!file.exists(file.path(path, file))) {
      config_abort(
        "vignettes: files",
        "has {.path {file}}, which doesn't exist."
      )
    }
  }
  files
}

# Warns about quoted paths out of vignettes/ in the vignettes, such as
# `read.csv("../data-raw/x.csv")`, to files that aren't copied with them (see
# copy_package_files()), so won't be found. Only paths to files that exist
# count, as other `../` strings may not be paths.
check_vignette_paths <- function(path, config = list()) {
  copied <- package_files(path, config)
  root <- normalizePath(path, winslash = "/")
  found <- character()
  suggest <- character()
  for (vignette in find_vignettes(path)) {
    file <- file.path(path, "vignettes", vignette)
    lines <- read_utf8(file)
    refs <- regmatches(
      lines,
      gregexpr("(?<=[\"'])(\\.\\./)+[^\"'\\s]+(?=[\"'])", lines, perl = TRUE)
    )
    for (ref in unique(unlist(refs))) {
      target <- file.path(dirname(file), ref)
      if (!file.exists(target)) {
        next
      }
      target <- normalizePath(target, winslash = "/")
      if (!startsWith(target, paste0(root, "/"))) {
        next
      }
      rel <- substring(target, nchar(root) + 2)
      if (startsWith(rel, "vignettes/") || is_under(rel, copied)) {
        next
      }
      found <- c(
        found,
        cli::format_inline("{.path vignettes/{vignette}}: {.path {ref}}")
      )
      dir <- if (dir.exists(target)) rel else dirname(rel)
      suggest <- c(suggest, if (dir == ".") rel else paste0(dir, "/"))
    }
  }
  if (length(found) == 0) {
    return(invisible())
  }
  suggest <- unique(suggest)
  cli::cli_warn(c(
    "Vignettes refer to files outside {.path vignettes/} that aren't copied with them, so won't be found:",
    cli_lines(found, "*"),
    "i" = "To copy them, add {.val {suggest}} to {.field vignettes: files:} in {.path {config_file}}."
  ))
}

# Whether each of `files` is one of `paths` or in one of them.
is_under <- function(files, paths) {
  vapply(
    files,
    function(file) any(file == paths | startsWith(file, paste0(paths, "/"))),
    logical(1),
    USE.NAMES = FALSE
  )
}

# _quartodown/, with the files _quartodown.yml's `quarto:` settings refer to.
copy_site_files <- function(path) {
  copy_dir(
    file.path(path, config_dir),
    file.path(project_dir(path), config_dir)
  )
}

# Markdown files rendered as a page of the same name, from the package root or
# .github/.
community_files <- c("CODE_OF_CONDUCT.md", "CONTRIBUTING.md", "SUPPORT.md")

# The path, relative to `path`, of the community file `name`, or NULL.
community_file_source <- function(path, name) {
  candidates <- c(name, file.path(".github", name))
  found <- candidates[file.exists(file.path(path, candidates))]
  if (length(found) == 0) NULL else found[[1]]
}

# Links in `lines` to a community file in .github/ (e.g. the root
# CONTRIBUTING.md's `.github/CODE_OF_CONDUCT.md`), pointed at its page, which
# is at the site's root.
link_community_files <- function(lines, path) {
  for (name in community_files) {
    src <- file.path(".github", name)
    if (identical(community_file_source(path, name), src)) {
      pattern <- paste0(
        "(\\]\\(|href=\")(\\./)?",
        gsub(".", "\\.", src, fixed = TRUE)
      )
      lines <- gsub(pattern, paste0("\\1", name), lines)
    }
  }
  lines
}

# NEWS.md and the community files keep their name; LICENSE.md is the full
# license, and a plain LICENSE file (e.g. the "YEAR:/COPYRIGHT HOLDER:" stub
# of "MIT + file LICENSE") becomes LICENSE-text.md.
import_markdown_files <- function(path, config = list()) {
  out <- project_dir(path)
  read_md <- function(file) github_markdown_to_quarto(read_utf8(file))
  write <- function(lines, name) write_utf8(lines, file.path(out, name))

  repo <- pkg_repo(path, config)
  news <- file.path(path, "NEWS.md")
  if (file.exists(news)) {
    write(news_page(link_news(read_md(news), repo), repo$source), "NEWS.md")
  }
  for (name in community_files) {
    src <- community_file_source(path, name)
    if (!is.null(src)) {
      lines <- link_community_files(read_md(file.path(path, src)), path)
      write(add_source_note(lines, src, repo$source), name)
    }
  }
  if (file.exists(file.path(path, "LICENSE.md"))) {
    lines <- read_md(file.path(path, "LICENSE.md"))
    write(add_source_note(lines, "LICENSE.md", repo$source), "LICENSE.md")
  }
  if (file.exists(file.path(path, "LICENSE"))) {
    write(
      c(
        "---",
        "title: License",
        "---",
        "",
        "```",
        read_utf8(file.path(path, "LICENSE")),
        "```"
      ),
      "LICENSE-text.md"
    )
  }
  invisible()
}

# Rewrites GitHub-flavored Markdown that Quarto doesn't render: alerts
# (`> [!NOTE]` and the lines quoted after it) become callouts, and with
# `mermaid = TRUE`, ```` ```mermaid ```` blocks become ```` ```{mermaid} ````
# diagrams. Quarto runs those as code, so only in a .qmd file, not a .md.
# Executable blocks (```` ```{r} ````, which GitHub shows as R code) become
# plain ones (```` ```r ````), as Quarto refuses to render a .md with them
# and would run them in a .qmd, unless `executable = TRUE` (the source is a
# .qmd). Code blocks are otherwise left alone.
github_markdown_to_quarto <- function(
  lines,
  mermaid = FALSE,
  executable = FALSE
) {
  alert_pattern <- "^\\s*>\\s*\\[!(NOTE|TIP|IMPORTANT|WARNING|CAUTION)\\]\\s*$"
  kinds <- code_block_lines(lines)
  out <- character()
  i <- 1L
  while (i <= length(lines)) {
    line <- lines[[i]]
    kind <- kinds[[i]]
    i <- i + 1L
    if (kind == "open") {
      if (!executable) {
        line <- sub(
          "^(\\s*(```+|~~~+))\\s*\\{\\s*([A-Za-z][A-Za-z0-9_]*)\\b[^}]*\\}\\s*$",
          "\\1\\3",
          line
        )
      }
      if (mermaid) {
        line <- sub("^(\\s*(```+|~~~+))\\s*mermaid\\s*$", "\\1{mermaid}", line)
      }
      out <- c(out, line)
    } else if (nzchar(kind)) {
      out <- c(out, line)
    } else if (grepl(alert_pattern, line, ignore.case = TRUE)) {
      type <- tolower(sub(alert_pattern, "\\1", line, ignore.case = TRUE))
      body <- character()
      while (i <= length(lines) && grepl("^\\s*>", lines[[i]])) {
        body <- c(body, sub("^\\s*> ?", "", lines[[i]]))
        i <- i + 1L
      }
      out <- c(out, "", paste0("::: {.callout-", type, "}"), body, ":::", "")
    } else {
      out <- c(out, line)
    }
  }
  out
}

# `lines` of a Markdown page made from `file` with a source_note() under its
# title: after a leading `#` heading, which is the page's heading when the
# front matter has no `title`, else after the front matter.
add_source_note <- function(lines, file, source = NA_character_) {
  note <- c(source_note(file, source, class = "source-note"), "")
  parts <- split_front_matter(lines)
  titled <- any(grepl("^title\\s*:", parts$front_matter))
  body <- parts$body
  first <- which(nzchar(trimws(body)))[1]
  if (!titled && !is.na(first) && grepl("^#\\s", body[first])) {
    heading <- seq_len(first)
    return(c(parts$front_matter, body[heading], "", note, body[-heading]))
  }
  insert_after_front_matter(lines, note)
}

# NEWS.md as the "Changelog" page, with a source_note() under the title. Its
# `#` headings, usually one per version, are shifted down a level so the title
# is the page's only `<h1>`. Front matter of its own is kept.
news_page <- function(lines, source = NA_character_) {
  if (length(split_front_matter(lines)$front_matter) == 0) {
    text <- !nzchar(code_block_lines(lines))
    shift <- any(grepl("^#\\s", lines[text]))
    lines <- c(
      "---",
      "title: Changelog",
      if (shift) "shift-heading-level-by: 1",
      "---",
      lines
    )
  }
  note <- source_note("NEWS.md", source, class = "source-note")
  insert_after_front_matter(lines, c(note, ""))
}

# Links issues and pull requests (`#123`) and users (`@user`) to `repo`'s
# (see pkg_repo()). Code blocks are left alone.
link_news <- function(lines, repo) {
  text <- !nzchar(code_block_lines(lines))
  if (!is.na(repo$issue)) {
    lines[text] <- gsub(
      "(?<![\\w\\[/&#])#(\\d+)\\b",
      sprintf("[#\\1](%s\\1)", repo$issue),
      lines[text],
      perl = TRUE
    )
  }
  if (!is.na(repo$user)) {
    lines[text] <- gsub(
      "(^|\\s|\\()@([-\\w]+)",
      sprintf("\\1[@\\2](%s\\2)", repo$user),
      lines[text],
      perl = TRUE
    )
  }
  lines
}

# ---- rendering --------------------------------------------------------------------

check_quarto <- function() {
  if (is.null(quarto::quarto_path())) {
    cli::cli_abort(c(
      "Quarto (the command-line tool) isn't installed.",
      "i" = "Install it from {.url https://quarto.org/docs/get-started/}."
    ))
  }
}

# `envvars` makes the package available to the pages' R processes, see
# install_envvars() and load_all_envvars().
# `settings` is the project's Quarto configuration (see write_quarto_config()).
# With `workers`, the pages are rendered in up to that many Quarto processes,
# each on a copy of the project in `scratch` (see shard_pages()).
render_project <- function(
  path,
  envvars,
  settings,
  config = list(),
  quiet = TRUE,
  workers = 1,
  scratch = tempdir()
) {
  dir <- project_dir(path)
  pages <- unlist(settings$project$render)
  if (is.null(pages)) {
    pages <- render_inputs(dir)
  }
  shards <- shard_pages(dir, pages, workers)
  reason <- if (!is.null(shards)) one_process_reason(dir, pages, settings)
  if (!is.null(reason)) {
    cli::cli_inform(c(
      "i" = paste0("Rendering with one Quarto process, as ", reason, ".")
    ))
    shards <- NULL
  }
  projects <- dir
  if (!is.null(shards)) {
    on.exit(unlink(file.path(dir, shards_dir), recursive = TRUE), add = TRUE)
    projects <- write_shard_projects(path, settings, shards, scratch)
  }

  n <- length(render_inputs(dir, vignette_files(path, config)))
  processes <- if (length(projects) > 1) {
    sprintf(" in %d processes", length(projects))
  } else {
    ""
  }
  # Quarto's own output goes to the console unless `quiet`, and a progress
  # step's line would be redrawn over it.
  current <- ""
  step <- if (quiet) {
    cli::cli_progress_step(
      "Rendering {n} page{?s} with Quarto{processes}{current}",
      msg_done = "Rendered {n} page{?s} with Quarto{processes}"
    )
  } else {
    cli::cli_inform("Rendering {n} page{?s} with Quarto{processes}.")
  }

  # In each Quarto process, a page's time runs from Quarto's line starting it
  # to the line starting the next, and the last page's to "Output created",
  # after which Quarto only finishes the site (search index, sitemap). The
  # first page's includes compiling the theme. The step names the page being
  # rendered only where its line can be redrawn, else each update would print
  # a line.
  show_page <- quiet && cli::is_dynamic_tty()
  started <- lapply(projects, function(x) character())
  starts <- lapply(projects, function(x) numeric())
  ends <- rep(NA_real_, length(projects))
  on_line <- function(line, k) {
    file <- rendering_file(line)
    if (!is.na(file)) {
      started[[k]] <<- c(started[[k]], file)
      starts[[k]] <<- c(starts[[k]], as.numeric(Sys.time()))
      if (show_page) {
        current <<- paste0(": ", cli_escape(file))
        cli::cli_progress_update(id = step, force = TRUE)
      }
    } else if (is.na(ends[[k]]) && grepl("^\\s*Output created", line)) {
      ends[[k]] <<- as.numeric(Sys.time())
    }
  }

  # A process rendering again starts its pages over.
  on_restart <- function(k) {
    started[[k]] <<- character()
    starts[[k]] <<- numeric()
    ends[[k]] <<- NA_real_
  }

  result <- run_quarto_render(projects, envvars, quiet, on_line, on_restart)
  if (result$status != 0) {
    cli::cli_abort(c(
      "Quarto failed to render the site.",
      if (quiet) render_error_log(result$stderr)
    ))
  }
  if (!is.null(shards)) {
    merge_shard_sites(path, projects, shards, build_dir(path))
  }

  if (quiet) {
    cli::cli_progress_done(id = step)
  }
  ends[is.na(ends)] <- as.numeric(Sys.time())
  times <- unlist(lapply(seq_along(projects), function(k) {
    stats::setNames(diff(c(starts[[k]], ends[[k]])), started[[k]])
  }))
  cli::cli_bullets(render_time_bullets(times, processes = length(projects)))
  invisible()
}

# The file a line of Quarto's output starts rendering ("[2/31]
# reference/foo.qmd"), with `/` separators, or NA.
rendering_file <- function(line) {
  line <- trimws(gsub("\r", "", line, fixed = TRUE))
  if (!grepl("^\\[\\s*\\d+/\\d+\\]\\s", line)) {
    return(NA_character_)
  }
  gsub("\\", "/", sub("^\\[[^]]*\\]\\s+", "", line), fixed = TRUE)
}

# cli bullets with the seconds Quarto took for the pages in `times` (named by
# file): the reference pages together, each vignette, slowest first (the ten
# slowest, the rest together), the home page, and the other pages together. A
# group of several pages also shows the time per page.
render_time_bullets <- function(times, max_vignettes = 10, processes = 1) {
  file <- as.character(names(times))
  is_ref <- startsWith(file, "reference/") & file != "reference/index.qmd"
  is_vignette <- startsWith(file, "vignettes/")
  is_home <- file == "index.qmd"
  is_other <- !(is_ref | is_vignette | is_home)

  group <- function(x, label) {
    if (length(x) == 1) {
      sprintf("1 %s: %s", label, format_secs(x))
    } else if (length(x) > 1) {
      sprintf(
        "%d %ss: %s (%s each)",
        length(x),
        label,
        format_secs(sum(x)),
        format_secs(mean(x))
      )
    }
  }
  vignettes <- sort(times[is_vignette], decreasing = TRUE)
  shown <- utils::head(vignettes, max_vignettes)
  lines <- c(
    group(times[is_ref], "reference page"),
    sprintf("%s: %s", names(shown), format_secs(shown)),
    group(vignettes[-seq_along(shown)], "more vignette"),
    if (any(is_home)) {
      sprintf("Home page: %s", format_secs(sum(times[is_home])))
    },
    group(times[is_other], "other page")
  )
  bullets <- cli_lines(lines, "*")
  if (processes > 1 && length(bullets) > 0) {
    header <- sprintf("Time per page, summed over %d processes:", processes)
    bullets <- c(stats::setNames(header, ""), bullets)
  }
  bullets
}

format_secs <- function(x) {
  sprintf("%.1fs", x)
}

# Renders each of the Quarto `projects` (folders) at once, each in its own
# Quarto process. The environment variables are set only while Quarto runs,
# so the progress step's messages aren't colored as for the pages. `on_line`
# is called with each line Quarto writes to stderr, where its progress goes,
# and the index of the project it is from, and `on_restart` with the index of
# a project rendered again (see quarto_cache_locked()). Returns the exit
# status and, if a render failed, its stderr.
run_quarto_render <- function(
  projects,
  envvars,
  quiet,
  on_line = NULL,
  on_restart = NULL,
  max_attempts = 3
) {
  # Colored output, as in a terminal; see ansi_to_html(). QUARTO_R, unless set
  # already, makes Quarto run the pages' code with this R.
  local_envvars(c(
    envvars,
    R_CLI_NUM_COLORS = "256",
    if (!nzchar(Sys.getenv("QUARTO_R"))) c(QUARTO_R = R.home("bin"))
  ))
  procs <- lapply(projects, quarto_render_process, quiet = quiet)
  on.exit(
    for (proc in procs) {
      proc$kill_tree()
    },
    add = TRUE
  )

  stderr <- lapply(procs, function(proc) character())
  attempts <- rep(1L, length(procs))
  running <- rep(TRUE, length(procs))
  while (any(running)) {
    processx::poll(procs[running], 200)
    for (k in which(running)) {
      proc <- procs[[k]]
      if (!quiet) {
        cat(paste0(proc$read_output_lines(), "\n"), sep = "")
      }
      lines <- proc$read_error_lines()
      if (!quiet) {
        cat(paste0(lines, "\n"), sep = "", file = stderr())
      }
      for (line in lines) {
        if (!is.null(on_line)) on_line(line, k)
      }
      stderr[[k]] <- c(stderr[[k]], lines)
      if (
        proc$is_incomplete_error() || (!quiet && proc$is_incomplete_output())
      ) {
        next
      }
      proc$wait()
      status <- proc$get_exit_status()
      if (
        status != 0 &&
          attempts[[k]] < max_attempts &&
          quarto_cache_locked(stderr[[k]])
      ) {
        if (!is.null(on_restart)) {
          on_restart(k)
        }
        attempts[[k]] <- attempts[[k]] + 1L
        stderr[[k]] <- character()
        procs[[k]] <- quarto_render_process(projects[[k]], quiet)
        next
      }
      running[[k]] <- FALSE
      # One failed page fails the build, so the other processes are stopped.
      if (status != 0) {
        return(list(
          status = status,
          stderr = paste(stderr[[k]], collapse = "\n")
        ))
      }
    }
  }
  list(status = 0L, stderr = "")
}

# A Quarto process rendering the project in `dir`. Not quarto::quarto_render():
# its `quiet` passes `--quiet`, which drops Quarto's error messages too.
# Without it, Quarto writes its progress and errors to stderr, kept to show the
# error.
quarto_render_process <- function(dir, quiet) {
  processx::process$new(
    quarto::quarto_path(),
    c("render", dir),
    stdout = if (quiet) NULL else "|",
    stderr = "|",
    cleanup_tree = TRUE
  )
}

# Did Quarto fail as another Quarto process held its cache? Quarto keeps the
# themes it compiles in a SQLite database shared by all its processes
# (~/.cache/quarto/sass/<version>/sass.kv), and doesn't wait for its lock.
# Opening the database writes to it if it doesn't exist yet (creating it and
# writing its version), so processes started together on a machine without
# one, such as a CI runner, all create it at once and all but one may fail
# with "database is locked". This happens as the first page is rendered, so a
# process rendered again loses little, and then finds the database.
quarto_cache_locked <- function(stderr) {
  any(grepl("database is locked", stderr, fixed = TRUE))
}

# The files Quarto renders in the project `dir`: those it can render, outside
# `_`/`.` folders and `exclude` (the `vignettes: files:`, which aren't pages),
# and not themselves `_`/`.`-prefixed.
render_inputs <- function(dir, exclude = character()) {
  files <- list.files(
    dir,
    pattern = "\\.(qmd|md|Rmd|ipynb)$",
    recursive = TRUE,
    ignore.case = TRUE
  )
  files[!grepl("(^|/)[_.]", files) & !is_under(files, exclude)]
}

# `project: render:` for the project `dir`: NULL, leaving Quarto to render
# every document, unless some are in `exclude`. Quarto (1.9) still renders
# those under a negated `!man/`, so this lists the pages instead.
render_list <- function(dir, exclude = character()) {
  pages <- render_inputs(dir, exclude)
  if (length(pages) == length(render_inputs(dir))) {
    return(NULL)
  }
  as.list(pages)
}

# The end of Quarto's output, from the line naming the file that failed
# ("[2/31] reference/foo.qmd"), as cli bullets.
render_error_log <- function(stderr) {
  lines <- gsub("\r", "", split_lines(stderr), fixed = TRUE)
  lines <- lines[nzchar(trimws(lines))]
  start <- utils::tail(grep("^\\[\\s*\\d+/\\d+\\]", lines), 1)
  if (length(start) == 1) {
    lines <- lines[start:length(lines)]
  }
  cli_lines(utils::tail(lines, 30))
}

# Replaces the site in site_dir() with the one built in build_dir(), as a stale
# page would otherwise outlive its source. CNAME (GitHub Pages' custom domain)
# and hidden files stay, unless the new site has its own, and so does the
# development site in dev/, which a release build doesn't replace. Only the
# top-level entries are moved, so the two sites are only mixed for an instant,
# and the old one is deleted after that.
publish_site <- function(path, config = list()) {
  from <- build_dir(path)
  dest <- site_dir(path, config)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  new <- list.files(from, all.files = TRUE, no.. = TRUE)
  old <- list.files(dest, all.files = TRUE, no.. = TRUE)
  stale <- old[(!startsWith(old, ".") & old != "CNAME") | old %in% new]
  if (dest == docs_dir(path)) {
    stale <- setdiff(stale, "dev")
  }
  trash <- file.path(project_dir(path), "_old_site")
  dir.create(trash, showWarnings = FALSE)
  for (entry in stale) {
    move_path(file.path(dest, entry), file.path(trash, entry))
  }
  for (entry in new) {
    move_path(file.path(from, entry), file.path(dest, entry))
  }
  # Without it, GitHub Pages runs the site through Jekyll, which drops `_`
  # folders such as _quartodown/.
  file.create(file.path(docs_dir(path), ".nojekyll"))
  unlink(c(trash, from), recursive = TRUE)
  invisible()
}

# Renames `from` to `to`. Where that can't work, as across file systems (docs/
# may be a mount) or onto a folder with files in it, copies it over instead.
move_path <- function(from, to) {
  if (suppressWarnings(file.rename(from, to))) {
    return(invisible())
  }
  if (dir.exists(from)) {
    copy_dir(from, to)
  } else {
    file.copy(from, to, overwrite = TRUE)
  }
  unlink(from, recursive = TRUE)
  invisible()
}

# ---- the package for the pages' code ------------------------------------------
#
# Quarto runs each page's code in a new R process, as run_examples() does the
# reference pages' examples, all in one. The package is either installed into
# a temporary library an R profile puts first on its library path, or, with
# `devel = TRUE`, loaded with pkgload::load_all() by one.

install_envvars <- function(path, scratch) {
  lib <- file.path(scratch, "library")
  dir.create(lib)
  pkg <- pkg_name(path)
  cli::cli_progress_step(
    "Installing {.pkg {pkg}} into a temporary library",
    msg_done = "Installed {.pkg {pkg}} into a temporary library"
  )
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "R"),
    c(
      "CMD",
      "INSTALL",
      "--no-multiarch",
      "--with-keep.source",
      "-l",
      shQuote(lib),
      shQuote(normalizePath(path))
    ),
    stdout = TRUE,
    stderr = TRUE
  ))
  status <- attr(output, "status")
  if (!is.null(status) && status != 0) {
    cli::cli_abort(c(
      "Installing {.pkg {pkg}} failed.",
      "i" = "Fix the installation, or build with {.code devel = TRUE}.",
      cli_lines(utils::tail(output, 20))
    ))
  }
  # R_LIBS alone isn't enough: a profile that sets `.libPaths()`, as callr's
  # do (so under R CMD check run by rcmdcheck), would drop the library again.
  c(
    R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep),
    profile_envvars(
      scratch,
      sprintf(".libPaths(c(%s, .libPaths()))", deparse(normalizePath(lib, "/")))
    )
  )
}

# Compiled code is compiled here, once, and the profile loads it without
# compiling: load_all() compiles a stale DLL in place, in src/, which the
# processes it runs in, started together with `workers > 1`, would all do at
# once, breaking each other's builds.
load_all_envvars <- function(path, scratch) {
  if (!requireNamespace("pkgload", quietly = TRUE)) {
    cli::cli_abort(c(
      "Building with {.code devel = TRUE} needs the {.pkg pkgload} package.",
      "i" = "Install it with {.code install.packages(\"pkgload\")}."
    ))
  }
  if (pkgbuild::needs_compile(path)) {
    pkg <- pkg_name(path)
    cli::cli_progress_step(
      "Compiling {.pkg {pkg}}",
      msg_done = "Compiled {.pkg {pkg}}"
    )
    tryCatch(
      pkgbuild::compile_dll(path, quiet = TRUE),
      error = function(e) {
        cli::cli_abort("Compiling {.pkg {pkg}} failed.", parent = e)
      }
    )
    cli::cli_progress_done()
  }
  profile_envvars(
    scratch,
    sprintf(
      "suppressMessages(pkgload::load_all(%s, compile = FALSE, export_all = FALSE, helpers = FALSE, quiet = TRUE))",
      deparse(normalizePath(path))
    )
  )
}

# Writes an R profile running `code` after the user's own profile, which
# R_PROFILE_USER replaces, so it's run first: an R_PROFILE_USER already set,
# else `.Rprofile`, else `~/.Rprofile`, as R picks it. An environment file
# setting R_PROFILE_USER, as callr's R_ENVIRON does, would override it, so it
# is set from R_ENVIRON_USER too, read last: a copy of the one already set,
# if any (otherwise the user's variables are inherited already).
profile_envvars <- function(scratch, code) {
  profile <- file.path(scratch, "Rprofile.R")
  environ <- file.path(scratch, "Renviron")
  user_environ <- Sys.getenv("R_ENVIRON_USER")
  writeLines(
    c(
      if (nzchar(user_environ) && file.exists(user_environ)) {
        read_utf8(user_environ)
      },
      sprintf("R_PROFILE_USER=\"%s\"", normalizePath(profile, "/", FALSE))
    ),
    environ
  )
  user <- Sys.getenv("R_PROFILE_USER")
  writeLines(
    c(
      if (nzchar(user)) {
        sprintf("if (file.exists(%1$s)) source(%1$s)", deparse(user))
      } else {
        c(
          "if (file.exists('.Rprofile')) {",
          "  source('.Rprofile')",
          "} else if (file.exists('~/.Rprofile')) {",
          "  source('~/.Rprofile')",
          "}"
        )
      },
      code
    ),
    profile
  )
  c(R_PROFILE_USER = profile, R_ENVIRON_USER = environ)
}

# Evaluates `code` with the temporary library of `envvars` (from
# install_envvars()), if any, first on this R session's library path.
with_libpaths <- function(envvars, code) {
  if (is.na(envvars["R_LIBS"])) {
    return(code)
  }
  old <- .libPaths()
  on.exit(.libPaths(old))
  lib <- strsplit(envvars[["R_LIBS"]], .Platform$path.sep, fixed = TRUE)[[1]]
  .libPaths(c(lib[[1]], old))
  code
}

# Sets `envvars` until the calling function exits.
local_envvars <- function(envvars, envir = parent.frame()) {
  old <- Sys.getenv(names(envvars), unset = NA, names = TRUE)
  do.call(Sys.setenv, as.list(envvars))
  defer <- function() {
    unset <- is.na(old)
    Sys.unsetenv(names(old)[unset])
    if (!all(unset)) do.call(Sys.setenv, as.list(old[!unset]))
  }
  do.call(on.exit, list(substitute(defer()), add = TRUE), envir = envir)
  invisible()
}

# The site's own URL: _quartodown.yml's `url:`, else the
# first DESCRIPTION URL that isn't a source repository. NA if there's none.
site_url <- function(path, config = list()) {
  if (!is.null(config$url)) {
    return(sub("/+$", "", config$url))
  }
  urls <- desc::desc_get_urls(path)
  urls <- urls[is.na(repo_host(urls))]
  if (length(urls) == 0) NA_character_ else sub("/+$", "", urls[[1]])
}

# Other packages' sites (made by quartodown or pkgdown) find this package's
# reference pages and vignettes through the pkgdown.yml at its site's root.
write_pkgdown_yml <- function(
  path,
  url = site_url(path),
  config = list(),
  docs = site_dir(path, config)
) {
  if (is.null(url) || is.na(url)) {
    return(invisible())
  }
  vignettes <- find_vignettes(path)
  articles <- as.list(sprintf("%s.html", strip_ext(vignettes)))
  names(articles) <- basename(strip_ext(vignettes))
  yaml::write_yaml(
    list(
      urls = list(
        reference = paste0(url, "/reference"),
        article = paste0(url, "/vignettes")
      ),
      articles = articles
    ),
    file.path(docs, "pkgdown.yml")
  )
}

#' Preview the built site
#'
#' Serves `docs/` (or `docs/dev/`, for a development site; see the
#' Configuration section of [build_site()]), as built by [build_site()], in a
#' web browser. The server keeps running for the rest of the R session and is
#' reused by later calls, including [build_site()]'s (which, with a server
#' already running, leaves the open page to reload instead of opening another).
#' It keeps serving the previous site while [build_site()] runs. An open page
#' reloads if the new build changed it.
#'
#' @inheritParams build_site
#' @return The site's local URL, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' build_site()
#' preview_site()
#' }
preview_site <- function(path = ".") {
  serve_site(path, read_config(path), reopen = TRUE)
}

# Serves the site (see site_dir()), starting a server unless one already
# serves it, and opens it in the browser if it did, or with `reopen`. nanonext
# serves the files from its own threads, so also while this R session is busy
# building. The pages reload themselves (see quartodown-after-body.html).
serve_site <- function(path, config = list(), reopen) {
  docs <- site_dir(path, config)
  if (!file.exists(file.path(docs, "index.html"))) {
    cli::cli_abort(c(
      "No built site found in {.path {docs}}.",
      "i" = "Build it with {.run quartodown::build_site()}."
    ))
  }
  if (!requireNamespace("nanonext", quietly = TRUE)) {
    cli::cli_abort(c(
      "Previewing the site needs the {.pkg nanonext} package.",
      "i" = "Install it with {.code install.packages(\"nanonext\")}."
    ))
  }

  root <- normalizePath(docs)
  started <- !identical(the$server_root, root)
  if (started) {
    if (!is.null(the$server)) {
      the$server$close()
    }
    the$server <- nanonext::http_server(
      "http://127.0.0.1:0",
      nanonext::handler_directory("/", root)
    )
    the$server$start()
    the$server_root <- root
    cli::cli_inform(c("i" = "Previewing the site at {.url {the$server$url}}"))
  }
  if (started || reopen) {
    utils::browseURL(the$server$url)
  }
  invisible(the$server$url)
}

# The preview server, kept across calls so rebuilds reuse it, and the
# packages' CRAN status (see on_cran()).
the <- new.env(parent = emptyenv())
the$on_cran <- list()
