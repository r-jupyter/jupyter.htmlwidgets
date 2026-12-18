# What a view needs to show a widget: its HTML, and the manifest of its
# dependencies (PROTOCOL.md, `render`), with the files a page may ask for
# (`files`).

# The `render` message for an htmlwidget, and the dependencies it was made
# from, resolved, which say what files a page may ask for.
widget_render <- function(htmlwidget) {
  rendered <- htmltools::renderTags(htmltools::as.tags(htmlwidget))
  dependencies <- lapply(
    htmltools::resolveDependencies(rendered$dependencies),
    dependency_resolve
  )

  list(
    message = list(
      method = "render",
      html = as.character(rendered$html),
      head = as.character(rendered$head),
      dependencies = lapply(dependencies, dependency_manifest)
    ),
    dependencies = dependencies
  )
}

# A dependency with the absolute path of its directory, in `directory`, or
# its URL, in `href`.
dependency_resolve <- function(dependency) {
  directory <- dependency$src$file
  if (!is.null(directory)) {
    if (!is.null(dependency$package)) {
      directory <- system.file(directory, package = dependency$package)
    }
    dependency$directory <- normalizePath(
      directory,
      winslash = "/",
      mustWork = TRUE
    )
  } else if (!is.null(dependency$src$href)) {
    dependency$href <- dependency$src$href
  } else {
    cli::cli_abort(
      "HTML dependency {.val {dependency$name}} has neither a directory nor a URL."
    )
  }
  dependency
}

dependency_manifest <- function(dependency) {
  file <- function(entry, field) dependency_file(dependency, entry, field)
  attachments <- dependency$attachment
  keys <- names(attachments) %||% as.character(seq_along(attachments))

  list(
    name = dependency$name,
    version = dependency$version,
    directory = dependency$directory,
    all_files = isTRUE(dependency$all_files),
    scripts = unname(lapply(as.list(dependency$script), file, field = "src")),
    stylesheets = unname(lapply(
      as.list(dependency$stylesheet),
      file,
      field = "href"
    )),
    # unname(): an empty named list would be a JSON object, not an array.
    attachments = unname(Map(
      function(key, entry) c(list(key = key), file(entry, "href")),
      keys,
      as.list(attachments)
    )),
    head = dependency$head
  )
}

# A file of the manifest: its path, and its hash and size, or its URL.
# Entries of scripts and stylesheets are paths, or lists with the path in
# `field` and the other attributes of their tag.
dependency_file <- function(dependency, entry, field) {
  path <- if (is.list(entry)) entry[[field]] else entry
  attributes <- if (is.list(entry)) entry[setdiff(names(entry), field)]

  file <- if (!is.null(dependency$directory)) {
    full <- file.path(dependency$directory, path)
    list(path = path, hash = file_hash(full), size = file.size(full))
  } else {
    list(path = path, url = paste(dependency$href, path, sep = "/"))
  }

  if (length(attributes)) {
    file$attributes <- attributes
  }
  file
}

# The declared files of a dependency: its scripts, stylesheets and
# attachments, as paths relative to its directory.
dependency_declared <- function(dependency) {
  path <- function(entry, field) if (is.list(entry)) entry[[field]] else entry
  c(
    vapply(as.list(dependency$script), path, "", field = "src"),
    vapply(as.list(dependency$stylesheet), path, "", field = "href"),
    vapply(as.list(dependency$attachment), path, "", field = "href")
  )
}

# The absolute path of a file of a dependency, or NULL if it isn't one: any
# file in its directory with `all_files`, and only its declared files
# without, as htmltools::copyDependencyToDir() has it.
dependency_file_path <- function(dependency, path) {
  directory <- dependency$directory
  if (is.null(directory) || !is.character(path) || length(path) != 1L) {
    return(NULL)
  }

  if (!isTRUE(dependency$all_files)) {
    declared <- normalizePath(
      file.path(directory, dependency_declared(dependency)),
      winslash = "/",
      mustWork = FALSE
    )
    full <- normalizePath(
      file.path(directory, path),
      winslash = "/",
      mustWork = FALSE
    )
    if (!full %in% declared || !file.exists(full)) {
      return(NULL)
    }
    return(full)
  }

  # Real paths, so that a link in the directory doesn't lead out of it.
  full <- normalizePath(
    file.path(directory, path),
    winslash = "/",
    mustWork = FALSE
  )
  inside <- startsWith(full, paste0(directory, "/"))
  if (!inside || !file.exists(full) || dir.exists(full)) {
    return(NULL)
  }
  full
}

# SHA-256 of a file, as "sha256:<hex>", cached by path, size and
# modification time: libraries such as plotly.js are megabytes.
file_hash <- function(path) {
  info <- file.info(path, extra_cols = FALSE)
  key <- paste(path, info$size, as.numeric(info$mtime), sep = "\r")
  hash <- the$hashes[[key]]
  if (is.null(hash)) {
    hash <- paste0("sha256:", digest::digest(file = path, algo = "sha256"))
    the$hashes[[key]] <- hash
  }
  hash
}

file_read <- function(path) {
  readBin(path, "raw", n = file.size(path))
}
