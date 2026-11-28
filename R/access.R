#' Local cache directory
#'
#' Directory where [et_download()] stores files by default, following the
#' user-specific cache location of [tools::R_user_dir()]. Nothing is
#' written until a download is requested.
#'
#' @return A path.
#' @export
#' @examples
#' et_cache_dir()
et_cache_dir <- function() tools::R_user_dir("eyemineR", which = "cache")

.et_get_json <- function(url) {
  jsonlite::fromJSON(url, simplifyVector = FALSE)
}

.et_empty_files <- function() {
  data.frame(name = character(), path = character(), size = numeric(),
             url = character(), stringsAsFactors = FALSE)
}

# Parsers take already-decoded JSON (lists), so they can be tested offline.
.et_parse_figshare <- function(json) {
  if (!length(json)) return(.et_empty_files())
  data.frame(name = vapply(json, function(f) f$name, character(1)),
             path = vapply(json, function(f) f$name, character(1)),
             size = vapply(json, function(f) as.numeric(f$size), numeric(1)),
             url = vapply(json, function(f) f$download_url, character(1)),
             stringsAsFactors = FALSE)
}

.et_parse_zenodo <- function(json) {
  files <- json$files
  if (!length(files)) return(.et_empty_files())
  data.frame(name = vapply(files, function(f) f$key, character(1)),
             path = vapply(files, function(f) f$key, character(1)),
             size = vapply(files, function(f) as.numeric(f$size), numeric(1)),
             url = vapply(files, function(f) f$links$self, character(1)),
             stringsAsFactors = FALSE)
}

.et_parse_osf_page <- function(json, prefix = "") {
  items <- json$data
  files <- list(); folders <- list()
  for (it in items) {
    a <- it$attributes
    if (identical(a$kind, "folder")) {
      folders[[length(folders) + 1L]] <- list(
        path = paste0(prefix, a$name, "/"),
        href = it$relationships$files$links$related$href)
    } else {
      files[[length(files) + 1L]] <- data.frame(
        name = a$name, path = paste0(prefix, a$name),
        size = if (is.null(a$size)) NA_real_ else as.numeric(a$size),
        url = it$links$download, stringsAsFactors = FALSE)
    }
  }
  list(files = if (length(files)) do.call(rbind, files) else .et_empty_files(),
       folders = folders, next_page = json$links$`next`)
}

.et_list_osf <- function(url, prefix = "", depth = 0L, max_depth = 5L) {
  out <- list()
  while (!is.null(url)) {
    pg <- .et_parse_osf_page(.et_get_json(url), prefix)
    out[[length(out) + 1L]] <- pg$files
    if (depth < max_depth) {
      for (f in pg$folders) {
        out[[length(out) + 1L]] <- .et_list_osf(f$href, f$path, depth + 1L, max_depth)
      }
    }
    url <- pg$next_page
  }
  do.call(rbind, out)
}

.et_record <- function(id) {
  cat <- et_catalogue()
  if (!id %in% cat$id) stop("Unknown dataset id. See et_catalogue()$id.", call. = FALSE)
  cat[cat$id == id, ]
}

#' List the files of a catalogued dataset
#'
#' Queries the public API of the repository that hosts the dataset (OSF,
#' figshare or Zenodo) and lists its files. Requires an internet
#' connection. Datasets hosted on other websites return their landing page.
#'
#' @param id Dataset identifier from [et_catalogue()].
#' @return A data frame with `name`, `path` (within the record), `size`
#'   (bytes) and `url` (direct download link).
#' @export
#' @examplesIf interactive()
#' et_files("provo")
et_files <- function(id) {
  r <- .et_record(id)
  repo <- r$repository
  if (is.na(repo)) {
    stop("No repository access is registered for '", id, "'. See its DOI: https://doi.org/",
         r$doi, call. = FALSE)
  }
  switch(repo,
    osf = .et_list_osf(sprintf("https://api.osf.io/v2/nodes/%s/files/osfstorage/", r$record)),
    figshare = .et_parse_figshare(.et_get_json(
      sprintf("https://api.figshare.com/v2/articles/%s/files?page_size=1000", r$record))),
    zenodo = .et_parse_zenodo(.et_get_json(
      sprintf("https://zenodo.org/api/records/%s", r$record))),
    web = data.frame(name = "landing page", path = "", size = NA_real_,
                     url = r$data_url, stringsAsFactors = FALSE)
  )
}

#' Download files of a catalogued dataset
#'
#' Downloads selected files of a dataset into a local cache (by default
#' [et_cache_dir()]), keeping the folder structure of the record. Files
#' already present are not downloaded again unless `overwrite = TRUE`.
#' Please respect the licence of each dataset and cite it (see the
#' `citation` and `licence` columns of [et_catalogue()]).
#'
#' @param id Dataset identifier from [et_catalogue()].
#' @param pattern Optional regular expression to select files by path.
#' @param dir Destination directory.
#' @param overwrite Re-download existing files?
#' @param max_size_mb Safety limit on the total size of the selection;
#'   increase it deliberately for large datasets.
#' @param files Optionally, the output of [et_files()] (avoids querying the
#'   API again).
#' @return The local paths of the selected files, invisibly.
#' @export
#' @examplesIf interactive()
#' paths <- et_download("provo", pattern = "\\.csv$")
#' head(et_read(paths[1]))
et_download <- function(id, pattern = NULL, dir = et_cache_dir(), overwrite = FALSE,
                        max_size_mb = 500, files = NULL) {
  if (is.null(files)) files <- et_files(id)
  if (identical(.et_record(id)$repository, "web")) {
    stop("'", id, "' is distributed through a website, not a repository API. ",
         "Download it manually from ", files$url[1], call. = FALSE)
  }
  if (!is.null(pattern)) files <- files[grepl(pattern, files$path), , drop = FALSE]
  if (!nrow(files)) stop("No files match the selection.", call. = FALSE)
  total <- sum(files$size, na.rm = TRUE) / 1024^2
  if (total > max_size_mb) {
    stop(sprintf("The selection is %.0f MB, above `max_size_mb` (%s). ", total, max_size_mb),
         "Narrow `pattern` or raise `max_size_mb`.", call. = FALSE)
  }
  dest <- file.path(dir, id, files$path)
  for (i in seq_len(nrow(files))) {
    if (file.exists(dest[i]) && !overwrite) next
    dir.create(dirname(dest[i]), recursive = TRUE, showWarnings = FALSE)
    utils::download.file(files$url[i], dest[i], mode = "wb", quiet = TRUE)
  }
  invisible(dest)
}

#' Read a data file from an eye-tracking dataset
#'
#' A thin reader for the formats most often found in open eye-tracking
#' datasets: comma-, tab- or semicolon-separated text (optionally
#' gzip-compressed) and zip archives (extracted next to the archive, and
#' the paths of the extracted files returned). Missing-value codes common in
#' eye-tracking exports (`"."`, `"NA"`, `"n/a"`, empty) are recognised.
#'
#' @param path Path to a file.
#' @param sep Field separator; guessed from the first line when `NULL`.
#' @param ... Passed to [utils::read.table()].
#' @return A data frame, or a character vector of extracted paths for zip
#'   archives.
#' @export
#' @examples
#' head(et_read(et_example_file("eyelink_sample_report")))
et_read <- function(path, sep = NULL, ...) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    exdir <- sub("\\.zip$", "", path, ignore.case = TRUE)
    return(utils::unzip(path, exdir = exdir))
  }
  con <- if (grepl("\\.gz$", path)) gzfile(path) else file(path)
  first <- readLines(con, n = 1L, warn = FALSE, encoding = "UTF-8")
  if (is.null(sep)) {
    counts <- c(`\t` = lengths(regmatches(first, gregexpr("\t", first))),
                `,` = lengths(regmatches(first, gregexpr(",", first))),
                `;` = lengths(regmatches(first, gregexpr(";", first))))
    sep <- names(which.max(counts))
  }
  con <- if (grepl("\\.gz$", path)) gzfile(path) else file(path)
  utils::read.table(con, sep = sep, header = TRUE, quote = "\"", comment.char = "",
                    na.strings = c(".", "NA", "n/a", ""), stringsAsFactors = FALSE,
                    check.names = FALSE, encoding = "UTF-8", fill = TRUE, ...)
}
