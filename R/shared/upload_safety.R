# upload_safety.R — browser-supplied upload names and paths
#
# A fileInput value's $name and $datapath both come from the browser, and a crafted
# client can set them to anything: a name of "../../x.csv" or a datapath of
# "/proc/self/environ". Every place that turns an upload into a file on disk, or
# copies one into a served folder, goes through these.

# TRUE when `path` resolves inside `dir` (both normalised; the file need not exist yet,
# but its folder must). Case-insensitive on Windows.
path_is_inside <- function(path, dir) {
  if (length(path) != 1 || is.na(path) || !nzchar(path)) return(FALSE)
  if (length(dir) != 1 || is.na(dir) || !nzchar(dir) || !dir.exists(dir)) return(FALSE)
  if (basename(path) %in% c(".", "..")) return(FALSE)
  norm <- function(x) normalizePath(x, winslash = "/", mustWork = TRUE)
  d <- tryCatch(norm(dir), error = function(e) NA_character_)
  p <- tryCatch(if (file.exists(path)) norm(path) else file.path(norm(dirname(path)), basename(path)),
                error = function(e) NA_character_)
  if (is.na(d) || is.na(p)) return(FALSE)
  d <- paste0(sub("/+$", "", d), "/")
  if (.Platform$OS.type == "windows") { d <- tolower(d); p <- tolower(p) }
  startsWith(p, d)
}

# The browser's file name reduced to a plain file name: path parts dropped, unusual
# characters replaced, no leading dots or spaces (so never "..", ".env" or a hidden file).
upload_safe_name <- function(x, default = "upload") {
  s <- gsub("[^A-Za-z0-9 ._()-]+", "_", basename(as.character(x)))
  s <- sub("^[ .]+", "", s)
  s[is.na(s) | !nzchar(s)] <- default
  s
}

# Where an upload named `name` may be written inside `dir`, or NA when the name's
# extension is not in `allowed_ext` (lower-case, no dot) or the result would leave `dir`.
upload_dest_path <- function(dir, name, allowed_ext = NULL) {
  nm <- upload_safe_name(name)
  if (length(allowed_ext) && !(tolower(tools::file_ext(nm)) %in% allowed_ext)) return(NA_character_)
  p <- file.path(dir, nm)
  if (!path_is_inside(p, dir)) return(NA_character_)
  p
}

# TRUE when every datapath is an existing file Shiny wrote for an upload, i.e. inside
# this R process's tempdir() (Shiny's FileUploadContext default). Anything else was
# not produced by an upload and must not be read or copied.
upload_datapath_ok <- function(p) {
  p <- as.character(p)
  length(p) > 0 && !anyNA(p) && all(nzchar(p)) && all(file.exists(p)) &&
    all(vapply(p, path_is_inside, logical(1), dir = tempdir()))
}

# The 50 MB upload limit caps the file, not what it unpacks to. An .xlsx is
# a zip (a few KB can declare gigabytes of sheet XML) and an .rds is compressed R data, so
# both are measured before any parser touches them. Returns TRUE, or FALSE with
# attr(, "reason") for a notice. Other types (csv, kml, images, pdf) pass: their parsers
# read the file as it is. Limits are generous for real files: an MLS or registry workbook
# unpacks to a few MB, a mapping profile to a few KB.
UPLOAD_MAX_UNPACKED_XLSX <- 250 * 1024^2
UPLOAD_MAX_XLSX_ENTRIES  <- 2000
UPLOAD_MAX_UNPACKED_RDS  <- 5 * 1024^2
upload_parse_ok <- function(path, name = path) {
  no <- function(why) structure(FALSE, reason = why)
  ext <- tolower(tools::file_ext(as.character(name)))
  if (ext %in% c("xlsx", "xlsm")) {
    entries <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL)   # reads only the zip index
    if (is.null(entries)) return(no("it is not a readable Excel (.xlsx) file"))
    if (nrow(entries) > UPLOAD_MAX_XLSX_ENTRIES) return(no("the workbook has too many parts"))
    if (sum(as.numeric(entries$Length)) > UPLOAD_MAX_UNPACKED_XLSX)
      return(no(sprintf("the workbook unpacks to over %d MB", UPLOAD_MAX_UNPACKED_XLSX / 1024^2)))
  } else if (ext == "rds") {
    # gzfile() reads gzip, bzip2, xz and uncompressed alike; stop counting at the limit.
    con <- tryCatch(gzfile(path, "rb"), error = function(e) NULL)
    if (is.null(con)) return(no("it is not a readable .rds file"))
    on.exit(close(con), add = TRUE)
    n <- 0
    repeat {
      chunk <- tryCatch(readBin(con, "raw", 1024^2), error = function(e) NULL)
      if (is.null(chunk)) return(no("it is not a readable .rds file"))
      if (!length(chunk)) break
      n <- n + length(chunk)
      if (n > UPLOAD_MAX_UNPACKED_RDS)
        return(no(sprintf("it unpacks to over %d MB, far more than a mapping profile", UPLOAD_MAX_UNPACKED_RDS / 1024^2)))
    }
  }
  TRUE
}

# Copy each file of a fileInput value into `dest_dir` under its safe name (never
# overwriting, as before). A file is skipped when its datapath was not written by an
# upload or its name has an extension outside `allowed_ext`. Returns the destination
# paths now present; attr(, "skipped") lists the refused names for a notification.
upload_copy_into <- function(upload, dest_dir, allowed_ext = NULL) {
  written <- character(0); skipped <- character(0)
  if (!is.data.frame(upload) || !all(c("name", "datapath") %in% names(upload))) {
    attr(written, "skipped") <- "(invalid upload)"
    return(written)
  }
  for (i in seq_len(nrow(upload))) {
    dest <- upload_dest_path(dest_dir, upload$name[i], allowed_ext)
    if (is.na(dest) || !upload_datapath_ok(upload$datapath[i]) ||
        !upload_parse_ok(upload$datapath[i], upload$name[i])) {
      skipped <- c(skipped, upload_safe_name(upload$name[i]))
      next
    }
    file.copy(upload$datapath[i], dest)
    if (file.exists(dest)) written <- c(written, dest)
  }
  attr(written, "skipped") <- skipped
  written
}
