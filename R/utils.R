
.string_collapse <- function(x, sep = ", ") {
  paste0(x, collapse = sep)
}

.string_starts_with <- function(x, prefix) {
  prefix <- paste0("^", prefix)
  grepl(prefix, x)
}

vapply_char <- function(X, FUN, ..., USE.NAMES = TRUE) {
  vapply(X, FUN, FUN.VALUE = character(1L), ..., USE.NAMES = USE.NAMES)
}

vapply_lgl <- function(X, FUN, ..., USE.NAMES = TRUE) {
  vapply(X, FUN, FUN.VALUE = logical(1L), ..., USE.NAMES = USE.NAMES)
}

vapply_int <- function(X, FUN, ..., USE.NAMES = TRUE) {
  vapply(X, FUN, FUN.VALUE = integer(1L), ..., USE.NAMES = USE.NAMES)
}


#' Check if a vector is named
#' @noRd
.is_named <- function(x, allow_empty = TRUE) {
  nms <- names(x)
  !is.null(nms) && ifelse(allow_empty, TRUE, all(nzchar(nms)))
}

.is_named_list <- function(x) {
  #  is.list(x) && !(is.null(names(x)) | '' %in% names(x))
  is.list(x) && .is_named(x, FALSE)
}

.is_character_or_null <- function(x) {
  .is_scalar_character(x) || is.null(x)
}

.is_logical_or_null <- function(x) {
  .is_scalar_logical(x) || is.null(x)
}

.is_scalar <- function(x, type) {
  (typeof(x) == type) && is.atomic(x) && length(x) == 1L
}

.is_character <- function(x) {
  typeof(x) == "character"
}

.is_scalar_character <- function(x) {

  .is_scalar(x, "character")
}

.is_scalar_logical <- function(x) {

  .is_scalar(x, "logical")
}

.is_scalar_double <- function(x) {

  .is_scalar(x, "double")
}

.is_scalar_numeric <- function(x) {
  (typeof(x) %in% c("double", "integer")) && is.atomic(x) && length(x) == 1L
}

.posixt_to_int64char <- function(x) {
  check_timestamp_posixt(x)
  as.character(bit64::as.integer64(as.numeric(x) * 1000))
}

.systime_to_int64char <- function() {
  as.character(bit64::as.integer64(as.numeric(Sys.time()) * 1000))
}

# nocov start
.set_log_level <- function(s = "debug") {
  spdl::set_pattern("[%X] [%L] %v");
  spdl::set_level(s)
}

# @param ctx TileDB Context
# @param ts a tiledb_timestamp object
.set_group_timestamps <- function(ctx, ts) {

  cfg <- tiledb::config(ctx)
  tstart <- ts$timestamp_start
  tend <- ts$timestamp_end

  if (length(tstart) > 0) {
    cfg["sm.group.timestamp_start"] <- .posixt_to_int64char(tstart)
  } else {
    cfg["sm.group.timestamp_start"] <- "0"
  }

  if (length(tend) > 0) {
    cfg["sm.group.timestamp_end"] <- .posixt_to_int64char(tend)
  } else {
    cfg["sm.group.timestamp_end"] <- "18446744073709551615"
  }

  new_context(cfg)
}


# nocov end

# Modified from tiledb:::tiledb_schema_get_dim_attr_status
# 1-> Dim, 2 -> Attr
.tiledb_schema_get_dim_attr_status <- function(sch) {
  stopifnot(`The 'sch' argument must be a schema` = is(sch,
                                                       "tiledb_array_schema"))
  dom <- tiledb::domain(sch)
  dims <- tiledb::dimensions(dom)
  attrs <- tiledb::attrs(sch)

  c(rep("Dim", length(dims)), rep("Attr", length(attrs)))
}

# Modified from tiledb:::tiledb_schema_get_enumeration_status
.tiledb_schema_get_enumeration_status <- function(sch) {
  stopifnot(`The 'sch' argument must be a schema` = is(sch,
                                                       "tiledb_array_schema"))
  dom <- tiledb::domain(sch)
  dims <- tiledb::dimensions(dom)
  nms <- vapply_char(dims, tiledb::name)
  dim_enum <- rep(FALSE, length(dims))
  names(dim_enum) <- nms

  attrs <- tiledb::attrs(sch)
  c(dim_enum, vapply_lgl(attrs, tiledb::tiledb_attribute_has_enumeration))
}

#' Create a demo array for `UCBAdmissions` dataset
#'
#' @param uri The uri path.
#'
#' @export
demo_array_UCBAdmissions <- function(uri) {

  idx_cols <- c("Dept", "Gender")
  df <- as.data.frame(datasets::UCBAdmissions)

  tiledb::fromDataFrame(df[1:8, ], uri, col_index = idx_cols, sparse = TRUE)

  arr <- tiledb::tiledb_array(uri)
  arr[] <- df[9:16, ]
  arr[] <- df[17:24, ]

  invisible(TRUE)

}


#' Create a new TileDB Context
#'
#' Compared to `tiledb_ctx()`, this variant does not cache the
#' context and does not accept a character vector of configuration parameters.
#'
#' @param cfg A configuration object [tiledb::tiledb_config()].
#'
#' @keywords internal
#'
#' @export
new_context <- function(cfg = NULL) {

  if (is.null(cfg)) {
    ptr <- .libtiledb_ctx()
  } else if (is(cfg, "tiledb_config")) {
    ptr <- .libtiledb_ctx(cfg@ptr)
  } else{
    cli::cli_abort("{.arg {deparse(substitute(cfg))}} should be of class {.help [{.fun tiledb_config}](tiledb::tiledb_config)}.", call = NULL)
  }

  ctx <- new("tiledb_ctx", ptr = ptr)

  # set context tags
  tiledb::tiledb_ctx_set_tag(ctx, "x-tiledb-api-language", "r")
  tiledb::tiledb_ctx_set_tag(ctx, "x-tiledb-api-language-version",
                     as.character(packageVersion("tiledb")))

  # Maybe use osVersion?
  if (.Platform$OS.type == "windows") {
    si <- utils::win.version()
  } else {
    info <- Sys.info()
    si <- paste(info["sysname"], info["release"], info["machine"], collapse = "")
  }

  tiledb::tiledb_ctx_set_tag(ctx, "x-tiledb-api-sys-platform", si)

  ctx
}

#' Create a new TileDB VFS
#'
#' Compared to [tiledb::tiledb_vfs()], this variant does not cache the
#' `tiledb_vfs` and does not accept configuration parameters.
#'
#' @param ctx A TileDB Context (optional).
#'
#' @keywords internal
#'
#' @export
new_vfs <- function(ctx) {

  if (missing(ctx)) {
    ctx <- new_context()
  }

  ptr <- .libtiledb_vfs(ctx@ptr)
  vfs <- new("tiledb_vfs", ptr = ptr)

  invisible(vfs)
}
