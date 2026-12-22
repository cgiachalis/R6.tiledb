#' @title Generate a `TileDBFragments` Object
#'
#' @description
#' A class for working with `TileDB` Fragments.
#'
#' ## Initialization
#' A new `TileDBFragments` instance is initialised using the `new()` method or
#' with the functional interface [tdb_fragments()].
#'
#' @returns An object of class `TileDBFragments`, `R6`.
#'
#' @export
TileDBFragments <- R6::R6Class(
  cloneable = FALSE,
  classname = "TileDBFragments",
  public = list(

    #' @description Create a new `TileDBFragments` instance.
    #'
    #' @param uri URI path for the `TileDB` Array.
    #' @param ctx Optional [tiledb::tiledb_ctx()] object.
    #'
    initialize = function(uri, ctx = NULL) {

      if (missing(uri)) {
        cli::cli_abort("{.arg uri} argument is missing.", call = NULL)
      }

      check_uri(uri)

      private$.tiledb_uri <- uri

      # Set context
      if (is.null(ctx)) {
        ctx <- new_context()
      }

      check_tiledb_ctx(ctx)

      private$.tiledb_ctx <- ctx

      # TODO: review
      private$log_debug("initialize", "Initialize TileDBFragments")

    },

    #' @description Print the name of the R6 class.
    #'
    class = function() {
      class(self)[1]
    },

    #' @description Get the number of fragments.
    #'
    #' @return A numeric value.
    #'
    frag_num = function() {

      if (is.null(private$.frag_num)) {
        private$.frag_num <- tiledb::tiledb_fragment_info_get_num(private$finfo())
      }

      private$.frag_num

    },

    #' @description Return a `data.frame` with time stamps and
    #' fragments uris.
    #'
    #' @param trunc_uri `TRUE` for fragment name in the form:  *`__ts1_ts2_<label>_<ver>`*,
    #' otherwise `FALSE` for full path.
    #'
    #' @return An object of class `data.frame` with four columns:
    #'
    #'  - `Fragment`: the fragment index (start at 1)
    #'  - `start_timestamp`: start time-stamp of when fragment was written
    #'  - `end_timestamp`: end time-stamp of when fragment was written
    #'  - `URI`: fragment's truncated uri path (fragment name) when
    #'  `trunc_uri = TRUE` (default), otherwise the full uri path
    #'
    #'  Note that the return object will be of class `data.table` if the
    #'  package is found in your system.
    #'
    frag_uris = function(trunc_uri = TRUE) {

      idx <- self$frag_num()

      private$log_debug("frag_uris", "Number of fragments: {}", idx)

      # No fragments, then return empty data.frame
      if (idx == 0) {
        out <-  data.frame(Fragment = character(),
                           start_timestamp = as.POSIXct(double()),
                           end_timestamp = as.POSIXct(double()),
                           URI = character())
        return(out)

      }

      # C++ index
      idx <- idx - 1
      finfo <- private$finfo()

      lst <- lapply(0:idx, function(.x) {
        uri <- tiledb::tiledb_fragment_info_uri(finfo, .x)
        tsp <- tiledb::tiledb_fragment_info_get_timestamp_range(finfo, .x)
        tsp <- sapply(tsp, as.POSIXct, tz = "UTC", simplify = FALSE)
        data.frame(Fragment = paste0("#",.x + 1),
                   start_timestamp = tsp[[1]],
                   end_timestamp = tsp[[2]],
                   URI = ifelse(trunc_uri, sub(".*__fragments/", "", uri) , uri))

      })

      if (requireNamespace("data.table", quietly = TRUE)) {
        out <- data.table::rbindlist(lst)
      } else {
        out <- do.call(rbind, lst)
      }

      out

    },

    #' @description Refresh the TileDB Fragment Info object.
    #'
    #' @return The object, invisibly.
    #'
    reload_finfo = function() {

      private$.finfo <- tiledb::tiledb_fragment_info(self$uri, ctx = private$.tiledb_ctx)
      private$.frag_num <- NULL

      private$log_debug0("reload_finfo", "Fragment Info reloaded")

      invisible(self)
    },

    #' @description Consolidated fragments to be removed.
    #'
    #' @param trunc_uri `TRUE` for fragment name in the form:  *`__ts1_ts2_<label>_<ver>`*,
    #' otherwise `FALSE` for full path.
    #'
    #' @return An object of class `data.frame` with four columns:
    #'
    #'  - `Fragment`: the fragment index (starts at 1)
    #'  - `start_timestamp`: fragment's start time stamp
    #'  - `end_timestamp`: fragment's end time stamp
    #'  - `URI`: fragment's truncated uri path (fragment name) when
    #'  `trunc_uri = TRUE` (default), otherwise the full uri path
    #'
    #'  Note that the return object will be of class `data.table` if the
    #'  package is found in your system.
    #'
    to_vacuum = function(trunc_uri = TRUE) {

      finfo <- private$finfo()

      idx <- tiledb::tiledb_fragment_info_get_to_vacuum_num(finfo) - 1

      if (idx < 0) {

        private$log_debug0("to_vacuum", "No fragments found to vacuum")

          out <-  data.frame(Fragment = character(),
                             start_timestamp = as.POSIXct(double()),
                             end_timestamp = as.POSIXct(double()),
                             URI = character())
          return(out)

      }

      private$log_debug0("to_vacuum", "{} fragments to vaccum", idx + 1)

      lst <- lapply(0:idx, function(.x) {

        uri <- tiledb::tiledb_fragment_info_get_to_vacuum_uri(finfo, .x)

        trunc01 <-  sub(".*__fragments/__", "", uri)

        tsp <- strsplit(trunc01, split ='_', fixed = TRUE)[[1]]
        tsp <- as.POSIXct(as.numeric(c(tsp[1], tsp[2])) / 1000, tz = "UTC")

        data.frame(Fragment = paste0("#", .x + 1),
                   start_timestamp = tsp[[1]],
                   end_timestamp = tsp[[2]],
                   URI = ifelse(trunc_uri, sub(".*__fragments/", "", uri) , uri))
      })

      if (requireNamespace("data.table", quietly = TRUE)) {
        out <- data.table::rbindlist(lst)
      } else {
        out <- do.call(rbind, lst)
      }

      out

    },

    #' @description Return the number of fragments to vacuum
    #'
    #' @return A numeric value.
    #'
    to_vacuum_num = function() {
      tiledb::tiledb_fragment_info_get_to_vacuum_num(private$finfo())
    },

    #' @description Delete fragments using a time-stamp range.
    #'
    #' @param start_time,end_time Time stamp values. A date time objects
    #' of class `POSIXct`.
    #'
    #' @return A logical `TRUE`, invisibly. Note that if time stamps fall
    #' outside fragments' time range no deletion will incur.
    #'
    delete_fragment_range = function(start_time, end_time) {

      check_timestamp_posixt(start_time)
      check_timestamp_posixt(end_time)

      if (start_time > end_time) {
        cli::cli_abort(
          c("{.arg {deparse(substitute(start_time))}} and {.arg {deparse(substitute(end_time))}} not in the right order.",
            "i" = "Please use {.emph {'<start_timestamp, end_timestamp>'}} format."),
          call = NULL)
      }

      .arr <- tiledb::tiledb_array(self$uri, keep_open = FALSE, ctx = private$.tiledb_ctx)

      tiledb::tiledb_array_delete_fragments(.arr,
                                            ts_start = start_time[1],
                                            ts_end = end_time[2],
                                            ctx = private$.tiledb_ctx)

      # Array handle is open for delete
      .arr <- tiledb::tiledb_array_close(.arr)

      self$reload_finfo()

      private$log_debug0("delete_fragment_range", "Fragments in the range <{},{}> deleted successfully", start_time, end_time)

      invisible(TRUE)

    },

    #' @description Delete fragments using a vector of fragment uris.
    #'
    #' Use `$frag_uris(trunc_uri = FALSE)` method to get a `data.frame`
    #' with all fragment uri paths.
    #'
    #' @param frag_uris A vector of fragment uris.
    #'
    #' @return `TRUE` for successful deletion, invisibly.
    #'
    delete_fragment_list = function(frag_uris) {

      if (isFALSE(is.character(frag_uris))) {
        cli::cli_abort("{.arg {deparse(substitute(frag_uris))}} should be a character vector.", call = NULL)
      }

      .arr <- tiledb::tiledb_array(self$uri, keep_open = FALSE, ctx = private$.tiledb_ctx)

      tiledb::tiledb_array_delete_fragments_list(.arr,
                                                 fragments = frag_uris,
                                                 ctx = private$.tiledb_ctx)

      # Array handle is open for delete
      .arr <- tiledb::tiledb_array_close(.arr)

      self$reload_finfo()

      private$log_debug0("delete_fragment_list", "Fragment list deleted successfully")

      invisible(TRUE)

    },

    #' @description Delete a fragment by index.
    #'
    #' @param n A fragment index to be deleted (starts at 1).
    #'
    #' @return A boolean,  invisibly. `TRUE` for successful deletion and
    #' `FALSE` for no fragment to delete.
    #'
    delete_fragment = function(n) {

      if (isFALSE(.is_scalar_numeric(n))) {
        cli::cli_abort("{.arg n} should be a numeric value.", call = NULL)
      }

      furis <- self$frag_uris(FALSE)

      num_frags <- nrow(furis)

      if (num_frags == 0) {
        cli::cli_alert_info("No fragments found to delete.")
        return(invisible(FALSE))

      }

      if (n > num_frags) {
        cli::cli_abort("Out of bounds fragment index.", call = NULL)
      }

      old_frags <- furis$URI[n]

      .arr <- tiledb::tiledb_array(self$uri, keep_open = FALSE, ctx = private$.tiledb_ctx)

      tiledb::tiledb_array_delete_fragments_list(.arr,
                                                 fragments = old_frags,
                                                 ctx = private$.tiledb_ctx)

      # Array handle is open for delete
      .arr <- tiledb::tiledb_array_close(.arr)

      self$reload_finfo()

      private$log_debug0(" delete_fragment", "#{} fragment deleted successfully", n)

      invisible(TRUE)

    },

    #' @description Get a fragment by index.
    #'
    #' @param fid A fragment index (starts at 1).
    #'
    #' @return An object of class `ifragment`.
    #'
    get_ifragment = function(fid) {

      if (isFALSE(.is_scalar_numeric(fid))) {
        cli::cli_abort("{.arg i} should be a numeric value.", call = NULL)
      }

      if (fid > self$frag_num()) {
        cli::cli_abort("{.arg i} fragment index is out of bounds.", call = NULL)
      }

      finfo <- private$finfo()
      dimnames <- private$dimnames()

      private$ifragment(finfo, fid = fid, dimnames = dimnames)
    },

    #' @description Get the first `n` fragments.
    #'
    #' @param n A numeric value.
    #'
    #' @return An object of class `ifragment_list`.
    #'
    get_first_ifragments = function(n) {

      if (isFALSE(.is_scalar_numeric(n))) {
        cli::cli_abort("{.arg n} should be a numeric value.", call = NULL)
      }

      if (n > self$frag_num()) {
        cli::cli_abort("{.arg n} fragment index is out of bounds.", call = NULL)
      }

      finfo <- private$finfo()
      dimnames <- private$dimnames()

      idx <- 1:n
      out <- lapply(idx, function(.fid) {
        private$ifragment(finfo, fid = .fid, dimnames = dimnames)
      })

      names(out) <- paste0("Frag", idx)
      class(out) <- "ifragment_list"

      out
    },

    #' @description Get the last `n` fragments.
    #'
    #' @param n A numeric value.
    #'
    #' @return An object of class `ifragment_list`.
    #'
    get_last_ifragments = function(n) {

      if (isFALSE(.is_scalar_numeric(n))) {
        cli::cli_abort("{.arg n} should be a numeric value.", call = NULL)
      }

      frag_num <- self$frag_num()

      if (n > frag_num) {
        cli::cli_abort("{.arg n} fragment index is out of bounds.", call = NULL)
      }

      finfo <- private$finfo()
      dimnames <- private$dimnames()

      idx <- seq.int(frag_num - n + 1, frag_num, by = 1)

      out <- lapply(idx, function(.fid) {
        private$ifragment(finfo, fid = .fid, dimnames = dimnames)
      })

      names(out) <- paste0("Frag", idx)
      class(out) <- "ifragment_list"

      out
    },

    #' @description Dump to console the commit fragments.
    #'
    dump = function() {
      tiledb::tiledb_fragment_info_dump(private$finfo())
    },

    #' @description Print Fragments class.
    #'
    print = function() {
      res <- cli::cli_fmt({
      cli::cli_inform("R6Class: {.cls {self$class()}}")
      cli::cli_bullets(c(">" = "URI Basename: {.emph {basename(self$uri)}}"))
      }, collapse = TRUE)

      cat(res)

      invisible(self)
    }
  ),

  active = list(

    #' @field uri The URI of the TileDB object.
    #'
    uri = function(value) {
      if (!missing(value)) {
        private$check_read_only("uri")
      }
      private$.tiledb_uri
    },

    #' @field fragment_info Get the TileDB Fragment Info object as returned by
    #' [tiledb::tiledb_fragment_info].
    #'
    fragment_info = function(value) {
      if (!missing(value)) {
        private$check_read_only("fragment_info")
      }
      private$finfo()
    }
  ),

  private = list(

    .tiledb_uri = NULL,
    .tiledb_ctx = NULL,
    .finfo = NULL,
    .frag_num = NULL,
    .dimnames = NULL,

    # TileDB fragment info object
    finfo = function(){

      if (is.null(private$.finfo)){
        private$.finfo <- tiledb::tiledb_fragment_info(private$.tiledb_uri, ctx = private$.tiledb_ctx)
      }
      private$.finfo
    },

    # Return a list with TileDB dimension names; each element will have an
    # attribute 'dimtype' with TileDB datatype
    dimnames = function() {

      if (is.null(private$.dimnames)) {

        sch <- tiledb::schema(private$.tiledb_uri)
        dims <- tiledb::dimensions(sch)

        private$.dimnames <- lapply(dims, function(.dim) {
          .out <- tiledb::name(.dim)
          attr(.out, "dimtype") <- tiledb::datatype(.dim)
          .out})
      }
      private$.dimnames
    },

    # Return a list with fragment metadata
    #
    # @param finfo A fragment info object
    # @param fid Fragment index (starts at 1)
    # @param dimnames A list of dimnames as return by private$dimnames()
    #
    ifragment = function(finfo, fid, dimnames) {

      flist <- vector(mode = "list", length = 9)

      flist[[1]] <- fid

      fid <- fid - 1 # C++ index
      flist[[2]] <- tiledb::tiledb_fragment_info_uri(finfo, fid = fid)
      flist[[3]] <- if (tiledb::tiledb_fragment_info_sparse(finfo, fid = fid)) {
        "sparse"
      } else if (tiledb::tiledb_fragment_info_dense(finfo, fid = fid)) {
        "dense"
      } else {
        "unknown"
      }

      # non-empty domains
      nonemtydom <- Map(seq_along(dimnames),
                           dimnames,
                           f = function(.i, .x) {
         typestr <- attr(.x, "dimtype")
        .out <- tiledb::tiledb_fragment_info_get_non_empty_domain_index(finfo,
                                                                   fid = fid,
                                                                   did = .i - 1,
                                                                   typestr = typestr)
        attr(.out, "dimtype") <- typestr
        .out
      })
      names(nonemtydom) <- unlist(dimnames)
      flist[[4]] <- nonemtydom

      size <- tiledb::tiledb_fragment_info_get_size(finfo, fid = fid)
      flist[[5]] <- .byte_size_format(size)
      flist[[6]] <- tiledb::tiledb_fragment_info_get_cell_num(finfo, fid = fid)

      flist[[7]] <- tiledb::tiledb_fragment_info_get_timestamp_range(finfo, fid = fid)
      flist[[8]] <- tiledb::tiledb_fragment_info_get_version(finfo, fid = fid)
      flist[[9]] <- tiledb::tiledb_fragment_info_has_consolidated_metadata(finfo, fid = fid)

      names(flist) <- c("fid",
                        "URI",
                        "type",
                        "nonemptydom",
                        "size",
                        "cell_num",
                        "timestamp_range",
                        "version",
                        "consolidated_metadata")

      class(flist) <- "ifragment"

      flist
    },

    log_debug0 = function(method, comment, ...) {

      comment <- spdl::fmt(comment, ...)

      spdl::debug("[{}] [{}${}] {}",
                  getPackageName(parent.frame()),
                  self$class(),
                  method,
                  comment)

    },

    log_debug = function(method, comment, ...) {

      comment <- spdl::fmt(comment, ...)

      spdl::debug("[{}] [{}${}] {} for uri '{}'",
                  getPackageName(parent.frame()),
                  self$class(),
                  method,
                  comment,
                  self$uri)

    }
  )
)
