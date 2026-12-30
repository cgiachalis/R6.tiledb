#' @title Generate a `TileDBArray` Object
#'
#' @description Base class for representing a `TileDB` Array.
#'
#' ## Initialization
#' A new `TileDBArray` instance is initialized using the `new()` method:
#'
#' ```r
#'  # uri path
#'  uri <- tempdir()
#'  # new instance
#'  obj <- TileDBArray$new(uri = uri)
#'  # does array exist at this uri
#'  obj$exists() # FALSE
#'
#'  unlink(uri)
#' ```
#' @returns An object of class `TileDBArray`, `R6`.
#'
#' @export
TileDBArray <- R6::R6Class(
  classname = "TileDBArray",
  inherit = TileDBObject,
  public = list(
    #' @description Open TileDB array object for read or write.
    #'
    #' This methods opens the underlying [tiledb::tiledb_array()] object in the
    #' new mode if it is different from the current mode.
    #'
    #' When the new mode and current mode is the same, no action is taken.
    #' To force close and then open again use `reopen()` method.
    #'
    #' When a time-stamp is specified, it will be effective in `"READ"` mode  only.
    #'
    #' @param mode Mode to open : either `"READ"` or `"WRITE"`.  Default is `"READ"`.
    #'
    #' @return The object, invisibly.
    #'
    open = function(mode = c("READ", "WRITE")) {

      private$check_object_is_closed()

      mode <- match.arg(mode)

        tstamp <- self$tiledb_timestamp
        ts_info <- attr(tstamp, which = "ts_info", exact = TRUE) %||% "default"
        tstart <- tstamp$timestamp_start
        tend <- tstamp$timestamp_end

        if (length(tend) == 0) {
          tend <- Sys.time()
        }

        if (mode == "WRITE" || ts_info == "default") {

          # NB: 1. Time-stamp info 'default' is <origin, current time>
          #     2. On WRITE mode, time-travelling is not allowed
          #
          # Here, we open a new array handle with time-range. It is possible to
          # use tiledb_array_open() with existing handle but we might have to reset
          # the time range in array layer; either we use a new handle
          # as we do here, or set the range via libtiledb functionality and then
          # use the cached handled; we do the first.

          private$log_debug("open", "Opening in {} mode", mode)

          private$.tiledb_array <- tiledb::tiledb_array(self$uri,
                                                        query_type = mode,
                                                        query_layout = "UNORDERED",
                                                        keep_open = TRUE,
                                                        ctx = self$ctx)


        } else if (mode == "READ" && ts_info == "user trng") {

          private$log_debug("open",
                            "Opening in {} mode with time range '{}', '{}'",
                            mode,
                            tstart,
                            tend)

          private$.tiledb_array <- tiledb::tiledb_array(self$uri,
                                                        query_type = "READ",
                                                        query_layout = "UNORDERED",
                                                        keep_open = TRUE,
                                                        timestamp_start = tstart,
                                                        timestamp_end = tend,
                                                        ctx = self$ctx)



        } else if (mode == "READ" && ts_info == "user tpnt") {

          private$log_debug("open",
                            "Opening in {} mode with time point '{}'",
                            mode,
                            tend)

          if (is.null(private$.tiledb_array)) {

            # NB: A new instance will not initialise the object until we open it.
            # For open read case at specific time-point, we go via
            # 'tiledb_array_open_at' to set the time range <origin, end>
            # at the array layer, but first we need the array handler.

            private$log_debug("open", "Opening with initialisation")
            private$initialize_object(keep_open = FALSE)
          }

          private$.tiledb_array <- .tiledb_array_open_at2(private$.tiledb_array, "READ", tend)
        }

      private$.mode <- mode
      private$update_metadata_cache()

      invisible(self)

    },

    #' @description Close the object.
    #'
    #' Note that the array time-stamps will be reset.
    #'
    #' @return The object, invisibly.
    #'
    close = function() {

      if (self$is_open()) {

        private$log_debug("close", "Closing array")

        private$.tiledb_array <- .tiledb_array_close2(private$.tiledb_array)

        private$.mode <- "CLOSED"

        # Reset to default timestamps
        private$.tiledb_timestamp <- set_tiledb_timestamp()
      }

      invisible(self)
    },

    #' @description Return a [tiledb::tiledb_array] object.
    #'
    #' It constructs a [tiledb::tiledb_array] object on a new array handle.
    #'
    #' If a `query_type` not provided, it will be inherited from class
    #' mode; in case the class mode is `"CLOSED"`, then the query type
    #' defaults to `"READ"`.
    #'
    #' @param ... Optional arguments to pass to `tiledb::tiledb_array()`.
    #'
    #' @return A [tiledb::tiledb_array] object.
    #'
    tiledb_array = function(...) {

      private$check_object_exists()

      args <- list(...)
      args$uri <- self$uri
      # user has not supplied 'query_type'
      if (is.null(args$query_type)) {
        mode <- self$mode
        args$query_type <- ifelse(mode == "CLOSED", "READ", mode)
      }

      if (is.null(args$ctx)) {
        args$ctx <- self$ctx
      }

      private$log_debug("tiledb_array", "Array handle with query type '{}' and layout '{}'", args$query_type, args$query_layout)

      do.call(tiledb::tiledb_array, args)
    },

    #' @description Retrieve the array schema as TileDB schema.
    #'
    #' @return A [tiledb::tiledb_array_schema] object.
    #'
    schema = function() {

      private$check_object_exists()

      tiledb::schema(self$object)
    },

    #' @description Retrieve schema information.
    #'
    #' @return A `data.frame` object with four column schema
    #'  information: `names`, `types`, `status` and `enum`.
    #'
    schema_info = function() {
      sch <- self$schema()
      data.frame(
        names = tiledb::tiledb_schema_get_names(sch),
        types = tiledb::tiledb_schema_get_types(sch),
        status = .tiledb_schema_get_dim_attr_status(sch),
        enum = .tiledb_schema_get_enumeration_status(sch),
        row.names = NULL
      )
    },

    #' @description Retrieve the array dimensions.
    #'
    #' @return A named list of [tiledb::tiledb_dim] objects.
    #'
    dimensions = function() {
      dims <- tiledb::dimensions(self$schema())
      names(dims) <- vapply_char(dims, tiledb::name)
      dims
    },

    #' @description Retrieve the array attributes.
    #'
    #' @return A list of [tiledb::tiledb_attr] objects.
    #'
    attributes = function() {
      tiledb::attrs(self$schema())
    },

    #' @description Retrieve dimension names.
    #'
    #' @return A character vector with the array's dimension names.
    #'
    dimnames = function() {
      names(self$dimensions())
    },

    #' @description Retrieve attribute names.
    #'
    #' @return A character vector with the array's attribute names.
    #'
    attrnames = function() {
      vapply_char(self$attributes(), FUN = tiledb::name, USE.NAMES = FALSE)
    },

    #' @description Retrieve the names of all columns, including dimensions and
    #' attributes.
    #'
    #' @return A character vector with the array's column names.
    #'
    colnames = function() {

      c(self$dimnames(), self$attrnames())

    },

    #' @description Print summary of the array.
    #'
    print = function() {

      if (self$exists()) {

        cli::cli_div(theme = list(.val = list(color = "cyan"),
                                  .emph = list(color = "orange")))

        dims <- cli::cli_vec(self$dimnames(), list("vec-trunc" = 3))
        attrs <- cli::cli_vec(self$attrnames(), list("vec-trunc" = 3))

        res <- cli::cli_fmt({
          olid <- cli::cli_ol()
          ulid <- cli::cli_ul()
          cli::cli_inform("R6Class: {.cls {self$class()}}")
          cli::cli_bullets(c(">" = "URI Basename: {.emph {basename(self$uri)}}"))
          ulid <- cli::cli_ul()
          cli::cli_li(c("Dimensions: {.val {dims}}", "Attributes: {.val {attrs}}"))
          cli::cli_end(olid)
          cli::cli_end(ulid)

        }, collapse = TRUE)

      } else {

      res <- cli::cli_inform(c("i" = "R6Class: {.cls {self$class()}} object does not exist."))

      }

      cat(res)

      invisible(self)
    }
  ),

  active = list(

    #' @field object Access the underlying [tiledb::tiledb_array()] object. When
    #' used before open() method, the underlying array will be initialised at `"READ"`
    #' mode and kept open.
    #'
    object = function(value) {
      if (!missing(value)) {
        private$check_read_only("object")
      }
      # If the array was created after the object was instantiated, we need to
      # initialize private$.tiledb_array
      if (is.null(private$.tiledb_array)) {
        private$initialize_object(keep_open = TRUE)
      }
      private$.tiledb_array
    }
  ),

  private = list(

    # @field Internal pointer to the TileDB array.
    #
    # Important implementation note:
    # * In TileDB-R there is an unopened handle obtained by tiledb::tiledb_array, which takes
    #   a URI as its argument.
    # * One may then open and close this using tiledb::tiledb_array_open (for read or write)
    #   and tiledb::tiledb_array_close, which take a tiledb_array handle as their first argument.
    #
    # However, for groups:
    # * tiledb::tiledb_group and tiledb::group_open both return an object opened for read or write.
    # * Therefore for groups we cannot imitate the behaviour for arrays.
    #
    # For this reason there is a limit to how much handle-abstraction we can do in the TileDBObject
    # parent class. In particular, we cannot have a single .tiledb_object shared by both TileDBArray
    # and TileDBGroup.
    #
    .tiledb_array = NULL,

    # @description Initialise object
    #
    # Once the array has been created this initializes the TileDB array object
    # and stores the reference in private$.tiledb_array.
    #
    # @param keep_open Should the array be kepted open?
    #
    initialize_object = function(keep_open = TRUE) {
      private$.tiledb_array <- tiledb::tiledb_array(
        uri = self$uri,
        ctx = self$ctx,
        query_layout = "UNORDERED",
        keep_open = keep_open
      )

      if (keep_open) {
        private$.mode <- "READ"
      } else {
        private$.mode <- "CLOSED"
      }
    }
  )
)
