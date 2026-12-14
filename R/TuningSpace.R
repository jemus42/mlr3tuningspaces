#' @title Tuning Spaces
#'
#' @description
#' This class defines a tuning space for hyperparameter tuning.
#'
#' For tuning, it is important to create a search space that defines the range over which hyperparameters should be tuned.
#' `TuningSpace` object consists of search spaces from peer-reviewed articles which work well for a wide range of data sets.
#'
#' The `$values` field stores a list of [paradox::TuneToken] which define the search space.
#' These tokens can be assigned to the `$values` slot of a learner's [paradox::ParamSet].
#' When the learner is tuned, the tokens are used to create the search space.
#'
#' @section S3 Methods:
#' * `as.data.table.TuningSpace(x)`\cr
#' Returns a tabular view of the tuning space.\cr
#' [TuningSpace] -> [data.table::data.table()]\cr
#'     * `x` ([TuningSpace])
#'
#' @export
#' @examples
#' library(mlr3tuning)
#'
#' # Get default tuning space of rpart learner
#' tuning_space = lts("classif.rpart.default")
#'
#' # Set tuning space
#' learner = lrn("classif.rpart")
#' learner$param_set$values = tuning_space$values
#'
#' # Tune learner
#' instance = tune(
#'   tnr("random_search"),
#'   task = tsk("sonar"),
#'   learner = learner,
#'   resampling = rsmp ("holdout"),
#'   measure = msr("classif.ce"),
#'   term_evals = 10)
#'
#' instance$result
#'
#' library(mlr3pipelines)
#'
#' # Set tuning space in a pipeline
#' graph_learner = as_learner(po("subsample") %>>%
#'   lts(lrn("classif.rpart")))
TuningSpace = R6Class("TuningSpace",
  public = list(

    #' @field id (`character(1)`)\cr
    #'   Identifier of the object.
    id = NULL,

    #' @field values (`list()`)\cr
    #'   List of [paradox::TuneToken] that describe the tuning space and fixed parameter values.
    values = NULL,

    #' @field tags (`character()`)\cr
    #'   Arbitrary tags to group and filter tuning space e.g. `"classification"` or "`regression`".
    tags = NULL,

    #' @field learner (`character(1)`)\cr
    #'   [mlr3::Learner] of the tuning space.
    learner = NULL,

    #' @field package (`character(1)`)\cr
    #'   Packages which provide the [mlr3::Learner], e.g. \CRANpkg{mlr3learners} for the learner
    #'   [mlr3learners::LearnerClassifRanger] which interfaces the \CRANpkg{ranger} package.
    package = NULL,

    #' @field label (`character(1)`)\cr
    #'   Label for this object.
    #'   Can be used in tables, plot and text output instead of the ID.
    label = NULL,

    #' @field man (`character(1)`)\cr
    #'   String in the format `[pkg]::[topic]` pointing to a manual page for this object.
    #'   The referenced help package can be opened via method `$help()`.
    man = NULL,

    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    #'
    #' @param id (`character(1)`)\cr
    #'   Identifier for the new instance.
    #'
    #' @param values (`list()`)\cr
    #'    List of [paradox::TuneToken] that describe the tuning space and fixed parameter values.
    #'
    #' @param tags (`character()`)\cr
    #'   Tags to group and filter tuning spaces e.g. `"classification"` or "`regression`".
    #'
    #' @param learner (`character(1)`)\cr
    #'   [mlr3::Learner] of the tuning space.
    #'
    #' @param package (`character()`)\cr
    #'   Packages which provide the [mlr3::Learner], e.g. \CRANpkg{mlr3learners} for the learner
    #'   [mlr3learners::LearnerClassifRanger] which interfaces the \CRANpkg{ranger} package.
    #'
    #' @param label (`character(1)`)\cr
    #'   Label for the new instance.
    #'   Can be used in tables, plot and text output instead of the ID.
    #'
    #' @param man (`character(1)`)\cr
    #'   String in the format `[pkg]::[topic]` pointing to a manual page for for the new instance.
    #'   The referenced help package can be opened via method `$help()`.
    initialize = function(id, values, tags, learner, package = character(), label = NA_character_, man = NA_character_) {
      self$id = assert_string(id, min.chars = 1L)
      self$learner = assert_string(learner, min.chars = 1L)
      self$values = assert_list(values, names = "unique")
      self$tags = assert_character(tags, any.missing = FALSE)
      self$package = union("mlr3tuningspaces", assert_character(package, any.missing = FALSE, min.chars = 1L))
      self$label = assert_string(label, na.ok = TRUE)
      self$man = assert_string(man, na.ok = TRUE)
    },

    #' @description
    #' Returns a learner with [paradox::TuneToken] set in parameter set.
    #'
    #' @param ... (named ‘list()’)\cr
    #'   Passed to `mlr3::lrn()`. Named arguments passed to the constructor, to
    #'   be set as parameters in the [paradox::ParamSet], or to be set as public
    #'   field. See `mlr3misc::dictionary_sugar_get()` for more details.
    #' @return [mlr3::Learner]
    get_learner = function(...) {
      learner = lrn(self$learner, ...)
      learner$param_set$values = insert_named(learner$param_set$values, self$values)
      learner
    },

    #' @description
    #' Helper for print outputs.
    #' @param ... (ignored).
    format = function(...) {
       sprintf("<%s:%s>", class(self)[1L], self$id)
    },

    #' @description
    #' Opens the corresponding help page referenced by field `$man`.
    help = function() {
      open_help(self$man)
    },

    #' @description
    #' Printer.
    #'
    #' @param ... (ignored).
    print = function(...) {
      tab = as.data.table(self)
      constants = map(self$values, function(value) if (inherits(value, "TuneToken")) NULL else value)
      set(tab, j = "constant", value = list(unname(constants)))

      msg_h =  if (is.null(self$label) || is.na(self$label)) "" else paste0(": ", self$label)
      cat_cli(cli_h1("{.cls {class(self)[1L]}} ({self$id}){msg_h}"))
      print(tab)
    }
  )
)

#' @include mlr_tuning_spaces.R
add_tuning_space = function(id, values, tags, learner, package = character(), label = NA_character_, man = NA_character_) { # nolint
  tuning_space = TuningSpace$new(id, values, tags, learner, package, label = label, man = paste0("mlr3tuningspaces::", id))
  mlr_tuning_spaces$add(id, tuning_space)
}

# rd_format_misc = function(lower, upper) {
#   if (is.na(lower) || is.na(upper) || is.null(lower) || is.null(upper)) return("-")

#   str = sprintf("%s%s, %s%s",
#     if (is.finite(lower)) "[" else "(",
#     if (is.finite(lower)) c(lower, lower) else c("-\\infty", "-Inf"),
#     if (is.finite(upper)) c(upper, upper) else c("\\infty", "Inf"),
#     if (is.finite(upper)) "]" else ")")
#   paste0("\\eqn{", str[1L], "}{", str[2L], "}")
# }

#' @export
rd_info.TuningSpace = function(obj, ...) { # nolint
  require_namespaces(obj$package)
  ps = lrn(obj$learner)$param_set
  x = c("",
    imap_chr(obj$values, function(space, name) {
      if (is.atomic(space)) {
        sprintf("* %s %s", name, space)
      } else if ("TuneToken" %nin% class(space)) {
        sprintf("* %s -", name)
      } else {
        info = tune_token_info(space)
        switch(ps$params[name, , on = "id"]$cls,
          "ParamLgl" = sprintf("* %s \\[%s\\]", name, as_short_string(info$levels %??% c(TRUE, FALSE))),
          "ParamFct" = sprintf("* %s \\[%s\\]", name, rd_format_string(info$levels)),
          {
            lower = if (is.na(info$lower)) ps$lower[[name]] else info$lower
            upper = if (is.na(info$upper)) ps$upper[[name]] else info$upper
            logscale = if (info$logscale) "Logscale" else character(1)
            sprintf("* %s %s %s", name, rd_format_range(lower, upper), logscale)
          }
        )
      }
    })
  )
  paste(x, collapse = "\n")
}

#' @export
as_search_space.TuningSpace = function(x, ...) { # nolint
  x$get_learner()$param_set$search_space()
}

#' @export
as.data.table.TuningSpace = function(x, ...) {
  tab = map_dtr(x$values, function(value) {
    info = if (inherits(value, "TuneToken")) {
      tune_token_info(value)
    } else {
      list(lower = NA_real_, upper = NA_real_, levels = NULL, logscale = FALSE)
    }
    data.table(lower = info$lower, upper = info$upper, levels = list(info$levels), logscale = info$logscale)
  })
  tab[, "id" := names(x$values)]
  setcolorder(tab, "id")
  tab[]
}

# Bounds on the original scale, levels and logscale flag of a tune token
tune_token_info = function(token) {
  content = token$content
  if (test_class(token, "ObjectTuneToken")) {
    # old paradox: value$content$param
    domain = content$param %??% content
    levels = if (is.list(domain$levels)) domain$levels[[1L]] else domain$levels
    # domains created with logscale = TRUE store their bounds on the log scale
    logscale = isTRUE(domain$cargo[[1L]]$logscale)
    lower = domain$lower %??% NA_real_
    upper = domain$upper %??% NA_real_
    if (logscale) {
      lower = exp(lower)
      upper = exp(upper)
    }
    list(lower = lower, upper = upper, levels = levels, logscale = logscale)
  } else {
    list(lower = content$lower %??% NA_real_, upper = content$upper %??% NA_real_, levels = NULL,
      logscale = isTRUE(content$logscale))
  }
}
