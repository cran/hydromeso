# Internal helpers that recover a classification's class table (IDs and labels)
# from the classified object itself. Attributes attached to terra objects do not
# survive a round trip through a file, so the categories stored in a raster, or
# the ID and label columns of a table or vector, are the reliable record of
# which scheme produced a result.

.base_palette <- c("#56B4E9", "#0072B2", "#003B73", "#A6D854",
                   "#1B9E77", "#E6AB02", "#D95F02", "#7570B3")

.palette_for_classes <- function(classes) {
  n <- nrow(classes)
  cols <- if (n <= length(.base_palette)) .base_palette[seq_len(n)] else
    grDevices::hcl.colors(n, "Dark 3")
  stats::setNames(cols, classes$label)
}

.classes_from_scheme <- function(scheme) {
  data.frame(class_id = as.integer(scheme$rules$class_id),
             label = as.character(scheme$rules$label),
             stringsAsFactors = FALSE)
}

.is_valid_scheme <- function(scheme) {
  inherits(scheme, "meso_scheme") &&
    isTRUE(tryCatch({
      validate_meso_scheme(scheme)
      TRUE
    }, error = function(e) FALSE))
}

.classes_from_raster <- function(x) {
  if (!inherits(x, "SpatRaster")) return(NULL)
  is_cat <- terra::is.factor(x)
  if (!any(is_cat)) return(NULL)
  lv <- terra::levels(x)[[which(is_cat)[1L]]]
  if (!is.data.frame(lv) || ncol(lv) < 2L || !nrow(lv)) return(NULL)
  out <- data.frame(class_id = as.integer(lv[[1L]]),
                    label = as.character(lv[[2L]]),
                    stringsAsFactors = FALSE)
  out <- out[!is.na(out$class_id) & !is.na(out$label) & nzchar(out$label), ,
             drop = FALSE]
  if (!nrow(out)) return(NULL)
  rownames(out) <- NULL
  out
}

.classes_from_columns <- function(ids, labels) {
  ok <- !is.na(ids) & !is.na(labels)
  if (!any(ok)) return(NULL)
  pairs <- unique(data.frame(class_id = as.integer(ids[ok]),
                             label = as.character(labels[ok]),
                             stringsAsFactors = FALSE))
  if (anyDuplicated(pairs$class_id) || anyDuplicated(pairs$label)) {
    stop("Class IDs and labels in `x` do not correspond one to one.",
         call. = FALSE)
  }
  pairs <- pairs[order(pairs$class_id), , drop = FALSE]
  rownames(pairs) <- NULL
  pairs
}

.observed_classes <- function(x, class_col, label_col) {
  if (inherits(x, "SpatRaster")) return(.classes_from_raster(x))
  if (inherits(x, "SpatVector")) x <- as.data.frame(x)
  if (is.data.frame(x) && all(c(class_col, label_col) %in% names(x))) {
    return(.classes_from_columns(x[[class_col]], x[[label_col]]))
  }
  NULL
}

.classes_within <- function(observed, reference) {
  key <- function(z) paste(z$class_id, z$label, sep = "\r")
  all(key(observed) %in% key(reference))
}

.same_classes <- function(a, b) {
  identical(as.integer(a$class_id), as.integer(b$class_id)) &&
    identical(as.character(a$label), as.character(b$label))
}

# Resolve the classes of a classified object. Order of precedence: an explicit
# `scheme`; a valid attached scheme that agrees with the object's own classes;
# the default scheme when the object's classes are consistent with it; and
# otherwise the classes recorded in the object (with `scheme = NULL`).
.resolve_classes <- function(x, scheme = NULL,
                             class_col = "mesohabitat_class",
                             label_col = "mesohabitat") {
  if (!is.null(scheme)) {
    scheme <- .check_scheme(scheme)
    return(list(scheme = scheme, classes = .classes_from_scheme(scheme)))
  }
  observed <- .observed_classes(x, class_col, label_col)
  attached <- attr(x, "meso_scheme")
  if (.is_valid_scheme(attached)) {
    ac <- .classes_from_scheme(attached)
    if (is.null(observed) || .classes_within(observed, ac)) {
      return(list(scheme = attached, classes = ac))
    }
  }
  default <- meso_scheme_default()
  dc <- .classes_from_scheme(default)
  if (is.null(observed) || .classes_within(observed, dc)) {
    return(list(scheme = default, classes = dc))
  }
  list(scheme = NULL, classes = observed)
}
