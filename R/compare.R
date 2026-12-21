#' Compare two classified mesohabitat rasters
#'
#' Reports nominal transitions, gains and losses by class, unchanged area, area
#' that became classified or unclassified, and percentage changed. Numeric
#' differences between IDs are never interpreted.
#'
#' Cells classified in one raster but missing (`NA`) in the other are reported
#' as transitions to or from an unclassified state, labelled `NA`. In hydraulic
#' scenario work these are usually cells that dried or newly wetted, or cells
#' outside one model's wetted domain. By default they count as change: area that
#' leaves a class for an unclassified state is a loss for that class.
#'
#' @param before,after Single-layer classified `SpatRaster` objects or raster
#'   paths. Both must use the same class table.
#' @param align `"error"` (default) or `"after_to_before"`; explicit alignment
#'   uses nearest-neighbor resampling because class values are categorical.
#' @param include_unclassified If `TRUE` (default), cells classified in only
#'   one raster are included in the transitions, gains, losses, and percentage
#'   changed. If `FALSE`, only cells classified in both rasters are compared.
#' @return A list with:
#'   \describe{
#'     \item{`transitions`}{One row per observed `from_class`/`to_class` pair,
#'       with labels, cell counts, and area in square metres. `NA` classes
#'       denote unclassified cells.}
#'     \item{`gains`, `losses`}{Area gained and lost by each class.}
#'     \item{`unchanged_area_m2`}{Area classified identically in both rasters.}
#'     \item{`newly_unclassified_area_m2`}{Area classified in `before` but not
#'       in `after`.}
#'     \item{`newly_classified_area_m2`}{Area classified in `after` but not in
#'       `before`.}
#'     \item{`percentage_changed`}{Changed area as a percentage of all compared
#'       area.}
#'   }
#' @seealso [summarize_mesohabitat()]
#' @examples
#' h <- mesohabitat_example_rasters()
#' low <- classify_mesohabitat_raster(h$depth, h$velocity)
#' high <- classify_mesohabitat_raster(h$depth * 1.25, h$velocity * 1.15)
#' compare_mesohabitat(low, high)$percentage_changed
#' @export
compare_mesohabitat <- function(before, after,
                                align = c("error", "after_to_before"),
                                include_unclassified = TRUE) {
  before <- .pick_layer(.as_rast(before, "before"), NULL, "before")
  after <- .pick_layer(.as_rast(after, "after"), NULL, "after")
  align <- match.arg(align)
  if (!is.logical(include_unclassified) || length(include_unclassified) != 1L ||
      is.na(include_unclassified)) {
    stop("`include_unclassified` must be TRUE or FALSE.", call. = FALSE)
  }
  cb <- .classes_from_raster(before)
  ca <- .classes_from_raster(after)
  if (!is.null(cb) && !is.null(ca) && !.same_classes(cb, ca)) {
    stop("`before` and `after` have different class tables; compare rasters ",
         "classified with the same scheme.", call. = FALSE)
  }
  classes <- if (!is.null(cb)) cb else if (!is.null(ca)) ca else
    .resolve_classes(before)$classes

  if (!isTRUE(terra::compareGeom(before, after, stopOnError = FALSE))) {
    if (align == "error") stop("Classified raster geometries differ.", call. = FALSE)
    if (!.has_crs(before) || !.has_crs(after)) stop("Alignment requires both CRSs.", call. = FALSE)
    after <- if (isTRUE(terra::same.crs(before, after)))
      terra::resample(after, before, method = "near") else
      terra::project(after, before, method = "near")
  }
  levels(before) <- NULL
  levels(after) <- NULL

  # Encode each cell's pair as before * m + after, with 0 for unclassified.
  # Class IDs are positive integers, so the code is exact and invertible.
  maxima <- c(
    classes$class_id,
    terra::global(before, "max", na.rm = TRUE)[1, 1],
    terra::global(after, "max", na.rm = TRUE)[1, 1]
  )
  m <- max(maxima, na.rm = TRUE) + 1
  b <- terra::ifel(is.na(before), 0, before)
  a <- terra::ifel(is.na(after), 0, after)
  code <- b * m + a
  keep <- if (include_unclassified) code > 0 else b > 0 & a > 0
  code <- terra::mask(code, keep, maskvalues = c(0, NA))

  vals <- c(terra::init(code, 1), terra::cellSize(before, unit = "m", mask = FALSE))
  names(vals) <- c("cell_count", "area_m2")
  z <- terra::zonal(vals, code, fun = "sum", na.rm = TRUE)
  if (is.null(z) || !nrow(z)) {
    z <- data.frame(code = numeric(), cell_count = numeric(), area_m2 = numeric())
  }
  codes <- round(as.numeric(z[[1L]]))
  from <- as.integer(codes %/% m)
  to <- as.integer(codes %% m)
  from[from == 0L] <- NA_integer_
  to[to == 0L] <- NA_integer_
  label_of <- function(id) classes$label[match(id, classes$class_id)]
  transitions <- data.frame(
    from_class = from, from_label = label_of(from),
    to_class = to, to_label = label_of(to),
    cell_count = as.integer(z[["cell_count"]]),
    area_m2 = as.numeric(z[["area_m2"]]),
    stringsAsFactors = FALSE
  )
  ord <- order(is.na(transitions$from_class), transitions$from_class,
               is.na(transitions$to_class), transitions$to_class)
  transitions <- transitions[ord, , drop = FALSE]
  rownames(transitions) <- NULL

  ids <- sort(unique(c(classes$class_id, stats::na.omit(c(from, to)))))
  area <- transitions$area_m2
  same <- !is.na(transitions$from_class) & !is.na(transitions$to_class) &
    transitions$from_class == transitions$to_class
  gains <- vapply(ids, function(id) {
    sum(area[which(transitions$to_class == id & !same)])
  }, numeric(1))
  losses <- vapply(ids, function(id) {
    sum(area[which(transitions$from_class == id & !same)])
  }, numeric(1))
  unchanged <- sum(area[same])
  total <- sum(area)
  list(
    transitions = transitions,
    gains = data.frame(class_id = ids, label = label_of(ids), area_m2 = gains,
                       stringsAsFactors = FALSE),
    losses = data.frame(class_id = ids, label = label_of(ids), area_m2 = losses,
                        stringsAsFactors = FALSE),
    unchanged_area_m2 = unchanged,
    newly_unclassified_area_m2 = sum(area[!is.na(transitions$from_class) &
                                            is.na(transitions$to_class)]),
    newly_classified_area_m2 = sum(area[is.na(transitions$from_class) &
                                          !is.na(transitions$to_class)]),
    percentage_changed = if (total > 0) 100 * (total - unchanged) / total else NA_real_
  )
}
