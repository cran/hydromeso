.summary_records <- function(ids, classes) {
  valid <- !is.na(ids); nvalid <- sum(valid); missing <- sum(!valid)
  counts <- tabulate(match(ids[valid], classes$class_id), nbins = nrow(classes))
  data.frame(
    class_id = as.integer(classes$class_id), label = classes$label,
    record_count = as.integer(counts),
    percentage = if (nvalid) 100 * counts / nvalid else NA_real_,
    missing_count = missing, stringsAsFactors = FALSE
  )
}

.raster_summary_layer <- function(x, scenario, classes, denominator, analysis_mask) {
  raw <- x
  levels(raw) <- NULL
  area <- terra::cellSize(raw, unit = "m", mask = TRUE)
  z <- terra::zonal(area, raw, fun = "sum", na.rm = TRUE)
  f <- terra::zonal(terra::init(raw, 1), raw, fun = "sum", na.rm = TRUE)
  ids <- classes$class_id
  areas <- stats::setNames(rep(0, length(ids)), ids)
  counts <- stats::setNames(rep(0L, length(ids)), ids)
  if (!is.null(z) && nrow(z)) {
    zi <- match(as.integer(z[, 1]), ids)
    areas[zi[!is.na(zi)]] <- z[!is.na(zi), 2]
  }
  if (!is.null(f) && nrow(f)) {
    fi <- match(as.integer(f[, 1]), ids)
    counts[fi[!is.na(fi)]] <- as.integer(f[!is.na(fi), 2])
  }
  denom <- if (denominator == "mask") {
    if (is.null(analysis_mask)) stop("`analysis_mask` is required for denominator = \"mask\".", call. = FALSE)
    m <- .as_rast(analysis_mask, "analysis_mask")
    if (!isTRUE(terra::compareGeom(x, m, stopOnError = FALSE))) stop("Analysis mask geometry differs.", call. = FALSE)
    as.numeric(terra::global(terra::cellSize(m, unit = "m", mask = TRUE), "sum", na.rm = TRUE)[1, 1])
  } else sum(areas)
  data.frame(
    scenario = scenario, class_id = as.integer(ids), label = classes$label,
    cell_count = as.integer(counts), area_m2 = as.numeric(areas),
    hectares = as.numeric(areas) / 10000, square_kilometres = as.numeric(areas) / 1e6,
    acres = as.numeric(areas) / 4046.8564224,
    percentage = if (denom > 0) 100 * as.numeric(areas) / denom else NA_real_,
    stringsAsFactors = FALSE
  )
}

#' Summarize mesohabitat classes
#'
#' Summarizes classified tables, vectors, rasters, and raster scenarios. Raster
#' areas use [terra::cellSize()] and are valid for projected or geographic grids.
#'
#' Class labels are taken from `scheme` when given. Otherwise they come from the
#' object itself: the category table of a classified raster, or the class and
#' label columns of a table or vector. Results therefore stay correctly labelled
#' after a classified raster has been written to a file and read back. For a
#' table or vector classified with a custom scheme, supply `scheme` to list
#' classes with no records as well.
#'
#' @param x A classified data frame, `SpatVector`, or `SpatRaster`.
#' @param class_col,label_col Classification field names for tables/vectors.
#' @param denominator Raster percentage denominator. `"classified"` (default)
#'   uses the total classified area. `"non_na"` is an alias of `"classified"`,
#'   kept for compatibility. `"mask"` uses the area of `analysis_mask`, for
#'   example the wetted model domain, so unclassified cells inside it count.
#' @param analysis_mask Optional raster mask on the same geometry as `x`; its
#'   non-missing cells define the denominator for `denominator = "mask"`.
#' @param scheme Optional `meso_scheme` that defines the classes to report.
#' @return An ordinary data frame.
#' @seealso [compare_mesohabitat()]
#' @examples
#' tab <- classify_mesohabitat_table(hydromeso_example, "depth", "velocity")
#' summarize_mesohabitat(tab)
#' @export
summarize_mesohabitat <- function(x, class_col = "mesohabitat_class",
                                  label_col = "mesohabitat",
                                  denominator = c("classified", "non_na", "mask"),
                                  analysis_mask = NULL, scheme = NULL) {
  denominator <- match.arg(denominator)
  if (is.data.frame(x)) {
    if (!all(c(class_col, label_col) %in% names(x))) stop("Classification columns were not found.", call. = FALSE)
    classes <- .resolve_classes(x, scheme, class_col, label_col)$classes
    return(.summary_records(x[[class_col]], classes))
  }
  if (inherits(x, "SpatVector")) {
    a <- as.data.frame(x)
    if (!all(c(class_col, label_col) %in% names(a))) stop("Classification attributes were not found.", call. = FALSE)
    classes <- .resolve_classes(x, scheme, class_col, label_col)$classes
    type <- tolower(terra::geomtype(x))
    base <- .summary_records(a[[class_col]], classes)
    if (grepl("polygon", type)) {
      measure <- terra::expanse(x, unit = "m")
      sums <- tapply(measure[!is.na(a[[class_col]])], a[[class_col]][!is.na(a[[class_col]])], sum)
      base$area_m2 <- as.numeric(sums[match(base$class_id, as.integer(names(sums)))])
      base$area_m2[is.na(base$area_m2)] <- 0
      base$percentage_area <- if (sum(base$area_m2)) 100 * base$area_m2 / sum(base$area_m2) else NA_real_
    } else if (grepl("line", type)) {
      measure <- terra::perim(x)
      sums <- tapply(measure[!is.na(a[[class_col]])], a[[class_col]][!is.na(a[[class_col]])], sum)
      base$length_m <- as.numeric(sums[match(base$class_id, as.integer(names(sums)))])
      base$length_m[is.na(base$length_m)] <- 0
      base$percentage_length <- if (sum(base$length_m)) 100 * base$length_m / sum(base$length_m) else NA_real_
    }
    return(base)
  }
  if (inherits(x, "SpatRaster")) {
    out <- lapply(seq_len(terra::nlyr(x)), function(i) {
      layer <- x[[i]]
      classes <- .resolve_classes(layer, scheme)$classes
      .raster_summary_layer(layer, names(x)[i], classes, denominator, analysis_mask)
    })
    return(do.call(rbind, out))
  }
  stop("Unsupported object type for summarization.", call. = FALSE)
}
