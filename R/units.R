#' Convert hydraulic depth and velocity units
#'
#' Explicitly converts values before classification, using exact factors
#' (1 ft = 0.3048 m).
#'
#' The default scheme is defined in metres and metres per second, at exactly
#' 0.61 and 1.37 m and 0.30 and 0.61 m/s, as published by Cordero and Harris
#' (2026). These values are close to, but not equal to, 2 ft, 4.5 ft, 1 ft/s,
#' and 2 ft/s, so imperial data recorded exactly on one of those round values
#' convert to just below or just above the metric threshold:
#'
#' * 2 ft = 0.6096 m, below 0.61 m: shallow, not medium.
#' * 4.5 ft = 1.3716 m, at or above 1.37 m: deep.
#' * 1 ft/s = 0.3048 m/s, at or above 0.30 m/s: moderate.
#' * 2 ft/s = 0.6096 m/s, below 0.61 m/s: moderate, not fast.
#'
#' The differences are under 5 mm and 5 mm/s and only matter for values within
#' that distance of a threshold. To classify with round imperial boundaries
#' instead, build a custom scheme in feet with [meso_scheme()] and classify the
#' unconverted values; report it as a variant of the published scheme.
#'
#' @param depth,velocity Optional numeric values.
#' @param depth_from,depth_to One of `"m"`, `"cm"`, or `"ft"`.
#' @param velocity_from,velocity_to One of `"m/s"`, `"cm/s"`, or `"ft/s"`.
#' @return A list with converted `depth` and `velocity`.
#' @references Cordero, E. and Harris, A. (2026). Satellite-based surface water change
#' detection and mesohabitat classification at Big Blue—Kansas Rivers
#' confluence. *Ecological Informatics*, 99, 104110.
#' \doi{10.1016/j.ecoinf.2026.104110}.
#' @seealso [meso_scheme_default()], [meso_scheme()]
#' @examples
#' convert_hydraulic_units(depth = 2, velocity = 1,
#'                         depth_from = "ft", velocity_from = "ft/s")
#' @export
convert_hydraulic_units <- function(depth = NULL, velocity = NULL,
                                    depth_from = "m", depth_to = "m",
                                    velocity_from = "m/s", velocity_to = "m/s") {
  df <- c(m = 1, cm = 0.01, ft = 0.3048)
  vf <- c("m/s" = 1, "cm/s" = 0.01, "ft/s" = 0.3048)
  one_string <- function(z) is.character(z) && length(z) == 1L && !is.na(z)
  if (!all(vapply(list(depth_from, depth_to, velocity_from, velocity_to),
                  one_string, logical(1)))) {
    stop("Unit arguments must each be one string.", call. = FALSE)
  }
  if (!depth_from %in% names(df) || !depth_to %in% names(df)) {
    stop("Depth units must be one of: m, cm, ft.", call. = FALSE)
  }
  if (!velocity_from %in% names(vf) || !velocity_to %in% names(vf)) {
    stop("Velocity units must be one of: m/s, cm/s, ft/s.", call. = FALSE)
  }
  if (!is.null(depth) && !is.numeric(depth)) stop("`depth` must be numeric or NULL.", call. = FALSE)
  if (!is.null(velocity) && !is.numeric(velocity)) stop("`velocity` must be numeric or NULL.", call. = FALSE)
  list(
    depth = if (is.null(depth)) NULL else depth * unname(df[depth_from] / df[depth_to]),
    velocity = if (is.null(velocity)) NULL else velocity * unname(vf[velocity_from] / vf[velocity_to])
  )
}

