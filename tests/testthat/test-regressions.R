two_class_scheme <- function() {
  meso_scheme(data.frame(
    class_id = c(1L, 2L), label = c("Slow", "Fast"),
    depth_min = c(0, 0), depth_max = c(Inf, Inf),
    velocity_min = c(0, 0.5), velocity_max = c(0.5, Inf)
  ), name = "Two velocity classes")
}

tiny_rasters <- function() {
  d <- terra::rast(nrows = 2, ncols = 4, xmin = 0, xmax = 40, ymin = 0, ymax = 20,
                   crs = "EPSG:32615")
  terra::values(d) <- c(0.2, 0.8, 1.5, 0.2, 0.2, 0.8, 0.8, 1.5)
  v <- d
  terra::values(v) <- c(0.1, 0.1, 0.1, 0.4, 0.8, 0.4, 0.8, 0.8)
  list(d = d, v = v)
}

test_that("raster classification never overwrites a file unless asked", {
  z <- tiny_rasters(); p <- tempfile(fileext = ".tif")
  classify_mesohabitat_raster(z$d, z$v, filename = p)
  before <- file.info(p)$mtime
  expect_error(classify_mesohabitat_raster(z$d, z$v, filename = p), "exists")
  expect_error(classify_mesohabitat_raster(z$d, z$v, filename = p,
                                           overwrite = FALSE), "exists")
  expect_equal(file.info(p)$mtime, before)
  expect_no_error(classify_mesohabitat_raster(z$d, z$v, filename = p,
                                              overwrite = TRUE))
})

test_that("custom scheme labels survive a GeoTIFF round trip", {
  z <- tiny_rasters(); cs <- two_class_scheme()
  s <- classify_mesohabitat_series(list(a = z$d, b = z$d), list(a = z$v, b = z$v / 2),
                                   scheme = cs)
  p <- tempfile(fileext = ".tif"); terra::writeRaster(s, p)
  reread <- terra::rast(p)
  expect_null(attr(reread, "meso_scheme"))

  sm <- summarize_mesohabitat(reread)
  expect_equal(unique(sm$label), c("Slow", "Fast"))
  expect_equal(nrow(sm), 4L)

  modal <- modal_mesohabitat(reread, ties = "lowest_class")
  expect_equal(terra::levels(modal)[[1]]$mesohabitat, c("Slow", "Fast"))

  out <- tempfile(fileext = ".tif")
  expect_message(write_mesohabitat(reread[[1]], out), "IDs and labels only")
  side <- utils::read.csv(sub("\\.tif$", "_classes.csv", out))
  expect_equal(side$label, c("Slow", "Fast"))

  out2 <- tempfile(fileext = ".tif")
  write_mesohabitat(reread[[1]], out2, scheme = cs)
  side2 <- utils::read.csv(sub("\\.tif$", "_classes.csv", out2))
  expect_true(all(c("depth_min", "velocity_max") %in% names(side2)))
})

test_that("custom table labels are kept after attributes are dropped", {
  cs <- two_class_scheme()
  tab <- classify_mesohabitat_table(data.frame(d = c(1, 1, 1), v = c(0.1, 0.9, 0.2)),
                                    "d", "v", scheme = cs)
  stripped <- tab
  attr(stripped, "meso_scheme") <- NULL  # as after many data-frame operations
  expect_equal(summarize_mesohabitat(stripped)$label, c("Slow", "Fast"))
})

test_that("default-scheme objects still report all eight classes", {
  z <- tiny_rasters(); r <- classify_mesohabitat_raster(z$d, z$v)
  p <- tempfile(fileext = ".tif"); write_mesohabitat(r, p)
  sm <- summarize_mesohabitat(terra::rast(p))
  expect_equal(sm$label, meso_scheme_default()$rules$label)
  side <- utils::read.csv(sub("\\.tif$", "_classes.csv", p))
  expect_equal(side$depth_min, meso_scheme_default()$rules$depth_min)
})

test_that("class colours are keyed by class ID, also when classes are absent", {
  z <- tiny_rasters()
  terra::values(z$d)[1] <- NA  # remove the only Shallow Pool cell
  r <- classify_mesohabitat_raster(z$d, z$v)
  expect_false(1L %in% terra::values(r))
  ct <- terra::coltab(r)[[1]]
  pal <- mesohabitat_palette()
  got <- grDevices::rgb(ct$red, ct$green, ct$blue, maxColorValue = 255)
  expect_equal(got[match(1:8, ct$value)], unname(toupper(pal)))

  p <- tempfile(fileext = ".tif"); write_mesohabitat(r, p, sidecar = FALSE)
  ct2 <- terra::coltab(terra::rast(p))[[1]]
  got2 <- grDevices::rgb(ct2$red, ct2$green, ct2$blue, maxColorValue = 255)
  expect_equal(got2[match(1:8, ct2$value)], unname(toupper(pal)))
})

test_that("rendered raster colours match the legend when classes are absent", {
  skip_on_cran()
  skip_if_not(capabilities("png"))
  t <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 1,
                   crs = "EPSG:32615", vals = c(2, 8))
  levels(t) <- data.frame(value = 1:8, mesohabitat = meso_scheme_default()$rules$label)
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 200, height = 100)
  plot_mesohabitat(t, legend = FALSE, mar = c(0, 0, 0, 0), axes = FALSE, box = FALSE)
  grDevices::dev.off()
  img <- suppressWarnings(terra::rast(f))
  pixel <- function(col, row) {
    cell <- terra::cellFromRowCol(img, row, col)
    if (terra::nlyr(img) >= 3) {
      v <- unlist(img[cell][1:3])
      return(grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255))
    }
    ct <- terra::coltab(img)[[1]]; k <- ct[ct$value == unlist(img[cell]), ]
    grDevices::rgb(k$red, k$green, k$blue, maxColorValue = 255)
  }
  pal <- mesohabitat_palette(); pal[] <- toupper(pal)
  expect_equal(pixel(50, 50), unname(pal["Medium Pool"]))
  expect_equal(pixel(150, 50), unname(pal["Faster than Deep Pool"]))
})

test_that("plotting a custom classification read from file works", {
  z <- tiny_rasters()
  r <- classify_mesohabitat_raster(z$d, z$v, scheme = two_class_scheme())
  p <- tempfile(fileext = ".tif"); terra::writeRaster(r, p)
  f <- tempfile(fileext = ".pdf"); grDevices::pdf(f)
  expect_no_error(plot_mesohabitat(terra::rast(p)))
  expect_error(plot_mesohabitat(terra::rast(p), palette = c(Slow = "red")),
               "no colour")
  grDevices::dev.off()
})

test_that("text files keep rows with apostrophes and hashes", {
  rows <- c("O'Brien Creek", "Reach #2", "Mill Run")
  csv <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(site = rows, depth = c(0.2, 0.8, 1.5),
                              velocity = c(0.1, 0.4, 0.7)), csv, row.names = FALSE)
  got <- classify_mesohabitat_table(csv, "depth", "velocity")
  expect_equal(got$site, rows)
  expect_equal(got$mesohabitat_class, c(1L, 6L, 8L))
  expect_equal(classify_mesohabitat(csv, depth_col = "depth",
                                    velocity_col = "velocity")$site, rows)

  tsv <- tempfile(fileext = ".tsv")
  writeLines(c("site\tdepth\tvelocity", paste0(rows, "\t", c(0.2, 0.8, 1.5), "\t",
                                               c(0.1, 0.4, 0.7))), tsv)
  expect_equal(classify_mesohabitat_table(tsv, "depth", "velocity")$site, rows)

  txt <- tempfile(fileext = ".txt")
  writeLines(c("site depth velocity", "\"O'Brien Creek\" 0.2 0.1",
               "\"Reach #2\" 0.8 0.4"), txt)
  expect_equal(classify_mesohabitat_table(txt, "depth", "velocity")$site, rows[1:2])
})

test_that("comparisons count cells that become unclassified", {
  z <- tiny_rasters()
  a <- classify_mesohabitat_raster(z$d, z$v)
  d2 <- z$d; terra::values(d2)[c(1, 5)] <- NA   # two cells dry
  b <- classify_mesohabitat_raster(d2, z$v)
  cmp <- compare_mesohabitat(a, b)
  cell <- 100  # 10 m x 10 m cells; UTM scale factor makes true areas ~0.5% smaller
  expect_equal(cmp$newly_unclassified_area_m2, 2 * cell, tolerance = 0.01)
  expect_equal(cmp$newly_classified_area_m2, 0)
  expect_equal(cmp$percentage_changed, 25, tolerance = 1e-6)
  lost <- cmp$transitions[is.na(cmp$transitions$to_class), ]
  expect_equal(sort(lost$from_class), c(1L, 5L))
  expect_equal(sort(lost$from_label), c("Fast Riffle", "Shallow Pool"))
  expect_equal(cmp$losses$area_m2[cmp$losses$class_id == 1L], cell, tolerance = 0.01)
  expect_true(all(c("label") %in% names(cmp$gains)))

  old <- compare_mesohabitat(a, b, include_unclassified = FALSE)
  expect_equal(old$percentage_changed, 0)
  expect_false(anyNA(old$transitions$to_class))

  back <- compare_mesohabitat(b, a)
  expect_equal(back$newly_classified_area_m2, 2 * cell, tolerance = 0.01)

  custom <- classify_mesohabitat_raster(z$d, z$v, scheme = two_class_scheme())
  expect_error(compare_mesohabitat(a, custom), "different class tables")
  expect_error(compare_mesohabitat(a, b, include_unclassified = NA), "TRUE or FALSE")
})

test_that("vector labels are unordered factors like table labels", {
  v <- classify_mesohabitat_vector(mesohabitat_example_vector(), "depth", "velocity")
  lab <- v$mesohabitat
  expect_true(is.factor(lab))
  expect_false(is.ordered(lab))
  expect_equal(levels(lab), meso_scheme_default()$rules$label)
})

test_that("median hydraulics report the number of valid scenarios", {
  d1 <- terra::rast(nrows = 1, ncols = 2, vals = c(0.2, 0.8), crs = "EPSG:32615")
  d2 <- d1; terra::values(d2) <- c(NA, 1)
  d3 <- d1; terra::values(d3) <- c(NA, 1.2)
  v <- d1; terra::values(v) <- c(0.1, 0.4)
  got <- mesohabitat_from_median_hydraulics(list(a = d1, b = d2, c = d3),
                                            list(a = v, b = v, c = v))
  expect_equal(as.integer(terra::values(got$valid_scenarios)[, 1]), c(1L, 3L))
})

test_that("unit arguments must be single strings", {
  expect_error(convert_hydraulic_units(1, depth_from = c("ft", "m")), "one string")
  expect_equal(convert_hydraulic_units(2, depth_from = "ft")$depth, 0.6096)
})
