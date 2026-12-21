## ----plot-options, include=FALSE----------------------------------------------
knitr::opts_chunk$set(fig.bg = "white", dev.args = list(bg = "white"))

## ----setup, include=FALSE-----------------------------------------------------
library(hydromeso)

## ----units--------------------------------------------------------------------
ft <- convert_hydraulic_units(depth = c(2, 4.5), velocity = c(1, 2),
                              depth_from = "ft", velocity_from = "ft/s")
classify_mesohabitat_values(ft$depth, ft$velocity)

## ----scheme-figure, fig.cap="The exact eight-class depth-velocity scheme implemented by hydromeso."----
plot_meso_scheme()

