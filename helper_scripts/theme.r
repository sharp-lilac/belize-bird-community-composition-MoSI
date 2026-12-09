# theme.r

## Define station order ------------------------
station_levels <- c("BRL1", "FWC1", "CBS2", "RCR2", "TPPL", "CT")
station_labels <- c(
    "Black Rock", "Freshwater Creek",
    "Cockscomb Basin", "Runaway Creek",
    "TIDE Lands", "Toucan Ridge"
)
station_names <- setNames(station_labels, station_levels)

## Define point shapes and sizes ------------------------
station_shapes <- c(BRL1 = 16, CBS2 = 17, CT = 15, FWC1 = 3, RCR2 = 18, TPPL = 8)
station_sizes <- c(BRL1 = 1, CBS2 = 1, CT = 1, FWC1 = 1, RCR2 = 4 / 3, TPPL = 1)

## Define color palettes ------------------------
palette <- c("green3", "purple3", "orange2", "skyblue2", "hotpink3", "#008080")
station_colors <- setNames(palette, station_levels)
