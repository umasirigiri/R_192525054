# Integrated R Data Representation Framework: Smart Agriculture and Crop Monitoring
# Name: S. Uma | Register No: 192525054

# =====================================================================
# TASK 1: Data architecture blueprint (entities mapped to R structures)
# =====================================================================
blueprint <- data.frame(
  entity    = c("Farm", "Field", "Sensor reading", "Daily moisture grid", "Crop calendar"),
  r_type    = c("S3 object (named list)", "data.frame", "data.frame", "matrix", "list"),
  source    = c("Farm registration", "Field survey", "IoT soil sensors",
                "Derived from readings", "Agronomy records"),
  frequency = c("Once", "Per season", "Hourly or daily", "Daily", "Per season"),
  stringsAsFactors = FALSE
)

# =====================================================================
# TASK 2: Farm and field core data representation
# =====================================================================
soil_levels <- c("Sandy", "Loam", "Clay", "Silt")
crop_levels <- c("Rice", "Wheat", "Maize", "Cotton", "Sugarcane")

# Location: a small named list
make_location <- function(lat, lon, elevation_m) {
  stopifnot(lat >= -90, lat <= 90, lon >= -180, lon <= 180)
  list(lat = lat, lon = lon, elevation_m = elevation_m)
}

# Fields: one row per field, every column has a fixed type
make_fields <- function(field_id, area_ha, soil_type, crop, planting_date, irrigated) {
  stopifnot(
    !anyDuplicated(field_id),
    all(area_ha > 0),
    all(soil_type %in% soil_levels),
    all(crop %in% crop_levels)
  )
  data.frame(
    field_id      = as.character(field_id),
    area_ha       = as.numeric(area_ha),
    soil_type     = factor(soil_type, levels = soil_levels),
    crop          = factor(crop, levels = crop_levels),
    planting_date = as.Date(planting_date),
    irrigated     = as.logical(irrigated),
    stringsAsFactors = FALSE
  )
}

# Farm: a classed list that holds the location and its fields
make_farm <- function(farm_id, name, owner, location, fields) {
  stopifnot(is.data.frame(fields), nrow(fields) > 0)
  structure(
    list(farm_id = farm_id, name = name, owner = owner,
         location = location, fields = fields),
    class = "farm"
  )
}

print.farm <- function(x, ...) {
  cat(sprintf("Farm %s: %s (owner: %s)\n", x$farm_id, x$name, x$owner))
  cat(sprintf("Location: %.4f, %.4f at %d m\n",
              x$location$lat, x$location$lon, x$location$elevation_m))
  cat(sprintf("Fields: %d, total area %.1f ha\n", nrow(x$fields), sum(x$fields$area_ha)))
  invisible(x)
}

summary.farm <- function(object, ...) {
  f <- object$fields
  list(
    n_fields        = nrow(f),
    total_area_ha   = sum(f$area_ha),
    area_by_crop    = tapply(f$area_ha, f$crop, sum),
    irrigated_share = mean(f$irrigated)
  )
}

# Sensor readings: one row per field and time stamp
validate_readings <- function(readings) {
  ok <- readings$soil_moisture_pct >= 0 & readings$soil_moisture_pct <= 100 &
        readings$ph >= 3 & readings$ph <= 10
  readings$valid <- !is.na(ok) & ok          # missing values count as invalid
  readings
}

# ---------------------------- Sample data ----------------------------
fields <- make_fields(
  field_id      = c("F01", "F02", "F03", "F04"),
  area_ha       = c(2.5, 4.0, 1.8, 3.2),
  soil_type     = c("Loam", "Clay", "Sandy", "Loam"),
  crop          = c("Rice", "Wheat", "Maize", "Cotton"),
  planting_date = c("2026-06-15", "2026-11-10", "2026-07-01", "2026-05-20"),
  irrigated     = c(TRUE, TRUE, FALSE, TRUE)
)

farm <- make_farm("FM001", "Green Valley Farm", "S. Kumar",
                  make_location(13.0827, 80.2707, 7L), fields)

readings <- data.frame(
  field_id = rep(fields$field_id, each = 3),
  timestamp = as.POSIXct(
    rep(c("2026-12-20 06:00", "2026-12-21 06:00", "2026-12-22 06:00"), times = 4),
    tz = "Asia/Kolkata"),
  soil_moisture_pct = c(32, 30, 35,  41, 39, 44,  18, 140, 16,  36, NA, 33),
  temperature_c     = c(24, 25, 24,  23, 24, 23,  27, 28, 27,  25, 25, 24),
  ph                = c(6.5, 6.4, 6.5,  7.1, 7.0, 7.1,  5.9, 6.0, 5.9,  6.6, 6.6, 6.5)
)
readings <- validate_readings(readings)

moisture_grid <- tapply(
  readings$soil_moisture_pct[readings$valid],
  list(field = readings$field_id[readings$valid],
       date  = as.character(as.Date(readings$timestamp[readings$valid], tz = "Asia/Kolkata"))),
  mean
)

# ---------------------------- Show results ----------------------------
print(blueprint)
print(farm)
str(farm$fields)
print(summary(farm))
print(readings[!readings$valid, ])     # rows rejected by validation
print(moisture_grid)
