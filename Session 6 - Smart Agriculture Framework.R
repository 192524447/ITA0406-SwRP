# ITA0406 - SESSION 6 - TASKS 7 AND 8
# Object-oriented farm/crop model and reusable R function library
# Requirements: standard R installation; methods is part of the standard R distribution.
# All records in this demonstration are illustrative teaching data.

suppressPackageStartupMessages(library(methods))

# -----------------------------------------------------------------------------
# MODULE 1: FORMAL S4 CLASSES AND CONSTRUCTORS (TASK 7)
# -----------------------------------------------------------------------------

if (!methods::isClass("Farm")) methods::setClass(
  "Farm",
  slots = c(farm_id = "character", farm_name = "character",
            region = "character", total_area_ha = "numeric"),
  validity = function(object) {
    if (length(object@farm_id) != 1L || is.na(object@farm_id) || !nzchar(object@farm_id))
      return("farm_id must be one non-empty character value.")
    if (length(object@farm_name) != 1L || is.na(object@farm_name) || !nzchar(object@farm_name))
      return("farm_name must be one non-empty character value.")
    if (length(object@region) != 1L || is.na(object@region) || !nzchar(object@region))
      return("region must be one non-empty character value.")
    if (length(object@total_area_ha) != 1L || !is.finite(object@total_area_ha) || object@total_area_ha <= 0)
      return("total_area_ha must be a positive finite number.")
    TRUE
  }
)

if (!methods::isClass("Field")) methods::setClass(
  "Field",
  slots = c(field_id = "character", farm_id = "character",
            field_area_ha = "numeric", soil_type = "character"),
  validity = function(object) {
    if (length(object@field_id) != 1L || is.na(object@field_id) || !nzchar(object@field_id))
      return("field_id must be one non-empty character value.")
    if (length(object@farm_id) != 1L || is.na(object@farm_id) || !nzchar(object@farm_id))
      return("farm_id must be one non-empty character value.")
    if (length(object@field_area_ha) != 1L || !is.finite(object@field_area_ha) || object@field_area_ha <= 0)
      return("field_area_ha must be a positive finite number.")
    if (length(object@soil_type) != 1L || is.na(object@soil_type) || !nzchar(object@soil_type))
      return("soil_type must be one non-empty character value.")
    TRUE
  }
)

if (!methods::isClass("Crop")) methods::setClass(
  "Crop",
  slots = c(crop_id = "character", crop_name = "character",
            category = "character", default_season = "character"),
  validity = function(object) {
    if (length(object@crop_id) != 1L || is.na(object@crop_id) || !nzchar(object@crop_id))
      return("crop_id must be one non-empty character value.")
    if (length(object@crop_name) != 1L || is.na(object@crop_name) || !nzchar(object@crop_name))
      return("crop_name must be one non-empty character value.")
    if (length(object@category) != 1L || is.na(object@category) || !nzchar(object@category))
      return("category must be one non-empty character value.")
    if (length(object@default_season) != 1L || is.na(object@default_season) || !nzchar(object@default_season))
      return("default_season must be one non-empty character value.")
    TRUE
  }
)

if (!methods::isClass("CropPlan")) methods::setClass(
  "CropPlan",
  slots = c(plan_id = "character", field_id = "character", crop_id = "character",
            planned_area_ha = "numeric", season = "character", status = "character"),
  validity = function(object) {
    ids <- c(object@plan_id, object@field_id, object@crop_id, object@season, object@status)
    if (anyNA(ids) || any(!nzchar(ids))) return("Crop-plan identifiers and labels must be non-empty.")
    if (length(object@planned_area_ha) != 1L || !is.finite(object@planned_area_ha) || object@planned_area_ha <= 0)
      return("planned_area_ha must be a positive finite number.")
    TRUE
  }
)

# Constructors provide a stable interface and trigger S4 validity checks.
new_farm <- function(farm_id, farm_name, region, total_area_ha) {
  methods::new("Farm", farm_id = as.character(farm_id), farm_name = as.character(farm_name),
               region = as.character(region), total_area_ha = as.numeric(total_area_ha))
}

new_field <- function(field_id, farm_id, field_area_ha, soil_type) {
  methods::new("Field", field_id = as.character(field_id), farm_id = as.character(farm_id),
               field_area_ha = as.numeric(field_area_ha), soil_type = as.character(soil_type))
}

new_crop <- function(crop_id, crop_name, category, default_season) {
  methods::new("Crop", crop_id = as.character(crop_id), crop_name = as.character(crop_name),
               category = as.character(category), default_season = as.character(default_season))
}

new_crop_plan <- function(plan_id, field_id, crop_id, planned_area_ha, season, status = "Planned") {
  methods::new("CropPlan", plan_id = as.character(plan_id), field_id = as.character(field_id),
               crop_id = as.character(crop_id), planned_area_ha = as.numeric(planned_area_ha),
               season = as.character(season), status = as.character(status))
}

# Class-specific display methods make objects easier to inspect in the console.
methods::setMethod("show", "Farm", function(object) {
  cat(sprintf("Farm %s | %s | %s | %.2f ha\n", object@farm_id,
              object@farm_name, object@region, object@total_area_ha))
})

methods::setMethod("show", "Crop", function(object) {
  cat(sprintf("Crop %s | %s | %s | season: %s\n", object@crop_id,
              object@crop_name, object@category, object@default_season))
})

# -----------------------------------------------------------------------------
# MODULE 2: VALIDATION AND RELATIONSHIP CHECKS (TASK 8)
# -----------------------------------------------------------------------------

require_columns <- function(x, required, object_name) {
  missing <- setdiff(required, names(x))
  if (length(missing)) stop(sprintf("%s is missing columns: %s", object_name,
                                    paste(missing, collapse = ", ")), call. = FALSE)
  invisible(TRUE)
}

validate_agriculture_data <- function(farms, fields, crops, crop_plans) {
  require_columns(farms, c("farm_id", "farm_name", "region", "total_area_ha"), "farms")
  require_columns(fields, c("field_id", "farm_id", "field_area_ha", "soil_type"), "fields")
  require_columns(crops, c("crop_id", "crop_name", "category", "default_season"), "crops")
  require_columns(crop_plans, c("plan_id", "field_id", "crop_id", "planned_area_ha", "season", "status"), "crop_plans")

  key_checks <- list(farms$farm_id, fields$field_id, crops$crop_id, crop_plans$plan_id)
  key_names <- c("farm_id", "field_id", "crop_id", "plan_id")
  for (i in seq_along(key_checks)) {
    key <- key_checks[[i]]
    if (anyNA(key) || any(!nzchar(as.character(key))) || anyDuplicated(key))
      stop(sprintf("%s must be present, non-empty and unique.", key_names[i]), call. = FALSE)
  }

  if (!is.numeric(farms$total_area_ha) || any(!is.finite(farms$total_area_ha)) || any(farms$total_area_ha <= 0))
    stop("Farm areas must be positive finite numeric values.", call. = FALSE)
  if (!is.numeric(fields$field_area_ha) || any(!is.finite(fields$field_area_ha)) || any(fields$field_area_ha <= 0))
    stop("Field areas must be positive finite numeric values.", call. = FALSE)
  if (!is.numeric(crop_plans$planned_area_ha) || any(!is.finite(crop_plans$planned_area_ha)) || any(crop_plans$planned_area_ha <= 0))
    stop("Planned crop areas must be positive finite numeric values.", call. = FALSE)

  if (anyNA(fields$farm_id) || any(!fields$farm_id %in% farms$farm_id))
    stop("Every field must reference an existing farm.", call. = FALSE)
  if (anyNA(crop_plans$field_id) || any(!crop_plans$field_id %in% fields$field_id))
    stop("Every crop plan must reference an existing field.", call. = FALSE)
  if (anyNA(crop_plans$crop_id) || any(!crop_plans$crop_id %in% crops$crop_id))
    stop("Every crop plan must reference an existing crop.", call. = FALSE)

  field_area_by_farm <- tapply(fields$field_area_ha, fields$farm_id, sum)
  farm_area <- farms$total_area_ha[match(names(field_area_by_farm), farms$farm_id)]
  if (any(field_area_by_farm > farm_area + 1e-9))
    stop("Registered field area exceeds the corresponding farm area.", call. = FALSE)

  planned_by_field <- tapply(crop_plans$planned_area_ha, crop_plans$field_id, sum)
  registered_field_area <- fields$field_area_ha[match(names(planned_by_field), fields$field_id)]
  if (any(planned_by_field > registered_field_area + 1e-9))
    stop("Total planned crop area exceeds the field area.", call. = FALSE)

  invisible(TRUE)
}

# -----------------------------------------------------------------------------
# MODULE 3: OBSERVATION ARRAY AND SUMMARIES (REUSE FROM EARLIER TASKS)
# -----------------------------------------------------------------------------

make_observation_array <- function(values, field_ids, metrics, visits) {
  dimensions <- c(length(field_ids), length(metrics), length(visits))
  expected <- prod(dimensions)
  if (length(values) != expected)
    stop(sprintf("Expected %d values for dimensions %s; received %d.",
                 expected, paste(dimensions, collapse = " x "), length(values)), call. = FALSE)
  if (anyDuplicated(field_ids) || anyDuplicated(metrics) || anyDuplicated(visits))
    stop("Field, metric and visit labels must be unique.", call. = FALSE)
  if (anyNA(values) || !is.numeric(values) || any(!is.finite(values)))
    stop("Observation values must be finite numeric values in this example.", call. = FALSE)
  array(values, dim = dimensions,
        dimnames = list(FieldID = field_ids, Metric = metrics, Visit = visits))
}

summarise_observations <- function(observation_array) {
  if (length(dim(observation_array)) != 3L)
    stop("Expected a three-dimensional observation array.", call. = FALSE)
  list(
    mean_by_field_metric = apply(observation_array, c(1, 2), mean, na.rm = TRUE),
    mean_by_metric = apply(observation_array, 2, mean, na.rm = TRUE),
    mean_by_field = apply(observation_array, 1, mean, na.rm = TRUE)
  )
}

# -----------------------------------------------------------------------------
# MODULE 4: FARM-BY-CROP MATRIX AND INTEGRATED RECORDS
# -----------------------------------------------------------------------------

build_farm_crop_matrix <- function(farms, fields, crops, crop_plans) {
  validate_agriculture_data(farms, fields, crops, crop_plans)
  result <- matrix(0, nrow = nrow(farms), ncol = nrow(crops),
                   dimnames = list(FarmID = farms$farm_id, Crop = crops$crop_name))
  for (i in seq_len(nrow(crop_plans))) {
    field_row <- match(crop_plans$field_id[i], fields$field_id)
    farm_row <- match(fields$farm_id[field_row], farms$farm_id)
    crop_row <- match(crop_plans$crop_id[i], crops$crop_id)
    result[farm_row, crop_row] <- result[farm_row, crop_row] + crop_plans$planned_area_ha[i]
  }
  result
}

build_integrated_records <- function(farms, fields, crops, crop_plans) {
  validate_agriculture_data(farms, fields, crops, crop_plans)
  records <- merge(crop_plans, fields, by = "field_id", all.x = TRUE, sort = FALSE)
  records <- merge(records, farms, by = "farm_id", all.x = TRUE, sort = FALSE)
  records <- merge(records, crops, by = "crop_id", all.x = TRUE, sort = FALSE)
  records <- records[order(records$plan_id), , drop = FALSE]
  rownames(records) <- NULL
  records
}

create_s4_objects <- function(farms, fields, crops, crop_plans) {
  list(
    farms = lapply(seq_len(nrow(farms)), function(i)
      new_farm(farms$farm_id[i], farms$farm_name[i], farms$region[i], farms$total_area_ha[i])),
    fields = lapply(seq_len(nrow(fields)), function(i)
      new_field(fields$field_id[i], fields$farm_id[i], fields$field_area_ha[i], fields$soil_type[i])),
    crops = lapply(seq_len(nrow(crops)), function(i)
      new_crop(crops$crop_id[i], crops$crop_name[i], crops$category[i], crops$default_season[i])),
    crop_plans = lapply(seq_len(nrow(crop_plans)), function(i)
      new_crop_plan(crop_plans$plan_id[i], crop_plans$field_id[i], crop_plans$crop_id[i],
                    crop_plans$planned_area_ha[i], crop_plans$season[i], crop_plans$status[i]))
  )
}

export_integrated_records <- function(records, file = "integrated_farm_crop_records.csv") {
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  utils::write.csv(records, file = file, row.names = FALSE, na = "")
  normalizePath(file, mustWork = FALSE)
}

# -----------------------------------------------------------------------------
# MODULE 5: ILLUSTRATIVE DATA, EXECUTION AND TESTS
# -----------------------------------------------------------------------------

farms <- data.frame(
  farm_id = c("F001", "F002"),
  farm_name = c("Riverbend Demonstration Farm", "Green Acres Farm"),
  region = c("Delta", "Upland"),
  total_area_ha = c(4.0, 3.5),
  stringsAsFactors = FALSE
)

fields <- data.frame(
  field_id = c("FLD001", "FLD002", "FLD003", "FLD004"),
  farm_id = c("F001", "F001", "F002", "F002"),
  field_area_ha = c(1.2, 1.0, 1.5, 0.8),
  soil_type = c("ClayLoam", "SandyLoam", "RedSoil", "Loam"),
  stringsAsFactors = FALSE
)

crops <- data.frame(
  crop_id = c("CR001", "CR002", "CR003"),
  crop_name = c("Rice", "Maize", "Groundnut"),
  category = c("Cereal", "Cereal", "Oilseed"),
  default_season = c("Kharif", "Kharif", "Rabi"),
  stringsAsFactors = FALSE
)

crop_plans <- data.frame(
  plan_id = c("PL001", "PL002", "PL003", "PL004"),
  field_id = c("FLD001", "FLD002", "FLD003", "FLD004"),
  crop_id = c("CR001", "CR002", "CR003", "CR002"),
  planned_area_ha = c(1.2, 1.0, 1.5, 0.8),
  season = c("Kharif", "Kharif", "Rabi", "Kharif"),
  status = rep("Planned", 4),
  stringsAsFactors = FALSE
)

# Categorical variables are stored as factors for consistent reporting.
farms$region <- factor(farms$region, levels = c("Delta", "Upland"))
fields$soil_type <- factor(fields$soil_type,
                           levels = c("ClayLoam", "SandyLoam", "RedSoil", "Loam"))
crops$category <- factor(crops$category, levels = c("Cereal", "Oilseed"))
crop_plans$season <- factor(crop_plans$season, levels = c("Kharif", "Rabi"))
crop_plans$status <- factor(crop_plans$status, levels = c("Planned", "Active", "Completed"))

# Observation array: Field x Metric x Visit (4 x 3 x 2 = 24 values).
field_ids <- fields$field_id
metrics <- c("SoilMoisturePct", "SoilPH", "AirTempC")
visits <- c("Visit1", "Visit2")
observation_values <- c(
  24, 19, 31, 22, 6.4, 6.8, 5.9, 6.6, 28.5, 27.5, 30.2, 29.1,
  26, 21, 29, 24, 6.5, 6.7, 6.0, 6.5, 29.0, 28.0, 29.7, 28.8
)
observation_array <- make_observation_array(observation_values, field_ids, metrics, visits)

# Build the S4 domain objects and reusable outputs.
model_objects <- create_s4_objects(farms, fields, crops, crop_plans)
validate_agriculture_data(farms, fields, crops, crop_plans)
farm_crop_matrix <- build_farm_crop_matrix(farms, fields, crops, crop_plans)
integrated_records <- build_integrated_records(farms, fields, crops, crop_plans)
observation_summary <- summarise_observations(observation_array)

cat("FARM OBJECT:\n")
show(model_objects$farms[[1]])
cat("CROP OBJECT:\n")
show(model_objects$crops[[1]])
cat("FARM-BY-CROP AREA MATRIX (hectares):\n")
print(farm_crop_matrix)
cat("INTEGRATED RECORDS:\n")
print(integrated_records)
cat("MEAN OBSERVATIONS BY METRIC:\n")
print(observation_summary$mean_by_metric)

# Acceptance tests: stop immediately if any required property is not met.
stopifnot(methods::is(model_objects$farms[[1]], "Farm"))
stopifnot(methods::is(model_objects$crops[[1]], "Crop"))
stopifnot(identical(dim(observation_array), c(4L, 3L, 2L)))
stopifnot(nrow(integrated_records) == nrow(crop_plans))
stopifnot(abs(sum(farm_crop_matrix) - sum(crop_plans$planned_area_ha)) < 1e-9)
stopifnot(abs(farm_crop_matrix["F001", "Rice"] - 1.2) < 1e-9)
stopifnot(abs(farm_crop_matrix["F002", "Groundnut"] - 1.5) < 1e-9)
stopifnot(all(integrated_records$farm_id %in% farms$farm_id))
stopifnot(all(integrated_records$crop_id %in% crops$crop_id))
cat("\nAll Session 6 acceptance tests passed.\n")

# Optional export (uncomment after choosing a working directory):
# export_integrated_records(integrated_records, "integrated_farm_crop_records.csv")
