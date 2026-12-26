# DuckDB-backed autoparallelization skeleton
#
# This development script translates the three chopin partitioning strategies
# into a single DuckDB query. DuckDB schedules the query with its internal
# thread pool; no future or mirai workers are created here.
#
# Expected input:
# - vector data are already stored in DuckDB tables with GEOMETRY columns;
# - all geometries used together have the same projected CRS;
# - fun_dist is one of the R functions backed by an internal SQL template.
#
# This is intentionally not package API. In particular, it does not yet handle
# CRS transformation, arbitrary R callbacks, result de-duplication, or recovery
# from a failed work unit.

.duckdb_require <- function() {
  packages <- c("DBI", "duckdb")
  missing <- packages[
    !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(missing)) {
    stop(
      "Install required package(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

.duckdb_scalar_integer <- function(x, name, minimum = 1L) {
  if (
    length(x) != 1L || is.na(x) || !is.finite(x) ||
      x != as.integer(x) || x < minimum
  ) {
    stop(name, " must be one integer >= ", minimum, ".", call. = FALSE)
  }
  as.integer(x)
}

.duckdb_scalar_number <- function(x, name, minimum = 0) {
  if (length(x) != 1L || is.na(x) || !is.finite(x) || x < minimum) {
    stop(name, " must be one finite number >= ", minimum, ".", call. = FALSE)
  }
  as.numeric(x)
}

.duckdb_ident <- function(con, x) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop("SQL identifiers must be non-empty character scalars.", call. = FALSE)
  }
  as.character(DBI::dbQuoteIdentifier(con, x))
}

.duckdb_string <- function(con, x) {
  as.character(DBI::dbQuoteString(con, x))
}

.duckdb_fun_name <- function(fun_dist) {
  if (is.character(fun_dist) && length(fun_dist) == 1L && !is.na(fun_dist)) {
    return(sub("^.*::", "", fun_dist))
  }

  known <- list(
    mean = base::mean,
    table = base::table,
    nrow = base::nrow,
    median = stats::median,
    quantile = stats::quantile,
    sd = stats::sd
  )
  if (requireNamespace("sf", quietly = TRUE)) {
    known$st_intersects <- sf::st_intersects
    known$st_area <- sf::st_area
  }
  matched <- names(known)[vapply(known, identical, logical(1), fun_dist)]
  if (length(matched) == 1L) {
    return(matched)
  }

  stop(
    "fun_dist has no predefined DuckDB SQL template. ",
    "Use st_intersects, st_area, nrow, mean, median, quantile, sd, or table.",
    call. = FALSE
  )
}

.duckdb_vector_template <- function(
    con,
    fun_dist,
    x_geom,
    y_geom,
    id,
    x_id,
    radius) {
  fun_name <- .duckdb_fun_name(fun_dist)
  supported <- c("st_intersects", "st_area", "nrow")
  if (!fun_name %in% supported) {
    stop(
      "Vector strategies support fun_dist = st_intersects, st_area, or nrow.",
      call. = FALSE
    )
  }
  if (is.null(id)) {
    stop("id is required for vector fun_dist templates.", call. = FALSE)
  }

  x_geom <- .duckdb_ident(con, x_geom)
  y_geom <- .duckdb_ident(con, y_geom)
  id <- .duckdb_ident(con, id)
  radius <- .duckdb_scalar_number(radius, "radius")

  if (fun_name == "st_intersects") {
    if (is.null(x_id)) {
      stop("x_id is required for fun_dist = st_intersects.", call. = FALSE)
    }
    x_id <- .duckdb_ident(con, x_id)
    y_window <- if (radius == 0) {
      sprintf("y.%s", y_geom)
    } else {
      sprintf("ST_Buffer(y.%s, %.17g)", y_geom, radius)
    }
    return(sprintf(
      paste0(
        "SELECT DISTINCT y.%s AS y_id, x.%s AS x_id\n",
        "FROM y_scoped AS y\n",
        "JOIN x_scoped AS x USING (work_id)\n",
        "WHERE ST_Intersects(x.%s, %s)\n",
        "ORDER BY y_id, x_id"
      ),
      id,
      x_id,
      x_geom,
      y_window
    ))
  }

  if (fun_name == "st_area") {
    return(sprintf(
      paste0(
        "SELECT DISTINCT work_id, %s AS id, ST_Area(%s) AS area\n",
        "FROM y_scoped\n",
        "ORDER BY work_id, id"
      ),
      id,
      y_geom
    ))
  }

  sprintf(
    paste0(
      "SELECT work_id, count(DISTINCT %s) AS n\n",
      "FROM y_scoped\n",
      "GROUP BY work_id\n",
      "ORDER BY work_id"
    ),
    id
  )
}

.duckdb_raster_converter <- function(value_type) {
  converters <- c(
    int8 = "Int8",
    int16 = "Int16",
    int32 = "Int32",
    int64 = "Int64",
    uint8 = "UInt8",
    uint16 = "UInt16",
    uint32 = "UInt32",
    uint64 = "UInt64",
    float = "Float",
    double = "Double"
  )
  key <- tolower(value_type)
  if (length(key) != 1L || is.na(key) || !key %in% names(converters)) {
    stop(
      "value_type must be one of: ",
      paste(unname(converters), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  paste0("RT_Cube2Array", unname(converters[[key]]))
}

.duckdb_raster_template <- function(
    con,
    fun_dist,
    band,
    value_type,
    probs,
    vector_overlay) {
  fun_name <- .duckdb_fun_name(fun_dist)
  supported <- c("mean", "median", "quantile", "sd", "table")
  if (!fun_name %in% supported) {
    stop(
      paste0(
        "Multiraster strategy supports fun_dist = mean, median, ",
        "quantile, sd, or table."
      ),
      call. = FALSE
    )
  }

  if (isTRUE(vector_overlay)) {
    cells <- "SELECT base_raster, feature_id, value FROM raster_values"
    groups <- "base_raster, feature_id"
  } else {
    band <- .duckdb_ident(con, band)
    converter <- .duckdb_raster_converter(value_type)
    cells <- sprintf(
      paste0(
        "SELECT base_raster,\n",
        "  unnest((%s(%s, true)).values) AS value\n",
        "FROM raster_tiles"
      ),
      converter,
      band
    )
    groups <- "base_raster"
  }

  if (fun_name %in% c("mean", "median", "sd")) {
    aggregate <- switch(
      fun_name,
      mean = "avg(value)",
      median = "median(value)",
      sd = "stddev_samp(value)"
    )
    return(sprintf(
      paste0(
        "SELECT %s, %s AS %s\n",
        "FROM (%s) AS cells\n",
        "WHERE value IS NOT NULL\n",
        "GROUP BY %s\n",
        "ORDER BY %s"
      ),
      groups,
      aggregate,
      fun_name,
      cells,
      groups,
      groups
    ))
  }

  if (fun_name == "quantile") {
    if (
      !is.numeric(probs) || !length(probs) || anyNA(probs) ||
        any(!is.finite(probs)) || any(probs < 0 | probs > 1)
    ) {
      stop(
        "probs must contain finite numeric probabilities from 0 to 1.",
        call. = FALSE
      )
    }
    probs_sql <- paste(sprintf("%.17g", probs), collapse = ", ")
    return(sprintf(
      paste0(
        "SELECT %s,\n",
        "  unnest([%s]) AS probability,\n",
        "  unnest(quantiles) AS quantile\n",
        "FROM (\n",
        "  SELECT %s, quantile_cont(value, [%s]) AS quantiles\n",
        "  FROM (%s) AS cells\n",
        "  WHERE value IS NOT NULL\n",
        "  GROUP BY %s\n",
        ") AS summaries\n",
        "ORDER BY %s, probability"
      ),
      groups,
      probs_sql,
      groups,
      probs_sql,
      cells,
      groups,
      groups
    ))
  }

  sprintf(
    paste0(
      "SELECT %s, category, cell_count,\n",
      "  cell_count::DOUBLE /\n",
      "    sum(cell_count) OVER (PARTITION BY %s) AS proportion\n",
      "FROM (\n",
      "  SELECT %s, value AS category, count(*) AS cell_count\n",
      "  FROM (%s) AS cells\n",
      "  WHERE value IS NOT NULL\n",
      "  GROUP BY %s, value\n",
      ") AS counts\n",
      "ORDER BY %s, category"
    ),
    groups,
    groups,
    groups,
    cells,
    groups,
    groups
  )
}

.duckdb_run <- function(con, sql, execute) {
  if (!isTRUE(execute)) {
    return(sql)
  }
  DBI::dbGetQuery(con, sql)
}

# Configure one DuckDB connection. Installing extensions can require network
# access, so installation is opt-in; loading assumes they are already present.
duckdb_autoparallel_connect <- function(
    dbdir = ":memory:",
    threads = max(1L, parallel::detectCores(logical = FALSE), na.rm = TRUE),
    install_extensions = FALSE,
    load_raster = FALSE) {
  .duckdb_require()
  threads <- .duckdb_scalar_integer(threads, "threads")

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbdir)
  ok <- FALSE
  on.exit(if (!ok) DBI::dbDisconnect(con, shutdown = TRUE))

  if (isTRUE(install_extensions)) {
    DBI::dbExecute(con, "INSTALL spatial")
    if (isTRUE(load_raster)) {
      DBI::dbExecute(con, "INSTALL raster FROM community")
    }
  }
  DBI::dbExecute(con, "LOAD spatial")
  if (isTRUE(load_raster)) {
    DBI::dbExecute(con, "LOAD raster")
  }
  DBI::dbExecute(con, sprintf("SET threads = %d", threads))

  ok <- TRUE
  con
}

# Grid strategy ------------------------------------------------------------
#
# pad_y follows chopin::par_grid(): FALSE pads x and keeps y in the original
# grid; TRUE keeps x in the original grid and pads y.
duckdb_autoparallel_grid <- function(
    con,
    fun_dist,
    x_table,
    y_table,
    id,
    x_id = NULL,
    x_geom = "geom",
    y_geom = "geom",
    extent_table = y_table,
    extent_geom = y_geom,
    nx = 4L,
    ny = 2L,
    padding = 0,
    pad_y = FALSE,
    radius = 0,
    execute = TRUE) {
  nx <- .duckdb_scalar_integer(nx, "nx")
  ny <- .duckdb_scalar_integer(ny, "ny")
  padding <- .duckdb_scalar_number(padding, "padding")
  fun_sql <- .duckdb_vector_template(
    con,
    fun_dist,
    x_geom,
    y_geom,
    id,
    x_id,
    radius
  )
  x_table <- .duckdb_ident(con, x_table)
  y_table <- .duckdb_ident(con, y_table)
  x_geom <- .duckdb_ident(con, x_geom)
  y_geom <- .duckdb_ident(con, y_geom)
  extent_table <- .duckdb_ident(con, extent_table)
  extent_geom <- .duckdb_ident(con, extent_geom)

  x_window <- if (isTRUE(pad_y)) "original_geom" else "padded_geom"
  y_window <- if (isTRUE(pad_y)) "padded_geom" else "original_geom"

  sql <- sprintf(
    paste0(
      "WITH bounds AS (\n",
      "  SELECT\n",
      "    ST_XMin(extent) AS xmin, ST_YMin(extent) AS ymin,\n",
      "    ST_XMax(extent) AS xmax, ST_YMax(extent) AS ymax\n",
      "  FROM (\n",
      "    SELECT ST_Extent_Agg(%s) AS extent\n",
      "    FROM %s\n",
      "    WHERE %s IS NOT NULL\n",
      "  )\n",
      "),\n",
      "grid_index AS (\n",
      "  SELECT ix, iy, xmin, ymin, xmax, ymax,\n",
      "    (xmax - xmin) / %d AS dx,\n",
      "    (ymax - ymin) / %d AS dy\n",
      "  FROM bounds, range(0, %d) AS gx(ix), range(0, %d) AS gy(iy)\n",
      "),\n",
      "grid_original AS (\n",
      "  SELECT\n",
      "    1 + ix + iy * %d AS work_id,\n",
      "    ST_MakeEnvelope(\n",
      "      xmin + ix * dx, ymin + iy * dy,\n",
      "      xmin + (ix + 1) * dx, ymin + (iy + 1) * dy\n",
      "    ) AS original_geom\n",
      "  FROM grid_index\n",
      "),\n",
      "work_units AS (\n",
      "  SELECT work_id, original_geom,\n",
      "    ST_Buffer(original_geom, %.17g) AS padded_geom\n",
      "  FROM grid_original\n",
      "),\n",
      "x_scoped AS (\n",
      "  SELECT w.work_id, x.*\n",
      "  FROM work_units AS w\n",
      "  JOIN %s AS x ON ST_Intersects(x.%s, w.%s)\n",
      "),\n",
      "y_scoped AS (\n",
      "  SELECT w.work_id, y.*\n",
      "  FROM work_units AS w\n",
      "  JOIN %s AS y ON ST_Intersects(y.%s, w.%s)\n",
      ")\n",
      "%s"
    ),
    extent_geom,
    extent_table,
    extent_geom,
    nx,
    ny,
    nx,
    ny,
    nx,
    padding,
    x_table,
    x_geom,
    x_window,
    y_table,
    y_geom,
    y_window,
    fun_sql
  )

  .duckdb_run(con, sql, execute)
}

# Hierarchy strategy -------------------------------------------------------
#
# work_id is the complete region ID unless length_left is supplied, in which
# case it is the prefix. The unpadded side can be matched by an ID prefix; the
# padded side is always matched spatially, mirroring chopin::par_hierarchy().
duckdb_autoparallel_hierarchy <- function(
    con,
    fun_dist,
    regions_table,
    regions_id,
    regions_geom = "geom",
    x_table,
    y_table,
    id,
    x_geom = "geom",
    y_geom = "geom",
    x_id = NULL,
    y_id = NULL,
    length_left = NULL,
    padding = 0,
    pad_y = FALSE,
    radius = 0,
    execute = TRUE) {
  padding <- .duckdb_scalar_number(padding, "padding")
  if (!is.null(length_left)) {
    length_left <- .duckdb_scalar_integer(length_left, "length_left")
  }
  fun_sql <- .duckdb_vector_template(
    con,
    fun_dist,
    x_geom,
    y_geom,
    id,
    x_id,
    radius
  )
  regions_table <- .duckdb_ident(con, regions_table)
  regions_id <- .duckdb_ident(con, regions_id)
  regions_geom <- .duckdb_ident(con, regions_geom)
  x_table <- .duckdb_ident(con, x_table)
  y_table <- .duckdb_ident(con, y_table)
  x_geom <- .duckdb_ident(con, x_geom)
  y_geom <- .duckdb_ident(con, y_geom)
  if (!is.null(x_id)) x_id <- .duckdb_ident(con, x_id)
  if (!is.null(y_id)) y_id <- .duckdb_ident(con, y_id)

  region_key <- if (is.null(length_left)) {
    sprintf("CAST(%s AS VARCHAR)", regions_id)
  } else {
    sprintf("left(CAST(%s AS VARCHAR), %d)", regions_id, length_left)
  }

  x_original <- if (is.null(x_id)) {
    sprintf("ST_Intersects(x.%s, w.original_geom)", x_geom)
  } else {
    sprintf("starts_with(CAST(x.%s AS VARCHAR), w.work_id)", x_id)
  }
  y_original <- if (is.null(y_id)) {
    sprintf("ST_Intersects(y.%s, w.original_geom)", y_geom)
  } else {
    sprintf("starts_with(CAST(y.%s AS VARCHAR), w.work_id)", y_id)
  }

  if (isTRUE(pad_y)) {
    x_join <- x_original
    y_join <- sprintf("ST_Intersects(y.%s, w.padded_geom)", y_geom)
  } else {
    x_join <- sprintf("ST_Intersects(x.%s, w.padded_geom)", x_geom)
    y_join <- y_original
  }

  sql <- sprintf(
    paste0(
      "WITH region_rows AS (\n",
      "  SELECT %s AS work_id, %s AS geom\n",
      "  FROM %s\n",
      "  WHERE %s IS NOT NULL AND %s IS NOT NULL\n",
      "),\n",
      "region_original AS (\n",
      "  SELECT work_id, ST_Union_Agg(geom) AS original_geom\n",
      "  FROM region_rows\n",
      "  GROUP BY work_id\n",
      "),\n",
      "work_units AS (\n",
      "  SELECT work_id, original_geom,\n",
      "    ST_Buffer(original_geom, %.17g) AS padded_geom\n",
      "  FROM region_original\n",
      "),\n",
      "x_scoped AS (\n",
      "  SELECT w.work_id, x.*\n",
      "  FROM work_units AS w\n",
      "  JOIN %s AS x ON %s\n",
      "),\n",
      "y_scoped AS (\n",
      "  SELECT w.work_id, y.*\n",
      "  FROM work_units AS w\n",
      "  JOIN %s AS y ON %s\n",
      ")\n",
      "%s"
    ),
    region_key,
    regions_geom,
    regions_table,
    regions_id,
    regions_geom,
    padding,
    x_table,
    x_join,
    y_table,
    y_join,
    fun_sql
  )

  .duckdb_run(con, sql, execute)
}

# Multiple-raster strategy -------------------------------------------------
#
# Requires `INSTALL raster FROM community; LOAD raster;`. UNION ALL keeps each
# source path in the result and gives DuckDB one plan over all files. Supplying
# y_table switches to RT_ReadCells() and groups summaries by vector feature.
duckdb_autoparallel_multirasters <- function(
    con,
    fun_dist,
    filenames,
    y_table = NULL,
    id = NULL,
    y_geom = "geom",
    radius = 0,
    band = "databand_1",
    cell_band = NULL,
    value_type = "Float",
    probs = c(0.25, 0.5, 0.75),
    nodata = NULL,
    execute = TRUE) {
  if (!is.character(filenames) || !length(filenames) || anyNA(filenames)) {
    stop(
      "filenames must be a non-empty character vector without NA.",
      call. = FALSE
    )
  }
  vector_overlay <- !is.null(y_table)
  if (vector_overlay && is.null(id)) {
    stop("id is required when y_table is supplied.", call. = FALSE)
  }
  radius <- .duckdb_scalar_number(radius, "radius")
  if (!is.null(nodata)) {
    nodata <- .duckdb_scalar_number(nodata, "nodata", minimum = -Inf)
  }
  paths <- vapply(
    filenames,
    function(path) .duckdb_string(con, path),
    character(1)
  )

  if (vector_overlay) {
    if (is.null(cell_band)) {
      cell_band <- sub("^databand_", "band_", band)
    }
    y_table <- .duckdb_ident(con, y_table)
    id <- .duckdb_ident(con, id)
    y_geom <- .duckdb_ident(con, y_geom)
    cell_band <- .duckdb_ident(con, cell_band)
    y_window <- if (radius == 0) {
      sprintf("y.%s", y_geom)
    } else {
      sprintf("ST_Buffer(y.%s, %.17g)", y_geom, radius)
    }
    value_filter <- sprintf(
      "r.%s IS NOT NULL AND isfinite(CAST(r.%s AS DOUBLE))",
      cell_band,
      cell_band
    )
    if (!is.null(nodata)) {
      value_filter <- sprintf(
        "%s AND r.%s <> %.17g",
        value_filter,
        cell_band,
        nodata
      )
    }
    raster_scans <- paste0(
      "SELECT ", paths,
      " AS base_raster, r.* FROM RT_ReadCells(", paths, ") AS r",
      collapse = "\n  UNION ALL\n  "
    )
    fun_sql <- .duckdb_raster_template(
      con,
      fun_dist,
      band,
      value_type,
      probs,
      vector_overlay = TRUE
    )
    sql <- sprintf(
      paste0(
        "WITH raster_cells AS (\n",
        "  %s\n",
        "),\n",
        "raster_values AS (\n",
        "  SELECT r.base_raster, y.%s AS feature_id, r.%s AS value\n",
        "  FROM raster_cells AS r\n",
        "  JOIN %s AS y ON ST_Intersects(r.geometry, %s)\n",
        "  WHERE %s\n",
        ")\n",
        "%s"
      ),
      raster_scans,
      id,
      cell_band,
      y_table,
      y_window,
      value_filter,
      fun_sql
    )
  } else {
    raster_scans <- paste0(
      "SELECT ", paths,
      " AS base_raster, r.* FROM RT_Read(", paths, ") AS r",
      collapse = "\n  UNION ALL\n  "
    )
    fun_sql <- .duckdb_raster_template(
      con,
      fun_dist,
      band,
      value_type,
      probs,
      vector_overlay = FALSE
    )
    sql <- sprintf(
      paste0(
        "WITH raster_tiles AS (\n",
        "  %s\n",
        ")\n",
        "%s"
      ),
      raster_scans,
      fun_sql
    )
  }

  .duckdb_run(con, sql, execute)
}

# Common dispatcher -------------------------------------------------------
duckdb_autoparallel <- function(
    con,
    strategy = c("grid", "hierarchy", "multirasters"),
    fun_dist,
    ...) {
  strategy <- match.arg(strategy)
  implementation <- switch(
    strategy,
    grid = duckdb_autoparallel_grid,
    hierarchy = duckdb_autoparallel_hierarchy,
    multirasters = duckdb_autoparallel_multirasters
  )
  implementation(con = con, fun_dist = fun_dist, ...)
}

# Example SQL -------------------------------------------------------------
# These calls use execute = FALSE so this file can be sourced without data.
if (FALSE) {
  con <- duckdb_autoparallel_connect(threads = 4L, load_raster = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  grid_sql <- duckdb_autoparallel(
    con,
    strategy = "grid",
    x_table = "buildings",
    y_table = "points",
    id = "point_id",
    x_id = "building_id",
    nx = 4L,
    ny = 2L,
    padding = 1000,
    fun_dist = sf::st_intersects,
    execute = FALSE
  )

  hierarchy_sql <- duckdb_autoparallel(
    con,
    strategy = "hierarchy",
    regions_table = "counties",
    regions_id = "geoid",
    x_table = "buildings",
    y_table = "points",
    id = "point_id",
    y_id = "county_geoid",
    padding = 1000,
    fun_dist = nrow,
    execute = FALSE
  )

  raster_sql <- duckdb_autoparallel(
    con,
    strategy = "multirasters",
    filenames = c("tile_01.tif", "tile_02.tif"),
    fun_dist = mean,
    execute = FALSE
  )
}
