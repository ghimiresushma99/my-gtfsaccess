# gtfsaccess

**Simple tools for public-transport accessibility analysis using GTFS.**

*Do people have enough transit service near where they live?*
`gtfsaccess` answers that question by combining three things that usually live in different files and formats: a **GTFS feed**, a **study-area boundary**, and **gridded population data**.

Give it a GTFS feed and a population raster, and it will:

1. locate every transit stop,
2. draw a catchment area (Voronoi service area) around each stop,
3. count how many people live in each catchment,
4. count how many departures serve each stop,
5. combine these into an **accessibility index** that you can summarise, classify, map, and aggregate to districts.

The package ships with example data for **Münster, Germany** (a GTFS feed, the city boundary, a population raster and 45 statistical districts), so every example runs without downloading anything.

---

## Installation

```r
# install.packages("remotes")
remotes::install_github("ghimiresushma99/my-gtfsaccess", build_vignettes = TRUE)
```

Dependencies: `sf`, `terra`, `tidytransit`, `dplyr`, `rlang`, `classInt`.

---

## Workflow

```
GTFS ZIP file + study-area boundary
              |
              v
      read_gtfs_stops()          ->  gtfs_stops object
              |
              v
      create_service_areas()     ->  Voronoi catchment polygons
              |
              v
      calculate_accessibility()  ->  gtfs_accessibility object
              |
              v
      classify_accessibility()   ->  adds accessibility classes (optional)
              |
              v
      aggregate_accessibility()  ->  gtfs_district_accessibility object (optional)
```

## Quick start

```r
library(gtfsaccess)

gtfs_zip       <- system.file("extdata", "example_gtfs.zip",         package = "gtfsaccess")
boundary_file  <- system.file("extdata", "example_boundary.geojson", package = "gtfsaccess")
population     <- terra::rast(system.file("extdata", "example_population.tif", package = "gtfsaccess"))
districts_file <- system.file("extdata", "example_districts.geojson", package = "gtfsaccess")

# 1. Read stops (reprojected to EPSG:3035 for distances and areas in metres)
stops <- read_gtfs_stops(gtfs_zip)
summary(stops)
stop_statistics(stops, boundary_file)   # number of stops and stop density

# 2. Draw a Voronoi service area around each stop, clipped to the boundary
service_areas <- create_service_areas(stops, boundary_file, plot = TRUE)

# 3. Accessibility index per catchment
accessibility <- calculate_accessibility(service_areas, population, gtfs_zip)
summary(accessibility)
plot(accessibility)

# 4. Classify (Jenks by default; also "quantile" or "equal")
accessibility <- classify_accessibility(accessibility, n_classes = 5, method = "jenks")
plot(accessibility, classified = TRUE)

# 5. Aggregate to districts
district_accessibility <- aggregate_accessibility(accessibility, districts_file)
plot(district_accessibility)
```

---

## The accessibility index

For each stop catchment *i*:

```
accessibility_index_i = departures_i / population_in_catchment_i × 100
```

It reads as **scheduled departures per 100 residents within a stop's catchment**: a simple per-capita transit-supply indicator.

- **Low values**: few departures for the people nearby (many residents sharing the service, infrequent service, or both).
- **High values**: many departures for the people nearby (frequent service, a sparsely populated catchment, or both).
- Catchments with zero population get `NA`.

Because one index value can have more than one cause, the output keeps `departures` and `population_in_catchment` so you can check either factor directly.

---

## Classes and methods

| Class | Standard methods | Package functions |
|---|---|---|
| `gtfs_stops` | `print()`, `summary()`, `plot()` | `stop_statistics()`, `create_service_areas()` |
| `gtfs_accessibility` | `print()`, `summary()`, `plot()`, `plot(classified = TRUE)` | `accessibility_statistics()`, `classify_accessibility()`, `aggregate_accessibility()` |
| `gtfs_district_accessibility` | `print()`, `plot()`, `plot(classified = TRUE)` | – |

Maps use **quantile classes** by default because the index is usually strongly right-skewed (a few hub catchments with very high values). Darker colour always means higher accessibility. The vignette also shows a `log1p()` transform for a more balanced classification.

Lower-level helpers are exported too: `count_gtfs_stops()`, `count_gtfs_departures()`, `extract_population()`, `join_departures()`, `calculate_geojson_area()`, `calculate_stop_density()`.

---

## Documentation

The full walkthrough, with maps and an interpretation of the Münster results, is in the vignette:

```r
vignette("gtfsaccess")
```

---

## Limitations

The index is deliberately simple. It does **not** account for:

- *where* departures go (destination accessibility),
- time-of-day variation in service,
- realistic walking catchments (Voronoi cells have hard edges),
- very small catchment populations, which can produce disproportionately large values.

Possible extensions include destination-weighted accessibility, headway regularity, distance-decayed catchments, and a minimum catchment population.

---

## Author

**Sushma Ghimire**, MSc Geospatial Technologies (University of Münster · Universitat Jaume I · NOVA IMS)
[GitHub](https://github.com/ghimiresushma99) · [LinkedIn](https://www.linkedin.com/in/sushma-ghimire/)

The vignette documents how LLM tools were used during development.

## License

MIT. See [LICENSE.md](LICENSE.md).
