library(sf)

empty <- st_sfc()
stopifnot(nrow(st_sf(geom1 = empty, geom2 = empty)) == 0L)

point <- st_sfc(st_point(1:2))
collection <- st_sf(geom1 = point, geom2 = point, sf_column_name = "geom2")
stopifnot(nrow(collection) == 1L, identical(st_geometry(collection), collection$geom2),
          identical(attr(collection, "sf_column"), "geom2"),
          identical(collection$geom1, point))

named_rows <- st_sf(geom1 = point, geom2 = point, row.names = "a")
stopifnot(identical(row.names(named_rows), "a"))
with_attributes <- st_sf(id = "feature", geom1 = point, geom2 = point)
stopifnot(identical(with_attributes$id, "feature"))
