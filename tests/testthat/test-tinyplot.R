skip_if_not_installed("tinyplot", "0.8.1.1")

test_that("features are unpacked with the right extent and holes", {
	p1 = st_polygon(list(rbind(c(0,0), c(4,0), c(4,4), c(0,0))))
	p2 = st_polygon(list(rbind(c(5,5), c(9,5), c(9,9), c(5,5)), rbind(c(7,6), c(8,6), c(8,7), c(7,6))))
	x = st_sfc(st_multipolygon(list(p1, p2)), st_multipolygon(), p2, p1)
	g = geom_paths(x)
	expect_equal(g$kind, "rect") # mix of POLYGON and MULTIPOLYGON
	expect_equal(g$id, c(1, 1, 1, 3, 3, 4))
	expect_equal(g$has_hole, c(TRUE, FALSE, TRUE, FALSE))
	expect_equal(g$bbox, rbind(c(0, 0, 9, 9), NA, c(5, 5, 9, 9), c(0, 0, 4, 4)))
})

test_that("layers use the CRS of the map below, but not of other plots", {
	pdf(NULL)
	on.exit(dev.off())
	nc = st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
	tinyplot::tinyplot(nc, fill = ~AREA, crs = 32119)
	expect_equal(base_map_crs(), st_crs(32119))
	tinyplot::tinyplot(st_centroid(st_geometry(nc)), add = TRUE)
	expect_equal(base_map_crs(), st_crs(32119))
	plot(1)
	expect_null(base_map_crs())
})

test_that("bounding boxes, centroids and themes work", {
	pdf(NULL)
	on.exit(dev.off())
	extent = function(...) {
		tinyplot::tinyplot(..., asp = 1)
		par("usr")
	}
	nc = st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
	expect_equal(extent(st_bbox(nc)), extent(nc))
	expect_equal(extent(nc, type = "p"), extent(st_centroid(st_geometry(nc))))
	for (theme in c("map", "map2", "sf", "sf2"))
		expect_silent(tinyplot::tinyplot(nc, fill = ~AREA, theme = theme))
})
