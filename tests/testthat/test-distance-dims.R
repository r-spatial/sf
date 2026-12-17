test_that("Euclidean point distances with omitted y use the XY coordinates", {
	p = st_sfc(st_point(c(0, 0, 0)), st_point(c(3, 4, 12)), crs = 3857)
	m = st_sfc(st_point(c(0, 0, 0), dim = "XYM"),
		st_point(c(3, 4, 12), dim = "XYM"), crs = 3857)
	pm = st_sfc(st_point(c(0, 0, 0, 0)), st_point(c(3, 4, 12, 20)), crs = 3857)
	for (x in list(p, m, pm)) {
		d = st_distance(x)
		xy = st_zm(x)
		expect_identical(dim(d), c(2L, 2L))
		expect_equal(as.numeric(d), c(0, 5, 5, 0))
		expect_equal(as.numeric(d), as.numeric(st_distance(xy, xy)))
	}
	# GEOS accepts XYZ with y supplied. The elementwise point path accepts M.
	expect_equal(as.numeric(st_distance(p, p)), c(0, 5, 5, 0))
	expect_equal(as.numeric(st_distance(m[1], m[2], by_element = TRUE)), 5)
})

test_that("omitted-y distances keep projected units and empty-point semantics", {
	p = st_sfc(st_point(c(0, 0, 0)), st_point(rep(NA_real_, 3)),
		st_point(c(3, 4, 12)), crs = 2264) # US survey feet
	d = st_distance(p)
	xy = st_zm(p)
	expect_s3_class(d, "units")
	expect_equal(units(d), units(st_distance(xy, xy)))
	expect_equal(as.numeric(d), c(0, NA, 5, NA, NA, NA, 5, NA, 0))
	expect_equal(as.numeric(st_distance(p[1])), 0)
	expect_identical(as.numeric(st_distance(p[2])), NA_real_)
	expect_identical(dim(st_distance(p[integer()])), c(0L, 0L))
})

test_that("geographic point distances retain their great-circle route", {
	p = st_sfc(st_point(c(0, 0)), st_point(c(0, 1)), crs = 4326)
	d = st_distance(p)
	expect_equal(d, st_distance(p, p))
	expect_equal(units::deparse_unit(d), "m")
	expect_true(as.numeric(d[1, 2]) > 100000 && as.numeric(d[1, 2]) < 120000)
})
