suppressMessages(require(dplyr, quietly = TRUE))
nc <- st_read(system.file("shape/nc.shp", package="sf"), quiet = TRUE)

test_that("select works", {
  skip_if_not_installed("dplyr")
  expect_s3_class(nc |> select("AREA", attr(nc, "sf_column")), "sf")
  expect_s3_class(nc |> select(AREA), "sf")
})

test_that("filter to sfc works", {
  skip_if_not_installed("dplyr")
  tbl = tibble(a = c("A", "B", "C"),
              geometry = st_sfc(st_point(c(1, 1)),
                                st_point(),
                                st_linestring()))
  d = st_sf(tbl)
  expect_identical(d |> filter(!st_is_empty(geometry)) |> st_cast(),
                   d[1, ])
  expect_identical(d |> filter(st_is(geometry, "POINT")) |> st_cast(),
                   d[1:2, ])
})

suppressMessages(require(tidyr, quietly = TRUE))
test_that("separate and unite work", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")
  expect_s3_class(nc |> separate(CNTY_ID, c("a", "b"), sep = 2), "sf")
  expect_s3_class(nc |> separate(CNTY_ID, c("a", "b"), sep = 2) |>
	unite(CNTY_ID_NEW, c("a", "b"), sep = ""), "sf")
})

test_that("separate_rows work", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")
  d <- st_as_sf(data.frame(
    x = seq_len(3),
    y = c("a", "d,e,f", "g,h"),
    geometry = st_sfc(st_point(c(1, 1)),
                      st_point(c(2, 2)),
                      st_point(c(3, 3))),
    stringsAsFactors = FALSE))
  expect_s3_class(separate_rows(d, y, convert = TRUE), "sf")
  expect_identical(d |>
      separate_rows(y, convert = TRUE) |>
      st_geometry(),
    st_sfc(st_point(c(1, 1)),
           st_point(c(2, 2)),
           st_point(c(2, 2)),
           st_point(c(2, 2)),
           st_point(c(3, 3)),
           st_point(c(3, 3))))
})

test_that("group/ungroup works", {
 skip_if_not_installed("dplyr")
 tbl = tibble(a = c(1,1,2,2), g = st_sfc(st_point(0:1), st_point(1:2), st_point(2:3), st_point(3:4)))
 d = st_sf(tbl)
 e <- d |> group_by(a) |> ungroup()
 expect_equal(as.data.frame(d), as.data.frame(e))
})

test_that("sample_n etc work", {
  skip_if_not_installed("dplyr")
  tbl = tibble(a = c(1,1,2,2), g = st_sfc(st_point(0:1), st_point(1:2), st_point(2:3), st_point(3:4)))
  d = st_sf(tbl)

  expect_sampled <- function(x) {
    expect_s3_class(x, c("sf", "tbl_df"))
    expect_named(x, c("a", "g"))
    expect_equal(nrow(x), 2)
    expect_s3_class(x$g, "sfc_POINT")
  }

  expect_sampled(sample_n(d, 2))
  expect_sampled(sample_frac(d, .5))
})

test_that("nest() works", {
	skip_if_not_installed("dplyr")
	skip_if_not_installed("tidyr")
	tbl = tibble(a = c(1,1,2,2), g = st_sfc(st_point(0:1), st_point(1:2), st_point(2:3), st_point(3:4)))
	d = st_sf(tbl)
	out = d |> group_by(a) |> nest()

	exp_data = list(d[1:2, "g"], d[3:4, "g"])

	exp = tibble(a = c(1, 2), data = exp_data) |> group_by(a)
	expect_identical(out, exp)
})

test_that("st_intersection of tbl returns tbl", {
 nc = read_sf(system.file("shape/nc.shp", package="sf"))
 nc = st_transform(nc[1:3,], 3857)
 st_agr(nc) = "constant"
 expect_s3_class(nc, "tbl_df")
 expect_s3_class(st_intersection(nc[1:3], nc[4:6]), "tbl_df")
})

test_that("unnest works", {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("tidyr")
  skip_if_not(utils::packageVersion("tidyr") > "0.7.2")
  nc = read_sf(system.file("shape/nc.shp", package = "sf")) |>
    slice(1:2) |>
    transmute(y = list(c("a"), c("b", "c")))
  unnest_explicit = unnest(nc, y)
  # The second row is duplicated because the "b" and "c" become separate rows
  expected = nc[c(1,2,2), ] |> mutate(y = c("a", "b", "c"))
  # Would use expect_equal, but doesn't work with geometry cols
  expect_identical(unnest_explicit, expected)
})

test_that("bind_rows() returns type of first input", {
	skip_if_not_installed("dplyr", "0.8.99")
	skip_if_not_installed("vctrs", "0.3.0.9000")

	sf1 = st_sf(x = 1, y = st_sfc(st_point(0:1)))
	sf2 = st_sf(z = st_sfc(st_point(2:3)), x = 2)

	# Avoid as.data.frame.sfc() method
	data_frame = function(...) {
		df = tibble(...)
		class(df) = "data.frame"
		df
	}

	# Output is a data frame if first input is a data frame
	out = bind_rows(data.frame(x = 1), sf2)
	exp = data_frame(
		x = c(1, 2),
		z = st_sfc(NA, st_point(2:3))
	)
	expect_identical(out, exp)

	out = bind_rows(sf1, data.frame(x = 1))
	exp = st_as_sf(data_frame(
		x = c(1, 1),
		y = st_sfc(st_point(0:1), NA)
	))
	expect_identical(out, exp)

	out = bind_rows(sf1, sf2)
	exp = st_as_sf(data_frame(
		x = c(1, 2),
		y = st_sfc(st_point(0:1), NA),
		z = st_sfc(NA, st_point(2:3))
	))
	expect_identical(out, exp)

	out = bind_rows(sf2, sf1)
	exp = st_as_sf(sf_column_name = "z", data_frame(
		x = c(2, 1),
		z = st_sfc(st_point(2:3), NA),
		y = st_sfc(NA, st_point(0:1))
	))
	expect_identical(out, exp)
})

test_that("bind_cols() returns type of first input", {
	skip_if_not_installed("dplyr", "0.8.99")

	sf1 = st_sf(x = 1, y = st_sfc(st_point(0:1)))
	sf2 = st_sf(z = st_sfc(st_point(2:3)), w = 2)

	# Avoid as.data.frame.sfc() method
	data_frame = function(...) {
		df = tibble(...)
		class(df) = "data.frame"
		df
	}

	# Output is a data frame if first input is a data frame
	out = bind_cols(data.frame(x = 1), sf2)
	exp = data_frame(
		x = 1,
		w = 2,
		z = st_sfc(st_point(2:3))
	)
	expect_identical(out, exp)

	out = bind_cols(sf1, data.frame(w = 2))
	exp = st_as_sf(data_frame(
		x = 1,
		w = 2,
		y = st_sfc(st_point(0:1))
	))
	expect_identical(out, exp)

	out = bind_cols(sf1, sf2)
	exp = st_as_sf(data_frame(
		x = 1,
		w = 2,
		y = st_sfc(st_point(0:1)),
		z = st_sfc(st_point(2:3))
	))
	expect_identical(out, exp)

	out = bind_cols(sf2, sf1)
	exp = st_as_sf(data_frame(
		w = 2,
		x = 1,
		z = st_sfc(st_point(2:3)),
		y = st_sfc(st_point(0:1))
	))
	expect_identical(out, exp)
})

test_that("can rename geometry column with `select()`", {
    skip_if_not_installed("dplyr")
	sf = st_sf(
		x = 1,
		geo = st_sfc(st_point(1:2)),
		y = "foo"
	)
	out = dplyr::select(sf, foo = geo)
	expect_identical(out, st_sf(foo = sf$geo))

	# geometry column is sticky
	out = dplyr::select(sf, y)
	expect_identical(out, st_sf(geo = sf$geo, y = sf$y))
})

test_that("can rename geometry column with `rename()` (#1431)", {
  skip_if_not_installed("dplyr")
  geo_pt = st_sfc(st_point())
  geo_ln = st_sfc(st_linestring())
  sf = st_sf(x = 1, geo2 = geo_pt, geo1 = geo_ln, sf_column_name = "geo1")

  expect_identical(
    dplyr::rename(sf, y = x),
    st_sf(y = 1, geo2 = geo_pt, geo1 = geo_ln, sf_column_name = "geo1")
  )

  expect_identical(
    dplyr::rename(sf, foo = geo1),
    st_sf(x = 1, geo2 = geo_pt, foo = geo_ln, sf_column_name = "foo")
  )
  expect_identical(
    dplyr::rename(sf, foo = geo1, y = x),
    st_sf(y = 1, geo2 = geo_pt, foo = geo_ln, sf_column_name = "foo")
  )
  expect_identical(
    dplyr::rename(sf, foo = geo1, y = x, bar = geo2),
    st_sf(y = 1, bar = geo_pt, foo = geo_ln, sf_column_name = "foo")
  )
})

test_that("`rename()` keeps `agr` when attributes follow a geometry column (#2668)", {
	skip_if_not_installed("dplyr")
	pt = st_sfc(st_point(0:1))

	x = st_sf(g = 1, geometry = pt)
	x$n = 2
	x$m = 3
	st_agr(x) = c(g = "identity", n = "constant", m = "aggregate")

	expect_identical(
		st_agr(dplyr::rename(x, M = m)),
		st_agr(c(g = "identity", n = "constant", M = "aggregate"))
	)
	expect_identical(
		st_agr(dplyr::rename(x, G = g, N = n)),
		st_agr(c(G = "identity", N = "constant", m = "aggregate"))
	)
	expect_identical(
		st_agr(dplyr::rename(x, geom = geometry, N = n)),
		st_agr(c(g = "identity", N = "constant", m = "aggregate"))
	)
	expect_identical(
		st_agr(dplyr::rename(x, n = m, m = n)),
		st_agr(c(g = "identity", m = "constant", n = "aggregate"))
	)

	# two geometry columns before the renamed column
	y = st_sf(g = 1, a = pt, b = pt, sf_column_name = "a")
	y$n = 2
	y$m = 3
	st_agr(y) = c(g = "identity", n = "constant", m = "aggregate")
	out = dplyr::rename(y, total = n)
	expect_identical(attr(out, "sf_column"), "a")
	expect_identical(
		st_agr(out),
		st_agr(c(g = "identity", total = "constant", m = "aggregate"))
	)
})

test_that("`rename_with()` keeps `agr` values aligned with attributes (#2670)", {
	skip_if_not_installed("dplyr")
	pt = st_sfc(st_point(0:1))

	x = st_sf(g = 1, n = 2, m = 3, geometry = pt)
	st_agr(x) = c(g = "identity", n = "constant", m = "aggregate")

	out = dplyr::rename_with(x, toupper, "n")
	expect_identical(st_agr(out), st_agr(c(g = "identity", N = "constant", m = "aggregate")))
	expect_identical(
		st_agr(dplyr::rename(out, G = g)),
		st_agr(c(G = "identity", N = "constant", m = "aggregate"))
	)

	y = st_as_sf(dplyr::tibble(geometry = pt, g = 1, n = 2, m = 3))
	st_agr(y) = c(g = "identity", n = "constant", m = "aggregate")
	out = dplyr::rename_with(y, \(nm) paste0("v", seq_along(nm)))
	expect_identical(st_agr(out), st_agr(c(v2 = "identity", v3 = "constant", v4 = "aggregate")))
})

test_that("`rename_with()` correctly changes the sf_column attribute (#2215)", {
	skip_if_not_installed("dplyr")
	
	sf_column = attr(nc, "sf_column")
	fn = function(x) paste0(x, "_renamed")
	
	expect_equal(nc |> rename_with(fn) |> attr("sf_column"), fn(sf_column))
	expect_equal(nc |> rename_with(fn, "NAME") |> attr("sf_column"), sf_column)
	expect_equal(nc |> rename_with(fn, "geometry") |> attr("sf_column"), fn(sf_column))
})

test_that("`rename_with()` works for unquoted `.cols` (#2220)", {
	skip_if_not_installed("dplyr")
	
	sf_column = attr(nc, "sf_column")
	fn = function(x) paste0(x, "_renamed")
	
	expect_identical(nc |> rename_with(fn, c(FIPS, FIPSNO)), 
					 nc |> rename_with(fn, c("FIPS", "FIPSNO")))
})

test_that("`select()` and `transmute()` observe back-stickiness of geometry column (#1425)", {
	skip_if_not_installed("dplyr")
	sf = read_sf(system.file("shape/nc.shp", package = "sf"))
	exp = sf[, c("NAME", "FIPS")]
	expect_identical(dplyr::select(sf, NAME, FIPS), exp)
	expect_identical(dplyr::transmute(sf, NAME, FIPS), exp)
})

test_that("rowwise_df class is retained on row slice", {
	skip_if_not_installed("dplyr")
	expect_s3_class(slice(rowwise(nc), 1), "rowwise_df")
})

test_that("grouped_df class is retained on row slice", {
	skip_if_not_installed("dplyr")
	expect_s3_class(nc |> group_by(PERIMETER > 2) |> slice(1), "grouped_df")
})

test_that("rowwise_df class is retained on filtered rows", {
	skip_if_not_installed("dplyr")
	expect_s3_class(nc |> rowwise() |> filter(AREA > .1), "rowwise_df")
})

test_that("`group_split.sf()` ignores `.keep` for rowwise_df class", {
	skip_if_not_installed("dplyr")
	expect_no_warning(nc |> rowwise() |> group_split())
})

test_that("group_split.sf()` does not ignore `.keep` for grouped_df class", {
	skip_if_not_installed("dplyr")

	nc_kept <- nc |>
		group_by(CNTY_ID) |>
		group_split(.keep = TRUE)

	nc_notkept <- nc |>
		group_by(CNTY_ID) |>
		group_split(.keep = FALSE)

	expect_identical(names(nc_kept[[1]]), names(nc))
	expect_identical(names(nc_notkept[[1]]), setdiff(names(nc), "CNTY_ID"))
})

test_that("`pivot_wider()` works", {
	skip_if_not_installed("dplyr")
	skip_if_not_installed("tidyr")

	# Work for unquoted arguments (#2220)
	expect_identical(nc |>
					 	tidyr::pivot_wider(names_from = NAME,
					 					   values_from = AREA),
					 nc |>
					 	tidyr::pivot_wider(names_from = "NAME",
					 					   values_from = "AREA"))
	
	# Pivot data from long sf to wide sf
	nc2 = nc |>
		mutate(name1 = "value_1",
			   name2 = "value_2",
			   name3 = "value_3") |>
		as_tibble() |>
		st_as_sf() 
	nc2_longer = nc2 |>
		tidyr::pivot_longer(c(name1, name2, name3),
							names_to = "foo",
							values_to = "bar")
	nc2_wider = nc2_longer |>
		tidyr::pivot_wider(names_from = foo,
						   values_from = bar)
	expect_identical(st_geometry(nc2), st_geometry(nc2_wider))
	expect_identical(st_drop_geometry(nc2), st_drop_geometry(nc2_wider))
})

test_that("`count()` works", {
		skip_if_not_installed("dplyr")
		nc$area_cl <- cut(nc$AREA, c(0, .1, .12, .15, .25))
		unsorted <- count(nc, area_cl, .drop_geometry = TRUE)
		sorted_and_named <- count(nc, area_cl, sort = TRUE, name = "number", .drop_geometry = TRUE)
		expect_equal(unsorted$n, c(35, 15, 22, 28))
		expect_equal(sorted_and_named$number, c(35, 28, 22, 15))
		expect_false("sf" %in% class(unsorted))
		expect_true(inherits(count(nc["AREA"]), "sf")) # preserves geometries
	})
