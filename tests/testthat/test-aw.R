test_that("st_interpolate_aw", {
sq = function(x, y, s=1) st_polygon(list(rbind(c(x,y),c(x+s,y),c(x+s,y+s),c(x,y+s),c(x,y))))
sq2 = function(x, y) st_polygon(list(rbind(c(x,y),c(x+1,y),c(x+1,y+2),c(x,y+2),c(x,y))))
x = st_sf(a = 1:2, b = c(10,1), geom = st_sfc(sq(2,3), sq(2,4)))
# plot(st_geometry(x))
y1 = st_sfc(sq2(2, 3))
# plot(y, add = TRUE, lty = 2, lwd = 3)
st_agr(x) = "constant"
expect_equal(st_interpolate_aw(x, y1, extensive = TRUE)$a,  3)
expect_equal(st_interpolate_aw(x, y1, extensive = FALSE)$a, 1.5)
y2 = st_sf(a = 5, st_sfc(sq2(1.5, 2.5)))
st_agr(y2) = "constant"
# plot(y, add = TRUE, lty = 3, lwd = 3)
st_interpolate_aw(x, y2, extensive = TRUE)
expect_equal(st_interpolate_aw(x, y2, extensive = TRUE)$a, 1)
expect_equal(st_interpolate_aw(x, y2, extensive = FALSE)$a, 1 + 1/3)
expect_equal(st_interpolate_aw(x, y2, extensive = FALSE, include_non_intersected = TRUE)$a, 0.5)
expect_equal(st_interpolate_aw(x, y2, extensive = TRUE, weights = "a")$b, 11)
expect_error(st_interpolate_aw(x, y2, extensive = FALSE, weights = "a"))
expect_error(st_interpolate_aw(x, y2, extensive = TRUE, include_non_intersected = TRUE, weights = "a"), "include")

t1 = sq(0, 1)
t2 = sq(0, 0, 2)
t = st_difference(t2, t1)
to = st_sf(a = c(9,1), geom = st_sfc(t1,t))
x = st_sf(s = 20, geom = st_sfc(sq(0, 0, 2)))
st_agr(to) = "constant"
st_agr(x) = "constant"
expect_equal(st_interpolate_aw(x, to, extensive = TRUE, weights = "a")$s, c(18,2))

x = st_sf(s = 20, geom = st_sfc(sq(0, .5, 1)))
st_agr(x) = "constant"
expect_equal(st_interpolate_aw(x, to, extensive = TRUE, weights = "a")$s, c(4.5/(4.5+1/6)*20, (1/6)/(4.5+1/6)*20))


x = st_sf(s = 20, geom = st_sfc(sq(-.5, .5, 1)))
st_agr(x) = "constant"
expect_equal(st_interpolate_aw(x, to, extensive = TRUE, weights = "a")$s, c(4.5/(4.5+1/6)*20, (1/6)/(4.5+1/6)*20))

x = st_sf(s = 20, geom = st_sfc(sq(-1, .5, 1)))
st_agr(x) = "constant"

expect_equal(st_interpolate_aw(x, to, extensive = TRUE, weights = "a", keep_NA = TRUE)$s, c(NA_real_,NA_real_))

geom = st_sfc(
  sq(0, 0, 1),
  sq(1, 0, 1),
  sq(0, 1, 1),
  sq(1, 1, 1))
x = st_sf(s = 1:4, geom = geom)
st_agr(x) = "constant"
expect_equal(st_interpolate_aw(x, to, extensive = TRUE, weights = "a")$s, c(3,7))
})

test_that("st_interpolate_aw: raster-raster, vector-raster, raster-vector and vector-vector agree", {
  skip_if_not_installed("stars")
  # the two mixed raster/vector paths use GEOSGridIntersectionFractions()
  skip_if(utils::compareVersion(
    gsub("[a-zA-Z].+$", "", sf_extSoftVersion()[["GEOS"]]), "3.14.0") < 0)
  suppressPackageStartupMessages(library(stars))

  # Two partially overlapping regular rasters. Their cell edges deliberately
  # do not coincide, so only cells with a positive-area overlap take part and
  # the vector-vector result does not pick up zero-area (edge touching) cells.
  mk_raster = function(values, xs, ys)
    st_as_stars(matrix(values, 4, 4, byrow = TRUE),
      dimensions = st_dimensions(x = xs, y = ys, .raster = c("x", "y")))
  a = mk_raster(1:16, 0.5 + 0:3, 3.5 - 0:3)          # bbox x [0.5,4.5],  y [-0.5,3.5]
  b = mk_raster(101:116, 2.87 + 0:3, 3.73 - 0:3)      # bbox x [2.87,6.87], y [-0.27,3.73]

  av = st_as_sf(a, as_points = FALSE)
  bv = st_as_sf(b, as_points = FALSE)
  names(av) = names(bv) = c("v", "geometry")
  st_agr(av) = st_agr(bv) = "constant"

  # Align all four results by the centroid of the target (b) cells.
  key = function(g) {
    xy = st_coordinates(st_centroid(g))
    paste(round(xy[, 1], 5), round(xy[, 2], 5), sep = ",")
  }
  keys = key(st_geometry(bv))
  # stars results are in target cell order; the sf result contains only the
  # intersecting cells, so index it by geometry (NA elsewhere).
  values = function(o) {
    if (inherits(o, "sf")) {
      out = setNames(rep(NA_real_, length(keys)), keys)
      out[key(st_geometry(o))] = as.numeric(st_drop_geometry(o)[[1]])
      out
    } else
      setNames(as.vector(o[[1]]), keys)
  }

  for (extensive in c(TRUE, FALSE)) {
    rr_obj = st_interpolate_aw(a,  b,  extensive = extensive)     # raster -> raster
    rv_obj = st_interpolate_aw(a,  bv, extensive = extensive)     # raster -> vector
    vr_obj = st_interpolate_aw(av, b,  extensive = extensive)     # vector -> raster
    vv_obj = st_interpolate_aw(av, bv, extensive = extensive)     # vector -> vector
    rr = values(rr_obj); rv = values(rv_obj); vr = values(vr_obj); vv = values(vv_obj)

    expect_equal(rr, rv)
    expect_equal(rr, vr)
    expect_equal(rr, vv)
    expect_equal(sum(!is.na(rr)), 8L) # only 8 cells have a positive overlap

    expect_s3_class(st_as_sf(rv_obj), "sf")
  }
})

test_that("st_interpolate_aw: coinciding cell edges leave zero-area cells in the vector-vector result", {
  skip_if_not_installed("stars")
  skip_if(utils::compareVersion(
    gsub("[a-zA-Z].+$", "", sf_extSoftVersion()[["GEOS"]]), "3.14.0") < 0)
  suppressPackageStartupMessages(library(stars))

  # Here the grids are aligned: b shares cell edges with a. Besides the 8
  # genuinely overlapping cells, 4 cells of b merely touch a along an edge.
  mk_raster = function(values, xs, ys)
    st_as_stars(matrix(values, 4, 4, byrow = TRUE),
      dimensions = st_dimensions(x = xs, y = ys, .raster = c("x", "y")))

  test_ab = function(a, b) {
    av = st_as_sf(a, as_points = FALSE)
    bv = st_as_sf(b, as_points = FALSE)
    names(av) = names(bv) = c("v", "geometry")
    st_agr(av) = st_agr(bv) = "constant"
    for (extensive in c(TRUE, FALSE)) {
      rr = st_interpolate_aw(a,  b,  extensive = extensive)
      rv = st_interpolate_aw(a,  bv, extensive = extensive)
      vr = st_interpolate_aw(av, b,  extensive = extensive)
      vv = st_interpolate_aw(av, bv, extensive = extensive, keep_NA = TRUE)
  
      expect_equal(as.vector(rr[[1]]), rv[[1]], tolerance = 1e-6)
      expect_equal(rr[[1]], vr[[1]], tolerance = 1e-6)
      expect_equal(as.vector(rr[[1]]), vv[[1]], tolerance = 1e-6)
    }
  }
  a = mk_raster(1:16, 0.5 + 0:3, 3.5 - 0:3)
  b = mk_raster(101:116, 2.4 + 0:3, 3.3 - 0:3) # coinciding cell edges
  test_ab(a, b)
  # aligned cells:
  a = mk_raster(1:16, 0.5 + 0:3, 3.5 - 0:3)
  b = mk_raster(101:116, 2.5 + 0:3, 3.5 - 0:3) # coinciding cell edges
  test_ab(a, b)
})

test_that("st_interpolate_aw: raster-raster result does not depend on the cell size", {
  skip_if_not_installed("stars")
  suppressPackageStartupMessages(library(stars))

  mk_raster = function(xmin, ymax, res, n, values)
    st_as_stars(st_bbox(c(xmin = xmin, ymin = ymax - n * res, xmax = xmin + n * res, ymax = ymax)),
      nx = n, ny = n, values = values)

  # b is shifted by 0.3 cell, and covers a completely
  for (res in c(1, 1e-3, 1e-4, 1e-5)) {
    a = mk_raster(10, 50, res, 4, 1:16)
    b = mk_raster(10 - 0.3 * res, 50 + 0.3 * res, res, 6, 0)
    r = st_interpolate_aw(a, b, extensive = TRUE)[[1]]
    expect_equal(sum(r, na.rm = TRUE), sum(1:16), tolerance = 1e-6)
    expect_equal(sum(is.na(r)), 11)
  }

  # b is a subset of a: cells that only touch the missing cell are not affected
  # by the rounding error in the coordinates of the shared edges
  for (res in c(463.3127165, 231.65635825, 0.1)) {
    xmin = -20015109.354 + 11 * 1200 * 463.3127165
    ymax = 10007554.677 - 3 * 1200 * 463.3127165
    values = replace(1:144, 66, NA)
    a = mk_raster(xmin, ymax, res, 12, values)
    for (i in 1:5) {
      b = mk_raster(xmin + i * res, ymax - i * res, res, 7, 0)
      for (extensive in c(TRUE, FALSE))
        expect_equal(as.vector(st_interpolate_aw(a, b, extensive = extensive)[[1]]),
          as.vector(matrix(values, 12)[i + 1:7, i + 1:7]), tolerance = 1e-6)
    }
  }
})

test_that("st_interpolate_aw: raster-raster keeps the non-raster dimensions of x", {
  skip_if_not_installed("stars")
  suppressPackageStartupMessages(library(stars))

  bb = st_bbox(c(xmin = 0, ymin = 0, xmax = 4, ymax = 4))
  to = st_as_stars(bb, nx = 2, ny = 3, values = 0)
  names(attr(to, "dimensions"))[1:2] = c("lon", "lat")
  attr(attr(to, "dimensions"), "raster")$dimensions = c("lon", "lat")
  slice = function(i) st_as_stars(bb, nx = 4, ny = 4, values = replace(i * (1:16), i, NA))
  dates = as.Date("2026-01-01") + 0:2
  x3 = c(slice(1), slice(2), slice(3), along = list(time = dates))
  x4 = c(x3, x3 * 10, along = list(band = c("a", "b")))

  for (extensive in c(TRUE, FALSE)) {
    r3 = st_interpolate_aw(x3, to, extensive = extensive)
    r4 = st_interpolate_aw(x4, to, extensive = extensive)
    expect_equal(dim(r3), c(lon = 2, lat = 3, time = 3))
    expect_equal(dim(r4), c(lon = 2, lat = 3, time = 3, band = 2))
    expect_equal(st_get_dimension_values(r3, "time"), dates)
    expect_equal(st_get_dimension_values(r4, "band"), c("a", "b"))
    expect_equal(st_bbox(r3), st_bbox(to))
    for (i in 1:3) {
      ri = as.vector(st_interpolate_aw(slice(i), to, extensive = extensive)[[1]])
      expect_equal(as.vector(r3[[1]][,,i]), ri)
      expect_equal(as.vector(r4[[1]][,,i,1]), ri)
      expect_equal(as.vector(r4[[1]][,,i,2]), 10 * ri)
    }
  }
})
