# How it works: tinyplot() gets one row per feature, with its bounding box as
# xmin, xmax, etc. The vertices are only looked up when drawing, so that
# attributes are never repeated or merged. Groups, gradients, facets and legends
# then work as usual.

#' plot sf objects with tinyplot
#'
#' Methods for \code{\link[tinyplot]{tinyplot}} (or its alias, \code{plt}) from
#' the \pkg{tinyplot} package, which provides a lightweight extension of the
#' base R graphics system.
#'
#' @name tinyplot.sf
#' @param x object of class \code{sf}, \code{sfc} or \code{bbox} (drawn as a
#' rectangle)
#' @param type plot type. By default, the features themselves are drawn. Other
#' types, e.g. \code{"text"} or \code{"p"}, are drawn at their centroids.
#' @param xlab,ylab axis titles
#' @param asp aspect ratio, see \link{plot.default}. The default is the same as
#' for \link{plot_sf}.
#' @param labels labels for \code{type = "text"}; evaluated in \code{x}
#' @param col color of points, lines and polygon borders: a fixed value, or a
#' formula (see details)
#' @param fill,bg fill color of polygons (and of point symbols 21 to 25): a
#' fixed value, or a formula (see details). Polygons are light grey by default,
#' or not filled if \code{add = TRUE}. Use \code{NA} to only draw their borders.
#' @param crs coordinate reference system to use for the map, passed on to
#' \link{st_transform}. Added layers (e.g., \code{\link[tinyplot]{tinyplot_add}})
#' will inherit this transformation too.
#' @param grid the graticule. \code{NULL} follows the current theme, and
#' \code{TRUE} or \code{FALSE} switch it on or off. Use \code{"X"} for meridians
#' only, \code{"Y"} for parallels only, and lower case for extra lines halfway
#' between. Can also be a function that draws a custom grid. Degree labels
#' belong to the axes, and don't depend on \code{grid}.
#' @param add logical; add to the current map?
#' @param ... further arguments passed on to \code{\link[tinyplot]{tinyplot}},
#' e.g. \code{facet}, \code{legend} or \code{theme} (see below).
#' @details Use one-sided formulas to map attributes to colors, facets, etc.,
#' e.g. \code{fill = ~ AREA} or \code{facet = ~ NAME}. Features with a missing
#' value are drawn in the color set by \code{tpar("col.na")} (default:
#' \code{"grey50"}), see \code{\link[tinyplot]{tpar}}.
#'
#' Loading \pkg{sf} registers four dedicated, map-friendly
#' \code{\link[tinyplot]{tinytheme}}s:
#' \itemize{
#'   \item \code{"sf"}: mimics the style and colors of \link{plot.sf} with
#'   \code{graticule = TRUE} and \code{axes = TRUE}.
#'   \item \code{"sf2"}: the same as \code{"sf"}, but without graticule, axes
#'   and box. Similar to the \code{"void"} tinytheme.
#'   \item \code{"map"}: based on the \code{"minimal"} tinytheme, but with a
#'   solid graticule and a colorblind-friendly palette.
#'   \item \code{"map2"}: the same as \code{"map"}, but without graticule and
#'   degree labels.
#' }
#' Use ephemerally with the \code{theme} argument for a single plot, e.g.
#' \code{plt(..., theme = "map")}, or set a persistent theme for all plots, e.g.
#' \code{tinytheme("map")}. See Examples below.
#'
#' Maps in a projection covering the whole world will generally not have degree
#' labels. If they aren't centered on Greenwich, use
#' \link{st_break_antimeridian} first.
#' @return \code{NULL}, invisibly; called for its side effect of drawing a map.
#' @method tinyplot sf
#' @examplesIf requireNamespace("tinyplot", quietly = TRUE) && utils::packageVersion("tinyplot") > "0.8.1"
#' library(tinyplot)
#' nc = st_read(system.file("gpkg/nc.gpkg", package="sf"), quiet = TRUE)
#' plt(nc)
#' plt(nc, fill = ~AREA)
#' # re-projected on the fly, with a graticule:
#' plt(nc, fill = ~AREA, crs = 32119, grid = TRUE)
#' 
#' # themes ----
#' 
#' # it is recommended to use one of the built-in map themes:
#' plt(nc, fill = ~AREA, theme = "sf")
#' plt(nc, fill = ~AREA, theme = "sf2")
#' plt(nc, fill = ~AREA, theme = "map")
#' plt(nc, fill = ~AREA, theme = "map2")
#' 
#' # set a persistent theme for the remaining examples
#' tinytheme("map")
#' 
#' # facets, sharing a single legend:
#' sids = rbind(
#'   st_sf(year = 1974, SID = nc$SID74, geom = st_geometry(nc)),
#'   st_sf(year = 1979, SID = nc$SID79, geom = st_geometry(nc))
#' )
#' plt(sids, fill = ~SID, facet = ~year, facet.args = list(ncol = 1))
#' 
#' # layering ----
#' 
#' plt(nc)
#' plt_add(type = "p") # non-polygon types (layers) are coerced to centroids
#' 
#' # fancier bubble plot version
#' plt(nc, fill = "grey95", col = "grey")
#' plt_add(type = "p", cex = ~BIR74, col = ~AREA, alpha = 0.7)
#' 
#' # Tip: Draw the map as a background layer to keep the points legend. (Compare
#' # with the previous plot.) But make sure to grab the full map extent first,
#' # so that nothing is cut off.
#' bb = st_bbox(nc)
#' plt(nc, type = "p", cex = ~BIR74, col = ~AREA, alpha = 0.7,
#'   xlim = bb[c(1, 3)], ylim = bb[c(2, 4)],
#'   draw = plt(nc, fill = "grey95", col = "grey", add = TRUE)
#' )
#' 
#' # you can also layer using different datasets (or subsets)
#' plt(
#'   nc, fill = "grey95", col = "grey",
#'   main = "North Carolina",
#'   sub = "Esse quam videri",
#'   cap = "Note: Highlighted counties are larger than 2,000 km²",
#'   theme = list("map", font.sub = 3) # optional: italic subtitle
#' )
#' plt(nc[nc$AREA > 0.2, ], fill = "hotpink", lwd = 0.2, add = TRUE)
#' plt(nc[nc$AREA > 0.2, ], type = "text", labels = NAME, cex = 0.7,
#'     repel = TRUE, add = TRUE)
#' 
#' # insets, etc ----
#' 
#' # use tinyplot + layout for custom plot arrangements...
#' 
#' # use map2 theme for these next examples
#' tinytheme("map2")
#' 
#' # example 1: map inset
#' wake = nc[nc$NAME == "Wake", ]
#' bb = st_bbox(wake)
#' layout(
#'   matrix(c(1, 1, 1, 2), 2, byrow = TRUE),
#'   widths = c(3, 2), heights = c(3, 1)
#' )
#' # main map: zoom in on Wake county
#' plt(
#'   nc, fill = "grey95",
#'   xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], 
#'   main = "Wake County, NC"
#' )
#' plt_add(wake, fill = "hotpink")
#' # inset: where is it?
#' # white background, with a small buffer
#' plt(st_bbox(nc) + 0.2 * c(-1, -1, 1, 1), fill = "white")
#' plt(nc, fill = "grey95", col = "grey", lwd = 0.5, add = TRUE)
#' plt(wake, fill = "hotpink", col = "hotpink", add = TRUE)
#' layout(1)
#' 
#' # example 2: histogram as legend
#' nc$km2 = as.numeric(st_area(nc)) / 1e6
#' layout(
#'   matrix(c(1, 1, 1, 1, 2, 1, 1, 1, 1), 3, byrow = TRUE),
#'   widths = c(1, 5, 9), heights = c(12, 6, 1)
#' )
#' plt(
#'   nc, fill = ~km2, legend = FALSE, col = NA,
#'   main = "North Carolina", sub = "Area by county",
#'   cap = "Source: Cressie (1991)"
#' )
#' plt(
#'   ~ km2 | km2, nc, type = "hist", legend = FALSE, col = "white",
#'   xaxt = "s", xaxl = ",", xlab = "Area (km²)", ylab = NA
#' )
#' layout(1)
#' 
#' # reset theme ----
#' 
#' tinytheme()
tinyplot.sf = function(x, type = NULL, xlab = "", ylab = "", asp = NULL,
		labels = NULL, col = NULL, fill = NULL, bg = fill, crs = NULL, grid = NULL,
		add = FALSE, ...) {
	if (utils::packageVersion("tinyplot") <= "0.8.1")
		stop("plotting sf objects needs a newer version of tinyplot (> 0.8.1)")
	labels = eval(substitute(labels), x, parent.frame())

	if (isTRUE(add) && is.null(crs)) crs = base_map_crs()
	if (!is.null(crs) && !is.na(st_crs(x)) && st_crs(x) != st_crs(crs)) {
		x = st_transform(x, crs)
	}
	crs = st_crs(x)
	x = swap_axes_if_needed(x)
	geom = st_geometry(x)

	# as in plot_sf()
	if (is.null(asp)) {
		asp = if (isTRUE(st_is_longlat(crs))) {
			1 / cos(mean(st_bbox(geom)[c(2, 4)]) * pi / 180)
		} else {
			1
		}
	}

	if (is.null(type)) {
		paths = geom_paths(geom)
		if (is.null(bg) && !isTRUE(add) && paths$kind %in% c("rect", "mixed")) bg = "lightgray"
		type = type_geom(
			paths, col_mapped = inherits(col, "formula"),
			bg_fixed = is.character(bg) && !identical(bg, "by")
		)
		labels = NULL
		bb = paths$bbox
		xy = (bb[, 1:2, drop = FALSE] + bb[, 3:4, drop = FALSE]) / 2
	} else {
		bb = NULL
		xy = suppressWarnings(st_coordinates(st_centroid(geom)))
		# as a type object, so that own_axes() can adjust it
		con = switch(
			if (is.character(type)) type else "other",
			text = tinyplot::type_text,
			p = , points = tinyplot::type_points
		)
		if (!is.null(con)) {
			# its options are in `...`; leave the rest, e.g. `legend`, unevaluated
			opts = as.list(substitute(list(...)))[-1L]
			opts = opts[names(opts) %in% names(formals(con))]
			type = do.call(con, lapply(opts, eval, parent.frame()))
		}
	}
	px = xy[, 1]
	py = xy[, 2]
	ext = lapply(1:4, function(j) if (!is.null(bb)) bb[, j])

	if (!isTRUE(add) && !is.na(crs)) {
		# Per-plot container, shared by the axes and the graticule: the axis types
		# asked for (`xaxt`, `yaxt`), the theme, and the last graticule
		map_env = new.env()
		type = own_axes(type, crs, st_bbox(geom), map_env)
		grid = graticule_fun(crs, map_env, grid)
	}

	# Not do.call(): tinyplot() deparses its arguments, which is slow for long
	# vectors, and needs `legend = legend(...)` to stay unevaluated.
	out = tinyplot::tinyplot(
		x = px, y = py,
		xmin = ext[[1]], ymin = ext[[2]], xmax = ext[[3]], ymax = ext[[4]],
		data = x, type = type, xlab = xlab, ylab = ylab, asp = asp,
		labels = labels, col = col, bg = bg, grid = grid, add = add, ...
	)
	if (!isTRUE(add)) base_map_crs(crs)
	invisible(out)
}

#' @name tinyplot.sf
#' @method tinyplot sfc
tinyplot.sfc = function(x, ...) tinyplot.sf(st_sf(geometry = x), ...)

#' @name tinyplot.sf
#' @method tinyplot bbox
tinyplot.bbox = function(x, ...) tinyplot.sfc(st_as_sfc(x), ...)

# Okabe-Ito, but with its stronger colors (blue, vermillion, green) first. Has no
# more than 8 colors, so use the theme's sequential palette for more groups.
map_colors = function(n) {
	if (n > 8) return(grDevices::hcl.colors(n, "ag_Sunset"))
	c("#0072B2", "#D55E00", "#009E73", "#E69F00", "#CC79A7", "#56B4E9", "#F0E442", "#999999")[seq_len(n)]
}

# Add our themes to tinyplot, now or whenever it is loaded. Called when sf is
# loaded, which mustn't fail if tinyplot is too old.
register_tinythemes = function() {
	register = function(...) {
		if (utils::packageVersion("tinyplot") <= "0.8.1") return()
		new = tinyplot::tinytheme_register

		# with and without graticule and degree labels
		style = list(
			theme = "minimal",
			col.default = "black",
			grid.col = "grey85",
			grid.lty = 1,
			palette.qualitative = map_colors
		)
		do.call(new, c(list("map", grid = TRUE), style))
		do.call(new, c(list("map2", grid = FALSE, xaxt = "none", yaxt = "none"), style))

		# mimic plot.sf(), with and without graticule and axes
		style = list(
			adj.main = 0.5, cex.main = 1.2, font.main = 2,
			facet.bg = NULL, facet.border = NA, facet.font = 2,
			grid.lty = 1, grid.col = "grey", col.default = "black", col.na = NA,
			palette.sequential = rev(sf.colors(100)), # tinyplot starts at the high end
			palette.qualitative = function(n) sf.colors(n, categorical = TRUE)
		)
		do.call(new, c(list("sf", theme = "dynamic", grid = TRUE), style))
		do.call(new, c(list("sf2", theme = "void"), style))
	}
	setHook(packageEvent("tinyplot", "onLoad"), register)
	if (isNamespaceLoaded("tinyplot")) register()
}

# projections, graticules and degree axes ----

.base_map = new.env()

# Get or set the CRS of the current map, which any layers are transformed to. It no
# longer applies if there has been another plot since, i.e. if the plot window
# has changed without the device having been resized.
base_map_crs = function(crs = NULL) {
	if (grDevices::dev.cur() == 1L) return(NULL)
	now = list(dev = grDevices::dev.cur(), din = par("din"), usr = par("usr"))
	if (!is.null(crs)) {
		.base_map$crs = crs
		.base_map$state = now
		return(invisible())
	}
	old = .base_map$state
	same = identical(now$dev, old$dev) &&
		(!identical(now$din, old$din) || isTRUE(all.equal(now$usr, old$usr)))
	if (same && !is.na(.base_map$crs)) .base_map$crs
}

# e.g. 84 degrees west, for (-84, "E")
degree_labels = function(degree, type) {
	side = if (type == "E") c("W", "", "E") else c("S", "", "N")
	paste0(abs(degree), "\u00b0", side[sign(degree) + 2])
}

# Self-drawn degree axes: remember what the theme or user asked for, then switch the
# standard axes off
own_axes = function(type, crs, bb, map_env) {
	if (!inherits(type, "tinyplot_type")) return(type)
	old = type$data
	type$data = function(settings, ...) {
		if (!is.null(old)) old(settings, ...)
		axt = list(xaxt = settings$xaxt, yaxt = settings$yaxt)
		list2env(axt, map_env)
		# approximate labels, for the margins only
		g = get_graticule(bb[c(1, 3, 2, 4)], crs)
		if (!is.null(g) && !anyNA(g$degree_label) && axt$yaxt != "n") {
			g = g[g$type == "N", ]
			settings$ylabs = setNames(g$y_start, degree_labels(g$degree, "N"))
		}
		settings$type_hints$draws_own_axes = any(axt != "n")
		# so that tinyplot still tells the grid function which sides have an axis
		settings$type_info[names(axt)] = axt
		settings$xaxt = settings$yaxt = "n"
	}
	type
}

# The graticule for a plot window, `usr`, or NULL if sf can't make one
get_graticule = function(usr, crs, ...) {
	bb = usr[c(1, 3, 2, 4)]
	if (isTRUE(st_is_longlat(crs))) {
		# the window of a world map extends beyond the poles
		bb = pmin(pmax(bb, c(-180, -90)), c(180, 90))
	}
	tryCatch(suppressWarnings(st_graticule(bb, crs, ...)), error = function(e) NULL)
}

# Returns the function for tinyplot(grid = ), which draws the graticule and the
# degree axes. `user` is the user's own `grid`.
graticule_fun = function(crs, map_env, user) {
	if (is.character(user) && !(length(user) == 1L && grepl("^([xX][yY]?|[yY])$", user))) {
		stop('`grid` must be a logical flag, a function, or a string like "xy", "X" or "y"')
	}
	force(user)
	longlat = isTRUE(st_is_longlat(crs))

	function(col, lty, lwd, ifacet, sides) {
		# keep the theme for redraws, when a plot's own theme is no longer active
		if (is.null(map_env$theme)) map_env$theme = tinyplot::tpar()
		theme = map_env$theme

		# Facets with fixed scales share a window, so they can share a graticule. A
		# free facet or a resize changes the window, and thus needs a new one.
		usr = par("usr")
		if (!isTRUE(all.equal(usr, map_env$usr))) {
			map_env$usr = usr
			map_env$graticule = get_graticule(usr, crs)
			map_env$halfway = NULL
		}
		g = map_env$graticule

		on = if (is.null(user)) theme[["grid"]] else user
		if (isTRUE(on)) on = "XY"
		if (is.function(on)) {
			args = list(col = col, lty = lty, lwd = lwd, ifacet = ifacet, sides = sides)
			do.call(on, args[names(args) %in% names(formals(on))])
		} else if (is.character(on) && !is.null(g)) {
			on = strsplit(on, "")[[1L]]
			draw_lines = function(g, which) {
				if (is.null(g)) return()
				g = st_geometry(g)[g$type %in% c(x = "E", y = "N")[which]]
				if (length(g) == 0L) return()
				draw_features(geom_paths(g), seq_along(g), col, NA, 1, 1, lty, lwd)
			}
			draw_lines(g, tolower(on))
			fine = intersect(on, c("x", "y"))
			if (length(fine) > 0L) {
				if (is.null(map_env$halfway)) map_env$halfway = halfway_lines(g, usr, crs)
				draw_lines(map_env$halfway, fine)
			}
		}

		if (!is.null(map_env$xaxt) && !is.null(g) && !anyNA(g$degree_label)) {
			if (1 %in% sides) degree_axis(1, g, usr, map_env$xaxt, theme, longlat)
			if (2 %in% sides) degree_axis(2, g, usr, map_env$yaxt, theme, longlat)
		}
	}
}

# The lines halfway between (and one beyond) those of a graticule
halfway_lines = function(g, usr, crs) {
	mid = function(type, limit) {
		d = sort(unique(g$degree[g$type == type]))
		if (length(d) < 2L) return(d)
		step = min(diff(d)) / 2
		d = c(d[1L] - step, d + step)
		d[abs(d) < limit]
	}
	get_graticule(usr, crs, lon = mid("E", 180), lat = mid("N", 90))
}

# Label the graticule lines where they meet the bottom (1) or left (2) edge.
# `axt` is an axis type as in tinyplot(xaxt = ).
degree_axis = function(side, g, usr, axt, theme, longlat) {
	type = c("E", "N")[side]
	g = g[g$type == type, ]
	xy = rbind(cbind(g$x_start, g$y_start), cbind(g$x_end, g$y_end))
	edge = if (side == 1) usr[3:4] else usr[1:2]
	# lines of a lon/lat map stop at the poles, but are straight
	start = if (longlat) max(edge[1], c(-90, -180)[side]) else edge[1]
	ok = abs(xy[, 3 - side] - start) < 0.01 * diff(edge)
	at = xy[ok, side]
	labels = rep(degree_labels(g$degree, type), 2L)[ok]
	dup = duplicated(labels)
	if (length(at) == 0L) return()
	cex = c(theme[[c("cex.xaxs", "cex.yaxs")[side]]], theme[["cex.axis"]], par("cex.axis"))[1]
	axis(
		side, at[!dup], labels[!dup], cex.axis = cex,
		lwd = if (axt %in% c("l", "t")) 0 else 1,
		lwd.ticks = if (axt %in% c("l", "a")) 0 else 1
	)
}

# drawing features ----

# Unpack the geometries into a flat list of coordinate matrices ("paths", i.e.
# rings or lines), so that many features can be drawn with a single call.
geom_paths = function(geom) {
	n = length(geom)
	cls = sub("^sfc_", "", class(geom)[1L])
	if (cls == "GEOMETRY") {
		# often just a mix of e.g. POLYGON and MULTIPOLYGON, say from st_intersection()
		one = unique(sub("^MULTI", "", st_geometry_type(geom)))
		if (length(one) == 1L && one %in% c("POINT", "LINESTRING", "POLYGON")) {
			cls = paste0("MULTI", one)
			geom = st_cast(geom, cls)
		}
	}
	raw = lapply(geom, unclass)
	hole = NULL
	if (cls == "POINT") {
		xy = do.call(rbind, raw)[, 1:2, drop = FALSE]
		return(list(kind = "p", paths = xy, id = seq_len(n), bbox = cbind(xy, xy)))
	} else if (cls %in% c("MULTIPOINT", "LINESTRING")) {
		paths = raw
		id = seq_len(n)
	} else if (cls %in% c("POLYGON", "MULTILINESTRING")) {
		paths = unlist(raw, recursive = FALSE)
		id = rep(seq_len(n), lengths(raw))
		hole = sequence(lengths(raw)) > 1L
	} else if (cls == "MULTIPOLYGON") {
		parts = unlist(raw, recursive = FALSE)
		paths = unlist(parts, recursive = FALSE)
		id = rep(rep(seq_len(n), lengths(raw)), lengths(parts))
		hole = sequence(lengths(parts)) > 1L
	} else {
		# mixed types, collections and curves are left to sf
		bb = t(vapply(geom, function(g) as.numeric(st_bbox(g)), numeric(4)))
		return(list(kind = "mixed", geom = geom, dims = st_dimension(geom), bbox = bb))
	}

	ok = lengths(paths) > 0L # empty geometries
	paths = paths[ok]
	id = id[ok]
	kind = if (grepl("POINT", cls)) "p" else if (grepl("LINE", cls)) "l" else "rect"

	# extent per path, then per feature
	ext = vapply(paths, function(p) {
		x = p[, 1L]
		y = p[, 2L]
		c(min(x), min(y), -max(x), -max(y))
	}, numeric(4))
	bb = matrix(NA_real_, n, 4)
	for (j in 1:4) {
		o = order(id, ext[j, ])
		first = o[!duplicated(id[o])]
		bb[id[first], j] = ext[j, first]
	}
	bb[, 3:4] = -bb[, 3:4]

	list(
		kind = kind, paths = paths, id = id, bbox = bb,
		has_hole = if (kind == "rect") seq_len(n) %in% id[hole[ok]]
	)
}

# rbind matrices, with a row of NAs in between
bind_paths = function(paths) {
	if (length(paths) == 1L) return(paths[[1L]][, 1:2])
	nr = vapply(paths, nrow, 1L)
	end = cumsum(nr + 1L)
	out = matrix(NA_real_, end[length(end)], 2)
	out[-end, 1] = unlist(lapply(paths, function(p) p[, 1L]), use.names = FALSE)
	out[-end, 2] = unlist(lapply(paths, function(p) p[, 2L]), use.names = FALSE)
	out[-nrow(out), ]
}

# Draw the features `i`. `col` and `bg` have one value per feature, or just one.
draw_features = function(geoms, i, col, bg, pch, cex, lty, lwd) {
	dflt = function(x, val) if (is.null(x)) val else x
	col = rep_len(dflt(col, 1), length(i))
	bg = rep_len(dflt(bg, NA), length(i))
	cex = rep_len(dflt(cex, 1), length(i))
	pch = dflt(pch, 1)
	lty = dflt(lty, par("lty"))
	lwd = dflt(lwd, par("lwd"))

	if (geoms$kind == "mixed") {
		rep_i = function(x) rep_len(x, length(i))
		plot(
			geoms$geom[i], add = TRUE, border = col, bg = bg,
			col = ifelse(geoms$dims[i] %in% 2, bg, col),
			pch = rep_i(pch), cex = cex, lty = rep_i(lty), lwd = rep_i(lwd)
		)
		return(invisible())
	}

	pos = match(geoms$id, i) # position in `i` of each path's feature
	use = which(!is.na(pos))
	if (length(use) == 0L) return(invisible())
	pos = pos[use]

	if (geoms$kind == "p") {
		if (is.matrix(geoms$paths)) {
			xy = geoms$paths[use, , drop = FALSE]
		} else {
			paths = geoms$paths[use]
			pos = rep(pos, vapply(paths, nrow, 1L))
			xy = do.call(rbind, paths)
		}
		points(xy[, 1], xy[, 2], pch = pch, col = col[pos], bg = bg[pos],
			cex = cex[pos], lwd = lwd)
	} else if (geoms$kind == "l") {
		# lines() takes a single colour, but gradients have at most 100
		for (k in split(seq_along(use), col[pos])) {
			lines(bind_paths(geoms$paths[use[k]]), col = col[pos[k[1L]]],
				lty = lty, lwd = lwd)
		}
	} else {
		# polygon() draws many shapes at once, but can't do holes. So draw features
		# with holes one by one, and the ones between them together. (In order, in
		# case they overlap.)
		hole = geoms$has_hole[geoms$id[use]]
		run = cumsum(c(TRUE, hole[-1L] | hole[-length(hole)]) &
			c(TRUE, pos[-1L] != pos[-length(pos)]))
		for (k in split(seq_along(use), run)) {
			xy = bind_paths(geoms$paths[use[k]])
			if (hole[k[1L]]) {
				polypath(xy[, 1], xy[, 2], col = bg[pos[k[1L]]],
					border = col[pos[k[1L]]], lty = lty, lwd = lwd, rule = "evenodd")
			} else {
				polygon(xy[, 1], xy[, 2], col = bg[pos[k]], border = col[pos[k]],
					lty = lty, lwd = lwd)
			}
		}
	}
	invisible()
}

# Draws whole features. The name is that of the closest built-in type, whose
# defaults (symbols, line types, legend keys) then apply.
type_geom = function(geoms, col_mapped = FALSE, bg_fixed = FALSE) {
	name = if (geoms$kind == "mixed") "rect" else geoms$kind

	data = function(settings, ...) {
		d = settings$datapoints
		d$z = d$rowid # reaches draw() as `iz`, i.e. which features to draw
		settings$datapoints = d
		if (name == "rect") {
			key = list(pch = 22, pt.cex = 3.5, lty = 0, y.intersp = 1.25, seg.len = 1.25)
			new = setdiff(names(key), names(settings$legend_args))
			settings$legend_args[new] = key[new]
		}
		# Features without a group, i.e. missing values of a discrete variable, would
		# be left out. Leave them to the first group drawn in the same facet.
		nogrp = is.na(d$by)
		if (any(nogrp) && is.factor(d$by)) {
			facet = as.integer(as.factor(d$facet))
			settings$type_info$nogrp = split(d$rowid[nogrp], facet[nogrp])
			settings$type_info$first = tapply(as.integer(d$by), facet, min, na.rm = TRUE)
		}
	}

	draw = function(iz, icol, ibg, ipch, icex, ilty, ilwd, iby, ifacet, type_info, ...) {
		f = as.character(ifacet)
		nogrp = type_info$nogrp[[f]]
		if (!is.null(nogrp) && iby == type_info$first[[f]]) {
			# same colour as for the missing values of a gradient
			col_na = tinyplot::tpar("col.na")
			if (is.null(col_na)) col_na = "grey50"
			filled = !is.null(ibg) && !is.na(ibg[1])
			draw_features(
				geoms, nogrp, if (col_mapped) col_na else icol[1],
				if (bg_fixed) ibg[1] else if (filled) col_na else NA, ipch, icex[1], ilty, ilwd
			)
		}
		draw_features(geoms, iz, icol, ibg, ipch, icex, ilty, ilwd)
	}

	structure(
		list(data = data, draw = draw, name = name),
		class = "tinyplot_type"
	)
}
