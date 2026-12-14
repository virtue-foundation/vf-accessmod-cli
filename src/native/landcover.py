"""Land cover merge: roads, rivers and lakes burnt into the land cover.

Same inputs, options and output file as mergeLandCover.R:
    <name>_merged_landcover.tif

The R script does it with GRASS modules; each step below follows the GRASS 8.4.2 source:
- the grid is the land cover's as GRASS keeps it (r.in.gdal, then the edges written with
  eight decimals and the resolution computed again from them: lib/gis/wind_format.c,
  adj_cellhd.c);
- rivers and roads are drawn with `v.to.rast -d` (vector/v.to.rast/dense_line.c), lakes with
  `v.to.rast` areas (lib/gis/plot.c, G_plot_polygon), both one page of rows at a time as
  v.to.rast does with its default 300 MB, because the drawing rules depend on the page;
- the merge: a road cell takes the highest road class drawn on it, whatever lies below; any
  other cell on a river or a lake has no data; the rest keeps its land cover (the R script's
  stack: roads, then the barriers as an inverted r.mask, then the land cover, r.patch);
- bridges (`--clean-bridges`): a road cell that joins two cells only through a corner of no
  data is taken out (amBridgeFinder, amBridgeRemover in functions.R);
- the file: r.out.gdal's integer type and no-data value for the values written, no-data set
  only when a cell has none (raster/r.out.gdal).

Not written: the R script's `_report.txt` (r.report) and its log files.
"""

import argparse
import os
import time
from dataclasses import dataclass

import numpy as np
import rasterio
import shapely
from numba import njit
from rasterio.transform import Affine

from . import rasters

# GRASS's CELL null; every map of the merge is CELL
NULL = np.iinfo(np.int32).min
# v.to.rast's memory option (G_OPT_MEMORYMB): MB of rows a page holds
MEMORY_MB = 300
# bytes a CELL row cell costs v.to.rast: the value and its null flag
_CELL_BYTES = 1 + 4


@dataclass(frozen=True)
class Region:
    north: float
    south: float
    east: float
    west: float
    rows: int
    cols: int
    ns_res: float
    ew_res: float

    @property
    def transform(self):
        """The geotransform r.out.gdal writes."""
        return Affine(self.ew_res, 0.0, self.west, 0.0, -self.ns_res, self.north)


def _eight_decimals(value):
    """A coordinate as GRASS writes it to a header and reads it back ("%.8f")."""
    return float(f"{value:.8f}")


def grass_region(transform, rows, cols):
    """The region `g.region raster=<land cover>` sets after r.in.gdal."""
    if transform.b != 0 or transform.d != 0 or transform.a <= 0 or transform.e >= 0:
        raise ValueError("the land cover is flipped or rotated")
    north = transform.f
    south = north - abs(transform.e) * rows
    west = transform.c
    east = west + cols * abs(transform.a)
    north, south, east, west = map(_eight_decimals, (north, south, east, west))
    return Region(
        north,
        south,
        east,
        west,
        rows,
        cols,
        (north - south) / rows,
        (east - west) / cols,
    )


def pages(region, memory_mb=MEMORY_MB):
    """v.to.rast's pages: (first row, north, south, rows, cols) as G_set_window leaves them."""
    row_mb = region.cols * _CELL_BYTES / (1 << 20)
    max_rows = int(memory_mb / row_mb)
    if max_rows < 1:
        max_rows = 4
    if max_rows > region.rows:
        max_rows = region.rows
    at_row = 0
    ns_res = region.ns_res
    ew_res = region.ew_res
    while region.rows - at_row > 0:
        nrows = min(region.rows - at_row, max_rows)
        north = region.north - at_row * region.ns_res
        south = north - nrows * region.ns_res
        # G_adjust_Cell_head(page, 0, 0): rows and columns from the edges, then resolutions
        page_rows = int((north - south + ns_res / 2.0) / ns_res) or 1
        page_cols = int((region.east - region.west + ew_res / 2.0) / ew_res) or 1
        ns_res = (north - south) / page_rows
        ew_res = (region.east - region.west) / page_cols
        yield at_row, north, south, page_rows, page_cols
        at_row += page_rows


# ---------------------------------------------------------------- lines (v.to.rast -d)


@njit(cache=True, nogil=True)
def _dot(out, row0, page_rows, cols, x, y, value):
    if 0 <= x < cols and 0 <= y < page_rows:
        if out[row0 + y, x] < value:
            out[row0 + y, x] = value


@njit(cache=True, nogil=True)
def _dense_line(x1, y1, x2, y2, out, row0, page_rows, cols, value):
    """dense_line() of vector/v.to.rast/dense_line.c; x, y are column and row numbers.

    C's (int) truncates towards zero, so a point less than a cell beyond the page's top or
    left edge lands in its first row or column; GRASS draws it there and so does this."""
    if x2 < x1:
        x1, x2 = x2, x1
        y1, y2 = y2, y1
    ix1 = int(x1)
    ix2 = int(x2)
    iy1 = int(y1)
    iy2 = int(y2)
    idx = ix2 - ix1
    idy = iy2 - iy1
    dx = x2 - x1
    dy = y2 - y1
    xinc = 1
    yinc = 1
    if idx < 0:
        xinc = -1
        idx = -idx
    if idy < 0:
        yinc = -1
        idy = -idy
    if dx < 0:
        dx = -dx
    if dy < 0:
        dy = -dy

    if idx == 0:
        while iy1 != iy2:
            _dot(out, row0, page_rows, cols, ix1, iy1, value)
            iy1 += yinc
    elif idy == 0:
        while ix1 != ix2:
            _dot(out, row0, page_rows, cols, ix1, iy1, value)
            ix1 += xinc
    elif dx >= dy:
        m = (x2 - x1) / (y2 - y1)
        a = x1 - m * y1
        yi = float(iy1)
        if iy1 < iy2:
            yi += 1
        xnext = int(a + m * yi)
        while ix1 != ix2:
            _dot(out, row0, page_rows, cols, ix1, iy1, value)
            if ix1 == xnext:
                iy1 += yinc
                _dot(out, row0, page_rows, cols, ix1, iy1, value)
                if iy1 != iy2:
                    yi = float(iy1)
                    if iy1 < iy2:
                        yi += 1
                    xnext = int(a + m * yi)
                else:
                    xnext = ix2
            ix1 += xinc
        if iy1 != iy2:
            _dot(out, row0, page_rows, cols, ix1, iy1, value)
    else:
        if y2 < y1:
            x1, x2 = x2, x1
            y1, y2 = y2, y1
            ix1 = int(x1)
            ix2 = int(x2)
            iy1 = int(y1)
            iy2 = int(y2)
            yinc = 1
            xinc = 1
            if x2 < x1:
                xinc = -1
        m = (y2 - y1) / (x2 - x1)
        a = y1 - m * x1
        xi = float(ix1)
        if ix1 < ix2:
            xi += 1
        ynext = int(a + m * xi)
        while iy1 != iy2:
            _dot(out, row0, page_rows, cols, ix1, iy1, value)
            if iy1 == ynext:
                ix1 += xinc
                _dot(out, row0, page_rows, cols, ix1, iy1, value)
                if ix1 != ix2:
                    xi = float(ix1)
                    if ix1 < ix2:
                        xi += 1
                    ynext = int(a + m * xi)
                else:
                    ynext = iy2
            iy1 += yinc
        if ix1 != ix2:
            _dot(out, row0, page_rows, cols, ix1, iy1, value)
    _dot(out, row0, page_rows, cols, ix2, iy2, value)


@njit(cache=True, nogil=True)
def draw_lines(xs, ys, part, values, west, east, page_table, out):
    """v.to.rast -d of every line, page by page.

    xs, ys: vertices; part: the line each vertex belongs to; values: each line's value.
    page_table rows: first row, north, south, rows, cols. A cell keeps the highest value
    drawn on it, which is r.patch of one raster per class, highest class first."""
    n = xs.shape[0]
    for p in range(page_table.shape[0]):
        row0 = int(page_table[p, 0])
        north = page_table[p, 1]
        south = page_table[p, 2]
        page_rows = int(page_table[p, 3])
        cols = int(page_table[p, 4])
        # setup_plot(0, page.rows, 0, page.cols): X(e), Y(n) of dense_line.c
        xconv = (cols - 0.0) / (east - west)
        yconv = (page_rows - 0.0) / (north - south)
        for i in range(n - 1):
            if part[i] != part[i + 1]:
                continue
            if xs[i] == xs[i + 1] and ys[i] == ys[i + 1]:
                continue  # Vect_line_prune drops repeated vertices
            x1 = 0.0 + xconv * (xs[i] - west)
            x2 = 0.0 + xconv * (xs[i + 1] - west)
            y1 = 0.0 + yconv * (north - ys[i])
            y2 = 0.0 + yconv * (north - ys[i + 1])
            # every cell drawn lies between the truncated end points
            if int(max(y1, y2)) < 0 or int(min(y1, y2)) >= page_rows:
                continue
            if int(max(x1, x2)) < 0 or int(min(x1, x2)) >= cols:
                continue
            _dense_line(x1, y1, x2, y2, out, row0, page_rows, cols, values[part[i]])


# ---------------------------------------------------------------- areas (v.to.rast)


@njit(cache=True, nogil=True)
def _ifloor(x):
    i = int(x)
    if i > x:
        i -= 1
    return i


@njit(cache=True, nogil=True)
def _iceil(x):
    i = int(x)
    if i < x:
        i += 1
    return i


@njit(cache=True, nogil=True)
def _edge_points(xs, ys, start, stop, west, north, xconv, yconv, ymax, px, py, store):
    """The edge points of one ring (G_plot_polygon and edge() of lib/gis/plot.c): for each
    row whose centre line an edge crosses, the column where it crosses. G_plot_polygon walks
    from the last vertex to the first, then on; a level edge crosses none, an edge ending on
    a row's centre line does not count that row. Returns how many points there are."""
    n = 0
    x0 = -0.5 + xconv * (xs[stop - 1] - west)
    y0 = -0.5 + yconv * (north - ys[stop - 1])
    for i in range(start, stop):
        x1 = -0.5 + xconv * (xs[i] - west)
        y1 = -0.5 + yconv * (north - ys[i])
        d = 1.0e-15  # GRASS_EPSILON; else frexp/ldexp: the larger |y| times 2**-53
        if y0 != y1:
            d = max(abs(y0), abs(y1)) * 2.0**-53
        if not abs(y0 - y1) < d:
            if y0 < y1:
                ystart = _iceil(y0)
                ystop = _ifloor(y1)
                if ystop == y1:
                    ystop -= 1
            else:
                ystart = _iceil(y1)
                ystop = _ifloor(y0)
                if ystop == y0:
                    ystop -= 1
            if ystart <= ystop:
                m = (x0 - x1) / (y0 - y1)
                x = m * (ystart - y0) + x0
                while ystart <= ystop:
                    if 0 <= ystart <= ymax:  # edge_point() keeps the page's rows
                        if store:
                            px[n] = x
                            py[n] = ystart
                        n += 1
                    ystart += 1
                    x += m
        x0 = x1
        y0 = y1
    return n


@njit(cache=True, nogil=True)
def _ring_spans(xs, ys, start, stop, west, north, xconv, yconv, ymax):
    """G_plot_polygon() of one ring: the (row, first column, last column) it fills.

    No span where G_plot_polygon gives up (an odd number of edge points); where it stops half
    way (two points of a pair on different rows), the spans before."""
    px = np.empty(0, dtype=np.float64)
    py = np.empty(0, dtype=np.int64)
    count = _edge_points(
        xs, ys, start, stop, west, north, xconv, yconv, ymax, px, py, False
    )
    spans = np.empty((count // 2, 3), dtype=np.int64)
    if count & 1:
        return spans[:0]
    px = np.empty(count, dtype=np.float64)
    py = np.empty(count, dtype=np.int64)
    _edge_points(xs, ys, start, stop, west, north, xconv, yconv, ymax, px, py, True)
    # sorted by row, then column (qsort with edge_order); equal points are interchangeable
    order = np.argsort(px, kind="mergesort")
    order = order[np.argsort(py[order], kind="mergesort")]
    n = 0
    for j in range(1, count, 2):
        a = order[j - 1]
        b = order[j]
        if py[a] != py[b]:
            break
        # row_solid_fill(): the cells whose centre lies between the two points
        spans[n, 0] = py[b]
        spans[n, 1] = _iceil(px[a])
        spans[n, 2] = _ifloor(px[b])
        n += 1
    return spans[:n]


@njit(cache=True, nogil=True)
def _fill(out, row0, cols, buf, outer, holes):
    """Cells of the outer ring's spans not in a hole's, set to 1 in out."""
    i = 0
    h = 0
    while i < outer.shape[0]:
        y = outer[i, 0]
        lo = cols
        hi = -1
        while i < outer.shape[0] and outer[i, 0] == y:
            a = max(outer[i, 1], 0)
            b = min(outer[i, 2], cols - 1)
            for c in range(a, b + 1):
                buf[c] = 1
            lo = min(lo, a)
            hi = max(hi, b)
            i += 1
        while h < holes.shape[0] and holes[h, 0] < y:
            h += 1
        g = h
        while g < holes.shape[0] and holes[g, 0] == y:
            for c in range(max(holes[g, 1], 0), min(holes[g, 2], cols - 1) + 1):
                buf[c] = 0
            g += 1
        for c in range(lo, hi + 1):
            if buf[c]:
                out[row0 + y, c] = 1
                buf[c] = 0


@njit(cache=True, nogil=True)
def draw_areas(
    xs,
    ys,
    ring_start,
    ring_stop,
    poly_ring0,
    poly_nrings,
    poly_box,
    west,
    east,
    page_table,
    out,
):
    """v.to.rast of polygons with value 1, page by page.

    GRASS fills each area's outer ring, largest area first, and an area with no centroid
    (a hole) with no data: so a cell is 1 where its centre is in a polygon and in none of
    its holes, and stays 1 where another polygon covers it. poly_box: min and max northing."""
    buf = np.zeros(max(int(page_table[0, 4]), 1), dtype=np.uint8)
    for p in range(page_table.shape[0]):
        row0 = int(page_table[p, 0])
        north = page_table[p, 1]
        south = page_table[p, 2]
        page_rows = int(page_table[p, 3])
        cols = int(page_table[p, 4])
        # G_setup_plot(-0.5, page.rows - 0.5, -0.5, page.cols - 0.5)
        xconv = ((cols - 0.5) - (-0.5)) / (east - west)
        yconv = ((page_rows - 0.5) - (-0.5)) / (north - south)
        ymax = _ifloor(page_rows - 0.5)
        for q in range(poly_ring0.shape[0]):
            top = -0.5 + yconv * (north - poly_box[q, 1])
            bottom = -0.5 + yconv * (north - poly_box[q, 0])
            if _ifloor(bottom) < 0 or _iceil(top) > ymax:
                continue
            r0 = poly_ring0[q]
            outer = _ring_spans(
                xs, ys, ring_start[r0], ring_stop[r0], west, north, xconv, yconv, ymax
            )
            holes = np.empty((0, 3), dtype=np.int64)
            total = 0
            for r in range(r0 + 1, r0 + poly_nrings[q]):
                s = _ring_spans(
                    xs, ys, ring_start[r], ring_stop[r], west, north, xconv, yconv, ymax
                )
                if total + s.shape[0] > holes.shape[0]:
                    grown = np.empty((2 * (total + s.shape[0]), 3), dtype=np.int64)
                    grown[:total] = holes[:total]
                    holes = grown
                holes[total : total + s.shape[0]] = s
                total += s.shape[0]
            holes = holes[:total]
            if total:
                holes = holes[np.argsort(holes[:, 0], kind="mergesort")]
            _fill(out, row0, cols, buf, outer, holes)


# ---------------------------------------------------------------- merge


@njit(cache=True, nogil=True)
def merge(roads, landcover, lc_null, barrier):
    """In place on roads: a road's class, else no data on a barrier, else the land cover."""
    rows, cols = roads.shape
    for r in range(rows):
        for c in range(cols):
            if roads[r, c] == NULL:
                if barrier[r, c] or lc_null[r, c]:
                    continue
                roads[r, c] = landcover[r, c]


@njit(cache=True, nogil=True)
def find_bridges(merged, road):
    """amBridgeFinder on the merged map, in place on `road` (a road on the cell).

    A road cell is a bridge where, around it, a side and the cell below or above it have no
    data and the corner between them has data: X N / N A, N X / A N, A N / N X, N A / X N.
    Cells beyond the grid have no data, as in r.mapcalc."""
    rows, cols = merged.shape
    for r in range(rows):
        for c in range(cols):
            if not road[r, c]:
                continue
            w = c == 0 or merged[r, c - 1] == NULL
            e = c == cols - 1 or merged[r, c + 1] == NULL
            n = r == 0 or merged[r - 1, c] == NULL
            s = r == rows - 1 or merged[r + 1, c] == NULL
            sw = r < rows - 1 and c > 0 and merged[r + 1, c - 1] != NULL
            se = r < rows - 1 and c < cols - 1 and merged[r + 1, c + 1] != NULL
            ne = r > 0 and c < cols - 1 and merged[r - 1, c + 1] != NULL
            nw = r > 0 and c > 0 and merged[r - 1, c - 1] != NULL
            road[r, c] = (
                (w and sw and s)
                or (e and se and s)
                or (n and ne and e)
                or (w and nw and n)
            )


# ---------------------------------------------------------------- reading and writing


def read_landcover(path):
    """The land cover as r.in.gdal imports it: CELL values and their nulls."""
    with rasterio.open(path) as src:
        if src.crs is not None and src.crs.is_geographic:
            raise NotImplementedError(
                "the in-memory merge does not do latitude-longitude grids"
            )
        dtype = src.dtypes[0]
        if dtype not in ("uint8", "int8", "int16", "uint16", "int32"):
            raise NotImplementedError(
                f"the in-memory merge reads integer land cover, not {dtype}"
            )
        values = src.read(1)
        nodata = src.nodata
        region = grass_region(src.transform, src.height, src.width)
        crs = src.crs
    null = np.zeros(values.shape, dtype=np.bool_)
    if nodata is not None and np.isfinite(nodata):
        # r.in.gdal: value == (GInt32)nodata
        null = values == int(nodata)
    return values, null, region, crs


def _layer(path):
    import pyogrio

    layers = pyogrio.list_layers(path)
    if len(layers) != 1:
        raise ValueError(f"{path}: expected one layer, found {len(layers)}")
    return layers[0][0]


def read_vector(path, columns=()):
    import geopandas as gpd

    return gpd.read_file(path, layer=_layer(path), columns=list(columns))


def _parts(geoms, types):
    """The single parts of the given shapely type ids, and the feature of each: v.in.ogr
    writes each part of a multi-part feature as a feature of its own."""
    parts, index = shapely.get_parts(np.asarray(geoms), return_index=True)
    nested = shapely.get_type_id(parts) == 7
    while nested.any():  # collections inside collections
        inner, j = shapely.get_parts(parts[nested], return_index=True)
        parts = np.concatenate([parts[~nested], inner])
        index = np.concatenate([index[~nested], index[nested][j]])
        nested = shapely.get_type_id(parts) == 7
    keep = np.isin(shapely.get_type_id(parts), types) & ~shapely.is_empty(parts)
    return parts[keep], index[keep]


POINTS, LINES, POLYGONS = (0,), (1,), (3,)


def main_type(geoms):
    """The kind with most features, as the R script reads v.info's counts (which.max takes
    the first of equal counts: points, lines, areas)."""
    counts = [
        (len(_parts(geoms, ids)[0]), name)
        for name, ids in (("point", POINTS), ("line", LINES), ("area", POLYGONS))
    ]
    return max(counts, key=lambda c: c[0])[1]


def line_arrays(geoms, values, dtype):
    """Vertices of every line part, the part of each vertex, and each part's value."""
    parts, index = _parts(geoms, LINES)
    coords, part = shapely.get_coordinates(parts, return_index=True)
    return (
        np.ascontiguousarray(coords[:, 0]),
        np.ascontiguousarray(coords[:, 1]),
        part.astype(np.int64),
        np.asarray(values)[index].astype(dtype),
    )


def polygon_arrays(geoms):
    """Vertices of every ring; each ring's first and last vertex; each polygon's first ring
    (its outer ring, the holes after it) and number of rings; each polygon's min and max
    northing."""
    polys, _ = _parts(geoms, POLYGONS)
    rings, poly = shapely.get_rings(polys, return_index=True)
    coords, ring = shapely.get_coordinates(rings, return_index=True)
    ring_ids = np.arange(len(rings))
    bounds = shapely.bounds(polys).reshape(-1, 4)
    return (
        np.ascontiguousarray(coords[:, 0]),
        np.ascontiguousarray(coords[:, 1]),
        np.searchsorted(ring, ring_ids, side="left").astype(np.int64),
        np.searchsorted(ring, ring_ids, side="right").astype(np.int64),
        np.searchsorted(poly, np.arange(len(polys)), side="left").astype(np.int64),
        np.bincount(poly, minlength=len(polys)).astype(np.int64),
        np.ascontiguousarray(bounds[:, [1, 3]]),
    )


def page_table(region, memory_mb=MEMORY_MB):
    return np.array(list(pages(region, memory_mb)), dtype=np.float64)


def gdal_type(low, high):
    """r.out.gdal's data type and default no-data value for a CELL map with this range
    (raster/r.out.gdal/main.c, set_default_nodata_value). An empty map has no range."""
    if low >= 0 and high <= 255:
        return "uint8", 255 if high < 255 else (0 if low > 0 else 255)
    if low >= 0 and high <= 65535:
        return "uint16", 65535 if high < 65535 else (0 if low > 0 else 65535)
    if low >= -32768 and high <= 32767:
        return "int16", -32768 if low > -32768 else (32767 if high < 32767 else -32768)
    return "int32", NULL if low > NULL else (2147483647 if high < 2147483647 else NULL)


@njit(cache=True, nogil=True)
def _range(merged):
    """Lowest and highest value, and the number of cells with no data."""
    low = np.iinfo(np.int32).max
    high = NULL
    nulls = 0
    for v in merged.ravel():
        if v == NULL:
            nulls += 1
        else:
            low = min(low, v)
            high = max(high, v)
    return low, high, nulls


@njit(cache=True, nogil=True)
def _cast(merged, out, nodata):
    flat = out.ravel()
    for i, v in enumerate(merged.ravel()):
        flat[i] = nodata if v == NULL else v


def write_merged(path, merged, region, crs):
    """r.out.gdal -c -m -f, COMPRESS=LZW: the no-data value is set only if a cell has none."""
    low, high, nulls = _range(merged)
    if nulls == merged.size:
        low = high = float("nan")
    dtype, nodata = gdal_type(low, high)
    out = np.empty(merged.shape, dtype=dtype)
    _cast(merged, out, out.dtype.type(nodata))
    rasters.write_array(path, out, nodata if nulls else None, region.transform, crs)


# ---------------------------------------------------------------- the run


def _roads(path):
    roads = read_vector(path, ["class", "label"])
    missing = {"class", "label"} - set(roads.columns)
    if missing:  # the R script selects both columns
        raise ValueError(f"{path}: no {', '.join(sorted(missing))} column")
    classes = roads["class"]
    if classes.isna().any():  # the R script's v.extract where class=NA fails
        raise ValueError(f"{path}: roads without a class")
    values = classes.to_numpy(dtype=np.float64)
    if not np.array_equal(values, np.trunc(values)):
        # a class written with a decimal point makes v.to.rast write floating point
        raise NotImplementedError("the in-memory merge takes whole road classes")
    if len(values) == 0:
        raise ValueError(f"{path}: no roads")
    return roads.geometry.to_numpy(), values.astype(np.int32)


def _barrier(path, kind):
    geoms = read_vector(path).geometry.to_numpy()
    found = main_type(geoms)
    if found != kind:  # the R script stops: "Please check that ... barrier file is ..."
        raise ValueError(f"{path}: expected {kind}s, found mostly {found}s")
    return geoms


def run(
    lcv,
    roads,
    rivers,
    lakes,
    table,
    name,
    output_dir,
    clean_bridges=False,
    memory_mb=MEMORY_MB,
):
    timings = {}
    t0 = time.perf_counter()
    with open(table):  # the R script reads the category table
        pass
    landcover, lc_null, region, crs = read_landcover(lcv)
    table_pages = page_table(region, memory_mb)
    timings["read land cover"] = time.perf_counter() - t0

    barrier = np.zeros(landcover.shape, dtype=np.uint8)
    t0 = time.perf_counter()
    if rivers is not None:
        geoms = _barrier(rivers, "line")
        xs, ys, part, value = line_arrays(geoms, np.ones(len(geoms)), np.uint8)
        draw_lines(xs, ys, part, value, region.west, region.east, table_pages, barrier)
    timings["rivers"] = time.perf_counter() - t0

    t0 = time.perf_counter()
    if lakes is not None:
        geoms = _barrier(lakes, "area")
        draw_areas(
            *polygon_arrays(geoms), region.west, region.east, table_pages, barrier
        )
    timings["lakes"] = time.perf_counter() - t0

    t0 = time.perf_counter()
    geoms, classes = _roads(roads)
    xs, ys, part, value = line_arrays(geoms, classes, np.int32)
    merged = np.full(landcover.shape, NULL, dtype=np.int32)
    draw_lines(xs, ys, part, value, region.west, region.east, table_pages, merged)
    timings["roads"] = time.perf_counter() - t0

    t0 = time.perf_counter()
    road = merged != NULL
    merge(merged, landcover, lc_null, barrier)
    del landcover, lc_null, barrier
    if clean_bridges:
        find_bridges(merged, road)
        merged[road] = NULL
    timings["merge"] = time.perf_counter() - t0

    t0 = time.perf_counter()
    os.makedirs(output_dir, exist_ok=True)
    write_merged(
        os.path.join(output_dir, f"{name}_merged_landcover.tif"), merged, region, crs
    )
    timings["write"] = time.perf_counter() - t0
    return {"cells": merged.size, "pages": len(table_pages), "timings": timings}


def _path(value):
    if value is None:
        return None
    value = value.replace("\\", "/")  # clean_filepath
    return None if value == "null" else value


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    p.add_argument("--lcv", required=True)
    p.add_argument("--roads", required=True)
    p.add_argument("--b1", required=True)
    p.add_argument("--b2")
    p.add_argument("--table", required=True)
    p.add_argument("--name", required=True)
    p.add_argument("--output_dir", default=".")
    p.add_argument("--clean-bridges", action="store_true")
    p.add_argument("--debug_print", action="store_true")
    p.add_argument("--debug-store", action="store_true")
    a = p.parse_args(argv)
    print(
        run(
            _path(a.lcv),
            _path(a.roads),
            _path(a.b1),
            _path(a.b2),
            _path(a.table),
            a.name,
            _path(a.output_dir),
            a.clean_bridges,
        )
    )


if __name__ == "__main__":
    main()
