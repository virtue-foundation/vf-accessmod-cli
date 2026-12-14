"""The in-memory land cover merge against what mergeLandCover.R does through GRASS.

GRASS cannot run here, so the expected grids are built from the GRASS 8.4.2 sources the
module follows (each test says which rule it pins), and two tests check the drawing against
plain geometry: for a line that meets no cell corner, `v.to.rast -d` draws every cell the
line passes through; for a polygon, `v.to.rast` fills every cell whose centre lies inside it.
Skipped where numba, rasterio, geopandas are not installed."""

import pytest

np = pytest.importorskip("numpy")
pytest.importorskip("numba")
rasterio = pytest.importorskip("rasterio")
gpd = pytest.importorskip("geopandas")
shapely = pytest.importorskip("shapely")
from_origin = pytest.importorskip("rasterio.transform").from_origin
Affine = pytest.importorskip("rasterio.transform").Affine
landcover = pytest.importorskip("native.landcover")

RES = 10.0
NORTH = 1000.0
NULL = landcover.NULL


def _region(rows, cols):
    return landcover.grass_region(from_origin(0.0, NORTH, RES, RES), rows, cols)


def _xy(col, row):
    """World coordinates of a point given in cell units (0, 0 is the grid's north-west)."""
    return col * RES, NORTH - row * RES


def _lines(
    segments, rows, cols, memory_mb=landcover.MEMORY_MB, values=None, dtype=np.uint8
):
    """Each segment ((col, row), (col, row)) drawn as a line of its own."""
    region = _region(rows, cols)
    xs, ys, part = [], [], []
    for i, (a, b) in enumerate(segments):
        for p in (a, b):
            x, y = _xy(*p)
            xs.append(x)
            ys.append(y)
            part.append(i)
    values = np.ones(len(segments)) if values is None else np.asarray(values)
    fill = NULL if dtype == np.int32 else 0
    out = np.full((rows, cols), fill, dtype=dtype)
    landcover.draw_lines(
        np.array(xs),
        np.array(ys),
        np.array(part, dtype=np.int64),
        values.astype(dtype),
        region.west,
        region.east,
        landcover.page_table(region, memory_mb),
        out,
    )
    return out


def _areas(polygons, rows, cols, memory_mb=landcover.MEMORY_MB):
    region = _region(rows, cols)
    out = np.zeros((rows, cols), dtype=np.uint8)
    landcover.draw_areas(
        *landcover.polygon_arrays(np.array(polygons, dtype=object)),
        region.west,
        region.east,
        landcover.page_table(region, memory_mb),
        out,
    )
    return out


def _polygon(outer, *holes):
    """A polygon from rings given in cell units."""
    return shapely.Polygon(
        [_xy(*p) for p in outer], [[_xy(*p) for p in h] for h in holes]
    )


def _box(c0, r0, c1, r1):
    return [(c0, r0), (c1, r0), (c1, r1), (c0, r1)]


# ---------------------------------------------------------------- the grid


def test_grid_is_the_land_cover_as_grass_keeps_it():
    # r.in.gdal takes north, west and the resolutions from the file; GRASS writes the edges
    # with eight decimals and computes the resolution again from them (G_adjust_Cell_head)
    t = Affine(
        30.000000001, 0.0, 500000.123456789, 0.0, -30.000000001, 4000000.987654321
    )
    region = landcover.grass_region(t, 100, 200)
    assert region.north == 4000000.98765432
    assert region.west == 500000.12345679
    assert region.south == 3997000.98765422
    assert region.east == 506000.12345699
    assert region.ns_res == (4000000.98765432 - 3997000.98765422) / 100
    assert region.ew_res == (506000.12345699 - 500000.12345679) / 200
    assert region.transform == Affine(
        region.ew_res, 0.0, region.west, 0.0, -region.ns_res, region.north
    )


def test_pages_are_those_of_v_to_rast():
    # 300 MB of rows, each cell costing 5 bytes (a CELL and its null flag)
    region = _region(2000, 100_000)
    pages = list(landcover.pages(region))
    assert [p[0] for p in pages] == [0, 629, 1258, 1887]
    assert [p[3] for p in pages] == [629, 629, 629, 113]
    assert [p[1] for p in pages] == [NORTH - r * RES for r in (0, 629, 1258, 1887)]
    assert all(p[4] == 100_000 for p in pages)
    assert len(list(landcover.pages(_region(500, 1000)))) == 1


# ---------------------------------------------------------------- lines (v.to.rast -d)


def test_level_and_upright_lines():
    out = _lines([((0.5, 1.5), (3.5, 1.5)), ((5.5, 0.2), (5.5, 3.7))], 5, 7)
    expected = np.zeros((5, 7), dtype=np.uint8)
    expected[1, 0:4] = 1
    expected[0:4, 5] = 1
    assert np.array_equal(out, expected)


def test_a_line_through_cell_corners_takes_the_cells_east_of_them():
    # dense_line(): at a corner the column steps first, then the row, in the same column
    out = _lines([((0.5, 0.5), (2.5, 2.5))], 3, 3)
    assert out.tolist() == [[1, 1, 0], [0, 1, 1], [0, 0, 1]]


def test_a_line_meeting_no_corner_takes_every_cell_it_crosses():
    rng = np.random.default_rng(7)
    rows, cols = 20, 30
    boxes = np.array(
        [
            [
                shapely.box(
                    c * RES, NORTH - (r + 1) * RES, (c + 1) * RES, NORTH - r * RES
                )
                for c in range(cols)
            ]
            for r in range(rows)
        ]
    )
    for _ in range(200):
        a = (rng.uniform(0, cols), rng.uniform(0, rows))
        b = (rng.uniform(0, cols), rng.uniform(0, rows))
        line = shapely.LineString([_xy(*a), _xy(*b)])
        expected = shapely.intersects(boxes, line).astype(np.uint8)
        assert np.array_equal(_lines([(a, b)], rows, cols), expected), (a, b)


def test_a_line_less_than_a_cell_beyond_the_top_or_left_edge_is_drawn_inside():
    # C's (int) truncates towards zero: row -0.5 becomes row 0, column -0.7 column 0
    out = _lines(
        [
            ((0.5, -0.5), (3.5, -0.5)),
            ((0.5, -1.5), (3.5, -1.5)),
            ((-0.7, 2.5), (-0.7, 3.5)),
        ],
        5,
        5,
    )
    expected = np.zeros((5, 5), dtype=np.uint8)
    expected[0, 0:4] = 1
    expected[2:4, 0] = 1
    assert np.array_equal(out, expected)


def test_a_line_on_the_last_row_of_a_page_is_also_drawn_on_the_next():
    # pages of two rows: on the second page the line lies at row -0.5, truncated to 0
    two_rows = 2.5 * 10 * 5 / (1 << 20)
    assert [p[3] for p in landcover.pages(_region(6, 10), two_rows)] == [2, 2, 2]
    out = _lines([((0.5, 1.5), (3.5, 1.5))], 6, 10, memory_mb=two_rows)
    expected = np.zeros((6, 10), dtype=np.uint8)
    expected[1:3, 0:4] = 1
    assert np.array_equal(out, expected)
    assert np.array_equal(_lines([((0.5, 1.5), (3.5, 1.5))], 6, 10)[1:3].sum(1), [4, 0])


def test_the_highest_road_class_wins_where_roads_meet():
    # r.patch of one raster per class, highest class first
    out = _lines(
        [((0.5, 2.5), (4.5, 2.5)), ((2.5, 0.5), (2.5, 4.5))],
        5,
        5,
        values=[1003, 1001],
        dtype=np.int32,
    )
    assert out[2, 2] == 1003
    assert out[0, 2] == 1001 and out[2, 0] == 1003 and out[0, 0] == NULL


def test_repeated_vertices_draw_nothing_more():
    # Vect_line_prune: a line of one repeated point is no line
    assert not _lines([((1.5, 1.5), (1.5, 1.5))], 3, 3).any()


# ---------------------------------------------------------------- areas (v.to.rast)


def test_a_polygon_fills_the_cells_whose_centre_lies_inside():
    rng = np.random.default_rng(11)
    rows, cols = 25, 25
    cr, cc = np.mgrid[0:rows, 0:cols]
    cx, cy = _xy(cc + 0.5, cr + 0.5)
    for _ in range(50):
        n = rng.integers(3, 12)
        angles = np.sort(rng.uniform(0, 2 * np.pi, n))
        radius = rng.uniform(2, 12, n)
        centre = rng.uniform(5, 20, 2)
        ring = [
            (centre[0] + r * np.cos(t), centre[1] + r * np.sin(t))
            for t, r in zip(angles, radius)
        ]
        polygon = _polygon(ring)
        expected = shapely.contains_xy(polygon, cx, cy).astype(np.uint8)
        assert np.array_equal(_areas([polygon], rows, cols), expected)


def test_a_polygon_takes_its_northern_edge_row_and_both_side_columns():
    # corners on cell centres: edge() leaves out the row an edge ends on (the southern one),
    # row_solid_fill() takes the columns from ceil(x1) to floor(x2)
    out = _areas([_polygon(_box(1.5, 1.5, 3.5, 3.5))], 5, 5)
    expected = np.zeros((5, 5), dtype=np.uint8)
    expected[1:3, 1:4] = 1
    assert np.array_equal(out, expected)


def test_holes_are_no_data_and_a_polygon_inside_a_hole_is_filled():
    # GRASS fills the largest area first and an area with no centroid (a hole) with no data
    lake = _polygon(_box(0, 0, 9, 9), _box(2, 2, 7, 7))
    island_lake = _polygon(_box(4, 4, 5, 5))
    expected = np.zeros((10, 10), dtype=np.uint8)
    expected[0:9, 0:9] = 1
    expected[2:7, 2:7] = 0
    expected[4, 4] = 1
    assert np.array_equal(_areas([lake, island_lake], 10, 10), expected)
    assert np.array_equal(_areas([island_lake, lake], 10, 10), expected)


def test_a_polygon_over_another_ones_hole_fills_it():
    # v.in.ogr breaks overlapping polygons into areas; the part of the hole the second
    # polygon covers is an area with a centroid
    lake = _polygon(_box(0, 0, 9, 9), _box(2, 2, 7, 7))
    over = _polygon(_box(5, 3, 8, 6))
    out = _areas([lake, over], 10, 10)
    assert out[3:6, 5:8].all() and not out[3:6, 2:5].any()


def test_pages_do_not_change_a_filled_polygon():
    two_rows = 2.5 * 10 * 5 / (1 << 20)
    lake = _polygon(_box(0.3, 0.6, 8.2, 8.7), _box(2.4, 2.2, 6.6, 5.1))
    assert np.array_equal(_areas([lake], 10, 10, two_rows), _areas([lake], 10, 10))


# ---------------------------------------------------------------- merge and bridges


def test_merge_roads_over_barriers_barriers_out_of_the_land_cover():
    roads = np.array([[NULL, 1001, NULL, NULL]], dtype=np.int32)
    lcv = np.array([[2, 2, 2, 0]], dtype=np.uint8)
    lcv_null = lcv == 0
    barrier = np.array([[1, 1, 0, 0]], dtype=np.uint8)
    landcover.merge(roads, lcv, lcv_null, barrier)
    assert roads.tolist() == [[NULL, 1001, 2, NULL]]
    roads = np.array([[1002]], dtype=np.int32)
    landcover.merge(
        roads, np.array([[0]], np.uint8), np.array([[True]]), np.zeros((1, 1), np.uint8)
    )
    assert roads.tolist() == [[1002]]  # a road on the land cover's no data stays


def _bridges(merged_rows, road_rows):
    """X a road cell, A a cell with data, . no data; returns the road cells found bridges."""
    merged = np.array(
        [[NULL if ch == "." else 1 for ch in row] for row in merged_rows],
        dtype=np.int32,
    )
    road = np.array([[ch == "X" for ch in row] for row in road_rows])
    landcover.find_bridges(merged, road)
    return [(int(r), int(c)) for r, c in zip(*np.nonzero(road))]


@pytest.mark.parametrize(
    "rows",
    [
        ["X.", ".A"],  # X N / N A
        [".X", "A."],  # N X / A N
        ["A.", ".X"],  # A N / N X
        [".A", "X."],  # N A / X N
    ],
)
def test_bridges_are_road_cells_joined_only_by_a_corner(rows):
    # amBridgeFinder's four patterns (cells beyond the grid have no data)
    x = next(
        (r, c) for r, row in enumerate(rows) for c, ch in enumerate(row) if ch == "X"
    )
    assert _bridges(rows, rows) == [x]


def test_bridges_read_the_four_written_conditions():
    # isnull(W) && !isnull(SW) && isnull(S)
    assert _bridges(["...", ".X.", "A.."], ["...", ".X.", "..."]) == [(1, 1)]
    # isnull(E) && !isnull(SE) && isnull(S)
    assert _bridges(["...", ".X.", "..A"], ["...", ".X.", "..."]) == [(1, 1)]
    # isnull(N) && !isnull(NE) && isnull(E)
    assert _bridges(["..A", ".X.", "..."], ["...", ".X.", "..."]) == [(1, 1)]
    # isnull(W) && !isnull(NW) && isnull(N)
    assert _bridges(["A..", ".X.", "..."], ["...", ".X.", "..."]) == [(1, 1)]
    # a road with data on the side next to the corner is no bridge, a cell with no road neither
    assert _bridges(["A..", "AX.", "..."], ["...", ".X.", "..."]) == []
    assert _bridges(["...", ".XA", "..A"], ["...", ".X.", "..."]) == []
    assert _bridges(["A..", ".A.", "..."], ["...", "...", "..."]) == []
    # beyond the grid is no data, so a corner there is no link
    assert _bridges(["X.", ".."], ["X.", ".."]) == []


# ---------------------------------------------------------------- the file


@pytest.mark.parametrize(
    "low, high, dtype, nodata",
    [
        (1, 11, "uint8", 255),
        (0, 255, "uint8", 255),  # r.out.gdal -f writes it although 255 is a value
        (1, 255, "uint8", 0),
        (1, 1018, "uint16", 65535),
        (1, 65535, "uint16", 0),
        (-1, 5, "int16", -32768),
        (0, 70_000, "int32", NULL),
        (float("nan"), float("nan"), "int32", NULL),
    ],
)
def test_file_type_and_no_data_are_r_out_gdal_s(low, high, dtype, nodata):
    assert landcover.gdal_type(low, high) == (dtype, nodata)


def test_no_data_value_only_where_a_cell_has_none(tmp_path):
    region = _region(2, 2)
    full = np.array([[1, 2], [3, 1001]], dtype=np.int32)
    landcover.write_merged(str(tmp_path / "a.tif"), full, region, None)
    holed = full.copy()
    holed[0, 0] = NULL
    landcover.write_merged(str(tmp_path / "b.tif"), holed, region, None)
    with rasterio.open(tmp_path / "a.tif") as a, rasterio.open(tmp_path / "b.tif") as b:
        assert a.nodata is None and a.dtypes[0] == "uint16"
        assert b.nodata == 65535 and b.read(1)[0, 0] == 65535
        assert a.profile["compress"] == "lzw"
        assert a.transform == region.transform


# ---------------------------------------------------------------- the whole run


@pytest.fixture
def inputs(tmp_path):
    """A 10 x 12 land cover (no data in its last column), a river along row 4, a lake over
    rows 5 to 8 and columns 1 to 9 with a one-cell hole at (6, 7), and roads: class 1001
    along row 2, class 1005 down column 3 across the river and the lake, class 1003 from
    row 3 into the river at column 1, where the river and the lake leave it joined to the
    land only by a corner (a bridge), and class 1002 crossing the river on a diagonal."""
    rows, cols = 10, 12
    lcv = np.full((rows, cols), 5, dtype=np.uint8)
    lcv[:, 11] = 0
    lcv[0, 0] = 2
    crs = "EPSG:32630"
    with rasterio.open(
        tmp_path / "lcv.tif",
        "w",
        driver="GTiff",
        height=rows,
        width=cols,
        count=1,
        dtype="uint8",
        nodata=0,
        crs=crs,
        transform=from_origin(0.0, NORTH, RES, RES),
    ) as dst:
        dst.write(lcv, 1)

    def line(*pts):
        return shapely.LineString([_xy(*p) for p in pts])

    gpd.GeoDataFrame(geometry=[line((0.2, 4.5), (11.8, 4.5))], crs=crs).to_file(
        tmp_path / "rivers.gpkg"
    )
    gpd.GeoDataFrame(
        geometry=[_polygon(_box(1, 5, 10, 9), _box(7, 6, 8, 7))], crs=crs
    ).to_file(tmp_path / "lakes.gpkg")
    gpd.GeoDataFrame(
        {
            "class": [1001, 1005, 1003, 1002],
            "label": ["roads_01", "roads_05", "roads_03", "roads_02"],
        },
        geometry=[
            line((0.5, 2.5), (10.5, 2.5)),
            line((3.5, 0.5), (3.5, 9.5)),
            line((1.5, 3.2), (1.5, 4.6)),
            line((8.5, 3.5), (9.5, 4.5), (10.5, 5.5)),
        ],
        crs=crs,
    ).to_file(tmp_path / "roads.gpkg")
    (tmp_path / "key.csv").write_text("class,label\n5,Grass\n")
    return tmp_path, lcv


def _expected(lcv, barriers=True, bridges=True):
    """The merge built by hand from the stack mergeLandCover.R patches (-1: no data)."""
    out = lcv.astype(np.int64)
    out[lcv == 0] = -1
    if barriers:
        out[4, :] = -1
        out[5:9, 1:10] = -1
        out[6, 7] = 5
    out[2, 0:11] = 1001
    out[3:5, 1] = 1003
    out[0:10, 3] = 1005
    # the diagonal goes through cell corners: in each row the cells east of them
    for r, c in ((3, 8), (3, 9), (4, 9), (4, 10), (5, 10)):
        out[r, c] = 1002
    if barriers and bridges:
        out[4, 1] = -1  # no data west and south of it, land at the south-west corner
    return out


def _read(path):
    with rasterio.open(path) as src:
        a = src.read(1).astype(np.int64)
        if src.nodata is not None:
            a[a == src.nodata] = -1
        return a, src


def _args(d, *more, rivers="rivers.gpkg", lakes="lakes.gpkg"):
    return [
        "--lcv", str(d / "lcv.tif"),
        "--roads", str(d / "roads.gpkg"),
        "--b1", str(d / rivers) if rivers != "null" else "null",
        "--b2", str(d / lakes) if lakes != "null" else "null",
        "--table", str(d / "key.csv"),
        "--name", "T",
        "--output_dir", str(d / "out"),
        "--debug_print",
        *more,
    ]  # fmt: skip


def test_the_whole_merge(inputs):
    d, lcv = inputs
    landcover.main(_args(d, "--clean-bridges"))
    merged, src = _read(d / "out" / "T_merged_landcover.tif")
    assert merged.tolist() == _expected(lcv).tolist()
    assert src.dtypes[0] == "uint16" and src.nodata == 65535
    assert src.crs.to_epsg() == 32630
    assert src.transform == _region(10, 12).transform


def test_bridges_stay_without_the_option(inputs):
    d, lcv = inputs
    landcover.main(_args(d))
    merged, _ = _read(d / "out" / "T_merged_landcover.tif")
    assert merged.tolist() == _expected(lcv, bridges=False).tolist()


def test_skipped_rivers_and_lakes(inputs):
    d, lcv = inputs
    landcover.main(_args(d, "--clean-bridges", rivers="null", lakes="null"))
    merged, _ = _read(d / "out" / "T_merged_landcover.tif")
    assert merged.tolist() == _expected(lcv, barriers=False).tolist()


def test_wrong_inputs_are_refused(inputs):
    d, _ = inputs
    with pytest.raises(ValueError, match="lines"):
        landcover.run(
            str(d / "lcv.tif"),
            str(d / "roads.gpkg"),
            str(d / "lakes.gpkg"),
            None,
            str(d / "key.csv"),
            "T",
            str(d / "out"),
        )
    with pytest.raises(ValueError, match="areas"):
        landcover.run(
            str(d / "lcv.tif"),
            str(d / "roads.gpkg"),
            None,
            str(d / "rivers.gpkg"),
            str(d / "key.csv"),
            "T",
            str(d / "out"),
        )
