# show_grid_map.py
# Reads "grid_043.geojson" and displays it on a Leaflet map (folium). Saves map to grid_043_map.html and opens it.

import os
import json
import webbrowser

try:
    import folium
except ImportError:
    raise SystemExit("The 'folium' package is required but not installed. Install it with: pip install folium")

try:
    import geopandas as gpd
except ImportError:
    gpd = None

GEOJSON_PATH = "00_data/grid_043.geojson"
if not os.path.exists(GEOJSON_PATH):
    raise SystemExit(f"{GEOJSON_PATH} not found in the current directory")

# Load GeoJSON (use geopandas if available to compute a good center)
if gpd:
    # read file
    gdf = gpd.read_file(GEOJSON_PATH)

    # geopandas/pandas can leave Timestamp objects in properties which
    # the stdlib json encoder can't serialize. Convert any datetime-like
    # columns to ISO strings first so to_json() produces pure JSON types.
    try:
        import pandas as pd
        for col in gdf.columns:
            if pd.api.types.is_datetime64_any_dtype(gdf[col]) or pd.api.types.is_datetime64tz_dtype(gdf[col]):
                gdf[col] = gdf[col].astype(str)
    except Exception:
        # if pandas isn't available for some reason, fall back and hope
        # there are no datetime properties
        pass

    # compute reasonable center for the map
    try:
        center_geom = gdf.unary_union
    except Exception:
        # older/newer geopandas may expose geometry differently
        center_geom = gdf.geometry.unary_union
    center = [center_geom.centroid.y, center_geom.centroid.x]

    # get a Python dict (not a JSON string) so folium accepts it directly
    geojson_data = json.loads(gdf.to_json())
else:
    with open(GEOJSON_PATH, "r", encoding="utf-8") as fh:
        geojson_data = json.load(fh)
    # approximate center from feature coordinates (works for Point/Polygon/Multi*)
    xs, ys = [], []
    def collect_coords(obj):
        if obj is None:
            return
        t = obj.get("type")
        c = obj.get("coordinates")
        if t == "Point":
            xs.append(c[0]); ys.append(c[1]); return
        # flatten nested coordinate lists
        def walk(coords):
            if isinstance(coords[0], (int, float)):
                xs.append(coords[0]); ys.append(coords[1])
            else:
                for item in coords:
                    walk(item)
        walk(c)
    for feat in geojson_data.get("features", []):
        collect_coords(feat.get("geometry", {}))
    if xs and ys:
        center = [sum(ys) / len(ys), sum(xs) / len(xs)]
    else:
        center = [0, 0]

# Create map with no default tiles, then add a satellite base layer (Esri WorldImagery)
# as the default and keep CartoDB as an alternate layer.
m = folium.Map(location=center, tiles=None, zoom_start=10)

# Esri WorldImagery (satellite) as the default visible base layer
folium.TileLayer(
    tiles="https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}",
    attr="Esri",
    name="Esri WorldImagery",
    overlay=False,
    control=True,
    show=True,
).add_to(m)

# Keep CartoDB Positron as an alternate (lighter) basemap
folium.TileLayer(
    tiles="CartoDB positron",
    name="CartoDB Positron",
    overlay=False,
    control=True,
    show=False,
).add_to(m)

folium.GeoJson(
    geojson_data,
    name="grid_043",
    style_function=lambda f: {
        "color": "#FF0000",
        "weight": 2,
        "fillColor": "#FF0000",
        "fillOpacity": 0.0
    }
).add_to(m)

folium.LayerControl().add_to(m)

OUTFILE = "grid_043_map.html"
m.save(OUTFILE)
webbrowser.open("file://" + os.path.abspath(OUTFILE))