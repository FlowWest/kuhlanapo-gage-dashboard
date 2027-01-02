# Map layers

The page's map layers, the single source for the public view. They come from the existing map app, [FlowWest/kuulanapo-restoration-map](https://github.com/FlowWest/kuulanapo-restoration-map) (`src/data/`, commit `a75985215eacc6c52e0930648ac47e0d1a00fb3e`), through `scripts/prepare_site_geo.R`, which keeps the geometry and a name, gives gages and piezometers the project's short codes, and rounds coordinates to 6 decimals.

| File | Contents |
|---|---|
| `boundary.geojson` | project boundary (from `project_boundary.json`) |
| `streams.geojson` | stream lines, named: Manning Creek Mainstem, Manning Creek West Branch, Secondary Channel, Dredged Canal, Historical Channel (from `stream_lines.json`) |
| `gages.geojson` | the 3 streamgages, MC-01 to MC-03; the locations are approximate (from `stage_gage_locations_approx.json`) |
| `piezometers.geojson` | the 10 surveyed piezometers, PZ-A1 to PZ-C3 (from `piezometer_locations_2025dec.json`) |

Edit these files only by re-running the script on a newer copy of the map app's data, or by deliberate change here once the map app is retired. Colours and labels come from the extracts' metadata (`global.R`), not from these files.
