#!/usr/bin/env bash
# Convert a SCENE/Connect E57 export to LAS 1.4 LAZ in the project CRS (requires PDAL)
# Usage: ./e57_to_laz.sh input.e57 output.laz
pdal translate "$1" "$2" --writers.las.minor_version=4 --writers.las.a_srs="EPSG:3157+6647"
