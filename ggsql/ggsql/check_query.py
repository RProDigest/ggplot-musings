# Runs the graphic's query in ggsql (Python package) and saves ggsql's own render.
# pip install ggsql vl-convert-python palmerpenguins
# ggsql 0.5.x uses LABEL title => ...; 0.6.0 renamed it to TITLE main => ...
import importlib.metadata as md, ggsql, vl_convert as vlc
from palmerpenguins import load_penguins

load_penguins().rename(columns={"bill_length_mm": "bill_len", "bill_depth_mm": "bill_dep"}) \
    .to_csv("penguins.csv", index=False)
v = md.version("ggsql")
title = ("LABEL title => 'Bigger bills, by species'" if v.startswith("0.5")
         else "TITLE main => 'Bigger bills, by species'")
q = f"""SELECT species, bill_len, bill_dep
FROM 'penguins.csv'
WHERE bill_len IS NOT NULL
VISUALISE bill_len AS x, bill_dep AS y, species AS color
DRAW point
DRAW smooth
{title}"""
spec = ggsql.DuckDBReader("duckdb://memory").execute(q)
png = vlc.vegalite_to_png(ggsql.VegaLiteWriter().render(spec), scale=2)
open("ggsql_actual_output.png", "wb").write(png)
print("ggsql", v, "rendered", spec.layer_count(), "layers -> ggsql_actual_output.png")
