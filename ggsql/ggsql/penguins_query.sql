-- The query shown on the graphic (ggsql 0.6.0 syntax, per ggsql.org)
SELECT species, bill_len, bill_dep
FROM ggsql:penguins
WHERE bill_len IS NOT NULL
VISUALISE bill_len AS x, bill_dep AS y, species AS color
DRAW point
DRAW smooth
TITLE main => 'Bigger bills, by species'
