# geo

Features, polygons, shapefiles, topology and TopoJSON.

```sh
scm install geo       # needs dabscm 3.0.0
```

The tutorial is [docs/scm-geo.md](docs/scm-geo.md).

## (scm geo)

### Overview

`(scm geo)` is the base of the geo libraries: features (a geometry with
properties), polygon rings and the planar geometry done on them. Coordinates
are plain numbers in any planar system (metres in a national grid, say);
nothing is projected.

- A **feature** is made with `make-feature` from an alist of properties
  (string keys, as `(scm json simple)` uses) and a geometry.
- A **geometry** is a tagged list: `(polygon ring ...)`, `(polyline path ...)`
  or `(multipoint point ...)`, made with `make-polygon`, `make-polyline` and
  `make-multipoint`.
- A **ring** or path is a flat vector of coordinates `#(x0 y0 x1 y1 ...)`; a
  ring is closed, its last point equal to its first. A polygon's rings may come
  in any order and orientation: the area inside an odd number of them is the
  polygon. `rings->polygons` sorts them into outer rings and holes.

### Common uses

```scheme
(import (scm geo))

(define ring #(0 0 4 0 4 4 0 4 0 0))
(ring-area ring)                        ;; => 16.0, positive: counter-clockwise
(point-in-ring? 1 1 ring)               ;; => #t
(path-simplify #(0 0 1 0.1 2 0) 0.5)    ;; => #(0 0 2 0), Douglas-Peucker
(polygon-inner-point (list ring))       ;; => #(2.0 2.0), a label point
```

`features->geojson` and `geojson->features` convert to and from GeoJSON in
the representation of `(scm json simple)`. Shapefiles are read with
`(scm geo shapefile)`, overlays and dissolves are done with
`(scm geo topology)`, and `(scm geo topojson)` writes the result.

## (scm geo shapefile)

### Overview

`(scm geo shapefile)` reads ESRI shapefiles into the features of `(scm geo)`:
the geometry from the `.shp` file, the attributes from the dBASE table in the
`.dbf` file, decoded as UTF-8 or Latin-1 as the `.cpg` file says. Polygons,
polylines and points are read, with or without Z and M values (which are
dropped).

### Common uses

```scheme
(import (scm geo) (scm geo shapefile))

(define cantons (read-shapefile "cantons.shp"))
(map (lambda (f) (feature-ref f "NAME")) cantons)   ;; => ("Zürich" ...)
```

`shapefile->features` takes the files' contents as bytevectors instead, so a
shapefile can be read straight out of a ZIP archive with `(scm zip)`:

```scheme
(call-with-input-zip "boundaries.zip"
  (lambda (z)
    (shapefile->features (zip-read-entry-bytevector z "cantons.shp")
                         (zip-read-entry-bytevector z "cantons.dbf")
                         'utf-8)))
```

## (scm geo topojson)

### Overview

`(scm geo topojson)` reads TopoJSON (`topojson->features`, one layer at a
time, `topojson-layers` for their names) and writes polygon features as a
TopoJSON topology: every
border shared by two rings, in one layer or across layers, is stored once as
an arc that both rings refer to. Borders are matched by exactly equal
coordinates, as `(scm geo topology)` produces them.

Options:

- `(simplify . tolerance)`: Douglas-Peucker on each arc. A shared arc is
  simplified once for both sides, so neighbours stay gap-free; rings that
  would collapse keep enough points to remain polygons.
- `(quantization . n)`: integer coordinates on an n by n grid, delta-encoded,
  with a `transform`.
- `(thresholds . name)` and `(threshold-scale . factor)`: a member with each
  point's Douglas-Peucker removal threshold, so a reader can simplify further
  to any tolerance in one pass.

### Common uses

```scheme
(import (scm json simple) (scm geo topojson))

(call-with-output-file "cantons.topo.json"
  (lambda (p)
    (write-string
     (json->string
      (features->topojson (list (cons "cantons" cantons))
                          '((simplify . 20) (quantization . 100000))))
     p)))
```

## (scm geo topology)

### Overview

`(scm geo topology)` builds the planar graph of one or more layers of polygon
features: every ring is cut at every crossing and wherever a vertex of another
ring touches it, edges that coincide are stored once, and the faces the edges
enclose are found. Each face knows which features cover it, from whichever
layer.

Most polygon operations are then a matter of giving each face a key and
tracing the borders between faces of different keys with
`planar-graph-dissolve`:

| Operation | Key of a face |
|---|---|
| dissolve by an attribute | the attribute of the feature covering it |
| overlay (union) of two layers | the pair of features covering it |
| clip | a key only where the clipping layer covers it |
| clean overlaps | one of the features covering it |

`planar-graph-merge-faces!` gives faces (gaps, slivers, overlaps) to the
neighbour they share the longest border with. Faces with the same key merge;
faces with different keys share their borders vertex for vertex, so the
result has no gaps or overlaps and `(scm geo topojson)` stores each border
once.

### Common uses

```scheme
(import (scm geo) (scm geo topology))

;; municipalities dissolved into cantons
(define g (make-planar-graph (list municipalities)))
(planar-graph-dissolve g
  (lambda (face)
    (let ((fs (planar-graph-face-features g face)))
      (and (pair? fs) (feature-ref (car fs) "canton")))))
;; => ((1 . rings) (2 . rings) ...)
```

`make-planar-graph` takes `'((snap . distance))` to merge vertices closer
than that, and `'((progress . #t))` to report its steps on large inputs.
