# sml-geo

[![CI](https://github.com/sjqtentacles/sml-geo/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-geo/actions/workflows/ci.yml)

GeoJSON (RFC 7946) typed geometry model for Standard ML: a full abstract
syntax tree mirroring the spec's geometry and feature hierarchy, a parser
that validates JSON values against the GeoJSON grammar, a canonical
serializer, and bounding-box computation.

Part of the `sjqtentacles` monorepo of SML libraries. It depends on
[`sml-json`](https://github.com/sjqtentacles/sml-json) (vendored, which in
turn vendors `sml-parsec`) for the JSON value tree and parser.

## Features

- **Full GeoJSON ADT** -- all seven geometry types (Point, MultiPoint,
  LineString, MultiLineString, Polygon, MultiPolygon, GeometryCollection),
  features with optional geometry and JSON properties, and feature
  collections.
- **Parser** -- `GeoJsonParser.fromJson : Json.json -> t result` validates
  `type` discriminants, coordinate array shapes, and required members,
  returning `Err msg` on any structural violation.
- **Serializer** -- `GeoJsonSerializer.toJson : t -> Json.json` produces a
  JSON value in canonical member order (`type` first, then `coordinates` /
  `geometries`, then `properties` / `features`).
- **Bounding box** -- `GeoJsonBbox.bbox : geometry -> real * real * real * real`
  computes `(minLon, minLat, maxLon, maxLat)`, the four-number form of
  RFC 7946 section 5. `GeometryCollection` boxes are the union of members.
  It raises `Fail` when the geometry has no positions; `GeoJson.bboxOpt`
  returns `NONE` instead. `bboxOf` covers features and collections, `bbox3`
  gives the six-number form with altitude, and `bboxWrapped` gives the
  narrowest box for data that crosses the antimeridian (section 5.2). It
  looks at vertices only, so keep to `bbox` for lines and polygons with
  edges longer than 180 degrees of longitude.
- **Text in and out** -- `GeoJson.fromString` parses GeoJSON text;
  `toString`, `toStringIndent` and `toStringPrec` write it. Numbers are
  written as the shortest decimal that reads back as the same double
  (`37.7749`, not `3.7774900000000002e1`), computed in exact integer
  arithmetic so the text is the same under both compilers.
- **Located errors** -- `fromJsonE` and `fromStringE` report the JSON
  Pointer of the offending value, such as
  `/features/3/geometry/coordinates/0/1: expected a number`.
- **Equality and traversal** -- `eqGeometry`, `eq`, `eqJson`,
  `geometryType`, `positions`, `foldPositions`, `mapPositions`,
  `mapGeometry`.
- **Validation** -- `validate` reports what the parser leaves to the caller:
  lines and rings that are too short, open rings, ring winding, coordinates
  out of range or not finite, positions of the wrong length, nested
  collections, and properties that are not an object. `rewind` applies the
  right-hand rule of section 3.1.6. Winding is decided by the exact sign of
  the ring's area, so rings of a few centimetres and thin slivers are judged
  correctly. Collections nested inside 16 others are reported but not looked
  into.
- **Extra members** -- `GeoJsonDoc` is a parallel tree that keeps what
  `GeoJson` drops: the `bbox` member, foreign members (section 6.1), and
  whether a feature id was a string or a number. Its `validate` also checks
  the length of each `bbox` and reports members that section 7.1 reserves
  for other types. Coordinates and bbox numbers are doubles here too (see
  the limits below).

`GeoJsonParser`, `GeoJsonSerializer` and `GeoJsonBbox` are other names for
the one structure `GeoJson`.

## Status

Working and tested. The parser, serializer, and bbox cover all geometry
types, features, and feature collections. The suite checks every geometry
type with exact values, every parser error by message and path, and
round trips over generated documents.

Known limits, kept for compatibility:

- `GeoJson.fromJson` stores a numeric feature id as text (`-7` becomes
  `"-7"`), so `toJson` writes it back as a string. Use `GeoJsonDoc` to keep
  the number.
- `GeoJson.fromJson` accepts any JSON value as `properties`; `validate`
  reports one that is neither an object nor null.
- Coordinates and `bbox` numbers are doubles, in `GeoJson` and in
  `GeoJsonDoc`. Digits beyond a double's precision are lost
  (`9007199254740993` is written back as `9007199254740992.0`), and whole
  numbers come back with a fraction (`5` as `5.0`). Whole numbers in
  properties, foreign members and `GeoJsonDoc` ids keep all their digits.
- `validate`, `signedArea` and `rewind` work on the plane and do not know
  about the antimeridian. A ring written across it without cutting
  (longitudes 170, -170, -170, 170) is judged to run the wrong way; cut it
  first, as section 3.1.9 asks.
- JSON cannot express NaN or an infinity. A coordinate can become infinite
  when the text holds a number too large for a double; the writers put
  `null` there and `validate` reports it.
- When a box has a zero corner and the data holds both `0.0` and `~0.0`,
  the sign of that zero differs between MLton and Poly/ML (`Real.min` and
  `Real.max` differ there).

## Portability

Pure Standard ML using only the Basis library (plus the vendored
`sml-json`) -- no FFI, no threads. Verified on **MLton** and **Poly/ML**,
with identical, deterministic output across both.

Integer JSON values (e.g. a large integer feature `id` or an integer
coordinate) carry arbitrary precision: `sml-json`'s `JInt` holds an
`IntInf.int`, and geo widens coordinates via `Real.fromLargeInt` and
stringifies ids via `IntInf.toString`. Values past a fixed-width `int`
(32-bit on MLton, 63-bit on Poly/ML) parse instead of raising `Overflow`:
ids keep every digit, while coordinates become doubles and are rounded
above 2^53.

## Building and testing

```sh
make test        # build + run the suite under MLton (default)
make test-poly   # run the suite under Poly/ML
make all-tests   # run under both, and compare their output byte for byte
make clean
```

## Usage

```sml
(* Parse a GeoJSON Point. *)
val json = Json.parseJson "{\"type\":\"Point\",\"coordinates\":[102.0,0.5]}"
val geo = case json of
    CharParsec.Ok v => (case GeoJsonParser.fromJson v of
                            GeoJsonParser.Ok g => g
                          | GeoJsonParser.Err e => raise Fail e)
  | CharParsec.Err e => raise Fail (CharParsec.errorToString e)
(* geo = Geometry (Point [102.0, 0.5]) *)

(* Serialize back to JSON. *)
val json' = GeoJsonSerializer.toJson geo
(* json' = JObj [("type", JStr "Point"), ("coordinates", JArr [...])] *)

(* Compute a bounding box. *)
val box = GeoJsonBbox.bbox (GeoJson.LineString [[0.0,0.0],[10.0,5.0],[3.0,8.0]])
(* box = (0.0, 0.0, 10.0, 8.0) *)

(* Text in, text out. *)
val fc = case GeoJson.fromString "{\"type\":\"FeatureCollection\",\"features\":[]}" of
    GeoJson.Ok v => v
  | GeoJson.Err msg => raise Fail msg     (* "/features/0/...: message" *)
val text = GeoJson.toString fc            (* compact *)
val pretty = GeoJson.toStringIndent 2 fc  (* one member per line *)
val small = GeoJson.toStringPrec 6 fc     (* coordinates to 6 places *)

(* Check what the parser does not, and fix ring winding. *)
val issues = GeoJson.validate fc          (* (JSON Pointer, issue) list *)
val fixed = GeoJson.mapGeometry GeoJson.rewind fc

(* Keep bbox, foreign members and numeric ids. *)
val doc = GeoJsonDoc.fromString "{\"type\":\"Point\",\"coordinates\":[1,2],\"note\":\"x\"}"
(* GeoJsonDoc.toString writes the "note" member back; GeoJsonDoc.strip
   gives the plain GeoJson.t *)
```

## API summary

| Function | Description |
| --- | --- |
| `GeoJson.geometry`, `GeoJson.feature`, `GeoJson.t` | The GeoJSON ADT. |
| `GeoJsonParser.fromJson : Json.json -> t result` | Parse a JSON value as GeoJSON. |
| `GeoJsonSerializer.toJson : t -> Json.json` | Serialize GeoJSON to a JSON value. |
| `GeoJsonBbox.bbox : geometry -> real * real * real * real` | Bounding box of a geometry. |
| `GeoJson.bboxOpt : geometry -> (real * real * real * real) option` | Same, `NONE` for a geometry without positions. |
| `GeoJson.bboxOf : t -> (real * real * real * real) option` | Box of a geometry, feature or collection; null and empty geometries are skipped. |
| `GeoJson.bbox3 : geometry -> real list option` | `[minLon, minLat, minAlt, maxLon, maxLat, maxAlt]` when every position has an altitude. |
| `GeoJson.bboxWrapped : geometry -> (real * real * real * real) option` | Narrowest box on the longitude circle; `west > east` when it crosses the antimeridian. |
| `GeoJson.bboxToJson : real * real * real * real -> Json.json` | A box as a `bbox` array. |
| `GeoJson.fromString : string -> t result` | Parse GeoJSON text; the error message carries a JSON Pointer. |
| `GeoJson.fromJsonE : Json.json -> t resultE`, `fromStringE` | The same with the error as `{path, msg}`. Succeeds exactly when `fromJson` does. |
| `GeoJson.pathErrorToString : pathError -> string` | `"path: msg"`. |
| `GeoJson.toString : t -> string` | Compact GeoJSON text, shortest round-trip numbers. |
| `GeoJson.toStringIndent : int -> t -> string` | Indented text; positions stay on one line. |
| `GeoJson.toStringPrec : int -> t -> string` | Compact text, coordinates with at most `n` decimal places. |
| `GeoJson.jsonToString`, `jsonToStringIndent` | The same writers for any `Json.json`. |
| `GeoJson.realToString : real -> string` | Shortest decimal that reads back as the same double. |
| `GeoJson.realToFixed : int -> real -> string` | At most `n` decimal places, ties to even. |
| `GeoJson.eqGeometry`, `eqFeature`, `eq`, `eqJson` | Structural equality (`Real.==` on numbers). |
| `GeoJson.geometryType : geometry -> string` | The `type` string. |
| `GeoJson.positions`, `foldPositions`, `mapPositions` | Walk or rewrite every position in document order. |
| `GeoJson.mapGeometry : (geometry -> geometry) -> t -> t` | Rewrite the geometry of a value, a feature, or every feature. |
| `GeoJson.validate : t -> (string * issue) list` | RFC 7946 checks the parser does not make, each with its JSON Pointer. |
| `GeoJson.validateGeometry`, `issueToString` | The same for a bare geometry; an issue as text. |
| `GeoJson.signedArea : pos list -> real` | Planar area of a ring, exact and rounded once; positive is counter-clockwise. |
| `GeoJson.rewind : geometry -> geometry` | Exterior rings counter-clockwise, holes clockwise. |
| `GeoJson.id`, `GeoJson.idToString` | A feature id as string, integer or real, and the text `fromJson` stores for it. |
| `GeoJsonDoc.fromJson`, `fromString`, `toJson`, `toString`, `toStringIndent` | GeoJSON with `bbox`, foreign members and typed ids kept. |
| `GeoJsonDoc.validate : t -> (string * GeoJson.issue) list` | `GeoJson.validate` plus `bbox` lengths and members reserved for other types. |
| `GeoJsonDoc.strip : t -> GeoJson.t`, `lift : GeoJson.t -> t` | To and from the plain model. |
| `GeoJsonDoc.eq : t * t -> bool` | Structural equality including the extras. |

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
builds typed geometries, serializes/parses a point and a feature through the
vendored sml-json, computes bounding boxes, and shows the parser's error
reporting on malformed coordinates; then reads and writes GeoJSON text,
boxes a line that crosses the antimeridian, validates and rewinds a polygon,
and keeps a `bbox` and a foreign member with `GeoJsonDoc` (output is
byte-identical under MLton and Poly/ML):

```
GeoJSON demo
serialized point       = {"type":"Point","coordinates":[-1.2241940000000000e2,3.7774900000000002e1]}
round-trip point       = lon ~122.4194, lat 37.7749
triangle bbox           = [0.0000, 0.0000, 4.0000, 4.0000]
collection bbox         = [~122.4194, 0.0000, 4.0000, 37.7749]
serialized feature      = {"type":"Feature","geometry":{"type":"Point","coordinates":[-1.2241940000000000e2,3.7774900000000002e1]},"properties":{"name":"San Francisco"},"id":"city-1"}
round-trip feature id   = city-1
bad point               = Err "position must be an array"

text
toString point         = {"type":"Point","coordinates":[-122.4194,37.7749]}
toString feature       = {"type":"Feature","geometry":{"type":"Point","coordinates":[-122.4194,37.7749]},"properties":{"name":"San Francisco"},"id":"city-1"}
fromString, indented   =
{
  "type": "Feature",
  "geometry": {
    "type": "LineString",
    "coordinates": [
      [179.25, -16.125],
      [179.875, -16.75],
      [-179.5, -17.5]
    ]
  },
  "properties": {
    "route": "ferry"
  },
  "id": "42"
}
one decimal place      = {"type":"Feature","geometry":{"type":"LineString","coordinates":[[179.2,-16.1],[179.9,-16.8],[-179.5,-17.5]]},"properties":{"route":"ferry"},"id":"42"}
bad polygon            = Err "/coordinates/0/2/1: expected a number"

bounding boxes
bboxOf feature         = [~179.5000, ~17.5000, 179.8750, ~16.1250]
bboxWrapped            = [179.2500, ~17.5000, ~179.5000, ~16.1250]
bbox3                  = [0.0, 0.0, -5.0, 2.0, 1.0, 10.0]

validation
as written:
  /coordinates/0: exterior ring is clockwise
  /coordinates/1: interior ring is counter-clockwise
after rewind:
  no issues

GeoJsonDoc
GeoJson drops extras   = {"type":"Feature","geometry":{"type":"LineString","coordinates":[[179.25,-16.125],[179.875,-16.75],[-179.5,-17.5]]},"properties":{"route":"ferry"},"id":"42"}
GeoJsonDoc keeps them  = {"type":"Feature","bbox":[179.25,-17.5,-179.5,-16.125],"geometry":{"type":"LineString","coordinates":[[179.25,-16.125],[179.875,-16.75],[-179.5,-17.5]]},"properties":{"route":"ferry"},"id":42,"operator":"demo"}
strip agrees           = true
```

## Dependencies

- [`sml-json`](https://github.com/sjqtentacles/sml-json) (vendored, which
  vendors `sml-parsec`) -- JSON AST, parser, and serializer.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-geo
smlpkg sync
```

Then reference the library basis from your own `.mlb`:

```
lib/github.com/sjqtentacles/sml-geo/sml-geo.mlb
```

For Poly/ML, `use` the sources listed in `sources.mlb` in order (the vendored
`sml-json` first, then `geo.sig` and `geo.sml`).

## License

MIT. See [LICENSE](LICENSE).
