(* demo.sml - typed GeoJSON geometries, serialize/parse round trip via the
   vendored sml-json, and bounding-box computation. Deterministic: identical
   output on every run and both compilers. *)

structure Geo = GeoJson

fun fmtR n r =
  let val r = if Real.== (r, 0.0) then 0.0 else r
  in Real.fmt (StringCvt.FIX (SOME n)) r end

fun bboxToString (minLon, minLat, maxLon, maxLat) =
  "[" ^ fmtR 4 minLon ^ ", " ^ fmtR 4 minLat ^ ", "
  ^ fmtR 4 maxLon ^ ", " ^ fmtR 4 maxLat ^ "]"

val () = print "GeoJSON demo\n"

val sf = Geo.Point [~122.4194, 37.7749]
val triangle = Geo.Polygon [[[0.0, 0.0], [4.0, 0.0], [4.0, 4.0], [0.0, 0.0]]]

val pointJson = Geo.toJson (Geo.Geometry sf)
val () = print ("serialized point       = " ^ JsonPretty.toString pointJson ^ "\n")

val () =
  case Geo.fromJson pointJson of
      Geo.Ok (Geo.Geometry (Geo.Point [lon, lat])) =>
        print ("round-trip point       = lon " ^ fmtR 4 lon ^ ", lat " ^ fmtR 4 lat ^ "\n")
    | Geo.Ok _ => print "round-trip point       = unexpected shape\n"
    | Geo.Err msg => print ("round-trip point       = parse error: " ^ msg ^ "\n")

val () = print ("triangle bbox           = " ^ bboxToString (Geo.bbox triangle) ^ "\n")

val collection = Geo.GeometryCollection [sf, triangle]
val () = print ("collection bbox         = " ^ bboxToString (Geo.bbox collection) ^ "\n")

val feature =
  Geo.Feature { geometry = SOME sf
              , properties = Json.JObj [("name", Json.JStr "San Francisco")]
              , id = SOME "city-1" }
val featureJson = Geo.toJson (Geo.Feat feature)
val () = print ("serialized feature      = " ^ JsonPretty.toString featureJson ^ "\n")

val () =
  case Geo.fromJson featureJson of
      Geo.Ok (Geo.Feat (Geo.Feature { id, ... })) =>
        print ("round-trip feature id   = " ^ (case id of SOME s => s | NONE => "none") ^ "\n")
    | Geo.Ok _ => print "round-trip feature id   = unexpected shape\n"
    | Geo.Err msg => print ("round-trip feature id   = parse error: " ^ msg ^ "\n")

(* malformed input: coordinates member is not an array of numbers *)
val bad = Json.JObj [("type", Json.JStr "Point"), ("coordinates", Json.JStr "nope")]
val () =
  case Geo.fromJson bad of
      Geo.Ok _ => print "bad point               = unexpectedly parsed\n"
    | Geo.Err msg => print ("bad point               = Err \"" ^ msg ^ "\"\n")

(* ---- GeoJSON text in and out ---- *)

val () = print "\ntext\n"
val () = print ("toString point         = " ^ Geo.toString (Geo.Geometry sf) ^ "\n")
val () = print ("toString feature       = " ^ Geo.toString (Geo.Feat feature) ^ "\n")

val ferry =
  "{\"type\":\"Feature\",\"id\":42,\"bbox\":[179.25,-17.5,-179.5,-16.125],"
  ^ "\"geometry\":{\"type\":\"LineString\",\"coordinates\":"
  ^ "[[179.25,-16.125],[179.875,-16.75],[-179.5,-17.5]]},"
  ^ "\"properties\":{\"route\":\"ferry\"},\"operator\":\"demo\"}"

val ferryValue =
  case Geo.fromString ferry of
      Geo.Ok v => v
    | Geo.Err msg => raise Fail msg
val () = print ("fromString, indented   =\n" ^ Geo.toStringIndent 2 ferryValue ^ "\n")
val () = print ("one decimal place      = " ^ Geo.toStringPrec 1 ferryValue ^ "\n")

val () =
  case Geo.fromString "{\"type\":\"Polygon\",\"coordinates\":[[[0,0],[1,0],[1,\"one\"],[0,0]]]}" of
      Geo.Ok _ => print "bad polygon            = unexpectedly parsed\n"
    | Geo.Err msg => print ("bad polygon            = Err \"" ^ msg ^ "\"\n")

(* ---- more bounding boxes ---- *)

val () = print "\nbounding boxes\n"
fun optBox NONE = "none"
  | optBox (SOME b) = bboxToString b
val ferryLine =
  case ferryValue of
      Geo.Feat (Geo.Feature {geometry = SOME g, ...}) => g
    | _ => raise Fail "demo: expected a feature with a geometry"
val () = print ("bboxOf feature         = " ^ optBox (Geo.bboxOf ferryValue) ^ "\n")
val () = print ("bboxWrapped            = " ^ optBox (Geo.bboxWrapped ferryLine) ^ "\n")
val () = print ("bbox3                  = "
                ^ (case Geo.bbox3 (Geo.LineString [[0.0, 0.0, 10.0], [2.0, 1.0, ~5.0]]) of
                       SOME xs => "[" ^ String.concatWith ", " (List.map Geo.realToString xs) ^ "]"
                     | NONE => "none")
                ^ "\n")

(* ---- validation and the right-hand rule ---- *)

val () = print "\nvalidation\n"
val clockwise =
  Geo.Polygon [[[0.0, 0.0], [0.0, 4.0], [4.0, 4.0], [4.0, 0.0], [0.0, 0.0]],
               [[1.0, 1.0], [2.0, 1.0], [2.0, 2.0], [1.0, 2.0], [1.0, 1.0]]]
fun report g =
  case Geo.validateGeometry g of
      [] => print "  no issues\n"
    | issues =>
        List.app (fn (path, issue) =>
                     print ("  " ^ path ^ ": " ^ Geo.issueToString issue ^ "\n"))
                 issues
val () = print "as written:\n"
val () = report clockwise
val () = print "after rewind:\n"
val () = report (Geo.rewind clockwise)

(* ---- keeping bbox, foreign members and numeric ids ---- *)

val () = print "\nGeoJsonDoc\n"
val () = print ("GeoJson drops extras   = " ^ Geo.toString ferryValue ^ "\n")
val () =
  case GeoJsonDoc.fromString ferry of
      Geo.Ok doc =>
        ( print ("GeoJsonDoc keeps them  = " ^ GeoJsonDoc.toString doc ^ "\n")
        ; print ("strip agrees           = "
                 ^ Bool.toString (Geo.eq (GeoJsonDoc.strip doc, ferryValue)) ^ "\n") )
    | Geo.Err msg => print ("GeoJsonDoc             = parse error: " ^ msg ^ "\n")
