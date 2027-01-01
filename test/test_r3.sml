(* Tests for the additions to sml-geo: located errors, string I/O, number
   formatting, equality and traversal, the extra bounding boxes, validation
   and rewinding, and the GeoJsonDoc layer.

   All test data here was written for this suite. JSON text is written with
   single quotes and converted by `q`, to keep the literals readable. *)

structure GeoTests2 =
struct
  open Harness
  open Json
  open GeoJson

  structure D = GeoJsonDoc

  fun q s = String.map (fn #"'" => #"\"" | c => c) s

  fun parseJsonStr s =
      case Json.parseJson s of
          CharParsec.Ok v => v
        | CharParsec.Err e =>
            raise Fail ("JSON parse error: " ^ CharParsec.errorToString e)

  (* ---- a seeded generator (32-bit linear congruential, same everywhere) ---- *)

  val seed = ref (0wx2545F491 : Word32.word)
  fun reseed (w : Word32.word) = seed := w
  fun next () =
      ( seed := !seed * 0w1664525 + 0w1013904223
      ; Word32.>> (!seed, 0w8) )                       (* 24 bits *)
  fun rnd n = Word32.toInt (Word32.mod (next (), Word32.fromInt n))

  (* a double with 53 random mantissa bits and a binary exponent in
     [lo, hi) *)
  fun rndDouble (lo, hi) =
      let
        val a = Real.fromInt (rnd 8388608)
        val b = Real.fromInt (rnd 16777216)
        val c = Real.fromInt (rnd 32)
        val m = (a * 16777216.0 + b) * 32.0 + c + 4503599627370496.0
        val r = Real.fromManExp {man = m, exp = lo + rnd (hi - lo) - 52}
      in if rnd 2 = 0 then r else ~ r end

  (* coordinates of several kinds: short decimals, integers, full doubles *)
  fun rndCoord () =
      case rnd 4 of
          0 => Real.fromInt (rnd 360000 - 180000) / 1000.0
        | 1 => Real.fromInt (rnd 361 - 180)
        | 2 => rndDouble (~20, 8)
        | _ => Real.fromInt (rnd 2000000 - 1000000) / 10000.0

  fun rndPos () =
      if rnd 4 = 0 then [rndCoord (), rndCoord (), rndCoord ()]
      else [rndCoord (), rndCoord ()]

  fun rndList (maxLen, f) = List.tabulate (rnd (maxLen + 1), fn _ => f ())

  fun rndGeometry depth =
      case rnd (if depth > 0 then 7 else 6) of
          0 => Point (rndPos ())
        | 1 => MultiPoint (rndList (4, rndPos))
        | 2 => LineString (rndList (5, rndPos))
        | 3 => MultiLineString (rndList (3, fn () => rndList (4, rndPos)))
        | 4 => Polygon (rndList (3, fn () => rndList (5, rndPos)))
        | 5 => MultiPolygon
                 (rndList (3, fn () => rndList (2, fn () => rndList (4, rndPos))))
        | _ => GeometryCollection (rndList (3, fn () => rndGeometry (depth - 1)))

  fun rndProps () =
      case rnd 4 of
          0 => JNull
        | 1 => JObj []
        | 2 => JObj [("name", JStr "a \"quoted\" \\ name\n"), ("n", JInt 42)]
        | _ => JObj [("v", JReal (rndCoord ())),
                     ("tags", JArr [JBool true, JNull, JStr "x"]),
                     ("nested", JObj [("k", JArr [])])]

  fun rndFeature () =
      Feature { geometry = if rnd 5 = 0 then NONE else SOME (rndGeometry 2)
              , properties = rndProps ()
              , id = if rnd 2 = 0 then NONE
                     else SOME ("id-" ^ Int.toString (rnd 1000)) }

  fun rndValue () =
      case rnd 3 of
          0 => Geometry (rndGeometry 3)
        | 1 => Feat (rndFeature ())
        | _ => FeatureCollection (rndList (4, rndFeature))

  (* count how many of n generated cases satisfy p; the check names the
     count so a failure says how many went wrong *)
  fun forAll (name, n, p) =
      let
        fun go (0, bad) = bad
          | go (i, bad) = go (i - 1, if p () then bad else bad + 1)
        val bad = go (n, 0)
      in
        checkInt (name ^ " (" ^ Int.toString n ^ " cases)") (0, bad)
      end

  fun hashString (s, h : Word32.word) =
      CharVector.foldl (fn (c, h) => h * 0w31 + Word32.fromInt (Char.ord c)) h s

  fun boxEq ((a1, a2, a3, a4), (b1, b2, b3, b4)) =
      Real.== (a1, b1) andalso Real.== (a2, b2)
      andalso Real.== (a3, b3) andalso Real.== (a4, b4)

  fun optBoxEq (NONE, NONE) = true
    | optBoxEq (SOME a, SOME b) = boxEq (a, b)
    | optBoxEq _ = false

  fun realListEq (xs, ys) =
      List.length xs = List.length ys andalso ListPair.all Real.== (xs, ys)

  (* ==================================================================== *)

  fun aliasTests () =
    let
      val () = section "structure aliases"
      (* the usage snippet of the README, as it has always been written *)
      val json = Json.parseJson (q "{'type':'Point','coordinates':[102.0,0.5]}")
      val geo = case json of
          CharParsec.Ok v => (case GeoJsonParser.fromJson v of
                                  GeoJsonParser.Ok g => g
                                | GeoJsonParser.Err e => raise Fail e)
        | CharParsec.Err e => raise Fail (CharParsec.errorToString e)
      val () = check "GeoJsonParser.fromJson"
                 (eq (geo, Geometry (Point [102.0, 0.5])))
      val () = check "GeoJsonSerializer.toJson"
                 (eqJson (GeoJsonSerializer.toJson geo,
                          JObj [("type", JStr "Point"),
                                ("coordinates", JArr [JReal 102.0, JReal 0.5])]))
      val () = check "GeoJsonBbox.bbox"
                 (boxEq (GeoJsonBbox.bbox
                           (GeoJson.LineString [[0.0,0.0],[10.0,5.0],[3.0,8.0]]),
                         (0.0, 0.0, 10.0, 8.0)))
    in () end

  (* ==================================================================== *)

  fun shapeTests () =
    let
      val () = section "every geometry type, exact values"

      fun parses (name, text, want) =
          case fromString (q text) of
              Ok v => ( check (name ^ " parses") (eq (v, want))
                      ; check (name ^ " writes back")
                          (eqJson (toJson v, parseJsonStr (q text))) )
            | Err e => check (name ^ " parses: " ^ e) false

      val () = parses ("Point",
                 "{'type':'Point','coordinates':[12.5,-41.25]}",
                 Geometry (Point [12.5, ~41.25]))
      val () = parses ("Point with altitude",
                 "{'type':'Point','coordinates':[12.5,-41.25,310.0]}",
                 Geometry (Point [12.5, ~41.25, 310.0]))
      val () = parses ("MultiPoint",
                 "{'type':'MultiPoint','coordinates':[[7.0,8.0],[-7.5,8.5]]}",
                 Geometry (MultiPoint [[7.0, 8.0], [~7.5, 8.5]]))
      val () = parses ("empty MultiPoint",
                 "{'type':'MultiPoint','coordinates':[]}",
                 Geometry (MultiPoint []))
      val () = parses ("LineString",
                 "{'type':'LineString','coordinates':[[1.0,1.0],[2.0,3.0],[4.0,3.5]]}",
                 Geometry (LineString [[1.0, 1.0], [2.0, 3.0], [4.0, 3.5]]))
      val () = parses ("MultiLineString",
                 "{'type':'MultiLineString','coordinates':[[[1.0,1.0],[2.0,2.0]],[[5.0,5.0],[6.0,7.0],[8.0,9.0]]]}",
                 Geometry (MultiLineString [[[1.0, 1.0], [2.0, 2.0]],
                                            [[5.0, 5.0], [6.0, 7.0], [8.0, 9.0]]]))
      val square = [[20.0, 10.0], [24.0, 10.0], [24.0, 14.0], [20.0, 14.0], [20.0, 10.0]]
      val hole = [[21.0, 11.0], [21.0, 12.0], [22.0, 12.0], [22.0, 11.0], [21.0, 11.0]]
      val () = parses ("Polygon with a hole",
                 "{'type':'Polygon','coordinates':[[[20.0,10.0],[24.0,10.0],[24.0,14.0],[20.0,14.0],[20.0,10.0]],[[21.0,11.0],[21.0,12.0],[22.0,12.0],[22.0,11.0],[21.0,11.0]]]}",
                 Geometry (Polygon [square, hole]))
      val () = parses ("MultiPolygon",
                 "{'type':'MultiPolygon','coordinates':[[[[0.0,0.0],[1.0,0.0],[1.0,1.0],[0.0,0.0]]],[[[20.0,10.0],[24.0,10.0],[24.0,14.0],[20.0,14.0],[20.0,10.0]],[[21.0,11.0],[21.0,12.0],[22.0,12.0],[22.0,11.0],[21.0,11.0]]]]}",
                 Geometry (MultiPolygon [[[[0.0, 0.0], [1.0, 0.0], [1.0, 1.0], [0.0, 0.0]]],
                                         [square, hole]]))
      val () = parses ("GeometryCollection",
                 "{'type':'GeometryCollection','geometries':[{'type':'Point','coordinates':[3.0,4.0]},{'type':'LineString','coordinates':[[0.0,0.0],[3.0,4.0]]},{'type':'GeometryCollection','geometries':[]}]}",
                 Geometry (GeometryCollection [Point [3.0, 4.0],
                                               LineString [[0.0, 0.0], [3.0, 4.0]],
                                               GeometryCollection []]))
      val () = parses ("Feature with a string id",
                 "{'type':'Feature','geometry':{'type':'Point','coordinates':[3.0,4.0]},'properties':{'kind':'well','depth':12},'id':'w-17'}",
                 Feat (Feature { geometry = SOME (Point [3.0, 4.0])
                               , properties = JObj [("kind", JStr "well"),
                                                    ("depth", JInt 12)]
                               , id = SOME "w-17" }))
      val () = parses ("Feature with null properties",
                 "{'type':'Feature','geometry':null,'properties':null}",
                 Feat (Feature {geometry = NONE, properties = JNull, id = NONE}))
      val () = parses ("FeatureCollection of mixed geometries",
                 "{'type':'FeatureCollection','features':[{'type':'Feature','geometry':{'type':'Point','coordinates':[3.0,4.0]},'properties':{}},{'type':'Feature','geometry':{'type':'MultiPoint','coordinates':[[1.0,2.0]]},'properties':{'a':[1,2]},'id':'b'},{'type':'Feature','geometry':null,'properties':{}}]}",
                 FeatureCollection
                   [ Feature {geometry = SOME (Point [3.0, 4.0]),
                              properties = JObj [], id = NONE}
                   , Feature {geometry = SOME (MultiPoint [[1.0, 2.0]]),
                              properties = JObj [("a", JArr [JInt 1, JInt 2])],
                              id = SOME "b"}
                   , Feature {geometry = NONE, properties = JObj [], id = NONE} ])
      val () = parses ("empty FeatureCollection",
                 "{'type':'FeatureCollection','features':[]}",
                 FeatureCollection [])

      (* members in any order, and members the parser does not know *)
      val () = check "member order and unknown members do not matter"
                 (case fromString (q "{'extra':1,'coordinates':[1.0,2.0],'bbox':[1.0,2.0,1.0,2.0],'type':'Point'}") of
                      Ok v => eq (v, Geometry (Point [1.0, 2.0]))
                    | Err _ => false)
      (* a Point is not a LineString even with the same numbers inside *)
      val () = check "eq tells the types apart"
                 (not (eq (Geometry (MultiPoint [[1.0, 2.0], [3.0, 4.0]]),
                           Geometry (LineString [[1.0, 2.0], [3.0, 4.0]]))))
      val () = check "the hole of the polygon above is clockwise"
                 (signedArea hole < 0.0 andalso signedArea square > 0.0)

      val () = section "integer coordinates"
      fun pointIs (name, text, lon, lat) =
          check name
            (case fromString (q text) of
                 Ok (Geometry (Point [a, b])) => Real.== (a, lon) andalso Real.== (b, lat)
               | _ => false)
      (* built by multiplying: Poly/ML 5.9.2 on arm64 misreads some
         literals that are powers of two *)
      val two63 = 2147483648.0 * 2147483648.0 * 2.0
      val () = pointIs ("2^31 and 2^31 - 1",
                        "{'type':'Point','coordinates':[2147483648,2147483647]}",
                        2147483648.0, 2147483647.0)
      val () = pointIs ("-2^31 - 1 and 2^32",
                        "{'type':'Point','coordinates':[-2147483649,4294967296]}",
                        ~2147483649.0, 4294967296.0)
      val () = pointIs ("2^63 and -2^63",
                        "{'type':'Point','coordinates':[9223372036854775808,-9223372036854775808]}",
                        two63, ~ two63)
      val () = pointIs ("2^53 + 1 rounds to even, 2^64",
                        "{'type':'Point','coordinates':[9007199254740993,18446744073709551616]}",
                        two63 / 1024.0, two63 * 2.0)
    in () end

  (* ==================================================================== *)

  (* (document, fromJson's message, fromJsonE's path, fromJsonE's message) *)
  val errorCases =
    [ ("{'type':'Point','coordinates':[1.0]}",
       "position must have at least 2 coordinates", "/coordinates",
       "position must have at least 2 coordinates")
    , ("{'type':'Point','coordinates':'x'}",
       "position must be an array", "/coordinates", "position must be an array")
    , ("{'type':'Point','coordinates':[1.0,'y']}",
       "expected a number", "/coordinates/1", "expected a number")
    , ("{'type':'LineString','coordinates':[[1.0,2.0],[3.0,null]]}",
       "expected a number", "/coordinates/1/1", "expected a number")
    , ("{'type':'MultiPoint','coordinates':5}",
       "expected an array of positions", "/coordinates",
       "expected an array of positions")
    , ("{'type':'LineString','coordinates':[[1.0,2.0],7]}",
       "position must be an array", "/coordinates/1", "position must be an array")
    , ("{'type':'Polygon','coordinates':{}}",
       "expected an array of position arrays", "/coordinates",
       "expected an array of position arrays")
    , ("{'type':'MultiLineString','coordinates':[[[1.0,2.0]],true]}",
       "expected an array of positions", "/coordinates/1",
       "expected an array of positions")
    , ("{'type':'MultiPolygon','coordinates':'no'}",
       "expected an array of polygon arrays", "/coordinates",
       "expected an array of polygon arrays")
    , ("{'type':'MultiPolygon','coordinates':[[[[1.0,2.0]]],[[[1.0,2.0],[3.0]]]]}",
       "position must have at least 2 coordinates", "/coordinates/1/0/1",
       "position must have at least 2 coordinates")
    , ("{'type':'MultiPolygon','coordinates':[3]}",
       "expected an array of position arrays", "/coordinates/0",
       "expected an array of position arrays")
    , ("{'type':'Point'}", "Point missing coordinates", "",
       "Point missing coordinates")
    , ("{'type':'MultiPoint'}", "MultiPoint missing coordinates", "",
       "MultiPoint missing coordinates")
    , ("{'type':'LineString'}", "LineString missing coordinates", "",
       "LineString missing coordinates")
    , ("{'type':'MultiLineString'}", "MultiLineString missing coordinates", "",
       "MultiLineString missing coordinates")
    , ("{'type':'Polygon'}", "Polygon missing coordinates", "",
       "Polygon missing coordinates")
    , ("{'type':'MultiPolygon'}", "MultiPolygon missing coordinates", "",
       "MultiPolygon missing coordinates")
    , ("{'type':'GeometryCollection'}",
       "GeometryCollection missing geometries", "",
       "GeometryCollection missing geometries")
    , ("{'type':'GeometryCollection','geometries':{}}",
       "GeometryCollection missing geometries", "/geometries",
       "geometries must be an array")
    , ("{'type':'Circle','coordinates':[1.0,2.0]}",
       "unknown geometry type: Circle", "/type", "unknown geometry type: Circle")
    , ("{'type':'GeometryCollection','geometries':[{'type':'Point','coordinates':[1.0,2.0]},{'type':'Feature','geometry':null,'properties':{}}]}",
       "unknown geometry type: Feature", "/geometries/1/type",
       "unknown geometry type: Feature")
    , ("{'type':'GeometryCollection','geometries':[{'coordinates':[1.0,2.0]}]}",
       "geometry missing type", "/geometries/0", "geometry missing type")
    , ("{'type':'GeometryCollection','geometries':[{'type':4}]}",
       "geometry missing type", "/geometries/0/type", "type must be a string")
    , ("{'type':'GeometryCollection','geometries':[[]]}",
       "geometry must be an object", "/geometries/0", "geometry must be an object")
    , ("{'type':'Feature','geometry':3,'properties':{}}",
       "geometry must be an object", "/geometry", "geometry must be an object")
    , ("{'type':'FeatureCollection','features':[{'type':'Point','coordinates':[1.0,2.0]}]}",
       "feature type must be \"Feature\"", "/features/0/type",
       "feature type must be \"Feature\"")
    , ("{'type':'FeatureCollection','features':[{'geometry':null,'properties':{}}]}",
       "feature type must be \"Feature\"", "/features/0",
       "feature type must be \"Feature\"")
    , ("{'type':'Feature','properties':{}}",
       "feature missing geometry", "", "feature missing geometry")
    , ("{'type':'Feature','geometry':null}",
       "feature missing properties", "", "feature missing properties")
    , ("{'type':'Feature','geometry':null,'properties':{},'id':[1]}",
       "feature id must be string or number", "/id",
       "feature id must be string or number")
    , ("{'type':'FeatureCollection','features':[{'type':'Feature','geometry':null,'properties':{}},'f']}",
       "feature must be an object", "/features/1", "feature must be an object")
    , ("{'type':'FeatureCollection'}",
       "FeatureCollection missing features", "",
       "FeatureCollection missing features")
    , ("{'type':'FeatureCollection','features':{'a':1}}",
       "FeatureCollection missing features", "/features",
       "features must be an array")
    , ("{'coordinates':[1.0,2.0]}",
       "top-level value missing type", "", "top-level value missing type")
    , ("{'type':null,'coordinates':[1.0,2.0]}",
       "top-level value missing type", "/type", "type must be a string")
    , ("[1,2]", "GeoJSON must be an object", "", "GeoJSON must be an object")
    , ("{'type':'FeatureCollection','features':[{'type':'Feature','properties':{},'geometry':{'type':'GeometryCollection','geometries':[{'type':'Polygon','coordinates':[[[0.0,0.0],[1.0,0.0],[1.0,1.0],[0.0,'z']]]}]}}]}",
       "expected a number",
       "/features/0/geometry/geometries/0/coordinates/0/3/1", "expected a number")
    ]

  fun errorTests () =
    let
      val () = section "parser errors, message by message"
      val () =
        List.app
          (fn (text, msg, path, msgE) =>
              let
                val j = parseJsonStr (q text)
                val label = if path = "" then msgE else path ^ ": " ^ msgE
              in
                ( checkString ("fromJson: " ^ label)
                    (msg, case fromJson j of Ok _ => "<Ok>" | Err m => m)
                ; checkString ("fromJsonE: " ^ label)
                    (label, case fromJsonE j of
                                OkE _ => "<Ok>"
                              | ErrE e => pathErrorToString e)
                ; checkString ("fromString: " ^ label)
                    (label, case fromString (q text) of Ok _ => "<Ok>" | Err m => m) )
              end)
          errorCases

      val () = section "located errors"
      val () = checkString "pathErrorToString without a path"
                 ("m", pathErrorToString {path = "", msg = "m"})
      val () = checkString "pathErrorToString with a path"
                 ("/a/0: m", pathErrorToString {path = "/a/0", msg = "m"})
      val () = check "a syntax error has an empty path and a message"
                 (case fromStringE "{\"type\":" of
                      ErrE {path = "", msg} => String.size msg > 0
                    | _ => false)
      val () = check "empty text is an error"
                 (case fromString "" of Err _ => true | Ok _ => false)
      (* the first error in document order is the one reported *)
      val () = checkString "first error wins"
                 ("/features/0/geometry/coordinates/0: expected a number",
                  case fromString (q "{'type':'FeatureCollection','features':[{'type':'Feature','geometry':{'type':'Point','coordinates':['a','b']},'properties':{}},7]}") of
                      Err m => m | Ok _ => "<Ok>")
      (* an error in the 10,001st position is found without rescanning *)
      val many = List.tabulate (10000, fn i => JArr [JReal (Real.fromInt (i mod 90)), JReal 1.0])
      val badLine = JObj [("type", JStr "LineString"),
                          ("coordinates", JArr (many @ [JArr [JReal 1.0, JStr "x"]]))]
      val () = checkString "error path in a long line"
                 ("/coordinates/10000/1: expected a number",
                  case fromJsonE badLine of
                      ErrE e => pathErrorToString e | OkE _ => "<Ok>")

      (* fromJsonE agrees with fromJson on valid and on damaged documents *)
      val () = reseed 0wx1234567
      fun damage j =
          (* replace one value somewhere in the tree by something wrong *)
          case j of
              JObj kvs =>
                if List.null kvs orelse rnd 6 = 0 then JInt 1
                else
                  let val k = rnd (List.length kvs)
                  in
                    if rnd 5 = 0
                    then JObj (List.take (kvs, k) @ List.drop (kvs, k + 1))
                    else JObj (#2 (List.foldr
                                     (fn ((key, v), (i, acc)) =>
                                         (i - 1, (key, if i = k then damage v else v) :: acc))
                                     (List.length kvs - 1, []) kvs))
                  end
            | JArr xs =>
                if List.null xs orelse rnd 6 = 0 then JStr "bad"
                else
                  let val k = rnd (List.length xs)
                  in JArr (#2 (List.foldr
                                 (fn (v, (i, acc)) =>
                                     (i - 1, (if i = k then damage v else v) :: acc))
                                 (List.length xs - 1, []) xs))
                  end
            | JReal _ => if rnd 2 = 0 then JNull else JInt 3
            | JStr _ => if rnd 2 = 0 then JStr "Nope" else JBool false
            | _ => JArr []
      fun agree j =
          case (fromJson j, fromJsonE j) of
              (Ok a, OkE b) => eq (a, b) andalso eqJson (toJson a, toJson b)
            | (Err m, ErrE {msg, ...}) =>
                m = msg
                orelse msg = "geometries must be an array"
                orelse msg = "features must be an array"
                orelse msg = "type must be a string"
            | _ => false
      val nErr = ref 0
      val () = forAll ("fromJsonE agrees with fromJson", 3000,
                 fn () =>
                    let
                      val j = toJson (rndValue ())
                      val j = if rnd 3 = 0 then j else damage j
                      val () = case fromJson j of Err _ => nErr := !nErr + 1 | _ => ()
                    in agree j end)
      val () = check "the damaged documents include several hundred errors"
                 (!nErr > 300)
    in () end

  (* ==================================================================== *)

  fun numberTests () =
    let
      val () = section "realToString"
      val cases =
        [ (0.0, "0.0"), (~0.0, "-0.0"), (1.0, "1.0"), (~1.0, "-1.0")
        , (102.0, "102.0"), (0.5, "0.5"), (37.7749, "37.7749")
        , (~122.4194, "-122.4194"), (0.1, "0.1"), (0.3, "0.3")
        , (0.1 + 0.2, "0.30000000000000004"), (1.0 / 3.0, "0.3333333333333333")
        , (123456789.0, "123456789.0"), (1E20, "100000000000000000000.0")
        , (1E21, "1e21"), (1.5E22, "1.5e22"), (1E23, "1e23")
        , (9007199254740992.0, "9007199254740992.0")
        , (9007199254740993.0, "9007199254740992.0")
        , (0.001, "0.001"), (1E~7, "0.0000001"), (1.25E~7, "0.000000125")
        , (1E~8, "1e-8"), (~2.5E~9, "-2.5e-9")
        , (4.9E~324, "5e-324"), (2.2250738585072014E~308, "2.2250738585072014e-308")
        , (1.7976931348623157E308, "1.7976931348623157e308")
        , (5E~324 * 3.0, "1.5e-323")
        , (4503599627370496.0, "4503599627370496.0")
        , (4503599627370497.0, "4503599627370497.0")
        , (0.1 * 3.0, "0.30000000000000004"), (2.0 / 3.0, "0.6666666666666666")
        , (100.0, "100.0"), (1234.5, "1234.5"), (180.0, "180.0"), (~90.0, "-90.0")
          (* 2^54 + 8 has an even mantissa and sits 2 above the decimal
             ...990, which is exactly half way to the double below: a reader
             that rounds ties to even returns this double for it *)
        , (4.0 * 4503599627370498.0, "18014398509481990.0")
          (* its odd neighbour 2^54 + 4 must not take the tie ...990 *)
        , (4.0 * 4503599627370497.0, "18014398509481988.0") ]
      val () = List.app (fn (r, want) => checkString want (want, realToString r)) cases
      val () = check "the tie case above reads back as the same double"
                 (case Json.parseJson "18014398509481990.0" of
                      CharParsec.Ok (JReal r) => Real.== (r, 4.0 * 4503599627370498.0)
                    | _ => false)
      val () = checkString "NaN is null" ("null", realToString (0.0 / 0.0))
      val () = checkString "infinity is null" ("null", realToString Real.posInf)
      val () = checkString "-infinity is null" ("null", realToString Real.negInf)

      (* every text reads back as the same double, through sml-json's exact
         reader; and no shorter correctly rounded decimal would *)
      val () = reseed 0wxC0FFEE
      val sum = ref (0w0 : Word32.word)
      fun back s = case Json.parseJson s of
                       CharParsec.Ok (JReal r) => SOME r
                     | _ => NONE
      fun digitCount s =
          let
            val mant = hd (String.fields (fn c => c = #"e") s)
            val ds = List.filter Char.isDigit (String.explode mant)
            fun dropZeros (#"0" :: r) = dropZeros r | dropZeros r = r
          in List.length (dropZeros (List.rev (dropZeros ds))) end
      fun sciText (n, r) =
          String.map (fn #"~" => #"-" | #"E" => #"e" | c => c)
                     (Real.fmt (StringCvt.SCI (SOME n)) r)
      fun roundTrips (lo, hi) () =
          let
            val r = rndDouble (lo, hi)
            val s = realToString r
            val () = sum := hashString (s, !sum)
            val n = digitCount s
          in
            (case back s of
                 SOME r' => Real.== (r, r') andalso Real.signBit r = Real.signBit r'
               | NONE => false)
            andalso n >= 1 andalso n <= 17
            andalso (n < 3
                     orelse (case back (sciText (n - 2, r)) of
                                 SOME r' => not (Real.== (r, r'))
                               | NONE => true))
          end
      val () = forAll ("reads back, and is shortest: everyday magnitudes", 4000,
                       roundTrips (~30, 40))
      val () = forAll ("reads back, and is shortest: all exponents", 4000,
                       roundTrips (~1022, 1024))
      val () = forAll ("reads back: subnormals", 500,
                 fn () =>
                    let
                      val r = Real.fromManExp
                                {man = Real.fromInt (1 + rnd 16777215), exp = ~1074 + rnd 30}
                      val s = realToString r
                      val () = sum := hashString (s, !sum)
                    in case back s of SOME r' => Real.== (r, r') | NONE => false end)
      val () = forAll ("reads back: powers of two", 2098,
                 let val e = ref ~1075
                 in fn () =>
                       let
                         val () = e := !e + 1
                         val r = Real.fromManExp {man = 1.0, exp = !e}
                         val s = realToString r
                         val () = sum := hashString (s, !sum)
                       in case back s of SOME r' => Real.== (r, r') | NONE => false end
                 end)
      val () = check ("checksum of the texts above: "
                      ^ Word32.fmt StringCvt.HEX (!sum)) true

      val () = section "realToFixed"
      val fixedCases =
        [ (3, 1.23456, "1.235"), (3, 2.0, "2.0"), (0, 2.5, "2"), (0, 3.5, "4")
        , (0, 2.0, "2"), (2, 0.125, "0.12"), (2, 0.375, "0.38"), (1, 0.25, "0.2")
        , (2, 1.005, "1.0"), (6, ~122.4194, "-122.4194")
        , (6, 37.77490012345, "37.7749"), (6, 0.1234565, "0.123456")
        , (3, ~0.0001, "0.0"), (3, ~0.0, "0.0"), (3, ~0.0006, "-0.001")
        , (2, 999.999, "1000.0"), (4, 1E~10, "0.0"), (2, 1E21, "1000000000000000000000.0")
        , (~5, 7.7, "8"), (20, 0.5, "0.5"), (1, 0.05, "0.1"), (1, 0.15, "0.1")
        , (16, 0.1, "0.1"), (17, 0.1, "0.10000000000000001")
        , (20, 0.1, "0.10000000000000000555"), (0, ~2.5, "-2"), (0, ~3.5, "-4"), (0, 0.5, "0") ]
      val () = List.app
                 (fn (n, r, want) =>
                     checkString ("realToFixed " ^ Int.toString n ^ " gives " ^ want)
                       (want, realToFixed n r))
                 fixedCases
      val () = checkString "realToFixed NaN" ("null", realToFixed 3 (0.0 / 0.0))
      val () = checkString "realToFixed infinity" ("null", realToFixed 3 Real.posInf)
      val () = reseed 0wxBEEF
      val sum2 = ref (0w0 : Word32.word)
      val () = forAll ("realToFixed 6 is within half a millionth", 3000,
                 fn () =>
                    let
                      val r = rndDouble (~25, 12)
                      val s = realToFixed 6 r
                      val () = sum2 := hashString (s, !sum2)
                      val t = if String.isPrefix "-" s then "~" ^ String.extract (s, 1, NONE) else s
                    in
                      case Real.fromString t of
                          SOME r' => Real.abs (r - r') <= 5.0000001E~7
                        | NONE => false
                    end)
      val () = check ("checksum of the fixed texts: "
                      ^ Word32.fmt StringCvt.HEX (!sum2)) true
    in () end

  (* ==================================================================== *)

  fun textTests () =
    let
      val () = section "jsonToString"
      val () = checkString "scalars and nesting"
                 (q "{'a':null,'b':[true,false],'c':-12,'d':1.5,'e':{},'f':[],'g':'s'}",
                  jsonToString
                    (JObj [("a", JNull), ("b", JArr [JBool true, JBool false]),
                           ("c", JInt ~12), ("d", JReal 1.5), ("e", JObj []),
                           ("f", JArr []), ("g", JStr "s")]))
      val () = checkString "escapes"
                 ("\"q\\\" b\\\\ n\\n r\\r t\\t b\\b f\\f u\\u0001\\u001f /\"",
                  jsonToString (JStr "q\" b\\ n\n r\r t\t b\b f\f u\^A\^_ /"))
      val () = checkString "a string holding only the byte 0x1f"
                 ("\"\\u001f\"", jsonToString (JStr "\^_"))
      val () = checkString "a string holding only the byte 0x00"
                 ("\"\\u0000\"", jsonToString (JStr "\^@"))
      val () = checkString "the byte 0x7f is not escaped"
                 ("\"\127\"", jsonToString (JStr "\127"))
      val () = checkString "bytes above 0x7f pass through"
                 ("\"\195\169\"", jsonToString (JStr "\195\169"))
      val () = checkString "escaped keys"
                 ("{\"a\\\"b\":1}", jsonToString (JObj [("a\"b", JInt 1)]))
      val () = checkString "a big integer"
                 ("-123456789012345678901234567890",
                  jsonToString (JInt (~123456789012345678901234567890)))
      val () = checkString "non-finite reals are null"
                 ("[null,null,1.0]",
                  jsonToString (JArr [JReal Real.posInf, JReal (0.0 / 0.0), JReal 1.0]))
      val escaped = JObj [("k\n", JStr "\^@\^Z\"\\x"), ("z", JArr [JStr ""])]
      val () = check "escaped text reads back"
                 (eqJson (parseJsonStr (jsonToString escaped), escaped))

      val () = section "toString"
      val sf = Point [~122.4194, 37.7749]
      val () = checkString "a point"
                 (q "{'type':'Point','coordinates':[-122.4194,37.7749]}",
                  toString (Geometry sf))
      val feat = Feature { geometry = SOME sf
                         , properties = JObj [("name", JStr "SF"), ("pop", JInt 815201)]
                         , id = SOME "c1" }
      val () = checkString "a feature"
                 (q "{'type':'Feature','geometry':{'type':'Point','coordinates':[-122.4194,37.7749]},'properties':{'name':'SF','pop':815201},'id':'c1'}",
                  toString (Feat feat))
      val () = checkString "an empty collection"
                 (q "{'type':'FeatureCollection','features':[]}",
                  toString (FeatureCollection []))
      val () = checkString "a non-finite coordinate is written null"
                 (q "{'type':'Point','coordinates':[null,1.0]}",
                  toString (Geometry (Point [Real.posInf, 1.0])))

      val () = section "toStringIndent"
      val () = checkString "indent 2"
                 (q "{\n  'type': 'Feature',\n  'geometry': {\n    'type': 'LineString',\n    'coordinates': [\n      [0.0, 0.5],\n      [1.0, 1.5, 9.0]\n    ]\n  },\n  'properties': {\n    'tags': [\n      'a',\n      1\n    ],\n    'none': {},\n    'nums': [1, 2.5]\n  }\n}",
                  toStringIndent 2
                    (Feat (Feature
                       { geometry = SOME (LineString [[0.0, 0.5], [1.0, 1.5, 9.0]])
                       , properties = JObj [("tags", JArr [JStr "a", JInt 1]),
                                            ("none", JObj []),
                                            ("nums", JArr [JInt 1, JReal 2.5])]
                       , id = NONE })))
      val () = checkString "indent 0 and a negative indent"
                 (toStringIndent 0 (Geometry sf), toStringIndent ~3 (Geometry sf))
      val () = checkString "indent 0"
                 (q "{\n'type': 'Point',\n'coordinates': [-122.4194, 37.7749]\n}",
                  toStringIndent 0 (Geometry sf))
      val () = checkString "jsonToStringIndent on a scalar" ("7", jsonToStringIndent 4 (JInt 7))

      val () = section "toStringPrec"
      val rough = Feature
            { geometry = SOME (LineString [[1.23456789, ~9.87654321], [100.0, 0.00000049]])
            , properties = JObj [("exact", JReal 1.23456789)]
            , id = SOME "r" }
      val () = checkString "coordinates rounded, properties kept"
                 (q "{'type':'Feature','geometry':{'type':'LineString','coordinates':[[1.235,-9.877],[100.0,0.0]]},'properties':{'exact':1.23456789},'id':'r'}",
                  toStringPrec 3 (Feat rough))
      val () = checkString "a collection at 6 places"
                 (q "{'type':'FeatureCollection','features':[{'type':'Feature','geometry':null,'properties':null},{'type':'Feature','geometry':{'type':'Point','coordinates':[0.333333,0.666667]},'properties':{}}]}",
                  toStringPrec 6
                    (FeatureCollection
                       [ Feature {geometry = NONE, properties = JNull, id = NONE}
                       , Feature {geometry = SOME (Point [1.0 / 3.0, 2.0 / 3.0]),
                                  properties = JObj [], id = NONE} ]))
      val () = checkString "an empty collection"
                 (q "{'type':'FeatureCollection','features':[]}",
                  toStringPrec 6 (FeatureCollection []))
      val () = checkString "a bare geometry at 0 places"
                 (q "{'type':'MultiPoint','coordinates':[[2,-2],[0,1]]}",
                  toStringPrec 0 (Geometry (MultiPoint [[1.5, ~2.5], [~0.4, 0.5000001]])))

      val () = section "text round trips"
      val () = reseed 0wx5EED
      val sum = ref (0w0 : Word32.word)
      val () = forAll ("fromJson (toJson v) is v", 2000,
                 fn () =>
                    let val v = rndValue ()
                    in case fromJson (toJson v) of Ok w => eq (v, w) | Err _ => false end)
      val () = forAll ("fromString (toString v) is v", 2000,
                 fn () =>
                    let
                      val v = rndValue ()
                      val s = toString v
                      val () = sum := hashString (s, !sum)
                    in case fromString s of Ok w => eq (v, w) | Err _ => false end)
      val () = forAll ("fromString (toStringIndent 3 v) is v", 1000,
                 fn () =>
                    let
                      val v = rndValue ()
                      val s = toStringIndent 3 v
                      val () = sum := hashString (s, !sum)
                    in case fromString s of Ok w => eq (v, w) | Err _ => false end)
      val () = forAll ("toString agrees with sml-json's writer after a reparse", 1000,
                 fn () =>
                    let val j = toJson (rndValue ())
                    in eqJson (parseJsonStr (jsonToString j),
                               parseJsonStr (JsonPretty.toString j)) end)
      val () = forAll ("toStringPrec 6 keeps the shape and is within half a millionth", 1000,
                 fn () =>
                    let
                      val v = rndValue ()
                      val s = toStringPrec 6 v
                      val () = sum := hashString (s, !sum)
                      fun close (p, q) =
                          List.length p = List.length q
                          andalso ListPair.all (fn (a, b) => Real.abs (a - b) <= 5.0000001E~7) (p, q)
                      fun geoms (Geometry g) = [g]
                        | geoms (Feat (Feature {geometry, ...})) =
                            (case geometry of SOME g => [g] | NONE => [])
                        | geoms (FeatureCollection fs) =
                            List.mapPartial (fn Feature {geometry, ...} => geometry) fs
                    in
                      case fromString s of
                          Ok w =>
                            let val (gs, hs) = (geoms v, geoms w)
                            in
                              List.length gs = List.length hs
                              andalso ListPair.all
                                        (fn (g, h) =>
                                            geometryType g = geometryType h
                                            andalso
                                            let val (p, q) = (positions g, positions h)
                                            in List.length p = List.length q
                                               andalso ListPair.all close (p, q) end)
                                        (gs, hs)
                            end
                        | Err _ => false
                    end)
      val () = check ("checksum of the written documents: "
                      ^ Word32.fmt StringCvt.HEX (!sum)) true
    in () end

  (* ==================================================================== *)

  fun traversalTests () =
    let
      val () = section "traversal and equality"
      val gc = GeometryCollection
                 [ Point [1.0, 2.0]
                 , MultiPolygon [[[[3.0, 4.0], [5.0, 6.0]], [[7.0, 8.0]]], [[[9.0, 10.0]]]]
                 , GeometryCollection [LineString [[11.0, 12.0], [13.0, 14.0]]]
                 , MultiLineString [[[15.0, 16.0]], []]
                 , MultiPoint [[17.0, 18.0, 19.0]]
                 , Polygon [[[20.0, 21.0]]] ]
      val lons = List.map hd (positions gc)
      val () = check "positions are in document order"
                 (realListEq (lons, [1.0, 3.0, 5.0, 7.0, 9.0, 11.0, 13.0, 15.0, 17.0, 20.0]))
      val () = checkInt "foldPositions counts" (10, foldPositions (fn (_, n) => n + 1) 0 gc)
      val () = check "foldPositions visits left to right"
                 (realListEq (List.rev (foldPositions (fn (p, a) => hd p :: a) [] gc), lons))
      val shifted = mapPositions (fn p => List.map (fn x => x + 100.0) p) gc
      val () = check "mapPositions keeps the shape"
                 (eqGeometry (mapPositions (fn p => List.map (fn x => x - 100.0) p) shifted, gc)
                  andalso not (eqGeometry (shifted, gc)))
      val () = check "mapPositions changes every position"
                 (realListEq (List.map hd (positions shifted),
                              List.map (fn x => x + 100.0) lons))
      val () = checkStringList "geometryType"
                 (["Point", "MultiPoint", "LineString", "MultiLineString", "Polygon",
                   "MultiPolygon", "GeometryCollection"],
                  List.map geometryType
                    [Point [], MultiPoint [], LineString [], MultiLineString [],
                     Polygon [], MultiPolygon [], GeometryCollection []])
      val f1 = Feature {geometry = SOME (Point [1.0, 2.0]), properties = JObj [("a", JInt 1)], id = SOME "x"}
      val () = check "mapGeometry reaches features in a collection"
                 (eq (mapGeometry (mapPositions List.rev)
                        (FeatureCollection
                           [f1, Feature {geometry = NONE, properties = JNull, id = NONE}]),
                      FeatureCollection
                        [ Feature {geometry = SOME (Point [2.0, 1.0]),
                                   properties = JObj [("a", JInt 1)], id = SOME "x"}
                        , Feature {geometry = NONE, properties = JNull, id = NONE} ]))
      val () = check "mapGeometry on a bare geometry and a feature"
                 (eq (mapGeometry (fn _ => Point [0.0, 0.0]) (Geometry gc),
                      Geometry (Point [0.0, 0.0]))
                  andalso eq (mapGeometry (fn _ => Point [0.0, 0.0]) (Feat f1),
                              Feat (Feature {geometry = SOME (Point [0.0, 0.0]),
                                             properties = JObj [("a", JInt 1)], id = SOME "x"})))

      fun differs (name, a, b) =
          check ("eq: " ^ name) (eq (a, a) andalso eq (b, b) andalso not (eq (a, b))
                                 andalso not (eq (b, a)))
      val () = differs ("a coordinate", Geometry (Point [1.0, 2.0]), Geometry (Point [1.0, 2.5]))
      val () = differs ("position length", Geometry (Point [1.0, 2.0]), Geometry (Point [1.0, 2.0, 0.0]))
      val () = differs ("list length", Geometry (MultiPoint [[1.0, 2.0]]), Geometry (MultiPoint [[1.0, 2.0], [1.0, 2.0]]))
      val () = differs ("ring grouping", Geometry (Polygon [[[1.0, 2.0], [3.0, 4.0]]]),
                        Geometry (Polygon [[[1.0, 2.0]], [[3.0, 4.0]]]))
      val () = differs ("Polygon and MultiLineString", Geometry (Polygon [[[1.0, 2.0]]]),
                        Geometry (MultiLineString [[[1.0, 2.0]]]))
      val () = differs ("collection member", Geometry (GeometryCollection [Point [1.0, 2.0]]),
                        Geometry (GeometryCollection [Point [1.0, 3.0]]))
      val () = differs ("geometry and feature", Geometry (Point [1.0, 2.0]),
                        Feat (Feature {geometry = SOME (Point [1.0, 2.0]), properties = JNull, id = NONE}))
      val () = differs ("feature id", Feat f1,
                        Feat (Feature {geometry = SOME (Point [1.0, 2.0]), properties = JObj [("a", JInt 1)], id = NONE}))
      val () = differs ("feature properties", Feat f1,
                        Feat (Feature {geometry = SOME (Point [1.0, 2.0]), properties = JObj [("a", JInt 2)], id = SOME "x"}))
      val () = differs ("null geometry", Feat f1,
                        Feat (Feature {geometry = NONE, properties = JObj [("a", JInt 1)], id = SOME "x"}))
      val () = differs ("collection length", FeatureCollection [f1], FeatureCollection [f1, f1])
      val () = check "eqJson: member order matters, JInt is not JReal"
                 (not (eqJson (JObj [("a", JInt 1), ("b", JInt 2)], JObj [("b", JInt 2), ("a", JInt 1)]))
                  andalso not (eqJson (JInt 1, JReal 1.0))
                  andalso not (eqJson (JReal 1.0, JReal 1.5))
                  andalso not (eqJson (JObj [("a", JReal 1.0)], JObj [("a", JReal 2.0)]))
                  andalso eqJson (JArr [JReal 0.0, JStr "s", JBool true, JNull],
                                  JArr [JReal ~0.0, JStr "s", JBool true, JNull])
                  andalso not (eqJson (JArr [JNull], JArr []))
                  andalso not (eqJson (JBool true, JBool false))
                  andalso not (eqJson (JStr "a", JStr "b")))
      val nan = 0.0 / 0.0
      val () = check "a NaN coordinate equals nothing; zeros of either sign are equal"
                 (not (eqGeometry (Point [nan, 1.0], Point [nan, 1.0]))
                  andalso eqGeometry (Point [0.0, 1.0], Point [~0.0, 1.0]))
    in () end

  (* ==================================================================== *)

  fun bboxTests () =
    let
      val () = section "bboxOf"
      fun pt (x, y) = Feature {geometry = SOME (Point [x, y]), properties = JNull, id = NONE}
      val nullFeat = Feature {geometry = NONE, properties = JNull, id = NONE}
      val () = check "a feature"
                 (optBoxEq (bboxOf (Feat (Feature {geometry = SOME (LineString [[3.0, ~2.0], [~1.0, 8.0]]),
                                                   properties = JNull, id = NONE})),
                            SOME (~1.0, ~2.0, 3.0, 8.0)))
      val () = check "a feature with null geometry" (optBoxEq (bboxOf (Feat nullFeat), NONE))
      val () = check "a collection skips null and empty geometries"
                 (optBoxEq (bboxOf (FeatureCollection
                                      [ nullFeat, pt (5.0, 6.0)
                                      , Feature {geometry = SOME (MultiPoint []), properties = JNull, id = NONE}
                                      , pt (~7.0, 9.0), pt (1.0, ~3.0) ]),
                            SOME (~7.0, ~3.0, 5.0, 9.0)))
      val () = check "an empty collection" (optBoxEq (bboxOf (FeatureCollection []), NONE))
      val () = check "only null geometries" (optBoxEq (bboxOf (FeatureCollection [nullFeat, nullFeat]), NONE))
      val () = check "a short position anywhere gives NONE"
                 (optBoxEq (bboxOf (FeatureCollection
                                      [pt (1.0, 2.0),
                                       Feature {geometry = SOME (Point [4.0]), properties = JNull, id = NONE}]),
                            NONE))
      val () = check "altitude is ignored"
                 (optBoxEq (bboxOf (Geometry (MultiPoint [[1.0, 2.0, 50.0], [0.0, 3.0, ~50.0]])),
                            SOME (0.0, 2.0, 1.0, 3.0)))

      val () = reseed 0wxB0B
      fun naive g =
          (* min and max of each axis over the list of positions *)
          case positions g of
              [] => NONE
            | ps =>
                if List.exists (fn p => List.length p < 2) ps then NONE
                else
                  let
                    val xs = List.map hd ps
                    val ys = List.map (fn p => List.nth (p, 1)) ps
                    fun lo (z :: zs) = List.foldl (fn (a, b) => if a < b then a else b) z zs
                      | lo [] = 0.0
                    fun hi (z :: zs) = List.foldl (fn (a, b) => if a > b then a else b) z zs
                      | hi [] = 0.0
                  in SOME (lo xs, lo ys, hi xs, hi ys) end
      val some = ref 0
      val () = forAll ("bboxOpt is the min and max over positions", 3000,
                 fn () =>
                    let
                      val g = rndGeometry 3
                      val b = bboxOpt g
                      val () = case b of SOME _ => some := !some + 1 | NONE => ()
                    in
                      optBoxEq (b, naive g) andalso optBoxEq (bboxOf (Geometry g), b)
                    end)
      val () = check "most of those geometries have a box" (!some > 2000)
      fun union (NONE, b) = b
        | union (a, NONE) = a
        | union (SOME (a1, a2, a3, a4), SOME (b1, b2, b3, b4)) =
            SOME (Real.min (a1, b1), Real.min (a2, b2), Real.max (a3, b3), Real.max (a4, b4))
      val () = forAll ("bboxOf a collection is the union of its features' boxes", 2000,
                 fn () =>
                    let
                      val fs = rndList (6, rndFeature)
                      val each = List.map (fn f => bboxOf (Feat f)) fs
                    in
                      optBoxEq (bboxOf (FeatureCollection fs), List.foldl union NONE each)
                    end)

      val () = section "bbox3"
      fun b3 (name, g, want) =
          check name (case (bbox3 g, want) of
                          (NONE, NONE) => true
                        | (SOME a, SOME b) => realListEq (a, b)
                        | _ => false)
      val () = b3 ("a point", Point [1.0, 2.0, 3.0], SOME [1.0, 2.0, 3.0, 1.0, 2.0, 3.0])
      val () = b3 ("a line", LineString [[1.0, 5.0, ~3.0], [~4.0, 6.0, 30.0], [2.0, ~7.0, 8.0]],
                   SOME [~4.0, ~7.0, ~3.0, 2.0, 6.0, 30.0])
      val () = b3 ("a collection",
                   GeometryCollection [Point [0.0, 0.0, 0.0], Polygon [[[1.0, 1.0, 1.0], [~1.0, ~1.0, ~1.0]]]],
                   SOME [~1.0, ~1.0, ~1.0, 1.0, 1.0, 1.0])
      val () = b3 ("a fourth number is ignored", Point [1.0, 2.0, 3.0, 4.0], SOME [1.0, 2.0, 3.0, 1.0, 2.0, 3.0])
      val () = b3 ("one position without altitude", LineString [[1.0, 5.0, ~3.0], [2.0, 2.0]], NONE)
      val () = b3 ("the first position without altitude", LineString [[2.0, 2.0], [1.0, 5.0, ~3.0]], NONE)
      val () = b3 ("no positions", MultiPoint [], NONE)

      val () = section "bboxWrapped"
      fun bw (name, g, want) = check name (optBoxEq (bboxWrapped g, want))
      val () = bw ("two points either side of the antimeridian",
                   MultiPoint [[170.0, ~10.0], [~175.0, 5.0]], SOME (170.0, ~10.0, ~175.0, 5.0))
      val () = bw ("a line across the antimeridian",
                   LineString [[178.5, ~17.0], [179.9, ~16.0], [~179.0, ~16.5], [~178.25, ~18.0]],
                   SOME (178.5, ~18.0, ~178.25, ~16.0))
      val () = bw ("data that does not cross is the ordinary box",
                   LineString [[~10.0, 1.0], [30.0, 2.0], [5.0, ~4.0]], SOME (~10.0, ~4.0, 30.0, 2.0))
      val () = bw ("a tie prefers the ordinary box",
                   MultiPoint [[~90.0, 0.0], [90.0, 0.0]], SOME (~90.0, 0.0, 90.0, 0.0))
      val () = bw ("one point", Point [12.0, 34.0], SOME (12.0, 34.0, 12.0, 34.0))
      val () = bw ("three clusters: the widest gap is left out",
                   MultiPoint [[~170.0, 0.0], [~60.0, 1.0], [100.0, 2.0], [~50.0, 3.0]],
                   SOME (100.0, 0.0, ~50.0, 3.0))
      val () = bw ("180 and -180 are the same meridian",
                   MultiPoint [[180.0, 1.0], [~180.0, 2.0]], SOME (180.0, 1.0, ~180.0, 2.0))
      val () = bw ("order of the positions does not matter",
                   MultiPoint [[~175.0, 5.0], [170.0, ~10.0]], SOME (170.0, ~10.0, ~175.0, 5.0))
      val () = bw ("inside a collection",
                   GeometryCollection [Point [175.0, 0.0], Polygon [[[~179.0, 1.0], [~170.0, 2.0]]]],
                   SOME (175.0, 0.0, ~170.0, 2.0))
      val () = bw ("no positions", Polygon [], NONE)
      val () = bw ("a short position", MultiPoint [[1.0, 2.0], [3.0]], NONE)
      val () = bw ("a longitude past 180", MultiPoint [[1.0, 2.0], [181.0, 0.0]], NONE)
      val () = bw ("a longitude below -180", Point [~180.5, 0.0], NONE)
      val () = bw ("a NaN longitude", MultiPoint [[0.0 / 0.0, 2.0], [1.0, 0.0]], NONE)
      (* a wrapped box is never wider than the ordinary one and holds every
         longitude *)
      val () = reseed 0wxFACE
      fun inRange g =
          List.all (fn (lon :: _ :: _) => lon >= ~180.0 andalso lon <= 180.0 | _ => false) (positions g)
      val crossing = ref 0
      val () = forAll ("the wrapped box holds every longitude and is no wider", 3000,
                 fn () =>
                    let val g = mapPositions (fn p => hd p :: List.map (fn y => y / 2.0) (tl p))
                                             (rndGeometry 2)
                    in
                      case (bboxWrapped g, bboxOpt g) of
                          (NONE, NONE) => true
                        | (NONE, SOME _) => not (inRange g)
                        | (SOME (w, s, e, n), SOME (w0, s0, e0, n0)) =>
                            let
                              val () = if w > e then crossing := !crossing + 1 else ()
                              fun holds lon = if w <= e then lon >= w andalso lon <= e
                                              else lon >= w orelse lon <= e
                              val width = if w <= e then e - w else e + 360.0 - w
                            in
                              inRange g
                              andalso Real.== (s, s0) andalso Real.== (n, n0)
                              andalso width <= e0 - w0
                              andalso List.all (fn p => holds (hd p)) (positions g)
                            end
                        | _ => false
                    end)
      val () = check "several hundred of those boxes cross the antimeridian" (!crossing > 300)

      val () = section "bboxToJson"
      val () = check "four reals in order"
                 (eqJson (bboxToJson (1.0, 2.0, 3.0, 4.0),
                          JArr [JReal 1.0, JReal 2.0, JReal 3.0, JReal 4.0]))
    in () end

  (* ==================================================================== *)

  fun validateTests () =
    let
      val () = section "validate"
      fun show xs = List.map (fn (p, i) => p ^ " " ^ issueToString i) xs
      fun issues (name, v, want) = checkStringList name (want, show (validate v))
      val ccw = [[0.0, 0.0], [4.0, 0.0], [4.0, 4.0], [0.0, 4.0], [0.0, 0.0]]
      val cw = List.rev ccw
      val holeCw = [[1.0, 1.0], [1.0, 2.0], [2.0, 2.0], [2.0, 1.0], [1.0, 1.0]]
      val holeCcw = List.rev holeCw
      val () = issues ("a sound polygon with a hole", Geometry (Polygon [ccw, holeCw]), [])
      val () = issues ("a sound collection",
                 FeatureCollection
                   [ Feature {geometry = SOME (Point [180.0, ~90.0, 12.0]), properties = JObj [], id = NONE}
                   , Feature {geometry = NONE, properties = JNull, id = NONE}
                   , Feature {geometry = SOME (GeometryCollection [LineString [[0.0, 0.0], [1.0, 1.0]], MultiPoint []]),
                              properties = JObj [("a", JInt 1)], id = SOME "i"} ], [])
      val () = issues ("a line of one position", Geometry (LineString [[1.0, 2.0]]),
                       ["/coordinates LineString has 1 positions, fewer than 2"])
      val () = issues ("an empty line inside a MultiLineString",
                       Geometry (MultiLineString [[[1.0, 2.0], [3.0, 4.0]], []]),
                       ["/coordinates/1 LineString has 0 positions, fewer than 2"])
      val () = issues ("a ring of three positions",
                       Geometry (Polygon [[[0.0, 0.0], [1.0, 0.0], [0.0, 0.0]]]),
                       ["/coordinates/0 ring has 3 positions, fewer than 4"])
      val () = issues ("an open ring",
                       Geometry (Polygon [[[0.0, 0.0], [4.0, 0.0], [4.0, 4.0], [0.0, 4.0]]]),
                       ["/coordinates/0 ring is not closed"])
      val () = issues ("an empty ring", Geometry (Polygon [[]]),
                       ["/coordinates/0 ring has 0 positions, fewer than 4"])
      val () = issues ("a clockwise exterior", Geometry (Polygon [cw]),
                       ["/coordinates/0 exterior ring is clockwise"])
      val () = issues ("a counter-clockwise hole", Geometry (Polygon [ccw, holeCw, holeCcw]),
                       ["/coordinates/2 interior ring is counter-clockwise"])
      val () = issues ("windings inside a MultiPolygon",
                       Geometry (MultiPolygon [[ccw], [cw, holeCcw]]),
                       ["/coordinates/1/0 exterior ring is clockwise",
                        "/coordinates/1/1 interior ring is counter-clockwise"])
      val () = issues ("longitude and latitude out of range",
                       Geometry (MultiPoint [[180.0, 90.0], [180.5, ~90.25], [~181.0, 0.0]]),
                       ["/coordinates/1 longitude 180.5 is outside -180..180",
                        "/coordinates/1 latitude -90.25 is outside -90..90",
                        "/coordinates/2 longitude -181.0 is outside -180..180"])
      val () = issues ("non-finite coordinates",
                       Geometry (LineString [[0.0, 0.0 / 0.0], [Real.posInf, 1.0], [1.0, 2.0, Real.negInf]]),
                       ["/coordinates/0 coordinate 1 is not a finite number",
                        "/coordinates/1 coordinate 0 is not a finite number",
                        "/coordinates/2 coordinate 2 is not a finite number"])
      val () = issues ("positions too short and too long",
                       Geometry (MultiPoint [[1.0], [], [1.0, 2.0, 3.0, 4.0], [1.0, 2.0, 3.0]]),
                       ["/coordinates/0 position has 1 numbers, fewer than 2",
                        "/coordinates/1 position has 0 numbers, fewer than 2",
                        "/coordinates/2 position has 4 numbers, more than 3"])
      val () = issues ("a nested collection",
                       Geometry (GeometryCollection
                                   [Point [1.0, 2.0],
                                    GeometryCollection [GeometryCollection [], Point [200.0, 0.0]]]),
                       ["/geometries/1 GeometryCollection nested in a GeometryCollection",
                        "/geometries/1/geometries/0 GeometryCollection nested in a GeometryCollection",
                        "/geometries/1/geometries/1/coordinates longitude 200.0 is outside -180..180"])
      (* collections inside 16 others are not looked into: paths are text, and
         without a limit 10,000 levels gave 650 megabytes of it *)
      fun nest (0, g) = g
        | nest (k, g) = nest (k - 1, GeometryCollection [g])
      fun down k = String.concat (List.tabulate (k, fn _ => "/geometries/0"))
      val far = Point [200.0, 0.0]
      val () = check "sixteen collections are checked to the bottom"
                 (let val xs = show (validateGeometry (nest (16, far)))
                  in List.length xs = 16
                     andalso List.last xs = down 16 ^ "/coordinates longitude 200.0 is outside -180..180"
                  end)
      val () = check "the seventeenth is reported and not looked into"
                 (let val xs = show (validateGeometry (nest (17, far)))
                  in List.length xs = 16
                     andalso List.nth (xs, 14) = down 15 ^ " GeometryCollection nested in a GeometryCollection"
                     andalso List.last xs = down 16 ^ " GeometryCollection inside 16 others; its contents were not checked"
                  end)
      fun pathBytes g = List.foldl (fn ((p, _), a) => a + String.size p) 0 (validateGeometry g)
      fun badEverywhere (0, g) = g
        | badEverywhere (k, g) = badEverywhere (k - 1, GeometryCollection [far, g])
      val () = check "paths stay short at 3000 levels"
                 (pathBytes (nest (3000, far)) < 10000
                  andalso pathBytes (nest (3000, MultiPoint (List.tabulate (3000, fn _ => [200.0, 0.0])))) < 10000
                  andalso pathBytes (badEverywhere (3000, far)) < 10000)
      val () = issues ("properties that are not an object",
                       Feat (Feature {geometry = NONE, properties = JInt 5, id = NONE}),
                       ["/properties properties is neither an object nor null"])
      val () = issues ("paths inside a collection, in document order",
                       FeatureCollection
                         [ Feature {geometry = SOME (Point [1.0, 2.0]), properties = JArr [], id = NONE}
                         , Feature {geometry = SOME (Polygon [ccw, [[1.0, 1.0], [1.0, 95.0]]]),
                                    properties = JStr "p", id = NONE} ],
                       ["/features/0/properties properties is neither an object nor null",
                        "/features/1/geometry/coordinates/1 ring has 2 positions, fewer than 4",
                        "/features/1/geometry/coordinates/1 ring is not closed",
                        "/features/1/geometry/coordinates/1/1 latitude 95.0 is outside -90..90",
                        "/features/1/properties properties is neither an object nor null"])
      val () = checkStringList "validateGeometry"
                 (["/coordinates LineString has 0 positions, fewer than 2"],
                  show (validateGeometry (LineString [])))
      (* a 400-digit integer coordinate parses to infinity; validate says so
         and toString writes null *)
      val huge = "{\"type\":\"Point\",\"coordinates\":[1" ^ CharVector.tabulate (400, fn _ => #"0") ^ ",0]}"
      val () = check "a 400-digit coordinate is reported as not finite"
                 (case fromString huge of
                      Ok v => show (validate v) = ["/coordinates coordinate 0 is not a finite number"]
                              andalso toString v = q "{'type':'Point','coordinates':[null,0.0]}"
                    | Err _ => false)
      val () = forAll ("validate finds nothing in points within range", 500,
                 fn () => let val x = Real.fromInt (rnd 361 - 180)
                              val y = Real.fromInt (rnd 181 - 90)
                          in null (validate (Geometry (Point [x, y]))) end)

      val () = section "signedArea and rewind"
      val () = checkReal "counter-clockwise square" (16.0, signedArea ccw)
      val () = checkReal "clockwise square" (~16.0, signedArea cw)
      val () = checkReal "the closing edge is implied"
                 (16.0, signedArea [[0.0, 0.0], [4.0, 0.0], [4.0, 4.0], [0.0, 4.0]])
      val () = checkReal "a triangle" (6.0, signedArea [[1.0, 1.0], [5.0, 1.0], [1.0, 4.0]])
      val () = checkReal "short positions are skipped"
                 (16.0, signedArea [[0.0, 0.0], [9.0], [4.0, 0.0], [], [4.0, 4.0], [0.0, 4.0]])
      val () = checkReal "fewer than three points" (0.0, signedArea [[0.0, 0.0], [4.0, 0.0]])
      val () = checkReal "no points" (0.0, signedArea [])
      (* values from exact rational arithmetic, rounded once *)
      fun area (name, want, ring) = checkString name (want, realToString (signedArea ring))
      val small = [[123.4567, 45.6789], [123.4567001, 45.6789], [123.4567001, 45.6789001], [123.4567, 45.6789001]]
      val sliver = [[100.1, 45.1], [110.1, 55.1], [110.1, 55.10000000000001], [100.1, 45.10000000000001]]
      val () = area ("a square of a centimetre", "1.0000000944264694e-14", small)
      val () = area ("the same the other way round", "-1.0000000944264694e-14", List.rev small)
      val () = area ("a sliver one rounding step wide", "7.105427357601002e-14", sliver)
      val () = area ("three doubles not quite on a line", "2.0816681711721685e-17", [[0.1, 0.3], [0.2, 0.6], [0.7, 2.1]])
      val () = area ("a small triangle far out", "5.00000000487171e285",
                     [[1E150, 1E150], [1.0000001E150, 1E150], [1.0000001E150, 1.0000001E150]])
      val () = area ("an area in the subnormal range", "5e-324", [[0.0, 0.0], [3E~162, 0.0], [0.0, 3E~162]])
      fun tiny (m, e) = Real.fromManExp {man = Real.fromInt m, exp = e}
      (* one and a half steps less a little: rounding to 53 bits and then to
         the subnormal grid would give two steps *)
      val () = area ("a subnormal area is rounded once", "5e-324",
                     [[0.0, 0.0], [tiny (402653187, ~564), 0.0], [0.0, tiny (134217727, ~564)]])
      (* exactly no area, but the products underflow to a sum of one step *)
      val () = check "underflow does not invent a direction"
                 (let val r = List.map (fn (x, y) => [tiny (x, ~540), tiny (y, ~540)])
                                       [(0, 0), (6, ~4), (3, 4), (~6, 2), (6, 9)]
                  in Real.== (signedArea r, 0.0)
                     andalso eqGeometry (rewind (Polygon [r, r]), Polygon [r, r])
                     andalso eqGeometry (rewind (Polygon [List.rev r, List.rev r]), Polygon [List.rev r, List.rev r]) end)
      val () = check "an area too large for a double"
                 (Real.== (signedArea [[1E200, 1E200], [3E200, 1E200], [3E200, 3E200]], Real.posInf)
                  andalso Real.== (signedArea [[3E200, 3E200], [3E200, 1E200], [1E200, 1E200]], Real.negInf))
      val () = check "no number for a ring that is not finite"
                 (Real.isNan (signedArea [[0.0, 0.0], [Real.posInf, 0.0], [0.0, 1.0]])
                  andalso Real.isNan (signedArea [[0.0 / 0.0, 0.0], [1.0, 0.0], [0.0, 1.0]]))
      fun leaves ring = eqGeometry (rewind (Polygon [ring]), Polygon [ring])
      fun turns ring = eqGeometry (rewind (Polygon [ring]), Polygon [List.rev ring])
      val () = check "rewind and validate get small and thin rings right"
                 (List.all (fn r => leaves r andalso turns (List.rev r)
                                    andalso null (validateGeometry (Polygon [r @ [hd r]]))
                                    andalso show (validateGeometry (Polygon [List.rev (r @ [hd r])]))
                                            = ["/coordinates/0 exterior ring is clockwise"])
                           [small, sliver])
      val () = check "an area that rounds to zero still has a direction"
                 (let val r = [[0.0, 0.0], [1E~170, 0.0], [0.0, 1E~170]]
                  in Real.== (signedArea r, 0.0) andalso leaves r andalso turns (List.rev r) end)
      val () = reseed 0wxA5EA
      val () = forAll ("squares of 1e-9 to 2e-6 degrees keep their winding", 4000,
                 fn () =>
                    let
                      fun c (whole, part) = (Real.fromInt whole * 1E9 + Real.fromInt part) / 1E9
                      val (x, y) = (rnd 179, rnd 89)
                      val (u, v, k) = (rnd 1000000, rnd 1000000, 1 + rnd (if rnd 2 = 0 then 100 else 2000))
                      val r = [[c (x, u), c (y, v)], [c (x, u + k), c (y, v)],
                               [c (x, u + k), c (y, v + k)], [c (x, u), c (y, v + k)]]
                    in leaves r andalso turns (List.rev r) end)
      (* nearly collinear points on a grid of 2^-44, against the area in
         whole numbers of grid steps *)
      val () = forAll ("thin rings agree with whole-number arithmetic", 2000,
                 fn () =>
                    let
                      fun big () : IntInf.int = IntInf.fromInt (rnd 16777216) * 16777216 + IntInf.fromInt (rnd 16777216)
                      val (x, y, dx, dy) = (big (), big (), big (), big ())
                      val pts = List.tabulate (3 + rnd 4, fn _ =>
                                  let val k = IntInf.fromInt (rnd 8)
                                  in (x + k * dx + IntInf.fromInt (rnd 3), y + k * dy + IntInf.fromInt (rnd 3)) end)
                      fun cross ((a, b), (c, d)) : IntInf.int = a * d - c * b
                      fun sum (p, q :: r, s) = sum (q, r, s + cross (p, q))
                        | sum (p, [], s) = s + cross (p, hd pts)
                      val want = IntInf.sign (sum (hd pts, tl pts, 0))
                      fun real n = Real.fromManExp {man = Real.fromLargeInt n, exp = ~44}
                      val ring = List.map (fn (a, b) => [real a, real b]) pts
                    in
                      Real.sign (signedArea ring) = want
                      andalso (if want < 0 then turns ring else leaves ring)
                    end)
      val () = check "rewind fixes a polygon"
                 (eqGeometry (rewind (Polygon [cw, holeCcw, holeCw]), Polygon [ccw, holeCw, holeCw]))
      val () = check "rewind leaves a sound polygon alone"
                 (eqGeometry (rewind (Polygon [ccw, holeCw]), Polygon [ccw, holeCw]))
      val () = check "rewind inside MultiPolygon and collections"
                 (eqGeometry (rewind (GeometryCollection
                                        [MultiPolygon [[cw], [ccw, holeCcw]], LineString cw,
                                         GeometryCollection [Polygon [cw]]]),
                              GeometryCollection
                                [MultiPolygon [[ccw], [ccw, holeCw]], LineString cw,
                                 GeometryCollection [Polygon [ccw]]]))
      val () = check "rewind leaves other geometries alone"
                 (eqGeometry (rewind (MultiLineString [cw]), MultiLineString [cw])
                  andalso eqGeometry (rewind (Point [1.0, 2.0]), Point [1.0, 2.0]))
      val () = check "rewind leaves a ring of no area alone"
                 (eqGeometry (rewind (Polygon [[[0.0, 0.0], [1.0, 1.0], [2.0, 2.0], [0.0, 0.0]]]),
                              Polygon [[[0.0, 0.0], [1.0, 1.0], [2.0, 2.0], [0.0, 0.0]]]))
      val () = reseed 0wxD1CE
      fun isWinding (_, ExteriorClockwise) = true
        | isWinding (_, HoleCounterClockwise) = true
        | isWinding _ = false
      val flipped = ref 0
      val () = forAll ("after rewind no winding issue remains, and rewind is idempotent", 2000,
                 fn () =>
                    let
                      (* closed rings with integer corners *)
                      fun ring () =
                          let val ps = List.tabulate (3 + rnd 4, fn _ =>
                                         [Real.fromInt (rnd 41 - 20), Real.fromInt (rnd 41 - 20)])
                          in ps @ [hd ps] end
                      val g = MultiPolygon (List.tabulate (1 + rnd 3, fn _ =>
                                List.tabulate (1 + rnd 3, fn _ => ring ())))
                      val r = rewind g
                      val () = if List.exists isWinding (validateGeometry g)
                               then flipped := !flipped + 1 else ()
                    in
                      not (List.exists isWinding (validateGeometry r))
                      andalso eqGeometry (rewind r, r)
                      andalso List.length (positions r) = List.length (positions g)
                    end)
      val () = check "most of those polygons needed rewinding" (!flipped > 1000)
    in () end

  (* ==================================================================== *)

  fun docTests () =
    let
      val () = section "GeoJsonDoc"
      fun doc text = case D.fromString (q text) of
                         Ok d => d
                       | Err e => raise Fail ("doc: " ^ e)
      val pointText = "{'type':'Point','bbox':[1.0,2.0,1.0,2.0],'coordinates':[1.0,2.0],'crs':{'name':'x'},'note':'n'}"
      val () = check "a point keeps bbox and foreign members"
                 (D.eq (doc pointText,
                        D.Geometry (D.Geom (D.Point [1.0, 2.0],
                                            { bbox = SOME [1.0, 2.0, 1.0, 2.0]
                                            , foreign = [("crs", JObj [("name", JStr "x")]),
                                                         ("note", JStr "n")] }))))
      val () = checkString "and writes them back" (q pointText, D.toString (doc pointText))
      val () = check "GeoJson.fromJson drops them"
                 (case fromString (q pointText) of
                      Ok v => toString v = q "{'type':'Point','coordinates':[1.0,2.0]}"
                    | Err _ => false)
      val featText = "{'type':'Feature','bbox':[0.0,0.0,0.0,1.0,1.0,9.0],'geometry':{'type':'LineString','coordinates':[[0.0,0.0,0.0],[1.0,1.0,9.0]],'style':'dashed'},'properties':{'k':1},'id':-7,'title':'t'}"
      val () = checkString "a feature with a numeric id round-trips as a number"
                 (q featText, D.toString (doc featText))
      val () = check "the id is an integer"
                 (case doc featText of
                      D.Feat (D.Feature {id = SOME (IdInt n), ...}) => n = ~7
                    | _ => false)
      val () = check "strip gives what GeoJson.fromJson gives"
                 (case fromString (q featText) of
                      Ok v => eq (D.strip (doc featText), v)
                              andalso (case v of Feat (Feature {id = SOME "-7", ...}) => true | _ => false)
                    | Err _ => false)
      val () = checkString "a real id stays a real"
                 (q "{'type':'Feature','geometry':null,'properties':null,'id':0.25}",
                  D.toString (doc "{'id':0.25,'type':'Feature','properties':null,'geometry':null}"))
      val () = checkString "a string id stays a string"
                 (q "{'type':'Feature','geometry':null,'properties':null,'id':'0.25'}",
                  D.toString (doc "{'id':'0.25','type':'Feature','properties':null,'geometry':null}"))
      val fcText = "{'type':'FeatureCollection','bbox':[-1.0,-2.0,3.0,4.0],'features':[{'type':'Feature','geometry':{'type':'GeometryCollection','bbox':[5,6,7,8],'geometries':[{'type':'Point','coordinates':[5.0,6.0],'a':1},{'type':'GeometryCollection','geometries':[],'b':[]}],'c':null},'properties':{}}],'generator':'test','count':1}"
      val fcOut = "{'type':'FeatureCollection','bbox':[-1.0,-2.0,3.0,4.0],'features':[{'type':'Feature','geometry':{'type':'GeometryCollection','bbox':[5.0,6.0,7.0,8.0],'geometries':[{'type':'Point','coordinates':[5.0,6.0],'a':1},{'type':'GeometryCollection','geometries':[],'b':[]}],'c':null},'properties':{}}],'generator':'test','count':1}"
      val () = checkString "a collection with extras at every level"
                 (q fcOut, D.toString (doc fcText))
      val () = check "reading the written text gives an equal document"
                 (D.eq (doc fcOut, doc fcText))
      val () = checkString "members are written in the fixed order"
                 (q "{'type':'Point','bbox':[0.0,0.0,0.0,0.0],'coordinates':[0.0,0.0],'z':1,'a':2}",
                  D.toString (doc "{'z':1,'coordinates':[0.0,0.0],'a':2,'bbox':[0,0,0,0],'type':'Point'}"))
      val () = checkString "a member of another type is foreign"
                 (q "{'type':'Point','coordinates':[0.0,0.0],'geometries':[],'features':3}",
                  D.toString (doc "{'type':'Point','geometries':[],'coordinates':[0.0,0.0],'features':3}"))
      val () = checkString "toStringIndent"
                 (q "{\n 'type': 'Point',\n 'bbox': [1.0, 2.0, 1.0, 2.0],\n 'coordinates': [1.0, 2.0],\n 'crs': {\n  'name': 'x'\n },\n 'note': 'n'\n}",
                  D.toStringIndent 1 (doc pointText))
      val () = check "eq sees a different bbox, foreign member or id"
                 (not (D.eq (doc pointText, doc "{'type':'Point','bbox':[1.0,2.0,1.0,2.5],'coordinates':[1.0,2.0],'crs':{'name':'x'},'note':'n'}"))
                  andalso not (D.eq (doc pointText, doc "{'type':'Point','coordinates':[1.0,2.0],'crs':{'name':'x'},'note':'n'}"))
                  andalso not (D.eq (doc pointText, doc "{'type':'Point','bbox':[1.0,2.0,1.0,2.0],'coordinates':[1.0,2.0],'crs':{'name':'y'},'note':'n'}"))
                  andalso not (D.eq (doc pointText, doc "{'type':'Point','bbox':[1.0,2.0,1.0,2.0],'coordinates':[1.0,2.0],'note':'n'}"))
                  andalso not (D.eq (doc "{'type':'Feature','geometry':null,'properties':null,'id':1}",
                                     doc "{'type':'Feature','geometry':null,'properties':null,'id':1.0}"))
                  andalso not (D.eq (doc "{'type':'Feature','geometry':null,'properties':null,'id':1}",
                                     doc "{'type':'Feature','geometry':null,'properties':null,'id':'1'}"))
                  andalso not (D.eq (doc "{'type':'FeatureCollection','features':[]}",
                                     doc "{'type':'FeatureCollection','features':[],'x':1}")))

      (* numbers are doubles; whole numbers outside coordinates and bbox are not *)
      val () = checkString "whole numbers above 2^53"
                 (q "{'type':'Feature','geometry':{'type':'Point','coordinates':[9007199254740992.0,2.0]},'properties':{'n':9007199254740993},'id':9007199254740993}",
                  D.toString (doc "{'type':'Feature','geometry':{'type':'Point','coordinates':[9007199254740993,2]},'properties':{'n':9007199254740993},'id':9007199254740993}"))

      fun docIssues (name, text, want) =
          checkStringList ("validate: " ^ name)
            (want, List.map (fn (p, i) => p ^ " " ^ issueToString i) (D.validate (doc text)))
      val () = docIssues ("boxes of four and six numbers",
                          "{'type':'Feature','bbox':[1,2,1,2],'geometry':{'type':'Point','bbox':[1,2,3,1,2,3],'coordinates':[1,2,3]},'properties':{},'geometry2':0}", [])
      val () = docIssues ("boxes of other lengths",
                          "{'type':'FeatureCollection','bbox':[],'features':[{'type':'Feature','bbox':[1,2,3],'properties':{},'geometry':{'type':'GeometryCollection','geometries':[{'type':'Point','coordinates':[1,2],'bbox':[1,2,3,4,5]}]}}]}",
                          ["/bbox bbox has 0 numbers, not 4 or 6",
                           "/features/0/bbox bbox has 3 numbers, not 4 or 6",
                           "/features/0/geometry/geometries/0/bbox bbox has 5 numbers, not 4 or 6"])
      val () = docIssues ("a box number that is not finite",
                          "{'type':'Point','coordinates':[1,2],'bbox':[1,2,1" ^ CharVector.tabulate (400, fn _ => #"0") ^ ",2]}",
                          ["/bbox coordinate 2 is not a finite number"])
      val () = docIssues ("members of other types",
                          "{'type':'FeatureCollection','properties':{},'geometry':null,'coordinates':[],'geometries':[],'features':[{'type':'Feature','coordinates':[],'features':[],'geometries':[],'properties':{},'geometry':{'type':'Point','coordinates':[1,2],'geometry':null,'properties':1,'features':[],'geometries':[]}}]}",
                          [ "/properties member \"properties\" is not allowed here"
                          , "/geometry member \"geometry\" is not allowed here"
                          , "/coordinates member \"coordinates\" is not allowed here"
                          , "/geometries member \"geometries\" is not allowed here"
                          , "/features/0/coordinates member \"coordinates\" is not allowed here"
                          , "/features/0/features member \"features\" is not allowed here"
                          , "/features/0/geometries member \"geometries\" is not allowed here"
                          , "/features/0/geometry/geometry member \"geometry\" is not allowed here"
                          , "/features/0/geometry/properties member \"properties\" is not allowed here"
                          , "/features/0/geometry/features member \"features\" is not allowed here" ])
      val () = docIssues ("the issues of GeoJson.validate follow",
                          "{'type':'Point','coordinates':[200,0],'bbox':[1]}",
                          ["/bbox bbox has 1 numbers, not 4 or 6",
                           "/coordinates longitude 200.0 is outside -180..180"])
      val () = check "validate: short paths at 3000 levels"
                 (let
                    fun wrap (0, d) = d
                      | wrap (k, d) = wrap (k - 1, D.Geom (D.Collection [d], {bbox = SOME [], foreign = []}))
                    val xs = D.validate (D.Geometry (wrap (3000, D.Geom (D.Point [1.0, 2.0], D.noExtra))))
                  in
                    List.length xs = 32
                    andalso List.foldl (fn ((p, _), a) => a + String.size p) 0 xs < 10000
                  end)

      fun docErr (name, text, want) =
          checkString name (want, case D.fromString (q text) of Ok _ => "<Ok>" | Err m => m)
      val () = docErr ("bbox that is not an array",
                       "{'type':'Point','coordinates':[1.0,2.0],'bbox':'none'}",
                       "/bbox: bbox must be an array of numbers")
      val () = docErr ("bbox holding a string, in a nested geometry",
                       "{'type':'Feature','properties':{},'geometry':{'type':'GeometryCollection','geometries':[{'type':'Point','coordinates':[1.0,2.0],'bbox':[1.0,'x']}]}}",
                       "/geometry/geometries/0/bbox: bbox must be an array of numbers")
      val () = docErr ("bbox of a feature in a collection",
                       "{'type':'FeatureCollection','features':[{'type':'Feature','properties':{},'geometry':null,'bbox':null}]}",
                       "/features/0/bbox: bbox must be an array of numbers")
      val () = docErr ("a coordinate error keeps its whole path",
                       "{'type':'FeatureCollection','features':[{'type':'Feature','properties':{},'geometry':{'type':'GeometryCollection','geometries':[{'type':'LineString','coordinates':[[1.0,2.0],[3.0,'x']]}]}}]}",
                       "/features/0/geometry/geometries/0/coordinates/1/1: expected a number")
      val () = docErr ("a feature where a geometry belongs",
                       "{'type':'GeometryCollection','geometries':[{'type':'Feature','geometry':null,'properties':{}}]}",
                       "/geometries/0/type: unknown geometry type: Feature")
      val () = check "a syntax error is the JSON parser's message"
                 (case D.fromString "{\"type\":" of
                      Err m => String.isPrefix "parse error at line 1, column 9" m
                    | Ok _ => false)
      (* every error case of GeoJson is an error here too, with the same text *)
      val () =
        List.app
          (fn (text, _, path, msgE) =>
              let val label = if path = "" then msgE else path ^ ": " ^ msgE
              in docErr ("same error as fromJsonE: " ^ label, text, label) end)
          errorCases

      val () = reseed 0wxD0C
      val () = forAll ("strip (lift v) is v, and lift writes what toJson writes", 2000,
                 fn () =>
                    let val v = rndValue ()
                    in eq (D.strip (D.lift v), v)
                       andalso eqJson (D.toJson (D.lift v), toJson v) end)
      (* documents with extras sprinkled in: reading and writing is the
         identity on the tree, and strip matches GeoJson.fromJson *)
      fun sprinkle j =
          case j of
              JObj kvs =>
                let
                  val kvs = List.map (fn (k, v) => (k, if k = "properties" then v else sprinkle v)) kvs
                  val kvs = if rnd 2 = 0 then kvs @ [("x-" ^ Int.toString (rnd 9), JArr [JInt 1, JNull])] else kvs
                  val kvs = if rnd 2 = 0
                            then ("bbox", JArr (List.tabulate (4, fn _ => JReal (rndCoord ())))) :: kvs
                            else kvs
                in JObj kvs end
            | JArr xs => JArr (List.map sprinkle xs)
            | _ => j
      fun numericId j =
          case j of
              JObj kvs => JObj (List.map (fn ("id", _) => ("id", if rnd 2 = 0 then JInt (IntInf.fromInt (rnd 100 - 50)) else JReal (rndCoord ()))
                                           | m => m) kvs)
            | _ => j
      val () = forAll ("documents with extras survive reading and writing", 2000,
                 fn () =>
                    let val j = numericId (sprinkle (toJson (rndValue ())))
                    in
                      case D.fromJson j of
                          OkE d =>
                            (case (D.fromJson (D.toJson d), fromJson j) of
                                 (OkE d', Ok v) =>
                                   D.eq (d, d') andalso eq (D.strip d, v)
                                   andalso (case D.fromString (D.toString d) of
                                                Ok d'' => D.eq (d, d'')
                                              | Err _ => false)
                               | _ => false)
                        | ErrE _ => false
                    end)
    in () end

  (* ==================================================================== *)

  fun largeTests () =
    let
      val () = section "large inputs"
      val n = 10000
      (* a closed ring of n + 1 positions round a circle of radius 50,
         counter-clockwise *)
      val ring =
          let
            val pts = List.tabulate (n, fn i =>
                        let val a = 2.0 * Math.pi * Real.fromInt i / Real.fromInt n
                        in [Real.realRound (50.0 * Math.cos a * 1000.0) / 1000.0,
                            Real.realRound (50.0 * Math.sin a * 1000.0) / 1000.0] end)
          in pts @ [hd pts] end
      val line = LineString ring
      val poly = Polygon [List.rev ring]
      val () = checkInt "positions of a long line" (n + 1, List.length (positions line))
      val () = checkInt "foldPositions" (n + 1, foldPositions (fn (_, k) => k + 1) 0 line)
      val text = toString (Geometry line)
      val () = check "toString of a long line is a few hundred kilobytes" (String.size text > 100000)
      val () = check "fromString reads it back"
                 (case fromString text of Ok v => eq (v, Geometry line) | Err _ => false)
      val () = check "fromJsonE agrees with fromJson on it"
                 (case (fromJsonE (toJson (Geometry line)), fromJson (toJson (Geometry line))) of
                      (OkE a, Ok b) => eq (a, b) | _ => false)
      val () = check "toStringPrec and toStringIndent"
                 (String.size (toStringPrec 2 (Geometry line)) > 50000
                  andalso String.size (toStringIndent 2 (Geometry line)) > String.size text)
      val () = check "bboxOf"
                 (optBoxEq (bboxOf (Geometry line), SOME (~50.0, ~50.0, 50.0, 50.0)))
      val () = check "bbox3 without altitudes" (not (isSome (bbox3 line)))
      val () = check "bboxWrapped of a full circle is the ordinary box"
                 (optBoxEq (bboxWrapped line, SOME (~50.0, ~50.0, 50.0, 50.0)))
      val () = check "mapPositions"
                 (optBoxEq (bboxOpt (mapPositions (fn p => List.map (fn x => x + 1.0) p) line),
                            SOME (~49.0, ~49.0, 51.0, 51.0)))
      val () = checkStringList "validate a long clockwise ring"
                 (["/coordinates/0 exterior ring is clockwise"],
                  List.map (fn (p, i) => p ^ " " ^ issueToString i) (validate (Geometry poly)))
      val () = check "rewind a long ring"
                 (eqGeometry (rewind poly, Polygon [ring]))
      val () = checkRealTol 1.0 "its area is close to a circle's"
                 (Math.pi * 2500.0, signedArea ring)
    in () end

  (* kept apart from the ring above so that it can be collected first *)
  fun largeCollectionTests () =
    let
      val n = 5000
      val feats = List.tabulate (n, fn i =>
                    Feature { geometry = SOME (Point [Real.fromInt (i mod 360 - 180), Real.fromInt (i mod 180 - 90)])
                            , properties = JObj [("i", JInt (IntInf.fromInt i))]
                            , id = SOME (Int.toString i) })
      val fc = FeatureCollection feats
      val fcText = toString fc
      (* through the JSON tree; the text of the long line above already
         went through the JSON parser *)
      val fcJson = toJson fc
      val () = check "a collection of many features round-trips"
                 (case fromJsonE fcJson of OkE v => eq (v, fc) | ErrE _ => false)
      val () = check "bboxOf many features"
                 (optBoxEq (bboxOf fc, SOME (~180.0, ~90.0, 179.0, 89.0)))
      val () = check "validate many features" (null (validate fc))
      val () = check "GeoJsonDoc reads and writes many features"
                 (case GeoJsonDoc.fromJson fcJson of
                      OkE d => GeoJsonDoc.toString d = fcText andalso eq (GeoJsonDoc.strip d, fc)
                    | ErrE _ => false)
      val () = check "toStringPrec of many features"
                 (toStringPrec 1 fc = fcText)
      (* a string of 300,000 bytes, a third of them escaped *)
      val big = CharVector.tabulate (300000, fn i => if i mod 3 = 0 then #"\"" else #"a")
      val () = checkInt "a long string with many escapes" (400002, String.size (jsonToString (JStr big)))
    in () end

  fun hostileTests () =
    let
      val () = section "hostile inputs"
      val junk = [ "", " ", "{", "}", "[", "nul", "{\"type\":\"Point\",\"coordinates\":[1e999,0]}"
                 , "\"Point\"", "{\"type\":\"Point\",\"coordinates\":[1,2]}x", "{\"type\":\"Point\" \"coordinates\":[1,2]}"
                 , "\255\254", "{\"type\":\"Feature\",\"geometry\":{},\"properties\":{}}", "-", "1e", "[[[[[[[[" ]
      val () = checkInt "no exception escapes fromString, fromStringE or GeoJsonDoc.fromString"
                 (List.length junk,
                  List.length
                    (List.filter
                       (fn s => (case (fromString s, fromStringE s, GeoJsonDoc.fromString s) of
                                     (Err _, ErrE _, Err _) => true
                                   | _ => false)
                                handle _ => false)
                       junk))
      (* geometries that the constructors allow and the parser would not
         produce: nothing below may raise *)
      val odd = [ Point [], Point [1.0], MultiPoint [[]], LineString [[], [1.0]], Polygon [[]]
                , Polygon [[[]]], MultiPolygon [[[[]]]], MultiPolygon [[]], GeometryCollection [Point []]
                , Point [0.0 / 0.0, Real.posInf], Polygon [[[0.0 / 0.0, 0.0], [1.0, 1.0], [2.0, 0.0], [0.0 / 0.0, 0.0]]] ]
      val () = checkInt "total functions on odd geometries"
                 (List.length odd,
                  List.length
                    (List.filter
                       (fn g => ( ignore (bboxOf (Geometry g)); ignore (bbox3 g); ignore (bboxWrapped g)
                                ; ignore (validateGeometry g); ignore (rewind g); ignore (toString (Geometry g))
                                ; ignore (toStringPrec 3 (Geometry g)); ignore (toStringIndent 2 (Geometry g))
                                ; ignore (positions g); ignore (eqGeometry (g, g)); ignore (signedArea (positions g))
                                ; ignore (GeoJsonDoc.toString (GeoJsonDoc.lift (Geometry g))); true)
                                handle _ => false)
                       odd))
      val () = check "bboxOf agrees with bboxOpt on odd geometries"
                 (List.all (fn g => optBoxEq (bboxOf (Geometry g), bboxOpt g)
                                    orelse List.exists (fn p => List.exists Real.isNan p) (positions g))
                           odd)
      (* a deeply nested collection *)
      fun nest (0, g) = g
        | nest (k, g) = nest (k - 1, GeometryCollection [g])
      val deep = nest (2000, Point [1.0, 2.0])
      val () = check "a collection nested 2000 deep"
                 ((case fromString (toString (Geometry deep)) of
                       Ok v => eq (v, Geometry deep) | Err _ => false)
                  andalso List.length (validateGeometry deep) = 16
                  andalso optBoxEq (bboxOf (Geometry deep), SOME (1.0, 2.0, 1.0, 2.0)))
    in () end

  fun run () =
    ( aliasTests ()
    ; shapeTests ()
    ; errorTests ()
    ; numberTests ()
    ; textTests ()
    ; traversalTests ()
    ; bboxTests ()
    ; validateTests ()
    ; docTests ()
    ; largeTests ()
    ; largeCollectionTests ()
    ; hostileTests () )
end
