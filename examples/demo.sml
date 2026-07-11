(* demo.sml - parse a real, well-known TLE (ISS / ZARYA, NORAD 25544) and
   exercise checksum validation, field access, and the derived quantities.
   Reals are printed with a forced-decimal formatter (Real.fmt FIX, negative
   zero normalized) rather than Real.toString, so output is byte-identical
   under MLton and Poly/ML. *)

structure T = Tle

fun fmt d x =
  let val x' = if Real.== (x, 0.0) then 0.0 else x  (* normalize ~0.0 to 0.0 *)
  in Real.fmt (StringCvt.FIX (SOME d)) x' end

val line1 = "1 25544U 98067A   21094.52616280  .00003335  00000-0  69116-4 0  9997"
val line2 = "2 25544  51.6435 295.2994 0001972 330.2380 193.7088 15.48938500277852"

val () = print "=== sml-tle demo ===\n\n"

val () = print "-- checksum + line validation --\n"
val () = print ("  checksum line1  = " ^ Int.toString (T.checksum line1) ^ "\n")
val () = print ("  validLine line1 = " ^ Bool.toString (T.validLine line1) ^ "\n")
val () = print ("  validLine line2 = " ^ Bool.toString (T.validLine line2) ^ "\n")
val corrupted = String.substring (line1, 0, String.size line1 - 1) ^ "0"
val () = print ("  validLine (corrupted checksum) = "
                ^ Bool.toString (T.validLine corrupted) ^ "\n")

val () = print "\n-- getInt --\n"
val () = print ("  getInt \"  42\"  = " ^ Int.toString (T.getInt "  42") ^ "\n")
val () = print ("  getInt \"bad\" raises TLE = "
                ^ Bool.toString ((T.getInt "bad"; false) handle T.TLE _ => true)
                ^ "\n")

val () = print "\n-- parse: ISS (ZARYA), NORAD 25544 --\n"
val elem = T.parse (line1, line2)
val () = print ("  satnum      = " ^ Int.toString (#satnum elem) ^ "\n")
val () = print ("  epochYear   = " ^ Int.toString (#epochYear elem) ^ "\n")
val () = print ("  epochDay    = " ^ fmt 8 (#epochDay elem) ^ "\n")
val () = print ("  incl (deg)  = " ^ fmt 4 (#incl elem) ^ "\n")
val () = print ("  raan (deg)  = " ^ fmt 4 (#raan elem) ^ "\n")
val () = print ("  ecc         = " ^ fmt 7 (#ecc elem) ^ "\n")
val () = print ("  argp (deg)  = " ^ fmt 4 (#argp elem) ^ "\n")
val () = print ("  meanAnom    = " ^ fmt 4 (#meanAnom elem) ^ "\n")
val () = print ("  meanMotion  = " ^ fmt 8 (#meanMotion elem) ^ "\n")
val () = print ("  bstar       = " ^ fmt 8 (#bstar elem) ^ "\n")
val () = print ("  revs        = " ^ Int.toString (#revs elem) ^ "\n")

val () = print "\n-- derived quantities --\n"
val () = print ("  semiMajorAxis = " ^ fmt 3 (T.semiMajorAxis elem) ^ " km\n")
val () = List.app
  (fn t => print ("  meanAnomalyAt " ^ fmt 0 t ^ " min = "
                  ^ fmt 4 (T.meanAnomalyAt elem t) ^ " deg\n"))
  [0.0, 30.0, 90.0, 360.0]
