structure Tests =
struct
  open Harness
  fun close name e a eps = check name (Real.abs (e - a) <= eps)

  (* ISS TLE with corrected checksum digits (7 and 2 respectively) *)
  val line1 = "1 25544U 98067A   21094.52616280  .00003335  00000-0  69116-4 0  9997"
  val line2 = "2 25544  51.6435 295.2994 0001972 330.2380 193.7088 15.48938500277852"

  fun run () =
  let
    val () = section "checksum"
    val cs1 = Tle.checksum line1
    val cs2 = Tle.checksum line2
    (* checksum of first 68 chars should equal last digit *)
    val () = checkInt "checksum line1 matches last digit"
               (Char.ord (String.sub (line1, 68)) - Char.ord #"0", cs1)
    val () = checkInt "checksum line2 matches last digit"
               (Char.ord (String.sub (line2, 68)) - Char.ord #"0", cs2)

    val () = section "validLine"
    val () = checkBool "validLine line1 = true"  (true,  Tle.validLine line1)
    val () = checkBool "validLine line2 = true"  (true,  Tle.validLine line2)
    (* Corrupt one char: change last digit by 1 *)
    val corruptLine1 =
      String.substring(line1, 0, 68) ^
      String.str (Char.chr (Char.ord (String.sub(line1, 68)) + 1))
    val () = checkBool "validLine corrupt = false" (false, Tle.validLine corruptLine1)

    val () = section "parse"
    val elem = Tle.parse (line1, line2)
    val () = checkInt "satnum = 25544" (25544, #satnum elem)
    val () = close "incl" 51.6435 (#incl elem) 0.001
    val () = close "ecc"  0.0001972 (#ecc elem) 1e~6
    val () = close "raan" 295.2994 (#raan elem) 0.001
    val () = close "argp" 330.2380 (#argp elem) 0.001
    val () = close "meanAnom" 193.7088 (#meanAnom elem) 0.001
    val () = close "meanMotion" 15.48938500 (#meanMotion elem) 1e~6

    val () = section "meanAnomalyAt"
    val ma0 = Tle.meanAnomalyAt elem 0.0
    val () = close "meanAnomalyAt t=0 = meanAnom" (#meanAnom elem) ma0 1e~6

    val () = section "semiMajorAxis"
    val sma = Tle.semiMajorAxis elem
    val () = close "semiMajorAxis ISS ~6798 km" 6798.0 sma 10.0

    val () = section "checkRaises on bad TLE"
    val () = checkRaises "parse bad TLE raises" (fn () => Tle.parse ("bad", "bad"))

    (* ---- cross-compiler integer-overflow guard --------------------------- *)
    (* Int.fromString raises Overflow past 2^31 on MLton (32-bit int) but not on
       Poly/ML (63-bit int): a crash AND a byte-identical divergence. An
       oversized numeric field must raise the documented TLE exception, never
       Overflow; a normal field is unaffected. *)
    val () = section "overflow guard: oversized int field raises TLE, not Overflow"
    (* Classify the outcome so we can assert "documented TLE, never Overflow". *)
    fun outcome thunk =
      (thunk (); "ok")
      handle Overflow => "overflow"
           | Tle.TLE _ => "tle"
           | _ => "other"
    (* 2^31 (2147483648) — the boundary that overflows 32-bit int. *)
    val () = checkString "getInt \"2147483648\" raises TLE, not Overflow"
               ("tle", outcome (fn () => Tle.getInt "2147483648"))
    (* 12-digit value — well past 2^31. *)
    val () = checkString "getInt \"999999999999\" raises TLE, not Overflow"
               ("tle", outcome (fn () => Tle.getInt "999999999999"))
    (* Leading/trailing spaces are trimmed as before. *)
    val () = checkInt "getInt \"  25544 \" parses normally" (25544, Tle.getInt "  25544 ")
    (* In-range boundary still parses. *)
    val () = checkInt "getInt \"2147483647\" parses (in range)" (2147483647, Tle.getInt "2147483647")

  in Harness.run () end
end
