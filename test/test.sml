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

    (* ---- line identity --------------------------------------------------- *)
    fun parsed (a, b) () = Tle.parse (a, b)
    (* Overwrite the columns from `at` with `text` and repair the check digit,
       so only the field check can reject the line. *)
    fun put (s, at, text) =
      let val s' = String.substring (s, 0, at) ^ text
                   ^ String.substring (s, at + String.size text, 68 - at - String.size text)
      in s' ^ Int.toString (Tle.checksum s') end
    fun rejects name pair = checkString name ("tle", outcome (parsed pair))

    val () = section "line numbers and catalog numbers"
    val () = checkString "patched lines are otherwise valid"
               ("ok", outcome (parsed (put (line1, 0, "1"), put (line2, 0, "2"))))
    val () = rejects "swapped lines" (line2, line1)
    val () = rejects "line 1 twice" (line1, line1)
    val () = rejects "line 2 twice" (line2, line2)
    val () = rejects "catalog numbers differ" (line1, put (line2, 2, "99999"))
    val () = checkString "space-padded catalog number matches zero-padded"
               ("ok", outcome (parsed (put (line1, 2, "00005"), put (line2, 2, "    5"))))

    val () = section "whole-field numeric checks"
    val () = rejects "junk inside inclination"
               (line1, "2 25544  51.6x35 295.2994 0001972 330.2380 193.7088 15.48938500277858")
    val () = rejects "exponent in inclination" (line1, put (line2, 8, "  5.1e02"))
    val () = rejects "two decimal points" (line1, put (line2, 8, " 51.6.35"))
    val () = rejects "space inside a number" (line1, put (line2, 8, " 51.6 35"))
    val () = rejects "blank inclination" (line1, put (line2, 8, "        "))
    val () = rejects "lone decimal point" (line1, put (line2, 8, "       ."))
    val () = rejects "blank eccentricity" (line1, put (line2, 26, "       "))
    val () = rejects "short eccentricity" (line1, put (line2, 26, " 001972"))
    val () = rejects "junk in revolution number" (line1, put (line2, 63, "2778x"))
    val () = rejects "signed epoch year" (put (line1, 18, "-1"), line2)
    val () = rejects "junk in epoch day" (put (line1, 20, "094.5261628x"), line2)
    val () = rejects "letters in B*" (put (line1, 53, " abcde-4"), line2)
    val () = rejects "B* without exponent sign" (put (line1, 53, " 69116 4"), line2)
    val () = rejects "B* with a decimal point" (put (line1, 53, " 0.691-4"), line2)

    fun bstar text = #bstar (Tle.parse (put (line1, 53, text), line2))
    val () = check "B* 69116-4 is exactly 6.9116e-5"
               (Real.== (6.9116e~5, bstar " 69116-4"))
    val () = close "B* negative" ~0.012345 (bstar "-12345-1") 1e~15
    val () = close "B* positive exponent" 12.345 (bstar "+12345+2") 1e~12
    val () = close "B* large exponent" 12345.0e4 (bstar " 12345+9") 1e~6
    val () = close "B* zero" 0.0 (bstar " 00000-0") 0.0
    val () = close "B* zero, plus exponent" 0.0 (bstar " 00000+0") 0.0
    val () = close "B* zero without exponent sign" 0.0 (bstar " 00000 0") 0.0
    val () = close "B* zero without exponent" 0.0 (bstar " 00000  ") 0.0
    val () = close "blank B* is zero" 0.0 (bstar "        ") 0.0
    val () = rejects "zero B* with junk" (put (line1, 53, " 00000x0"), line2)
    val () = close "leading spaces and no integer digits" 0.5
               (#incl (Tle.parse (line1, put (line2, 8, "      .5")))) 1e~12

    val () = checkString "getInt \"12abc\"" ("tle", outcome (fn () => Tle.getInt "12abc"))
    val () = checkString "getInt \"1 2\"" ("tle", outcome (fn () => Tle.getInt "1 2"))
    val () = checkString "getInt \"\"" ("tle", outcome (fn () => Tle.getInt ""))
    val () = checkString "getInt \"-\"" ("tle", outcome (fn () => Tle.getInt "-"))
    val () = checkInt "getInt \" -12\"" (~12, Tle.getInt " -12")
    val () = checkInt "getInt \"+12\"" (12, Tle.getInt "+12")
    val () = checkInt "getInt trims tabs and line ends" (12, Tle.getInt "\t12\r\n")

    val () = section "meanAnomalyAt range"
    val far = Tle.meanAnomalyAt elem 2.0e11   (* 2.15e9 revolutions *)
    val () = check "more than 2^31 revolutions" (far >= 0.0 andalso far < 360.0)
    val slow : Tle.elements =
      { satnum = 1, epochYear = 0, epochDay = 1.0, incl = 0.0, raan = 0.0,
        ecc = 0.0, argp = 0.0, meanAnom = 0.0, meanMotion = 1.0, bstar = 0.0,
        revs = 0 }
    val () = close "tiny negative angle is 0, not 360" 0.0
               (Tle.meanAnomalyAt slow ~1.0e~20) 0.0
    val () = close "a quarter day before epoch" 270.0
               (Tle.meanAnomalyAt slow ~360.0) 1e~9
    val () = close "a whole revolution" 0.0 (Tle.meanAnomalyAt slow 1440.0) 1e~9

  in Harness.run () end
end
