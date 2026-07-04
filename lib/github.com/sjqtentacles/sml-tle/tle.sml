structure Tle :> TLE =
struct
  exception TLE of string

  type elements = {
    satnum     : int,
    epochYear  : int,
    epochDay   : real,
    incl       : real,
    raan       : real,
    ecc        : real,
    argp       : real,
    meanAnom   : real,
    meanMotion : real,
    bstar      : real,
    revs       : int
  }

  (* Sum digits (as values) and '-' (as 1) in first 68 chars, mod 10 *)
  fun checksum s =
    let val len = Int.min (String.size s, 68)
        fun charVal c =
          if Char.isDigit c then Char.ord c - Char.ord #"0"
          else if c = #"-" then 1
          else 0
        fun loop i acc =
          if i >= len then acc
          else loop (i + 1) (acc + charVal (String.sub (s, i)))
    in loop 0 0 mod 10 end

  fun validLine s =
    String.size s >= 69 andalso
    Char.isDigit (String.sub (s, 68)) andalso
    checksum s = (Char.ord (String.sub (s, 68)) - Char.ord #"0")

  fun trimStr s =
    let val n = String.size s
        fun ltrim i = if i < n andalso String.sub(s,i) = #" " then ltrim (i+1) else i
        fun rtrim i = if i > 0 andalso String.sub(s,i-1) = #" " then rtrim (i-1) else i
        val l = ltrim 0
        val r = rtrim n
    in if l >= r then "" else String.substring(s, l, r - l) end

  fun getReal s =
    case Real.fromString (trimStr s) of
      SOME x => x
    | NONE   => raise TLE ("cannot parse real: '" ^ s ^ "'")

  (* Parse via IntInf and bound to 32-bit so a large untrusted field never
     raises Overflow (Int.fromString does past 2^31 on 32-bit MLton, but not on
     63-bit Poly/ML — a crash and a cross-compiler divergence). Out of range is
     the same documented failure as an unparseable field. *)
  fun getInt s =
    case IntInf.fromString (trimStr s) of
      SOME n =>
        if n >= ~2147483648 andalso n <= 2147483647 then IntInf.toInt n
        else raise TLE ("cannot parse int: '" ^ s ^ "'")
    | NONE   => raise TLE ("cannot parse int: '" ^ s ^ "'")

  (* Parse "SNNNNN±E" or " NNNNN±E" -> float with implied "0." before mantissa *)
  fun parseDecimalField s =
    (* s is 8 chars: sign(1) + 5digits + sign(1) + exp(1) *)
    let val trimmed = trimStr s
        val n = String.size trimmed
    in
      if n = 0 then 0.0
      else
        let
          (* Find the exponent sign position (last sign character) *)
          fun findExpSign i =
            if i <= 0 then n  (* not found *)
            else
              let val c = String.sub(trimmed, i)
              in if c = #"+" orelse c = #"-" then i
                 else findExpSign (i - 1)
              end
          val expPos = findExpSign (n - 2)
        in
          if expPos >= n then
            (* No exponent sign found, try plain parsing *)
            case Real.fromString ("0." ^ trimmed) of
              SOME x => x
            | NONE => 0.0
          else
            let val mantSign = if String.size trimmed > 0 andalso
                                  String.sub(trimmed, 0) = #"-"
                               then ~1.0 else 1.0
                val mantStart = if String.size trimmed > 0 andalso
                                   (String.sub(trimmed,0) = #"-" orelse
                                    String.sub(trimmed,0) = #"+")
                                then 1 else 0
                val mantStr = String.substring(trimmed, mantStart, expPos - mantStart)
                val expSign = if String.sub(trimmed, expPos) = #"-" then ~1.0 else 1.0
                val expStr  = String.substring(trimmed, expPos + 1, n - expPos - 1)
                val mantissa = case Real.fromString ("0." ^ mantStr) of
                                 SOME x => x | NONE => 0.0
                val exponent = case Real.fromString expStr of
                                 SOME x => x | NONE => 0.0
            in mantSign * mantissa * Math.pow(10.0, expSign * exponent) end
        end
    end

  fun parse (line1, line2) =
    let
      val () = if not (validLine line1) then raise TLE "bad checksum line1" else ()
      val () = if not (validLine line2) then raise TLE "bad checksum line2" else ()
      (* Line 1 fields *)
      val satnum    = getInt  (String.substring(line1, 2, 5))
      val epochYear = getInt  (String.substring(line1, 18, 2))
      val epochDay  = getReal (String.substring(line1, 20, 12))
      val bstar     = parseDecimalField (String.substring(line1, 53, 8))
      (* Line 2 fields *)
      val incl      = getReal (String.substring(line2, 8, 8))
      val raan      = getReal (String.substring(line2, 17, 8))
      val eccStr    = trimStr (String.substring(line2, 26, 7))
      val ecc       = case Real.fromString ("0." ^ eccStr) of
                        SOME x => x | NONE => raise TLE "bad ecc"
      val argp      = getReal (String.substring(line2, 34, 8))
      val meanAnom  = getReal (String.substring(line2, 43, 8))
      val meanMotion = getReal (String.substring(line2, 52, 11))
      val revs      = getInt  (String.substring(line2, 63, 5))
    in
      { satnum     = satnum,
        epochYear  = epochYear,
        epochDay   = epochDay,
        incl       = incl,
        raan       = raan,
        ecc        = ecc,
        argp       = argp,
        meanAnom   = meanAnom,
        meanMotion = meanMotion,
        bstar      = bstar,
        revs       = revs }
    end

  fun norm360 x =
    let val n = Real.fromInt (floor (x / 360.0))
        val r = x - 360.0 * n
    in if r < 0.0 then r + 360.0 else r end

  fun meanAnomalyAt (elem : elements) t =
    norm360 (#meanAnom elem + #meanMotion elem * 360.0 * (t / 1440.0))

  val muEarth = 3.986004418e14

  fun semiMajorAxis (elem : elements) =
    let val n  = #meanMotion elem   (* rev/day *)
        val T  = 86400.0 / n        (* period in seconds *)
        val a3 = muEarth * (T / (2.0 * Math.pi)) * (T / (2.0 * Math.pi))
    in Math.pow(a3, 1.0/3.0) / 1000.0 end  (* meters -> km *)
end
