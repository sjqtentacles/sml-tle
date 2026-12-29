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
        fun ltrim i = if i < n andalso Char.isSpace (String.sub(s,i)) then ltrim (i+1) else i
        fun rtrim i = if i > 0 andalso Char.isSpace (String.sub(s,i-1)) then rtrim (i-1) else i
        val l = ltrim 0
        val r = rtrim n
    in if l >= r then "" else String.substring(s, l, r - l) end

  fun allDigits s = CharVector.all Char.isDigit s

  (* Split an optional leading sign off a field. *)
  fun splitSign s =
    if s <> "" andalso (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"+")
    then (String.sub (s, 0) = #"-", String.extract (s, 1, NONE))
    else (false, s)

  (* A decimal field: optional sign, digits with at most one '.', and nothing
     else. The whole field is checked first because Real.fromString would accept
     a numeric prefix and ignore the rest. *)
  fun getReal s =
    let fun bad () = raise TLE ("cannot parse real: '" ^ s ^ "'")
        val (neg, body) = splitSign (trimStr s)
        val (ip, fp) = case String.fields (fn c => c = #".") body of
                         [ip] => (ip, "")
                       | [ip, fp] => (ip, fp)
                       | _ => bad ()
    in
      if ip ^ fp = "" orelse not (allDigits (ip ^ fp)) then bad ()
      else case Real.fromString ((if neg then "~" else "") ^ "0" ^ ip ^ "." ^ fp ^ "0") of
             SOME x => x
           | NONE   => bad ()
    end

  (* Parse via IntInf and bound to 32-bit so a large untrusted field never
     raises Overflow (Int.fromString does past 2^31 on 32-bit MLton, but not on
     63-bit Poly/ML — a crash and a cross-compiler divergence). Out of range is
     the same documented failure as an unparseable field. *)
  fun getInt s =
    let fun bad () = raise TLE ("cannot parse int: '" ^ s ^ "'")
        val (neg, digits) = splitSign (trimStr s)
    in
      if digits = "" orelse not (allDigits digits) then bad ()
      else case IntInf.fromString ((if neg then "~" else "") ^ digits) of
             SOME n =>
               if n >= ~2147483648 andalso n <= 2147483647 then IntInf.toInt n
               else bad ()
           | NONE => bad ()
    end

  (* An unsigned integer column: digits, possibly space-padded. *)
  fun getNat s =
    if allDigits (trimStr s) then getInt s
    else raise TLE ("cannot parse int: '" ^ s ^ "'")

  (* Exactly 7 digits with an implied leading "0." *)
  fun getEcc s =
    if allDigits s then getReal ("0." ^ s)
    else raise TLE ("bad ecc: '" ^ s ^ "'")

  fun pow10 n = if n <= 0 then 1.0 else 10.0 * pow10 (n - 1)

  (* Parse "SNNNNN±E" (S a sign or a space): 0.NNNNN * 10^±E. Computed as one
     operation on an integer and an exact power of ten, so the result is
     correctly rounded. Published sets also leave the whole field blank, or
     write zero without a full exponent (" 00000 0"): both mean 0.0. *)
  fun parseDecimalField s =
    let val sign = String.sub (s, 0)
        val expSign = String.sub (s, 6)
        val digits = String.substring (s, 1, 5)
        val expDigit = String.sub (s, 7)
        val isZero =
          trimStr s = ""
          orelse (Char.contains " +-" sign andalso digits = "00000"
                  andalso Char.contains " +-" expSign
                  andalso (expDigit = #" " orelse Char.isDigit expDigit))
        val ok = (sign = #" " orelse sign = #"+" orelse sign = #"-")
                 andalso allDigits digits
                 andalso (expSign = #"+" orelse expSign = #"-")
                 andalso Char.isDigit expDigit
    in
      if isZero then 0.0
      else if not ok then raise TLE ("bad decimal field: '" ^ s ^ "'")
      else
        let val mant = Real.fromInt (getInt digits)
            val e = Char.ord expDigit - Char.ord #"0"
            val e = (if expSign = #"-" then ~e else e) - 5
            val x = if e < 0 then mant / pow10 (~e) else mant * pow10 e
        in if sign = #"-" then ~x else x end
    end

  fun parse (line1, line2) =
    let
      val () = if not (validLine line1) then raise TLE "bad checksum line1" else ()
      val () = if not (validLine line2) then raise TLE "bad checksum line2" else ()
      val () = if String.sub (line1, 0) = #"1" then ()
               else raise TLE "line1 does not start with '1'"
      val () = if String.sub (line2, 0) = #"2" then ()
               else raise TLE "line2 does not start with '2'"
      (* Line 1 fields *)
      val satnum    = getNat  (String.substring(line1, 2, 5))
      val epochYear = getNat  (String.substring(line1, 18, 2))
      val epochDay  = getReal (String.substring(line1, 20, 12))
      val bstar     = parseDecimalField (String.substring(line1, 53, 8))
      (* Line 2 fields *)
      val () = if getNat (String.substring(line2, 2, 5)) = satnum then ()
               else raise TLE "catalog numbers of line1 and line2 differ"
      val incl      = getReal (String.substring(line2, 8, 8))
      val raan      = getReal (String.substring(line2, 17, 8))
      val ecc       = getEcc  (String.substring(line2, 26, 7))
      val argp      = getReal (String.substring(line2, 34, 8))
      val meanAnom  = getReal (String.substring(line2, 43, 8))
      val meanMotion = getReal (String.substring(line2, 52, 11))
      val revs      = getNat  (String.substring(line2, 63, 5))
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

  (* Reduce to [0, 360). realFloor, not floor: the revolution count can exceed
     a 32-bit int. A tiny negative angle rounds up to 360.0, hence the last
     test. *)
  fun norm360 x =
    let val n = Real.realFloor (x / 360.0)
        val r = x - 360.0 * n
        val r = if r < 0.0 then r + 360.0 else r
    in if r >= 360.0 then 0.0 else r end

  fun meanAnomalyAt (elem : elements) t =
    norm360 (#meanAnom elem + #meanMotion elem * 360.0 * (t / 1440.0))

  val muEarth = 3.986004418e14

  fun semiMajorAxis (elem : elements) =
    let val n  = #meanMotion elem   (* rev/day *)
        val T  = 86400.0 / n        (* period in seconds *)
        val a3 = muEarth * (T / (2.0 * Math.pi)) * (T / (2.0 * Math.pi))
    in Math.pow(a3, 1.0/3.0) / 1000.0 end  (* meters -> km *)
end
