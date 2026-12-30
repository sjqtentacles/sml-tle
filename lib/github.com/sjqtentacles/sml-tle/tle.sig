signature TLE =
sig
  exception TLE of string

  type elements = {
    satnum     : int,
    epochYear  : int,
    epochDay   : real,
    incl       : real,   (* degrees *)
    raan       : real,   (* degrees, right ascension of ascending node *)
    ecc        : real,   (* eccentricity, no units *)
    argp       : real,   (* degrees, argument of perigee *)
    meanAnom   : real,   (* degrees *)
    meanMotion : real,   (* revolutions per day *)
    bstar      : real,   (* drag term *)
    revs       : int     (* revolution number at epoch *)
  }

  (* Compute TLE checksum for first 68 chars of a line *)
  val checksum  : string -> int

  (* Validate a TLE line's checksum *)
  val validLine : string -> bool

  (* Parse a (whitespace-trimmed) integer TLE field. Raises TLE when the field
     is not an optional +/- sign followed only by digits, or is out of the supported 32-bit range (so a large
     untrusted value never raises Overflow — see the note in the README). *)
  val getInt    : string -> int

  (* Parse a pair of TLE lines (line1, line2) into elements.
     Raises TLE if a checksum is invalid, line 1 does not start with '1' or
     line 2 with '2', the two catalog numbers differ, or any field is not
     entirely in its fixed-column format. A blank B* field reads as 0.0. *)
  val parse : string * string -> elements

  (* Mean anomaly in degrees at time offset (minutes from epoch) *)
  val meanAnomalyAt : elements -> real -> real

  (* Semi-major axis in km (from Kepler's 3rd law and mean motion) *)
  val semiMajorAxis : elements -> real
end
