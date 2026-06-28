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

  (* Parse a pair of TLE lines (line1, line2) into elements.
     Raises TLE if checksum invalid or format wrong. *)
  val parse : string * string -> elements

  (* Mean anomaly in degrees at time offset (minutes from epoch) *)
  val meanAnomalyAt : elements -> real -> real

  (* Semi-major axis in km (from Kepler's 3rd law and mean motion) *)
  val semiMajorAxis : elements -> real
end
