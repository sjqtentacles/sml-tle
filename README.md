# sml-tle

A zero-dependency Standard ML library for parsing and working with Two-Line Element (TLE) sets. Validates checksums, parses orbital elements, and computes derived quantities such as mean anomaly propagation and semi-major axis.

## API

| Function/Value | Description |
|---|---|
| `exception TLE of string` | Raised on parse or validation errors |
| `type elements` | Record of all parsed TLE fields (satnum, epochYear, epochDay, incl, raan, ecc, argp, meanAnom, meanMotion, bstar, revs) |
| `checksum s` | Compute TLE checksum (mod-10 digit/dash sum) of first 68 chars of `s` |
| `validLine s` | True if line is ≥69 chars and checksum matches stored last digit |
| `parse (l1, l2)` | Parse a TLE line pair; raises `TLE` on invalid checksum or format |
| `meanAnomalyAt elem t` | Mean anomaly (degrees) at `t` minutes from epoch |
| `semiMajorAxis elem` | Semi-major axis in km from Kepler's third law |

## TLE Field Positions (0-based)

Line 1: satnum 2-6, epochYear 18-19, epochDay 20-31, bstar 53-60.  
Line 2: incl 8-15, raan 17-24, ecc 26-32 (implicit "0." prefix), argp 34-41, meanAnom 43-50, meanMotion 52-62, revs 63-67.

## Worked Example

```sml
val line1 = "1 25544U 98067A   21094.52616280  .00003335  00000-0  69116-4 0  9997"
val line2 = "2 25544  51.6435 295.2994 0001972 330.2380 193.7088 15.48938500277852"
val elem  = Tle.parse (line1, line2)
val sma   = Tle.semiMajorAxis elem  (* ~6798.0 km *)
val ma30  = Tle.meanAnomalyAt elem 30.0  (* mean anomaly 30 min later *)
```

## Install / Build / Test

```
$ cd sml-tle
$ make all-tests
```
