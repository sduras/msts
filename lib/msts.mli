(** Geocentric lunar ephemeris computation.

    Computes the Moon's geocentric ecliptic position and phase from a Unix
    timestamp using Keplerian orbital elements with empirical perturbation
    corrections.

    Reference: Paul Schlyter, "Planetary Positions",
    http://www.stjarnhimlen.se/comp/ppcomp.html

    {2 Coordinate system}

    All positions are geocentric ecliptic coordinates referenced to the mean
    ecliptic and equinox of date. Longitude is measured eastward along the
    ecliptic from the vernal equinox. Latitude is measured north (+) and
    south (−) of the ecliptic plane.

    {2 Accuracy}

    Validity interval: 1900-01-01 through 2100-12-31.

    Acceptance targets over this interval:
    - Longitude:            ≤ 2°
    - Latitude:             ≤ 0.5°
    - Distance:             ≤ 1%
    - Illuminated fraction: ≤ 0.02

    {2 Time scale}

    Input is interpreted as UTC (Unix time). The Schlyter formulas are defined
    on UT. The difference ΔT = TT − UTC is approximately 60–70 seconds over
    the supported interval, contributing less than 0.1° to lunar longitude
    error. ΔT correction is not applied. *)

(** Geocentric ecliptic position of the Moon. *)
type position = {
  longitude_deg : float;
  (** Geocentric ecliptic longitude in degrees. Range: \[0, 360). *)

  latitude_deg : float;
  (** Geocentric ecliptic latitude in degrees. Range: \[-90, +90\]. *)

  distance_km : float;
  (** Geocentric Earth–Moon distance in kilometres. *)
}

(** Lunar phase name derived from elongation. The eight values partition
    the full elongation circle \[0°, 360°) with no gaps or overlaps. *)
type phase_name =
  | New_moon
  | Waxing_crescent
  | First_quarter
  | Waxing_gibbous
  | Full_moon
  | Waning_gibbous
  | Last_quarter
  | Waning_crescent

(** Lunar phase quantities. *)
type phase = {
  name : phase_name;

  illuminated_fraction : float;
  (** Fraction of the lunar disk illuminated. Range: [0.0, 1.0].
      0.0 = New Moon; 1.0 = Full Moon. *)

  phase_angle_deg : float;
  (** Geocentric phase angle in degrees. Range: [0, 180].
      0° = Full Moon; 180° = New Moon. *)

  elongation_deg : float;
  (** Lunar elongation (λ_moon − λ_sun), normalized to \[0°, 360°).
      0° = New Moon; 180° = Full Moon. *)
}

(** Combined lunar position and phase for a given instant. *)
type ephemeris = {
  position : position;
  phase    : phase;
}

val compute : float -> ephemeris
(** [compute unix_time] returns the geocentric lunar position and phase
    for the given Unix timestamp.

    [unix_time] is seconds elapsed since 1970-01-01T00:00:00Z (POSIX
    Unix time). Fractional seconds are accepted.

    Accuracy targets (see module documentation) apply over
    1900-01-01 through 2100-12-31. Results outside this interval are
    mathematically well-defined but their accuracy is not validated.

    Raises [Invalid_argument] if [unix_time] is NaN or infinite. *)

val phase_name_to_string : phase_name -> string
(** [phase_name_to_string name] returns the human-readable English name
    for the given phase. Total over all [phase_name] values; raises no
    exceptions. *)
