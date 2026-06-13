
type position = {
  longitude_deg : float;
  latitude_deg  : float;
  distance_km   : float;
}

type phase_name =
  | New_moon
  | Waxing_crescent
  | First_quarter
  | Waxing_gibbous
  | Full_moon
  | Waning_gibbous
  | Last_quarter
  | Waning_crescent

type phase = {
  name                 : phase_name;
  illuminated_fraction : float;
  phase_angle_deg      : float;
  elongation_deg       : float;
}

type ephemeris = {
  position : position;
  phase    : phase;
}

let normalize_deg x =
  let r = mod_float x 360.0 in
  if r < 0.0 then r +. 360.0 else r

let sin_deg x = sin (x *. Float.pi /. 180.0)
let cos_deg x = cos (x *. Float.pi /. 180.0)

let classify_phase elong =
  if   elong <  Constants.phase_new_moon_upper_deg
    || elong >= Constants.phase_waning_crescent_upper_deg then New_moon
  else if elong < Constants.phase_waxing_crescent_upper_deg  then Waxing_crescent
  else if elong < Constants.phase_first_quarter_upper_deg    then First_quarter
  else if elong < Constants.phase_waxing_gibbous_upper_deg   then Waxing_gibbous
  else if elong < Constants.phase_full_moon_upper_deg        then Full_moon
  else if elong < Constants.phase_waning_gibbous_upper_deg   then Waning_gibbous
  else if elong < Constants.phase_last_quarter_upper_deg     then Last_quarter
  else                                                            Waning_crescent


let compute unix_time =
  if Float.is_nan unix_time || Float.is_infinite unix_time then
    invalid_arg "Msts.compute: unix_time must be finite";

  let d = unix_time /. 86400.0 -. Constants.schlyter_epoch_offset_days in

  let w_s = Constants.sun_perihelion_base_deg   +. Constants.sun_perihelion_rate   *. d in
  let e_s = Constants.sun_eccentricity_base      +. Constants.sun_eccentricity_rate  *. d in
  let m_s = Constants.sun_mean_anomaly_base_deg  +. Constants.sun_mean_anomaly_rate  *. d in
  let l_s = normalize_deg (w_s +. m_s) in

  let e_sun    = normalize_deg (m_s +. (180.0 /. Float.pi)
                   *. e_s *. sin_deg m_s *. (1.0 +. e_s *. cos_deg m_s)) in
  let x_sun    = cos_deg e_sun -. e_s in
  let y_sun    = sqrt (1.0 -. e_s *. e_s) *. sin_deg e_sun in
  let lambda_s = normalize_deg (atan2 y_sun x_sun *. 180.0 /. Float.pi +. w_s) in

  let n_moon = Constants.moon_node_base_deg          +. Constants.moon_node_rate          *. d in
  let w_moon = Constants.moon_perihelion_base_deg    +. Constants.moon_perihelion_rate    *. d in
  let m_moon = Constants.moon_mean_anomaly_base_deg  +. Constants.moon_mean_anomaly_rate  *. d in
  let l_moon = normalize_deg (n_moon +. w_moon +. m_moon) in

  let e_moon = normalize_deg (m_moon +. (180.0 /. Float.pi)
                 *. Constants.moon_eccentricity *. sin_deg m_moon
                 *. (1.0 +. Constants.moon_eccentricity *. cos_deg m_moon)) in
  let x_v    = cos_deg e_moon -. Constants.moon_eccentricity in
  let y_v    = sqrt (1.0 -. Constants.moon_eccentricity *. Constants.moon_eccentricity)
               *. sin_deg e_moon in
  let v_moon = atan2 y_v x_v *. 180.0 /. Float.pi in
  let r_moon = Constants.moon_semi_major_axis_er *. sqrt (x_v *. x_v +. y_v *. y_v) in
  let l_orb  = normalize_deg (v_moon +. w_moon) in

  let x_ecl  = r_moon *. (  cos_deg n_moon *. cos_deg l_orb
                           -. sin_deg n_moon *. sin_deg l_orb
                              *. cos_deg Constants.moon_inclination_deg) in
  let y_ecl  = r_moon *. (  sin_deg n_moon *. cos_deg l_orb
                           +. cos_deg n_moon *. sin_deg l_orb
                              *. cos_deg Constants.moon_inclination_deg) in
  let z_ecl  = r_moon *. sin_deg l_orb *. sin_deg Constants.moon_inclination_deg in
  let rxy     = sqrt (x_ecl *. x_ecl +. y_ecl *. y_ecl) in
  let lambda0 = normalize_deg (atan2 y_ecl x_ecl *. 180.0 /. Float.pi) in
  let beta0   = atan2 z_ecl rxy *. 180.0 /. Float.pi in
  let r0      = sqrt (rxy *. rxy +. z_ecl *. z_ecl) in

  let d_m = normalize_deg (l_moon -. l_s) in
  let f   = normalize_deg (l_moon -. n_moon) in

  let delta_lambda =
       Constants.evection_coeff_deg           *. sin_deg (m_moon -. 2.0 *. d_m)
    +. Constants.variation_coeff_deg           *. sin_deg (2.0 *. d_m)
    +. Constants.yearly_equation_coeff_deg     *. sin_deg m_s
    +. Constants.lon_pert4_coeff_deg           *. sin_deg (2.0 *. m_moon -. 2.0 *. d_m)
    +. Constants.lon_pert5_coeff_deg           *. sin_deg (m_moon -. 2.0 *. d_m +. m_s)
    +. Constants.lon_pert6_coeff_deg           *. sin_deg (m_moon +. 2.0 *. d_m)
    +. Constants.lon_pert7_coeff_deg           *. sin_deg (2.0 *. d_m -. m_s)
    +. Constants.lon_pert8_coeff_deg           *. sin_deg (m_moon -. m_s)
    +. Constants.lon_pert9_coeff_deg           *. sin_deg d_m
    +. Constants.lon_pert10_coeff_deg          *. sin_deg (m_moon +. m_s)
    +. Constants.lon_pert11_coeff_deg          *. sin_deg (2.0 *. f -. 2.0 *. d_m)
    +. Constants.lon_pert12_coeff_deg          *. sin_deg (m_moon -. 4.0 *. d_m)
  in

  let delta_beta =
       Constants.lat_pert1_coeff_deg *. sin_deg (f -. 2.0 *. d_m)
    +. Constants.lat_pert2_coeff_deg *. sin_deg (m_moon -. f -. 2.0 *. d_m)
    +. Constants.lat_pert3_coeff_deg *. sin_deg (m_moon +. f -. 2.0 *. d_m)
    +. Constants.lat_pert4_coeff_deg *. sin_deg (f +. 2.0 *. d_m)
    +. Constants.lat_pert5_coeff_deg *. sin_deg (2.0 *. m_moon +. f)
  in

  let delta_r =
       Constants.dist_pert1_coeff_er *. cos_deg (m_moon -. 2.0 *. d_m)
    +. Constants.dist_pert2_coeff_er *. cos_deg (2.0 *. d_m)
  in

  let lambda  = normalize_deg (lambda0 +. delta_lambda) in
  let beta    = beta0 +. delta_beta in
  let dist_km = (r0 +. delta_r) *. Constants.earth_equatorial_radius_km in

  let d_elong = normalize_deg (lambda -. lambda_s) in
  let psi     = if d_elong <= 180.0 then d_elong else 360.0 -. d_elong in
  let alpha   = 180.0 -. psi in
  let k       = (1.0 +. cos_deg alpha) /. 2.0 in

  { position = { longitude_deg = lambda;
                 latitude_deg  = beta;
                 distance_km   = dist_km };
    phase    = { name                 = classify_phase d_elong;
                 illuminated_fraction = k;
                 phase_angle_deg      = alpha;
                 elongation_deg       = d_elong } }

let phase_name_to_string = function
  | New_moon        -> "New Moon"
  | Waxing_crescent -> "Waxing Crescent"
  | First_quarter   -> "First Quarter"
  | Waxing_gibbous  -> "Waxing Gibbous"
  | Full_moon       -> "Full Moon"
  | Waning_gibbous  -> "Waning Gibbous"
  | Last_quarter    -> "Last Quarter"
  | Waning_crescent -> "Waning Crescent"
