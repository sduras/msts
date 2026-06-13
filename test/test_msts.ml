
let failures = ref 0

let check name condition =
  if not condition then begin
    Printf.eprintf "FAIL: %s\n%!" name;
    incr failures
  end

let check_raises_invalid_arg name f =
  check name
    (try ignore (f ()); false
     with Invalid_argument _ -> true)

let t_1900      = -2208988800.0
let t_1950      =  -631152000.0
let t_j2000     =   946728000.0
let t_2100      =  4133894400.0

let t_new_moon  =   947182440.0

let t_full_moon =   948429600.0

let t_perigee   =   948326400.0

let t_apogee    =   949363200.0

let check_ranges t r =
  let ts  = Printf.sprintf "t=%.0f" t in
  let pos = r.Msts.position in
  let ph  = r.Msts.phase in
  check (ts ^ " longitude_deg in [0, 360)")
    (pos.Msts.longitude_deg >= 0.0 && pos.Msts.longitude_deg < 360.0);
  check (ts ^ " latitude_deg in [-90, +90]")
    (pos.Msts.latitude_deg >= -90.0 && pos.Msts.latitude_deg <= 90.0);
  check (ts ^ " distance_km > 0")
    (pos.Msts.distance_km > 0.0);
  check (ts ^ " illuminated_fraction in [0, 1]")
    (ph.Msts.illuminated_fraction >= 0.0 && ph.Msts.illuminated_fraction <= 1.0);
  check (ts ^ " phase_angle_deg in [0, 180]")
    (ph.Msts.phase_angle_deg >= 0.0 && ph.Msts.phase_angle_deg <= 180.0);
  check (ts ^ " elongation_deg in [0, 360)")
    (ph.Msts.elongation_deg >= 0.0 && ph.Msts.elongation_deg < 360.0)

let phase_name_matches_elongation name elong =
  let open Msts in
  match name with
  | New_moon        -> elong <  22.5 || elong >= 337.5
  | Waxing_crescent -> elong >= 22.5  && elong <  67.5
  | First_quarter   -> elong >= 67.5  && elong < 112.5
  | Waxing_gibbous  -> elong >= 112.5 && elong < 157.5
  | Full_moon       -> elong >= 157.5 && elong < 202.5
  | Waning_gibbous  -> elong >= 202.5 && elong < 247.5
  | Last_quarter    -> elong >= 247.5 && elong < 292.5
  | Waning_crescent -> elong >= 292.5 && elong < 337.5

let k_consistent_with_phase_angle k alpha =
  let expected = (1.0 +. cos (alpha *. Float.pi /. 180.0)) /. 2.0 in
  abs_float (k -. expected) < 1e-10

let phase_angle_consistent_with_elongation alpha elong =
  let psi = if elong <= 180.0 then elong else 360.0 -. elong in
  abs_float (alpha -. (180.0 -. psi)) < 1e-10

let check_consistency t r =
  let ts = Printf.sprintf "t=%.0f" t in
  let ph = r.Msts.phase in
  check (ts ^ " phase_name consistent with elongation_deg")
    (phase_name_matches_elongation ph.Msts.name ph.Msts.elongation_deg);
  check (ts ^ " illuminated_fraction consistent with phase_angle_deg")
    (k_consistent_with_phase_angle
       ph.Msts.illuminated_fraction ph.Msts.phase_angle_deg);
  check (ts ^ " phase_angle_deg consistent with elongation_deg")
    (phase_angle_consistent_with_elongation
       ph.Msts.phase_angle_deg ph.Msts.elongation_deg)

let () =
  check "phase_name_to_string New_moon"
    (Msts.phase_name_to_string Msts.New_moon        = "New Moon");
  check "phase_name_to_string Waxing_crescent"
    (Msts.phase_name_to_string Msts.Waxing_crescent = "Waxing Crescent");
  check "phase_name_to_string First_quarter"
    (Msts.phase_name_to_string Msts.First_quarter   = "First Quarter");
  check "phase_name_to_string Waxing_gibbous"
    (Msts.phase_name_to_string Msts.Waxing_gibbous  = "Waxing Gibbous");
  check "phase_name_to_string Full_moon"
    (Msts.phase_name_to_string Msts.Full_moon       = "Full Moon");
  check "phase_name_to_string Waning_gibbous"
    (Msts.phase_name_to_string Msts.Waning_gibbous  = "Waning Gibbous");
  check "phase_name_to_string Last_quarter"
    (Msts.phase_name_to_string Msts.Last_quarter    = "Last Quarter");
  check "phase_name_to_string Waning_crescent"
    (Msts.phase_name_to_string Msts.Waning_crescent = "Waning Crescent")


let () =
  check_raises_invalid_arg "compute raises Invalid_argument on NaN"
    (fun () -> Msts.compute Float.nan);
  check_raises_invalid_arg "compute raises Invalid_argument on +infinity"
    (fun () -> Msts.compute Float.infinity);
  check_raises_invalid_arg "compute raises Invalid_argument on -infinity"
    (fun () -> Msts.compute Float.neg_infinity)

let () =
  List.iter (fun t ->
    let r = Msts.compute t in
    check_ranges t r;
    check_consistency t r
  ) [ t_1900; t_1950; t_j2000; t_new_moon; t_full_moon; t_2100; t_perigee; t_apogee ]

let rec sweep step t_end t =
  if t <= t_end then begin
    let r = Msts.compute t in
    check_ranges t r;
    check_consistency t r;
    sweep step t_end (t +. step)
  end

let () = sweep (86400.0 *. 7.0) t_2100 t_1900

let () =
  let nm = Msts.compute t_new_moon in
  check "New Moon 2000-01-06: illuminated_fraction < 0.05"
    (nm.Msts.phase.Msts.illuminated_fraction < 0.05);
  check "New Moon 2000-01-06: phase_angle_deg > 165"
    (nm.Msts.phase.Msts.phase_angle_deg > 165.0)

let () =
  let fm = Msts.compute t_full_moon in
  check "Full Moon 2000-01-21: illuminated_fraction > 0.95"
    (fm.Msts.phase.Msts.illuminated_fraction > 0.95);
  check "Full Moon 2000-01-21: phase_angle_deg < 15"
    (fm.Msts.phase.Msts.phase_angle_deg < 15.0)

let jpl_check label t jpl_lon jpl_lat jpl_dist_km =
  let r   = Msts.compute t in
  let pos = r.Msts.position in
  check (label ^ ": longitude within 2 deg")
    (abs_float (pos.Msts.longitude_deg -. jpl_lon) <= 2.0);
  check (label ^ ": latitude within 0.5 deg")
    (abs_float (pos.Msts.latitude_deg  -. jpl_lat) <= 0.5);
  check (label ^ ": distance within 1%")
    (abs_float (pos.Msts.distance_km -. jpl_dist_km) /. jpl_dist_km <= 0.01)

let () =
  jpl_check "1900-01-01" t_1900    272.4162663    1.1082671  368384.82;
  jpl_check "1950-01-01" t_1950     61.4154091    3.7818195  399626.03;
  jpl_check "J2000.0"    t_j2000   223.3237860    5.1707422  402416.66;
  jpl_check "2100-12-31" t_2100    279.3576026  (-3.9546538) 363974.16;
  jpl_check "Perigee 2000-01-20" t_perigee  102.5172741  (-1.9169550)  359373.93;
  jpl_check "Apogee  2000-02-01" t_apogee   261.5566127    3.5595324   405575.67

let () =
  if !failures > 0 then begin
    Printf.eprintf "%d test(s) failed.\n%!" !failures;
    exit 1
  end else
    Printf.printf "All tests passed.\n%!"
