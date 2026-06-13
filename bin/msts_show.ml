let () =
  let t = match Sys.argv with
    | [| _ |]    -> Unix.gettimeofday ()
    | [| _; s |] -> (match float_of_string_opt s with
        | Some f -> f
        | None   ->
          Printf.eprintf "msts_show: not a number: %s\n" s;
          exit 1)
    | _          ->
      Printf.eprintf "usage: msts_show [unix_timestamp]\n";
      exit 1
  in
  let e = Msts.compute t in
  let pos = e.Msts.position in
  let ph  = e.Msts.phase in
  Printf.printf "Unix time   : %.0f\n"   t;
  Printf.printf "Longitude   : %9.4f °\n" pos.Msts.longitude_deg;
  Printf.printf "Latitude    : %9.4f °\n" pos.Msts.latitude_deg;
  Printf.printf "Distance    : %.1f km\n" pos.Msts.distance_km;
  Printf.printf "Phase       : %s\n"     (Msts.phase_name_to_string ph.Msts.name);
  Printf.printf "Illuminated : %.1f %%\n" (ph.Msts.illuminated_fraction *. 100.0);
  Printf.printf "Phase angle : %9.4f °\n" ph.Msts.phase_angle_deg;
  Printf.printf "Elongation  : %9.4f °\n" ph.Msts.elongation_deg
