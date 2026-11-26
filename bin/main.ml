open Nmea


let pp_ais (msgs : Sentence.vdm list) =
    try (
        let ais = Ais.of_sentences msgs in

        Printf.printf "%s: %d - " (match ais.channel with A -> "A" | _ -> "B") ais.mmsi;

        let acc = ( match ais.message with
        | Ais.Position_report_class_a msg -> (
            Printf.printf "position update: %s, %s - %f Nm%s"
                (Coord.to_string (Option.get msg.location))
                (Ais.show_navigation_status msg.navigation_status)
                (Option.get msg.speed_over_ground)
                (match msg.true_heading with None -> "" | Some x -> Printf.sprintf ", %d˚" x); []
        )
        | Ais.Position_report_class_a_assigned_schedule msg -> (
        Printf.printf "position update: %s, %s - %f Nm%s"
            (Coord.to_string (Option.get msg.location))
            (Ais.show_navigation_status msg.navigation_status)
            (Option.get msg.speed_over_ground)
            (match msg.true_heading with None -> "" | Some x -> Printf.sprintf ", %d˚" x); []
        )
        | Ais.Position_report_class_a_response_to_interrogation msg -> (
        Printf.printf "position update: %s, %s - %f Nm%s"
            (Coord.to_string (Option.get msg.location))
            (Ais.show_navigation_status msg.navigation_status)
            (Option.get msg.speed_over_ground)
            (match msg.true_heading with None -> "" | Some x -> Printf.sprintf ", %d˚" x); []
        )
        | Ais.Base_station_report msg -> (
            Printf.printf "base station update: %s" (Coord.to_string (Option.get msg.location)); []
        )
        | Ais.Static_and_voyage_related_data msg -> (
            Printf.printf "related data: %s (%s) - %s" msg.ship_name (Ais.show_ship_and_cargo_classification msg.ship_type) msg.destination; []
        )
        | Ais.Unprocessed mt  -> Printf.printf "%s" (Ais.show_message_type mt); []
        )
        in

        Printf.printf "\n%!";
        acc
    )
    with
    | _ -> msgs

let rec loop acc =
  match input_line stdin with
  | line ->
    let line = String.trim line in
    let acc = match Nmea.Parse.parse_opt line with
    | Some msg -> (
        match msg with
        | VDM msg -> pp_ais (List.rev (msg :: (List.rev acc)))
        | _ -> Printf.printf "not AIS\n%!"; []
    )
    | None -> [];
    in
    loop acc
  | exception End_of_file -> ()


let () =
    loop []
