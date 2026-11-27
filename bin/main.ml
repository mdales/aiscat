open Nmea

let red s = Printf.sprintf "\027[31m%s\027[0m" s

let ship_type_to_emoji st =
  match st with
  | Ais.Tanker_all | Ais.Tanker_reserved_1 | Ais.Tanker_reserved_2 | Ais.Tanker_reserved_3 | Ais.Tanker_reserved_4 |  Ais.Tanker_no_additional_info | Ais.Tanker_hazardous_category_a | Ais.Tanker_hazardous_category_b | Ais.Tanker_hazardous_category_c | Ais.Tanker_hazardous_category_d -> "🛢️"
  | Ais.Passenger_all | Ais.Passenger_reserved_1 | Ais.Passenger_reserved_2 | Ais.Passenger_reserved_3 | Ais.Passenger_reserved_4 |  Ais.Passenger_no_additional_info | Ais.Passenger_hazardous_category_a | Ais.Passenger_hazardous_category_b | Ais.Passenger_hazardous_category_c | Ais.Passenger_hazardous_category_d -> "⛴️"
  | Ais.Sailing -> "⛵️"
  | Ais.High_speed_craft_all | Ais.High_speed_craft_reserved_1 | Ais.High_speed_craft_reserved_2 | Ais.High_speed_craft_reserved_3 | Ais.High_speed_craft_reserved_4 |  Ais.High_speed_craft_no_additional_info | Ais.High_speed_craft_hazardous_category_a | Ais.High_speed_craft_hazardous_category_b | Ais.High_speed_craft_hazardous_category_c | Ais.High_speed_craft_hazardous_category_d -> "🚤"
  | Ais.Search_and_rescue_vessel -> "🛟"
  | Ais.Cargo_all | Ais.Cargo_reserved_1 | Ais.Cargo_reserved_2 | Ais.Cargo_reserved_3 | Ais.Cargo_reserved_4 |  Ais.Cargo_no_additional_info | Ais.Cargo_hazardous_category_a | Ais.Cargo_hazardous_category_b | Ais.Cargo_hazardous_category_c | Ais.Cargo_hazardous_category_d -> "📦"
  | Ais.Other_all | Ais.Other_reserved_1 | Ais.Other_reserved_2 | Ais.Other_reserved_3 | Ais.Other_reserved_4 |  Ais.Other_no_additional_info | Ais.Other_hazardous_category_a | Ais.Other_hazardous_category_b | Ais.Other_hazardous_category_c | Ais.Other_hazardous_category_d -> "🥸"
  | Ais.Fishing -> "🎣"
  | Ais.Law_enforcement -> "🚨"
  | Ais.Pleasure_craft -> "🛥️"
  | Ais.Dredging_or_underwater_ops -> "🤿"
  | Ais.Tug | Ais.Pilot_vessel -> "🧑‍✈️"
  | Ais.Not_available -> " "
  | _ -> Printf.sprintf "%d" (Ais.ship_and_cargo_classification_to_enum st)

let navigation_status_to_emoji ns =
  match ns with
  | Ais.Under_way_using_engine -> "💨"
  | Ais.Aground -> "🗻"
  | Ais.Under_way_sailing -> "⛵︎"
  | Ais.At_anchor -> "⚓️"
  | _ -> Printf.sprintf "%d" (Ais.navigation_status_to_enum ns)

let resolve_name table id =
  match List.assoc_opt id table with
  | None -> Printf.sprintf "? %d" id
  | Some (msg : Ais.static_and_voyage_related_data) -> Printf.sprintf "%s %s" (ship_type_to_emoji msg.ship_type) msg.ship_name

let position_message (msg : Ais.position_report) =
  Printf.sprintf " %s, %s - %s%s"
    (Coord.to_string (Option.get msg.location))
    (Ais.show_navigation_status msg.navigation_status)
    (match msg.speed_over_ground with
      | None -> ""
      | Some x -> Printf.sprintf "%.1f NM" x
    )
    (match msg.true_heading with None -> "" | Some x -> Printf.sprintf ", %d˚" x)

let pp_ais (msgs : Sentence.vdm list) table =

    try (
        let ais = Ais.of_sentences msgs in

        let msg, acc, table = ( match ais.message with
        | Ais.Position_report_class_a msg -> (
            ("position update: " ^ (position_message msg)), [], table
        )
        | Ais.Position_report_class_a_assigned_schedule msg -> (
          ("position schedule: " ^ (position_message msg)), [], table
        )
        | Ais.Position_report_class_a_response_to_interrogation msg -> (
          ("position interrogated: " ^ (position_message msg)), [], table
        )
        | Ais.Base_station_report msg -> (
            Printf.sprintf "base station update: %s" (Coord.to_string (Option.get msg.location)), [], table
        )
        | Ais.Static_and_voyage_related_data msg -> (
            let table = List.remove_assoc ais.mmsi table in
            let table = (ais.mmsi, msg) :: table in
            Printf.sprintf "related data: %s (%s) - %s" msg.ship_name (Ais.show_ship_and_cargo_classification msg.ship_type) msg.destination, [], table
        )
        | Ais.Standard_class_b_CS_position_report msg -> (
          "class b cd position: " ^ (
          Printf.sprintf " %s - %s%s"
            (Coord.to_string (Option.get msg.location))
            (match msg.speed_over_ground with
              | None -> ""
              | Some x -> Printf.sprintf "%.1f NM" x
            )
            (match msg.true_heading with None -> "" | Some x -> Printf.sprintf ", %d˚" x)
          ), [], table
        )
        | Ais.Standard_SAR_aircraft_position_report msg -> (
          Printf.sprintf " %s - %s %s%s"
          (Coord.to_string (Option.get msg.location))
          (match msg.altitude with
            | None -> ""
            | Some x -> Printf.sprintf "alt: %d m " x
          )
          (match msg.speed_over_ground with
            | None -> ""
            | Some x -> Printf.sprintf "%.1f NM" x
          )
          (match msg.course_over_ground with None -> "" | Some x -> Printf.sprintf ", %f˚" x)
          , [], table
        )
        | Ais.Aid_to_navigation_report msg -> (
          "aid to navitation: " ^ (
            Printf.sprintf "%s - %s %s" (Coord.to_string (Option.get msg.location)) msg.name (Ais.show_aid_type msg.aid_type)
          ), [], table
        )
        | Ais.Interrogation msg -> (
          Printf.sprintf "interrogation of %s" (resolve_name table msg.first_interrogated_mmsi), [], table
        )
        | Ais.Static_data_report msg -> (
          match msg with
          | Part_a name -> (
            Printf.sprintf "static data report: %s" name, [], table
          )
          | Part_b msg -> (
            Printf.sprintf "static data report: %s - %s" (Ais.show_ship_and_cargo_classification msg.ship_type) msg.vendor_id, [], table
          )
          | Part_b_aux msg -> (
            Printf.sprintf "static data report for aux: %s - parent %s" (Ais.show_ship_and_cargo_classification msg.ship_type) (resolve_name table msg.mothership_mmsi), [], table
          )
          | Unknown x -> (
            Printf.sprintf "unknown static data report type %d" x, [], table
          )
        )
        | Ais.Unprocessed mt  -> red (Printf.sprintf "%s" (Ais.show_message_type mt)), [], table
        )
        in

        Printf.printf "%s: %s - " (match ais.channel with A -> "A" | _ -> "B") (resolve_name table ais.mmsi);
        Printf.printf "%s\n%!" msg;
        acc, table
    )
    with
    | Ais.Incomplete_message -> msgs, table
    | Invalid_argument a -> Printf.printf "%s" (red (Printf.sprintf "Failed to parse: %s" a)); [], table

let rec loop acc table =
  match input_line stdin with
  | line ->
    let line = String.trim line in
    (* Printf.printf "%s %d\n%!" line (List.length acc); *)
    let acc, table = match Nmea.Parse.parse_opt line with
    | Some msg -> (
        match msg with
        | VDM msg -> pp_ais (List.rev (msg :: (List.rev acc))) table
        | _ -> Printf.printf "not AIS\n%!"; [], table
    )
    | None -> Printf.printf "Ingen %s\n%!" line; [], table;
    in
    loop acc table
  | exception End_of_file -> ()


let () =
    loop [] []
