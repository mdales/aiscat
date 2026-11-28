open Nmea

let red s = Printf.sprintf "\027[31m%s\027[0m" s
let bold s = Printf.sprintf "\027[1m%s\027[0m" s

type entity = {
  mmsi: int;
  name: string option;
  symbol: string option;
}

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

let resolve_name state id =
  match List.assoc_opt id state with
  | None -> Printf.sprintf "? %d" id
  | Some entity -> (
    let name = match entity.name with
    | None -> Printf.sprintf "%d" entity.mmsi
    | Some x -> x
    in
    let symbol = match entity.symbol with
    | None -> "?"
    | Some x -> x
    in
    Printf.sprintf "%s %s" symbol name
  )

let position_message (msg : Ais.position_report) =
  Printf.sprintf " %s, %s - %s%s"
    (Coord.to_string (Option.get msg.location))
    (Ais.show_navigation_status msg.navigation_status)
    (match msg.speed_over_ground with
      | None -> ""
      | Some x -> Printf.sprintf "%.1f NM" x
    )
    (match msg.true_heading with None -> "" | Some x -> Printf.sprintf ", %d˚" x)


let related_data_to_entity existing (msg : Ais.static_and_voyage_related_data) =
  let symbol = match existing.symbol with
  | None -> Some (ship_type_to_emoji msg.ship_type)
  | Some x -> Some x
  in
  {
    existing with
    name=Some msg.ship_name;
    symbol;
  }

let base_station_to_entity mmsi (msg : Ais.base_station_report) =
  {
    mmsi;
    name=Some (Printf.sprintf "%d" mmsi);
    symbol=Some "🗼";
  }

let sar_aircraft_to_entity mmsi (msg : Ais.standard_sar_aircraft_position_report) =
  {
    mmsi;
    name=None;
    symbol=Some "✈️";
  }

let aid_to_nav_to_entity mmsi (msg : Ais.aid_to_navigation_report) =
  {
    mmsi;
    name=Some msg.name;
    symbol=Some "🕯️";
  }

let static_data_report_to_entity existing (msg: Ais.static_data_report) =
  match msg with
  | Part_a name -> {existing with name=Some name}
  | Part_b msg -> {existing with symbol=Some (ship_type_to_emoji msg.ship_type)}
  | Part_b_aux msg -> {existing with symbol=Some (ship_type_to_emoji msg.ship_type)}
  | _ -> existing

let pp_ais (msgs : Sentence.vdm list) init_state =
    try (
        let ais = Ais.of_sentences msgs in

        let first_seen, state = match (List.mem_assoc ais.mmsi init_state) with
        | false -> (
          let record = {
            mmsi=ais.mmsi;
            name=None;
            symbol=None;
          } in
          true, (ais.mmsi, record) :: init_state
        )
        | true -> (
          false, init_state
        ) in


        let msg, unprocessed_messages, updated_entity = ( match ais.message with
        | Ais.Position_report_class_a msg -> (
            ("position update: " ^ (position_message msg)), [], None
        )
        | Ais.Position_report_class_a_assigned_schedule msg -> (
          ("position schedule: " ^ (position_message msg)), [], None
        )
        | Ais.Position_report_class_a_response_to_interrogation msg -> (
          ("position interrogated: " ^ (position_message msg)), [], None
        )
        | Ais.Base_station_report msg -> (
            let updated_record = base_station_to_entity ais.mmsi msg in
              (* Printf.printf "%d %s %s\n" updated_record.mmsi (match updated_record.name with None -> "None" | Some x -> x) (match updated_record.symbol with None -> "None" | Some x -> x); *)
            Printf.sprintf "base station update: %s" (Coord.to_string (Option.get msg.location)), [], Some updated_record
        )
        | Ais.Static_and_voyage_related_data msg -> (
          let updated_record = related_data_to_entity (List.assoc ais.mmsi state) msg in
          (* Printf.printf "%d %s %s\n" updated_record.mmsi (match updated_record.name with None -> "None" | Some x -> x) (match updated_record.symbol with None -> "None" | Some x -> x); *)
          Printf.sprintf "related data: %s (%s) - %s" msg.ship_name (Ais.show_ship_and_cargo_classification msg.ship_type) msg.destination, [], Some updated_record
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
          ), [], None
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
          , [], None
        )
        | Ais.Aid_to_navigation_report msg -> (
          let updated_record = aid_to_nav_to_entity ais.mmsi msg in
          "aid to navitation: " ^ (
            Printf.sprintf "%s - %s %s" (Coord.to_string (Option.get msg.location)) msg.name (Ais.show_aid_type msg.aid_type)
          ), [], Some updated_record
        )
        | Ais.Interrogation msg -> (
          Printf.sprintf "interrogation of %s" (resolve_name state msg.first_interrogated_mmsi), [], None
        )
        | Ais.Static_data_report msg -> (
          let updated_record = static_data_report_to_entity (List.assoc ais.mmsi state) msg in
          let str = match msg with
          | Part_a name -> (
            Printf.sprintf "static data report: %s" name
          )
          | Part_b msg -> (
            Printf.sprintf "static data report: %s - %s" (Ais.show_ship_and_cargo_classification msg.ship_type) msg.vendor_id
          )
          | Part_b_aux msg -> (
            Printf.sprintf "static data report for aux: %s - parent %s" (Ais.show_ship_and_cargo_classification msg.ship_type) (resolve_name state msg.mothership_mmsi)
          )
          | Unknown x -> (
            (* Printf.printf "unknown static data report type %d\n%!" x; *)
            Printf.sprintf "unknown static data report type %d" x
          ) in
          str, [], Some updated_record
        )
        | Ais.Unprocessed mt  -> red (Printf.sprintf "%s" (Ais.show_message_type mt)), [], None
        )
        in

        let updated_state = match updated_entity with
        | None -> state
        | Some entity -> (ais.mmsi, entity) :: (List.remove_assoc ais.mmsi state)
        in

        Printf.printf "%s: %s - " (match ais.channel with A -> "A" | _ -> "B") (resolve_name updated_state ais.mmsi);
        let msg = if first_seen then (bold msg) else msg in
        Printf.printf "%s\n%!" msg;

        unprocessed_messages, updated_state
    )
    with
    | Ais.Incomplete_message -> msgs, init_state
    | Invalid_argument a -> Printf.printf "%s" (red (Printf.sprintf "Failed to parse: %s" a)); [], init_state

let rec loop acc state =
  match input_line stdin with
  | line ->
    let line = String.trim line in
    (* Printf.printf "%s %d\n%!" line (List.length acc); *)
    let acc, updated_state = match Nmea.Parse.parse_opt line with
    | Some msg -> (
        match msg with
        | VDM msg -> pp_ais (List.rev (msg :: (List.rev acc))) state
        | _ -> Printf.printf "not AIS\n%!"; [], state
    )
    | None -> Printf.printf "Ingen %s\n%!" line; [], state;
    in
    loop acc updated_state
  | exception End_of_file -> ()


let () =
    loop [] []
