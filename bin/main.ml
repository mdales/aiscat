module Chan = Domainslib.Chan

open Nmea

type 'a message = State of 'a | Quit

let red s = Printf.sprintf "\027[31m%s\027[0m" s
let bold s = Printf.sprintf "\027[1m%s\027[0m" s

type entity = {
  mmsi: int;
  name: string option;
  symbol: string option;
  location: Coord.t option;
  speed: float option;
  heading: float option;
  altitude: int option;
  last_seen: float;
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

let position_message_to_entity existing (msg : Ais.position_report) =
  {
    existing with
    location = msg.location;
    speed = msg.speed_over_ground;
    heading = msg.course_over_ground;
  }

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

let base_station_to_entity existing (msg : Ais.base_station_report) =
  {
    existing with
    name=Some (Printf.sprintf "%d" existing.mmsi);
    symbol=Some "🗼";
    location=msg.location;
    speed=None;
    heading=None;
  }

let sar_aircraft_to_entity existing (msg : Ais.standard_sar_aircraft_position_report) =
  {
    existing with
    symbol=Some "✈️";
    location=msg.location;
    speed=msg.speed_over_ground;
    heading=msg.course_over_ground;
    altitude=msg.altitude;
  }

let aid_to_nav_to_entity existing (msg : Ais.aid_to_navigation_report) =
  {
    existing with
    name=Some msg.name;
    symbol=Some "🕯️";
    location=msg.location;
    speed=None;
    heading=None;
  }

let static_data_report_to_entity existing (msg: Ais.static_data_report) =
  match msg with
  | Part_a name -> {existing with name=Some name}
  | Part_b msg -> {existing with symbol=Some (ship_type_to_emoji msg.ship_type)}
  | Part_b_aux msg -> {existing with symbol=Some (ship_type_to_emoji msg.ship_type)}
  | _ -> existing

let process_ais (msgs : Sentence.vdm list) init_state =
    try (
        let ais = Ais.of_sentences msgs in

        let first_seen, record, state = match (List.assoc_opt ais.mmsi init_state) with
        | None -> (
          let record = {
            mmsi=ais.mmsi;
            name=None;
            symbol=None;
            location=None;
            speed=None;
            heading=None;
            altitude=None;
            last_seen=Unix.time ();
          } in
          true, record, (ais.mmsi, record) :: init_state
        )
        | Some record -> (
          false, record, init_state
        ) in

        let unprocessed_messages, updated_entity = ( match ais.message with
        | Ais.Position_report_class_a msg -> (
            let updated_record = position_message_to_entity record msg in
            [], Some updated_record
        )
        | Ais.Position_report_class_a_assigned_schedule msg -> (
          let updated_record = position_message_to_entity record msg in
          [], Some updated_record
        )
        | Ais.Position_report_class_a_response_to_interrogation msg -> (
          let updated_record = position_message_to_entity record msg in
          [], Some updated_record
        )
        | Ais.Base_station_report msg -> (
            let updated_record = base_station_to_entity record msg in
            [], Some updated_record
        )
        | Ais.Static_and_voyage_related_data msg -> (
          let updated_record = related_data_to_entity (List.assoc ais.mmsi state) msg in
          [], Some updated_record
        )
        | Ais.Standard_class_b_CS_position_report msg -> (
          [], Some {
            record with
            location = msg.location;
            speed = msg.speed_over_ground;
            heading = msg.course_over_ground;
          }
        )
        | Ais.Standard_SAR_aircraft_position_report msg -> (
          [], Some (sar_aircraft_to_entity record msg)
        )
        | Ais.Aid_to_navigation_report msg -> (
          let updated_record = aid_to_nav_to_entity record msg in
          [], Some updated_record
        )
        | Ais.Interrogation msg -> (
          [], None
        )
        | Ais.Static_data_report msg -> (
          let updated_record = static_data_report_to_entity (List.assoc ais.mmsi state) msg in
          [], Some updated_record
        )
        | Ais.Unprocessed mt  -> [], None
        )
        in

        let updated_state = match updated_entity with
        | None -> state
        | Some entity -> (
          let entity = { entity with last_seen = Unix.time ()} in
          (ais.mmsi, entity) :: (List.remove_assoc ais.mmsi state)
        )
        in

        unprocessed_messages, updated_state
    )
    with
    | Ais.Incomplete_message -> msgs, init_state
    | Invalid_argument a -> Printf.printf "%s" (red (Printf.sprintf "Failed to parse: %s" a)); [], init_state

let render_entity entity =
  Printf.printf "%s " (match entity.symbol with None -> "?" | Some x -> x);
  Printf.printf "%s: " (match entity.name with None -> Int.to_string entity.mmsi | Some x -> x);
  Printf.printf "%s" (match entity.location with None -> "" | Some x -> Coord.to_string x);
  Printf.printf "\x1b[K\n"

let render state =
  Printf.printf "\x1b[H";
  List.iter (fun (_, entity) ->
    render_entity entity;
  ) state;
  Printf.printf "\x1b[J";
  flush stdout

let rec reader_loop result_q acc state =
  match input_line stdin with
  | line ->
    let line = String.trim line in
    (* Printf.printf "%s %d\n%!" line (List.length acc); *)
    let acc, updated_state = match Nmea.Parse.parse_opt line with
    | Some msg -> (
        match msg with
        | VDM msg -> process_ais (List.rev (msg :: (List.rev acc))) state
        | _ -> Printf.printf "not AIS\n%!"; [], state
    )
    | None -> Printf.printf "Ingen %s\n%!" line; [], state;
    in
    Chan.send result_q (State updated_state);
    reader_loop result_q acc updated_state
  | exception End_of_file -> ()


let reader result_q =
    reader_loop result_q [] []

let rec main_loop result_q =
  match Chan.recv result_q with
  | Quit -> ()
  | State state -> (
    render state;
    main_loop result_q
  )

let () =
  let output_q = Chan.make_unbounded () in
  let reader_domain = Domain.spawn(fun _ -> reader output_q) in

  main_loop output_q;

  Domain.join reader_domain
