
type entity_t = {
  mmsi: int;
  name: string option;
  symbol: string option;
  locations: Nmea.Coord.t list;
  speed: float option;
  heading: float option;
  altitude: int option;
  last_seen: float;
  navigation_status: Nmea.Ais.navigation_status option;
}

val ship_type_to_emoji: Nmea.Ais.ship_and_cargo_classification -> string

val navigation_status_to_emoji: Nmea.Ais.navigation_status -> string

val resolve_name: (int * entity_t) list -> int -> string

val process_ais: ?base_station_names:(int * string) list -> Nmea.Sentence.vdm list -> (int * entity_t) list -> (Nmea.Sentence.vdm list) * ((int * entity_t) list)

