
type entity_t = {
  mmsi: int;
  name: string option;
  symbol: string option;
  location: Nmea.Coord.t option;
  speed: float option;
  heading: float option;
  altitude: int option;
  last_seen: float;
}

val ship_type_to_emoji: Nmea.Ais.ship_and_cargo_classification -> string

val navigation_status_to_emoji: Nmea.Ais.navigation_status -> string

val resolve_name: (int * entity_t) list -> int -> string

val process_ais: Nmea.Sentence.vdm list -> (int * entity_t) list -> (Nmea.Sentence.vdm list) * ((int * entity_t) list)

