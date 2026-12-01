open Claudius
open Claudius_sdl

let base_station_names = [
    (2320813, "Mostyn");
    (2320822, "Trelawnyd");
    (2320834, "Seaforth");
    (2320772, "Crosby");
]

let shared_state: Aisreader.Ais.entity_t list Atomic.t = Atomic.make []

let render_entity (entity: Aisreader.Ais.entity_t) =
  Printf.printf "%s " (match entity.symbol with None -> "?" | Some x -> x);
  Printf.printf "%s: " (match entity.name with None -> Int.to_string entity.mmsi | Some x -> x);
  Printf.printf "%s" (match entity.locations with [] -> "" | x :: _ -> Nmea.Coord.to_string x);
  Printf.printf "\x1b[K\n"

let render state =
  Printf.printf "\x1b[H";
  List.iter (fun (_, entity) ->
    render_entity entity;
  ) state;
  Printf.printf "\x1b[J";
  flush stdout

let rec reader_loop acc state =
  match input_line stdin with
  | line ->
    let line = String.trim line in
    (* Printf.printf "%s %d\n%!" line (List.length acc); *)
    let acc, updated_state = match Nmea.Parse.parse_opt line with
    | Some msg -> (
        match msg with
        | VDM msg -> Aisreader.Ais.process_ais ~base_station_names (List.rev (msg :: (List.rev acc))) state
        | _ -> Printf.printf "not AIS\n%!"; [], state
    )
    | None -> Printf.printf "Ingen %s\n%!" line; [], state;
    in

    Atomic.set shared_state (List.map (fun (_, x) -> x) updated_state);

    render updated_state;

    reader_loop acc updated_state
  | exception End_of_file -> ()


let reader _ =
    reader_loop [] []

(* ----- *)

let raw_palette : (string * int) list = [
  "sea",         0x4B8BBE;
  "land",        0xDAF7A6;
  "farmland",    0xA2D73C;
  "scrub",       0xF9AA33;
  "green",       0xA2D73C;
  "wood",        0x1A6A5E;
  "residential", 0x7A9A9F;
  "industrial",  0x7A9A9F;
  "mud",         0x5F9EA0;
  "sand",        0xEAE6C8;
  "water",       0x4B8BBE;
]

let preview_palette : (string * int) list = [
    ("black",  0x000000);
    ("white",  0xFFFFFF);
    ("red",    0xa02020);
    ("yellow", 0xf0e050);
    ("green",  0x003000);
    ("blue",   0x303080);
]

let inky_palette : (string * int) list = [
    ("black",  0x000000);
    ("white",  0xFFFFFF);
    ("red",    0xFF0000);
    ("yellow", 0xFFFF00);
    ("green",  0x00FF00);
    ("blue",   0x0000FF);
]

let black = 0
let white = 1
let red = 2
let yellow = 3
let green = 4
let blue = 5

let linear_palette =
    List.map (fun (_, x) -> x ) inky_palette

let indexed_palette_lookup =
    List.mapi (fun i (x, _) -> (x, i)) raw_palette

let viewports = [
  Viewport.v (-3.6, 53.26) (-2.93, 53.58); (* main overview *)
  Viewport.v (-3.08, 53.37) (-2.96, 53.47); (* mersey *)
  Viewport.v (-3.28, 53.3) (-3.16, 53.4) (* mostyn *)
]

let viewport_index = ref 0
let viewport = List.nth viewports !viewport_index

let point_to_primative project s col (coord : Feature.coord) =
    let x, y = project s (coord.longitude, coord.latitude) in
    Some [Primitives.FilledCircle ({x;y}, 1.0, col)]

let linestring_to_primative project s col (coordlist : Feature.coord list) =
    match coordlist with
    | []  -> None
    | x :: [] -> None
    | x :: y :: xs -> Some (
        let rec loop (a : Feature.coord) (b : Feature.coord) (rst : Feature.coord list) =
            let x1, y1 = project s (a.longitude, a.latitude) in
            let x2, y2 = project s (b.longitude, b.latitude) in
            let t = Primitives.Line ({x=x1; y=y1}, {x=x2; y=y2}, col) in
            match rst with
            | [] -> [t]
            | x :: xs -> t :: (loop b x xs)
        in
        loop x y xs
    )

let multilinestring_to_primative project s col (coordlistlist : Feature.coord list list) =
        let p = List.filter_map (linestring_to_primative project s col) coordlistlist |> List.concat in
        match p with
        | [] -> None
        | xs -> Some xs

let polygon_to_primative ~filled project s col (coordlistlist : Feature.coord list list) =
    match coordlistlist with
    | [] -> None
    | coordlist :: _ -> (
        let pointlist = List.map (fun (c : Feature.coord) : Primitives.point ->
            let x, y = project s (c.longitude, c.latitude) in
            {x=x; y=y}
        ) coordlist in
        Some [
            match filled with
            | true -> Primitives.FilledPolygon (pointlist, col)
            | false -> Primitives.Polygon (pointlist, col)
        ]
    )

let multipolygon_to_primative ~filled project s col (coordlistlistlist : Feature.coord list list list) =
    let p = List.filter_map (polygon_to_primative ~filled project s col) coordlistlistlist |> List.concat in
    match p with
    | [] -> None
    | xs -> Some xs

let feature_to_primative ?(filled=false) project s acol feat =
    let col = match Feature.property feat "class" with
    | None -> acol
    | Some p -> (
        match p with
        | String s -> List.assoc s indexed_palette_lookup
        | _ -> acol
    )
    in
    match Feature.geometry feat with
    | Feature.Point c -> point_to_primative project s col c
    | Feature.LineString cl -> linestring_to_primative project s col cl
    | Feature.MultiLineString cll -> multilinestring_to_primative project s col cll
    | Feature.Polygon cll ->  polygon_to_primative ~filled project s col cll
    | Feature.MultiPolygon clll -> multipolygon_to_primative ~filled project s col clll
    | _ -> None

let coord_to_point s loc =
  let lat_val, lat_dir = Nmea.Coord.lat loc
  and lng_val, lng_dir = Nmea.Coord.lng loc in
  let lat = match lat_dir with
  | N -> lat_val
  | S -> lat_val *. -1.0
  in
  let lng = match lng_dir with
  | E -> lng_val
  | W -> lng_val *. -1.0
  in
  let wgs84  = lng, lat in
  Viewport.wgs84_project viewport s wgs84


let ship_type_to_col symbol =
  match symbol with
    | None -> red
    | Some _ -> yellow


let hack_fb = Framebuffer.init (1, 1) (fun _ _ -> 0)

let bold_text s x y forecol backcol text =
  let font = Screen.font s in
  let screen_width, _ = Screen.dimensions s in
  let text_width = Framebuffer.draw_string 10 10 font text 0 hack_fb in

  let x = if (x + text_width) > screen_width then (x - (text_width + 10)) else x in

  (List.init 3 (fun xoff ->
    List.init 3 (fun yoff ->
      Primitives.String ({x=x+xoff;y=y+yoff}, font, text, backcol)
    )
  ) |> List.concat) @ [
    Primitives.String ({x=x+1;y=y+1}, font, text, forecol)
  ]

let draw_boat heading xo yo col =
  match heading with
  | None -> Primitives.FilledCircle ({x=xo;y=yo}, 3.5, col)
  | Some h -> (
    let hr = (h *. 2. *. Float.pi) /. 360. in
    let triangle = [
      (0., -8.);
      (5., 8.);
      (-5., 8.);
    ] in
    let rotated_triangle = List.map (fun (x, y) ->
      (
        ((x *. (cos hr)) -. (y *. (sin hr))),
        ((x *. (sin hr)) +. (y *. (cos hr)))
      )
    ) triangle in
    let offset_triangle : Primitives.point list = List.map (fun (x, y) : Primitives.point -> {x=(int_of_float x) + xo; y=(int_of_float y) + yo}) rotated_triangle in
    Primitives.FilledPolygon (offset_triangle, col)
  )

let tick map t s _ _ =
  let fb = Framebuffer.init (Screen.dimensions s) (fun _ _ -> blue) in

  Framebuffer.render fb map;

  let state = Atomic.get shared_state in
  let primatives = List.concat_map (fun (entity: Aisreader.Ais.entity_t) ->
    let col = (ship_type_to_col entity.symbol) in
    match entity.locations with
    | [] -> []
    | loc :: tl -> (
      let x, y = coord_to_point s loc in
      let ent = [   (draw_boat entity.heading x y col) ] in
      let name = match entity.name with
      | None -> []
      | Some n ->
        let render_name = match entity.symbol with
        | None -> false
        | Some "🗼" -> true
        | Some _ -> (
          match entity.navigation_status with
          | Some Nmea.Ais.Under_way_using_engine | Some Nmea.Ais.Restricted_manoeuverability -> true
          | _ -> false
        ) in
        if render_name then
          bold_text s (x+5) (y+5) 1 0 n
          else []
      in
      let rec render_tail (ax, ay) rem =
        match rem with
        | [] -> []
        | hd :: tl -> (
          let bx, by = coord_to_point s hd in
          let p = Primitives.Line ({x=ax; y=ay}, {x=bx; y=by}, col) in
          p :: (render_tail (bx, by) tl)
        )
      in
      let tail = render_tail (x, y) tl in
      ent @ name @ tail
    )
  ) state in
  Framebuffer.render fb primatives;
  fb


let () =
  let reader_domain = Domain.spawn(fun _ -> reader ()) in

  let pal = Palette.of_list linear_palette in
  let s = Screen.create ~scale:1 "Blah" (800, 480) pal in

  let data = Geojson.of_file "borders.geojson" in
  let borders = List.filter_map (feature_to_primative ~filled:true (Viewport.wgs84_project viewport) s green) (Geojson.features data) |> List.concat in
  let data = Geojson.of_file "liverpool_bay_wind.geojson" in
  let windframs = List.filter_map (feature_to_primative ~filled:false (Viewport.wgs84_project viewport) s white) (Geojson.features data) |>
    List.concat |> List.filter (fun p -> match p with Primitives.FilledCircle _ -> true | _ -> false) in


  Base.run (tick (borders @ windframs)) s;

  Domain.join reader_domain
