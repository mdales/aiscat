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
    List.map (fun (_, x) -> x ) preview_palette


let viewports = [
  Viewport.v (-3.6, 53.26) (-2.93, 53.58); (* main overview *)
  Viewport.v (-3.08, 53.37) (-2.96, 53.47); (* mersey *)
  Viewport.v (-3.28, 53.3) (-3.16, 53.4) (* mostyn *)
]

let viewport_index = ref 0
let viewport = List.nth viewports !viewport_index

let point_to_primative project s col (coord : Feature.coord) =
    let x, y = project s (coord.longitude, coord.latitude) in
    Some [Primitives.FilledCircle ({x;y}, 1.5, col)]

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

let feature_to_primative ?(filled=false) project s col feat =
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

let bold_text s xo yo forecol backcol text =

  let y = yo - 10 in
  let x_margin = 10 in

  let font = Screen.font s in
  let screen_width, _ = Screen.dimensions s in
  let text_width = Framebuffer.draw_string 10 10 font text 0 hack_fb in

  let x, xa = if (xo + x_margin + text_width) > screen_width then
    (xo - (text_width + x_margin)), xo - x_margin + 1
  else
    (xo + x_margin), xo + x_margin - 1
  in

  [
  Primitives.Line ({x=x-1; y=y+22}, {x=x+1+text_width; y=y+22}, yellow);
  Primitives.Line ({x=xa; y=y+22}, {x=xo; y=yo}, yellow);
  ] @
  (List.init 3 (fun xoff ->
    List.init 3 (fun yoff ->
      Primitives.String ({x=x+xoff;y=y+yoff}, font, text, backcol)
    )
  ) |> List.concat) @ [
    Primitives.String ({x=x+1;y=y+1}, font, text, forecol);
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

let tick map t s _ i =

  let fb = Framebuffer.init (Screen.dimensions s) (fun _ _ -> blue) in

  Framebuffer.render fb map;
  (* let fb = Framebuffer.mapi (fun x y fb ->
    match ((Int.rem (x + y) 2)) with
    | 0 -> Option.get (Framebuffer.pixel_read x y fb)
    | _ -> white
  ) fb in *)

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
          bold_text s x y 1 0 n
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
  match Font.of_file "/Users/michael/Downloads/spleen-2.3.0/spleen-12x24.psfu" with
  | Error (reason) -> Printf.printf "Failed to read: %s" reason
  | Ok font -> (

    let reader_domain = Domain.spawn(fun _ -> reader ()) in

    let pal = Palette.of_list linear_palette in
    let s = Screen.create ~font ~scale:1 "Blah" (800, 480) pal in

    let data = Geojson.of_file "borders.geojson" in
    let borders = List.filter_map (feature_to_primative ~filled:true (Viewport.wgs84_project viewport) s white) (Geojson.features data) |> List.concat in
    let data = Geojson.of_file "liverpool_bay_wind.geojson" in
    let windframs = List.filter_map (feature_to_primative ~filled:false (Viewport.wgs84_project viewport) s white) (Geojson.features data) |>
      List.concat |> List.filter (fun p -> match p with Primitives.FilledCircle _ -> true | _ -> false) in


    Base.run (tick (borders @ windframs)) s;

    Domain.join reader_domain
  )