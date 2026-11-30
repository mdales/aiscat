module Proj = Proj_c

type t = {
    min_x : float;
    max_x : float;
    min_y : float;
    max_y : float;
    width : float;
    height: float;
}

let crs = Proj.Transformation.of_string ~src:"EPSG:4326" "EPSG:27700"
    |> Proj.Transformation.normalize_for_visualization

let wgs84_to_bng (lng, lat) =
    let src_coord = Proj.Coord.make ~x:lng ~y:lat ~z:0. ~t:0. in
    let tgt_coord = Proj.Transformation.transform crs src_coord in
    ( (Proj.Coord.x tgt_coord),  (Proj.Coord.y tgt_coord))

let v min_coord max_coord =
    let min_x, min_y = wgs84_to_bng min_coord
    and max_x, max_y = wgs84_to_bng max_coord in
    let width = max_x -. min_x
    and height = max_y -. min_y in
    {
        min_x; max_x; min_y; max_y; width; height
    }


let wgs84_project t s (x, y) =
    let screen_width, screen_height = Claudius.Screen.dimensions s in
    let f_screen_width = float_of_int screen_width
    and f_screen_height = float_of_int screen_height in

    let x, y = wgs84_to_bng (x, y) in
    let px = int_of_float (((x -. t.min_x) *. f_screen_width) /. t.width) in
    let py = int_of_float ((y -. t.min_y) *. f_screen_height /. t.height) in
    px, (screen_height - py)


let bng_project t s (x, y) =
    let screen_width, screen_height = Claudius.Screen.dimensions s in
    let f_screen_width = float_of_int screen_width
    and f_screen_height = float_of_int screen_height in

    let px = int_of_float (((x -. t.min_x) *. f_screen_width) /. t.width) in
    let py = int_of_float ((y -. t.min_y) *. f_screen_height /. t.height) in
    px, (screen_height - py)
