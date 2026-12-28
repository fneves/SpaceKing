type coord =
  { q : int
  ; r : int
  }

module CoordOrd = struct
  type t = coord

  let compare first second =
    match Int.compare first.q second.q with
    | 0 -> Int.compare first.r second.r
    | ordering -> ordering
end

module CoordMap = Map.Make (CoordOrd)
module CoordSet = Set.Make (CoordOrd)

let directions =
  [| { q = 1; r = 0 }
   ; { q = 1; r = -1 }
   ; { q = 0; r = -1 }
   ; { q = -1; r = 0 }
   ; { q = -1; r = 1 }
   ; { q = 0; r = 1 }
  |]

let distance first second =
  let delta_q = first.q - second.q in
  let delta_r = first.r - second.r in
  let delta_s = (-first.q - first.r) - (-second.q - second.r) in
  (abs delta_q + abs delta_r + abs delta_s) / 2

let neighbors center =
  Array.to_list
    (Array.map
       (fun offset -> { q = center.q + offset.q; r = center.r + offset.r })
       directions)

let sqrt_three = sqrt 3.0
let pi = acos (-1.0)

(* Crisp 3/4 isometric tabletop tilt (~34 deg elevation) for sculptural 3D depth *)
let isometric_y_scale = 0.56

(* Pointy-top axial to isometric world pixel coordinates *)
let hex_to_world coord hex_size =
  let float_q = float_of_int coord.q in
  let float_r = float_of_int coord.r in
  let world_x =
    hex_size *. ((sqrt_three *. float_q) +. (sqrt_three *. 0.5 *. float_r))
  in
  let world_y = hex_size *. (1.5 *. float_r) *. isometric_y_scale in
  (world_x, world_y)

(* Isometric world pixel coordinates to nearest pointy-top axial hex *)
let world_to_hex world_x world_y hex_size =
  let unscaled_y = world_y /. isometric_y_scale in
  let frac_q =
    (((sqrt_three /. 3.0) *. world_x) -. ((1.0 /. 3.0) *. unscaled_y)) /. hex_size
  in
  let frac_r = ((2.0 /. 3.0) *. unscaled_y) /. hex_size in
  let frac_s = -.frac_q -. frac_r in
  let round_to_int value = int_of_float (Float.round value) in
  let rounded_q = round_to_int frac_q in
  let rounded_r = round_to_int frac_r in
  let rounded_s = round_to_int frac_s in
  let diff_q = abs_float (float_of_int rounded_q -. frac_q) in
  let diff_r = abs_float (float_of_int rounded_r -. frac_r) in
  let diff_s = abs_float (float_of_int rounded_s -. frac_s) in
  if diff_q > diff_r && diff_q > diff_s then { q = -rounded_r - rounded_s; r = rounded_r }
  else if diff_r > diff_s then { q = rounded_q; r = -rounded_q - rounded_s }
  else { q = rounded_q; r = rounded_r }

(* Pointy-top isometric hex corner:
   0: 30 deg (bottom-right), 1: 90 deg (bottom), 2: 150 deg (bottom-left),
   3: 210 deg (top-left), 4: 270 deg (top), 5: 330 deg (top-right) *)
let hex_corner center_x center_y hex_size corner_index =
  let angle_radians =
    pi /. 180.0 *. ((60.0 *. float_of_int corner_index) +. 30.0)
  in
  ( center_x +. (hex_size *. cos angle_radians)
  , center_y +. (hex_size *. sin angle_radians *. isometric_y_scale) )

(* Point-in-convex-isometric-hex test for accurate picking on elevated 3D tiles *)
let point_in_hex px py center_x center_y radius =
  let dx = abs_float (px -. center_x) in
  let dy = abs_float (py -. center_y) /. isometric_y_scale in
  let half_w = radius *. sqrt_three *. 0.5 in
  if dx > half_w || dy > radius then false
  else ((sqrt_three *. dx) +. dy) <= (sqrt_three *. radius)
