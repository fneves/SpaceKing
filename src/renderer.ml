open Js_of_ocaml
open Hex
open Game_state

let to_js_number = Js.number_of_float
let clamp_float v lo hi = max lo (min hi v)

type sprite_atlas =
  { player_mk1 : Dom_html.imageElement Js.t
  ; player_mk2 : Dom_html.imageElement Js.t
  ; player_mk3 : Dom_html.imageElement Js.t
  ; rival_vespera : Dom_html.imageElement Js.t
  ; rival_aether : Dom_html.imageElement Js.t
  ; rival_iron : Dom_html.imageElement Js.t
  ; core_picket : Dom_html.imageElement Js.t
  ; throne_citadel : Dom_html.imageElement Js.t
  ; asteroid_1 : Dom_html.imageElement Js.t
  ; asteroid_2 : Dom_html.imageElement Js.t
  ; asteroid_3 : Dom_html.imageElement Js.t
  ; nebula_plum : Dom_html.imageElement Js.t
  ; nebula_teal : Dom_html.imageElement Js.t
  ; nebula_amber : Dom_html.imageElement Js.t
  ; anomaly_beacon : Dom_html.imageElement Js.t
  ; core_obelisk : Dom_html.imageElement Js.t
  }

let load_image relative_url =
  let img = Dom_html.createImg Dom_html.document in
  img##.src := Js.string (relative_url ^ "?v=11");
  img

let global_sprites : sprite_atlas Lazy.t =
  lazy
    { player_mk1 = load_image "assets/player_mk1.png"
    ; player_mk2 = load_image "assets/player_mk2.png"
    ; player_mk3 = load_image "assets/player_mk3.png"
    ; rival_vespera = load_image "assets/rival_vespera.png"
    ; rival_aether = load_image "assets/rival_aether.png"
    ; rival_iron = load_image "assets/rival_iron.png"
    ; core_picket = load_image "assets/core_picket.png"
    ; throne_citadel = load_image "assets/throne_citadel.png"
    ; asteroid_1 = load_image "assets/terrain/asteroid_1.png"
    ; asteroid_2 = load_image "assets/terrain/asteroid_2.png"
    ; asteroid_3 = load_image "assets/terrain/asteroid_3.png"
    ; nebula_plum = load_image "assets/terrain/nebula_plum.png"
    ; nebula_teal = load_image "assets/terrain/nebula_teal.png"
    ; nebula_amber = load_image "assets/terrain/nebula_amber.png"
    ; anomaly_beacon = load_image "assets/terrain/anomaly_beacon.png"
    ; core_obelisk = load_image "assets/terrain/core_obelisk.png"
    }

let sprite_ready (img : Dom_html.imageElement Js.t) =
  Js.to_bool img##.complete && img##.naturalWidth > 0 && img##.naturalHeight > 0

let draw_centered_sprite
    (context : Dom_html.canvasRenderingContext2D Js.t)
    (img : Dom_html.imageElement Js.t)
    target_width
  =
  if sprite_ready img then begin
    let nat_w = float_of_int img##.naturalWidth in
    let nat_h = float_of_int img##.naturalHeight in
    let draw_w = target_width in
    let draw_h = target_width *. (nat_h /. nat_w) in
    context##drawImage_withSize
      img
      (to_js_number (-.draw_w *. 0.5))
      (to_js_number (-.draw_h *. 0.5))
      (to_js_number draw_w)
      (to_js_number draw_h);
    true
  end
  else false

type camera =
  { mutable x : float
  ; mutable y : float
  ; mutable zoom : float
  ; mutable target_x : float
  ; mutable target_y : float
  ; mutable target_zoom : float
  ; hex_size : float
  }

type fleet_flight_animation =
  { origin_coord : coord
  ; target_coord : coord
  ; start_time : float
  ; duration : float
  ; ship_id : int
  ; ship_rgb : int * int * int
  ; unlocked_skills : skill_id list
  ; facing_left : bool
  ; facing_angle : float
  ; facing_heading : float
  }

type battle_animation =
  { battle : battle_event
  ; start_time : float
  ; duration : float
  }

type callout_animation =
  { callout : floating_callout_event
  ; start_time : float
  ; duration : float
  }

type siphon_animation =
  { siphon : siphon_event
  ; start_time : float
  ; duration : float
  }

type backdrop_cache =
  { mutable width : int
  ; mutable height : int
  ; mutable canvas : Dom_html.canvasElement Js.t option
  }

type animation_state =
  { mutable active_flights : fleet_flight_animation list
  ; mutable active_battles : battle_animation list
  ; mutable active_callouts : callout_animation list
  ; mutable active_siphons : siphon_animation list
  ; mutable shake_end_time : float
  ; mutable shake_intensity : float
  ; mutable last_frame_time : float
  ; backdrop_cache : backdrop_cache
  }

(* 2x larger sector spacing in open space so ships cruise across vast cosmic sectors *)
let create_camera () =
  { x = 0.0
  ; y = 0.0
  ; zoom = 0.58
  ; target_x = 0.0
  ; target_y = 0.0
  ; target_zoom = 0.58
  ; hex_size = 440.0
  }

let set_camera_immediate camera x y zoom =
  camera.x <- x;
  camera.y <- y;
  camera.zoom <- zoom;
  camera.target_x <- x;
  camera.target_y <- y;
  camera.target_zoom <- zoom

let step_camera camera dt =
  let alpha = 1.0 -. exp (-.11.0 *. dt) in
  let dx = camera.target_x -. camera.x in
  let dy = camera.target_y -. camera.y in
  let dz = camera.target_zoom -. camera.zoom in
  if abs_float dx > 0.1 then camera.x <- camera.x +. (dx *. alpha)
  else camera.x <- camera.target_x;
  if abs_float dy > 0.1 then camera.y <- camera.y +. (dy *. alpha)
  else camera.y <- camera.target_y;
  if abs_float dz > 0.0005 then camera.zoom <- camera.zoom +. (dz *. alpha)
  else camera.zoom <- camera.target_zoom

let create_animation_state () =
  { active_flights = []
  ; active_battles = []
  ; active_callouts = []
  ; active_siphons = []
  ; shake_end_time = 0.0
  ; shake_intensity = 0.0
  ; last_frame_time = 0.0
  ; backdrop_cache = { width = 0; height = 0; canvas = None }
  }

let world_to_screen camera world_x world_y viewport_width viewport_height =
  ( ((world_x -. camera.x) *. camera.zoom) +. (viewport_width *. 0.5)
  , ((world_y -. camera.y) *. camera.zoom) +. (viewport_height *. 0.5) )

let screen_to_world camera screen_x screen_y viewport_width viewport_height =
  ( ((screen_x -. (viewport_width *. 0.5)) /. camera.zoom) +. camera.x
  , ((screen_y -. (viewport_height *. 0.5)) /. camera.zoom) +. camera.y )

let rgba_css red green blue alpha =
  Js.string (Printf.sprintf "rgba(%d,%d,%d,%.3f)" red green blue alpha)

let coord_hash coord =
  abs (((coord.q * 73856093) lxor (coord.r * 19349663)) land 0x3fffffff)

let coord_phase coord =
  float_of_int (coord_hash coord mod 360) *. 0.01745

(* Direct contiguous space-plane hex picking (shared plane, exact axial rounding) *)
let pick_hex
    (game_state : Game_state.t)
    (camera : camera)
    (_animations : animation_state)
    screen_x
    screen_y
    viewport_width
    viewport_height
  =
  let world_x, world_y =
    screen_to_world camera screen_x screen_y viewport_width viewport_height
  in
  let coord = world_to_hex world_x world_y camera.hex_size in
  if CoordMap.mem coord game_state.sectors then Some coord else None

let trace_sharp_hex
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    radius
  =
  context##beginPath;
  for i = 0 to 5 do
    let cx, cy = hex_corner center_x center_y radius i in
    if i = 0 then context##moveTo (to_js_number cx) (to_js_number cy)
    else context##lineTo (to_js_number cx) (to_js_number cy)
  done;
  context##closePath

let draw_chamfered_rect
    (context : Dom_html.canvasRenderingContext2D Js.t)
    x
    y
    w
    h
    chamfer
  =
  let c = min chamfer (min (w *. 0.4) (h *. 0.4)) in
  context##beginPath;
  context##moveTo (to_js_number (x +. c)) (to_js_number y);
  context##lineTo (to_js_number (x +. w)) (to_js_number y);
  context##lineTo (to_js_number (x +. w)) (to_js_number (y +. h -. c));
  context##lineTo (to_js_number (x +. w -. c)) (to_js_number (y +. h));
  context##lineTo (to_js_number x) (to_js_number (y +. h));
  context##lineTo (to_js_number x) (to_js_number (y +. c));
  context##closePath

(* Offscreen-cached deep cosmic universe backdrop shining unbroken through all sectors *)
let ensure_backdrop_cache (cache : backdrop_cache) viewport_width viewport_height =
  let iw = max 1 (int_of_float (ceil viewport_width)) in
  let ih = max 1 (int_of_float (ceil viewport_height)) in
  match cache.canvas with
  | Some c when cache.width = iw && cache.height = ih -> c
  | _ ->
    let off = Dom_html.createCanvas Dom_html.document in
    off##.width := iw;
    off##.height := ih;
    let ctx = off##getContext Dom_html._2d_ in
    let w = float_of_int iw in
    let h = float_of_int ih in
    let space_grad =
      ctx##createRadialGradient
        (to_js_number (w *. 0.5)) (to_js_number (h *. 0.44)) (to_js_number 24.0)
        (to_js_number (w *. 0.5)) (to_js_number (h *. 0.5)) (to_js_number (max w h *. 0.90))
    in
    space_grad##addColorStop (to_js_number 0.0) (Js.string "#0d162c");
    space_grad##addColorStop (to_js_number 0.52) (Js.string "#060b17");
    space_grad##addColorStop (to_js_number 1.0) (Js.string "#020409");
    ctx##.fillStyle := Js.Unsafe.coerce space_grad;
    ctx##fillRect (to_js_number 0.0) (to_js_number 0.0) (to_js_number w) (to_js_number h);

    (* Continuous sweeping galactic dust arms *)
    let bands =
      [ (0.18, 0.24, 0.52, (30, 62, 122), 0.16)
      ; (0.82, 0.66, 0.56, (86, 42, 122), 0.14)
      ; (0.50, 0.46, 0.45, (124, 92, 44), 0.08)
      ; (0.30, 0.78, 0.40, (28, 98, 114), 0.10)
      ; (0.72, 0.20, 0.36, (44, 68, 132), 0.10)
      ]
    in
    List.iter
      (fun (nx, ny, nr, (r, g, b), a) ->
        let cx = w *. nx in
        let cy = h *. ny in
        let cr = max w h *. nr in
        let gr =
          ctx##createRadialGradient
            (to_js_number cx) (to_js_number cy) (to_js_number 1.0)
            (to_js_number cx) (to_js_number cy) (to_js_number cr)
        in
        gr##addColorStop (to_js_number 0.0) (rgba_css r g b a);
        gr##addColorStop (to_js_number 0.52) (rgba_css r g b (a *. 0.36));
        gr##addColorStop (to_js_number 1.0) (rgba_css r g b 0.0);
        ctx##.fillStyle := Js.Unsafe.coerce gr;
        ctx##fillRect (to_js_number 0.0) (to_js_number 0.0) (to_js_number w) (to_js_number h))
      bands;

    (* 320 crisp deep-field stars baked once *)
    for i = 0 to 319 do
      let hval = abs (((i + 17) * 26544357) land 0x3fffffff) in
      let sx = float_of_int (hval mod 10000) /. 10000.0 *. w in
      let sy = float_of_int ((hval / 10000) mod 10000) /. 10000.0 *. h in
      let alpha = 0.14 +. (0.44 *. float_of_int (hval mod 100) /. 100.0) in
      let rad = if i mod 22 = 0 then 1.45 else if i mod 6 = 0 then 0.95 else 0.58 in
      ctx##.fillStyle :=
        if i mod 11 = 0 then rgba_css 255 216 172 alpha
        else if i mod 7 = 0 then rgba_css 166 212 255 alpha
        else rgba_css 226 238 255 alpha;
      ctx##beginPath;
      ctx##arc (to_js_number sx) (to_js_number sy) (to_js_number rad)
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      ctx##fill
    done;

    cache.width <- iw;
    cache.height <- ih;
    cache.canvas <- Some off;
    off

let draw_universe_backdrop
    (context : Dom_html.canvasRenderingContext2D Js.t)
    (cache : backdrop_cache)
    camera
    elapsed_seconds
    viewport_width
    viewport_height
  =
  let cached = ensure_backdrop_cache cache viewport_width viewport_height in
  context##drawImage_fromCanvasWithSize
    cached (to_js_number 0.0) (to_js_number 0.0)
    (to_js_number viewport_width) (to_js_number viewport_height);

  (* Multi-layer parallax twinkling stars + drifting foreground space dust *)
  let wrap value span =
    let w = mod_float (value +. 19200.0) (span +. 120.0) in
    w -. 60.0
  in
  for i = 0 to 109 do
    let hval = abs (((i + 1) * 48271) land 0x3fffffff) in
    let bx = float_of_int (hval mod 3600) -. 1800.0 in
    let by = float_of_int ((hval / 3600) mod 3600) -. 1800.0 in
    let is_dust = i >= 78 in
    let parallax =
      if is_dust then 0.28
      else if i mod 3 = 0 then 0.16
      else if i mod 2 = 0 then 0.09
      else 0.045
    in
    let drift_x = if is_dust then elapsed_seconds *. (4.5 +. float_of_int (i mod 5)) else 0.0 in
    let drift_y = if is_dust then elapsed_seconds *. -1.9 else 0.0 in
    let sx = wrap (bx -. (camera.x *. parallax) +. drift_x) viewport_width in
    let sy = wrap (by -. (camera.y *. parallax) +. drift_y) viewport_height in
    let twinkle =
      0.55 +. (0.45 *. sin ((elapsed_seconds *. (1.0 +. float_of_int (i mod 4) *. 0.38)) +. float_of_int i))
    in
    if is_dust then begin
      context##.fillStyle := rgba_css 166 208 248 (0.14 *. twinkle);
      context##beginPath;
      context##arc (to_js_number sx) (to_js_number sy) (to_js_number 1.45)
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##fill
    end
    else begin
      let alpha = (0.28 +. (0.48 *. float_of_int (hval mod 100) /. 100.0)) *. twinkle in
      let rad = if i mod 10 = 0 then 1.65 else 1.05 in
      context##.fillStyle :=
        if i mod 10 = 0 then rgba_css 255 222 178 alpha
        else if i mod 6 = 0 then rgba_css 158 214 255 alpha
        else rgba_css 236 244 255 alpha;
      context##beginPath;
      context##arc (to_js_number sx) (to_js_number sy) (to_js_number rad)
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##fill
    end
  done

(* Lightweight translucent holographic resource strips tucked along the shared lower-front hex edge *)
let draw_holo_resource_edge_bars
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    (sector : sector)
    brightness
  =
  if sector_has_initial_deposits sector && not (sector_is_depleted sector) && hex_radius >= 70.0 then begin
    let r = hex_radius *. 0.94 in
    let c0x, c0y = hex_corner center_x center_y r 0 in
    let c1x, c1y = hex_corner center_x center_y r 1 in
    let c2x, c2y = hex_corner center_x center_y r 2 in
    let draw_edge_bar ax ay bx by t0 t1 ratio (cr, cg, cb) =
      let sx = ax +. ((bx -. ax) *. t0) in
      let sy = ay +. ((by -. ay) *. t0) in
      let ex = ax +. ((bx -. ax) *. t1) in
      let ey = ay +. ((by -. ay) *. t1) in
      let fx = sx +. ((ex -. sx) *. ratio) in
      let fy = sy +. ((ey -. sy) *. ratio) in
      context##.lineCap := Js.string "round";
      context##.strokeStyle := rgba_css 8 16 30 (0.58 *. brightness);
      context##.lineWidth := to_js_number 3.6;
      context##beginPath;
      context##moveTo (to_js_number sx) (to_js_number sy);
      context##lineTo (to_js_number ex) (to_js_number ey);
      context##stroke;
      if ratio > 0.01 then begin
        context##.strokeStyle := rgba_css cr cg cb (0.82 *. brightness);
        context##.lineWidth := to_js_number 1.9;
        context##beginPath;
        context##moveTo (to_js_number sx) (to_js_number sy);
        context##lineTo (to_js_number fx) (to_js_number fy);
        context##stroke
      end
    in
    let left_items =
      (if sector.max_deposits.fuel > 0 then
         [ (float_of_int sector.deposits.fuel /. float_of_int sector.max_deposits.fuel, (88, 218, 162)) ]
       else [])
      @ (if sector.max_deposits.metal > 0 then
           [ (float_of_int sector.deposits.metal /. float_of_int sector.max_deposits.metal, (176, 202, 228)) ]
         else [])
    in
    let right_items =
      (if sector.max_deposits.research > 0 then
         [ (float_of_int sector.deposits.research /. float_of_int sector.max_deposits.research, (116, 178, 250)) ]
       else [])
      @ (if sector.max_deposits.crystals > 0 then
           [ (float_of_int sector.deposits.crystals /. float_of_int sector.max_deposits.crystals, (246, 202, 92)) ]
         else [])
    in
    let draw_side ax ay bx by items =
      match items with
      | [ (ratio, col) ] -> draw_edge_bar ax ay bx by 0.28 0.72 ratio col
      | [ (r1, c1); (r2, c2) ] ->
        draw_edge_bar ax ay bx by 0.18 0.46 r1 c1;
        draw_edge_bar ax ay bx by 0.54 0.82 r2 c2
      | _ -> ()
    in
    draw_side c2x c2y c1x c1y left_items;
    draw_side c1x c1y c0x c0y right_items
  end

(* Glowing holographic gravity-well rings projected onto open space for Core Ring & Throne *)
let draw_gravity_well_ring
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    ~is_throne
    ~brightness
    ~elapsed_seconds
    ~phase
  =
  let shimmer = 0.78 +. (0.22 *. sin ((elapsed_seconds *. 2.2) +. phase)) in
  context##save;
  context##.globalCompositeOperation := Js.string "lighter";

  (* Wide luminous golden gravity-well wash bleeding into surrounding space *)
  let well_r = hex_radius *. (if is_throne then 1.38 else 0.86) in
  let grad =
    context##createRadialGradient
      (to_js_number center_x) (to_js_number center_y) (to_js_number 4.0)
      (to_js_number center_x) (to_js_number center_y) (to_js_number well_r)
  in
  if is_throne then begin
    grad##addColorStop (to_js_number 0.0) (rgba_css 255 234 156 (0.48 *. brightness));
    grad##addColorStop (to_js_number 0.34) (rgba_css 242 184 68 (0.26 *. shimmer *. brightness));
    grad##addColorStop (to_js_number 0.70) (rgba_css 184 122 42 (0.09 *. brightness));
    grad##addColorStop (to_js_number 1.0) (rgba_css 120 72 20 0.0)
  end
  else begin
    grad##addColorStop (to_js_number 0.0) (rgba_css 252 216 116 (0.28 *. shimmer *. brightness));
    grad##addColorStop (to_js_number 0.55) (rgba_css 224 164 56 (0.11 *. brightness));
    grad##addColorStop (to_js_number 1.0) (rgba_css 160 100 24 0.0)
  end;
  context##.fillStyle := Js.Unsafe.coerce grad;
  context##beginPath;
  context##arc (to_js_number center_x) (to_js_number center_y) (to_js_number well_r)
    (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
  context##fill;

  (* Concentric isometric spacetime gravity contour rings *)
  context##translate (to_js_number center_x) (to_js_number center_y);
  context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);

  let draw_contour r_scale speed arc_len (r, g, b) width alpha =
    context##.strokeStyle := rgba_css r g b (alpha *. brightness);
    context##.lineWidth := to_js_number width;
    context##beginPath;
    context##arc (to_js_number 0.0) (to_js_number 0.0)
      (to_js_number (hex_radius *. r_scale))
      (to_js_number ((elapsed_seconds *. speed) +. phase))
      (to_js_number ((elapsed_seconds *. speed) +. phase +. arc_len)) Js._false;
    context##stroke
  in

  if is_throne then begin
    (* Pulsing gravitational ripple wave expanding outward *)
    let wave = mod_float (elapsed_seconds *. 0.32) 1.0 in
    draw_contour (0.26 +. (0.66 *. wave)) 0.0 (2.0 *. pi) (255, 214, 96) 1.6 ((1.0 -. wave) *. 0.55);
    (* Triple holographic containment & gravity rings *)
    draw_contour 0.84 0.18 (2.0 *. pi) (242, 194, 84) 1.2 0.34;
    draw_contour 0.66 0.36 5.1 (255, 220, 108) 2.2 0.72;
    draw_contour 0.48 (-0.65) 4.4 (114, 232, 255) 1.7 0.64;
    draw_contour 0.32 0.90 3.6 (255, 232, 152) 1.4 0.55;
    (* Radial gravitational compass ticks around the Throne well *)
    context##.strokeStyle := rgba_css 248 206 102 (0.34 *. brightness);
    context##.lineWidth := to_js_number 1.1;
    for i = 0 to 11 do
      let a = (float_of_int i *. pi /. 6.0) +. (elapsed_seconds *. 0.06) in
      let r_in = hex_radius *. 0.70 in
      let r_out = hex_radius *. (if i mod 2 = 0 then 0.88 else 0.79) in
      context##beginPath;
      context##moveTo (to_js_number (r_in *. cos a)) (to_js_number (r_in *. sin a));
      context##lineTo (to_js_number (r_out *. cos a)) (to_js_number (r_out *. sin a));
      context##stroke
    done
  end
  else begin
    (* Core Ring sector holographic gravity ring *)
    draw_contour 0.62 0.22 (2.0 *. pi) (238, 192, 86) 1.0 0.24;
    draw_contour 0.42 0.48 4.8 (252, 214, 102) 1.7 0.56;
    draw_contour 0.26 (-0.72) 3.8 (118, 224, 248) 1.1 0.38
  end;
  context##restore

let draw_planet_sphere
    (context : Dom_html.canvasRenderingContext2D Js.t)
    planet_x
    planet_y
    planet_radius
    biome_index
    has_ring
    has_moon
    brightness
    elapsed_seconds
    planet_phase
  =
  if has_ring then begin
    context##save;
    context##translate (to_js_number planet_x) (to_js_number planet_y);
    context##rotate (to_js_number (-0.26 +. (0.12 *. sin planet_phase)));
    context##scale (to_js_number 1.0) (to_js_number 0.34);
    context##.strokeStyle := rgba_css 206 196 176 (0.50 *. brightness);
    context##.lineWidth := to_js_number (max 1.8 (planet_radius *. 0.26));
    context##beginPath;
    context##arc (to_js_number 0.0) (to_js_number 0.0)
      (to_js_number (planet_radius *. 1.92))
      (to_js_number pi) (to_js_number (2.0 *. pi)) Js._false;
    context##stroke;
    context##restore
  end;

  let (lit_r, lit_g, lit_b), (mid_r, mid_g, mid_b), (dark_r, dark_g, dark_b), (atm_r, atm_g, atm_b) =
    match biome_index mod 6 with
    | 0 -> ((166, 222, 246), (56, 128, 182), (14, 30, 56), (112, 206, 255))
    | 1 -> ((238, 198, 148), (178, 122, 72), (56, 36, 22), (242, 186, 118))
    | 2 -> ((224, 238, 250), (142, 174, 206), (38, 54, 78), (178, 218, 255))
    | 3 -> ((168, 134, 124), (84, 58, 56), (24, 18, 22), (236, 126, 72))
    | 4 -> ((232, 198, 158), (168, 118, 86), (52, 34, 30), (235, 190, 142))
    | _ -> ((164, 218, 194), (68, 134, 118), (18, 42, 42), (102, 222, 186))
  in
  let sphere_grad =
    context##createRadialGradient
      (to_js_number (planet_x -. (planet_radius *. 0.38)))
      (to_js_number (planet_y -. (planet_radius *. 0.38)))
      (to_js_number (planet_radius *. 0.08))
      (to_js_number planet_x) (to_js_number planet_y)
      (to_js_number (planet_radius *. 1.06))
  in
  sphere_grad##addColorStop (to_js_number 0.0) (rgba_css lit_r lit_g lit_b (0.98 *. brightness));
  sphere_grad##addColorStop (to_js_number 0.56) (rgba_css mid_r mid_g mid_b (0.98 *. brightness));
  sphere_grad##addColorStop (to_js_number 1.0) (rgba_css dark_r dark_g dark_b (0.98 *. brightness));
  context##.fillStyle := Js.Unsafe.coerce sphere_grad;
  context##beginPath;
  context##arc (to_js_number planet_x) (to_js_number planet_y)
    (to_js_number planet_radius) (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
  context##fill;

  context##.strokeStyle := rgba_css atm_r atm_g atm_b (0.50 *. brightness);
  context##.lineWidth := to_js_number (max 1.0 (planet_radius *. 0.14));
  context##beginPath;
  context##arc (to_js_number planet_x) (to_js_number planet_y)
    (to_js_number (planet_radius *. 0.96)) (to_js_number (-2.55)) (to_js_number (-0.75)) Js._false;
  context##stroke;

  if has_ring then begin
    context##save;
    context##translate (to_js_number planet_x) (to_js_number planet_y);
    context##rotate (to_js_number (-0.26 +. (0.12 *. sin planet_phase)));
    context##scale (to_js_number 1.0) (to_js_number 0.34);
    context##.strokeStyle := rgba_css 224 212 192 (0.68 *. brightness);
    context##.lineWidth := to_js_number (max 1.8 (planet_radius *. 0.26));
    context##beginPath;
    context##arc (to_js_number 0.0) (to_js_number 0.0)
      (to_js_number (planet_radius *. 1.92))
      (to_js_number 0.0) (to_js_number pi) Js._false;
    context##stroke;
    context##restore
  end;

  if has_moon then begin
    let moon_angle = (elapsed_seconds *. 1.45) +. planet_phase in
    let moon_x = planet_x +. (planet_radius *. 1.72 *. cos moon_angle) in
    let moon_y = planet_y +. (planet_radius *. 1.72 *. sin moon_angle *. 0.54) in
    context##.fillStyle := rgba_css 206 214 226 (0.92 *. brightness);
    context##beginPath;
    context##arc (to_js_number moon_x) (to_js_number moon_y)
      (to_js_number (max 1.6 (planet_radius *. 0.24)))
      (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##fill
  end

(* Expansive Star System in open space with wide corona bleed & depth-sorted planets *)
let draw_star_system_art
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    brightness
    elapsed_seconds
    coord
  =
  let hash = coord_hash coord in
  let phase = coord_phase coord in
  let star_variant = hash mod 6 in
  let planet_count = 1 + ((hash / 7) mod 3) in
  let orbit_scales = [| 0.22; 0.36; 0.50 |] in

  for i = 0 to planet_count - 1 do
    context##save;
    context##translate (to_js_number center_x) (to_js_number center_y);
    context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);
    context##.strokeStyle := rgba_css 138 190 238 (0.14 *. brightness);
    context##.lineWidth := to_js_number 0.9;
    context##beginPath;
    context##arc (to_js_number 0.0) (to_js_number 0.0)
      (to_js_number (hex_radius *. orbit_scales.(i)))
      (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##stroke;
    context##restore
  done;

  let planets =
    Array.init planet_count (fun idx ->
      let orbit_r = hex_radius *. orbit_scales.(idx) in
      let speed = 0.44 /. (1.0 +. (float_of_int idx *. 0.62)) in
      let p_phase = phase +. (float_of_int ((hash / (11 + idx * 5)) mod 628) *. 0.01) in
      let angle = (elapsed_seconds *. speed) +. p_phase in
      let px = center_x +. (orbit_r *. cos angle) in
      let py = center_y +. (orbit_r *. sin angle *. isometric_y_scale) -. (hex_radius *. 0.02) in
      let biome = (hash / (13 + idx * 7)) + idx in
      let pr =
        let base_r =
          if biome mod 6 = 4 then 0.048
          else 0.028 +. (0.012 *. float_of_int ((hash + idx) mod 3) /. 2.0)
        in
        clamp_float (hex_radius *. base_r) 3.5 16.0
      in
      let has_ring = (biome mod 6 = 4) || (((hash + idx) mod 6) = 0) in
      let has_moon = idx >= 1 && (((hash / 3) + idx) mod 3 = 0) in
      (sin angle, px, py, pr, biome, has_ring, has_moon, p_phase))
  in

  Array.iter
    (fun (sin_a, px, py, pr, biome, has_ring, has_moon, p_phase) ->
      if sin_a < 0.0 then
        draw_planet_sphere context px py pr biome has_ring has_moon brightness elapsed_seconds p_phase)
    planets;

  let star_y = center_y -. (hex_radius *. 0.02) in
  let draw_star sx sy sr (cr, cg, cb) (mr, mg, mb) =
    context##save;
    context##.globalCompositeOperation := Js.string "lighter";
    (* Soft wide starlight wash illuminating contiguous surrounding space *)
    let ambient =
      context##createRadialGradient
        (to_js_number sx) (to_js_number sy) (to_js_number (sr *. 0.15))
        (to_js_number sx) (to_js_number sy) (to_js_number (sr *. 5.2))
    in
    ambient##addColorStop (to_js_number 0.0) (rgba_css cr cg cb (0.90 *. brightness));
    ambient##addColorStop (to_js_number 0.22) (rgba_css mr mg mb (0.46 *. brightness));
    ambient##addColorStop (to_js_number 0.54) (rgba_css mr mg mb (0.14 *. brightness));
    ambient##addColorStop (to_js_number 1.0) (rgba_css mr mg mb 0.0);
    context##.fillStyle := Js.Unsafe.coerce ambient;
    context##beginPath;
    context##arc (to_js_number sx) (to_js_number sy) (to_js_number (sr *. 5.2))
      (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##fill;

    let spike_h = sr *. 2.8 in
    let spike_v = sr *. 1.6 in
    context##.strokeStyle := rgba_css cr cg cb (0.44 *. brightness);
    context##.lineWidth := to_js_number 1.15;
    context##beginPath;
    context##moveTo (to_js_number (sx -. spike_h)) (to_js_number sy);
    context##lineTo (to_js_number (sx +. spike_h)) (to_js_number sy);
    context##moveTo (to_js_number sx) (to_js_number (sy -. spike_v));
    context##lineTo (to_js_number sx) (to_js_number (sy +. spike_v));
    context##stroke;
    context##restore;

    context##.fillStyle := rgba_css cr cg cb (0.96 *. brightness);
    context##beginPath;
    context##arc (to_js_number sx) (to_js_number sy) (to_js_number (sr *. 0.56))
      (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##fill
  in
  let pulse = 1.0 +. (0.04 *. sin ((elapsed_seconds *. 2.0) +. phase)) in
  let base_sr = clamp_float (hex_radius *. 0.088) 7.0 28.0 in
  (match star_variant with
   | 0 -> draw_star center_x star_y (base_sr *. 1.05 *. pulse) (232, 245, 255) (92, 166, 238)
   | 1 -> draw_star center_x star_y (base_sr *. 1.18 *. pulse) (255, 206, 168) (214, 88, 56)
   | 2 ->
     let ba = (elapsed_seconds *. 0.82) +. phase in
     let sep = base_sr *. 0.72 in
     let x1 = center_x +. (sep *. cos ba) in
     let y1 = star_y +. (sep *. sin ba *. isometric_y_scale) in
     let x2 = center_x -. (sep *. cos ba) in
     let y2 = star_y -. (sep *. sin ba *. isometric_y_scale) in
     draw_star x1 y1 (base_sr *. 0.85 *. pulse) (255, 234, 192) (226, 164, 78);
     draw_star x2 y2 (base_sr *. 0.68 *. pulse) (224, 242, 255) (96, 174, 242)
   | 3 -> draw_star center_x star_y (base_sr *. 0.96 *. pulse) (255, 224, 174) (224, 146, 66)
   | 4 -> draw_star center_x star_y (base_sr *. 0.86 *. pulse) (245, 250, 255) (136, 186, 238)
   | _ -> draw_star center_x star_y (base_sr *. 1.02 *. pulse) (255, 244, 212) (230, 182, 94));

  Array.iter
    (fun (sin_a, px, py, pr, biome, has_ring, has_moon, p_phase) ->
      if sin_a >= 0.0 then
        draw_planet_sphere context px py pr biome has_ring has_moon brightness elapsed_seconds p_phase)
    planets

(* Sprawling open-space Asteroid Belt with dust haze + drifting outer mineral pebbles *)
let draw_asteroid_belt_art
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    brightness
    elapsed_seconds
    coord
  =
  let sprites = Lazy.force global_sprites in
  let hash = coord_hash coord in
  let phase = coord_phase coord in
  let sprite =
    match hash mod 3 with
    | 0 -> sprites.asteroid_1
    | 1 -> sprites.asteroid_2
    | _ -> sprites.asteroid_3
  in
  let bob = 2.4 *. sin ((elapsed_seconds *. 1.1) +. phase) in

  (* Soft dusty belt haze bleeding across open space *)
  let dust_r = hex_radius *. 0.78 in
  let dust =
    context##createRadialGradient
      (to_js_number center_x) (to_js_number center_y) (to_js_number 4.0)
      (to_js_number center_x) (to_js_number center_y) (to_js_number dust_r)
  in
  dust##addColorStop (to_js_number 0.0) (rgba_css 138 128 118 (0.16 *. brightness));
  dust##addColorStop (to_js_number 0.60) (rgba_css 102 96 92 (0.06 *. brightness));
  dust##addColorStop (to_js_number 1.0) (rgba_css 80 76 74 0.0);
  context##.fillStyle := Js.Unsafe.coerce dust;
  context##beginPath;
  context##arc (to_js_number center_x) (to_js_number center_y) (to_js_number dust_r)
    (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
  context##fill;

  (* Subtle drifting outer pebbles spanning the wider 2x sector *)
  for i = 0 to 5 do
    let a = (float_of_int i *. 1.047) +. phase +. (elapsed_seconds *. 0.05) in
    let r_orb = hex_radius *. (0.48 +. (0.16 *. float_of_int (i mod 3) /. 2.0)) in
    let px = center_x +. (r_orb *. cos a) in
    let py = center_y +. (r_orb *. sin a *. isometric_y_scale) in
    let sz = clamp_float (hex_radius *. (0.012 +. (0.008 *. float_of_int (i mod 2)))) 1.5 4.2 in
    context##.fillStyle := rgba_css 156 150 144 (0.68 *. brightness);
    context##beginPath;
    context##arc (to_js_number px) (to_js_number py) (to_js_number sz)
      (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##fill
  done;

  context##save;
  context##translate (to_js_number center_x) (to_js_number (center_y -. (hex_radius *. 0.02) +. bob));
  if (hash / 3) mod 2 = 1 then context##scale (to_js_number (-1.0)) (to_js_number 1.0);
  context##.globalAlpha := to_js_number brightness;
  ignore (draw_centered_sprite context sprite (hex_radius *. 0.94));
  context##restore

(* Cross-boundary volumetric cosmic Nebula clouds merging organically across neighboring sectors *)
let draw_nebula_art
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    brightness
    elapsed_seconds
    coord
  =
  let sprites = Lazy.force global_sprites in
  let hash = coord_hash coord in
  let phase = coord_phase coord in
  let sprite =
    match hash mod 3 with
    | 0 -> sprites.nebula_plum
    | 1 -> sprites.nebula_teal
    | _ -> sprites.nebula_amber
  in
  let drift_x = hex_radius *. 0.028 *. cos ((elapsed_seconds *. 0.35) +. phase) in
  let drift_y = hex_radius *. 0.018 *. sin ((elapsed_seconds *. 0.28) +. phase) in
  (* Oversized 2.15x width so adjacent nebulae organically blend into continuous cloud banks *)
  let w = hex_radius *. 2.15 in
  context##save;
  context##translate (to_js_number (center_x +. drift_x)) (to_js_number (center_y +. drift_y));
  if (hash / 3) mod 2 = 1 then context##scale (to_js_number (-1.0)) (to_js_number 1.0);
  context##.globalAlpha := to_js_number (0.84 *. brightness);
  ignore (draw_centered_sprite context sprite w);
  context##.globalCompositeOperation := Js.string "lighter";
  context##.globalAlpha := to_js_number (0.30 *. brightness *. (0.82 +. (0.18 *. sin ((elapsed_seconds *. 1.4) +. phase))));
  ignore (draw_centered_sprite context sprite (w *. 0.86));
  context##restore

(* Core Ring: Glowing holographic gravity-well ring + Imperial Crystal Obelisk in open space *)
let draw_core_ring_art
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    brightness
    elapsed_seconds
    phase
    ~has_ship
  =
  let sprites = Lazy.force global_sprites in
  draw_gravity_well_ring context center_x center_y hex_radius
    ~is_throne:false ~brightness ~elapsed_seconds ~phase;

  let ox = if has_ship then center_x -. (hex_radius *. 0.30) else center_x in
  let oy = center_y -. (hex_radius *. 0.08) in
  let obelisk_w = clamp_float (hex_radius *. (if has_ship then 0.28 else 0.36)) 34.0 112.0 in
  context##save;
  context##translate (to_js_number ox) (to_js_number oy);
  context##.globalAlpha := to_js_number brightness;
  ignore (draw_centered_sprite context sprites.core_obelisk obelisk_w);
  context##restore

(* Galactic Throne: Radiant holographic gravity-well ring at (0,0) *)
let draw_throne_singularity
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    brightness
    elapsed_seconds
    ~guardian_alive
  =
  draw_gravity_well_ring context center_x center_y hex_radius
    ~is_throne:true ~brightness ~elapsed_seconds ~phase:0.0;

  if not guardian_alive then begin
    let sprites = Lazy.force global_sprites in
    let w = clamp_float (hex_radius *. 0.40) 42.0 128.0 in
    context##save;
    context##translate (to_js_number center_x) (to_js_number (center_y -. (hex_radius *. 0.08)));
    context##.globalAlpha := to_js_number (0.95 *. brightness);
    ignore (draw_centered_sprite context sprites.core_obelisk w);
    context##restore
  end

(* 3/4 Isometric Anomaly Relic Beacon floating freely in open space *)
let draw_anomaly_beacon
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    elapsed_seconds
    phase
  =
  let sprites = Lazy.force global_sprites in
  let bob = 3.2 *. sin ((elapsed_seconds *. 2.4) +. phase) in
  let ax = center_x +. (hex_radius *. 0.34) in
  let ay = center_y -. (hex_radius *. 0.14) +. bob in
  let ring_p = mod_float ((elapsed_seconds *. 0.55) +. phase) 1.0 in

  context##save;
  context##translate (to_js_number ax) (to_js_number (ay +. (hex_radius *. 0.10)));
  context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);
  context##.strokeStyle := rgba_css 206 124 255 ((1.0 -. ring_p) *. 0.72);
  context##.lineWidth := to_js_number 1.5;
  context##beginPath;
  context##arc (to_js_number 0.0) (to_js_number 0.0)
    (to_js_number (hex_radius *. (0.06 +. (0.18 *. ring_p))))
    (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
  context##stroke;
  context##restore;

  context##save;
  context##.globalCompositeOperation := Js.string "lighter";
  let aglow =
    context##createRadialGradient
      (to_js_number ax) (to_js_number ay) (to_js_number 1.0)
      (to_js_number ax) (to_js_number ay) (to_js_number (hex_radius *. 0.18))
  in
  aglow##addColorStop (to_js_number 0.0) (rgba_css 214 134 255 0.50);
  aglow##addColorStop (to_js_number 1.0) (rgba_css 160 80 255 0.0);
  context##.fillStyle := Js.Unsafe.coerce aglow;
  context##beginPath;
  context##arc (to_js_number ax) (to_js_number ay) (to_js_number (hex_radius *. 0.18))
    (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
  context##fill;
  context##restore;

  let bw = clamp_float (hex_radius *. 0.24) 28.0 78.0 in
  context##save;
  context##translate (to_js_number ax) (to_js_number ay);
  ignore (draw_centered_sprite context sprites.anomaly_beacon bw);
  context##restore

(* 3/4 Isometric Flagship cruising in vast open space + compact projected tactical ring *)
let draw_flagship_vessel
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    hex_radius
    ~ship_id
    ~ship_rgb
    ~unlocked_skills
    ~hull
    ~max_hull
    ~fuel
    ~max_fuel
    ~actions_left
    ~max_actions
    ~facing_left
    ~facing_angle
    ~facing_heading
    ~bank_radians
    ~is_player_ship
    ~warp_active
    ~nova_active
    ~elapsed_seconds
    ~phase
    ~is_in_flight
  =
  let has_module skill = List.mem skill unlocked_skills in
  let has_ion = has_module IonEfficiency in
  let has_scanner = has_module DeepScanner in
  let has_siphon = has_module PlasmaSiphon in
  let has_nanites = has_module NaniteRepair in
  let has_plating = has_module ReinforcedPlating in
  let has_railgun = has_module CoreRailgun in

  let red, green, blue = ship_rgb in
  let is_throne_guardian = ship_id = -1 in
  let is_core_picket = ship_id <= -10 in
  let bob_offset =
    if is_in_flight || is_throne_guardian then 0.0
    else 3.0 *. sin ((elapsed_seconds *. 2.2) +. phase)
  in
  let hover_height =
    if is_throne_guardian then clamp_float (hex_radius *. 0.08) 12.0 30.0
    else clamp_float (hex_radius *. 0.13) 18.0 42.0
  in
  let hover_y = center_y -. hover_height +. bob_offset in

  let sprites = Lazy.force global_sprites in
  let chosen_sprite, width_ratio =
    if is_throne_guardian then (sprites.throne_citadel, 0.80)
    else if is_core_picket then (sprites.core_picket, 0.44)
    else if ship_id = 1 then (sprites.rival_vespera, 0.54)
    else if ship_id = 2 then (sprites.rival_aether, 0.54)
    else if ship_id = 3 then (sprites.rival_iron, 0.54)
    else if has_railgun || List.length unlocked_skills >= 5 then
      (sprites.player_mk3, 0.66)
    else if has_plating || has_siphon || List.length unlocked_skills >= 2 then
      (sprites.player_mk2, 0.60)
    else (sprites.player_mk1, 0.54)
  in
  let sprite_width = clamp_float (hex_radius *. width_ratio) 52.0 235.0 in

  (* 1. Homeworld-style holographic plane ring & subtle altitude stem on open space plane *)
  if not is_in_flight then begin
    let ring_r =
      if is_throne_guardian then sprite_width *. 0.54
      else clamp_float (sprite_width *. 0.52) 34.0 88.0
    in
    context##save;
    context##translate (to_js_number center_x) (to_js_number center_y);
    context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);

    if is_player_ship then begin
      let pulse = 1.0 +. (0.025 *. sin (elapsed_seconds *. 3.0)) in
      let halo_col =
        if nova_active then rgba_css 248 198 88 0.72
        else if warp_active then rgba_css 110 238 255 0.74
        else if actions_left > 0 then rgba_css 116 218 248 0.44
        else rgba_css 120 148 180 0.24
      in
      context##.strokeStyle := halo_col;
      context##.lineWidth := to_js_number (if nova_active || warp_active then 2.2 else 1.3);
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number (ring_r *. pulse))
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##stroke;

      let hull_ratio = clamp_float (float_of_int hull /. float_of_int (max 1 max_hull)) 0.0 1.0 in
      let fuel_ratio = clamp_float (float_of_int fuel /. float_of_int (max 1 max_fuel)) 0.0 1.0 in
      let arc_r = ring_r *. 1.15 in
      let deg d = d *. pi /. 180.0 in
      context##.lineCap := Js.string "round";
      context##.strokeStyle := rgba_css 14 22 36 0.80;
      context##.lineWidth := to_js_number 5.0;
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number arc_r) (to_js_number (deg 126.0)) (to_js_number (deg 234.0)) Js._false;
      context##stroke;
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number arc_r) (to_js_number (deg (-54.0))) (to_js_number (deg 54.0)) Js._false;
      context##stroke;
      if hull_ratio > 0.01 then begin
        context##.strokeStyle := rgba_css 232 108 128 0.95;
        context##.lineWidth := to_js_number 3.0;
        context##beginPath;
        context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number arc_r)
          (to_js_number (deg (234.0 -. (108.0 *. hull_ratio))))
          (to_js_number (deg 234.0)) Js._false;
        context##stroke
      end;
      if fuel_ratio > 0.01 then begin
        context##.strokeStyle := rgba_css 86 222 164 0.95;
        context##.lineWidth := to_js_number 3.0;
        context##beginPath;
        context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number arc_r)
          (to_js_number (deg (-54.0)))
          (to_js_number (deg (-54.0 +. (108.0 *. fuel_ratio)))) Js._false;
        context##stroke
      end
    end
    else begin
      context##.strokeStyle := rgba_css red green blue (if is_throne_guardian then 0.45 else 0.56);
      context##.lineWidth := to_js_number (if is_throne_guardian then 1.8 else 1.4);
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number ring_r)
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##stroke
    end;
    context##restore;

    (* Glowing AP diamond pips cleanly seated along front rim of player's tactical ring *)
    if is_player_ship then begin
      let visible_pips = max max_actions actions_left in
      let spread = min 0.72 (0.24 *. float_of_int (max 1 visible_pips - 1)) in
      for i = 0 to visible_pips - 1 do
        let frac =
          if visible_pips <= 1 then 0.0
          else (float_of_int i /. float_of_int (visible_pips - 1)) -. 0.5
        in
        let ang = (pi *. 0.5) +. (frac *. spread) in
        let px = center_x +. (ring_r *. 1.15 *. cos ang) in
        let py = center_y +. (ring_r *. 1.15 *. sin ang *. isometric_y_scale) in
        let sz = clamp_float (ring_r *. 0.075) 3.4 5.8 in
        context##beginPath;
        context##moveTo (to_js_number px) (to_js_number (py -. sz));
        context##lineTo (to_js_number (px +. sz)) (to_js_number py);
        context##lineTo (to_js_number px) (to_js_number (py +. sz));
        context##lineTo (to_js_number (px -. sz)) (to_js_number py);
        context##closePath;
        if i < actions_left then begin
          context##.fillStyle := rgba_css 126 234 255 0.98;
          context##fill;
          context##.strokeStyle := rgba_css 240 252 255 0.90;
          context##.lineWidth := to_js_number 1.0;
          context##stroke
        end
        else begin
          context##.fillStyle := rgba_css 10 18 30 0.92;
          context##fill;
          context##.strokeStyle := rgba_css 110 142 178 0.65;
          context##.lineWidth := to_js_number 1.0;
          context##stroke
        end
      done
    end;

    (* Isometric ground-plane heading pointer on the ring *)
    if not is_throne_guardian then begin
      let iso = isometric_y_scale in
      let hx = cos facing_heading in
      let hy = sin facing_heading in
      let gx = hx in
      let gy = hy /. iso in
      let glen = max 0.0001 (hypot gx gy) in
      let anchor_x = center_x +. (ring_r *. gx /. glen) in
      let anchor_y = center_y +. (ring_r *. gy *. iso /. glen) in
      let pointer_len = clamp_float (ring_r *. 0.19) 8.0 16.0 in
      let half_w = pointer_len *. 0.62 in
      let perp_x = -.hy in
      let perp_y = hx in
      let base_shift = pointer_len *. 0.15 in
      let tip_x = anchor_x +. (hx *. pointer_len) in
      let tip_y = anchor_y +. (hy *. pointer_len) in
      let left_x = anchor_x -. (hx *. base_shift) +. (perp_x *. half_w) in
      let left_y = anchor_y -. (hy *. base_shift) +. (perp_y *. half_w) in
      let right_x = anchor_x -. (hx *. base_shift) -. (perp_x *. half_w) in
      let right_y = anchor_y -. (hy *. base_shift) -. (perp_y *. half_w) in
      context##beginPath;
      context##moveTo (to_js_number tip_x) (to_js_number tip_y);
      context##lineTo (to_js_number left_x) (to_js_number left_y);
      context##lineTo (to_js_number right_x) (to_js_number right_y);
      context##closePath;
      context##.fillStyle :=
        (if is_player_ship then rgba_css 126 234 255 0.96
         else rgba_css red green blue 0.92);
      context##fill;
      context##.strokeStyle :=
        (if is_player_ship then rgba_css 240 252 255 0.82
         else rgba_css red green blue 0.95);
      context##.lineWidth := to_js_number 1.1;
      context##stroke
    end
  end;

  (* 2. 3/4 Isometric Starship Sprite *)
  context##save;
  context##translate (to_js_number center_x) (to_js_number hover_y);
  let total_rotation = facing_angle +. bank_radians in
  if total_rotation <> 0.0 && not is_throne_guardian then
    context##rotate (to_js_number total_rotation);
  if facing_left && not is_throne_guardian then
    context##scale (to_js_number (-1.0)) (to_js_number 1.0);

  if not is_throne_guardian then begin
    let boost =
      (if is_in_flight then 2.15 else 1.0)
      *. (if warp_active then 1.55 else if has_ion then 1.25 else 1.0)
    in
    let flicker = boost *. (0.85 +. (0.18 *. sin ((elapsed_seconds *. 20.0) +. phase))) in
    let plume_len = sprite_width *. 0.26 *. flicker in
    let draw_plume ox oy =
      context##save;
      context##.globalCompositeOperation := Js.string "lighter";
      context##translate (to_js_number ox) (to_js_number oy);
      context##rotate (to_js_number (-2.62));
      let tg =
        context##createLinearGradient
          (to_js_number 0.0) (to_js_number 0.0)
          (to_js_number plume_len) (to_js_number 0.0)
      in
      let pr, pg, pb =
        if ship_id = 1 then (255, 184, 96)
        else if ship_id = 2 then (202, 136, 255)
        else if ship_id = 3 then (255, 112, 128)
        else if is_core_picket then (255, 214, 102)
        else (104, 224, 255)
      in
      tg##addColorStop (to_js_number 0.0) (rgba_css 242 252 255 0.88);
      tg##addColorStop (to_js_number 0.35) (rgba_css pr pg pb 0.56);
      tg##addColorStop (to_js_number 1.0) (rgba_css pr pg pb 0.0);
      context##.fillStyle := Js.Unsafe.coerce tg;
      context##beginPath;
      context##ellipse
        (to_js_number (plume_len *. 0.45)) (to_js_number 0.0)
        (to_js_number (plume_len *. 0.55)) (to_js_number (sprite_width *. 0.036))
        (to_js_number 0.0) (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##fill;
      context##restore
    in
    draw_plume (-.sprite_width *. 0.35) (-.sprite_width *. 0.14);
    draw_plume (-.sprite_width *. 0.25) (-.sprite_width *. 0.22)
  end;

  ignore (draw_centered_sprite context chosen_sprite sprite_width);

  if has_scanner && is_player_ship then begin
    let sweep = 0.28 *. sin (elapsed_seconds *. 2.5) in
    context##save;
    context##.globalCompositeOperation := Js.string "lighter";
    context##.strokeStyle := rgba_css 118 228 255 0.58;
    context##.lineWidth := to_js_number 1.6;
    context##beginPath;
    context##arc (to_js_number (sprite_width *. 0.24)) (to_js_number (sprite_width *. 0.10))
      (to_js_number (sprite_width *. 0.36))
      (to_js_number (0.05 +. sweep)) (to_js_number (0.95 +. sweep)) Js._false;
    context##stroke;
    context##restore
  end;

  if has_nanites && is_player_ship then begin
    let na = 0.22 +. (0.16 *. sin (elapsed_seconds *. 3.2)) in
    context##save;
    context##.globalCompositeOperation := Js.string "lighter";
    context##.strokeStyle := rgba_css 94 236 178 na;
    context##.lineWidth := to_js_number 1.8;
    context##beginPath;
    context##ellipse (to_js_number 0.0) (to_js_number 0.0)
      (to_js_number (sprite_width *. 0.54)) (to_js_number (sprite_width *. 0.36))
      (to_js_number 0.0) (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##stroke;
    context##restore
  end;

  if nova_active && is_player_ship then begin
    context##save;
    context##.globalCompositeOperation := Js.string "lighter";
    let ng =
      context##createRadialGradient
        (to_js_number (sprite_width *. 0.34)) (to_js_number (sprite_width *. 0.16)) (to_js_number 1.0)
        (to_js_number (sprite_width *. 0.34)) (to_js_number (sprite_width *. 0.16)) (to_js_number (sprite_width *. 0.22))
    in
    ng##addColorStop (to_js_number 0.0) (rgba_css 255 246 198 0.92);
    ng##addColorStop (to_js_number 0.5) (rgba_css 248 184 68 0.45);
    ng##addColorStop (to_js_number 1.0) (rgba_css 248 150 40 0.0);
    context##.fillStyle := Js.Unsafe.coerce ng;
    context##beginPath;
    context##arc (to_js_number (sprite_width *. 0.34)) (to_js_number (sprite_width *. 0.16))
      (to_js_number (sprite_width *. 0.22)) (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
    context##fill;
    context##restore
  end;

  context##restore;

  (* 3. Compact chamfered HP pill cleanly above enemy ships *)
  if (not is_in_flight) && (not is_player_ship) then begin
    let bar_w = if is_throne_guardian then 74.0 else 58.0 in
    let bar_h = 18.0 in
    let bar_x = center_x -. (bar_w *. 0.5) in
    let bar_y = hover_y -. (sprite_width *. (if is_throne_guardian then 0.46 else 0.38)) -. bar_h in
    let hull_ratio = clamp_float (float_of_int hull /. float_of_int (max 1 max_hull)) 0.0 1.0 in
    draw_chamfered_rect context bar_x bar_y bar_w bar_h 4.0;
    context##.fillStyle := rgba_css 6 10 20 0.90;
    context##fill;
    context##.strokeStyle := rgba_css red green blue 0.62;
    context##.lineWidth := to_js_number 1.0;
    context##stroke;
    let inner_x = bar_x +. 4.0 in
    let inner_w = bar_w -. 8.0 in
    context##.fillStyle := rgba_css 22 30 46 0.94;
    context##fillRect (to_js_number inner_x) (to_js_number (bar_y +. 3.5)) (to_js_number inner_w) (to_js_number 3.5);
    context##.fillStyle := rgba_css red green blue 0.96;
    context##fillRect (to_js_number inner_x) (to_js_number (bar_y +. 3.5)) (to_js_number (inner_w *. hull_ratio)) (to_js_number 3.5);
    context##.fillStyle := rgba_css 234 244 255 0.96;
    context##.font := Js.string "bold 9px 'JetBrains Mono', monospace";
    context##.textAlign := Js.string "center";
    context##.textBaseline := Js.string "middle";
    context##fillText
      (Js.string (Printf.sprintf "%d/%d" hull max_hull))
      (to_js_number center_x)
      (to_js_number (bar_y +. 12.5))
  end

(* Subtle tactical corner brackets on the contiguous space plane *)
let draw_hex_corner_chevrons
    (context : Dom_html.canvasRenderingContext2D Js.t)
    center_x
    center_y
    radius
    stroke_css
    line_width
    seg_ratio
  =
  let corners = Array.init 6 (fun i -> hex_corner center_x center_y radius i) in
  let lerp_pt (x1, y1) (x2, y2) t = (x1 +. ((x2 -. x1) *. t), y1 +. ((y2 -. y1) *. t)) in
  context##.strokeStyle := stroke_css;
  context##.lineWidth := to_js_number line_width;
  context##.lineCap := Js.string "round";
  context##.lineJoin := Js.string "miter";
  for i = 0 to 5 do
    let prev = corners.((i + 5) mod 6) in
    let cur = corners.(i) in
    let next = corners.((i + 1) mod 6) in
    let p1x, p1y = lerp_pt cur prev seg_ratio in
    let cx, cy = cur in
    let p2x, p2y = lerp_pt cur next seg_ratio in
    context##beginPath;
    context##moveTo (to_js_number p1x) (to_js_number p1y);
    context##lineTo (to_js_number cx) (to_js_number cy);
    context##lineTo (to_js_number p2x) (to_js_number p2y);
    context##stroke
  done

(* Galactic Core Compass when Throne (0,0) is off-screen *)
let draw_core_compass
    (context : Dom_html.canvasRenderingContext2D Js.t)
    (game_state : Game_state.t)
    (camera : camera)
    viewport_width
    viewport_height
    elapsed_seconds
  =
  let throne_wx, throne_wy = hex_to_world { q = 0; r = 0 } camera.hex_size in
  let tx, ty = world_to_screen camera throne_wx throne_wy viewport_width viewport_height in
  let margin_x = 58.0 in
  let margin_top = 74.0 in
  let margin_bot = 82.0 in
  if tx < 0.0 || tx > viewport_width || ty < 0.0 || ty > viewport_height then begin
    let cx = viewport_width *. 0.5 in
    let cy = viewport_height *. 0.5 in
    let dx = tx -. cx in
    let dy = ty -. cy in
    let angle = atan2 dy dx in
    let half_w = max 40.0 ((viewport_width *. 0.5) -. margin_x) in
    let half_h_top = max 40.0 (cy -. margin_top) in
    let half_h_bot = max 40.0 (viewport_height -. margin_bot -. cy) in
    let cos_a = cos angle in
    let sin_a = sin angle in
    let scale_x = if abs_float cos_a > 0.001 then half_w /. abs_float cos_a else 1e9 in
    let scale_y =
      if sin_a < -0.001 then half_h_top /. abs_float sin_a
      else if sin_a > 0.001 then half_h_bot /. abs_float sin_a
      else 1e9
    in
    let t = min scale_x scale_y in
    let ix = clamp_float (cx +. (cos_a *. t)) margin_x (viewport_width -. margin_x) in
    let iy = clamp_float (cy +. (sin_a *. t)) margin_top (viewport_height -. margin_bot) in
    let player = player_ship game_state in
    let dist_hexes = distance player.coord { q = 0; r = 0 } in
    let pulse = 0.78 +. (0.22 *. sin (elapsed_seconds *. 3.0)) in

    let pw = 74.0 in
    let ph = 24.0 in
    draw_chamfered_rect context (ix -. (pw *. 0.5)) (iy -. (ph *. 0.5)) pw ph 6.0;
    context##.fillStyle := rgba_css 14 14 22 0.88;
    context##fill;
    context##.strokeStyle := rgba_css 242 198 96 (0.72 *. pulse);
    context##.lineWidth := to_js_number 1.2;
    context##stroke;

    context##save;
    context##translate (to_js_number (ix +. (cos_a *. 44.0))) (to_js_number (iy +. (sin_a *. 20.0)));
    context##rotate (to_js_number angle);
    context##.fillStyle := rgba_css 246 206 102 (0.95 *. pulse);
    context##beginPath;
    context##moveTo (to_js_number 6.0) (to_js_number 0.0);
    context##lineTo (to_js_number (-4.0)) (to_js_number (-4.5));
    context##lineTo (to_js_number (-2.0)) (to_js_number 0.0);
    context##lineTo (to_js_number (-4.0)) (to_js_number 4.5);
    context##closePath;
    context##fill;
    context##restore;

    context##.fillStyle := rgba_css 248 214 120 0.96;
    context##.font := Js.string "bold 9.5px 'JetBrains Mono', monospace";
    context##.textAlign := Js.string "center";
    context##.textBaseline := Js.string "middle";
    context##fillText
      (Js.string (Printf.sprintf "CORE · %d" dist_hexes))
      (to_js_number ix) (to_js_number iy)
  end

let render_map
    (context : Dom_html.canvasRenderingContext2D Js.t)
    (game_state : Game_state.t)
    (camera : camera)
    (animations : animation_state)
    ~(hovered_hex : coord option)
    ~(elapsed_seconds : float)
    ~(viewport_width : float)
    ~(viewport_height : float)
  =
  let dt =
    if animations.last_frame_time <= 0.0 then 0.016
    else clamp_float (elapsed_seconds -. animations.last_frame_time) 0.001 0.06
  in
  animations.last_frame_time <- elapsed_seconds;
  step_camera camera dt;

  animations.active_flights <-
    List.filter (fun (f : fleet_flight_animation) -> elapsed_seconds -. f.start_time < f.duration)
      animations.active_flights;
  animations.active_battles <-
    List.filter (fun (a : battle_animation) -> elapsed_seconds -. a.start_time < a.duration)
      animations.active_battles;
  animations.active_callouts <-
    List.filter (fun (a : callout_animation) -> elapsed_seconds -. a.start_time < a.duration)
      animations.active_callouts;
  animations.active_siphons <-
    List.filter (fun (a : siphon_animation) -> elapsed_seconds -. a.start_time < a.duration)
      animations.active_siphons;

  let shake_x, shake_y =
    if elapsed_seconds < animations.shake_end_time then
      let decay = (animations.shake_end_time -. elapsed_seconds) /. 0.34 in
      let mag = animations.shake_intensity *. clamp_float decay 0.0 1.0 in
      (sin (elapsed_seconds *. 86.0) *. mag, cos (elapsed_seconds *. 74.0) *. mag)
    else (0.0, 0.0)
  in
  context##save;
  context##translate (to_js_number shake_x) (to_js_number shake_y);

  (* 1. Continuous Open-Space Deep-Cosmos Universe Backdrop *)
  draw_universe_backdrop context animations.backdrop_cache camera elapsed_seconds
    viewport_width viewport_height;

  let hex_radius = camera.hex_size *. camera.zoom in
  let is_flight_destination coord =
    List.exists (fun (f : fleet_flight_animation) -> f.target_coord = coord)
      animations.active_flights
  in
  let throne_guardian_alive =
    List.exists (fun (s : flagship) -> s.id = -1 && s.alive) game_state.ships
  in

  let visible_sectors =
    CoordMap.bindings game_state.sectors
    |> List.filter_map (fun (coord, sector) ->
           let wx, wy = hex_to_world coord camera.hex_size in
           let sx, sy = world_to_screen camera wx wy viewport_width viewport_height in
           if sx >= -.hex_radius *. 2.4
              && sx <= viewport_width +. (hex_radius *. 2.4)
              && sy >= -.hex_radius *. 2.4
              && sy <= viewport_height +. (hex_radius *. 2.4)
           then Some (sx, sy, coord, sector)
           else None)
    |> List.sort (fun (_, ya, _, _) (_, yb, _, _) -> Float.compare ya yb)
  in

  (* 2. Pass 1a: Sprawling Cross-Boundary Nebulae (rendered beneath the holo-grid so space feels vast & continuous) *)
  List.iter
    (fun (sx, sy, coord, sector) ->
      let vis = if game_state.reveal_all_fog then Visible else sector.player_visibility in
      if vis <> Unexplored && sector.sector_type = Nebula then begin
        let brightness = if vis = Visible then 1.0 else 0.44 in
        let art_brightness = brightness *. (if sector_is_depleted sector then 0.42 else 1.0) in
        draw_nebula_art context sx sy hex_radius art_brightness elapsed_seconds coord
      end)
    visible_sectors;

  (* 3. Pass 1b: Single Seamless Flush Isometric Sensor Grid (radius = 1.0, zero walls, zero gaps) *)
  context##save;
  List.iter
    (fun (sx, sy, coord, sector) ->
      let vis = if game_state.reveal_all_fog then Visible else sector.player_visibility in
      if vis <> Unexplored then begin
        let is_vis = vis = Visible in
        let is_core = sector.sector_type = CoreRing || sector.sector_type = Throne in
        (* Whisper-thin shared hex boundary — flush edge-to-edge *)
        trace_sharp_hex context sx sy hex_radius;
        context##.strokeStyle :=
          if is_core then rgba_css 238 194 92 (if is_vis then 0.16 else 0.08)
          else rgba_css 118 176 232 (if is_vis then 0.095 else 0.048);
        context##.lineWidth := to_js_number 1.0;
        context##stroke;

        (* Subtle glowing precision vertex ticks at shared corners *)
        if is_vis && hex_radius >= 75.0 then begin
          context##.fillStyle :=
            if is_core then rgba_css 248 212 116 0.36
            else rgba_css 138 202 248 0.24;
          for ci = 0 to 5 do
            let cx, cy = hex_corner sx sy hex_radius ci in
            context##fillRect
              (to_js_number (cx -. 1.1)) (to_js_number (cy -. 1.1))
              (to_js_number 2.2) (to_js_number 2.2)
          done
        end;

        (* Diegetic lightweight edge resource micro-bars on the shared plane *)
        let brightness = if is_vis then 1.0 else 0.45 in
        draw_holo_resource_edge_bars context sx sy hex_radius sector brightness
      end)
    visible_sectors;
  context##restore;

  (* 4. Pass 1c: Open-Space Cosmic Objects (Stars, Asteroids, Core Gravity Wells, Obelisks, Anomalies) *)
  List.iter
    (fun (sx, sy, coord, sector) ->
      let vis = if game_state.reveal_all_fog then Visible else sector.player_visibility in
      if vis <> Unexplored then begin
        let brightness = if vis = Visible then 1.0 else 0.46 in
        let art_brightness = brightness *. (if sector_is_depleted sector then 0.42 else 1.0) in
        let phase = coord_phase coord in
        let has_ship_here =
          match ship_at_coord game_state coord with Some _ -> true | None -> false
        in
        (match sector.sector_type with
         | StarSystem ->
           draw_star_system_art context sx sy hex_radius art_brightness elapsed_seconds coord
         | AsteroidBelt ->
           draw_asteroid_belt_art context sx sy hex_radius art_brightness elapsed_seconds coord
         | CoreRing ->
           draw_core_ring_art context sx sy hex_radius art_brightness elapsed_seconds phase
             ~has_ship:has_ship_here
         | Throne ->
           draw_throne_singularity context sx sy hex_radius art_brightness elapsed_seconds
             ~guardian_alive:throne_guardian_alive
         | Nebula | Void -> ());

        if sector.has_anomaly && vis = Visible then
          draw_anomaly_beacon context sx sy hex_radius elapsed_seconds phase
      end)
    visible_sectors;

  (* 5. Pass 1d: Continuous Volumetric Fog Shroud over Unexplored Deep Space (zero tiled block walls) *)
  List.iter
    (fun (sx, sy, coord, sector) ->
      let vis = if game_state.reveal_all_fog then Visible else sector.player_visibility in
      if vis = Unexplored then begin
        let shroud_r = hex_radius *. 1.46 in
        let shroud =
          context##createRadialGradient
            (to_js_number sx) (to_js_number sy) (to_js_number (shroud_r *. 0.22))
            (to_js_number sx) (to_js_number sy) (to_js_number shroud_r)
        in
        shroud##addColorStop (to_js_number 0.0) (rgba_css 2 4 10 0.78);
        shroud##addColorStop (to_js_number 0.62) (rgba_css 3 6 14 0.46);
        shroud##addColorStop (to_js_number 1.0) (rgba_css 3 6 14 0.0);
        context##.fillStyle := Js.Unsafe.coerce shroud;
        context##beginPath;
        context##arc (to_js_number sx) (to_js_number sy) (to_js_number shroud_r)
          (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
        context##fill;

        (* Whisper-faint sensor boundary ticks only along the explored frontier *)
        let is_frontier =
          List.exists
            (fun nc ->
              match get_sector game_state nc with
              | Some ns -> ns.player_visibility <> Unexplored
              | None -> false)
            (neighbors coord)
        in
        if is_frontier then begin
          trace_sharp_hex context sx sy hex_radius;
          context##.strokeStyle := rgba_css 94 148 206 0.09;
          context##.lineWidth := to_js_number 1.0;
          context##stroke
        end
      end)
    visible_sectors;

  (* 6. Pass 2: Subtle Shared-Plane Tactical Overlays (Reachable, Hovered, Selected — zero tile lifting!) *)
  let player = player_ship game_state in
  List.iter
    (fun (sx, sy, coord, _sector) ->
      if CoordSet.mem coord game_state.reachable_hexes then begin
        let has_enemy =
          match ship_at_coord game_state coord with
          | Some other when other.id <> 0 -> true
          | _ -> false
        in
        let pulse = 0.76 +. (0.24 *. sin (elapsed_seconds *. 3.2)) in
        trace_sharp_hex context sx sy (hex_radius *. 0.985);
        if has_enemy then begin
          context##.fillStyle := rgba_css 236 74 96 (0.065 *. pulse);
          context##fill;
          draw_hex_corner_chevrons context sx sy (hex_radius *. 0.98)
            (rgba_css 255 108 128 (0.76 *. pulse)) 2.0 0.16
        end
        else begin
          context##.fillStyle := rgba_css 86 206 242 (0.032 *. pulse);
          context##fill;
          draw_hex_corner_chevrons context sx sy (hex_radius *. 0.98)
            (rgba_css 112 224 252 (0.52 *. pulse)) 1.6 0.14
        end
      end;

      (match hovered_hex with
       | Some hc when hc = coord ->
         trace_sharp_hex context sx sy (hex_radius *. 0.99);
         context##.fillStyle := rgba_css 176 220 255 0.035;
         context##fill;
         context##.strokeStyle := rgba_css 196 232 255 0.34;
         context##.lineWidth := to_js_number 1.1;
         context##stroke
       | _ -> ());

      (match game_state.selected_hex with
       | Some sc when sc = coord ->
         draw_hex_corner_chevrons context sx sy (hex_radius *. 0.985)
           (rgba_css 136 234 255 0.72) 1.9 0.16
       | _ -> ()))
    visible_sectors;

  (* 7. Pass 3: 3/4 Isometric Flagships cruising across open space (sorted back-to-front) *)
  let visible_ships =
    game_state.ships
    |> List.filter_map (fun (ship : flagship) ->
           if ship.alive && not (is_flight_destination ship.coord) then
             match get_sector game_state ship.coord with
             | Some sector ->
               let effective_visibility =
                 if game_state.reveal_all_fog then Visible else sector.player_visibility
               in
               if effective_visibility = Visible || ship.id = 0 then
                 let wx, wy = hex_to_world ship.coord camera.hex_size in
                 let sx, sy = world_to_screen camera wx wy viewport_width viewport_height in
                 Some (sx, sy, ship)
               else None
             | None -> None
           else None)
    |> List.sort (fun (_, ya, _) (_, yb, _) -> Float.compare ya yb)
  in
  List.iter
    (fun (sx, sy, (ship : flagship)) ->
      draw_flagship_vessel
        context sx sy hex_radius
        ~ship_id:ship.id
        ~ship_rgb:ship.color_rgb
        ~unlocked_skills:ship.unlocked_skills
        ~hull:ship.hull
        ~max_hull:ship.max_hull
        ~fuel:ship.fuel
        ~max_fuel:ship.max_fuel
        ~actions_left:ship.actions_left
        ~max_actions:ship.max_actions
        ~facing_left:ship.facing_left
        ~facing_angle:ship.facing_angle
        ~facing_heading:ship.facing_heading
        ~bank_radians:0.0
        ~is_player_ship:(ship.id = 0)
        ~warp_active:ship.warp_surge_active
        ~nova_active:ship.nova_salvo_active
        ~elapsed_seconds
        ~phase:(coord_phase ship.coord)
        ~is_in_flight:false)
    visible_ships;

  (* 7b. Active Energy Siphon Beams (Harvest / Refuel / Overclock) *)
  List.iter
    (fun (anim : siphon_animation) ->
      let age = elapsed_seconds -. anim.start_time in
      let t = clamp_float (age /. anim.duration) 0.0 1.0 in
      let alpha = sin (t *. pi) in
      let coord = anim.siphon.siphon_coord in
      let wx, wy = hex_to_world coord camera.hex_size in
      let sx, sy = world_to_screen camera wx wy viewport_width viewport_height in
      let ship_y = sy -. clamp_float (hex_radius *. 0.13) 18.0 42.0 in
      let r, g, b = anim.siphon.siphon_rgb in
      context##save;
      context##.globalCompositeOperation := Js.string "lighter";
      let beam_grad =
        context##createLinearGradient
          (to_js_number sx) (to_js_number sy)
          (to_js_number sx) (to_js_number ship_y)
      in
      beam_grad##addColorStop (to_js_number 0.0) (rgba_css r g b (0.65 *. alpha));
      beam_grad##addColorStop (to_js_number 0.5) (rgba_css 240 252 255 (0.48 *. alpha));
      beam_grad##addColorStop (to_js_number 1.0) (rgba_css r g b (0.15 *. alpha));
      context##.fillStyle := Js.Unsafe.coerce beam_grad;
      context##beginPath;
      context##moveTo (to_js_number (sx -. 22.0)) (to_js_number sy);
      context##lineTo (to_js_number (sx +. 22.0)) (to_js_number sy);
      context##lineTo (to_js_number (sx +. 7.0)) (to_js_number ship_y);
      context##lineTo (to_js_number (sx -. 7.0)) (to_js_number ship_y);
      context##closePath;
      context##fill;

      for i = 0 to 7 do
        let mt = mod_float ((t *. 2.4) +. (float_of_int i *. 0.125)) 1.0 in
        let mx = sx +. (sin ((mt *. 8.0) +. float_of_int i) *. 12.0 *. (1.0 -. mt)) in
        let my = sy -. ((sy -. ship_y) *. mt) in
        context##.fillStyle := rgba_css r g b (0.95 *. alpha *. (1.0 -. (mt *. 0.4)));
        context##beginPath;
        context##arc (to_js_number mx) (to_js_number my) (to_js_number 2.4)
          (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
        context##fill
      done;
      context##restore)
    animations.active_siphons;

  (* 7c. Pre-attack chamfered damage preview pills *)
  List.iter
    (fun (sx, sy, (ship : flagship)) ->
      if ship.id <> 0 && CoordSet.mem ship.coord game_state.reachable_hexes then begin
        let est_self, est_enemy, will_kill = estimate_combat_damage player ship in
        let label =
          if will_kill then Printf.sprintf "KILL · -%d HP" est_self
          else Printf.sprintf "-%d vs -%d HP" est_self est_enemy
        in
        let pill_w = 104.0 in
        let pill_h = 20.0 in
        let sprite_w = clamp_float (hex_radius *. (if ship.id = -1 then 0.80 else 0.54)) 52.0 235.0 in
        let hover_y = sy -. clamp_float (hex_radius *. (if ship.id = -1 then 0.08 else 0.13)) 12.0 42.0 in
        let raw_y = hover_y -. (sprite_w *. (if ship.id = -1 then 0.46 else 0.38)) -. 44.0 in
        let pill_x = clamp_float (sx -. (pill_w *. 0.5)) 10.0 (viewport_width -. pill_w -. 10.0) in
        let pill_y = clamp_float raw_y 60.0 (viewport_height -. 90.0) in
        draw_chamfered_rect context pill_x pill_y pill_w pill_h 5.0;
        context##.fillStyle := rgba_css 8 12 22 0.94;
        context##fill;
        context##.strokeStyle :=
          if will_kill then rgba_css 88 218 162 0.92 else rgba_css 236 102 122 0.92;
        context##.lineWidth := to_js_number 1.2;
        context##stroke;
        context##.fillStyle :=
          if will_kill then rgba_css 164 246 206 0.98 else rgba_css 255 174 184 0.98;
        context##.font := Js.string "bold 9.5px 'JetBrains Mono', monospace";
        context##.textAlign := Js.string "center";
        context##.textBaseline := Js.string "middle";
        context##fillText (Js.string label)
          (to_js_number (pill_x +. (pill_w *. 0.5))) (to_js_number (pill_y +. (pill_h *. 0.5)))
      end)
    visible_ships;

  (* 8. Smooth Flat Inertial Cruising Flight (zero parabolic hop, elongated fading ion wake!) *)
  List.iter
    (fun (flight : fleet_flight_animation) ->
      let raw_t = (elapsed_seconds -. flight.start_time) /. flight.duration in
      let clamped_t = clamp_float raw_t 0.0 1.0 in
      (* Smooth ease-in-out inertial burn across contiguous space *)
      let eased_t =
        if clamped_t < 0.5 then 2.0 *. clamped_t *. clamped_t
        else 1.0 -. (((-2.0 *. clamped_t) +. 2.0) ** 2.0 /. 2.0)
      in
      let owx, owy = hex_to_world flight.origin_coord camera.hex_size in
      let twx, twy = hex_to_world flight.target_coord camera.hex_size in
      let osx, osy = world_to_screen camera owx owy viewport_width viewport_height in
      let tsx, tsy = world_to_screen camera twx twy viewport_width viewport_height in
      let cx = osx +. ((tsx -. osx) *. eased_t) in
      let cy = osy +. ((tsy -. osy) *. eased_t) in
      let dx = tsx -. osx in
      let dy = tsy -. osy in
      let bank = clamp_float (dy /. max 50.0 (abs_float dx) *. 0.06) (-0.07) 0.07 in
      let ship_alt = clamp_float (hex_radius *. 0.13) 18.0 42.0 in

      (* Elongated fading cyan plasma wake ribbon behind the cruising flagship *)
      let tail_t = max 0.0 (eased_t -. 0.42) in
      let tx = osx +. ((tsx -. osx) *. tail_t) in
      let ty = osy +. ((tsy -. osy) *. tail_t) -. ship_alt in
      let hx = cx in
      let hy = cy -. ship_alt in
      let r, g, b = flight.ship_rgb in
      context##save;
      context##.globalCompositeOperation := Js.string "lighter";
      let wgrad =
        context##createLinearGradient
          (to_js_number tx) (to_js_number ty)
          (to_js_number hx) (to_js_number hy)
      in
      wgrad##addColorStop (to_js_number 0.0) (rgba_css r g b 0.0);
      wgrad##addColorStop (to_js_number 0.65) (rgba_css r g b 0.42);
      wgrad##addColorStop (to_js_number 1.0) (rgba_css 235 250 255 0.72);
      context##.strokeStyle := Js.Unsafe.coerce wgrad;
      context##.lineWidth := to_js_number 6.0;
      context##.lineCap := Js.string "round";
      context##beginPath;
      context##moveTo (to_js_number tx) (to_js_number ty);
      context##lineTo (to_js_number hx) (to_js_number hy);
      context##stroke;
      context##restore;

      draw_flagship_vessel
        context cx cy hex_radius
        ~ship_id:flight.ship_id
        ~ship_rgb:flight.ship_rgb
        ~unlocked_skills:flight.unlocked_skills
        ~hull:100 ~max_hull:100 ~fuel:100 ~max_fuel:100
        ~actions_left:0 ~max_actions:0
        ~facing_left:flight.facing_left
        ~facing_angle:flight.facing_angle
        ~facing_heading:flight.facing_heading
        ~bank_radians:bank
        ~is_player_ship:false
        ~warp_active:false ~nova_active:false
        ~elapsed_seconds ~phase:0.0 ~is_in_flight:true)
    animations.active_flights;

  (* 9. Additive Plasma Salvo Combat VFX, Shield Ripples, Debris & Chamfered Callouts *)
  List.iter
    (fun (anim : battle_animation) ->
      let age = elapsed_seconds -. anim.start_time in
      let b = anim.battle in
      let awx, awy = hex_to_world b.attacker_coord camera.hex_size in
      let dwx, dwy = hex_to_world b.defender_coord camera.hex_size in
      let asx, absy = world_to_screen camera awx awy viewport_width viewport_height in
      let dsx, dbsy = world_to_screen camera dwx dwy viewport_width viewport_height in
      let ship_alt = clamp_float (hex_radius *. 0.13) 18.0 42.0 in
      let asy = absy -. ship_alt in
      let dsy = dbsy -. ship_alt in
      let ar, ag, ab = b.attacker_rgb in
      let dr, dg, db = b.defender_rgb in

      if age >= 0.0 && age <= 0.95 then begin
        context##save;
        context##.globalCompositeOperation := Js.string "lighter";
        let draw_bolt fx fy tx ty (r, g, b) t_start perp =
          let lt = (age -. t_start) /. 0.34 in
          if lt >= 0.0 && lt <= 1.0 then begin
            let dx = tx -. fx in
            let dy = ty -. fy in
            let len = max 1.0 (hypot dx dy) in
            let px = -.dy /. len *. perp in
            let py = dx /. len *. perp in
            let ht = min 1.0 lt in
            let tt = max 0.0 (lt -. 0.34) in
            let hx = fx +. (dx *. ht) +. px in
            let hy = fy +. (dy *. ht) +. py in
            let tail_x = fx +. (dx *. tt) +. px in
            let tail_y = fy +. (dy *. tt) +. py in
            context##.strokeStyle := rgba_css r g b 0.45;
            context##.lineWidth := to_js_number 7.0;
            context##.lineCap := Js.string "round";
            context##beginPath;
            context##moveTo (to_js_number tail_x) (to_js_number tail_y);
            context##lineTo (to_js_number hx) (to_js_number hy);
            context##stroke;
            context##.strokeStyle := rgba_css 245 252 255 0.96;
            context##.lineWidth := to_js_number 2.2;
            context##beginPath;
            context##moveTo (to_js_number tail_x) (to_js_number tail_y);
            context##lineTo (to_js_number hx) (to_js_number hy);
            context##stroke;
            if lt > 0.78 then begin
              let rt = (lt -. 0.78) /. 0.22 in
              context##.strokeStyle := rgba_css r g b ((1.0 -. rt) *. 0.85);
              context##.lineWidth := to_js_number 1.8;
              context##beginPath;
              context##arc (to_js_number (tx +. px)) (to_js_number (ty +. py))
                (to_js_number (6.0 +. (20.0 *. rt)))
                (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
              context##stroke
            end
          end
        in
        draw_bolt asx asy dsx dsy (ar, ag, ab) 0.00 (-9.0);
        draw_bolt asx asy dsx dsy (ar, ag, ab) 0.13 8.0;
        draw_bolt asx asy dsx dsy (ar, ag, ab) 0.26 (-4.0);
        draw_bolt asx asy dsx dsy (ar, ag, ab) 0.40 6.0;
        draw_bolt dsx dsy asx asy (dr, dg, db) 0.10 7.0;
        draw_bolt dsx dsy asx asy (dr, dg, db) 0.25 (-7.0);
        draw_bolt dsx dsy asx asy (dr, dg, db) 0.42 2.0;
        context##restore
      end;

      if age >= 0.40 && age <= 1.45 then begin
        let exp_t = (age -. 0.40) /. 1.05 in
        let alpha = 1.0 -. exp_t in
        let bx, by, lr, lg, lb =
          if b.attacker_won then (dsx, dsy, dr, dg, db)
          else (asx +. ((dsx -. asx) *. 0.65), asy +. ((dsy -. asy) *. 0.65), ar, ag, ab)
        in
        context##save;
        context##.globalCompositeOperation := Js.string "lighter";
        let core_r = clamp_float (hex_radius *. (0.10 +. (0.28 *. exp_t))) 16.0 95.0 in
        let fg =
          context##createRadialGradient
            (to_js_number bx) (to_js_number by) (to_js_number 1.0)
            (to_js_number bx) (to_js_number by) (to_js_number core_r)
        in
        fg##addColorStop (to_js_number 0.0) (rgba_css 255 244 206 (0.94 *. alpha));
        fg##addColorStop (to_js_number 0.40) (rgba_css 248 134 68 (0.64 *. alpha));
        fg##addColorStop (to_js_number 1.0) (rgba_css 196 52 38 0.0);
        context##.fillStyle := Js.Unsafe.coerce fg;
        context##beginPath;
        context##arc (to_js_number bx) (to_js_number by) (to_js_number core_r)
          (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
        context##fill;

        context##save;
        context##translate (to_js_number bx) (to_js_number by);
        context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);
        context##.strokeStyle := rgba_css 255 162 94 (alpha *. 0.92);
        context##.lineWidth := to_js_number (3.2 *. alpha);
        context##beginPath;
        context##arc (to_js_number 0.0) (to_js_number 0.0)
          (to_js_number (clamp_float (hex_radius *. (0.12 +. (0.42 *. exp_t))) 18.0 135.0))
          (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
        context##stroke;
        context##restore;

        for i = 0 to 13 do
          let ang = (float_of_int i *. 0.448) +. 0.25 in
          let dist = clamp_float (hex_radius *. (0.08 +. (0.34 *. exp_t))) 12.0 110.0 in
          let sx = bx +. (dist *. cos ang) in
          let sy = by +. (dist *. sin ang *. 0.68) in
          context##.fillStyle :=
            if i mod 2 = 0 then rgba_css lr lg lb (alpha *. 0.96)
            else rgba_css 255 208 122 (alpha *. 0.92);
          context##beginPath;
          context##arc (to_js_number sx) (to_js_number sy) (to_js_number (2.8 *. alpha))
            (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
          context##fill
        done;
        context##restore
      end;

      if age >= 0.28 then begin
        let fade_in = min 1.0 ((age -. 0.28) /. 0.20) in
        let fade_out = min 1.0 ((anim.duration -. age) /. 0.55) in
        let alpha = max 0.0 (min fade_in fade_out) in
        let rise = 28.0 *. ((age -. 0.28) /. anim.duration) in
        let wr, wg, wb, headline, subline =
          if b.attacker_won then
            ( ar, ag, ab
            , Printf.sprintf "%s DESTROYED %s!" b.attacker_name b.defender_name
            , Printf.sprintf "Hull impact: -%d vs -%d" b.attacker_damage_taken b.defender_damage_taken )
          else
            ( dr, dg, db
            , Printf.sprintf "%s CLASHED WITH %s" b.attacker_name b.defender_name
            , Printf.sprintf "Hull impact: -%d vs -%d" b.attacker_damage_taken b.defender_damage_taken )
        in
        let bw = 248.0 in
        let bh = 42.0 in
        let bx = clamp_float (dsx -. (bw *. 0.5)) 12.0 (viewport_width -. bw -. 12.0) in
        let by = clamp_float (dsy -. 62.0 -. rise -. (bh *. 0.5)) 60.0 (viewport_height -. 96.0) in
        draw_chamfered_rect context bx by bw bh 7.0;
        context##.fillStyle := rgba_css 7 11 21 (0.95 *. alpha);
        context##fill;
        context##.strokeStyle := rgba_css wr wg wb (0.92 *. alpha);
        context##.lineWidth := to_js_number 1.4;
        context##stroke;
        context##.textAlign := Js.string "center";
        context##.textBaseline := Js.string "middle";
        context##.fillStyle := rgba_css 244 250 255 alpha;
        context##.font := Js.string "bold 11px 'Chakra Petch', sans-serif";
        context##fillText (Js.string headline) (to_js_number (bx +. (bw *. 0.5))) (to_js_number (by +. 14.5));
        context##.fillStyle := rgba_css 196 220 242 alpha;
        context##.font := Js.string "10px 'JetBrains Mono', monospace";
        context##fillText (Js.string subline) (to_js_number (bx +. (bw *. 0.5))) (to_js_number (by +. 29.5))
      end)
    animations.active_battles;

  (* 9b. Chamfered Floating Pickup / Refuel / Anomaly Callouts *)
  let seen_counts : (coord * int) list ref = ref [] in
  List.iter
    (fun (anim : callout_animation) ->
      let tc = anim.callout.callout_coord in
      let stack_i = match List.assoc_opt tc !seen_counts with Some n -> n | None -> 0 in
      seen_counts := (tc, stack_i + 1) :: List.remove_assoc tc !seen_counts;
      let age = elapsed_seconds -. anim.start_time in
      let alpha = max 0.0 (min (min 1.0 (age /. 0.14)) (min 1.0 ((anim.duration -. age) /. 0.45))) in
      let wx, wy = hex_to_world tc camera.hex_size in
      let sx, sy = world_to_screen camera wx wy viewport_width viewport_height in
      let rise = 34.0 *. (age /. anim.duration) in
      let r, g, b = anim.callout.callout_rgb in
      let bw = max 98.0 (float_of_int (String.length anim.callout.callout_text) *. 8.0 +. 24.0) in
      let bh = 24.0 in
      let bx = clamp_float (sx -. (bw *. 0.5)) 12.0 (viewport_width -. bw -. 12.0) in
      let by = clamp_float (sy -. 86.0 -. rise -. (float_of_int stack_i *. 28.0) -. (bh *. 0.5)) 60.0 (viewport_height -. 96.0) in
      draw_chamfered_rect context bx by bw bh 5.0;
      context##.fillStyle := rgba_css 7 11 21 (0.94 *. alpha);
      context##fill;
      context##.strokeStyle := rgba_css r g b (0.90 *. alpha);
      context##.lineWidth := to_js_number 1.2;
      context##stroke;
      context##.fillStyle := rgba_css 242 250 255 alpha;
      context##.font := Js.string "bold 10.5px 'JetBrains Mono', monospace";
      context##.textAlign := Js.string "center";
      context##.textBaseline := Js.string "middle";
      context##fillText (Js.string anim.callout.callout_text)
        (to_js_number (bx +. (bw *. 0.5))) (to_js_number (by +. (bh *. 0.5))))
    animations.active_callouts;

  (* 10. Homeworld-Style Flat Shared-Plane Navigational Course Vector + Destination Waypoint Reticle *)
  (match hovered_hex with
   | Some target_coord when CoordSet.mem target_coord game_state.reachable_hexes ->
     let owx, owy = hex_to_world player.coord camera.hex_size in
     let twx, twy = hex_to_world target_coord camera.hex_size in
     let osx, osy = world_to_screen camera owx owy viewport_width viewport_height in
     let tsx, tsy = world_to_screen camera twx twy viewport_width viewport_height in
     let is_attack =
       match ship_at_coord game_state target_coord with
       | Some other when other.id <> 0 -> true
       | _ -> false
     in
     let ar, ag, ab = if is_attack then (255, 92, 114) else (106, 234, 255) in
     let dx = tsx -. osx in
     let dy = tsy -. osy in
     let dist = max 1.0 (hypot dx dy) in
     let ux = dx /. dist in
     let uy = dy /. dist in
     let start_pad = min (dist *. 0.28) 44.0 in
     let end_pad = min (dist *. 0.16) 24.0 in
     let x0 = osx +. (ux *. start_pad) in
     let y0 = osy +. (uy *. start_pad) in
     let x1 = tsx -. (ux *. end_pad) in
     let y1 = tsy -. (uy *. end_pad) in

     context##save;
     context##.globalCompositeOperation := Js.string "lighter";

     (* Straight glowing course line flat on the contiguous isometric plane *)
     context##.strokeStyle := rgba_css ar ag ab 0.28;
     context##.lineWidth := to_js_number 5.0;
     context##.lineCap := Js.string "round";
     context##beginPath;
     context##moveTo (to_js_number x0) (to_js_number y0);
     context##lineTo (to_js_number x1) (to_js_number y1);
     context##stroke;

     context##.strokeStyle := rgba_css ar ag ab 0.85;
     context##.lineWidth := to_js_number 1.6;
     context##beginPath;
     context##moveTo (to_js_number x0) (to_js_number y0);
     context##lineTo (to_js_number x1) (to_js_number y1);
     context##stroke;

     (* Gliding directional chevrons flowing straight along the flight vector *)
     let angle = atan2 dy dx in
     for i = 0 to 3 do
       let u = mod_float ((elapsed_seconds *. 0.72) +. (float_of_int i *. 0.25)) 1.0 in
       let cx = x0 +. ((x1 -. x0) *. u) in
       let cy = y0 +. ((y1 -. y0) *. u) in
       let alpha = sin (u *. pi) in
       context##save;
       context##translate (to_js_number cx) (to_js_number cy);
       context##rotate (to_js_number angle);
       context##.strokeStyle := rgba_css 240 252 255 (0.90 *. alpha);
       context##.lineWidth := to_js_number 1.7;
       context##beginPath;
       context##moveTo (to_js_number (-5.0)) (to_js_number (-4.5));
       context##lineTo (to_js_number 3.5) (to_js_number 0.0);
       context##lineTo (to_js_number (-5.0)) (to_js_number 4.5);
       context##stroke;
       context##restore
     done;

     (* Isometric destination waypoint reticle on the target space plane *)
     context##save;
     context##translate (to_js_number tsx) (to_js_number tsy);
     context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);
     let wr = clamp_float (hex_radius *. 0.14) 16.0 34.0 in
     context##.strokeStyle := rgba_css ar ag ab 0.82;
     context##.lineWidth := to_js_number 1.6;
     context##beginPath;
     context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number wr)
       (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
     context##stroke;
     context##.fillStyle := rgba_css ar ag ab 0.75;
     context##beginPath;
     context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number 3.2)
       (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
     context##fill;
     context##restore;
     context##restore;

     (* Inline course cost pill along the flight path *)
     let badge_txt =
       if is_attack then "ENGAGE · 1 AP"
       else Printf.sprintf "COURSE · -%d FUEL" (ship_jump_fuel_cost player)
     in
     let bw = if is_attack then 94.0 else 108.0 in
     let bh = 18.0 in
     let mid_x = (osx +. tsx) *. 0.5 in
     let mid_y = ((osy +. tsy) *. 0.5) -. 22.0 in
     let bx = clamp_float (mid_x -. (bw *. 0.5)) 10.0 (viewport_width -. bw -. 10.0) in
     let by = clamp_float (mid_y -. (bh *. 0.5)) 58.0 (viewport_height -. 90.0) in
     draw_chamfered_rect context bx by bw bh 4.0;
     context##.fillStyle := rgba_css 7 11 21 0.92;
     context##fill;
     context##.strokeStyle := rgba_css ar ag ab 0.80;
     context##.lineWidth := to_js_number 1.1;
     context##stroke;
     context##.fillStyle := rgba_css 238 248 255 0.96;
     context##.font := Js.string "bold 9px 'JetBrains Mono', monospace";
     context##.textAlign := Js.string "center";
     context##.textBaseline := Js.string "middle";
     context##fillText (Js.string badge_txt)
       (to_js_number (bx +. (bw *. 0.5))) (to_js_number (by +. (bh *. 0.5)))
   | _ -> ());

  (* 11. Galactic Core Compass when Throne (0,0) is off-screen *)
  draw_core_compass context game_state camera viewport_width viewport_height elapsed_seconds;

  context##restore
