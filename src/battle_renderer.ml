open Js_of_ocaml
open Battle
open Hex

let to_js_number = Js.number_of_float

let clamp_float v lo hi = max lo (min hi v)

type floater =
  { side : side
  ; text : string
  ; color : int * int * int
  ; start : float
  ; duration : float
  ; dx : float
  ; dy : float
  ; size : float
  }

type beam =
  { from_side : side
  ; to_side : side
  ; color : int * int * int
  ; start : float
  ; duration : float
  ; width : float
  }

type pulse =
  { side : side
  ; start : float
  ; duration : float
  ; color : int * int * int
  ; radius : float
  ; ring : bool
  }

type fx_state =
  { mutable floaters : floater list
  ; mutable beams : beam list
  ; mutable pulses : pulse list
  ; mutable shake_until : float
  ; mutable last_heal : (side * float) list
  }

let create_fx () =
  { floaters = []
  ; beams = []
  ; pulses = []
  ; shake_until = 0.0
  ; last_heal = []
  }

let other_side = function Player -> Enemy | Enemy -> Player

let side_color st = function
  | Player -> (126, 234, 255)
  | Enemy -> st.enemy.color

let add_floater fx ~side ~text ~color ~now ?(dx = 0.0) ?(dy = 0.0) ?(size = 1.0) ?(duration = 0.95) () =
  fx.floaters <-
    { side; text; color; start = now; duration; dx; dy; size } :: fx.floaters

let add_beam fx ~from_side ~color ~now ?(duration = 0.18) ?(width = 3.0) () =
  fx.beams <-
    { from_side; to_side = other_side from_side; color; start = now; duration; width }
    :: fx.beams

let add_pulse fx ~side ~color ~now ?(duration = 0.45) ?(radius = 54.0) ?(ring = true) () =
  fx.pulses <- { side; start = now; duration; color; radius; ring } :: fx.pulses

let rand_between seed lo hi =
  let h = abs ((seed * 26544357 + 1013904223) land 0x7fffffff) in
  lo +. (float_of_int (h mod 10000) /. 10000.0 *. (hi -. lo))

let process_events fx st events =
  let now = st.elapsed in
  List.iter
    (fun ev ->
      match ev with
      | TurretShot (_, ratio) ->
        if ratio > 0.0 then
          add_floater fx ~side:Player
            ~text:(Printf.sprintf "CHARGE %d%%" (int_of_float (ratio *. 100.0 +. 0.5)))
            ~color:(150, 232, 255) ~now ~dy:(-56.0) ~size:1.0 ~duration:0.65 ()
      | ChargeFizzled side ->
        add_floater fx ~side ~text:"ENERGY EMPTY" ~color:(255, 132, 146) ~now
          ~dy:(-48.0) ~size:0.95 ~duration:0.85 ()
      | EnergyRestored (_, amount) ->
        add_floater fx ~side:Player ~text:(Printf.sprintf "+%d ENERGY" amount)
          ~color:(126, 222, 255) ~now ~dy:(-26.0) ~size:1.05 ()
      | PerfectEvade (_, refunded) ->
        add_floater fx ~side:Player ~text:"PERFECT EVADE!" ~color:(255, 228, 120) ~now
          ~dy:(-62.0) ~size:1.35 ~duration:1.1 ();
        add_floater fx ~side:Player
          ~text:(Printf.sprintf "+%d ENERGY · NEXT CRIT" refunded)
          ~color:(150, 232, 255) ~now ~dy:(-36.0) ~size:0.82 ~duration:1.0 ();
        add_pulse fx ~side:Player ~color:(255, 228, 120) ~now ~duration:0.45 ~radius:72.0 ()
      | AbilityUsed (side, name) ->
        let color = side_color st side in
        add_pulse fx ~side ~color ~now ~duration:0.38 ~radius:46.0 ();
        add_floater fx ~side ~text:name ~color ~now ~dy:(-38.0) ~size:0.85 ~duration:0.7 ()
      | CastStarted (side, name, _duration) ->
        let color = side_color st side in
        add_pulse fx ~side ~color ~now ~duration:0.35 ~radius:40.0 ()
      | CastInterrupted name ->
        add_floater fx ~side:Enemy ~text:"INTERRUPTED!" ~color:(255, 214, 96) ~now
          ~dy:(-58.0) ~size:1.15 ~duration:1.0 ();
        add_pulse fx ~side:Enemy ~color:(255, 214, 96) ~now ~duration:0.45 ~radius:70.0 ()
      | DamageDealt (target, amount, crit) ->
        let src = other_side target in
        add_beam fx ~from_side:src ~color:(side_color st src) ~now
          ~duration:(if crit then 0.22 else 0.17)
          ~width:(if crit then 5.0 else 2.6) ();
        let color =
          if target = Enemy then (if crit then (255, 222, 130) else (240, 244, 255))
          else (255, 132, 146)
        in
        let txt = if crit then Printf.sprintf "-%d!" amount else Printf.sprintf "-%d" amount in
        add_floater fx ~side:target ~text:txt ~color ~now
          ~dx:(-22.0 +. (rand_between amount 0.0 44.0))
          ~dy:(-24.0 -. rand_between (amount + 17) 0.0 24.0)
          ~size:(if crit then 1.45 else 1.0) ();
        add_pulse fx ~side:target ~color:(if target = Player then (255, 110, 128) else (255, 208, 120))
          ~now ~duration:0.26 ~radius:(if crit then 64.0 else 42.0) ()
      | ShieldBlocked (target, absorbed) ->
        let src = other_side target in
        add_beam fx ~from_side:src ~color:(side_color st src) ~now ~width:2.2 ();
        add_floater fx ~side:target ~text:(Printf.sprintf "BLOCK %d" absorbed)
          ~color:(112, 206, 255) ~now ~dy:(-20.0) ~size:0.9 ();
        add_pulse fx ~side:target ~color:(112, 206, 255) ~now ~duration:0.35 ~radius:58.0 ()
      | HealDone (target, amount) ->
        let last = List.assoc_opt target fx.last_heal |> Option.value ~default:(-10.0) in
        if now -. last >= 0.22 then begin
          fx.last_heal <- (target, now) :: List.remove_assoc target fx.last_heal;
          add_floater fx ~side:target ~text:(Printf.sprintf "+%d" amount)
            ~color:(104, 232, 166) ~now ~dy:(-32.0) ~size:0.95 ()
        end;
        add_pulse fx ~side:target ~color:(104, 232, 166) ~now ~duration:0.38 ~radius:52.0 ()
      | ShieldGained (target, amount) ->
        add_floater fx ~side:target ~text:(Printf.sprintf "+%d SHIELD" amount)
          ~color:(112, 206, 255) ~now ~dy:(-46.0) ~size:0.9 ();
        add_pulse fx ~side:target ~color:(112, 206, 255) ~now ~duration:0.45 ~radius:64.0 ()
      | EvadeTriggered side ->
        add_floater fx ~side ~text:"EVADE" ~color:(150, 252, 235) ~now ~dy:(-44.0) ~size:1.15 ();
        add_pulse fx ~side ~color:(150, 252, 235) ~now ~duration:0.32 ~radius:62.0 ()
      | ImmuneTriggered side ->
        add_floater fx ~side ~text:"PHASE SHIFT" ~color:(150, 232, 255) ~now ~dy:(-44.0) ~size:1.05 ();
        add_pulse fx ~side ~color:(150, 232, 255) ~now ~duration:0.38 ~radius:66.0 ()
      | PhaseChanged phase ->
        add_floater fx ~side:Enemy ~text:(Printf.sprintf "PHASE %d" phase)
          ~color:(255, 150, 96) ~now ~dy:(-70.0) ~size:1.5 ~duration:1.5 ();
        add_pulse fx ~side:Enemy ~color:(255, 120, 80) ~now ~duration:0.7 ~radius:120.0 ();
        fx.shake_until <- max fx.shake_until (now +. 0.45)
      | ShipDestroyed side ->
        let color = if side = Enemy then (255, 190, 96) else (255, 104, 124) in
        add_pulse fx ~side ~color ~now ~duration:0.9 ~radius:150.0 ();
        add_pulse fx ~side ~color:(255, 250, 230) ~now ~duration:0.55 ~radius:90.0 ();
        fx.shake_until <- max fx.shake_until (now +. 0.55)
      | BattleEnded _ -> ())
    events

let prune_fx fx now =
  fx.floaters <-
    List.filter (fun (f : floater) -> now -. f.start < f.duration) fx.floaters;
  fx.beams <-
    List.filter (fun (b : beam) -> now -. b.start < b.duration) fx.beams;
  fx.pulses <-
    List.filter (fun (p : pulse) -> now -. p.start < p.duration) fx.pulses

let rounded_rect context x y w h r =
  let r = clamp_float r 0.0 (min w h *. 0.5) in
  context##beginPath;
  context##moveTo (to_js_number (x +. r)) (to_js_number y);
  context##lineTo (to_js_number (x +. w -. r)) (to_js_number y);
  context##arcTo (to_js_number (x +. w)) (to_js_number y) (to_js_number (x +. w)) (to_js_number (y +. r))
    (to_js_number r);
  context##lineTo (to_js_number (x +. w)) (to_js_number (y +. h -. r));
  context##arcTo (to_js_number (x +. w)) (to_js_number (y +. h)) (to_js_number (x +. w -. r)) (to_js_number (y +. h))
    (to_js_number r);
  context##lineTo (to_js_number (x +. r)) (to_js_number (y +. h));
  context##arcTo (to_js_number x) (to_js_number (y +. h)) (to_js_number x) (to_js_number (y +. h -. r)) (to_js_number r);
  context##lineTo (to_js_number x) (to_js_number (y +. r));
  context##arcTo (to_js_number x) (to_js_number y) (to_js_number (x +. r)) (to_js_number y) (to_js_number r);
  context##closePath

let fill_rounded context x y w h r fill =
  rounded_rect context x y w h r;
  context##.fillStyle := Js.string fill;
  context##fill

let stroke_rounded context x y w h r stroke width =
  rounded_rect context x y w h r;
  context##.strokeStyle := Js.string stroke;
  context##.lineWidth := to_js_number width;
  context##stroke

let slot_rects w h count =
  let count = max 1 count in
  let margin = 16.0 in
  let gap = 8.0 in
  let bottom = 14.0 in
  let available = max 100.0 (w -. (margin *. 2.0) -. (gap *. float_of_int (count - 1))) in
  let slot_w = clamp_float (min 88.0 (available /. float_of_int count)) 34.0 88.0 in
  let slot_h = clamp_float (slot_w *. 0.86) 46.0 70.0 in
  let total_w = (slot_w *. float_of_int count) +. (gap *. float_of_int (count - 1)) in
  let x0 = (w -. total_w) *. 0.5 in
  let y0 = h -. bottom -. slot_h in
  List.init count (fun i ->
      let x = x0 +. (float_of_int i *. (slot_w +. gap)) in
      (x, y0, slot_w, slot_h))

let hit_test_slot ~viewport_width ~viewport_height ~count x y =
  let rects = slot_rects viewport_width viewport_height count in
  let rec loop idx = function
    | [] -> None
    | (rx, ry, rw, rh) :: rest ->
      if x >= rx && x <= rx +. rw && y >= ry && y <= ry +. rh then Some idx
      else loop (idx + 1) rest
  in
  loop 0 rects

let attack_button_rects w h count =
  let rects = slot_rects w h count in
  let slot_y =
    match rects with (_, y, _, _) :: _ -> y | [] -> h -. 80.0
  in
  let total_w = clamp_float (w *. 0.64) 240.0 420.0 in
  let gap = 8.0 in
  let bw = (total_w -. gap) *. 0.5 in
  let x0 = (w -. total_w) *. 0.5 in
  let y = slot_y -. 52.0 in
  ((x0, y, bw, 42.0), (x0 +. bw +. gap, y, bw, 42.0))

let hit_test_attack_button ~viewport_width ~viewport_height ~count x y =
  let light_rect, charge_rect = attack_button_rects viewport_width viewport_height count in
  let in_rect (rx, ry, rw, rh) = x >= rx && x <= rx +. rw && y >= ry && y <= ry +. rh in
  if in_rect light_rect then Some `Light
  else if in_rect charge_rect then Some `Charge
  else None

let ship_center w h = function
  | Player -> (w *. 0.25, h *. 0.43)
  | Enemy -> (w *. 0.75, h *. 0.43)

let draw_starfield context w h elapsed =
  let gr =
    context##createRadialGradient
      (to_js_number (w *. 0.5)) (to_js_number (h *. 0.42)) (to_js_number 20.0)
      (to_js_number (w *. 0.5)) (to_js_number (h *. 0.5)) (to_js_number (max w h *. 0.78))
  in
  gr##addColorStop (to_js_number 0.0) (Js.string "#111b30");
  gr##addColorStop (to_js_number 0.55) (Js.string "#080d19");
  gr##addColorStop (to_js_number 1.0) (Js.string "#020409");
  context##.fillStyle := Js.Unsafe.coerce gr;
  context##fillRect (to_js_number 0.0) (to_js_number 0.0) (to_js_number w) (to_js_number h);
  (* soft battle nebula washes *)
  let draw_wash nx ny nr (r, g, b) alpha =
    let cx = w *. nx in
    let cy = h *. ny in
    let rad = max w h *. nr in
    let wg =
      context##createRadialGradient
        (to_js_number cx) (to_js_number cy) (to_js_number 1.0)
        (to_js_number cx) (to_js_number cy) (to_js_number rad)
    in
    wg##addColorStop (to_js_number 0.0) (Renderer.rgba_css r g b alpha);
    wg##addColorStop (to_js_number 1.0) (Renderer.rgba_css r g b 0.0);
    context##.fillStyle := Js.Unsafe.coerce wg;
    context##fillRect (to_js_number 0.0) (to_js_number 0.0) (to_js_number w) (to_js_number h)
  in
  draw_wash 0.22 0.34 0.42 (38, 80, 140) 0.18;
  draw_wash 0.78 0.56 0.42 (104, 46, 112) 0.14;
  for i = 0 to 119 do
    let hval = abs (((i + 9) * 26544357) land 0x3fffffff) in
    let sx = float_of_int (hval mod 10000) /. 10000.0 *. w in
    let sy = float_of_int ((hval / 10000) mod 10000) /. 10000.0 *. h in
    let twinkle = 0.55 +. (0.45 *. sin ((elapsed *. (0.6 +. float_of_int (i mod 5) *. 0.21)) +. float_of_int i)) in
    let alpha = (0.15 +. (0.36 *. float_of_int (hval mod 100) /. 100.0)) *. twinkle in
    let rad = if i mod 17 = 0 then 1.6 else if i mod 5 = 0 then 1.0 else 0.6 in
    context##.fillStyle :=
      (if i mod 9 = 0 then Renderer.rgba_css 255 220 176 alpha
       else if i mod 5 = 0 then Renderer.rgba_css 166 212 255 alpha
       else Renderer.rgba_css 226 238 255 alpha);
    context##beginPath;
    context##arc (to_js_number sx) (to_js_number sy) (to_js_number rad) (to_js_number 0.0)
      (to_js_number (2.0 *. pi)) Js._false;
    context##fill
  done;
  (* arena ellipse guides *)
  List.iter
    (fun side ->
      let cx, cy = ship_center w h side in
      let rx = clamp_float (min w h *. 0.20) 80.0 190.0 in
      let ry = rx *. isometric_y_scale in
      context##save;
      context##translate (to_js_number cx) (to_js_number cy);
      context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number rx)
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##.strokeStyle :=
        (if side = Player then Renderer.rgba_css 104 202 236 0.22 else Renderer.rgba_css 220 134 110 0.20);
      context##.lineWidth := to_js_number 1.3;
      context##stroke;
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number (rx *. 0.78))
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##.strokeStyle :=
        (if side = Player then Renderer.rgba_css 104 202 236 0.08 else Renderer.rgba_css 220 134 110 0.08);
      context##stroke;
      context##restore;
      ignore ry)
    [ Player; Enemy ]

let draw_ship context st fx w h elapsed =
  let draw_one (c : combatant) =
    let cx, cy = ship_center w h c.side in
    let hex_r = clamp_float (min w h *. 0.30) 140.0 280.0 in
    let bob = 3.0 *. sin ((st.elapsed *. 1.6) +. (if c.side = Player then 0.0 else 1.7)) in
    let cy_adj = cy +. bob in
    (* aura pulses behind ship *)
    List.iter
      (fun (p : pulse) ->
        if p.side = c.side && p.start <= st.elapsed && st.elapsed -. p.start < p.duration then begin
          let t = clamp_float ((st.elapsed -. p.start) /. p.duration) 0.0 1.0 in
          let radius = p.radius *. (0.55 +. (0.75 *. t)) in
          let alpha = (1.0 -. t) *. 0.7 in
          context##save;
          context##translate (to_js_number cx) (to_js_number cy_adj);
          context##scale (to_js_number 1.0) (to_js_number isometric_y_scale);
          context##beginPath;
          context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number radius)
            (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
          context##.strokeStyle := Renderer.rgba_css (let r,g,b = p.color in r) (let r,g,b = p.color in g) (let r,g,b = p.color in b) alpha;
          context##.lineWidth := to_js_number (if p.ring then 2.4 else 4.0);
          context##stroke;
          context##restore
        end)
      fx.pulses;
    (* shield bubble *)
    if c.shield > 0 && st.elapsed < c.shield_until then begin
      let pulse = 0.78 +. (0.22 *. sin (st.elapsed *. 5.0)) in
      context##save;
      context##translate (to_js_number cx) (to_js_number (cy_adj -. (hex_r *. 0.13)));
      let grad =
        context##createRadialGradient
          (to_js_number 0.0) (to_js_number 0.0) (to_js_number (hex_r *. 0.22))
          (to_js_number 0.0) (to_js_number 0.0) (to_js_number (hex_r *. 0.72))
      in
      grad##addColorStop (to_js_number 0.0) (Renderer.rgba_css 110 206 255 0.0);
      grad##addColorStop (to_js_number 0.72) (Renderer.rgba_css 110 206 255 (0.12 *. pulse));
      grad##addColorStop (to_js_number 1.0) (Renderer.rgba_css 176 228 255 (0.34 *. pulse));
      context##.fillStyle := Js.Unsafe.coerce grad;
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number (hex_r *. 0.70))
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##fill;
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number (hex_r *. 0.70))
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##.strokeStyle := Renderer.rgba_css 126 218 255 (0.65 *. pulse);
      context##.lineWidth := to_js_number 2.0;
      context##stroke;
      context##restore
    end;
    (* immune / warp aura *)
    if st.elapsed < c.immune_until then begin
      let pulse = 0.7 +. (0.3 *. sin (st.elapsed *. 12.0)) in
      context##save;
      context##translate (to_js_number cx) (to_js_number (cy_adj -. (hex_r *. 0.13)));
      context##beginPath;
      context##arc (to_js_number 0.0) (to_js_number 0.0) (to_js_number (hex_r *. 0.58))
        (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
      context##.strokeStyle := Renderer.rgba_css 120 238 255 (0.7 *. pulse);
      context##.lineWidth := to_js_number 3.0;
      context##stroke;
      context##restore
    end;
    (* charging cast glow on enemy *)
    (match c.side, c.cast with
     | Enemy, Some cast ->
       let t = clamp_float ((st.elapsed -. cast.cast_started) /. max 0.01 (cast.cast_finishes -. cast.cast_started)) 0.0 1.0 in
       let radius = hex_r *. (0.28 +. (0.34 *. t)) in
       let g =
         context##createRadialGradient
           (to_js_number cx) (to_js_number (cy_adj -. (hex_r *. 0.13))) (to_js_number 2.0)
           (to_js_number cx) (to_js_number (cy_adj -. (hex_r *. 0.13))) (to_js_number radius)
       in
       g##addColorStop (to_js_number 0.0) (Renderer.rgba_css 255 184 96 (0.34 *. t));
       g##addColorStop (to_js_number 1.0) (Renderer.rgba_css 255 120 70 0.0);
       context##.fillStyle := Js.Unsafe.coerce g;
       context##beginPath;
       context##arc (to_js_number cx) (to_js_number (cy_adj -. (hex_r *. 0.13))) (to_js_number radius)
         (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
       context##fill
     | _ -> ());
    (* afterimages during evade *)
    if st.elapsed < c.evade_until then begin
      for j = 1 to 3 do
        let offset = float_of_int j *. (if c.side = Player then -18.0 else 18.0) in
        context##save;
        context##.globalAlpha := (Js.number_of_float (0.18 /. float_of_int j));
        Renderer.draw_flagship_vessel context (cx +. offset) cy_adj hex_r
          ~ship_id:(if c.side = Player then 0 else c.ship_id)
          ~ship_rgb:c.color
          ~unlocked_skills:c.unlocked_skills
          ~hull:c.hull
          ~max_hull:(max 1 (int_of_float (Float.round (float_of_int c.max_hull /. hull_scale))))
          ~fuel:50 ~max_fuel:100 ~actions_left:1 ~max_actions:1
          ~facing_left:(c.side = Enemy)
          ~facing_angle:0.0
          ~facing_heading:(if c.side = Enemy then 2.62 else 0.52)
          ~bank_radians:0.0
          ~is_player_ship:(c.side = Player)
          ~warp_active:false ~nova_active:false
          ~elapsed_seconds:elapsed
          ~phase:(if c.side = Player then 0.0 else 1.4)
          ~is_in_flight:true;
        context##restore
      done
    end;
    (* actual ship sprite *)
    let hull_units = max 1 (int_of_float (Float.round (float_of_int c.hull /. hull_scale))) in
    let max_units = max 1 (int_of_float (Float.round (float_of_int c.max_hull /. hull_scale))) in
    Renderer.draw_flagship_vessel context cx cy_adj hex_r
      ~ship_id:(if c.side = Player then 0 else c.ship_id)
      ~ship_rgb:c.color
      ~unlocked_skills:c.unlocked_skills
      ~hull:hull_units
      ~max_hull:max_units
      ~fuel:70 ~max_fuel:100 ~actions_left:1 ~max_actions:1
      ~facing_left:(c.side = Enemy)
      ~facing_angle:0.0
      ~facing_heading:(if c.side = Enemy then 2.62 else 0.52)
      ~bank_radians:0.0
      ~is_player_ship:(c.side = Player)
      ~warp_active:(st.elapsed < c.immune_until)
      ~nova_active:false
      ~elapsed_seconds:elapsed
      ~phase:(if c.side = Player then 0.0 else 1.4)
      ~is_in_flight:true
  in
  draw_one st.enemy;
  draw_one st.player

let draw_beams_and_floaters context st fx w h =
  List.iter
    (fun (b : beam) ->
      let age = st.elapsed -. b.start in
      if age >= 0.0 && age < b.duration then begin
        let t = age /. b.duration in
        let sx, sy = ship_center w h b.from_side in
        let tx, ty = ship_center w h b.to_side in
        let r, g, bl = b.color in
        context##save;
        context##.globalCompositeOperation := Js.string "lighter";
        context##.lineCap := Js.string "round";
        let pulse = sin (t *. pi) in
        let grad =
          context##createLinearGradient (to_js_number sx) (to_js_number sy) (to_js_number tx) (to_js_number ty)
        in
        grad##addColorStop (to_js_number 0.0) (Renderer.rgba_css r g bl (0.0));
        grad##addColorStop (to_js_number 0.35) (Renderer.rgba_css r g bl (0.55 *. pulse));
        grad##addColorStop (to_js_number 1.0) (Renderer.rgba_css 245 252 255 (0.9 *. pulse));
        context##.strokeStyle := Js.Unsafe.coerce grad;
        context##.lineWidth := to_js_number (b.width *. (0.7 +. (0.3 *. pulse)));
        context##beginPath;
        context##moveTo (to_js_number sx) (to_js_number sy);
        context##lineTo (to_js_number tx) (to_js_number ty);
        context##stroke;
        (* impact flare *)
        let rr = if b.width > 4.0 then 18.0 else 9.0 in
        context##.fillStyle := Renderer.rgba_css 255 246 220 (0.6 *. pulse);
        context##beginPath;
        context##arc (to_js_number tx) (to_js_number ty) (to_js_number rr)
          (to_js_number 0.0) (to_js_number (2.0 *. pi)) Js._false;
        context##fill;
        context##restore
      end)
    fx.beams;
  List.iter
    (fun (f : floater) ->
      let age = st.elapsed -. f.start in
      if age >= 0.0 && age < f.duration then begin
        let t = age /. f.duration in
        let cx, cy = ship_center w h f.side in
        let x = cx +. f.dx in
        let y = cy +. f.dy -. (40.0 *. t) in
        let alpha = clamp_float (1.0 -. (t *. t)) 0.0 1.0 in
        let r, g, b = f.color in
        let font_size = (17.0 *. f.size) in
        context##save;
        context##.font := Js.string (Printf.sprintf "700 %.0fpx 'Chakra Petch', sans-serif" font_size);
        context##.textAlign := Js.string "center";
        context##.textBaseline := Js.string "middle";
        context##.strokeStyle := Js.string "rgba(2,5,12,0.85)";
        context##.lineWidth := to_js_number 4.0;
        context##strokeText (Js.string f.text) (to_js_number x) (to_js_number y);
        context##.fillStyle := Renderer.rgba_css r g b alpha;
        context##fillText (Js.string f.text) (to_js_number x) (to_js_number y);
        context##restore
      end)
    fx.floaters

let draw_bar context ~x ~y ~w ~h ~ratio ~fill ~back ~border =
  fill_rounded context x y w h (h *. 0.5) back;
  if ratio > 0.001 then begin
    let rw = max h (w *. clamp_float ratio 0.0 1.0) in
    fill_rounded context x y rw h (h *. 0.5) fill
  end;
  stroke_rounded context x y w h (h *. 0.5) border 1.2

let draw_bar_text context ~x ~y ~w ~text =
  context##.textAlign := Js.string "right";
  context##.textBaseline := Js.string "alphabetic";
  context##.font := Js.string "700 8px 'JetBrains Mono', monospace";
  context##.fillStyle := Js.string "rgba(4,9,18,0.85)";
  context##fillText (Js.string text) (to_js_number (x +. w -. 7.0)) (to_js_number (y +. 11.0));
  context##.fillStyle := Js.string "#eef7ff";
  context##fillText (Js.string text) (to_js_number (x +. w -. 8.0)) (to_js_number (y +. 10.5))

let draw_energy_bar context ~x ~y ~w ~c =
  let ratio = clamp_float (c.energy /. max 1.0 c.max_energy) 0.0 1.0 in
  draw_bar context ~x ~y ~w ~h:10.0 ~ratio
    ~fill:"rgba(238,194,88,0.86)" ~back:"rgba(26,20,8,0.82)" ~border:"rgba(240,206,118,0.34)";
  draw_bar_text context ~x ~y ~w
    ~text:(Printf.sprintf "EN %d/%d" (int_of_float (Float.floor c.energy)) (int_of_float (Float.round c.max_energy)))

let draw_hud_static context st fx w h =
  let now = st.elapsed in
  let enemy = st.enemy in
  let player = st.player in
  let top_w = clamp_float (w *. 0.52) 260.0 520.0 in
  let top_x = (w -. top_w) *. 0.5 in
  context##.textAlign := Js.string "left";
  context##.textBaseline := Js.string "alphabetic";
  context##.font := Js.string "700 18px 'Chakra Petch', sans-serif";
  context##.fillStyle := Js.string "#f2f7ff";
  context##fillText (Js.string enemy.name) (to_js_number top_x) (to_js_number 28.0);
  context##.font := Js.string "600 10px 'JetBrains Mono', monospace";
  context##.fillStyle := Js.string "#8ba3bf";
  context##.textAlign := Js.string "right";
  context##fillText (Js.string (Printf.sprintf "PHASE %d" enemy.phase)) (to_js_number (top_x +. top_w)) (to_js_number 26.0);
  context##.textAlign := Js.string "left";
  let hull_ratio = float_of_int enemy.hull /. float_of_int (max 1 enemy.max_hull) in
  draw_bar context ~x:top_x ~y:36.0 ~w:top_w ~h:14.0 ~ratio:hull_ratio
    ~fill:"#d86b7c" ~back:"rgba(30,12,18,0.82)" ~border:"rgba(255,150,166,0.35)";
  if enemy.shield > 0 && now < enemy.shield_until then begin
    let shield_ratio =
      clamp_float (float_of_int enemy.shield /. float_of_int (max 1 enemy.max_hull)) 0.0 1.0
    in
    draw_bar context ~x:top_x ~y:52.0 ~w:top_w ~h:6.0 ~ratio:shield_ratio
      ~fill:"rgba(112,206,255,0.78)" ~back:"rgba(8,18,32,0.7)" ~border:"rgba(112,206,255,0.25)"
  end;
  draw_energy_bar context ~x:top_x ~y:60.0 ~w:top_w ~c:enemy;
  (* Enemy cast bar or upcoming intent *)
  (match cast_progress st with
   | Some (name, progress, remaining) ->
     let cy = 84.0 in
     let cw = top_w *. 0.74 in
     let cx = (w -. cw) *. 0.5 in
     context##.textAlign := Js.string "center";
     context##.font := Js.string "700 12px 'Chakra Petch', sans-serif";
     context##.fillStyle := Js.string "#ffcc8a";
     context##fillText (Js.string (Printf.sprintf "CASTING: %s  %.1fs" name remaining))
       (to_js_number (w *. 0.5)) (to_js_number cy);
     draw_bar context ~x:cx ~y:(cy +. 5.0) ~w:cw ~h:12.0 ~ratio:progress
       ~fill:"rgba(255,174,86,0.92)" ~back:"rgba(32,16,8,0.82)" ~border:"rgba(255,188,112,0.42)"
   | None ->
     let upcoming = enemy_upcoming st in
     let preview =
       upcoming
       |> List.filteri (fun i _ -> i < 2)
       |> List.map (fun (name, cd, ready) ->
              if ready then Printf.sprintf "%s READY" name
              else Printf.sprintf "%s %.1fs" name cd)
       |> String.concat "   ·   "
     in
     context##.textAlign := Js.string "center";
     context##.font := Js.string "600 11px 'JetBrains Mono', monospace";
     context##.fillStyle := Js.string "#96aecb";
     let prefix = if enemy.energy < 10.0 then "RECOVERING · " else "NEXT: " in
     if preview <> "" then
       context##fillText (Js.string (prefix ^ preview)) (to_js_number (w *. 0.5))
         (to_js_number 84.0));
  (* Player bottom panel *)
  let count = List.length st.player_abilities in
  let slot_y =
    match slot_rects w h count with (_, y, _, _) :: _ -> y | [] -> h -. 80.0
  in
  let player_w = clamp_float (w *. 0.34) 190.0 320.0 in
  let px = 18.0 in
  let base_y = slot_y -. 100.0 in
  context##.textAlign := Js.string "left";
  context##.font := Js.string "700 14px 'Chakra Petch', sans-serif";
  context##.fillStyle := Js.string "#eef6ff";
  context##fillText (Js.string player.name) (to_js_number px) (to_js_number (base_y -. 38.0));
  let p_ratio = float_of_int player.hull /. float_of_int (max 1 player.max_hull) in
  draw_bar context ~x:px ~y:(base_y -. 28.0) ~w:player_w ~h:14.0 ~ratio:p_ratio
    ~fill:"rgba(98,206,152,0.90)" ~back:"rgba(10,24,18,0.82)" ~border:"rgba(112,224,176,0.34)";
  if player.shield > 0 && now < player.shield_until then begin
    let s_ratio =
      clamp_float (float_of_int player.shield /. float_of_int (max 1 player.max_hull)) 0.0 1.0
    in
    draw_bar context ~x:px ~y:(base_y -. 10.0) ~w:player_w ~h:7.0 ~ratio:s_ratio
      ~fill:"rgba(112,206,255,0.78)" ~back:"rgba(8,18,32,0.7)" ~border:"rgba(112,206,255,0.25)"
  end;
  draw_energy_bar context ~x:px ~y:(base_y +. 1.0) ~w:player_w ~c:player;
  let buffs =
    (if now < player.haste_until then [ Printf.sprintf "OVERCLOCK %.1fs" (player.haste_until -. now) ] else [])
    @ (if now < player.slipstream_until then [ Printf.sprintf "SLIPSTREAM %.1fs" (player.slipstream_until -. now) ] else [])
    @ (if now < player.immune_until then [ Printf.sprintf "PHASE %.1fs" (player.immune_until -. now) ] else [])
    @ (if now < player.evade_until then [ "EVADE" ] else [])
    @ (if player.overcharge_shots > 0 then [ Printf.sprintf "OVERCHARGE ×%d" player.overcharge_shots ] else [])
  in
  if buffs <> [] then begin
    context##.font := Js.string "600 10px 'JetBrains Mono', monospace";
    context##.fillStyle := Js.string "#a9e7ff";
    context##fillText (Js.string (String.concat " · " buffs)) (to_js_number px)
      (to_js_number (base_y -. 52.0))
  end;
  if st.elapsed > 120.0 && st.outcome = Ongoing then begin
    context##.textAlign := Js.string "center";
    context##.font := Js.string "700 12px 'JetBrains Mono', monospace";
    context##.fillStyle := Js.string "#ff9f6e";
    context##fillText (Js.string "SUDDEN DEATH — DAMAGE ESCALATING") (to_js_number (w *. 0.5))
      (to_js_number 118.0)
  end

let draw_attack_buttons context st w h =
  let count = List.length st.player_abilities in
  let light_rect, charge_rect = attack_button_rects w h count in
  let p = st.player in
  let now = st.elapsed in
  let light_cost = light_energy_cost st now in
  let light_ready =
    st.outcome = Ongoing && (not p.charging) && p.light_timer <= 0.0
    && p.energy +. 0.001 >= light_cost
  in
  let charge_ready =
    st.outcome = Ongoing && (p.charging || p.energy > 0.5)
  in
  let draw_btn (x, y, bw, bh) ~ready ~active ~label ~key ~sub ~fill_ratio =
    fill_rounded context x y bw bh 10.0
      (if active then "rgba(42,72,98,0.92)" else if ready then "rgba(16,30,48,0.90)" else "rgba(8,13,22,0.80)");
    if fill_ratio > 0.001 then begin
      let fw = bw *. clamp_float fill_ratio 0.0 1.0 in
      fill_rounded context x y fw bh 10.0 "rgba(255,186,88,0.34)"
    end;
    stroke_rounded context x y bw bh 10.0
      (if active then "rgba(255,206,112,0.95)"
       else if ready then "rgba(116,201,232,0.72)"
       else "rgba(120,142,172,0.28)") 1.4;
    context##.textAlign := Js.string "left";
    context##.textBaseline := Js.string "alphabetic";
    context##.font := Js.string "700 10px 'JetBrains Mono', monospace";
    context##.fillStyle := (if ready || active then Js.string "#9edcff" else Js.string "#5f7288");
    context##fillText (Js.string key) (to_js_number (x +. 8.0)) (to_js_number (y +. 14.0));
    context##.textAlign := Js.string "center";
    context##.font := Js.string "700 13px 'Chakra Petch', sans-serif";
    context##.fillStyle := (if ready || active then Js.string "#eef7ff" else Js.string "#768ca6");
    context##fillText (Js.string label) (to_js_number (x +. bw *. 0.5)) (to_js_number (y +. bh -. 9.0));
    context##.textAlign := Js.string "right";
    context##.font := Js.string "600 9px 'JetBrains Mono', monospace";
    context##.fillStyle := Js.string "#96aecb";
    context##fillText (Js.string sub) (to_js_number (x +. bw -. 8.0)) (to_js_number (y +. 14.0))
  in
  let light_sub = Printf.sprintf "-%.0f EN" light_cost in
  draw_btn light_rect ~ready:light_ready ~active:false ~label:"LIGHT" ~key:"F"
    ~sub:light_sub ~fill_ratio:0.0;
  let charge_ratio = if p.charging then p.charge_time /. full_charge_time else 0.0 in
  let charge_label =
    if p.charging then Printf.sprintf "CHARGE %d%%" (int_of_float (charge_ratio *. 100.0))
    else "CHARGE"
  in
  let drain_rate = charge_drain_for st now in
  draw_btn charge_rect ~ready:charge_ready ~active:p.charging ~label:charge_label ~key:"G"
    ~sub:(Printf.sprintf "-%.0f EN/s" drain_rate) ~fill_ratio:charge_ratio

let draw_ability_bar context st w h =
  let abilities = st.player_abilities in
  let rects = slot_rects w h (List.length abilities) in
  let now = st.elapsed in
  List.iter2
    (fun (ab : player_ability) (x, y, sw, sh) ->
      let ready = player_ability_ready st ab in
      let cost = ability_energy_cost st ab in
      let border =
        if ready then
          (if ab.kind = Interrupt && st.enemy.cast <> None then "rgba(255,196,96,0.85)" else "rgba(116,201,232,0.72)")
        else "rgba(120,142,172,0.28)"
      in
      fill_rounded context x y sw sh 9.0
        (if ready then "rgba(16,30,48,0.88)" else "rgba(8,13,22,0.82)");
      stroke_rounded context x y sw sh 9.0 border 1.3;
      if ab.remaining > 0.0 && ab.cooldown > 0.0 then begin
        let ratio = clamp_float (ab.remaining /. ab.cooldown) 0.0 1.0 in
        let overlay_h = sh *. ratio in
        rounded_rect context x (y +. sh -. overlay_h) sw overlay_h 9.0;
        context##.fillStyle := Js.string "rgba(2,6,12,0.66)";
        context##fill;
        context##.textAlign := Js.string "center";
        context##.textBaseline := Js.string "middle";
        context##.font := Js.string "700 17px 'JetBrains Mono', monospace";
        context##.fillStyle := Js.string "#dce8f8";
        context##fillText (Js.string (Printf.sprintf "%.1f" ab.remaining))
          (to_js_number (x +. sw *. 0.5)) (to_js_number (y +. sh *. 0.54))
      end;
      context##.textAlign := Js.string "left";
      context##.textBaseline := Js.string "alphabetic";
      context##.font := Js.string "700 10px 'JetBrains Mono', monospace";
      context##.fillStyle := (if ready then Js.string "#9edcff" else Js.string "#5f7288");
      context##fillText (Js.string ab.key_hint) (to_js_number (x +. 6.0)) (to_js_number (y +. 13.0));
      context##.textAlign := Js.string "right";
      context##.font := Js.string "600 9px 'JetBrains Mono', monospace";
      context##.fillStyle :=
        (if st.player.energy +. 0.001 >= cost then Js.string "#e8c66e" else Js.string "#b05a68");
      context##fillText (Js.string (Printf.sprintf "%.0f" cost))
        (to_js_number (x +. sw -. 5.0)) (to_js_number (y +. 13.0));
      context##.textAlign := Js.string "center";
      context##.font :=
        Js.string (Printf.sprintf "700 %.0fpx 'Chakra Petch', sans-serif" (clamp_float (sw *. 0.15) 8.0 12.0));
      context##.fillStyle := (if ready then Js.string "#eef7ff" else Js.string "#768ca6");
      let label =
        if String.length ab.short_name > 12 && sw < 70.0 then String.sub ab.short_name 0 10
        else ab.short_name
      in
      context##fillText (Js.string label) (to_js_number (x +. sw *. 0.5))
        (to_js_number (y +. sh -. 8.0));
      ignore now)
    abilities rects;
  if st.gcd_remaining > 0.0 && st.outcome = Ongoing then begin
    let total_w = w -. 32.0 in
    let y = h -. 4.0 in
    context##.fillStyle := Js.string "rgba(120,160,200,0.18)";
    context##fillRect (to_js_number 16.0) (to_js_number y) (to_js_number total_w) (to_js_number 3.0);
    context##.fillStyle := Js.string "rgba(160,222,255,0.82)";
    context##fillRect (to_js_number 16.0) (to_js_number y)
      (to_js_number (total_w *. clamp_float (st.gcd_remaining /. 0.75) 0.0 1.0))
      (to_js_number 3.0)
  end

let draw_outcome context st w h =
  if st.outcome <> Ongoing then begin
    let t = clamp_float ((st.elapsed -. st.outcome_time) /. 1.8) 0.0 1.0 in
    context##save;
    context##.fillStyle := Js.string (Printf.sprintf "rgba(3,6,14,%.3f)" (0.58 *. min 1.0 (t *. 2.5)));
    context##fillRect (to_js_number 0.0) (to_js_number 0.0) (to_js_number w) (to_js_number h);
    let won = st.outcome = PlayerWon in
    let title = if won then "VICTORY" else "FLAGSHIP DESTROYED" in
    let color = if won then "255,216,120" else "255,120,138" in
    context##.textAlign := Js.string "center";
    context##.textBaseline := Js.string "middle";
    context##.font := Js.string "800 46px 'Chakra Petch', sans-serif";
    context##.strokeStyle := Js.string "rgba(2,5,12,0.9)";
    context##.lineWidth := to_js_number 7.0;
    context##strokeText (Js.string title) (to_js_number (w *. 0.5)) (to_js_number (h *. 0.44));
    context##.fillStyle := Js.string (Printf.sprintf "rgba(%s,%.3f)" color (min 1.0 (0.3 +. t)));
    context##fillText (Js.string title) (to_js_number (w *. 0.5)) (to_js_number (h *. 0.44));
    context##restore
  end

let render
    (context : Dom_html.canvasRenderingContext2D Js.t)
    (st : Battle.t)
    (fx : fx_state)
    ~viewport_width
    ~viewport_height
    ~elapsed_seconds
  =
  let w = viewport_width in
  let h = viewport_height in
  context##save;
  let shake_x, shake_y =
    if st.elapsed < fx.shake_until then
      let decay = (fx.shake_until -. st.elapsed) /. 0.55 in
      let mag = 6.0 *. clamp_float decay 0.0 1.0 in
      (sin (st.elapsed *. 92.0) *. mag, cos (st.elapsed *. 77.0) *. mag)
    else (0.0, 0.0)
  in
  context##translate (to_js_number shake_x) (to_js_number shake_y);
  draw_starfield context w h elapsed_seconds;
  draw_ship context st fx w h elapsed_seconds;
  draw_beams_and_floaters context st fx w h;
  draw_hud_static context st fx w h;
  draw_attack_buttons context st w h;
  draw_ability_bar context st w h;
  draw_outcome context st w h;
  context##restore
