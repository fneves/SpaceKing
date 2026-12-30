open Js_of_ocaml
open Hex
open Game_state
open Renderer

let document = Dom_html.document
let window = Dom_html.window

let require_element element_id =
  match document##getElementById (Js.string element_id) |> Js.Opt.to_option with
  | Some element -> element
  | None -> failwith ("Missing DOM element: " ^ element_id)

let escape_html text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string buffer "&amp;"
      | '<' -> Buffer.add_string buffer "&lt;"
      | '>' -> Buffer.add_string buffer "&gt;"
      | '"' -> Buffer.add_string buffer "&quot;"
      | character -> Buffer.add_char buffer character)
    text;
  Buffer.contents buffer

let clamp_float value minimum maximum = max minimum (min maximum value)

let current_time_seed () =
  let timestamp_ms = Js.float_of_number ((new%js Js.date_now)##getTime) in
  int_of_float (mod_float timestamp_ms 1073741823.0)

let skill_action_code = function
  | IonEfficiency -> "ion"
  | WarpSurge -> "warp"
  | DeepScanner -> "scanner"
  | PlasmaSiphon -> "siphon"
  | OverclockHarvester -> "overclock"
  | NaniteRepair -> "nanite"
  | ReinforcedPlating -> "plating"
  | NovaSalvo -> "nova"
  | CoreRailgun -> "railgun"
  | Slipstream -> "slipstream"
  | ReactorTuning -> "reactor"
  | CapacitorSurge -> "capacitor"
  | AuxiliaryCore -> "auxcore"
  | OverchargeBarrage -> "barrage"
  | OverchargedCapacitors -> "overcap"

let skill_of_code = function
  | "ion" -> Some IonEfficiency
  | "warp" -> Some WarpSurge
  | "scanner" -> Some DeepScanner
  | "siphon" -> Some PlasmaSiphon
  | "overclock" -> Some OverclockHarvester
  | "nanite" -> Some NaniteRepair
  | "plating" -> Some ReinforcedPlating
  | "nova" -> Some NovaSalvo
  | "railgun" -> Some CoreRailgun
  | "slipstream" -> Some Slipstream
  | "reactor" -> Some ReactorTuning
  | "capacitor" -> Some CapacitorSurge
  | "auxcore" -> Some AuxiliaryCore
  | "barrage" -> Some OverchargeBarrage
  | "overcap" -> Some OverchargedCapacitors
  | _ -> None

let svg_icon ?(small = false) path_markup =
  let size_class = if small then "svg-ic-sm" else "svg-ic" in
  Printf.sprintf
    {|<svg class="%s" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>|}
    size_class path_markup

let svg_bolt = svg_icon {|<polygon points="13 2 3 14 12 14 11 22 21 10 12 10 13 2"/>|}
let svg_bolt_sm = svg_icon ~small:true {|<polygon points="13 2 3 14 12 14 11 22 21 10 12 10 13 2"/>|}
let svg_log = svg_icon {|<line x1="4" y1="6" x2="20" y2="6"/><line x1="4" y1="12" x2="20" y2="12"/><line x1="4" y1="18" x2="14" y2="18"/>|}
let svg_help = svg_icon {|<circle cx="12" cy="12" r="9"/><path d="M9.5 9.5a2.5 2.5 0 0 1 4.9.7c0 1.8-2.4 2.1-2.4 3.8"/><line x1="12" y1="17" x2="12.01" y2="17"/>|}
let svg_more = svg_icon {|<circle cx="5" cy="12" r="1.4" fill="currentColor" stroke="none"/><circle cx="12" cy="12" r="1.4" fill="currentColor" stroke="none"/><circle cx="19" cy="12" r="1.4" fill="currentColor" stroke="none"/>|}
let svg_target = svg_icon {|<circle cx="12" cy="12" r="7"/><line x1="12" y1="2" x2="12" y2="6"/><line x1="12" y1="18" x2="12" y2="22"/><line x1="2" y1="12" x2="6" y2="12"/><line x1="18" y1="12" x2="22" y2="12"/><circle cx="12" cy="12" r="1.6" fill="currentColor" stroke="none"/>|}
let svg_close = svg_icon ~small:true {|<line x1="18" y1="6" x2="6" y2="18"/><line x1="6" y1="6" x2="18" y2="18"/>|}
let svg_crown_sm = svg_icon ~small:true {|<path d="M3 18L5 8l4.5 4L12 5l2.5 7L19 8l2 10z"/>|}
let svg_plus = svg_icon {|<line x1="12" y1="5" x2="12" y2="19"/><line x1="5" y1="12" x2="19" y2="12"/>|}
let svg_minus = svg_icon {|<line x1="5" y1="12" x2="19" y2="12"/>|}
let svg_check_sm = svg_icon ~small:true {|<polyline points="20 6 9 17 4 12"/>|}
let svg_reset_sm = svg_icon ~small:true {|<path d="M3 12a9 9 0 1 0 3-6.7L3 8"/><polyline points="3 3 3 8 8 8"/>|}
let svg_home_sm = svg_icon ~small:true {|<path d="M3 10.5L12 3l9 7.5"/><path d="M5 9.5V20h14V9.5"/>|}
let svg_panel_sm = svg_icon ~small:true {|<rect x="3" y="4" width="18" height="16" rx="2"/><line x1="14" y1="4" x2="14" y2="20"/>|}
let svg_keyboard_sm = svg_icon ~small:true {|<rect x="2" y="6" width="20" height="12" rx="2"/><path d="M6 10h.01M10 10h.01M14 10h.01M18 10h.01M6 14h.01M18 14h.01M9 14h6"/>|}
let svg_sound_on = svg_icon {|<polygon points="11 5 6 9 2 9 2 15 6 15 11 19 11 5"/><path d="M15.5 8.5a5 5 0 0 1 0 7"/><path d="M18.5 5.5a9 9 0 0 1 0 13"/>|}
let svg_sound_off = svg_icon {|<polygon points="11 5 6 9 2 9 2 15 6 15 11 19 11 5"/><line x1="22" y1="9" x2="16" y2="15"/><line x1="16" y1="9" x2="22" y2="15"/>|}

let start_application () =
  let canvas =
    match Dom_html.CoerceTo.canvas (require_element "canvas") |> Js.Opt.to_option with
    | Some canvas_element -> canvas_element
    | None -> failwith "Element #canvas is not a canvas"
  in
  let context = canvas##getContext Dom_html._2d_ in
  let hud_root_element = require_element "hud-root" in

  let selected_difficulty = ref Difficulty.Captain in
  let game_state_ref =
    ref
      (Game_state.create ~radius:6 ~seed:(current_time_seed ())
         ~difficulty:!selected_difficulty ())
  in
  let camera = create_camera () in
  let animations = create_animation_state () in
  let latest_time_seconds = ref 0.0 in
  let show_tactical_log = ref false in
  let show_guide = ref false in
  let show_skills_modal = ref false in
  let show_hotkeys = ref false in
  let show_options_menu = ref false in
  let respec_armed = ref false in
  let active_tree_tab = ref Propulsion in
  let in_start_menu = ref true in
  let dismissed_end_overlay = ref false in
  let game_over_announced = ref false in
  let battle_ref : Battle.t option ref = ref None in
  let battle_fx = ref (Battle_renderer.create_fx ()) in
  let battle_from_ai_turn = ref false in
  let battle_outcome_handled = ref false in
  let battle_last_time = ref 0.0 in
  let charge_mouse_holding = ref false in
  let charge_touch_holding = ref false in
  let end_turn_had_coronation = ref false in
  let selected_map_radius = ref 6 in
  let last_selected_coord : coord option ref = ref None in
  let hovered_hex : coord option ref = ref None in
  let viewport_width = ref 390.0 in
  let viewport_height = ref 844.0 in

  let center_camera_on ?(instant = false) coord =
    let world_x, world_y = hex_to_world coord camera.hex_size in
    if instant then set_camera_immediate camera world_x world_y camera.zoom
    else begin
      camera.target_x <- world_x;
      camera.target_y <- world_y
    end
  in

  let resize_canvas () =
    let device_pixel_ratio =
      let raw_ratio = Js.Unsafe.get window (Js.string "devicePixelRatio") in
      if Js.Optdef.test raw_ratio then max 1.0 (Js.float_of_number raw_ratio)
      else 1.0
    in
    let bounds = canvas##getBoundingClientRect in
    let width =
      max 1.0 (Js.float_of_number bounds##.right -. Js.float_of_number bounds##.left)
    in
    let height =
      max 1.0 (Js.float_of_number bounds##.bottom -. Js.float_of_number bounds##.top)
    in
    viewport_width := width;
    viewport_height := height;
    canvas##.width := int_of_float (width *. device_pixel_ratio);
    canvas##.height := int_of_float (height *. device_pixel_ratio);
    context##setTransform
      (to_js_number device_pixel_ratio)
      (to_js_number 0.0)
      (to_js_number 0.0)
      (to_js_number device_pixel_ratio)
      (to_js_number 0.0)
      (to_js_number 0.0)
  in

  let render_frame () =
    match !battle_ref with
    | Some battle ->
      Battle_renderer.render
        context
        battle
        !battle_fx
        ~viewport_width:!viewport_width
        ~viewport_height:!viewport_height
        ~elapsed_seconds:!latest_time_seconds
    | None ->
      render_map
        context
        !game_state_ref
        camera
        animations
        ~hovered_hex:!hovered_hex
        ~elapsed_seconds:!latest_time_seconds
        ~viewport_width:!viewport_width
        ~viewport_height:!viewport_height
  in

  let drain_pending_battles () =
    let game_state = !game_state_ref in
    List.iter
      (fun (battle : battle_event) ->
        let is_visible_battle =
          game_state.reveal_all_fog
          || battle.attacker_id = 0
          || battle.defender_id = 0
          || (match get_sector game_state battle.defender_coord with
              | Some sector -> sector.player_visibility = Visible
              | None -> false)
        in
        if is_visible_battle then begin
          Audio.sfx_laser ();
          let player_lost =
            (battle.attacker_id = 0 && battle.attacker_destroyed)
            || (battle.defender_id = 0 && battle.defender_destroyed)
          in
          if (battle.attacker_destroyed || battle.defender_destroyed) && not player_lost then
            Audio.sfx_explosion ~delay:0.26 ();
          animations.active_battles <-
            { battle; start_time = !latest_time_seconds; duration = 2.7 }
            :: animations.active_battles;
          animations.shake_end_time <- !latest_time_seconds +. 0.32;
          animations.shake_intensity <- 5.0
        end)
      (List.rev game_state.pending_battles);
    game_state.pending_battles <- []
  in

  let drain_pending_callouts () =
    let game_state = !game_state_ref in
    List.iter
      (fun (callout : floating_callout_event) ->
        animations.active_callouts <-
          { callout; start_time = !latest_time_seconds; duration = 1.6 }
          :: animations.active_callouts)
      (List.rev game_state.pending_callouts);
    game_state.pending_callouts <- []
  in

  let drain_pending_siphons () =
    let game_state = !game_state_ref in
    List.iter
      (fun (siphon : siphon_event) ->
        animations.active_siphons <-
          { siphon; start_time = !latest_time_seconds; duration = 0.95 }
          :: animations.active_siphons)
      (List.rev game_state.pending_siphons);
    game_state.pending_siphons <- []
  in

  let check_game_over_sound () =
    let game_state = !game_state_ref in
    let player = player_ship game_state in
    let is_over = (not player.alive) || game_state.winner_id <> -1 in
    if is_over && not !game_over_announced then begin
      game_over_announced := true;
      if game_state.winner_id = 0 then Audio.sfx_victory ()
      else Audio.sfx_defeat ()
    end
  in

  let start_battle ~player_ship:pship ~enemy_ship:eship ~player_is_attacker ~from_ai_turn =
    let seed =
      (current_time_seed () lxor (pship.id * 7919 + eship.id * 104729)) land 0x3fffffff
    in
    let battle =
      Battle.create ~player_ship:pship ~enemy_ship:eship ~player_is_attacker ~seed
    in
    battle_ref := Some battle;
    battle_fx := Battle_renderer.create_fx ();
    battle_from_ai_turn := from_ai_turn;
    battle_outcome_handled := false;
    battle_last_time := !latest_time_seconds;
    hud_root_element##.classList##add (Js.string "hidden")
  in

  let after_ai_phase_finished had_coronation =
    let game_state = !game_state_ref in
    if (not had_coronation) && game_state.coronation <> None then
      Audio.sfx_coronation_start ()
    else if game_state.winner_id = -1 && game_state.coronation <> None then
      Audio.sfx_coronation_tick ()
  in

  let start_pending_ai_battle () =
    let gs = !game_state_ref in
    match gs.pending_battle with
    | Some req ->
      (match List.find_opt (fun (s : flagship) -> s.id = req.battle_attacker_id) gs.ships with
       | Some attacker ->
         let defender = player_ship gs in
         start_battle
           ~player_ship:defender
           ~enemy_ship:attacker
           ~player_is_attacker:false
           ~from_ai_turn:true
       | None -> gs.pending_battle <- None)
    | None -> ()
  in

  let is_any_modal_open () =
    !show_skills_modal || !show_guide || !show_hotkeys || !show_tactical_log
  in

  let rec render_hud () =
    let game_state = !game_state_ref in
    let player = player_ship game_state in
    let can_afford_any_skill =
      List.exists (fun (info : skill_info) -> can_unlock_skill player info.id) all_skills
    in
    let ap_badge_html =
      if not player.alive then {|<span class="moves-pill" style="color:#d96b7c">DESTROYED</span>|}
      else if player.actions_left > 0 then
        Printf.sprintf {|<span class="moves-pill active">%d/%d AP</span>|}
          player.actions_left player.max_actions
      else Printf.sprintf {|<span class="moves-pill done">%s Done</span>|} svg_check_sm
    in

    (* 1. Minimal Floating Top Telemetry + Compact Icon Controls *)
    let top_bar_element = require_element "hud-top" in
    let dock_element = require_element "hud-dock" in
    let inspector_element = require_element "hud-inspector" in
    let modal_backdrop_element = require_element "hud-modal-backdrop" in
    if is_any_modal_open () && not !in_start_menu then
      modal_backdrop_element##.classList##remove (Js.string "hidden")
    else
      modal_backdrop_element##.classList##add (Js.string "hidden");
    if !in_start_menu then begin
      top_bar_element##.classList##add (Js.string "hidden");
      dock_element##.classList##add (Js.string "hidden");
      inspector_element##.classList##add (Js.string "hidden")
    end
    else begin
      top_bar_element##.classList##remove (Js.string "hidden");
      dock_element##.classList##remove (Js.string "hidden")
    end;
    top_bar_element##.innerHTML :=
      Js.string
        (Printf.sprintf
           {|<div class="top-pill glass">
               <span class="turn-tag">T%d</span>
               <span class="diff-tag diff-%s">%s</span>
               %s
               <span class="sep"></span>
               <span class="stat" title="Fuel — pays for jumps (currently %d Fuel per jump). Refuel at green Fuel deposits."><i class="dot dot-f"></i><small>FUEL</small> <b>%d</b><small>/%d</small></span>
               <span class="stat" title="Hull — flagship integrity. Repair with Nanite Repair."><i class="dot dot-h"></i><small>HULL</small> <b>%d</b><small>/%d</small></span>
               <span class="sep"></span>
               <span class="stat" title="Metal — spend in the Evolution Tree (⚡) to upgrade your flagship."><i class="dot dot-m"></i><small>M</small> <b>%d</b></span>
               <span class="stat" title="Research — spend in the Evolution Tree (⚡) to unlock skills."><i class="dot dot-r"></i><small>R</small> <b>%d</b></span>
               <span class="stat" title="Core Crystals — rare; needed for top-tier evolutions near the Galactic Core."><i class="dot dot-c"></i><small>C</small> <b>%d</b></span>
             </div>
             <div class="top-icons">
               <button class="icon-pill glass %s %s" data-action="toggle-skills" title="%s">%s</button>
               <button class="icon-pill glass %s" data-action="toggle-log" title="Ship Log">%s</button>
               <button class="icon-pill glass %s" data-action="toggle-guide" title="Guide — resources, harvesting &amp; controls">%s</button>
               <button class="icon-pill glass %s" data-action="toggle-audio" title="%s" aria-label="Toggle music">%s</button>
               <button class="icon-pill glass %s" data-action="toggle-options" title="Options">%s</button>
             </div>
             %s|}
           game_state.turn
           (Difficulty.key game_state.difficulty)
           (Difficulty.short_label game_state.difficulty)
           ap_badge_html
           (ship_jump_fuel_cost player)
           player.fuel player.max_fuel
           player.hull player.max_hull
           player.cargo.metal
           player.cargo.research
           player.cargo.crystals
           (if !show_skills_modal then "active" else "")
           (if can_afford_any_skill then "can-evolve" else "")
           (if can_afford_any_skill then
              "Ship Evolution — an upgrade is available! Spend harvested M/R/C."
            else "Ship Evolution & Skills — spend harvested M/R/C to upgrade.")
           svg_bolt
           (if !show_tactical_log then "active" else "")
           svg_log
           (if !show_guide then "active" else "")
           svg_help
           (if Audio.is_enabled () then "active" else "")
           (if Audio.is_enabled () then "Sound: ON — click to mute music & SFX" else "Sound: OFF — click to unmute music & SFX")
           (if Audio.is_enabled () then svg_sound_on else svg_sound_off)
           (if !show_options_menu then "active" else "")
           svg_more
           (if !show_options_menu then
              Printf.sprintf
                {|<div class="options-pop glass">
                    <button class="menu-row %s" data-action="toggle-fog"><span>Reveal Galaxy (Fog Off)</span><span>%s</span></button>
                    <button class="menu-row" data-action="toggle-hotkeys"><span>Hotkeys</span><span>%s</span></button>
                    <button class="menu-row" data-action="new-map"><span>New Expedition</span><span>%s</span></button>
                    <button class="menu-row" data-action="open-menu"><span>Main Menu</span><span>%s</span></button>
                  </div>|}
                (if game_state.reveal_all_fog then "active" else "")
                (if game_state.reveal_all_fog then "ON" else "OFF")
                svg_keyboard_sm
                svg_reset_sm
                svg_home_sm
            else ""));

    (* 2. Compact Banner (only if user dismissed End-of-Run screen to inspect the map) *)
    let banner_element = require_element "hud-banner" in
    let is_game_over = (not player.alive) || game_state.winner_id <> -1 in
    let end_banner =
      if (not !in_start_menu) && is_game_over && !dismissed_end_overlay then
        {|<button class="banner banner-cta" data-action="show-end-screen">Expedition Ended · View Summary / New Game</button>|}
      else ""
    in
    let coronation_banner =
      if (not !in_start_menu) && not is_game_over then
        match game_state.coronation with
        | Some c when c.turns_left > 0 ->
          let claimant_name =
            match
              List.find_opt
                (fun (s : flagship) -> s.id = c.claimant_id)
                game_state.ships
            with
            | Some ship -> ship.name
            | None -> "Claimant"
          in
          let is_player = c.claimant_id = 0 in
          let text =
            if is_player then
              Printf.sprintf "CORONATION · Hold the Throne — %d turn%s left"
                c.turns_left (if c.turns_left = 1 then "" else "s")
            else
              Printf.sprintf "%s'S CORONATION · %d turn%s left — Stop them!"
                (escape_html claimant_name) c.turns_left
                (if c.turns_left = 1 then "" else "s")
          in
          Printf.sprintf {|<div class="banner %s">%s</div>|}
            (if is_player then "banner-coronation" else "banner-danger")
            text
        | _ -> ""
      else ""
    in
    let banner_html =
      if end_banner <> "" then end_banner else coronation_banner
    in
    banner_element##.innerHTML := Js.string banner_html;

    (* 2b. Full Start Menu or Dramatic Defeat / Victory Debrief Overlay *)
    let overlay_element = require_element "hud-overlay" in
    if !in_start_menu && (not !show_guide) && (not !show_hotkeys) then begin
      overlay_element##.classList##remove (Js.string "hidden");
      let size_btn rad title subtitle =
        Printf.sprintf
          {|<button class="size-pill %s" data-action="set-size-%d"><b>%s</b><small>%s</small></button>|}
          (if !selected_map_radius = rad then "active" else "")
          rad title subtitle
      in
      let diff_btn diff =
        Printf.sprintf
          {|<button class="size-pill %s" data-action="set-difficulty-%s"><b>%s</b><small>%s</small></button>|}
          (if !selected_difficulty = diff then "active" else "")
          (Difficulty.key diff) (Difficulty.label diff) (Difficulty.tagline diff)
      in
      overlay_element##.innerHTML :=
        Js.string
          (Printf.sprintf
             {|<div class="overlay-backdrop">
                 <div class="menu-card glass">
                   <div class="menu-stage">
                     <div class="stage-glow-gold"></div>
                     <div class="stage-glow-cyan"></div>
                     <div class="stage-streak s1"></div>
                     <div class="stage-streak s2"></div>
                     <div class="stage-streak s3"></div>
                     <img class="stage-throne" src="assets/throne_citadel.png" alt="Galactic Throne" />
                     <img class="stage-rival r-top" src="assets/rival_vespera.png" alt="" />
                     <img class="stage-rival r-bot" src="assets/rival_iron.png" alt="" />
                     <div class="stage-flagship-wrap">
                       <span class="stage-thruster t1"></span>
                       <span class="stage-thruster t2"></span>
                       <img class="stage-flagship" src="assets/player_mk3.png" alt="Vanguard Crownbreaker" />
                     </div>
                   </div>
                   <div class="menu-kicker">IMPERIAL DEEP-SPACE EXPEDITION</div>
                   <h1 class="menu-title">SPACEKING</h1>
                   <p class="menu-sub">Command one evolving Flagship across a finite galaxy. Harvest Fuel, Metal &amp; Research to fuel jumps and evolve your ship, then seize the Galactic Crown.</p>
                   <div class="size-row">
                     %s%s%s
                   </div>
                   <div class="menu-section-label">Difficulty</div>
                   <div class="size-row difficulty-row">
                     %s%s%s
                   </div>
                   <button class="cta-primary" data-action="start-game">LAUNCH EXPEDITION</button>
                   <div class="end-secondary-row">
                     <button class="cta-secondary" data-action="toggle-guide">How to Play</button>
                     <button class="cta-secondary" data-action="toggle-hotkeys">Hotkeys</button>
                   </div>
                 </div>
               </div>|}
             (size_btn 5 "Quick" "91 sectors")
             (size_btn 6 "Standard" "127 sectors")
             (size_btn 7 "Epic" "169 sectors")
             (diff_btn Difficulty.Cadet)
             (diff_btn Difficulty.Captain)
             (diff_btn Difficulty.Admiral))
    end
    else if (not !in_start_menu) && is_game_over && not !dismissed_end_overlay then begin
      overlay_element##.classList##remove (Js.string "hidden");
      let is_victory = game_state.winner_id = 0 in
      let rivals_destroyed =
        List.fold_left
          (fun count (ship : flagship) ->
            if ship.id <> 0 && not ship.alive then count + 1 else count)
          0
          game_state.ships
      in
      let skill_count = List.length player.unlocked_skills in
      let final_hull_name = ship_display_title player in
      let theme_cls, kicker, headline, subtitle, hero_img =
        if is_victory then
          ( "victory"
          , "GALACTIC CORONATION"
          , "SPACE KING"
          , "You shattered the Core Guardians, held the Throne through the Coronation, and claimed the Imperial Crown. The galaxy kneels before your Flagship."
          , "assets/throne_citadel.png" )
        else if not player.alive then
          ( "defeat"
          , "SIGNAL LOST · HULL BREACH"
          , "FLAGSHIP DESTROYED"
          , "Vanguard I was lost in the dark void. Refit your tactics, watch your fuel reserves, and evolve before engaging heavier hulls."
          , "assets/player_mk1.png" )
        else
          ( "defeat"
          , "THRONE SEIZED BY RIVAL"
          , "CROWN LOST"
          , "A rival Flagship survived the Coronation and claimed the Crown. Launch a new run and break their hold before the countdown ends."
          , "assets/throne_citadel.png" )
      in
      overlay_element##.innerHTML :=
        Js.string
          (Printf.sprintf
             {|<div class="overlay-backdrop">
                 <div class="end-card glass %s">
                   <img class="end-hero-img" src="%s" alt="" />
                   <div class="end-kicker">%s</div>
                   <h2 class="end-title">%s</h2>
                   <p class="end-sub">%s</p>
                   <div class="debrief-grid">
                     <div class="debrief-stat"><span>Turns</span><b>%d</b></div>
                     <div class="debrief-stat"><span>Skills</span><b>%d / 9</b></div>
                     <div class="debrief-stat"><span>Destroyed</span><b>%d</b></div>
                     <div class="debrief-stat"><span>Chassis</span><b>%s</b></div>
                   </div>
                   <button class="cta-primary" data-action="new-map">LAUNCH NEW EXPEDITION</button>
                   <div class="end-secondary-row">
                     <button class="cta-secondary" data-action="open-menu">Main Menu</button>
                     <button class="cta-secondary" data-action="dismiss-end">Inspect Map</button>
                   </div>
                 </div>
               </div>|}
             theme_cls hero_img
             (Printf.sprintf "%s · %s" (Difficulty.label game_state.difficulty) kicker)
             headline subtitle
             game_state.turn skill_count rivals_destroyed final_hull_name)
    end
    else begin
      overlay_element##.classList##add (Js.string "hidden");
      overlay_element##.innerHTML := Js.string ""
    end;

    (* 3. Compact Floating Sector Card *)
    (match if !in_start_menu then None else game_state.selected_hex with
     | None ->
       inspector_element##.classList##add (Js.string "hidden");
       inspector_element##.innerHTML := Js.string ""
     | Some selected_coord ->
       last_selected_coord := Some selected_coord;
       (match get_sector game_state selected_coord with
        | None ->
          inspector_element##.classList##add (Js.string "hidden");
          inspector_element##.innerHTML := Js.string ""
        | Some sector ->
          inspector_element##.classList##remove (Js.string "hidden");
          let effective_visibility =
            if game_state.reveal_all_fog then Visible else sector.player_visibility
          in
          let is_here = player.alive && player.coord = selected_coord in
          let html_buffer = Buffer.create 1024 in
          Buffer.add_string html_buffer
            (Printf.sprintf
               {|<div class="card-head">
                   <div class="card-title-wrap">
                     <div class="card-title">%s <span class="coords">%d,%d</span></div>
                     <div class="card-sub">%s</div>
                   </div>
                   <button class="close-x" data-action="close-inspector" title="Hide sector panel — restore with Show HUD" aria-label="Hide sector panel">%s</button>
                 </div>|}
               (sector_type_name sector.sector_type) selected_coord.q selected_coord.r
               (if effective_visibility = Unexplored then "Unexplored space"
                else if is_here then
                  Printf.sprintf "%s · PWR %.0f · Jump %d Fuel"
                    (ship_display_title player)
                    (ship_effective_power player)
                    (ship_jump_fuel_cost player)
                else if CoordSet.mem selected_coord game_state.reachable_hexes then
                  Printf.sprintf "Adjacent · Jump costs 1 AP + %d Fuel" (ship_jump_fuel_cost player)
                else "Explored sector")
               svg_close);

          if effective_visibility <> Unexplored then begin
            (* Horizontal mini deposit bars *)
            if sector_has_initial_deposits sector then begin
              Buffer.add_string html_buffer {|<div class="mini-deps">|};
              let append_mini label cls current_amount max_amount =
                if max_amount > 0 then begin
                  let percent =
                    int_of_float
                      (100.0 *. float_of_int current_amount /. float_of_int max_amount)
                  in
                  Buffer.add_string html_buffer
                    (Printf.sprintf
                       {|<div class="mdep">
                           <div class="mdep-top"><span>%s</span><b>%d</b></div>
                           <div class="mdep-bar"><div class="dep-fill %s" style="width:%d%%"></div></div>
                         </div>|}
                       label current_amount cls percent)
                end
              in
              append_mini "Fuel" "bar-f" sector.deposits.fuel sector.max_deposits.fuel;
              append_mini "M" "bar-m" sector.deposits.metal sector.max_deposits.metal;
              append_mini "R" "bar-r" sector.deposits.research sector.max_deposits.research;
              append_mini "C" "bar-c" sector.deposits.crystals sector.max_deposits.crystals;
              Buffer.add_string html_buffer {|</div>|};
              if sector_is_depleted sector then
                Buffer.add_string html_buffer
                  {|<div class="depleted-tag">Sector depleted — move on for fresh resources</div>|}
            end;

            (* Enemy ship info if present *)
            (match ship_at_coord game_state selected_coord with
             | Some other when other.id <> 0 && effective_visibility = Visible ->
               let is_attackable =
                 CoordSet.mem selected_coord game_state.reachable_hexes && player.actions_left > 0
               in
               let combat_preview_html =
                 if is_attackable then
                   let attacker_dmg, defender_dmg, will_destroy =
                     estimate_combat_damage player other
                   in
                   if will_destroy then
                     Printf.sprintf
                       {|<div class="combat-est">KILL · Take -%d HP</div>|}
                       attacker_dmg
                   else
                     Printf.sprintf
                       {|<div class="combat-est %s">Est. -%d vs -%d HP</div>|}
                       (if attacker_dmg >= defender_dmg then "warn" else "")
                       defender_dmg attacker_dmg
                 else ""
               in
               Buffer.add_string html_buffer
                 (Printf.sprintf
                    {|<div class="fleet-line">
                        <div class="fleet-top">
                          <span><i class="owner-dot" style="background:%s"></i> <b>%s</b></span>
                          <span class="enemy-hp-tag">HP %d/%d · PWR %.0f</span>
                        </div>
                        %s
                      </div>|}
                    other.color_hex (escape_html other.name)
                    other.hull other.max_hull (ship_effective_power other)
                    combat_preview_html)
             | _ -> ());

            (* Player Flagship Actions when standing on this hex *)
            if is_here then begin
              let show_claim = can_claim_crown game_state player in
              let fuel_deposit_available = sector.deposits.fuel > 0 in
              let is_fuel_full = player.fuel >= player.max_fuel in
              let can_refuel =
                player.actions_left > 0 && fuel_deposit_available && not is_fuel_full
              in
              let show_refuel_button =
                fuel_deposit_available && (can_refuel || is_fuel_full)
              in
              let can_harvest =
                player.actions_left > 0
                && (sector.deposits.metal > 0 || sector.deposits.research > 0 || sector.deposits.crystals > 0)
              in
              if show_claim || show_refuel_button || can_harvest then begin
                let pips_buf = Buffer.create 64 in
                let total_pips = max player.max_actions player.actions_left in
                for idx = 0 to total_pips - 1 do
                  Buffer.add_string pips_buf
                    (if idx < player.actions_left then {|<i class="mv-pip on"></i>|}
                     else {|<i class="mv-pip"></i>|})
                done;
                Buffer.add_string html_buffer
                  (Printf.sprintf
                     {|<div class="fleet-line">
                         <div class="fleet-top">
                           <span><b>Actions</b></span>
                           <span class="fleet-mv">%s %d/%d AP</span>
                         </div>
                       </div>|}
                     (Buffer.contents pips_buf) player.actions_left player.max_actions);

                if show_claim then
                  Buffer.add_string html_buffer
                    (Printf.sprintf
                       {|<button class="act-btn primary" data-action="claim-crown"><span>%s Begin Coronation</span><span>1 AP</span></button>|}
                       svg_crown_sm);

                if show_refuel_button || can_harvest then begin
                  Buffer.add_string html_buffer {|<div class="ship-grid">|};
                  if show_refuel_button then begin
                    if can_refuel then
                      let fuel_gain = preview_refuel_amount game_state player in
                      Buffer.add_string html_buffer
                        (Printf.sprintf
                           {|<button class="seg-btn" data-action="refuel">Refuel<small>1 AP · +%d Fuel</small></button>|}
                           fuel_gain)
                    else
                      Buffer.add_string html_buffer
                        {|<button class="seg-btn disabled" disabled>Refuel<small>Fuel Full</small></button>|}
                  end;
                  if can_harvest then begin
                    let gain_metal, gain_research, gain_crystals =
                      preview_harvest_amounts game_state player
                    in
                    let parts =
                      (if gain_metal > 0 then [ Printf.sprintf "+%dM" gain_metal ] else [])
                      @ (if gain_research > 0 then [ Printf.sprintf "+%dR" gain_research ] else [])
                      @ (if gain_crystals > 0 then [ Printf.sprintf "+%dC" gain_crystals ] else [])
                    in
                    Buffer.add_string html_buffer
                      (Printf.sprintf
                         {|<button class="seg-btn" data-action="harvest">Harvest<small>1 AP · %s</small></button>|}
                         (String.concat " " parts))
                  end;
                  Buffer.add_string html_buffer {|</div>|}
                end;
                let action_hint =
                  match can_harvest, show_refuel_button with
                  | true, true ->
                    "Refuel tops up Fuel for jumps · Harvest banks M/R/C to evolve your ship (finite deposits)."
                  | true, false ->
                    "Harvest banks M/R/C to evolve your ship in the Evolution Tree (⚡) · deposits are finite."
                  | false, true ->
                    "Refuel tops up Fuel for jumps · Fuel deposits are finite."
                  | false, false -> ""
                in
                if action_hint <> "" then
                  Buffer.add_string html_buffer
                    (Printf.sprintf {|<div class="action-hint">%s</div>|} action_hint)
              end;
              (match game_state.coronation with
               | Some c when c.claimant_id = 0 && player.coord = { q = 0; r = 0 } ->
                 Buffer.add_string html_buffer
                   (Printf.sprintf
                      {|<div class="action-hint coronation-hint">Coronation underway — hold the Throne for %d more turn%s!</div>|}
                      c.turns_left (if c.turns_left = 1 then "" else "s"))
               | _ -> ())
            end
          end;

          inspector_element##.innerHTML := Js.string (Buffer.contents html_buffer)));

    (* 3b. Persistent restore pill when the sector HUD is hidden *)
    let restore_element = require_element "hud-restore" in
    let show_restore =
      (not !in_start_menu)
      && game_state.selected_hex = None
      && not (is_any_modal_open ())
      && not (is_game_over && not !dismissed_end_overlay)
    in
    if show_restore then begin
      restore_element##.classList##remove (Js.string "hidden");
      restore_element##.innerHTML :=
        Js.string
          (Printf.sprintf
             {|<span class="restore-ic">%s</span><span>Show HUD</span>|}
             svg_panel_sm)
    end
    else begin
      restore_element##.classList##add (Js.string "hidden");
      restore_element##.innerHTML := Js.string ""
    end;

    (* 4. Ship Log Drawer *)
    let log_drawer_element = require_element "hud-log" in
    if !show_tactical_log then begin
      log_drawer_element##.classList##remove (Js.string "hidden");
      let log_buffer = Buffer.create 512 in
      Buffer.add_string log_buffer
        (Printf.sprintf
           {|<div class="log-head"><span>Ship Log</span><button class="icon-btn" data-action="toggle-log" aria-label="Close">%s</button></div><div class="log-body">|}
           svg_close);
      List.iter
        (fun entry ->
          Buffer.add_string log_buffer
            (Printf.sprintf
               {|<div class="log-item" style="color:%s"><b>[T%d]</b> %s</div>|}
               entry.color entry.turn (escape_html entry.text)))
        game_state.logs;
      Buffer.add_string log_buffer {|</div>|};
      log_drawer_element##.innerHTML := Js.string (Buffer.contents log_buffer)
    end
    else begin
      log_drawer_element##.classList##add (Js.string "hidden");
      log_drawer_element##.innerHTML := Js.string ""
    end;

    (* 4b. Guide Modal *)
    let guide_element = require_element "hud-guide" in
    if !show_guide then begin
      guide_element##.classList##remove (Js.string "hidden");
      guide_element##.innerHTML :=
        Js.string
          (Printf.sprintf
             {|<div class="log-head"><span>SpaceKing Guide</span><button class="icon-btn" data-action="toggle-guide" aria-label="Close">%s</button></div>
               <div class="guide-body">
                 <div class="guide-card"><b>Your Flagship</b>You command a single evolving starship with <b>3 Actions (AP)</b> per turn. Every <b>Move</b>, <b>Refuel</b>, <b>Harvest</b>, or <b>Attack</b> costs 1 AP. Press <b>H</b> or open <b>Options → Hotkeys</b> for controls.</div>
                 <div class="guide-card"><b>Fuel &amp; Jumps</b><b>Fuel</b> is spent every time you jump. Stand on a sector with a green <b>Fuel</b> deposit and <b>Refuel</b> (1 AP) before your tank runs dry.</div>
                 <div class="guide-card"><b>Resources &amp; Harvesting</b><b>Metal (M)</b>, <b>Research (R)</b> and rare <b>Core Crystals (C)</b> are spent in the <b>Evolution Tree (⚡)</b> to upgrade your hull and unlock skills. Stand on a resource sector and <b>Harvest</b> (1 AP) to bank them. Deposits are <b>finite and never refill</b> — expand toward the rich Galactic Core!</div>
                 <div class="guide-card"><b>Skills &amp; Evolution (⚡)</b>Spend harvested Metal, Research &amp; Crystals on a 15-node tree: map/battle passives, energy tank/regen upgrades, and 7 battle actives. You may unlock only <b>9 of 15 nodes</b> — specialize! Equip up to 5 actives; Respec (30M + 20R) refunds all spent resources so you can rebuild.</div>
                 <div class="guide-card"><b>Real-Time Ship Combat</b>Attacking a rival flagship or the Throne Guardian opens a duel. There is <b>no auto-fire</b>: press <b>F</b> for Light Shot, hold <b>G</b> to charge a shield-breaking Charge Shot, and manage <b>Energy</b> (recharges after a short delay). Use <b>Shield</b> (1), <b>Evade</b> (2), <b>Interrupt</b> (3) against telegraphed casts — perfect Evade timing refunds energy and crits your next shot.</div>
                 <div class="guide-card"><b>Difficulty</b><b>Cadet</b>: forgiving rivals, richer deposits and a shorter Coronation. <b>Captain</b>: balanced race. <b>Admiral</b>: 4 rivals, smarter AI, scarcer deposits, tougher Core and a longer Coronation.</div>
                 <div class="guide-card"><b>How to Win</b>Defeat the <b>Throne Guardian</b> at the Galactic Core <b>(0,0)</b>, tap <b>Begin Coronation</b>, then hold the Throne for the full countdown while rival empires rush to stop you!</div>
               </div>|}
             svg_close)
    end
    else begin
      guide_element##.classList##add (Js.string "hidden");
      guide_element##.innerHTML := Js.string ""
    end;

    (* 4b-bis. Hotkeys & Controls Modal *)
    let hotkeys_element = require_element "hud-hotkeys" in
    if !show_hotkeys then begin
      hotkeys_element##.classList##remove (Js.string "hidden");
      hotkeys_element##.innerHTML :=
        Js.string
          (Printf.sprintf
             {|<div class="log-head"><span>Hotkeys &amp; Controls</span><button class="icon-btn" data-action="toggle-hotkeys" aria-label="Close">%s</button></div>
               <div class="guide-body hotkey-body">
                 <div class="section-label">Keyboard</div>
                 <div class="hotkey-list">
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>Space</kbd><kbd>Enter</kbd></span><span>End turn</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>W</kbd><kbd>A</kbd><kbd>S</kbd><kbd>D</kbd><span class="hotkey-or">/</span><kbd>↑</kbd><kbd>←</kbd><kbd>↓</kbd><kbd>→</kbd></span><span>Pan map</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>F</kbd></span><span>Battle: Light Shot</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>G</kbd></span><span>Battle: hold to Charge Shot, release to fire</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>1</kbd><kbd>2</kbd><kbd>3</kbd><span class="hotkey-or">–</span><kbd>8</kbd></span><span>Battle skills (Shield, Evade, Interrupt, equipped actives)</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>H</kbd></span><span>Show / hide this hotkey menu</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>Esc</kbd></span><span>Close dialogs / hide sector HUD</span></div>
                 </div>
                 <div class="section-label">Mouse &amp; Touch</div>
                 <div class="hotkey-list">
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>Click</kbd><span class="hotkey-or">/</span><kbd>Tap</kbd></span><span>Select sector or move flagship</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>Drag</kbd></span><span>Pan map</span></div>
                   <div class="hotkey-row"><span class="hotkey-keys"><kbd>Wheel</kbd><span class="hotkey-or">/</span><kbd>Pinch</kbd></span><span>Zoom map</span></div>
                 </div>
               </div>|}
             svg_close)
    end
    else begin
      hotkeys_element##.classList##add (Js.string "hidden");
      hotkeys_element##.innerHTML := Js.string ""
    end;

    (* 4c. Visual Branching Flagship Evolution Tree Modal *)
    let skills_element = require_element "hud-skills" in
    if !show_skills_modal then begin
      skills_element##.classList##remove (Js.string "hidden");
      let current_tier = ship_tier_number player in
      let current_sprite, current_chassis_title =
        match current_tier with
        | 3 -> ("assets/player_mk3.png", "Mk.III Crownbreaker")
        | 2 -> ("assets/player_mk2.png", "Mk.II Vanguard Cruiser")
        | _ -> ("assets/player_mk1.png", "Mk.I Vanguard Corvette")
      in
      let branch_line_class tier1_skill =
        if has_skill player tier1_skill then "unlocked"
        else if can_unlock_skill player tier1_skill then "available"
        else "locked"
      in
      let tab_btn_class target_branch =
        if !active_tree_tab = target_branch then "active" else ""
      in
      let sb = Buffer.create 4096 in
      let max_energy, energy_regen, energy_delay = Battle.energy_profile_for_ship player in
      let equipped_count = List.length player.equipped_actives in
      let nodes_used = List.length player.unlocked_skills in
      let at_capacity = nodes_used >= max_skill_nodes in
      Buffer.add_string sb
        (Printf.sprintf
           {|<div class="log-head">
               <span>Flagship Evolution Tree · M %d · R %d · C %d</span>
               <button class="icon-btn" data-action="toggle-skills" aria-label="Close">%s</button>
             </div>
             <div class="tree-tabs">
               <button class="tree-tab %s" data-action="tree-tab-propulsion">Propulsion</button>
               <button class="tree-tab %s" data-action="tree-tab-systems">Systems</button>
               <button class="tree-tab %s" data-action="tree-tab-armament">Armament</button>
             </div>
             <div class="respec-bar">
               <span class="respec-info">Nodes %d/%d · Energy %.0f max · %.1f/s · %.2fs delay · Actives %d/5</span>
               <button class="respec-btn %s" data-action="%s"%s>%s</button>
             </div>
             <div class="tree-scroll">
               <div class="tree-canvas">
                 <div class="tree-root">
                   <div class="root-ship-box">
                     <img class="root-ship-img" src="%s" alt="Flagship" />
                     <div class="root-ship-meta">
                       <div class="root-ship-name">%s</div>
                       <div class="root-ship-stats">PWR %.0f · Hull %d · Fuel %d · %d AP/turn</div>
                     </div>
                   </div>
                   <div class="hull-track">
                     <div class="hull-step %s"><img src="assets/player_mk1.png" alt="Mk1"/><span>Mk.I</span></div>
                     <div class="hull-arrow %s">→</div>
                     <div class="hull-step %s"><img src="assets/player_mk2.png" alt="Mk2"/><span>Mk.II</span><small>2 skills / Plating</small></div>
                     <div class="hull-arrow %s">→</div>
                     <div class="hull-step %s"><img src="assets/player_mk3.png" alt="Mk3"/><span>Mk.III</span><small>Railgun / 5 skills</small></div>
                   </div>
                 </div>

                 <svg class="tree-trunk-svg" viewBox="0 0 600 44" preserveAspectRatio="none" aria-hidden="true">
                   <path class="tree-edge %s" d="M 300 0 L 300 18 L 100 18 L 100 44" />
                   <path class="tree-edge %s" d="M 300 0 L 300 44" />
                   <path class="tree-edge %s" d="M 300 0 L 300 18 L 500 18 L 500 44" />
                 </svg>

                 <div class="tree-branches">|}
           player.cargo.metal player.cargo.research player.cargo.crystals
           svg_close
           (tab_btn_class Propulsion)
           (tab_btn_class Systems)
           (tab_btn_class Armament)
           nodes_used max_skill_nodes
           max_energy energy_regen energy_delay equipped_count
           (if !respec_armed then "armed" else "")
           (if !respec_armed then "confirm-respec" else "arm-respec")
           (if player.unlocked_skills = [] then " disabled" else "")
           (if !respec_armed then "Confirm Respec — refund all, fee 30M + 20R"
            else "Respec Tree · 30M + 20R")
           current_sprite current_chassis_title
           (ship_effective_power player) player.max_hull player.max_fuel player.max_actions
           (if current_tier >= 1 then "reached" else "")
           (if current_tier >= 2 then "reached" else "")
           (if current_tier >= 2 then "reached" else "")
           (if current_tier >= 3 then "reached" else "")
           (if current_tier >= 3 then "reached" else "")
           (branch_line_class IonEfficiency)
           (branch_line_class PlasmaSiphon)
           (branch_line_class ReinforcedPlating));

      let render_branch branch_title branch_id =
        let branch_skills =
          List.filter (fun (info : skill_info) -> info.branch = branch_id) all_skills
        in
        let col_active_cls = if !active_tree_tab = branch_id then "tab-active" else "" in
        Buffer.add_string sb
          (Printf.sprintf {|<div class="tree-col %s"><div class="tree-col-pill">%s</div>|}
             col_active_cls branch_title);
        List.iteri
          (fun index (info : skill_info) ->
            let unlocked = has_skill player info.id in
            let available = can_unlock_skill player info.id in
            if index > 0 then begin
              let edge_cls =
                if unlocked then "unlocked"
                else if available then "available"
                else "locked"
              in
              Buffer.add_string sb
                (Printf.sprintf
                   {|<div class="tree-vlink %s"><span class="tree-vline"></span><span class="tree-vdot"></span></div>|}
                   edge_cls)
            end;
            let node_cls =
              if unlocked then "unlocked"
              else if available then "available"
              else "locked"
            in
            let tag_html =
              if info.is_active then
                Printf.sprintf {|<span class="skill-tag active-tag">Battle · CD %ds</span>|} info.cooldown_turns
              else {|<span class="skill-tag">Passive</span>|}
            in
            let cost_str =
              if info.cost_crystals > 0 then
                Printf.sprintf "%dM · %dR · %dC" info.cost_metal info.cost_research info.cost_crystals
              else Printf.sprintf "%dM · %dR" info.cost_metal info.cost_research
            in
            let foot_right =
              if unlocked && info.is_active then begin
                let equipped = List.mem info.id player.equipped_actives in
                let full =
                  List.length player.equipped_actives >= 5 && not equipped
                in
                Printf.sprintf
                  {|<button class="equip-btn %s" data-action="toggle-equip-%s"%s>%s</button>|}
                  (if equipped then "equipped" else "")
                  (skill_action_code info.id)
                  (if full then " disabled" else "")
                  (if equipped then "Equipped" else if full then "Reserve Full" else "Equip")
              end
              else if unlocked then
                Printf.sprintf {|<span class="skill-done">%s Evolved</span>|} svg_check_sm
              else if available then
                Printf.sprintf {|<button class="evolve-btn" data-action="unlock-%s">Evolve</button>|}
                  (skill_action_code info.id)
              else
                let prereq_met =
                  match info.prerequisite with
                  | None -> true
                  | Some req -> has_skill player req
                in
                if prereq_met && at_capacity then
                  {|<span class="skill-cost">Capacity Full</span>|}
                else {|<span class="skill-cost">Locked</span>|}
            in
            Buffer.add_string sb
              (Printf.sprintf
                 {|<div class="skill-node %s">
                     <div class="skill-tier">Tier %d</div>
                     <div class="skill-head"><span>%s</span>%s</div>
                     <div class="skill-desc">%s</div>
                     <div class="skill-foot"><span class="skill-cost">%s</span>%s</div>
                   </div>|}
                 node_cls info.tier info.name tag_html info.description cost_str foot_right))
          branch_skills;
        Buffer.add_string sb {|</div>|}
      in
      render_branch "Propulsion" Propulsion;
      render_branch "Systems" Systems;
      render_branch "Armament" Armament;
      Buffer.add_string sb {|</div></div></div>|};
      skills_element##.innerHTML := Js.string (Buffer.contents sb)
    end
    else begin
      skills_element##.classList##add (Js.string "hidden");
      skills_element##.innerHTML := Js.string ""
    end;

    (* 5. Bottom Dock: Center/Zoom + Unlocked Active Skills + END TURN *)
    let toast_element = require_element "hud-toast" in
    toast_element##.classList##add (Js.string "hidden");

    let active_skills_buf = Buffer.create 1 in

    let dock_element = require_element "hud-dock" in
    dock_element##.innerHTML :=
      Js.string
        (Printf.sprintf
           {|<div class="dock-left">
               <button class="dock-btn" data-action="center-ship" title="Center Flagship" aria-label="Center Flagship">%s</button>
               <button class="dock-btn" data-action="zoom-out" title="Zoom Out" aria-label="Zoom Out">%s</button>
               <button class="dock-btn" data-action="zoom-in" title="Zoom In" aria-label="Zoom In">%s</button>
               <div class="skill-bar">%s</div>
             </div>
             <button class="end-turn-btn %s" data-action="end-turn">%s</button>|}
           svg_target
           svg_minus
           svg_plus
           (Buffer.contents active_skills_buf)
           (if player.actions_left = 0 then "pulse" else "")
           (if player.actions_left = 0 then "END TURN " ^ svg_check_sm else "END TURN"))
  and handle_hud_action action_name =
    let game_state = !game_state_ref in
    let player = player_ship game_state in
    let refresh_all () =
      render_hud ();
      render_frame ();
      check_game_over_sound ()
    in
    match action_name with
    | "end-turn" ->
      let had_coronation = game_state.coronation <> None in
      end_turn_had_coronation := had_coronation;
      let finished = Game_state.begin_end_turn ~interactive:true game_state in
      drain_pending_battles ();
      drain_pending_callouts ();
      if finished then begin
        after_ai_phase_finished had_coronation;
        refresh_all ()
      end
      else
        start_pending_ai_battle ()
    | "refuel" ->
      let did_refuel =
        refuel_ship game_state player ~free_action:false ~yield_multiplier:1.0
      in
      if did_refuel then Audio.sfx_refuel ();
      drain_pending_siphons ();
      drain_pending_callouts ();
      refresh_all ()
    | "harvest" ->
      let did_harvest =
        harvest_sector game_state player ~free_action:false ~yield_multiplier:1.0
      in
      if did_harvest then Audio.sfx_harvest ();
      drain_pending_siphons ();
      drain_pending_callouts ();
      refresh_all ()
    | "close-modals" ->
      show_skills_modal := false;
      show_guide := false;
      show_hotkeys := false;
      show_tactical_log := false;
      show_options_menu := false;
      respec_armed := false;
      refresh_all ()
    | "tree-tab-propulsion" ->
      active_tree_tab := Propulsion;
      refresh_all ()
    | "tree-tab-systems" ->
      active_tree_tab := Systems;
      refresh_all ()
    | "tree-tab-armament" ->
      active_tree_tab := Armament;
      refresh_all ()
    | "claim-crown" ->
      let did_claim = claim_crown game_state player in
      if did_claim then Audio.sfx_coronation_start ();
      refresh_all ()
    | "toggle-fog" ->
      game_state.reveal_all_fog <- not game_state.reveal_all_fog;
      show_options_menu := false;
      refresh_all ()
    | "toggle-log" ->
      show_tactical_log := not !show_tactical_log;
      if !show_tactical_log then (show_guide := false; show_hotkeys := false; show_skills_modal := false; show_options_menu := false);
      refresh_all ()
    | "toggle-guide" ->
      show_guide := not !show_guide;
      if !show_guide then (show_tactical_log := false; show_hotkeys := false; show_skills_modal := false; show_options_menu := false);
      refresh_all ()
    | "toggle-hotkeys" ->
      show_hotkeys := not !show_hotkeys;
      if !show_hotkeys then (show_tactical_log := false; show_guide := false; show_skills_modal := false; show_options_menu := false);
      refresh_all ()
    | "toggle-skills" ->
      show_skills_modal := not !show_skills_modal;
      if not !show_skills_modal then respec_armed := false;
      if !show_skills_modal then (show_tactical_log := false; show_guide := false; show_hotkeys := false; show_options_menu := false);
      refresh_all ()
    | "arm-respec" ->
      respec_armed := true;
      refresh_all ()
    | "confirm-respec" ->
      respec_armed := false;
      if respec_skills game_state player then Audio.sfx_evolve ();
      refresh_all ()
    | "toggle-options" ->
      show_options_menu := not !show_options_menu;
      if !show_options_menu then (show_tactical_log := false; show_guide := false; show_hotkeys := false; show_skills_modal := false);
      refresh_all ()
    | "toggle-audio" ->
      ignore (Audio.toggle ());
      refresh_all ()
    | "start-game" ->
      Audio.start ();
      Audio.sfx_start ();
      respec_armed := false;
      game_state_ref :=
        Game_state.create ~radius:!selected_map_radius ~seed:(current_time_seed ())
          ~difficulty:!selected_difficulty ();
      in_start_menu := false;
      dismissed_end_overlay := false;
      game_over_announced := false;
      last_selected_coord := None;
      show_options_menu := false;
      show_skills_modal := false;
      show_guide := false;
      show_hotkeys := false;
      center_camera_on ~instant:true (player_ship !game_state_ref).coord;
      refresh_all ()
    | "set-size-5" ->
      selected_map_radius := 5;
      refresh_all ()
    | "set-size-6" ->
      selected_map_radius := 6;
      refresh_all ()
    | "set-size-7" ->
      selected_map_radius := 7;
      refresh_all ()
    | "set-difficulty-cadet" ->
      selected_difficulty := Difficulty.Cadet;
      refresh_all ()
    | "set-difficulty-captain" ->
      selected_difficulty := Difficulty.Captain;
      refresh_all ()
    | "set-difficulty-admiral" ->
      selected_difficulty := Difficulty.Admiral;
      refresh_all ()
    | "open-menu" ->
      in_start_menu := true;
      show_options_menu := false;
      show_skills_modal := false;
      show_tactical_log := false;
      show_guide := false;
      show_hotkeys := false;
      refresh_all ()
    | "dismiss-end" ->
      dismissed_end_overlay := true;
      refresh_all ()
    | "show-end-screen" ->
      dismissed_end_overlay := false;
      refresh_all ()
    | "new-map" ->
      Audio.start ();
      Audio.sfx_start ();
      game_state_ref :=
        Game_state.create ~radius:!selected_map_radius ~seed:(current_time_seed ())
          ~difficulty:!selected_difficulty ();
      in_start_menu := false;
      dismissed_end_overlay := false;
      game_over_announced := false;
      last_selected_coord := None;
      show_options_menu := false;
      show_skills_modal := false;
      show_hotkeys := false;
      center_camera_on ~instant:true (player_ship !game_state_ref).coord;
      refresh_all ()
    | "close-inspector" ->
      select_hex game_state None;
      refresh_all ()
    | "show-inspector" ->
      let target_coord =
        match !last_selected_coord with
        | Some coord when get_sector game_state coord <> None -> coord
        | _ -> player.coord
      in
      select_hex game_state (Some target_coord);
      refresh_all ()
    | "center-ship" ->
      center_camera_on player.coord;
      select_hex game_state (Some player.coord);
      refresh_all ()
    | "zoom-in" ->
      camera.target_zoom <- clamp_float (camera.target_zoom *. 1.22) 0.10 1.40;
      render_frame ()
    | "zoom-out" ->
      camera.target_zoom <- clamp_float (camera.target_zoom *. 0.82) 0.10 1.40;
      render_frame ()
    | other ->
      if String.length other > 13 && String.sub other 0 13 = "toggle-equip-" then begin
        let code = String.sub other 13 (String.length other - 13) in
        match skill_of_code code with
        | Some skill ->
          ignore (toggle_equip_active player skill);
          refresh_all ()
        | None -> ()
      end
      else if String.length other > 7 && String.sub other 0 7 = "unlock-" then begin
        let code = String.sub other 7 (String.length other - 7) in
        match skill_of_code code with
        | Some skill ->
          let did_unlock = unlock_skill game_state player skill in
          if did_unlock then Audio.sfx_evolve ();
          refresh_all ()
        | None -> ()
      end
      else if String.length other > 4 && String.sub other 0 4 = "use-" then begin
        let code = String.sub other 4 (String.length other - 4) in
        match skill_of_code code with
        | Some skill ->
          let did_activate = activate_skill game_state player skill in
          if did_activate then begin
            match skill with
            | WarpSurge -> Audio.sfx_warp ()
            | OverclockHarvester -> Audio.sfx_overclock ()
            | NaniteRepair -> Audio.sfx_repair ()
            | NovaSalvo -> Audio.sfx_nova ()
            | _ -> ()
          end;
          drain_pending_siphons ();
          drain_pending_callouts ();
          refresh_all ()
        | None -> ()
      end
  in

  let handle_battle_sfx (ev : Battle.event) =
    match ev with
    | Battle.TurretShot (_, ratio) ->
      if ratio > 0.0 then Audio.sfx_charge_shot ()
      else Audio.sfx_auto ~enemy:false ()
    | Battle.ChargeFizzled _ -> Audio.sfx_fizzle ()
    | Battle.AbilityUsed (_, name) ->
      (match name with
       | "Shield" -> Audio.sfx_shield ()
       | "Warp Surge" -> Audio.sfx_warp ()
       | "Overclock" -> Audio.sfx_overclock ()
       | "Nanite Repair" -> Audio.sfx_repair ()
       | "Nova Salvo" -> Audio.sfx_nova ()
       | "Slipstream" -> Audio.sfx_slipstream ()
       | "Capacitor Surge" -> Audio.sfx_energy_restore ()
       | "Overcharge" -> Audio.sfx_overclock ()
       | _ -> ())
    | Battle.CastStarted (Battle.Enemy, name, _) ->
      if name <> "Light Shot" then Audio.sfx_cast_warn ()
    | Battle.CastInterrupted _ -> Audio.sfx_interrupt ()
    | Battle.DamageDealt (_, _, crit) -> Audio.sfx_hit ~crit ()
    | Battle.EvadeTriggered _ -> Audio.sfx_evade ()
    | Battle.PerfectEvade _ -> Audio.sfx_perfect_evade ()
    | Battle.PhaseChanged _ -> Audio.sfx_coronation_start ()
    | Battle.ShipDestroyed Battle.Enemy ->
      Audio.sfx_explosion ~delay:0.05 ();
      Audio.sfx_battle_win ()
    | Battle.ShipDestroyed Battle.Player ->
      Audio.sfx_defeat ();
      game_over_announced := true
    | Battle.CastStarted _ | Battle.ShieldBlocked _
    | Battle.HealDone _ | Battle.ShieldGained _ | Battle.EnergyRestored _
    | Battle.ImmuneTriggered _ | Battle.BattleEnded _ -> ()
  in

  let finish_battle () =
    match !battle_ref with
    | None -> ()
    | Some battle ->
      let gs = !game_state_ref in
      let player_won = battle.Battle.outcome = Battle.PlayerWon in
      let attacker_is_player = battle.Battle.player_is_attacker in
      let attacker_id = if attacker_is_player then 0 else battle.enemy.ship_id in
      let defender_id = if attacker_is_player then battle.enemy.ship_id else 0 in
      let attacker = if attacker_is_player then battle.player else battle.enemy in
      let defender = if attacker_is_player then battle.enemy else battle.player in
      let attacker_won = if attacker_is_player then player_won else not player_won in
      Game_state.apply_battle_result gs ~attacker_id ~defender_id ~attacker_won
        ~attacker_hull:(Battle.map_hull_from_battle attacker.hull)
        ~defender_hull:(Battle.map_hull_from_battle defender.hull)
        ~attacker_destroyed:(not attacker_won)
        ~defender_destroyed:attacker_won;
      let from_ai = !battle_from_ai_turn in
      if from_ai then gs.pending_battle <- None;
      battle_ref := None;
      hud_root_element##.classList##remove (Js.string "hidden");
      let p = player_ship gs in
      if (not from_ai) && p.alive then Game_state.select_hex gs (Some p.coord);
      if from_ai && p.alive && gs.winner_id = -1 then begin
        let finished = Game_state.advance_ai_queue ~interactive:true gs in
        drain_pending_battles ();
        drain_pending_callouts ();
        if finished then begin
          after_ai_phase_finished !end_turn_had_coronation;
          render_hud ();
          render_frame ();
          check_game_over_sound ()
        end
        else begin
          render_hud ();
          render_frame ();
          start_pending_ai_battle ()
        end
      end
      else begin
        render_hud ();
        render_frame ();
        check_game_over_sound ()
      end
  in

  (* Delegated HUD click handler *)
  let on_hud_click (event : Dom_html.mouseEvent Js.t) =
    let rec find_data_action (node_option : Dom.node Js.t Js.opt) =
      match Js.Opt.to_option node_option with
      | None -> None
      | Some node ->
        (match Dom_html.CoerceTo.element (Js.Unsafe.coerce node) |> Js.Opt.to_option with
         | Some element ->
           (match element##getAttribute (Js.string "data-action") |> Js.Opt.to_option with
            | Some action_value -> Some (Js.to_string action_value)
            | None -> find_data_action element##.parentNode)
         | None -> find_data_action node##.parentNode)
    in
    (match find_data_action (Js.Opt.map event##.target (fun target -> (target :> Dom.node Js.t))) with
     | Some action_name ->
       Dom.preventDefault event;
       Dom_html.stopPropagation event;
       handle_hud_action action_name
     | None -> ());
    Js._true
  in
  ignore
    (Dom_html.addEventListener
       (require_element "hud-root")
       Dom_html.Event.click
       (Dom_html.handler on_hud_click)
       Js._false);

  (* Canvas coordinate helper: always convert viewport clientX/clientY to canvas-local coords *)
  let canvas_local_point client_x client_y =
    let bounds = canvas##getBoundingClientRect in
    ( client_x -. Js.float_of_number bounds##.left
    , client_y -. Js.float_of_number bounds##.top )
  in

  (* Tap / Click on hex map *)
  let handle_map_tap client_x client_y =
    match !battle_ref with
    | Some battle ->
      let screen_x, screen_y = canvas_local_point client_x client_y in
      let count = List.length battle.Battle.player_abilities in
      (match
         Battle_renderer.hit_test_attack_button ~viewport_width:!viewport_width
           ~viewport_height:!viewport_height ~count screen_x screen_y
       with
       | Some `Light -> ignore (Battle.press_light battle)
       | Some `Charge -> ()
       | None ->
         (match
            Battle_renderer.hit_test_slot ~viewport_width:!viewport_width
              ~viewport_height:!viewport_height ~count screen_x screen_y
          with
          | Some index -> ignore (Battle.use_slot battle index)
          | None -> ()))
    | None ->
      if !in_start_menu || is_any_modal_open () then ()
      else begin
        let game_state = !game_state_ref in
        let player = player_ship game_state in
        let screen_x, screen_y = canvas_local_point client_x client_y in
        let began_battle = ref false in
        (match pick_hex game_state camera animations screen_x screen_y !viewport_width !viewport_height with
         | Some tapped_coord ->
           if CoordSet.mem tapped_coord game_state.reachable_hexes then begin
             let target_ship = ship_at_coord game_state tapped_coord in
             match target_ship with
             | Some target when target.id <> 0 && (target.id = -1 || target.id > 0) ->
               if player.actions_left > 0 then begin
                 player.actions_left <- player.actions_left - 1;
                 start_battle ~player_ship:player ~enemy_ship:target
                   ~player_is_attacker:true ~from_ai_turn:false;
                 began_battle := true
               end
             | _ ->
               let origin_coord = player.coord in
               let had_enemy =
                 match target_ship with
                 | Some other when other.id <> 0 -> true
                 | _ -> false
               in
               let had_anomaly =
                 match get_sector game_state tapped_coord with
                 | Some sector -> sector.has_anomaly
                 | None -> false
               in
               let did_act = move_or_attack_ship game_state player tapped_coord in
               if did_act then begin
                 drain_pending_battles ();
                 drain_pending_siphons ();
                 drain_pending_callouts ();
                 if not had_enemy && player.coord = tapped_coord then begin
                   Audio.sfx_move ();
                   if had_anomaly then Audio.sfx_anomaly ()
                 end;
                 if not had_enemy then
                   animations.active_flights <-
                     { origin_coord
                     ; target_coord = tapped_coord
                     ; start_time = !latest_time_seconds
                     ; duration = 0.46
                     ; ship_id = player.id
                     ; ship_rgb = player.color_rgb
                     ; unlocked_skills = player.unlocked_skills
                     ; facing_left = player.facing_left
                     ; facing_angle = player.facing_angle
                     ; facing_heading = player.facing_heading
                     }
                     :: animations.active_flights
               end
           end
           else select_hex game_state (Some tapped_coord)
         | None -> select_hex game_state None);
        if not !began_battle then begin
          render_hud ();
          render_frame ();
          check_game_over_sound ()
        end
      end
  in

  (* Mouse controls *)
  let is_mouse_down = ref false in
  let did_mouse_drag = ref false in
  let mouse_start_x = ref 0.0 in
  let mouse_start_y = ref 0.0 in
  let mouse_last_x = ref 0.0 in
  let mouse_last_y = ref 0.0 in

  ignore
    (Dom_html.addEventListener canvas Dom_html.Event.mousedown
       (Dom_html.handler (fun event ->
            let pointer_x = Js.float_of_number event##.clientX in
            let pointer_y = Js.float_of_number event##.clientY in
            (match !battle_ref with
             | Some battle ->
               let lx, ly = canvas_local_point pointer_x pointer_y in
               let count = List.length battle.Battle.player_abilities in
               let on_charge =
                 match
                   Battle_renderer.hit_test_attack_button
                     ~viewport_width:!viewport_width ~viewport_height:!viewport_height
                     ~count lx ly
                 with
                 | Some `Charge -> true
                 | _ -> false
               in
               if on_charge then begin
                 ignore (Battle.start_charge battle);
                 charge_mouse_holding := true;
                 is_mouse_down := false
               end
               else begin
                 is_mouse_down := true;
                 did_mouse_drag := false;
                 mouse_start_x := pointer_x;
                 mouse_start_y := pointer_y;
                 mouse_last_x := pointer_x;
                 mouse_last_y := pointer_y
               end
             | None ->
               is_mouse_down := true;
               did_mouse_drag := false;
               mouse_start_x := pointer_x;
               mouse_start_y := pointer_y;
               mouse_last_x := pointer_x;
               mouse_last_y := pointer_y);
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener window Dom_html.Event.mousemove
       (Dom_html.handler (fun event ->
            let pointer_x = Js.float_of_number event##.clientX in
            let pointer_y = Js.float_of_number event##.clientY in
            (if !battle_ref <> None then hovered_hex := None
             else if !is_mouse_down then begin
               let delta_x = pointer_x -. !mouse_last_x in
               let delta_y = pointer_y -. !mouse_last_y in
               if hypot (pointer_x -. !mouse_start_x) (pointer_y -. !mouse_start_y) > 6.0
               then did_mouse_drag := true;
               if !did_mouse_drag then begin
                 camera.x <- camera.x -. (delta_x /. camera.zoom);
                 camera.y <- camera.y -. (delta_y /. camera.zoom);
                 camera.target_x <- camera.x;
                 camera.target_y <- camera.y
               end;
               mouse_last_x := pointer_x;
               mouse_last_y := pointer_y
             end
             else if !in_start_menu || is_any_modal_open () then
               hovered_hex := None
             else begin
               let local_x, local_y = canvas_local_point pointer_x pointer_y in
               hovered_hex :=
                 pick_hex !game_state_ref camera animations local_x local_y
                   !viewport_width !viewport_height
             end);
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener window Dom_html.Event.mouseup
       (Dom_html.handler (fun event ->
            (match !battle_ref with
             | Some battle ->
               if !charge_mouse_holding then begin
                 ignore (Battle.release_charge battle);
                 charge_mouse_holding := false;
                 is_mouse_down := false
               end
               else if !is_mouse_down then begin
                 is_mouse_down := false;
                 if not !did_mouse_drag then
                   handle_map_tap
                     (Js.float_of_number event##.clientX)
                     (Js.float_of_number event##.clientY)
               end
             | None ->
               if !is_mouse_down then begin
                 is_mouse_down := false;
                 if not !did_mouse_drag then
                   handle_map_tap
                     (Js.float_of_number event##.clientX)
                     (Js.float_of_number event##.clientY)
               end);
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener canvas Dom_html.Event.wheel
       (Dom_html.handler (fun event ->
            Dom.preventDefault event;
            let wheel_delta_y = Js.float_of_number event##.deltaY in
            (if !battle_ref = None then begin
               let zoom_factor = if wheel_delta_y < 0.0 then 1.12 else 0.89 in
               let cursor_x, cursor_y =
                 canvas_local_point
                   (Js.float_of_number event##.clientX)
                   (Js.float_of_number event##.clientY)
               in
               let world_before_x, world_before_y =
                 screen_to_world camera cursor_x cursor_y !viewport_width !viewport_height
               in
               camera.zoom <- clamp_float (camera.zoom *. zoom_factor) 0.10 1.40;
               let world_after_x, world_after_y =
                 screen_to_world camera cursor_x cursor_y !viewport_width !viewport_height
               in
               camera.x <- camera.x +. (world_before_x -. world_after_x);
               camera.y <- camera.y +. (world_before_y -. world_after_y);
               camera.target_x <- camera.x;
               camera.target_y <- camera.y;
               camera.target_zoom <- camera.zoom
             end);
            Js._false))
       Js._false);

  (* Touch controls (iPhone / iPad: 1-finger tap/pan, 2-finger pinch-zoom) *)
  let touch_gesture_mode = ref `None in
  let did_touch_drag = ref false in
  let touch_start_x = ref 0.0 in
  let touch_start_y = ref 0.0 in
  let touch_last_x = ref 0.0 in
  let touch_last_y = ref 0.0 in
  let previous_pinch_distance = ref 0.0 in
  let previous_pinch_mid_x = ref 0.0 in
  let previous_pinch_mid_y = ref 0.0 in

  let touch_point (event : Dom_html.touchEvent Js.t) finger_index =
    match Js.Optdef.to_option (event##.touches##item finger_index) with
    | Some touch ->
      (Js.float_of_number touch##.clientX, Js.float_of_number touch##.clientY)
    | None -> (0.0, 0.0)
  in

  ignore
    (Dom_html.addEventListener canvas Dom_html.Event.touchstart
       (Dom_html.handler (fun event ->
            Dom.preventDefault event;
            let finger_count = event##.touches##.length in
            if finger_count = 1 then begin
              let finger_x, finger_y = touch_point event 0 in
              touch_gesture_mode := `One;
              did_touch_drag := false;
              touch_start_x := finger_x;
              touch_start_y := finger_y;
              touch_last_x := finger_x;
              touch_last_y := finger_y;
              (match !battle_ref with
               | Some battle ->
                 let lx, ly = canvas_local_point finger_x finger_y in
                 let count = List.length battle.Battle.player_abilities in
                 (match
                    Battle_renderer.hit_test_attack_button
                      ~viewport_width:!viewport_width ~viewport_height:!viewport_height
                      ~count lx ly
                  with
                  | Some `Charge ->
                    ignore (Battle.start_charge battle);
                    charge_touch_holding := true
                  | _ -> ())
               | None -> ())
            end
            else if finger_count >= 2 then begin
              let first_x, first_y = touch_point event 0 in
              let second_x, second_y = touch_point event 1 in
              touch_gesture_mode := `Pinch;
              did_touch_drag := true;
              previous_pinch_distance :=
                max 1.0 (hypot (second_x -. first_x) (second_y -. first_y));
              previous_pinch_mid_x := (first_x +. second_x) *. 0.5;
              previous_pinch_mid_y := (first_y +. second_y) *. 0.5
            end;
            Js._false))
       Js._false);

  ignore
    (Dom_html.addEventListener canvas Dom_html.Event.touchmove
       (Dom_html.handler (fun event ->
            Dom.preventDefault event;
            let finger_count = event##.touches##.length in
            if !battle_ref = None then (
            if finger_count = 1 && !touch_gesture_mode = `One then begin
              let finger_x, finger_y = touch_point event 0 in
              if hypot (finger_x -. !touch_start_x) (finger_y -. !touch_start_y) > 10.0
              then did_touch_drag := true;
              if !did_touch_drag then begin
                camera.x <- camera.x -. ((finger_x -. !touch_last_x) /. camera.zoom);
                camera.y <- camera.y -. ((finger_y -. !touch_last_y) /. camera.zoom);
                camera.target_x <- camera.x;
                camera.target_y <- camera.y
              end;
              touch_last_x := finger_x;
              touch_last_y := finger_y
            end
            else if finger_count >= 2 then begin
              let first_x, first_y = touch_point event 0 in
              let second_x, second_y = touch_point event 1 in
              let current_distance =
                max 1.0 (hypot (second_x -. first_x) (second_y -. first_y))
              in
              let midpoint_x = (first_x +. second_x) *. 0.5 in
              let midpoint_y = (first_y +. second_y) *. 0.5 in
              if !touch_gesture_mode <> `Pinch then begin
                touch_gesture_mode := `Pinch;
                did_touch_drag := true;
                previous_pinch_distance := current_distance;
                previous_pinch_mid_x := midpoint_x;
                previous_pinch_mid_y := midpoint_y
              end
              else begin
                let world_before_x, world_before_y =
                  screen_to_world camera !previous_pinch_mid_x !previous_pinch_mid_y
                    !viewport_width !viewport_height
                in
                let zoom_scale = current_distance /. !previous_pinch_distance in
                camera.zoom <- clamp_float (camera.zoom *. zoom_scale) 0.10 1.40;
                let world_after_x, world_after_y =
                  screen_to_world camera midpoint_x midpoint_y !viewport_width !viewport_height
                in
                camera.x <- camera.x +. (world_before_x -. world_after_x);
                camera.y <- camera.y +. (world_before_y -. world_after_y);
                camera.target_x <- camera.x;
                camera.target_y <- camera.y;
                camera.target_zoom <- camera.zoom;
                previous_pinch_distance := current_distance;
                previous_pinch_mid_x := midpoint_x;
                previous_pinch_mid_y := midpoint_y
              end
            end);
            Js._false))
       Js._false);

  ignore
    (Dom_html.addEventListener canvas Dom_html.Event.touchend
       (Dom_html.handler (fun event ->
            Dom.preventDefault event;
            let remaining_fingers = event##.touches##.length in
            if !charge_touch_holding then begin
              (match !battle_ref with
               | Some battle -> ignore (Battle.release_charge battle)
               | None -> ());
              charge_touch_holding := false;
              touch_gesture_mode := `None
            end
            else if remaining_fingers = 0 then begin
              if !touch_gesture_mode = `One && not !did_touch_drag then
                handle_map_tap !touch_start_x !touch_start_y;
              touch_gesture_mode := `None
            end
            else if remaining_fingers = 1 then begin
              let finger_x, finger_y = touch_point event 0 in
              touch_gesture_mode := `One;
              did_touch_drag := true;
              touch_last_x := finger_x;
              touch_last_y := finger_y
            end;
            Js._false))
       Js._false);

  (* Keyboard shortcuts *)
  ignore
    (Dom_html.addEventListener window Dom_html.Event.keydown
       (Dom_html.handler (fun event ->
            let key_code =
              Js.Optdef.case event##.code (fun () -> "") Js.to_string
            in
            (match !battle_ref with
             | Some battle ->
               (match key_code with
                | "KeyF" ->
                  ignore (Battle.press_light battle);
                  Dom.preventDefault event
                | "KeyG" ->
                  ignore (Battle.start_charge battle);
                  Dom.preventDefault event
                | "Digit1" | "Numpad1" -> ignore (Battle.use_slot battle 0); Dom.preventDefault event
                | "Digit2" | "Numpad2" -> ignore (Battle.use_slot battle 1); Dom.preventDefault event
                | "Digit3" | "Numpad3" -> ignore (Battle.use_slot battle 2); Dom.preventDefault event
                | "Digit4" | "Numpad4" -> ignore (Battle.use_slot battle 3); Dom.preventDefault event
                | "Digit5" | "Numpad5" -> ignore (Battle.use_slot battle 4); Dom.preventDefault event
                | "Digit6" | "Numpad6" -> ignore (Battle.use_slot battle 5); Dom.preventDefault event
                | "Digit7" | "Numpad7" -> ignore (Battle.use_slot battle 6); Dom.preventDefault event
                | "Digit8" | "Numpad8" -> ignore (Battle.use_slot battle 7); Dom.preventDefault event
                | _ -> ())
             | None ->
               (match key_code with
                | "Space" | "Enter" ->
                  if not (is_any_modal_open ()) then begin
                    Dom.preventDefault event;
                    handle_hud_action "end-turn"
                  end
                | "Escape" ->
                  show_skills_modal := false;
                  show_guide := false;
                  show_hotkeys := false;
                  show_tactical_log := false;
                  show_options_menu := false;
                  handle_hud_action "close-inspector"
                | "KeyH" ->
                  handle_hud_action "toggle-hotkeys"
                | "KeyW" | "ArrowUp" -> camera.target_y <- camera.target_y -. (95.0 /. camera.zoom)
                | "KeyS" | "ArrowDown" -> camera.target_y <- camera.target_y +. (95.0 /. camera.zoom)
                | "KeyA" | "ArrowLeft" -> camera.target_x <- camera.target_x -. (95.0 /. camera.zoom)
                | "KeyD" | "ArrowRight" -> camera.target_x <- camera.target_x +. (95.0 /. camera.zoom)
                | _ -> ()));
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener window Dom_html.Event.keyup
       (Dom_html.handler (fun event ->
            let key_code =
              Js.Optdef.case event##.code (fun () -> "") Js.to_string
            in
            (match !battle_ref with
             | Some battle when key_code = "KeyG" ->
               ignore (Battle.release_charge battle);
               Dom.preventDefault event
             | _ -> ());
            Js._true))
       Js._false);

  ignore
    (Dom_html.addEventListener window Dom_html.Event.resize
       (Dom_html.handler (fun _ ->
            resize_canvas ();
            Js._true))
       Js._false);

  resize_canvas ();
  if !viewport_width < 600.0 then begin
    camera.zoom <- 0.34;
    camera.target_zoom <- 0.34
  end;
  center_camera_on ~instant:true (player_ship !game_state_ref).coord;
  render_hud ();

  let rec animation_loop timestamp_ms =
    latest_time_seconds := Js.float_of_number timestamp_ms *. 0.001;
    if !in_start_menu then begin
      let t = !latest_time_seconds in
      let mx = cos (t *. 0.14) *. 220.0 in
      let my = sin (t *. 0.11) *. 120.0 in
      camera.x <- mx;
      camera.y <- my;
      camera.target_x <- mx;
      camera.target_y <- my
    end;
    (match !battle_ref with
     | Some battle ->
       let now = !latest_time_seconds in
       let dt =
         if !battle_last_time <= 0.0 then 0.016
         else clamp_float (now -. !battle_last_time) 0.001 0.05
       in
       battle_last_time := now;
       Battle.update battle dt;
       let events = Battle.take_events battle in
       List.iter handle_battle_sfx events;
       Battle_renderer.process_events !battle_fx battle events;
       Battle_renderer.prune_fx !battle_fx battle.elapsed;
       render_frame ();
       if
         battle.Battle.outcome <> Battle.Ongoing
         && battle.Battle.elapsed -. battle.Battle.outcome_time > 1.8
         && not !battle_outcome_handled
       then begin
         battle_outcome_handled := true;
         finish_battle ()
       end
     | None -> render_frame ());
    Audio.update ();
    ignore (window##requestAnimationFrame (Js.wrap_callback animation_loop))
  in
  ignore (window##requestAnimationFrame (Js.wrap_callback animation_loop))

let () =
  ignore
    (Dom_html.addEventListener window Dom_html.Event.load
       (Dom_html.handler (fun _ ->
            start_application ();
            Js._true))
       Js._false)
