open Hex

type sector_type =
  | Void
  | StarSystem
  | AsteroidBelt
  | Nebula
  | CoreRing
  | Throne

type visibility =
  | Unexplored
  | Explored
  | Visible

type ship_class =
  | Scout
  | Harvester
  | Frigate
  | Cruiser
  | Dreadnought

type skill_id =
  | IonEfficiency
  | WarpSurge
  | DeepScanner
  | PlasmaSiphon
  | OverclockHarvester
  | NaniteRepair
  | ReinforcedPlating
  | NovaSalvo
  | CoreRailgun
  | Slipstream
  | ReactorTuning
  | CapacitorSurge
  | AuxiliaryCore
  | OverchargeBarrage
  | OverchargedCapacitors

type skill_branch =
  | Propulsion
  | Systems
  | Armament

type skill_info =
  { id : skill_id
  ; branch : skill_branch
  ; tier : int
  ; name : string
  ; description : string
  ; is_active : bool
  ; cooldown_turns : int
  ; cost_metal : int
  ; cost_research : int
  ; cost_crystals : int
  ; prerequisite : skill_id option
  }

type resources =
  { mutable metal : int
  ; mutable fuel : int
  ; mutable research : int
  ; mutable crystals : int
  }

let empty_resources () = { metal = 0; fuel = 0; research = 0; crystals = 0 }

(* Heading (in screen radians) of the unrotated 3/4 isometric ship sprites *)
let ship_nose_angle = 0.52
let default_ship_heading facing_left =
  if facing_left then pi -. ship_nose_angle else ship_nose_angle
let max_facing_bank = 0.70

let copy_resources source =
  { metal = source.metal
  ; fuel = source.fuel
  ; research = source.research
  ; crystals = source.crystals
  }

let resources_is_empty amount =
  amount.metal <= 0 && amount.fuel <= 0 && amount.research <= 0 && amount.crystals <= 0

type flagship =
  { id : int (* 0 = Player, 1..3 = Rival AI, -1 = Throne/Core Guardian *)
  ; name : string
  ; is_ai : bool
  ; color_hex : string
  ; color_rgb : int * int * int
  ; mutable coord : coord
  ; mutable alive : bool
  ; mutable hull : int
  ; mutable max_hull : int
  ; mutable fuel : int
  ; mutable max_fuel : int
  ; mutable actions_left : int
  ; mutable max_actions : int
  ; mutable base_power : float
  ; mutable cargo : resources
  ; mutable unlocked_skills : skill_id list
  ; mutable equipped_actives : skill_id list
  ; mutable cooldowns : (skill_id * int) list
  ; mutable warp_surge_active : bool
  ; mutable nova_salvo_active : bool
  ; mutable facing_left : bool
  ; mutable facing_angle : float
  ; mutable facing_heading : float
  }

type sector =
  { coord : coord
  ; mutable sector_type : sector_type
  ; mutable deposits : resources
  ; mutable max_deposits : resources
  ; mutable has_anomaly : bool
  ; mutable player_visibility : visibility
  }

type log_entry =
  { turn : int
  ; text : string
  ; color : string
  }

type battle_event =
  { attacker_coord : coord
  ; defender_coord : coord
  ; attacker_id : int
  ; defender_id : int
  ; attacker_name : string
  ; defender_name : string
  ; attacker_rgb : int * int * int
  ; defender_rgb : int * int * int
  ; attacker_damage_taken : int
  ; defender_damage_taken : int
  ; attacker_won : bool
  ; attacker_destroyed : bool
  ; defender_destroyed : bool
  }

type floating_callout_event =
  { callout_coord : coord
  ; callout_text : string
  ; callout_rgb : int * int * int
  }

type siphon_event =
  { siphon_coord : coord
  ; siphon_rgb : int * int * int
  }

type coronation =
  { mutable claimant_id : int
  ; mutable turns_left : int
  }

type pending_battle =
  { battle_attacker_id : int
  ; battle_defender_id : int
  }

type t =
  { mutable map_radius : int
  ; mutable turn : int
  ; mutable winner_id : int (* -1 = ongoing, 0 = player, 1..3 = rival *)
  ; mutable reveal_all_fog : bool
  ; difficulty : Difficulty.t
  ; config : Difficulty.config
  ; mutable coronation : coronation option
  ; mutable pending_battle : pending_battle option
  ; mutable ai_queue : int list
  ; mutable ships : flagship list
  ; mutable sectors : sector CoordMap.t
  ; mutable logs : log_entry list
  ; mutable pending_battles : battle_event list
  ; mutable pending_callouts : floating_callout_event list
  ; mutable pending_siphons : siphon_event list
  ; mutable selected_hex : coord option
  ; mutable reachable_hexes : CoordSet.t
  ; mutable random_state : int
  }

let all_skills : skill_info list =
  [ { id = IonEfficiency
    ; branch = Propulsion
    ; tier = 1
    ; name = "Ion Efficiency"
    ; description = "-35% jump fuel, +40 Max Fuel & +15 Max Energy."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 20
    ; cost_research = 20
    ; cost_crystals = 0
    ; prerequisite = None
    }
  ; { id = WarpSurge
    ; branch = Propulsion
    ; tier = 2
    ; name = "Warp Surge"
    ; description = "Battle: 30 energy, 20s CD — 1.5s Phase Shift immunity + next turret shot crit."
    ; is_active = true
    ; cooldown_turns = 20
    ; cost_metal = 30
    ; cost_research = 35
    ; cost_crystals = 0
    ; prerequisite = Some IonEfficiency
    }
  ; { id = DeepScanner
    ; branch = Propulsion
    ; tier = 3
    ; name = "Deep Scanner"
    ; description = "+1 permanent vision, +1 Max Action/turn, +5% crit & +10% energy regen."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 40
    ; cost_research = 50
    ; cost_crystals = 10
    ; prerequisite = Some WarpSurge
    }
  ; { id = PlasmaSiphon
    ; branch = Systems
    ; tier = 1
    ; name = "Plasma Siphon"
    ; description = "+50% Refuel & +45% Harvest yield; turret hits siphon shield."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 20
    ; cost_research = 20
    ; cost_crystals = 0
    ; prerequisite = None
    }
  ; { id = OverclockHarvester
    ; branch = Systems
    ; tier = 2
    ; name = "Overclock Beam"
    ; description = "Battle: 25 energy + 6/s drain, 18s CD — 5s +80% fire rate & faster cooldowns."
    ; is_active = true
    ; cooldown_turns = 18
    ; cost_metal = 35
    ; cost_research = 35
    ; cost_crystals = 0
    ; prerequisite = Some PlasmaSiphon
    }
  ; { id = NaniteRepair
    ; branch = Systems
    ; tier = 3
    ; name = "Nanite Repair"
    ; description = "Battle: 30 energy, 20s CD — heal 25% Hull over 2s & gain 15% Hull shield."
    ; is_active = true
    ; cooldown_turns = 20
    ; cost_metal = 45
    ; cost_research = 45
    ; cost_crystals = 10
    ; prerequisite = Some OverclockHarvester
    }
  ; { id = ReinforcedPlating
    ; branch = Armament
    ; tier = 1
    ; name = "Alloy Plating"
    ; description = "+40 Max Hull, +40% Weapon Power & 10% battle damage reduction."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 30
    ; cost_research = 20
    ; cost_crystals = 0
    ; prerequisite = None
    }
  ; { id = NovaSalvo
    ; branch = Armament
    ; tier = 2
    ; name = "Nova Salvo"
    ; description = "Battle: 25 energy, 12s CD — devastating Nova Salvo strike."
    ; is_active = true
    ; cooldown_turns = 12
    ; cost_metal = 35
    ; cost_research = 40
    ; cost_crystals = 0
    ; prerequisite = Some ReinforcedPlating
    }
  ; { id = CoreRailgun
    ; branch = Armament
    ; tier = 3
    ; name = "Core Railgun"
    ; description = "+65% Weapon Power, Mk.III Dreadnought hull & +15% battle ability damage."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 55
    ; cost_research = 55
    ; cost_crystals = 18
    ; prerequisite = Some NovaSalvo
    }
  ; { id = Slipstream
    ; branch = Propulsion
    ; tier = 4
    ; name = "Slipstream"
    ; description = "Battle: 25 energy, 14s CD — 4s cheaper turrets, faster charge/recovery & -20% skill costs."
    ; is_active = true
    ; cooldown_turns = 14
    ; cost_metal = 45
    ; cost_research = 45
    ; cost_crystals = 10
    ; prerequisite = Some DeepScanner
    }
  ; { id = ReactorTuning
    ; branch = Propulsion
    ; tier = 5
    ; name = "Reactor Tuning"
    ; description = "+25 Max Energy, +20% energy regen & -0.20s regen delay."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 60
    ; cost_research = 55
    ; cost_crystals = 18
    ; prerequisite = Some Slipstream
    }
  ; { id = CapacitorSurge
    ; branch = Systems
    ; tier = 4
    ; name = "Capacitor Surge"
    ; description = "Battle: 10 energy, 20s CD — restore 40 energy & gain 10% Hull shield."
    ; is_active = true
    ; cooldown_turns = 20
    ; cost_metal = 45
    ; cost_research = 45
    ; cost_crystals = 10
    ; prerequisite = Some NaniteRepair
    }
  ; { id = AuxiliaryCore
    ; branch = Systems
    ; tier = 5
    ; name = "Auxiliary Core"
    ; description = "+25 Max Energy, +20% energy regen & Shield costs 15% less."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 60
    ; cost_research = 55
    ; cost_crystals = 18
    ; prerequisite = Some CapacitorSurge
    }
  ; { id = OverchargeBarrage
    ; branch = Armament
    ; tier = 4
    ; name = "Overcharge Barrage"
    ; description = "Battle: 30 energy, 14s CD — next 3 turret shots +50% damage & guaranteed crits."
    ; is_active = true
    ; cooldown_turns = 14
    ; cost_metal = 45
    ; cost_research = 45
    ; cost_crystals = 10
    ; prerequisite = Some CoreRailgun
    }
  ; { id = OverchargedCapacitors
    ; branch = Armament
    ; tier = 5
    ; name = "Overcharged Capacitors"
    ; description = "+20 Max Energy, +10% energy regen & +15% turret damage."
    ; is_active = false
    ; cooldown_turns = 0
    ; cost_metal = 60
    ; cost_research = 55
    ; cost_crystals = 18
    ; prerequisite = Some OverchargeBarrage
    }
  ]

let skill_info_of_id target_id =
  List.find (fun (info : skill_info) -> info.id = target_id) all_skills

let is_active_skill_id = function
  | WarpSurge | OverclockHarvester | NaniteRepair | NovaSalvo
  | Slipstream | CapacitorSurge | OverchargeBarrage -> true
  | _ -> false

let max_equipped_actives = 5
let max_skill_nodes = 9
let respec_cost_metal = 30
let respec_cost_research = 20

let sector_type_name = function
  | Void -> "Deep Void"
  | StarSystem -> "Star System"
  | AsteroidBelt -> "Asteroid Belt"
  | Nebula -> "Nebula"
  | CoreRing -> "Core Ring"
  | Throne -> "Galactic Throne"

let has_skill (ship : flagship) target_skill =
  List.mem target_skill ship.unlocked_skills

let skill_cooldown_left (ship : flagship) target_skill =
  match List.assoc_opt target_skill ship.cooldowns with
  | Some turns -> turns
  | None -> 0

let ship_jump_fuel_cost (ship : flagship) =
  if has_skill ship IonEfficiency then 5 else 8

let ship_vision_radius (ship : flagship) =
  let base_vision = 2 in
  let scanner_bonus = if has_skill ship DeepScanner then 1 else 0 in
  let warp_bonus = if ship.warp_surge_active then 2 else 0 in
  base_vision + scanner_bonus + warp_bonus

let ship_effective_power (ship : flagship) =
  let plating_mult = if has_skill ship ReinforcedPlating then 1.40 else 1.0 in
  let railgun_mult = if has_skill ship CoreRailgun then 1.65 else 1.0 in
  let nova_mult = if ship.nova_salvo_active then 1.85 else 1.0 in
  ship.base_power *. plating_mult *. railgun_mult *. nova_mult

let ship_tier_number (ship : flagship) =
  let skill_count = List.length ship.unlocked_skills in
  if has_skill ship CoreRailgun || skill_count >= 5 then 3
  else if has_skill ship ReinforcedPlating || has_skill ship PlasmaSiphon || skill_count >= 2 then 2
  else 1

let ship_display_title (ship : flagship) =
  if ship.id = 0 then
    match ship_tier_number ship with
    | 3 -> "Mk.III Crownbreaker"
    | 2 -> "Mk.II Vanguard Cruiser"
    | _ -> "Mk.I Vanguard Corvette"
  else ship.name

let estimate_combat_damage (attacker : flagship) (defender : flagship) =
  let att_power = ship_effective_power attacker in
  let def_power = ship_effective_power defender in
  let def_damage = max 12 (int_of_float (Float.round (att_power *. 1.8))) in
  let att_damage =
    if attacker.nova_salvo_active && att_power > def_power *. 1.3 then 0
    else max 6 (int_of_float (Float.round (def_power *. 1.15)))
  in
  let will_destroy = defender.hull - def_damage <= 0 in
  let actual_att_dmg = if will_destroy then att_damage / 2 else att_damage in
  (actual_att_dmg, def_damage, will_destroy)

let ship_chassis_class (ship : flagship) =
  if has_skill ship CoreRailgun then Dreadnought
  else if has_skill ship ReinforcedPlating || List.length ship.unlocked_skills >= 4 then Cruiser
  else if has_skill ship PlasmaSiphon && not (has_skill ship ReinforcedPlating) then Harvester
  else if List.length ship.unlocked_skills >= 1 then Frigate
  else Scout

let sector_has_initial_deposits sector = not (resources_is_empty sector.max_deposits)

let sector_is_depleted sector =
  sector_has_initial_deposits sector && resources_is_empty sector.deposits

let sector_deposit_ratio sector =
  let max_total =
    sector.max_deposits.metal + sector.max_deposits.fuel
    + sector.max_deposits.research + sector.max_deposits.crystals
  in
  if max_total <= 0 then 0.0
  else
    let current_total =
      sector.deposits.metal + sector.deposits.fuel + sector.deposits.research
      + sector.deposits.crystals
    in
    float_of_int current_total /. float_of_int max_total

let next_random game_state =
  let value = game_state.random_state in
  let value = value lxor ((value lsl 13) land 0x3fffffff) in
  let value = value lxor (value lsr 17) in
  let value = value lxor ((value lsl 5) land 0x3fffffff) in
  let value = if value = 0 then 1337 else value land 0x3fffffff in
  game_state.random_state <- value;
  value

let random_in_range game_state minimum maximum =
  if maximum <= minimum then minimum
  else minimum + (next_random game_state mod (maximum - minimum + 1))

let log_message game_state ?(color = "#c8e0ff") text =
  let entry = { turn = game_state.turn; text; color } in
  let updated_logs = entry :: game_state.logs in
  let rec take count items =
    if count <= 0 then []
    else match items with [] -> [] | head :: tail -> head :: take (count - 1) tail
  in
  game_state.logs <- take 60 updated_logs

let get_sector game_state coord = CoordMap.find_opt coord game_state.sectors

let player_ship game_state =
  List.find (fun (ship : flagship) -> ship.id = 0) game_state.ships

let ship_at_coord game_state coord =
  List.find_opt (fun (ship : flagship) -> ship.alive && ship.coord = coord) game_state.ships

let recompute_player_visibility game_state =
  CoordMap.iter
    (fun _ sector ->
      if sector.player_visibility = Visible then sector.player_visibility <- Explored)
    game_state.sectors;
  let player = player_ship game_state in
  if player.alive then begin
    let vision = ship_vision_radius player in
    CoordMap.iter
      (fun coord sector ->
        if distance player.coord coord <= vision then
          sector.player_visibility <- Visible)
      game_state.sectors
  end;
  match get_sector game_state { q = 0; r = 0 } with
  | Some throne when throne.player_visibility = Unexplored ->
    throne.player_visibility <- Explored
  | _ -> ()

let recompute_reachable game_state =
  game_state.reachable_hexes <- CoordSet.empty;
  let player = player_ship game_state in
  if player.alive && player.actions_left > 0 && game_state.winner_id = -1 then begin
    let jump_cost = ship_jump_fuel_cost player in
    let reachable = ref CoordSet.empty in
    List.iter
      (fun neighbor_coord ->
        if CoordMap.mem neighbor_coord game_state.sectors then begin
          (* Can move if we have fuel OR emergency limp with >10 hull; can always attack adjacent enemy *)
          let has_enemy =
            match ship_at_coord game_state neighbor_coord with
            | Some other when other.id <> 0 -> true
            | _ -> false
          in
          if has_enemy || player.fuel >= jump_cost || player.hull > 12 then
            reachable := CoordSet.add neighbor_coord !reachable
        end)
      (neighbors player.coord);
    game_state.reachable_hexes <- !reachable
  end

let select_hex game_state coord_option =
  game_state.selected_hex <- coord_option;
  recompute_reachable game_state

let create ?(radius = 6) ?(seed = 0) ?(difficulty = Difficulty.Captain) () =
  let clamped_radius = max 4 (min 8 radius) in
  let initial_seed = if seed <> 0 then seed land 0x3fffffff else 0x1a2b3c4d in
  let cfg = Difficulty.config_of difficulty in
  let rim = clamped_radius - 1 in
  let player_start = { q = -rim; r = rim } in
  let player =
    { id = 0
    ; name = "Vanguard I"
    ; is_ai = false
    ; color_hex = "#6ec8e8"
    ; color_rgb = (110, 200, 232)
    ; coord = player_start
    ; alive = true
    ; hull = cfg.player_hull
    ; max_hull = cfg.player_hull
    ; fuel = cfg.player_fuel
    ; max_fuel = cfg.player_max_fuel
    ; actions_left = cfg.player_actions
    ; max_actions = cfg.player_actions
    ; base_power = cfg.player_power
    ; cargo =
        { metal = cfg.player_metal
        ; fuel = 0
        ; research = cfg.player_research
        ; crystals = cfg.player_crystals
        }
    ; unlocked_skills = []
    ; equipped_actives = []
    ; cooldowns = []
    ; warp_surge_active = false
    ; nova_salvo_active = false
    ; facing_left = false
    ; facing_angle = 0.0
    ; facing_heading = default_ship_heading false
    }
  in
  let make_rival id name color_hex color_rgb coord =
    let wx, _ = hex_to_world coord 1.0 in
    { id
    ; name
    ; is_ai = true
    ; color_hex
    ; color_rgb
    ; coord
    ; alive = true
    ; hull = cfg.rival_hull
    ; max_hull = cfg.rival_hull
    ; fuel = cfg.rival_fuel
    ; max_fuel = cfg.rival_max_fuel
    ; actions_left = cfg.rival_actions
    ; max_actions = cfg.rival_actions
    ; base_power = cfg.rival_power
    ; cargo =
        { metal = cfg.rival_metal
        ; fuel = 0
        ; research = cfg.rival_research
        ; crystals = cfg.rival_crystals
        }
    ; unlocked_skills = []
    ; equipped_actives = []
    ; cooldowns = []
    ; warp_surge_active = false
    ; nova_salvo_active = false
    ; facing_left = wx > 0.0
    ; facing_angle = 0.0
    ; facing_heading = default_ship_heading (wx > 0.0)
    }
  in
  let throne_guardian =
    { id = -1
    ; name = "Throne Guardian"
    ; is_ai = true
    ; color_hex = "#d9b566"
    ; color_rgb = (217, 181, 102)
    ; coord = { q = 0; r = 0 }
    ; alive = true
    ; hull = cfg.guardian_hull
    ; max_hull = cfg.guardian_hull
    ; fuel = 100
    ; max_fuel = 100
    ; actions_left = 0
    ; max_actions = 0
    ; base_power = cfg.guardian_power
    ; cargo = empty_resources ()
    ; unlocked_skills = [ ReinforcedPlating; CoreRailgun ]
    ; equipped_actives = []
    ; cooldowns = []
    ; warp_surge_active = false
    ; nova_salvo_active = false
    ; facing_left = false
    ; facing_angle = 0.0
    ; facing_heading = default_ship_heading false
    }
  in
  let rival_specs =
    [ (1, "Vespera Raider", "#d99b52", (217, 155, 82), { q = rim; r = -rim })
    ; (2, "Aether Seeker", "#a878d8", (168, 120, 216), { q = -rim; r = 0 })
    ; (3, "Iron Corsair", "#d86b7c", (216, 107, 124), { q = rim; r = 0 })
    ; (4, "Obsidian Tyrant", "#9d7be8", (157, 123, 232), { q = 0; r = rim })
    ]
  in
  let rivals =
    rival_specs
    |> List.filteri (fun idx _ -> idx < cfg.rival_count)
    |> List.map (fun (id, name, color_hex, color_rgb, coord) ->
           make_rival id name color_hex color_rgb coord)
  in
  let ships = player :: (rivals @ [ throne_guardian ]) in
  let game_state =
    { map_radius = clamped_radius
    ; turn = 1
    ; winner_id = -1
    ; reveal_all_fog = false
    ; difficulty
    ; config = cfg
    ; coronation = None
    ; pending_battle = None
    ; ai_queue = []
    ; ships
    ; sectors = CoordMap.empty
    ; logs = []
    ; pending_battles = []
    ; pending_callouts = []
    ; pending_siphons = []
    ; selected_hex = Some player_start
    ; reachable_hexes = CoordSet.empty
    ; random_state = initial_seed
    }
  in
  let scale_amount amount =
    if amount <= 0 then 0
    else max 1 (int_of_float (Float.round (float_of_int amount *. cfg.deposit_mult)))
  in
  let scale_deposits resources =
    resources.metal <- scale_amount resources.metal;
    resources.fuel <- scale_amount resources.fuel;
    resources.research <- scale_amount resources.research;
    resources.crystals <- scale_amount resources.crystals
  in
  for q_coord = -clamped_radius to clamped_radius do
    let min_r = max (-clamped_radius) (-q_coord - clamped_radius) in
    let max_r = min clamped_radius (-q_coord + clamped_radius) in
    for r_coord = min_r to max_r do
      let coord = { q = q_coord; r = r_coord } in
      let dist = distance { q = 0; r = 0 } coord in
      let sector =
        { coord
        ; sector_type = Void
        ; deposits = empty_resources ()
        ; max_deposits = empty_resources ()
        ; has_anomaly = false
        ; player_visibility = Unexplored
        }
      in
      if dist = 0 then begin
        sector.sector_type <- Throne;
        sector.deposits <- { metal = 120; fuel = 120; research = 100; crystals = 100 }
      end
      else if dist = 1 then begin
        sector.sector_type <- CoreRing;
        sector.deposits <-
          { metal = random_in_range game_state 65 100
          ; fuel = random_in_range game_state 60 95
          ; research = random_in_range game_state 45 75
          ; crystals = random_in_range game_state 20 40
          };
        if random_in_range game_state 0 99 < cfg.picket_chance then begin
          let picket =
            { id = -10 - (abs (q_coord * 7 + r_coord))
            ; name = "Core Picket"
            ; is_ai = true
            ; color_hex = "#d9b566"
            ; color_rgb = (217, 181, 102)
            ; coord
            ; alive = true
            ; hull = cfg.picket_hull
            ; max_hull = cfg.picket_hull
            ; fuel = 100
            ; max_fuel = 100
            ; actions_left = 0
            ; max_actions = 0
            ; base_power = cfg.picket_power
            ; cargo = empty_resources ()
            ; unlocked_skills = [ ReinforcedPlating ]
            ; equipped_actives = []
            ; cooldowns = []
            ; warp_surge_active = false
            ; nova_salvo_active = false
            ; facing_left = (let wx, _ = hex_to_world coord 1.0 in wx < 0.0)
            ; facing_angle = 0.0
            ; facing_heading =
                default_ship_heading (let wx, _ = hex_to_world coord 1.0 in wx < 0.0)
            }
          in
          game_state.ships <- game_state.ships @ [ picket ]
        end
      end
      else begin
        let roll = random_in_range game_state 0 99 in
        if roll < 24 then begin
          sector.sector_type <- Void;
          if random_in_range game_state 0 99 < 20 then sector.has_anomaly <- true
        end
        else if roll < 58 then begin
          sector.sector_type <- StarSystem;
          sector.deposits <-
            { metal = random_in_range game_state 45 80
            ; fuel = random_in_range game_state 40 70
            ; research = random_in_range game_state 35 65
            ; crystals = 0
            };
          if random_in_range game_state 0 99 < 18 then sector.has_anomaly <- true
        end
        else if roll < 78 then begin
          sector.sector_type <- AsteroidBelt;
          sector.deposits <-
            { metal = random_in_range game_state 75 115
            ; fuel = random_in_range game_state 10 25
            ; research = random_in_range game_state 10 20
            ; crystals = if random_in_range game_state 0 10 > 6 then 12 else 0
            }
        end
        else begin
          sector.sector_type <- Nebula;
          sector.deposits <-
            { metal = random_in_range game_state 10 25
            ; fuel = random_in_range game_state 85 130
            ; research = random_in_range game_state 20 40
            ; crystals = 0
            };
          if random_in_range game_state 0 99 < 22 then sector.has_anomaly <- true
        end
      end;
      scale_deposits sector.deposits;
      sector.max_deposits <- copy_resources sector.deposits;
      game_state.sectors <- CoordMap.add coord sector game_state.sectors
    done
  done;

  (* Make sure starting sector has nice initial resources *)
  (match get_sector game_state player_start with
   | Some start_sector ->
     start_sector.sector_type <- StarSystem;
     start_sector.has_anomaly <- false;
     start_sector.deposits <- { metal = 65; fuel = 70; research = 55; crystals = 0 };
     scale_deposits start_sector.deposits;
     start_sector.max_deposits <- copy_resources start_sector.deposits
   | None -> ());

  recompute_player_visibility game_state;
  recompute_reachable game_state;
  log_message game_state ~color:"#74c9e8"
    "Evolve your Flagship with Skills, manage Fuel across sectors, defeat the Throne Guardian at (0,0), claim the Crown and hold the Throne to complete your Coronation!";
  game_state

let push_callout game_state coord text rgb =
  game_state.pending_callouts <-
    { callout_coord = coord; callout_text = text; callout_rgb = rgb }
    :: game_state.pending_callouts

let push_siphon game_state coord rgb =
  game_state.pending_siphons <-
    { siphon_coord = coord; siphon_rgb = rgb }
    :: game_state.pending_siphons

let preview_refuel_amount game_state (ship : flagship) =
  match get_sector game_state ship.coord with
  | Some sector when sector.deposits.fuel > 0 && ship.fuel < ship.max_fuel ->
    let siphon_mult = if has_skill ship PlasmaSiphon then 1.50 else 1.0 in
    let max_gather =
      int_of_float
        (Float.round (float_of_int game_state.config.refuel_amount *. siphon_mult))
    in
    min sector.deposits.fuel (min max_gather (ship.max_fuel - ship.fuel))
  | _ -> 0

let preview_harvest_amounts game_state (ship : flagship) =
  match get_sector game_state ship.coord with
  | Some sector ->
    let siphon_mult = if has_skill ship PlasmaSiphon then 1.45 else 1.0 in
    let take available base_amt =
      min available (int_of_float (Float.round (float_of_int base_amt *. siphon_mult)))
    in
    ( take sector.deposits.metal game_state.config.harvest_metal
    , take sector.deposits.research game_state.config.harvest_research
    , take sector.deposits.crystals game_state.config.harvest_crystals )
  | None -> (0, 0, 0)

let resolve_anomaly game_state (ship : flagship) sector =
  sector.has_anomaly <- false;
  let roll = random_in_range game_state 0 99 in
  if roll < 35 then begin
    let found_metal = random_in_range game_state 25 45 in
    ship.cargo.metal <- ship.cargo.metal + found_metal;
    if ship.id = 0 then begin
      push_callout game_state sector.coord
        (Printf.sprintf "+%d METAL" found_metal) (88, 201, 150);
      log_message game_state ~color:"#58c996"
        (Printf.sprintf "Salvaged +%d Metal from derelict wreck." found_metal)
    end
  end
  else if roll < 70 then begin
    let found_research = random_in_range game_state 25 45 in
    let found_crystals = random_in_range game_state 6 12 in
    ship.cargo.research <- ship.cargo.research + found_research;
    ship.cargo.crystals <- ship.cargo.crystals + found_crystals;
    if ship.id = 0 then begin
      push_callout game_state sector.coord
        (Printf.sprintf "+%d RES  +%d CRY" found_research found_crystals) (194, 146, 240);
      log_message game_state ~color:"#c292f0"
        (Printf.sprintf "Decoded ancient probe: +%d Research, +%d Crystals!"
           found_research found_crystals)
    end
  end
  else begin
    let found_fuel = random_in_range game_state 30 50 in
    ship.fuel <- min ship.max_fuel (ship.fuel + found_fuel);
    if ship.id = 0 then begin
      push_callout game_state sector.coord
        (Printf.sprintf "+%d FUEL" found_fuel) (116, 201, 232);
      log_message game_state ~color:"#74c9e8"
        (Printf.sprintf "Siphoned +%d Fuel from drifting tanker!" found_fuel)
    end
  end

let refuel_ship game_state (ship : flagship) ~free_action ~yield_multiplier =
  if (not ship.alive) || game_state.winner_id <> -1 then false
  else if (not free_action) && ship.actions_left <= 0 then false
  else
    match get_sector game_state ship.coord with
    | Some sector when sector.deposits.fuel > 0 && ship.fuel < ship.max_fuel ->
      let siphon_mult = if has_skill ship PlasmaSiphon then 1.50 else 1.0 in
      let max_gather =
        int_of_float
          (Float.round
             (float_of_int game_state.config.refuel_amount *. siphon_mult
            *. yield_multiplier))
      in
      let tank_space = ship.max_fuel - ship.fuel in
      let gathered = min sector.deposits.fuel (min max_gather tank_space) in
      if gathered <= 0 then false
      else begin
        sector.deposits.fuel <- sector.deposits.fuel - gathered;
        ship.fuel <- ship.fuel + gathered;
        if not free_action then ship.actions_left <- ship.actions_left - 1;
        if ship.id = 0 then begin
          recompute_reachable game_state;
          push_siphon game_state ship.coord (88, 224, 178);
          push_callout game_state ship.coord
            (Printf.sprintf "+%d FUEL" gathered) (88, 201, 150);
          log_message game_state ~color:"#58c996"
            (Printf.sprintf "Refueled +%d Fuel (%d/%d)." gathered ship.fuel ship.max_fuel)
        end;
        true
      end
    | _ -> false

let harvest_sector game_state (ship : flagship) ~free_action ~yield_multiplier =
  if (not ship.alive) || game_state.winner_id <> -1 then false
  else if (not free_action) && ship.actions_left <= 0 then false
  else
    match get_sector game_state ship.coord with
    | Some sector
      when sector.deposits.metal > 0
           || sector.deposits.research > 0
           || sector.deposits.crystals > 0 ->
      let siphon_mult = if has_skill ship PlasmaSiphon then 1.45 else 1.0 in
      let mult = siphon_mult *. yield_multiplier in
      let take available base_amt =
        min available (int_of_float (Float.round (float_of_int base_amt *. mult)))
      in
      let got_m = take sector.deposits.metal game_state.config.harvest_metal in
      let got_r = take sector.deposits.research game_state.config.harvest_research in
      let got_c = take sector.deposits.crystals game_state.config.harvest_crystals in
      if got_m + got_r + got_c <= 0 then false
      else begin
        sector.deposits.metal <- sector.deposits.metal - got_m;
        sector.deposits.research <- sector.deposits.research - got_r;
        sector.deposits.crystals <- sector.deposits.crystals - got_c;
        ship.cargo.metal <- ship.cargo.metal + got_m;
        ship.cargo.research <- ship.cargo.research + got_r;
        ship.cargo.crystals <- ship.cargo.crystals + got_c;
        if not free_action then ship.actions_left <- ship.actions_left - 1;
        if ship.id = 0 then begin
          recompute_reachable game_state;
          push_siphon game_state ship.coord (238, 194, 102);
          let summary =
            Printf.sprintf "+%dM  +%dR%s" got_m got_r
              (if got_c > 0 then Printf.sprintf "  +%dC" got_c else "")
          in
          push_callout game_state ship.coord summary (217, 181, 102);
          log_message game_state ~color:"#9db4d0"
            (Printf.sprintf "Harvested +%dM +%dR%s." got_m got_r
               (if got_c > 0 then Printf.sprintf " +%dC" got_c else ""))
        end;
        true
      end
    | _ -> false

let resolve_ship_combat game_state (attacker : flagship) (defender : flagship) =
  let att_power = ship_effective_power attacker in
  let def_power = ship_effective_power defender in
  let def_damage = max 12 (int_of_float (Float.round (att_power *. 1.8))) in
  let att_damage =
    if attacker.nova_salvo_active && att_power > def_power *. 1.3 then 0
    else max 6 (int_of_float (Float.round (def_power *. 1.15)))
  in
  attacker.nova_salvo_active <- false;
  defender.hull <- max 0 (defender.hull - def_damage);
  let defender_destroyed = defender.hull <= 0 in
  let actual_att_dmg = if defender_destroyed then att_damage / 2 else att_damage in
  attacker.hull <- max 0 (attacker.hull - actual_att_dmg);
  let attacker_destroyed = attacker.hull <= 0 in

  if defender_destroyed then begin
    defender.alive <- false;
    (* Salvage loot from destroyed ship *)
    attacker.cargo.metal <- attacker.cargo.metal + 25;
    attacker.cargo.research <- attacker.cargo.research + 20;
    attacker.cargo.crystals <-
      attacker.cargo.crystals + if defender.id < 0 then 12 else 5
  end;
  if attacker_destroyed then attacker.alive <- false;

  let attacker_won = defender_destroyed && not attacker_destroyed in
  let event =
    { attacker_coord = attacker.coord
    ; defender_coord = defender.coord
    ; attacker_id = attacker.id
    ; defender_id = defender.id
    ; attacker_name = attacker.name
    ; defender_name = defender.name
    ; attacker_rgb = attacker.color_rgb
    ; defender_rgb = defender.color_rgb
    ; attacker_damage_taken = actual_att_dmg
    ; defender_damage_taken = def_damage
    ; attacker_won
    ; attacker_destroyed
    ; defender_destroyed
    }
  in
  game_state.pending_battles <- event :: game_state.pending_battles;

  if attacker_won then attacker.coord <- defender.coord;

  if attacker.id = 0 || defender.id = 0 then begin
    if defender_destroyed then
      log_message game_state
        ~color:(if attacker.id = 0 then "#58c996" else "#d96b7c")
        (Printf.sprintf "%s destroyed %s! (-%d Hull taken)"
           attacker.name defender.name actual_att_dmg)
    else
      log_message game_state ~color:"#d9b566"
        (Printf.sprintf "%s clashed with %s (-%d vs -%d Hull)."
           attacker.name defender.name actual_att_dmg def_damage)
  end

let claimant_still_holds_throne game_state =
  match game_state.coronation with
  | None -> false
  | Some c ->
    List.exists
      (fun (ship : flagship) ->
        ship.id = c.claimant_id && ship.alive && ship.coord = { q = 0; r = 0 })
      game_state.ships

let break_coronation_if_lost game_state =
  match game_state.coronation with
  | None -> ()
  | Some c ->
    if not (claimant_still_holds_throne game_state) then begin
      let claimant_name =
        match List.find_opt (fun (ship : flagship) -> ship.id = c.claimant_id) game_state.ships with
        | Some ship -> ship.name
        | None -> "The claimant"
      in
      game_state.coronation <- None;
      log_message game_state ~color:"#d9b566"
        (Printf.sprintf "Coronation interrupted — %s no longer holds the Throne!"
           claimant_name)
    end

let move_or_attack_ship game_state (ship : flagship) destination_coord =
  if (not ship.alive) || ship.actions_left <= 0 || game_state.winner_id <> -1 then false
  else if distance ship.coord destination_coord <> 1 then false
  else
    match get_sector game_state destination_coord with
    | None -> false
    | Some destination_sector ->
      let ox, oy = hex_to_world ship.coord 1.0 in
      let dx, dy = hex_to_world destination_coord 1.0 in
      let vx = dx -. ox in
      let vy = dy -. oy in
      if abs_float vx > 0.05 || abs_float vy > 0.05 then begin
        (* Keep the hull mostly upright: bank only part-way toward the heading.
           The ground-plane ring pointer carries the exact destination heading. *)
        let heading = atan2 vy vx in
        let facing_left = vx < 0.0 in
        let base_angle =
          if facing_left then pi -. ship_nose_angle else ship_nose_angle
        in
        let raw_delta = heading -. base_angle in
        let delta = atan2 (sin raw_delta) (cos raw_delta) in
        ship.facing_left <- facing_left;
        ship.facing_angle <-
          max (-.max_facing_bank) (min max_facing_bank delta);
        ship.facing_heading <- heading
      end;
      (match ship_at_coord game_state destination_coord with
       | Some target_ship when target_ship.id <> ship.id ->
         (* Attack costs 1 Action *)
         ship.actions_left <- ship.actions_left - 1;
         resolve_ship_combat game_state ship target_ship;
         break_coronation_if_lost game_state;
         if ship.id = 0 then begin
           recompute_player_visibility game_state;
           select_hex game_state (Some ship.coord)
         end;
         true
       | _ ->
         (* Move costs 1 Action + Jump Fuel (or emergency hull burn if dry) *)
         let jump_cost = ship_jump_fuel_cost ship in
         if ship.fuel >= jump_cost then ship.fuel <- ship.fuel - jump_cost
         else if ship.hull > 12 then begin
           ship.fuel <- 0;
           ship.hull <- ship.hull - 10;
           if ship.id = 0 then
             log_message game_state ~color:"#d96b7c"
               "OUT OF FUEL! Emergency thrusters burned -10 Hull. Refuel at a Nebula or Star System!"
         end
         else false |> ignore;
         if ship.fuel >= 0 && ship.hull > 0 then begin
           ship.actions_left <- ship.actions_left - 1;
           ship.coord <- destination_coord;
           if destination_sector.has_anomaly then
             resolve_anomaly game_state ship destination_sector;
           break_coronation_if_lost game_state;
           if ship.id = 0 then begin
             recompute_player_visibility game_state;
             select_hex game_state (Some destination_coord)
           end;
           true
         end
         else false)

let can_unlock_skill (ship : flagship) target_skill =
  if has_skill ship target_skill then false
  else if List.length ship.unlocked_skills >= max_skill_nodes then false
  else
    let info = skill_info_of_id target_skill in
    let prereq_ok =
      match info.prerequisite with
      | None -> true
      | Some prereq -> has_skill ship prereq
    in
    prereq_ok
    && ship.cargo.metal >= info.cost_metal
    && ship.cargo.research >= info.cost_research
    && ship.cargo.crystals >= info.cost_crystals

let unlock_skill game_state (ship : flagship) target_skill =
  if not (can_unlock_skill ship target_skill) then false
  else begin
    let info = skill_info_of_id target_skill in
    ship.cargo.metal <- ship.cargo.metal - info.cost_metal;
    ship.cargo.research <- ship.cargo.research - info.cost_research;
    ship.cargo.crystals <- ship.cargo.crystals - info.cost_crystals;
    ship.unlocked_skills <- target_skill :: ship.unlocked_skills;
    if
      ship.id = 0 && is_active_skill_id target_skill
      && List.length ship.equipped_actives < max_equipped_actives
    then ship.equipped_actives <- ship.equipped_actives @ [ target_skill ];
    (* Apply immediate passive stat upgrades *)
    (match target_skill with
     | IonEfficiency ->
       ship.max_fuel <- ship.max_fuel + 40;
       ship.fuel <- min ship.max_fuel (ship.fuel + 25)
     | DeepScanner ->
       ship.max_actions <- ship.max_actions + 1;
       ship.actions_left <- ship.actions_left + 1
     | ReinforcedPlating ->
       ship.max_hull <- ship.max_hull + 40;
       ship.hull <- ship.hull + 40
     | _ -> ());
    if ship.id = 0 then begin
      recompute_player_visibility game_state;
      recompute_reachable game_state;
      log_message game_state ~color:"#74c9e8"
        (Printf.sprintf "Ship evolved: unlocked %s!" info.name)
    end;
    true
  end

let toggle_equip_active (ship : flagship) target_skill =
  if (not (is_active_skill_id target_skill)) || not (has_skill ship target_skill) then false
  else if List.mem target_skill ship.equipped_actives then begin
    ship.equipped_actives <- List.filter (fun s -> s <> target_skill) ship.equipped_actives;
    true
  end
  else if List.length ship.equipped_actives >= max_equipped_actives then false
  else begin
    ship.equipped_actives <- ship.equipped_actives @ [ target_skill ];
    true
  end

let respec_skills game_state (ship : flagship) =
  if ship.id <> 0 || ship.unlocked_skills = [] then false
  else begin
    let refund_m = ref 0 in
    let refund_r = ref 0 in
    let refund_c = ref 0 in
    List.iter
      (fun skill ->
        let info = skill_info_of_id skill in
        refund_m := !refund_m + info.cost_metal;
        refund_r := !refund_r + info.cost_research;
        refund_c := !refund_c + info.cost_crystals)
      ship.unlocked_skills;
    if ship.cargo.metal + !refund_m < respec_cost_metal
       || ship.cargo.research + !refund_r < respec_cost_research
    then false
    else begin
      let cfg = game_state.config in
      List.iter
        (fun skill ->
          match skill with
          | IonEfficiency ->
            ship.max_fuel <- max cfg.player_max_fuel (ship.max_fuel - 40);
            ship.fuel <- min ship.fuel ship.max_fuel
          | DeepScanner ->
            ship.max_actions <- max cfg.player_actions (ship.max_actions - 1);
            ship.actions_left <- min ship.actions_left ship.max_actions
          | ReinforcedPlating ->
            ship.max_hull <- max cfg.player_hull (ship.max_hull - 40);
            ship.hull <- min ship.hull ship.max_hull
          | _ -> ())
        ship.unlocked_skills;
      ship.cargo.metal <- ship.cargo.metal + !refund_m - respec_cost_metal;
      ship.cargo.research <- ship.cargo.research + !refund_r - respec_cost_research;
      ship.cargo.crystals <- ship.cargo.crystals + !refund_c;
      ship.unlocked_skills <- [];
      ship.equipped_actives <- [];
      ship.cooldowns <- [];
      ship.warp_surge_active <- false;
      ship.nova_salvo_active <- false;
      recompute_player_visibility game_state;
      recompute_reachable game_state;
      log_message game_state ~color:"#74c9e8"
        (Printf.sprintf
           "Skill tree reset (-%d Metal, -%d Research). Spent resources refunded."
           respec_cost_metal respec_cost_research);
      true
    end
  end

let activate_skill game_state (ship : flagship) target_skill =
  if (not ship.alive) || game_state.winner_id <> -1 then false
  else if not (has_skill ship target_skill) then false
  else if skill_cooldown_left ship target_skill > 0 then false
  else
    let info = skill_info_of_id target_skill in
    if not info.is_active then false
    else begin
      let did_trigger =
        match target_skill with
        | WarpSurge ->
          ship.warp_surge_active <- true;
          ship.actions_left <- ship.actions_left + 3;
          if ship.id = 0 then
            log_message game_state ~color:"#74c9e8"
              "WARP SURGE activated! +3 Actions & +2 sensor range this turn.";
          true
        | OverclockHarvester ->
          let did_refuel = refuel_ship game_state ship ~free_action:true ~yield_multiplier:1.5 in
          let did_harvest = harvest_sector game_state ship ~free_action:true ~yield_multiplier:1.5 in
          if did_refuel || did_harvest then begin
            if ship.id = 0 then
              log_message game_state ~color:"#58c996"
                "OVERCLOCK BEAM fired! Free boosted Harvest + Refuel.";
            true
          end
          else false
        | NaniteRepair ->
          if ship.hull < ship.max_hull then begin
            let heal = int_of_float (Float.round (float_of_int ship.max_hull *. 0.45)) in
            ship.hull <- min ship.max_hull (ship.hull + heal);
            if ship.id = 0 then
              log_message game_state ~color:"#58c996"
                (Printf.sprintf "NANITE REPAIR restored +%d Hull (%d/%d)." heal ship.hull ship.max_hull);
            true
          end
          else false
        | NovaSalvo ->
          ship.nova_salvo_active <- true;
          if ship.id = 0 then
            log_message game_state ~color:"#d9b566"
              "NOVA SALVO primed! +85% Attack Power on your next strike.";
          true
        | _ -> false
      in
      if did_trigger then begin
        ship.cooldowns <-
          (target_skill, info.cooldown_turns)
          :: List.remove_assoc target_skill ship.cooldowns;
        if ship.id = 0 then begin
          recompute_player_visibility game_state;
          recompute_reachable game_state
        end
      end;
      did_trigger
    end

let can_claim_crown game_state (ship : flagship) =
  ship.alive
  && ship.actions_left > 0
  && ship.coord = { q = 0; r = 0 }
  && game_state.winner_id = -1
  && (match game_state.coronation with
      | Some c -> c.claimant_id <> ship.id
      | None -> true)

let claim_crown game_state (ship : flagship) =
  if not (can_claim_crown game_state ship) then false
  else begin
    ship.actions_left <- ship.actions_left - 1;
    let hold_turns = game_state.config.crown_hold_turns in
    game_state.coronation <-
      Some { claimant_id = ship.id; turns_left = hold_turns };
    log_message game_state ~color:"#f0d068"
      (Printf.sprintf
         "%s seized the Throne! Hold the Galactic Core for %d turn%s to complete the Coronation."
         ship.name hold_turns (if hold_turns = 1 then "" else "s"));
    recompute_reachable game_state;
    true
  end

let run_ai_ship_turn ?(interactive = false) game_state (ship : flagship) =
  if ship.alive && ship.is_ai && ship.id > 0 then begin
    let cfg = game_state.config in
    let throne = { q = 0; r = 0 } in
    (* Unlock any affordable skill *)
    List.iter
      (fun (info : skill_info) ->
        if can_unlock_skill ship info.id then ignore (unlock_skill game_state ship info.id))
      all_skills;
    let crown_against_us =
      match game_state.coronation with
      | Some c -> c.claimant_id <> ship.id
      | None -> false
    in
    let harvest_needed () =
      match get_sector game_state ship.coord with
      | Some sec ->
        (sec.deposits.metal > 0 || sec.deposits.research > 0 || sec.deposits.crystals > 0)
        && (ship.cargo.research < 35 || ship.cargo.metal < 30)
      | None -> false
    in
    let fuel_low () = ship.fuel < (if cfg.ai_skill_level >= 2 then 45 else 35) in
    while
      ship.actions_left > 0 && ship.alive && game_state.winner_id = -1
      && game_state.pending_battle = None
    do
      if ship.coord = throne then begin
        ignore (claim_crown game_state ship);
        (* Hold the throne instead of wandering off during the countdown *)
        ship.actions_left <- 0
      end
      else if fuel_low () && refuel_ship game_state ship ~free_action:false ~yield_multiplier:1.0 then ()
      else if harvest_needed () && harvest_sector game_state ship ~free_action:false ~yield_multiplier:1.0 then ()
      else begin
        let center_weight =
          2.5
          +. (if crown_against_us then float_of_int cfg.ai_crown_rush *. 2.5 else 0.0)
        in
        let resource_need = ship.cargo.research < 50 || ship.cargo.metal < 45 in
        let best_coord = ref ship.coord in
        let best_score = ref (-1e9) in
        List.iter
          (fun candidate ->
            match get_sector game_state candidate with
            | None -> ()
            | Some sec ->
              let enemy_here =
                match ship_at_coord game_state candidate with
                | Some other when other.id <> ship.id -> Some other
                | _ -> None
              in
              let can_enter =
                match enemy_here with
                | None -> true
                | Some other ->
                  let taken, _dealt, will_destroy = estimate_combat_damage ship other in
                  let survives = ship.hull > taken in
                  let winning_matchup =
                    ship_effective_power ship
                    > ship_effective_power other *. cfg.ai_aggression
                  in
                  let is_claimant =
                    match game_state.coronation with
                    | Some c -> c.claimant_id = other.id
                    | None -> false
                  in
                  let can_rush_claimant =
                    is_claimant && cfg.ai_crown_rush >= 2
                  in
                  let sacrificial_rush = can_rush_claimant && will_destroy in
                  (survives || sacrificial_rush)
                  && (will_destroy || winning_matchup || can_rush_claimant)
              in
              if can_enter then begin
                let score =
                  ref
                    (float_of_int
                       (game_state.map_radius - distance throne candidate)
                     *. center_weight)
                in
                if fuel_low () && sec.deposits.fuel > 25 then score := !score +. 6.0;
                if sec.has_anomaly then score := !score +. 4.0;
                if
                  resource_need
                  && (sec.deposits.metal > 0 || sec.deposits.research > 0
                      || sec.deposits.crystals > 0)
                then score := !score +. (if cfg.ai_skill_level >= 1 then 2.0 else 1.0);
                (match enemy_here with
                 | Some other ->
                   let bonus =
                     match game_state.coronation with
                     | Some c when c.claimant_id = other.id -> 8.0
                     | _ -> 4.0
                   in
                   score := !score +. bonus
                 | None -> ());
                if !score > !best_score then begin
                  best_score := !score;
                  best_coord := candidate
                end
              end)
          (neighbors ship.coord);
        if !best_coord <> ship.coord then begin
          let target_enemy =
            match ship_at_coord game_state !best_coord with
            | Some other when other.id <> ship.id -> Some other
            | _ -> None
          in
          (match target_enemy with
           | Some other when other.id = 0 && interactive ->
             (* Pause the AI turn so the player can fight this duel in the battle scene *)
             ship.actions_left <- ship.actions_left - 1;
             game_state.pending_battle <-
               Some { battle_attacker_id = ship.id; battle_defender_id = 0 };
             ship.actions_left <- 0
           | Some _ ->
             ignore (move_or_attack_ship game_state ship !best_coord)
           | None ->
             ignore (move_or_attack_ship game_state ship !best_coord))
        end
        else ship.actions_left <- 0
      end
    done
  end

let advance_coronation game_state =
  if game_state.winner_id = -1 then
    match game_state.coronation with
    | None -> ()
    | Some c ->
      if not (claimant_still_holds_throne game_state) then
        break_coronation_if_lost game_state
      else begin
        c.turns_left <- c.turns_left - 1;
        let claimant_name =
          match List.find_opt (fun (ship : flagship) -> ship.id = c.claimant_id) game_state.ships with
          | Some ship -> ship.name
          | None -> "Claimant"
        in
        if c.turns_left <= 0 then begin
          game_state.winner_id <- c.claimant_id;
          game_state.coronation <- None;
          log_message game_state ~color:"#f0d068"
            (Printf.sprintf
               "VICTORY: %s completed the Coronation and became SPACE KING!"
               claimant_name)
        end
        else
          log_message game_state ~color:"#f0d068"
            (Printf.sprintf
               "Coronation in progress: %s must hold the Throne for %d more turn%s."
               claimant_name c.turns_left (if c.turns_left = 1 then "" else "s"))
      end

let finish_end_turn game_state =
  game_state.turn <- game_state.turn + 1;
  List.iter
    (fun (ship : flagship) ->
      if ship.alive then begin
        ship.actions_left <- ship.max_actions;
        ship.warp_surge_active <- false;
        ship.nova_salvo_active <- false;
        ship.cooldowns <-
          List.filter_map
            (fun (skill, turns) -> if turns > 1 then Some (skill, turns - 1) else None)
            ship.cooldowns
      end)
    game_state.ships;
  advance_coronation game_state;
  recompute_player_visibility game_state;
  recompute_reachable game_state

let rec advance_ai_queue ~interactive game_state =
  if game_state.winner_id <> -1 then true
  else
    match game_state.pending_battle with
    | Some _ -> false
    | None ->
      (match game_state.ai_queue with
       | [] ->
         finish_end_turn game_state;
         true
       | ship_id :: rest ->
         game_state.ai_queue <- rest;
         (match List.find_opt (fun (s : flagship) -> s.id = ship_id) game_state.ships with
          | Some ship when ship.alive ->
            run_ai_ship_turn ~interactive game_state ship
          | _ -> ());
         advance_ai_queue ~interactive game_state)

let begin_end_turn ~interactive game_state =
  if game_state.winner_id <> -1 then true
  else begin
    game_state.pending_battle <- None;
    game_state.ai_queue <-
      List.filter_map
        (fun (ship : flagship) ->
          if ship.alive && ship.is_ai && ship.id > 0 then Some ship.id else None)
        game_state.ships;
    advance_ai_queue ~interactive game_state
  end

let end_turn game_state =
  ignore (begin_end_turn ~interactive:false game_state)

let apply_battle_result
    game_state
    ~attacker_id
    ~defender_id
    ~attacker_won
    ~attacker_hull
    ~defender_hull
    ~attacker_destroyed
    ~defender_destroyed
  =
  let find_ship ship_id =
    List.find_opt (fun (s : flagship) -> s.id = ship_id) game_state.ships
  in
  let attacker = find_ship attacker_id in
  let defender = find_ship defender_id in
  (match attacker with
   | Some ship ->
     ship.hull <- max 0 (min ship.max_hull attacker_hull);
     if attacker_destroyed then ship.alive <- false
   | None -> ());
  (match defender with
   | Some ship ->
     ship.hull <- max 0 (min ship.max_hull defender_hull);
     if defender_destroyed then ship.alive <- false
   | None -> ());
  (if attacker_won then
     match attacker with
     | Some ship ->
       ship.coord <- (match defender with Some d -> d.coord | None -> ship.coord)
     | None -> ());
  (if defender_destroyed then
     match attacker with
     | Some att when not attacker_destroyed ->
       att.cargo.metal <- att.cargo.metal + 25;
       att.cargo.research <- att.cargo.research + 20;
       let crystal_gain = match defender_id with -1 -> 12 | _ -> 5 in
       att.cargo.crystals <- att.cargo.crystals + crystal_gain
     | _ -> ());
  (match attacker, defender with
   | Some att, Some def ->
     if attacker_id = 0 || defender_id = 0 then begin
       let color =
         if attacker_id = 0 then (if attacker_won then "#58c996" else "#d96b7c")
         else if attacker_won then "#d96b7c"
         else "#58c996"
       in
       let text =
         if defender_destroyed then
           Printf.sprintf "%s destroyed %s in battle!" att.name def.name
         else if attacker_destroyed then
           Printf.sprintf "%s was destroyed attacking %s!" att.name def.name
         else
           Printf.sprintf "%s clashed with %s." att.name def.name
       in
       log_message game_state ~color text
     end
   | _ -> ());
  break_coronation_if_lost game_state;
  recompute_player_visibility game_state;
  recompute_reachable game_state
