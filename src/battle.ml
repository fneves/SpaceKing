open Game_state

type side = Player | Enemy

type outcome = Ongoing | PlayerWon | EnemyWon

type event =
  | AbilityUsed of side * string
  | TurretShot of side * float
  | ChargeFizzled of side
  | CastStarted of side * string * float
  | CastInterrupted of string
  | DamageDealt of side * int * bool
  | ShieldBlocked of side * int
  | HealDone of side * int
  | ShieldGained of side * int
  | EnergyRestored of side * int
  | EvadeTriggered of side
  | PerfectEvade of side * int
  | ImmuneTriggered of side
  | PhaseChanged of int
  | ShipDestroyed of side
  | BattleEnded of outcome

type cast_info =
  { cast_key : string
  ; cast_name : string
  ; cast_started : float
  ; cast_finishes : float
  }

type combatant =
  { side : side
  ; ship_id : int
  ; name : string
  ; color : int * int * int
  ; unlocked_skills : Game_state.skill_id list
  ; mutable hull : int
  ; max_hull : int
  ; power : float
  ; armor : float
  ; mutable shield : int
  ; mutable shield_until : float
  ; mutable energy : float
  ; max_energy : float
  ; energy_regen : float
  ; energy_delay_time : float
  ; mutable energy_regen_delay : float
  ; mutable evade_until : float
  ; mutable evade_start : float
  ; mutable immune_until : float
  ; mutable haste_until : float
  ; mutable haste_mult : float
  ; mutable slipstream_until : float
  ; mutable damage_reduction : float
  ; mutable damage_reduction_until : float
  ; mutable next_attack_crit : bool
  ; mutable overcharge_shots : int
  ; mutable charging : bool
  ; mutable charge_time : float
  ; mutable light_timer : float
  ; mutable heal_remaining : float
  ; mutable heal_rate : float
  ; mutable cast : cast_info option
  ; mutable enemy_cds : (string * float) list
  ; mutable enemy_gcd : float
  ; mutable phase : int
  ; mutable last_hit_time : float
  }

type ability_id =
  | Shield
  | Evade
  | Interrupt
  | WarpSurgeSkill
  | OverclockSkill
  | NaniteRepairSkill
  | NovaSalvoSkill
  | SlipstreamSkill
  | CapacitorSurgeSkill
  | OverchargeBarrageSkill

type player_ability =
  { aid : string
  ; kind : ability_id
  ; aname : string
  ; short_name : string
  ; cooldown : float
  ; energy_cost : float
  ; mutable remaining : float
  ; key_hint : string
  ; skill : Game_state.skill_id option
  }

type enemy_effect =
  | E_Damage of float
  | E_Multi of int * float
  | E_Shield of float
  | E_Heal of float
  | E_Haste of float * float
  | E_DamageReduce of float * float

type enemy_ability =
  { ekey : string
  ; ename : string
  ; cast_time : float
  ; cooldown : float
  ; energy_cost : float
  ; priority : int
  ; min_phase : int
  ; min_hull_frac : float
  ; max_hull_frac : float
  ; eff : enemy_effect
  }

type t =
  { player : combatant
  ; enemy : combatant
  ; player_abilities : player_ability list
  ; mutable gcd_remaining : float
  ; mutable elapsed : float
  ; mutable outcome : outcome
  ; mutable outcome_time : float
  ; mutable events : event list
  ; mutable rng_state : int
  ; player_is_attacker : bool
  ; enemy_kit : enemy_ability list
  }

let hull_scale = 4.0
let weapon_power = 0.40
let light_cost = 7.0
let charge_drain_rate = 14.0
let full_charge_time = 1.6
let light_recovery = 0.35
let charge_release_recovery = 0.45
let max_equipped_actives = 5

let has_passive (c : combatant) skill = List.mem skill c.unlocked_skills

let energy_profile_for_ship (ship : flagship) =
  let has skill = Game_state.has_skill ship skill in
  let max_energy =
    100.0
    +. (if has IonEfficiency then 15.0 else 0.0)
    +. (if has ReactorTuning then 25.0 else 0.0)
    +. (if has AuxiliaryCore then 25.0 else 0.0)
    +. (if has OverchargedCapacitors then 20.0 else 0.0)
  in
  let regen_mult =
    (if has DeepScanner then 1.10 else 1.0)
    *. (if has ReactorTuning then 1.20 else 1.0)
    *. (if has AuxiliaryCore then 1.20 else 1.0)
    *. (if has OverchargedCapacitors then 1.10 else 1.0)
  in
  let regen = 18.0 *. regen_mult in
  let delay = max 0.25 (0.8 -. (if has ReactorTuning then 0.20 else 0.0)) in
  (max_energy, regen, delay)

let next_rand st =
  let v = st.rng_state in
  let v = v lxor ((v lsl 13) land 0x3fffffff) in
  let v = v lxor (v lsr 17) in
  let v = v lxor ((v lsl 5) land 0x3fffffff) in
  let v = if v = 0 then 0x1a2b3c4d else v land 0x3fffffff in
  st.rng_state <- v;
  v

let rand_float st =
  float_of_int (next_rand st land 0xffffff) /. 16777216.0

let add_event st ev = st.events <- ev :: st.events

let take_events st =
  let evs = List.rev st.events in
  st.events <- [];
  evs

let base_hit (c : combatant) =
  let crit_boost = if c.side = Player && has_passive c DeepScanner then 1.05 else 1.0 in
  max 2 (int_of_float (Float.round (c.power *. weapon_power *. crit_boost)))

let player_crit_chance c =
  if c.side = Player && has_passive c DeepScanner then 0.11 else 0.06

let sudden_death_mult st =
  if st.elapsed <= 120.0 then 1.0
  else 1.0 +. ((st.elapsed -. 120.0) *. 0.03)

let roll_amount st ~base ~crit_chance ~force_crit =
  let variance = 0.90 +. (rand_float st *. 0.20) in
  let crit = force_crit || rand_float st < crit_chance in
  let crit_mult = if crit then 1.5 else 1.0 in
  let amount =
    int_of_float
      (Float.round (float_of_int base *. variance *. crit_mult *. sudden_death_mult st))
  in
  (max 1 amount, crit)

let effective_damage_reduction (c : combatant) now =
  let temp = if now < c.damage_reduction_until then c.damage_reduction else 0.0 in
  let passive = if c.side = Player && has_passive c ReinforcedPlating then 0.10 else 0.0 in
  min 0.75 (c.armor +. temp +. passive)

let ability_specs =
  [ (* skill, kind, aid, name, short, cooldown, energy *)
    (WarpSurge, WarpSurgeSkill, "warp", "Warp Surge", "WARP", 20.0, 30.0)
  ; (OverclockHarvester, OverclockSkill, "overclock", "Overclock", "OVERCLOCK", 18.0, 25.0)
  ; (NaniteRepair, NaniteRepairSkill, "nanite", "Nanite Repair", "NANITE", 20.0, 30.0)
  ; (NovaSalvo, NovaSalvoSkill, "nova", "Nova Salvo", "NOVA", 12.0, 25.0)
  ; (Slipstream, SlipstreamSkill, "slipstream", "Slipstream", "SLIPSTREAM", 14.0, 25.0)
  ; (CapacitorSurge, CapacitorSurgeSkill, "capacitor", "Capacitor Surge", "CAPACITOR", 20.0, 10.0)
  ; (OverchargeBarrage, OverchargeBarrageSkill, "barrage", "Overcharge", "BARRAGE", 14.0, 30.0)
  ]

let player_abilities_for (ship : flagship) =
  let base =
    [ { aid = "shield"; kind = Shield; aname = "Shield"; short_name = "SHIELD"
      ; cooldown = 0.0; energy_cost = 20.0; remaining = 0.0; key_hint = "1"; skill = None }
    ; { aid = "evade"; kind = Evade; aname = "Evade"; short_name = "EVADE"
      ; cooldown = 0.0; energy_cost = 15.0; remaining = 0.0; key_hint = "2"; skill = None }
    ; { aid = "interrupt"; kind = Interrupt; aname = "Interrupt"; short_name = "INTERRUPT"
      ; cooldown = 0.0; energy_cost = 18.0; remaining = 0.0; key_hint = "3"; skill = None }
    ]
  in
  let evolved =
    ability_specs
    |> List.filter_map (fun (skill, kind, aid, aname, short_name, cooldown, energy_cost) ->
           if has_skill ship skill && List.mem skill ship.equipped_actives then
             Some
               { aid; kind; aname; short_name; cooldown; energy_cost
               ; remaining = 0.0; key_hint = ""; skill = Some skill }
           else None)
  in
  let all =
    let rec take n = function
      | [] -> []
      | x :: xs -> if n <= 0 then [] else x :: take (n - 1) xs
    in
    base @ take max_equipped_actives evolved
  in
  let idx = ref 0 in
  List.map
    (fun ab ->
      incr idx;
      { ab with key_hint = string_of_int !idx })
    all

let basic_enemy_kit () =
  [ { ekey = "__light"; ename = "Light Shot"; cast_time = 0.55; cooldown = 0.15
    ; energy_cost = 6.0; priority = 0; min_phase = 1; min_hull_frac = 0.0
    ; max_hull_frac = 1.0; eff = E_Damage 1.0 }
  ; { ekey = "__charge"; ename = "Charge Shot"; cast_time = 1.9; cooldown = 8.0
    ; energy_cost = 18.0; priority = 1; min_phase = 1; min_hull_frac = 0.0
    ; max_hull_frac = 1.0; eff = E_Damage 2.8 }
  ]

let kit_for_ship (ship : flagship) =
  match ship.id with
  | 1 ->
    [ { ekey = "missiles"; ename = "Missile Barrage"; cast_time = 1.55; cooldown = 9.0
      ; energy_cost = 22.0; priority = 2; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Multi (3, 1.05) }
    ; { ekey = "afterburner"; ename = "Afterburner"; cast_time = 0.75; cooldown = 13.0
      ; energy_cost = 15.0; priority = 1; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Haste (3.5, 1.5) }
    ]
  | 2 ->
    [ { ekey = "arcane_lance"; ename = "Arc Lance"; cast_time = 2.15; cooldown = 8.0
      ; energy_cost = 25.0; priority = 3; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Damage 3.9 }
    ; { ekey = "barrier"; ename = "Aether Barrier"; cast_time = 0.95; cooldown = 15.0
      ; energy_cost = 18.0; priority = 2; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Shield 0.24 }
    ; { ekey = "mending"; ename = "Aether Mending"; cast_time = 1.3; cooldown = 17.0
      ; energy_cost = 20.0; priority = 1; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 0.72; eff = E_Heal 0.11 }
    ]
  | 3 ->
    [ { ekey = "siege"; ename = "Siege Cannon"; cast_time = 2.55; cooldown = 9.0
      ; energy_cost = 25.0; priority = 3; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Damage 4.6 }
    ; { ekey = "brace"; ename = "Brace Plating"; cast_time = 0.95; cooldown = 15.0
      ; energy_cost = 15.0; priority = 2; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_DamageReduce (0.35, 3.0) }
    ; { ekey = "overload"; ename = "Reactor Overload"; cast_time = 0.9; cooldown = 19.0
      ; energy_cost = 18.0; priority = 4; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 0.45; eff = E_Haste (5.0, 1.45) }
    ]
  | 4 ->
    [ { ekey = "twin_rail"; ename = "Twin Railgun"; cast_time = 2.0; cooldown = 8.5
      ; energy_cost = 25.0; priority = 3; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Multi (2, 1.75) }
    ; { ekey = "cloak"; ename = "Phase Cloak"; cast_time = 0.7; cooldown = 15.0
      ; energy_cost = 15.0; priority = 2; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_DamageReduce (0.45, 2.8) }
    ; { ekey = "siphon"; ename = "Siphon Lance"; cast_time = 1.5; cooldown = 11.0
      ; energy_cost = 18.0; priority = 1; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Heal 0.08 }
    ]
  | -1 ->
    [ { ekey = "core_pulse"; ename = "Core Pulse"; cast_time = 2.0; cooldown = 7.5
      ; energy_cost = 22.0; priority = 2; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Damage 3.4 }
    ; { ekey = "ward"; ename = "Guardian Ward"; cast_time = 1.0; cooldown = 16.0
      ; energy_cost = 18.0; priority = 1; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Shield 0.20 }
    ; { ekey = "railgun"; ename = "Core Railgun"; cast_time = 2.55; cooldown = 7.0
      ; energy_cost = 30.0; priority = 4; min_phase = 2; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Damage 5.2 }
    ; { ekey = "nova_vent"; ename = "Nova Vent"; cast_time = 1.35; cooldown = 9.5
      ; energy_cost = 24.0; priority = 3; min_phase = 2; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Multi (2, 1.55) }
    ]
  | _ ->
    [ { ekey = "cannon"; ename = "Heavy Cannon"; cast_time = 2.0; cooldown = 9.0
      ; energy_cost = 20.0; priority = 2; min_phase = 1; min_hull_frac = 0.0
      ; max_hull_frac = 1.0; eff = E_Damage 3.5 }
    ]

let armor_for ship =
  match ship.id with
  | 3 -> 0.20
  | 4 -> 0.08
  | -1 -> 0.12
  | _ -> 0.0

let create_combatant side (ship : flagship) =
  let scaled_hull = max 1 (int_of_float (Float.round (float_of_int ship.hull *. hull_scale))) in
  let scaled_max = max 1 (int_of_float (Float.round (float_of_int ship.max_hull *. hull_scale))) in
  let power =
    if side = Player then Game_state.ship_effective_power ship
    else ship.base_power
  in
  let max_energy, energy_regen, energy_delay_time =
    if side = Player then energy_profile_for_ship ship
    else (100.0, 18.0, 0.8)
  in
  { side
  ; ship_id = ship.id
  ; name = ship.name
  ; color = ship.color_rgb
  ; unlocked_skills = ship.unlocked_skills
  ; hull = scaled_hull
  ; max_hull = scaled_max
  ; power
  ; armor = (if side = Enemy then armor_for ship else 0.0)
  ; shield = 0
  ; shield_until = 0.0
  ; energy = max_energy
  ; max_energy
  ; energy_regen
  ; energy_delay_time
  ; energy_regen_delay = 0.0
  ; evade_until = 0.0
  ; evade_start = -10.0
  ; immune_until = 0.0
  ; haste_until = 0.0
  ; haste_mult = 1.0
  ; slipstream_until = 0.0
  ; damage_reduction = 0.0
  ; damage_reduction_until = 0.0
  ; next_attack_crit = false
  ; overcharge_shots = 0
  ; charging = false
  ; charge_time = 0.0
  ; light_timer = 0.0
  ; heal_remaining = 0.0
  ; heal_rate = 0.0
  ; cast = None
  ; enemy_cds = []
  ; enemy_gcd = 0.0
  ; phase = 1
  ; last_hit_time = -10.0
  }

let create ~(player_ship : flagship) ~(enemy_ship : flagship) ~player_is_attacker ~seed =
  let player = create_combatant Player player_ship in
  let enemy = create_combatant Enemy enemy_ship in
  let enemy_kit = kit_for_ship enemy_ship @ basic_enemy_kit () in
  enemy.enemy_cds <-
    List.map
      (fun ab ->
        let initial =
          if ab.ekey = "__light" then 0.0
          else if ab.ekey = "__charge" then 1.2
          else if ab.priority >= 3 then 1.5
          else 0.4
        in
        (ab.ekey, initial))
      enemy_kit;
  { player
  ; enemy
  ; player_abilities = player_abilities_for player_ship
  ; gcd_remaining = 0.0
  ; elapsed = 0.0
  ; outcome = Ongoing
  ; outcome_time = 0.0
  ; events = []
  ; rng_state = (if seed = 0 then 0x51f15e else seed land 0x3fffffff)
  ; player_is_attacker
  ; enemy_kit
  }

let get_cooldown c ekey =
  match List.assoc_opt ekey c.enemy_cds with Some v -> v | None -> 0.0

let set_cooldown c ekey value =
  c.enemy_cds <- (ekey, value) :: List.remove_assoc ekey c.enemy_cds

let slipstream_active st now = now < st.player.slipstream_until

let ability_energy_cost st (ab : player_ability) =
  let now = st.elapsed in
  let base =
    if ab.kind = Shield && has_passive st.player AuxiliaryCore then ab.energy_cost *. 0.85
    else ab.energy_cost
  in
  let base = if slipstream_active st now then base *. 0.80 else base in
  max 1.0 base

let light_energy_cost st now =
  if slipstream_active st now then light_cost *. 0.60 else light_cost

let charge_drain_for st now =
  if slipstream_active st now then charge_drain_rate *. 0.60 else charge_drain_rate

let spend_energy st c amount =
  if c.energy +. 0.001 < amount then false
  else begin
    c.energy <- max 0.0 (c.energy -. amount);
    c.energy_regen_delay <- c.energy_delay_time;
    true
  end

let tick_energy c dt =
  if c.energy_regen_delay > 0.0 then
    c.energy_regen_delay <- max 0.0 (c.energy_regen_delay -. dt)
  else if c.energy < c.max_energy then
    c.energy <- min c.max_energy (c.energy +. (c.energy_regen *. dt))

let deal_damage st ~target ~base ~from_side ~crit_chance ~force_crit ~shield_mult =
  if st.outcome <> Ongoing then ()
  else begin
    let now = st.elapsed in
    if now < target.immune_until then add_event st (ImmuneTriggered target.side)
    else if now < target.evade_until then begin
      let perfect = now -. target.evade_start <= 0.30 in
      if perfect && target.side = Player then begin
        target.energy <- min target.max_energy (target.energy +. 8.0);
        target.next_attack_crit <- true;
        add_event st (PerfectEvade (Player, 8))
      end
      else add_event st (EvadeTriggered target.side)
    end
    else begin
      let raw, crit = roll_amount st ~base ~crit_chance ~force_crit in
      let reduction = effective_damage_reduction target now in
      let amount =
        if reduction <= 0.0 then raw
        else max 1 (int_of_float (Float.round (float_of_int raw *. (1.0 -. reduction))))
      in
      let remaining = ref amount in
      if target.shield > 0 && now < target.shield_until then begin
        let shield_damage =
          if shield_mult = 1.0 then !remaining
          else int_of_float (Float.round (float_of_int !remaining *. shield_mult))
        in
        let absorbed = min target.shield shield_damage in
        target.shield <- target.shield - absorbed;
        let hull_damage =
          if shield_mult = 1.0 then !remaining - absorbed
          else
            max 0
              (int_of_float
                 (Float.round
                    (float_of_int (shield_damage - absorbed) /. shield_mult)))
        in
        remaining := hull_damage;
        if absorbed > 0 then add_event st (ShieldBlocked (target.side, absorbed))
      end;
      if !remaining > 0 then begin
        target.hull <- max 0 (target.hull - !remaining);
        target.last_hit_time <- now;
        add_event st (DamageDealt (target.side, !remaining, crit))
      end;
      if target.hull <= 0 then begin
        add_event st (ShipDestroyed target.side);
        st.outcome <- if target.side = Enemy then PlayerWon else EnemyWon;
        st.outcome_time <- now;
        add_event st (BattleEnded st.outcome);
        if target.side = Enemy then st.enemy.cast <- None
      end;
      ignore from_side
    end
  end

let heal_combatant st target amount =
  if target.hull > 0 && amount > 0 then begin
    let before = target.hull in
    target.hull <- min target.max_hull (target.hull + amount);
    let healed = target.hull - before in
    if healed > 0 then add_event st (HealDone (target.side, healed))
  end

let gain_shield st target amount ~duration =
  let amount = max 1 amount in
  target.shield <- max target.shield (target.shield + amount);
  target.shield_until <- max target.shield_until (st.elapsed +. duration);
  add_event st (ShieldGained (target.side, amount))

let tick_cooldowns st dt =
  let haste = if st.elapsed < st.player.haste_until then 1.25 else 1.0 in
  let mult = haste in
  List.iter
    (fun (ab : player_ability) ->
      if ab.cooldown > 0.0 then
        ab.remaining <- max 0.0 (ab.remaining -. dt *. mult))
    st.player_abilities;
  st.gcd_remaining <- max 0.0 (st.gcd_remaining -. dt);
  List.iter
    (fun (key, cd) -> set_cooldown st.enemy key (max 0.0 (cd -. dt)))
    st.enemy.enemy_cds;
  st.enemy.enemy_gcd <- max 0.0 (st.enemy.enemy_gcd -. dt);
  st.player.light_timer <- max 0.0 (st.player.light_timer -. dt)

let tick_expiring st c dt =
  if c.shield > 0 && st.elapsed >= c.shield_until then c.shield <- 0;
  if c.damage_reduction_until > 0.0 && st.elapsed >= c.damage_reduction_until then begin
    c.damage_reduction <- 0.0;
    c.damage_reduction_until <- 0.0
  end;
  if c.heal_remaining > 0.0 && c.hull > 0 then begin
    let step = min c.heal_remaining (c.heal_rate *. dt) in
    let whole = int_of_float (Float.floor step) in
    if whole > 0 then begin
      let before = c.hull in
      c.hull <- min c.max_hull (c.hull + whole);
      let healed = c.hull - before in
      if healed > 0 then add_event st (HealDone (c.side, healed));
      c.heal_remaining <- c.heal_remaining -. float_of_int whole
    end;
    if c.heal_remaining <= 0.01 then begin
      c.heal_remaining <- 0.0;
      c.heal_rate <- 0.0
    end
  end

let enemy_ability_eligible enemy (ab : enemy_ability) =
  let hull_frac = float_of_int enemy.hull /. float_of_int (max 1 enemy.max_hull) in
  enemy.phase >= ab.min_phase
  && hull_frac >= ab.min_hull_frac
  && hull_frac <= ab.max_hull_frac
  && get_cooldown enemy ab.ekey <= 0.0
  && enemy.energy +. 0.001 >= ab.energy_cost

let choose_enemy_ability st =
  let eligible =
    st.enemy_kit
    |> List.filter (fun ab -> enemy_ability_eligible st.enemy ab)
  in
  List.fold_left
    (fun best ab ->
      match best with
      | None -> Some ab
      | Some b -> if ab.priority > b.priority then Some ab else best)
    None eligible

let resolve_enemy_effect st (ab : enemy_ability) =
  let enemy = st.enemy in
  let player = st.player in
  let now = st.elapsed in
  match ab.eff with
  | E_Damage mult ->
    let base = max 2 (int_of_float (Float.round (enemy.power *. weapon_power *. mult))) in
    deal_damage st ~target:player ~base ~from_side:Enemy ~crit_chance:0.05
      ~force_crit:false ~shield_mult:1.0
  | E_Multi (hits, mult) ->
    let base = max 2 (int_of_float (Float.round (enemy.power *. weapon_power *. mult))) in
    for _ = 1 to hits do
      if st.outcome = Ongoing then
        deal_damage st ~target:player ~base ~from_side:Enemy ~crit_chance:0.05
          ~force_crit:false ~shield_mult:1.0
    done
  | E_Shield frac ->
    gain_shield st enemy
      (int_of_float (Float.round (float_of_int enemy.max_hull *. frac))) ~duration:4.0
  | E_Heal frac ->
    heal_combatant st enemy
      (int_of_float (Float.round (float_of_int enemy.max_hull *. frac)))
  | E_Haste (duration, mult) ->
    enemy.haste_until <- now +. duration;
    enemy.haste_mult <- mult
  | E_DamageReduce (reduction, duration) ->
    enemy.damage_reduction <- reduction;
    enemy.damage_reduction_until <- now +. duration

let update_enemy_ai st dt =
  let enemy = st.enemy in
  if st.outcome = Ongoing then begin
    match enemy.cast with
    | Some cast ->
      if st.elapsed >= cast.cast_finishes then begin
        enemy.cast <- None;
        let ab = List.find_opt (fun a -> a.ekey = cast.cast_key) st.enemy_kit in
        (match ab with
         | Some ab ->
           set_cooldown enemy ab.ekey ab.cooldown;
           enemy.enemy_gcd <- max enemy.enemy_gcd 0.55;
           resolve_enemy_effect st ab
         | None -> ())
      end
    | None ->
      if enemy.enemy_gcd <= 0.0 && enemy.hull > 0 then begin
        match choose_enemy_ability st with
        | Some ab ->
          if spend_energy st enemy ab.energy_cost then begin
            let cast_speed =
              if enemy.ship_id = -1 && enemy.phase >= 2 then 0.8 else 1.0
            in
            let duration = ab.cast_time *. cast_speed in
            enemy.cast <-
              Some
                { cast_key = ab.ekey
                ; cast_name = ab.ename
                ; cast_started = st.elapsed
                ; cast_finishes = st.elapsed +. duration
                };
            add_event st (CastStarted (Enemy, ab.ename, duration))
          end
        | None -> ()
      end
  end;
  ignore dt

let check_phase_transition st =
  let enemy = st.enemy in
  if st.outcome = Ongoing && enemy.ship_id = -1 && enemy.phase = 1
     && enemy.hull * 2 <= enemy.max_hull
  then begin
    enemy.phase <- 2;
    enemy.cast <- None;
    enemy.enemy_gcd <- 0.5;
    add_event st (PhaseChanged 2)
  end

let fire_turret st ratio =
  let p = st.player in
  let overcharge = p.overcharge_shots > 0 in
  if overcharge then p.overcharge_shots <- p.overcharge_shots - 1;
  let forced_crit = overcharge || p.next_attack_crit in
  p.next_attack_crit <- false;
  let capacitors =
    if has_passive p OverchargedCapacitors then 1.15 else 1.0
  in
  let charge_mult = 1.0 +. (2.2 *. ratio) in
  let overcharge_mult = if overcharge then 1.50 else 1.0 in
  let base_float = p.power *. weapon_power *. capacitors *. charge_mult *. overcharge_mult in
  let base = max 1 (int_of_float (Float.round base_float)) in
  let shield_mult = if ratio > 0.0 then 2.0 else 1.0 in
  add_event st (TurretShot (Player, ratio));
  deal_damage st ~target:st.enemy ~base ~from_side:Player
    ~crit_chance:(player_crit_chance p) ~force_crit:forced_crit ~shield_mult;
  if has_passive p PlasmaSiphon && st.outcome = Ongoing then begin
    let siphon = max 1 (int_of_float (Float.round (float_of_int p.max_hull *. 0.015))) in
    let cap = int_of_float (Float.round (float_of_int p.max_hull *. 0.30)) in
    p.shield <- min cap (p.shield + siphon);
    p.shield_until <- max p.shield_until (st.elapsed +. 1.5)
  end

let press_light st =
  if st.outcome <> Ongoing then false
  else
    let p = st.player in
    if p.charging || p.light_timer > 0.0 then false
    else
      let cost = light_energy_cost st st.elapsed in
      if not (spend_energy st p cost) then false
      else begin
        let recovery =
          if slipstream_active st st.elapsed then light_recovery *. 0.65 else light_recovery
        in
        p.light_timer <- recovery;
        fire_turret st 0.0;
        true
      end

let clamp_float_opt v lo hi = max lo (min hi v)

let start_charge st =
  if st.outcome <> Ongoing then false
  else
    let p = st.player in
    if p.charging || p.energy <= 0.5 then false
    else begin
      p.charging <- true;
      p.charge_time <- 0.0;
      true
    end

let release_charge st =
  if st.outcome <> Ongoing then false
  else
    let p = st.player in
    if not p.charging then false
    else if p.charge_time < 0.08 then begin
      p.charging <- false;
      p.charge_time <- 0.0;
      false
    end
    else begin
      let ratio = clamp_float_opt (p.charge_time /. full_charge_time) 0.0 1.0 in
      p.charging <- false;
      p.charge_time <- 0.0;
      p.light_timer <- charge_release_recovery;
      fire_turret st ratio;
      true
    end

let cancel_charge st =
  let p = st.player in
  if p.charging then begin
    p.charging <- false;
    p.charge_time <- 0.0
  end

let update_player_charge st dt =
  let p = st.player in
  if p.charging && st.outcome = Ongoing then begin
    let drain = charge_drain_for st st.elapsed *. dt in
    if p.energy <= 0.001 then begin
      p.energy <- 0.0;
      p.charging <- false;
      p.charge_time <- 0.0;
      add_event st (ChargeFizzled Player)
    end
    else begin
      p.energy <- max 0.0 (p.energy -. drain);
      p.energy_regen_delay <- p.energy_delay_time;
      if p.energy <= 0.001 then begin
        p.energy <- 0.0;
        p.charging <- false;
        p.charge_time <- 0.0;
        add_event st (ChargeFizzled Player)
      end
      else begin
        let speed = if slipstream_active st st.elapsed then 1.35 else 1.0 in
        p.charge_time <- min full_charge_time (p.charge_time +. (dt *. speed))
      end
    end
  end

let update_overclock_drain st dt =
  let p = st.player in
  if st.outcome = Ongoing && st.elapsed < p.haste_until then begin
    let drain = 6.0 *. dt in
    if p.energy <= 0.001 then begin
      p.haste_until <- st.elapsed
    end
    else begin
      p.energy <- max 0.0 (p.energy -. drain);
      p.energy_regen_delay <- p.energy_delay_time;
      if p.energy <= 0.001 then begin
        p.energy <- 0.0;
        p.haste_until <- st.elapsed
      end
    end
  end

let update st dt =
  let dt = max 0.0 (min 0.05 dt) in
  if st.outcome <> Ongoing then st.elapsed <- st.elapsed +. dt
  else begin
    st.elapsed <- st.elapsed +. dt;
    tick_cooldowns st dt;
    tick_energy st.player dt;
    tick_energy st.enemy dt;
    tick_expiring st st.player dt;
    tick_expiring st st.enemy dt;
    update_player_charge st dt;
    update_overclock_drain st dt;
    update_enemy_ai st dt;
    check_phase_transition st
  end

let find_ability st aid =
  List.find_opt (fun ab -> ab.aid = aid) st.player_abilities

let use_ability st (kind : ability_id) =
  if st.outcome <> Ongoing then false
  else
    let ability = List.find_opt (fun ab -> ab.kind = kind) st.player_abilities in
    match ability with
    | None -> false
    | Some ab ->
      let cost = ability_energy_cost st ab in
      let cooldown_ok = ab.cooldown <= 0.0 || ab.remaining <= 0.0 in
      let interrupt_ok = kind <> Interrupt || st.enemy.cast <> None in
      if st.gcd_remaining > 0.0 || not cooldown_ok || not interrupt_ok
         || st.player.energy +. 0.001 < cost
      then false
      else begin
        let now = st.elapsed in
        let player = st.player in
        let enemy = st.enemy in
        let activated =
          match kind with
          | Shield ->
            cancel_charge st;
            if spend_energy st player cost then begin
              let amount = int_of_float (Float.round (float_of_int player.max_hull *. 0.30)) in
              gain_shield st player amount ~duration:2.5;
              true
            end else false
          | Evade ->
            cancel_charge st;
            if spend_energy st player cost then begin
              player.evade_start <- now;
              player.evade_until <- now +. 0.65;
              add_event st (EvadeTriggered Player);
              true
            end else false
          | Interrupt ->
            (match enemy.cast with
             | Some cast ->
               cancel_charge st;
               if spend_energy st player cost then begin
                 enemy.cast <- None;
                 let lockout =
                   match List.find_opt (fun a -> a.ekey = cast.cast_key) st.enemy_kit with
                   | Some a -> max 4.0 (a.cooldown *. 0.5)
                   | None -> 5.0
                 in
                 set_cooldown enemy cast.cast_key lockout;
                 enemy.enemy_gcd <- max enemy.enemy_gcd 0.8;
                 add_event st (CastInterrupted cast.cast_name);
                 true
               end else false
             | None -> false)
          | WarpSurgeSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              player.immune_until <- max player.immune_until (now +. 1.5);
              player.next_attack_crit <- true;
              add_event st (AbilityUsed (Player, ab.aname));
              true
            end else false
          | OverclockSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              player.haste_until <- now +. 5.0;
              player.haste_mult <- 1.8;
              add_event st (AbilityUsed (Player, ab.aname));
              true
            end else false
          | NaniteRepairSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              let heal_total =
                int_of_float (Float.round (float_of_int player.max_hull *. 0.25))
              in
              player.heal_remaining <- player.heal_remaining +. float_of_int heal_total;
              player.heal_rate <- 10.0 +. (float_of_int player.max_hull *. 0.03);
              let extra_shield =
                int_of_float (Float.round (float_of_int player.max_hull *. 0.15))
              in
              gain_shield st player extra_shield ~duration:3.0;
              add_event st (AbilityUsed (Player, ab.aname));
              true
            end else false
          | NovaSalvoSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              let base = int_of_float (Float.round (float_of_int (base_hit player) *. 3.4)) in
              let base =
                if has_passive player CoreRailgun then
                  int_of_float (Float.round (float_of_int base *. 1.15))
                else base
              in
              let force = player.next_attack_crit in
              player.next_attack_crit <- false;
              add_event st (AbilityUsed (Player, ab.aname));
              deal_damage st ~target:enemy ~base ~from_side:Player
                ~crit_chance:(player_crit_chance player) ~force_crit:force ~shield_mult:1.0;
              true
            end else false
          | SlipstreamSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              player.slipstream_until <- now +. 4.0;
              add_event st (AbilityUsed (Player, ab.aname));
              true
            end else false
          | CapacitorSurgeSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              let before = player.energy in
              player.energy <- min player.max_energy (player.energy +. 40.0);
              let restored = int_of_float (Float.round (player.energy -. before)) in
              if restored > 0 then add_event st (EnergyRestored (Player, restored));
              let extra_shield =
                int_of_float (Float.round (float_of_int player.max_hull *. 0.10))
              in
              gain_shield st player extra_shield ~duration:2.5;
              add_event st (AbilityUsed (Player, ab.aname));
              true
            end else false
          | OverchargeBarrageSkill ->
            cancel_charge st;
            if spend_energy st player cost then begin
              player.overcharge_shots <- player.overcharge_shots + 3;
              add_event st (AbilityUsed (Player, ab.aname));
              true
            end else false
        in
        if activated then begin
          if ab.cooldown > 0.0 then ab.remaining <- ab.cooldown;
          st.gcd_remaining <- 0.75
        end;
        activated
      end

let use_slot st index =
  match List.nth_opt st.player_abilities index with
  | Some ab -> use_ability st ab.kind
  | None -> false

let player_ability_ready st (ab : player_ability) =
  let cost = ability_energy_cost st ab in
  st.gcd_remaining <= 0.0
  && (ab.cooldown <= 0.0 || ab.remaining <= 0.0)
  && st.player.energy +. 0.001 >= cost
  && (ab.kind <> Interrupt || st.enemy.cast <> None)

let cast_progress st =
  match st.enemy.cast with
  | None -> None
  | Some cast ->
    let span = max 0.01 (cast.cast_finishes -. cast.cast_started) in
    let progress = (st.elapsed -. cast.cast_started) /. span in
    Some (cast.cast_name, max 0.0 (min 1.0 progress), max 0.0 (cast.cast_finishes -. st.elapsed))

let is_basic_key key =
  String.length key >= 2 && String.sub key 0 2 = "__"

let enemy_upcoming st =
  st.enemy_kit
  |> List.filter (fun ab -> st.enemy.phase >= ab.min_phase && not (is_basic_key ab.ekey))
  |> List.map (fun ab ->
         let cd = get_cooldown st.enemy ab.ekey in
         (ab.ename, cd, cd <= 0.0 && st.enemy.energy +. 0.001 >= ab.energy_cost))
  |> List.sort (fun (_, cda, _) (_, cdb, _) -> Float.compare cda cdb)

let hull_percent c =
  if c.max_hull <= 0 then 0.0
  else float_of_int c.hull /. float_of_int c.max_hull

let map_hull_from_battle battle_hull =
  if battle_hull <= 0 then 0
  else max 1 (int_of_float (Float.round (float_of_int battle_hull /. hull_scale)))

let status_line st =
  if st.outcome = PlayerWon then "VICTORY"
  else if st.outcome = EnemyWon then "DEFEATED"
  else if st.elapsed > 120.0 then "SUDDEN DEATH"
  else ""
