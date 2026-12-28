type t =
  | Cadet
  | Captain
  | Admiral

type config =
  { player_hull : int
  ; player_max_fuel : int
  ; player_fuel : int
  ; player_actions : int
  ; player_power : float
  ; player_metal : int
  ; player_research : int
  ; player_crystals : int
  ; rival_hull : int
  ; rival_max_fuel : int
  ; rival_fuel : int
  ; rival_actions : int
  ; rival_power : float
  ; rival_metal : int
  ; rival_research : int
  ; rival_crystals : int
  ; rival_count : int
  ; guardian_hull : int
  ; guardian_power : float
  ; picket_chance : int
  ; picket_hull : int
  ; picket_power : float
  ; deposit_mult : float
  ; harvest_metal : int
  ; harvest_research : int
  ; harvest_crystals : int
  ; refuel_amount : int
  ; ai_skill_level : int
  ; ai_aggression : float
  ; ai_crown_rush : int
  ; crown_hold_turns : int
  }

let config_of = function
  | Cadet ->
    { player_hull = 110
    ; player_max_fuel = 100
    ; player_fuel = 95
    ; player_actions = 3
    ; player_power = 16.0
    ; player_metal = 35
    ; player_research = 30
    ; player_crystals = 0
    ; rival_hull = 75
    ; rival_max_fuel = 100
    ; rival_fuel = 85
    ; rival_actions = 2
    ; rival_power = 11.0
    ; rival_metal = 12
    ; rival_research = 10
    ; rival_crystals = 0
    ; rival_count = 3
    ; guardian_hull = 120
    ; guardian_power = 26.0
    ; picket_chance = 25
    ; picket_hull = 55
    ; picket_power = 16.0
    ; deposit_mult = 1.15
    ; harvest_metal = 32
    ; harvest_research = 28
    ; harvest_crystals = 14
    ; refuel_amount = 40
    ; ai_skill_level = 0
    ; ai_aggression = 1.35
    ; ai_crown_rush = 0
    ; crown_hold_turns = 3
    }
  | Captain ->
    { player_hull = 100
    ; player_max_fuel = 100
    ; player_fuel = 90
    ; player_actions = 3
    ; player_power = 16.0
    ; player_metal = 25
    ; player_research = 20
    ; player_crystals = 0
    ; rival_hull = 95
    ; rival_max_fuel = 100
    ; rival_fuel = 90
    ; rival_actions = 2
    ; rival_power = 14.0
    ; rival_metal = 20
    ; rival_research = 20
    ; rival_crystals = 0
    ; rival_count = 3
    ; guardian_hull = 165
    ; guardian_power = 36.0
    ; picket_chance = 45
    ; picket_hull = 75
    ; picket_power = 20.0
    ; deposit_mult = 1.0
    ; harvest_metal = 28
    ; harvest_research = 24
    ; harvest_crystals = 12
    ; refuel_amount = 36
    ; ai_skill_level = 1
    ; ai_aggression = 1.15
    ; ai_crown_rush = 1
    ; crown_hold_turns = 5
    }
  | Admiral ->
    { player_hull = 80
    ; player_max_fuel = 90
    ; player_fuel = 70
    ; player_actions = 3
    ; player_power = 15.0
    ; player_metal = 15
    ; player_research = 10
    ; player_crystals = 0
    ; rival_hull = 120
    ; rival_max_fuel = 100
    ; rival_fuel = 95
    ; rival_actions = 3
    ; rival_power = 17.0
    ; rival_metal = 35
    ; rival_research = 30
    ; rival_crystals = 0
    ; rival_count = 4
    ; guardian_hull = 170
    ; guardian_power = 32.0
    ; picket_chance = 70
    ; picket_hull = 100
    ; picket_power = 26.0
    ; deposit_mult = 0.80
    ; harvest_metal = 22
    ; harvest_research = 18
    ; harvest_crystals = 10
    ; refuel_amount = 28
    ; ai_skill_level = 2
    ; ai_aggression = 1.0
    ; ai_crown_rush = 2
    ; crown_hold_turns = 5
    }

let label = function
  | Cadet -> "Cadet"
  | Captain -> "Captain"
  | Admiral -> "Admiral"

let short_label = function
  | Cadet -> "CADET"
  | Captain -> "CAPTAIN"
  | Admiral -> "ADMIRAL"

let key = function
  | Cadet -> "cadet"
  | Captain -> "captain"
  | Admiral -> "admiral"

let tagline = function
  | Cadet -> "Forgiving"
  | Captain -> "Balanced"
  | Admiral -> "Brutal"

let all = [ Cadet; Captain; Admiral ]

let of_key = function
  | "cadet" -> Cadet
  | "admiral" -> Admiral
  | _ -> Captain
