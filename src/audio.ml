open Js_of_ocaml

type js = Js.Unsafe.any

let global = Js.Unsafe.global

let get obj key = Js.Unsafe.get obj (Js.string key)
let set obj key value = Js.Unsafe.set obj (Js.string key) value
let call obj method_name args =
  Js.Unsafe.meth_call obj method_name (Array.of_list args)

let js_num value = Js.Unsafe.inject (Js.number_of_float value)
let js_str value = Js.Unsafe.inject (Js.string value)

let to_float value =
  Js.float_of_number (Js.Unsafe.coerce value)

let create_osc (ctx : js) kind : js =
  let osc = call ctx "createOscillator" [] in
  set osc "type" (js_str kind);
  osc

let create_gain (ctx : js) value : js =
  let gain = call ctx "createGain" [] in
  set (get gain "gain") "value" (js_num value);
  gain

let create_filter (ctx : js) kind freq q : js =
  let filter = call ctx "createBiquadFilter" [] in
  set filter "type" (js_str kind);
  set (get filter "frequency") "value" (js_num freq);
  set (get filter "Q") "value" (js_num q);
  filter

let connect (src : js) (dst : js) =
  ignore (call src "connect" [ dst ])

let midi_to_freq midi =
  440.0 *. (2.0 ** (float_of_int (midi - 69) /. 12.0))

let schedule_env gain_node ~time ~duration ~attack ~decay ~sustain ~release ~peak =
  let param = get gain_node "gain" in
  let attack_end = time +. min attack duration in
  let decay_end = min (time +. duration) (attack_end +. decay) in
  let sustain_start = max attack_end decay_end in
  ignore (call param "setValueAtTime" [ js_num 0.0001; js_num time ]);
  ignore (call param "linearRampToValueAtTime" [ js_num peak; js_num attack_end ]);
  ignore
    (call param "linearRampToValueAtTime"
       [ js_num (peak *. sustain); js_num sustain_start ]);
  ignore
    (call param "linearRampToValueAtTime"
       [ js_num (peak *. sustain); js_num (time +. duration) ]);
  ignore
    (call param "linearRampToValueAtTime"
       [ js_num 0.0001; js_num (time +. duration +. release) ])

type t =
  { ctx : js
  ; master : js
  ; pad_bus : js
  ; bass_bus : js
  ; arp_bus : js
  ; lead_bus : js
  ; drum_bus : js
  ; noise : js
  ; mutable enabled : bool
  ; mutable next_step_time : float
  ; mutable step : int
  }

let play_tone
    (st : t)
    ~(bus : js)
    ~kind
    ~freq
    ~time
    ~duration
    ~attack
    ~decay
    ~sustain
    ~release
    ~peak
    ~detune
  =
  let osc = create_osc st.ctx kind in
  let gain = create_gain st.ctx 0.0001 in
  ignore (call (get osc "frequency") "setValueAtTime" [ js_num freq; js_num time ]);
  if detune <> 0.0 then
    ignore (call (get osc "detune") "setValueAtTime" [ js_num detune; js_num time ]);
  schedule_env gain ~time ~duration ~attack ~decay ~sustain ~release ~peak;
  connect osc gain;
  connect gain bus;
  let stop_time = time +. duration +. release +. 0.08 in
  ignore (call osc "start" [ js_num time ]);
  ignore (call osc "stop" [ js_num stop_time ])

type chord =
  { bass : int
  ; pad : int list
  ; arp : int array
  }

(* Suspense pedal: every chord sounds over a low D drone *)
let chords =
  [| { bass = 38; pad = [ 50; 57; 62; 65 ]; arp = [| 62; 65; 69; 74 |] } (* Dm *)
   ; { bass = 38; pad = [ 50; 53; 58; 62 ]; arp = [| 62; 65; 70; 74 |] } (* Bb/D *)
   ; { bass = 38; pad = [ 50; 55; 58; 62 ]; arp = [| 62; 67; 70; 74 |] } (* Gm/D *)
   ; { bass = 38; pad = [ 50; 57; 61; 64 ]; arp = [| 57; 61; 64; 69 |] }  (* A7/D *)
  |]

let arp_order = [| 0; 2; 1; 3; 2; 1; 0; 2; 3; 1; 2; 3; 0; 1; 2; 3 |]

let bass_pattern = [| 0; 0; 0; 0; 0; 0; 12; 0 |]

(* Sparse, uneasy high motif with minor-second and tritone colour *)
let melody =
  [ (* Bars 1-2: Dm *)
    (0, 12, 74); (12, 4, 75); (16, 12, 74); (28, 4, 67)
  ; (* Bars 3-4: Bb/D *)
    (32, 12, 70); (44, 4, 69); (48, 12, 70); (60, 4, 68)
  ; (* Bars 5-6: Gm/D *)
    (64, 12, 67); (76, 4, 70); (80, 12, 69); (92, 4, 65)
  ; (* Bars 7-8: A7/D *)
    (96, 12, 73); (108, 4, 74); (112, 12, 73); (124, 4, 68)
  ]

let step_duration = 60.0 /. (92.0 *. 4.0) (* 92 BPM, tense ticking pulse *)
let bar_duration = 16.0 *. step_duration

let loop_steps = 128

let make_noise_buffer (ctx : js) =
  let sample_rate = to_float (get ctx "sampleRate") in
  let length = int_of_float (sample_rate *. 1.0) in
  let buffer = call ctx "createBuffer" [ js_num 1.0; js_num (float_of_int length); js_num sample_rate ] in
  let channel = call buffer "getChannelData" [ js_num 0.0 ] in
  let rng = ref 0x1234567 in
  for i = 0 to length - 1 do
    rng := (!rng * 1103515245 + 12345) land 0x7fffffff;
    let sample = (float_of_int ((!rng lsr 8) land 0xffff) /. 32767.5) -. 1.0 in
    set channel (string_of_int i) (js_num sample)
  done;
  buffer

let create_state () =
  let ctor =
    let modern = Js.Unsafe.get global (Js.string "AudioContext") in
    if Js.Optdef.test modern then modern
    else Js.Unsafe.get global (Js.string "webkitAudioContext")
  in
  let ctx : js = Js.Unsafe.new_obj ctor [||] in
  ignore (call ctx "resume" []);
  let master = create_gain ctx 0.30 in
  let compressor = call ctx "createDynamicsCompressor" [] in
  set (get compressor "threshold") "value" (js_num (-17.0));
  set (get compressor "knee") "value" (js_num 16.0);
  set (get compressor "ratio") "value" (js_num 4.5);
  set (get compressor "attack") "value" (js_num 0.006);
  set (get compressor "release") "value" (js_num 0.3);
  connect master compressor;
  connect compressor (get ctx "destination");
  let pad_bus = create_gain ctx 0.36 in
  let pad_filter = create_filter ctx "lowpass" 1000.0 1.1 in
  connect pad_bus pad_filter;
  connect pad_filter master;
  let bass_bus = create_gain ctx 0.36 in
  let bass_filter = create_filter ctx "lowpass" 420.0 1.0 in
  connect bass_bus bass_filter;
  connect bass_filter master;
  let arp_bus = create_gain ctx 0.17 in
  let arp_filter = create_filter ctx "lowpass" 1650.0 0.8 in
  connect arp_bus arp_filter;
  connect arp_filter master;
  let lead_bus = create_gain ctx 0.18 in
  let lead_filter = create_filter ctx "lowpass" 1200.0 0.8 in
  connect lead_bus lead_filter;
  connect lead_filter master;
  let drum_bus = create_gain ctx 0.26 in
  connect drum_bus master;
  let delay = call ctx "createDelay" [] in
  set (get delay "delayTime") "value" (js_num 0.652);
  let feedback = create_gain ctx 0.48 in
  let wet = create_gain ctx 0.42 in
  connect arp_filter delay;
  connect lead_filter delay;
  connect delay feedback;
  connect feedback delay;
  connect delay wet;
  connect wet master;
  let noise = make_noise_buffer ctx in
  let now = to_float (get ctx "currentTime") in
  (* Slow filter sweep on the pads for an uneasy breathing motion *)
  let pad_lfo = create_osc ctx "sine" in
  let pad_lfo_depth = create_gain ctx 230.0 in
  ignore (call (get pad_lfo "frequency") "setValueAtTime" [ js_num 0.055; js_num now ]);
  connect pad_lfo pad_lfo_depth;
  connect pad_lfo_depth (get pad_filter "frequency");
  ignore (call pad_lfo "start" [ js_num now ]);
  (* Deep beating drone that anchors the suspense pedal *)
  let make_drone freq detune_cents =
    let osc = create_osc ctx "sine" in
    let gain = create_gain ctx 0.038 in
    ignore (call (get osc "frequency") "setValueAtTime" [ js_num freq; js_num now ]);
    ignore (call (get osc "detune") "setValueAtTime" [ js_num detune_cents; js_num now ]);
    connect osc gain;
    connect gain master;
    ignore (call osc "start" [ js_num now ])
  in
  make_drone (midi_to_freq 38) (-4.0);
  make_drone (midi_to_freq 38) 5.0;
  make_drone (midi_to_freq 45) 3.0;
  { ctx
  ; master
  ; pad_bus
  ; bass_bus
  ; arp_bus
  ; lead_bus
  ; drum_bus
  ; noise
  ; enabled = true
  ; next_step_time = now +. 0.16
  ; step = 0
  }

let play_noise_burst st ~time ~duration ~filter_kind ~filter_freq ~q ~peak =
  let src = call st.ctx "createBufferSource" [] in
  set src "buffer" st.noise;
  let filt = create_filter st.ctx filter_kind filter_freq q in
  let gain = create_gain st.ctx 0.0001 in
  let param = get gain "gain" in
  ignore (call param "setValueAtTime" [ js_num 0.0001; js_num time ]);
  ignore (call param "linearRampToValueAtTime" [ js_num peak; js_num (time +. 0.005) ]);
  ignore (call param "linearRampToValueAtTime" [ js_num 0.0001; js_num (time +. duration) ]);
  connect src filt;
  connect filt gain;
  connect gain st.drum_bus;
  ignore (call src "start" [ js_num time ]);
  ignore (call src "stop" [ js_num (time +. duration +. 0.04) ])

let schedule_kick st time =
  let osc = create_osc st.ctx "sine" in
  let gain = create_gain st.ctx 0.0001 in
  let freq = get osc "frequency" in
  ignore (call freq "setValueAtTime" [ js_num 118.0; js_num time ]);
  ignore (call freq "exponentialRampToValueAtTime" [ js_num 42.0; js_num (time +. 0.14) ]);
  let param = get gain "gain" in
  ignore (call param "setValueAtTime" [ js_num 0.0001; js_num time ]);
  ignore (call param "linearRampToValueAtTime" [ js_num 0.95; js_num (time +. 0.008) ]);
  ignore (call param "exponentialRampToValueAtTime" [ js_num 0.0001; js_num (time +. 0.26) ]);
  connect osc gain;
  connect gain st.drum_bus;
  ignore (call osc "start" [ js_num time ]);
  ignore (call osc "stop" [ js_num (time +. 0.28) ])

let schedule_snare st time =
  play_noise_burst st ~time ~duration:0.26 ~filter_kind:"bandpass" ~filter_freq:1050.0 ~q:0.6 ~peak:0.22;
  let osc = create_osc st.ctx "triangle" in
  let gain = create_gain st.ctx 0.0001 in
  ignore (call (get osc "frequency") "setValueAtTime" [ js_num 140.0; js_num time ]);
  ignore (call (get osc "frequency") "exponentialRampToValueAtTime" [ js_num 78.0; js_num (time +. 0.14) ]);
  let param = get gain "gain" in
  ignore (call param "setValueAtTime" [ js_num 0.0001; js_num time ]);
  ignore (call param "linearRampToValueAtTime" [ js_num 0.14; js_num (time +. 0.005) ]);
  ignore (call param "linearRampToValueAtTime" [ js_num 0.0001; js_num (time +. 0.15) ]);
  connect osc gain;
  connect gain st.drum_bus;
  ignore (call osc "start" [ js_num time ]);
  ignore (call osc "stop" [ js_num (time +. 0.17) ])

let schedule_hat st ~accent time =
  play_noise_burst st ~time ~duration:0.05 ~filter_kind:"highpass"
    ~filter_freq:7000.0 ~q:1.5 ~peak:(if accent then 0.075 else 0.035)

let schedule_pad st chord time =
  let duration = (2.0 *. bar_duration) -. 0.12 in
  List.iter
    (fun midi ->
      let freq = midi_to_freq midi in
      play_tone st ~bus:st.pad_bus ~kind:"sawtooth" ~freq ~time ~duration
        ~attack:0.70 ~decay:1.1 ~sustain:0.70 ~release:1.1 ~peak:0.18 ~detune:0.0;
      play_tone st ~bus:st.pad_bus ~kind:"triangle" ~freq ~time ~duration
        ~attack:0.80 ~decay:1.0 ~sustain:0.66 ~release:1.15 ~peak:0.12 ~detune:7.0;
      play_tone st ~bus:st.pad_bus ~kind:"sine" ~freq:(midi_to_freq (midi + 12))
        ~time ~duration ~attack:0.95 ~decay:1.05 ~sustain:0.55 ~release:1.2 ~peak:0.04 ~detune:0.0)
    chord.pad

let schedule_lead st midi duration_steps time =
  let freq = midi_to_freq midi in
  let duration = max 0.20 ((float_of_int duration_steps *. step_duration) -. 0.08) in
  play_tone st ~bus:st.lead_bus ~kind:"triangle" ~freq ~time ~duration
    ~attack:0.12 ~decay:0.35 ~sustain:0.78 ~release:0.55 ~peak:0.14 ~detune:0.0;
  play_tone st ~bus:st.lead_bus ~kind:"sine" ~freq:(freq *. 2.0) ~time ~duration
    ~attack:0.16 ~decay:0.3 ~sustain:0.62 ~release:0.6 ~peak:0.045 ~detune:0.0;
  play_tone st ~bus:st.lead_bus ~kind:"sawtooth" ~freq ~time ~duration
    ~attack:0.10 ~decay:0.35 ~sustain:0.65 ~release:0.5 ~peak:0.055 ~detune:(-5.0)

let schedule_step st step time =
  let bar = (step / 16) mod 8 in
  let chord = chords.(bar / 2) in
  let s = step mod 16 in
  if s = 0 && bar mod 2 = 0 then schedule_pad st chord time;
  if s mod 2 = 0 then begin
    let idx = s / 2 in
    let offset = bass_pattern.(idx) in
    let note = chord.bass + offset in
    let freq = midi_to_freq note in
    play_tone st ~bus:st.bass_bus ~kind:"sawtooth" ~freq
      ~time ~duration:0.27 ~attack:0.008 ~decay:0.07 ~sustain:0.78 ~release:0.12
      ~peak:0.30 ~detune:0.0;
    play_tone st ~bus:st.bass_bus ~kind:"sawtooth" ~freq
      ~time ~duration:0.27 ~attack:0.01 ~decay:0.08 ~sustain:0.72 ~release:0.12
      ~peak:0.14 ~detune:(-7.0)
  end;
  let arp_idx = arp_order.(s) in
  let arp_note = chord.arp.(arp_idx) + (if bar mod 2 = 1 && s >= 8 then 12 else 0) in
  let arp_freq = midi_to_freq arp_note in
  play_tone st ~bus:st.arp_bus ~kind:"sawtooth" ~freq:arp_freq
    ~time ~duration:0.10 ~attack:0.005 ~decay:0.06 ~sustain:0.34 ~release:0.18
    ~peak:0.055 ~detune:(-4.0);
  play_tone st ~bus:st.arp_bus ~kind:"sawtooth" ~freq:arp_freq
    ~time ~duration:0.10 ~attack:0.005 ~decay:0.06 ~sustain:0.34 ~release:0.18
    ~peak:0.045 ~detune:4.0;
  List.iter
    (fun (start_step, dur_steps, midi) ->
      if start_step = step then schedule_lead st midi dur_steps time)
    melody;
  (* Slow heartbeat kick and clock-like ticks; no driving backbeat *)
  if s = 0 || s = 8 then schedule_kick st time;
  if s = 12 && bar mod 2 = 1 then schedule_snare st time;
  if s mod 4 = 2 then schedule_hat st ~accent:false time

let state : t option ref = ref None

let start () =
  match !state with
  | None ->
    let created = create_state () in
    state := Some created
  | Some st ->
    if st.enabled then ignore (call st.ctx "resume" [])

let set_enabled enabled =
  match !state with
  | None -> if enabled then start ()
  | Some st ->
    st.enabled <- enabled;
    set (get st.master "gain") "value" (js_num (if enabled then 0.30 else 0.0));
    if enabled then begin
      ignore (call st.ctx "resume" []);
      let now = to_float (get st.ctx "currentTime") in
      st.next_step_time <- now +. 0.08
    end

let is_enabled () =
  match !state with
  | Some st -> st.enabled
  | None -> true

let toggle () =
  let next = not (is_enabled ()) in
  set_enabled next;
  next

let update () =
  match !state with
  | None -> ()
  | Some st when not st.enabled -> ()
  | Some st ->
    let now = to_float (get st.ctx "currentTime") in
    if st.next_step_time < now -. 0.25 then
      st.next_step_time <- now +. 0.06;
    let horizon = now +. 0.20 in
    let guard = ref 0 in
    while st.next_step_time < horizon && !guard < 64 do
      schedule_step st st.step st.next_step_time;
      st.step <- (st.step + 1) mod loop_steps;
      st.next_step_time <- st.next_step_time +. step_duration;
      incr guard
    done

(* ---------- Sound effects ---------- *)

let ready_state () =
  match !state with
  | Some st when st.enabled -> Some st
  | _ -> None

let sfx_now st = to_float (get st.ctx "currentTime") +. 0.006

let with_sfx f =
  match ready_state () with
  | Some st -> f st
  | None -> ()

let sfx_blip
    ?(kind = "triangle")
    ?(attack = 0.005)
    ?(decay = 0.05)
    ?(sustain = 0.35)
    ?(release = 0.22)
    ?(detune = 0.0)
    st
    ~time
    ~freq
    ~duration
    ~peak
  =
  play_tone st ~bus:st.master ~kind ~freq ~time ~duration ~attack ~decay
    ~sustain ~release ~peak ~detune

let sfx_sweep ?(kind = "sawtooth") st ~time ~start_freq ~end_freq ~duration ~attack ~peak =
  let osc = create_osc st.ctx kind in
  let gain = create_gain st.ctx 0.0001 in
  let freq = get osc "frequency" in
  ignore (call freq "setValueAtTime" [ js_num start_freq; js_num time ]);
  ignore
    (call freq "exponentialRampToValueAtTime"
       [ js_num end_freq; js_num (time +. duration) ]);
  let param = get gain "gain" in
  ignore (call param "setValueAtTime" [ js_num 0.0001; js_num time ]);
  ignore (call param "linearRampToValueAtTime" [ js_num peak; js_num (time +. attack) ]);
  ignore
    (call param "linearRampToValueAtTime" [ js_num 0.0001; js_num (time +. duration) ]);
  connect osc gain;
  connect gain st.master;
  ignore (call osc "start" [ js_num time ]);
  ignore (call osc "stop" [ js_num (time +. duration +. 0.06) ])

let sfx_noise st ~time ~duration ~kind ~start_freq ~end_freq ~q ~peak ~attack =
  let src = call st.ctx "createBufferSource" [] in
  set src "buffer" st.noise;
  let filt = create_filter st.ctx kind start_freq q in
  if end_freq <> start_freq then
    ignore
      (call (get filt "frequency") "exponentialRampToValueAtTime"
         [ js_num end_freq; js_num (time +. duration) ]);
  let gain = create_gain st.ctx 0.0001 in
  let param = get gain "gain" in
  ignore (call param "setValueAtTime" [ js_num 0.0001; js_num time ]);
  ignore (call param "linearRampToValueAtTime" [ js_num peak; js_num (time +. attack) ]);
  ignore
    (call param "linearRampToValueAtTime" [ js_num 0.0001; js_num (time +. duration) ]);
  connect src filt;
  connect filt gain;
  connect gain st.master;
  ignore (call src "start" [ js_num time ]);
  ignore (call src "stop" [ js_num (time +. duration +. 0.05) ])

let sfx_move () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_noise st ~time:t ~duration:0.18 ~kind:"bandpass" ~start_freq:380.0
        ~end_freq:950.0 ~q:0.8 ~peak:0.09 ~attack:0.035;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:150.0 ~end_freq:75.0
        ~duration:0.16 ~attack:0.03 ~peak:0.10)

let sfx_harvest () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ 523.25; 659.25; 783.99; 1046.5 ] in
      List.iteri
        (fun i freq ->
          let tt = t +. (float_of_int i *. 0.055) in
          sfx_blip ~kind:"triangle" ~release:0.28 st ~time:tt ~freq ~duration:0.12 ~peak:0.24;
          sfx_blip ~kind:"sine" st ~time:tt ~freq:(freq *. 2.0) ~duration:0.12 ~peak:0.06)
        notes;
      sfx_noise st ~time:t ~duration:0.09 ~kind:"highpass" ~start_freq:5200.0
        ~end_freq:5200.0 ~q:1.0 ~peak:0.05 ~attack:0.01)

let sfx_refuel () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:170.0 ~end_freq:520.0
        ~duration:0.30 ~attack:0.02 ~peak:0.20;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:340.0 ~end_freq:1040.0
        ~duration:0.30 ~attack:0.025 ~peak:0.10;
      sfx_noise st ~time:t ~duration:0.26 ~kind:"bandpass" ~start_freq:600.0
        ~end_freq:2000.0 ~q:1.2 ~peak:0.09 ~attack:0.03)

let laser_toggle = ref false

let sfx_laser () =
  with_sfx (fun st ->
      let t = sfx_now st in
      laser_toggle := not !laser_toggle;
      let hi = if !laser_toggle then 1550.0 else 1300.0 in
      let lo = if !laser_toggle then 210.0 else 170.0 in
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:hi ~end_freq:lo
        ~duration:0.13 ~attack:0.002 ~peak:0.32;
      sfx_sweep ~kind:"square" st ~time:t ~start_freq:(hi *. 0.55) ~end_freq:(lo *. 0.7)
        ~duration:0.11 ~attack:0.002 ~peak:0.12;
      sfx_noise st ~time:t ~duration:0.08 ~kind:"highpass" ~start_freq:1800.0
        ~end_freq:600.0 ~q:0.8 ~peak:0.09 ~attack:0.002)

let sfx_explosion ?(delay = 0.0) () =
  with_sfx (fun st ->
      let t = sfx_now st +. delay in
      sfx_noise st ~time:t ~duration:0.70 ~kind:"lowpass" ~start_freq:1400.0
        ~end_freq:90.0 ~q:0.7 ~peak:0.72 ~attack:0.012;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:120.0 ~end_freq:32.0
        ~duration:0.55 ~attack:0.012 ~peak:0.60;
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:90.0 ~end_freq:40.0
        ~duration:0.40 ~attack:0.012 ~peak:0.18)

let sfx_evolve () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ 293.66; 440.0; 587.33; 880.0 ] in
      List.iteri
        (fun i freq ->
          let tt = t +. (float_of_int i *. 0.055) in
          sfx_blip ~kind:"triangle" ~release:0.3 st ~time:tt ~freq ~duration:0.14 ~peak:0.22;
          sfx_blip ~kind:"sawtooth" ~release:0.3 st ~time:tt ~freq ~duration:0.14 ~peak:0.07)
        notes;
      sfx_noise st ~time:(t +. 0.16) ~duration:0.16 ~kind:"highpass" ~start_freq:4200.0
        ~end_freq:4200.0 ~q:1.0 ~peak:0.06 ~attack:0.02)

let sfx_anomaly () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ 880.0; 1174.66; 830.61 ] in
      List.iteri
        (fun i freq ->
          let tt = t +. (float_of_int i *. 0.13) in
          sfx_blip ~kind:"sine" ~release:0.45 st ~time:tt ~freq ~duration:0.25 ~peak:0.17;
          sfx_blip ~kind:"triangle" ~release:0.45 st ~time:tt ~freq:(freq *. 0.5)
            ~duration:0.25 ~peak:0.06)
        notes;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:420.0 ~end_freq:1260.0
        ~duration:0.42 ~attack:0.06 ~peak:0.05)

let sfx_warp () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:200.0 ~end_freq:2100.0
        ~duration:0.48 ~attack:0.06 ~peak:0.22;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:400.0 ~end_freq:2400.0
        ~duration:0.48 ~attack:0.07 ~peak:0.10;
      sfx_noise st ~time:t ~duration:0.45 ~kind:"bandpass" ~start_freq:300.0
        ~end_freq:3200.0 ~q:1.2 ~peak:0.10 ~attack:0.06)

let sfx_overclock () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ 880.0; 1046.5; 1318.5; 1760.0 ] in
      List.iteri
        (fun i freq ->
          sfx_blip ~kind:"square" ~release:0.16 st ~time:(t +. (float_of_int i *. 0.042))
            ~freq ~duration:0.08 ~peak:0.12)
        notes;
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:300.0 ~end_freq:1250.0
        ~duration:0.24 ~attack:0.02 ~peak:0.13)

let sfx_repair () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ 329.63; 392.0; 523.25; 659.25 ] in
      List.iteri
        (fun i freq ->
          sfx_blip ~kind:"triangle" ~release:0.32 st ~time:(t +. (float_of_int i *. 0.075))
            ~freq ~duration:0.16 ~peak:0.18;
          sfx_blip ~kind:"sine" ~release:0.32 st ~time:(t +. (float_of_int i *. 0.075))
            ~freq:(freq *. 2.0) ~duration:0.16 ~peak:0.05)
        notes)

let sfx_nova () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:90.0 ~end_freq:880.0
        ~duration:0.52 ~attack:0.10 ~peak:0.24;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:180.0 ~end_freq:1760.0
        ~duration:0.50 ~attack:0.12 ~peak:0.11;
      sfx_blip ~kind:"triangle" ~release:0.35 st ~time:(t +. 0.50) ~freq:1318.5 ~duration:0.18 ~peak:0.14)

let sfx_coronation_start () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:65.0 ~end_freq:38.0
        ~duration:0.9 ~attack:0.015 ~peak:0.60;
      sfx_noise st ~time:t ~duration:0.8 ~kind:"lowpass" ~start_freq:800.0
        ~end_freq:70.0 ~q:0.7 ~peak:0.32 ~attack:0.02;
      let chord = [ 293.66; 440.0; 587.33 ] in
      List.iter
        (fun freq ->
          sfx_blip ~kind:"triangle" ~attack:0.08 ~decay:0.3 ~sustain:0.7 ~release:0.8 st
            ~time:(t +. 0.08) ~freq ~duration:0.65 ~peak:0.14)
        chord)

let sfx_coronation_tick () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:85.0 ~end_freq:45.0
        ~duration:0.3 ~attack:0.012 ~peak:0.26;
      sfx_noise st ~time:t ~duration:0.05 ~kind:"highpass" ~start_freq:3000.0
        ~end_freq:3000.0 ~q:1.4 ~peak:0.05 ~attack:0.004)

let sfx_victory () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ (0.0, 293.66); (0.12, 440.0); (0.24, 587.33); (0.36, 739.99); (0.62, 880.0) ] in
      List.iter
        (fun (dt, freq) ->
          let tt = t +. dt in
          sfx_blip ~kind:"sawtooth" ~attack:0.01 ~decay:0.1 ~sustain:0.7 ~release:0.45 st
            ~time:tt ~freq ~duration:0.3 ~peak:0.15;
          sfx_blip ~kind:"triangle" ~attack:0.01 ~decay:0.1 ~sustain:0.7 ~release:0.45 st
            ~time:tt ~freq ~duration:0.3 ~peak:0.20;
          sfx_blip ~kind:"sine" st ~time:tt ~freq:(freq *. 0.5) ~duration:0.3 ~peak:0.06)
        notes)

let sfx_defeat () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_explosion ~delay:0.10 ();
      let notes = [ (0.0, 440.0); (0.28, 349.23); (0.56, 293.66); (0.88, 220.0) ] in
      List.iter
        (fun (dt, freq) ->
          let tt = t +. dt in
          sfx_blip ~kind:"sawtooth" ~attack:0.02 ~decay:0.12 ~sustain:0.7 ~release:0.45 st
            ~time:tt ~freq ~duration:0.32 ~peak:0.16;
          sfx_blip ~kind:"triangle" ~attack:0.02 ~decay:0.12 ~sustain:0.7 ~release:0.45 st
            ~time:tt ~freq:(freq *. 0.5) ~duration:0.32 ~peak:0.10)
        notes)

let sfx_start () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_noise st ~time:t ~duration:0.5 ~kind:"bandpass" ~start_freq:220.0
        ~end_freq:2400.0 ~q:1.0 ~peak:0.10 ~attack:0.06;
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:100.0 ~end_freq:420.0
        ~duration:0.42 ~attack:0.05 ~peak:0.10)

(* ---------- Battle-specific SFX ---------- *)

let sfx_auto ~enemy () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let hi = if enemy then 620.0 else 900.0 in
      let lo = if enemy then 230.0 else 360.0 in
      sfx_sweep ~kind:"square" st ~time:t ~start_freq:hi ~end_freq:lo
        ~duration:0.08 ~attack:0.003 ~peak:(if enemy then 0.045 else 0.065))

let sfx_hit ~crit () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_noise st ~time:t ~duration:0.12 ~kind:"bandpass"
        ~start_freq:(if crit then 1500.0 else 900.0)
        ~end_freq:(if crit then 500.0 else 320.0) ~q:0.9
        ~peak:(if crit then 0.16 else 0.095) ~attack:0.002;
      sfx_sweep ~kind:"sine" st ~time:t
        ~start_freq:(if crit then 220.0 else 150.0) ~end_freq:60.0
        ~duration:0.12 ~attack:0.002 ~peak:(if crit then 0.18 else 0.09))

let sfx_shield () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:520.0 ~end_freq:780.0
        ~duration:0.25 ~attack:0.015 ~peak:0.12;
      sfx_sweep ~kind:"triangle" st ~time:t ~start_freq:1040.0 ~end_freq:1560.0
        ~duration:0.22 ~attack:0.02 ~peak:0.045;
      sfx_noise st ~time:t ~duration:0.16 ~kind:"highpass" ~start_freq:3200.0
        ~end_freq:4600.0 ~q:1.0 ~peak:0.045 ~attack:0.02)

let sfx_evade () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_noise st ~time:t ~duration:0.22 ~kind:"bandpass" ~start_freq:1100.0
        ~end_freq:4200.0 ~q:1.4 ~peak:0.11 ~attack:0.02;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:620.0 ~end_freq:1700.0
        ~duration:0.18 ~attack:0.015 ~peak:0.045)

let sfx_interrupt () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"square" st ~time:t ~start_freq:1450.0 ~end_freq:130.0
        ~duration:0.18 ~attack:0.002 ~peak:0.16;
      sfx_noise st ~time:t ~duration:0.12 ~kind:"highpass" ~start_freq:2600.0
        ~end_freq:700.0 ~q:0.9 ~peak:0.10 ~attack:0.002)

let sfx_cast_warn () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:210.0 ~end_freq:265.0
        ~duration:0.24 ~attack:0.01 ~peak:0.075;
      sfx_sweep ~kind:"triangle" st ~time:t ~start_freq:420.0 ~end_freq:530.0
        ~duration:0.22 ~attack:0.01 ~peak:0.03)

let sfx_charge_shot () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"sawtooth" st ~time:t ~start_freq:1500.0 ~end_freq:160.0
        ~duration:0.34 ~attack:0.004 ~peak:0.30;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:180.0 ~end_freq:48.0
        ~duration:0.34 ~attack:0.004 ~peak:0.26;
      sfx_noise st ~time:t ~duration:0.24 ~kind:"bandpass" ~start_freq:1000.0
        ~end_freq:220.0 ~q:0.8 ~peak:0.18 ~attack:0.004)

let sfx_fizzle () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_sweep ~kind:"square" st ~time:t ~start_freq:320.0 ~end_freq:75.0
        ~duration:0.22 ~attack:0.004 ~peak:0.10;
      sfx_noise st ~time:t ~duration:0.12 ~kind:"lowpass" ~start_freq:900.0
        ~end_freq:300.0 ~q:0.7 ~peak:0.06 ~attack:0.005)

let sfx_perfect_evade () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_noise st ~time:t ~duration:0.22 ~kind:"bandpass" ~start_freq:1400.0
        ~end_freq:5200.0 ~q:1.6 ~peak:0.12 ~attack:0.015;
      sfx_blip ~kind:"triangle" ~release:0.3 st ~time:t ~freq:1046.5 ~duration:0.12 ~peak:0.12;
      sfx_blip ~kind:"triangle" ~release:0.35 st ~time:(t +. 0.07) ~freq:1568.0 ~duration:0.14 ~peak:0.12;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:760.0 ~end_freq:2000.0
        ~duration:0.2 ~attack:0.02 ~peak:0.06)

let sfx_energy_restore () =
  with_sfx (fun st ->
      let t = sfx_now st in
      List.iteri
        (fun i freq ->
          sfx_blip ~kind:"sine" ~release:0.28 st ~time:(t +. (float_of_int i *. 0.055))
            ~freq ~duration:0.14 ~peak:0.14)
        [ 523.25; 659.25; 783.99; 1046.5 ])

let sfx_slipstream () =
  with_sfx (fun st ->
      let t = sfx_now st in
      sfx_noise st ~time:t ~duration:0.3 ~kind:"bandpass" ~start_freq:520.0
        ~end_freq:2800.0 ~q:1.2 ~peak:0.10 ~attack:0.03;
      sfx_sweep ~kind:"sine" st ~time:t ~start_freq:380.0 ~end_freq:1650.0
        ~duration:0.26 ~attack:0.02 ~peak:0.07)

let sfx_battle_win () =
  with_sfx (fun st ->
      let t = sfx_now st in
      let notes = [ 440.0; 587.33; 739.99; 880.0 ] in
      List.iteri
        (fun i freq ->
          let tt = t +. (float_of_int i *. 0.09) in
          sfx_blip ~kind:"triangle" ~release:0.35 st ~time:tt ~freq ~duration:0.18 ~peak:0.16;
          sfx_blip ~kind:"sawtooth" ~release:0.3 st ~time:tt ~freq ~duration:0.18 ~peak:0.06)
        notes)
