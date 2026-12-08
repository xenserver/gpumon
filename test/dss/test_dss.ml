(* Tests for Gpumon_dss: GPU discovery and datasource generation, driven by a
   fake NVML instead of the driver. *)

open OUnit2

(* A K1 is in gpumon's default config: vendor 0x10de, device 0x0ff2. *)
let k1_pci_device_id = 0x0ff210del

type card = {
    bus_id: string
  ; pci_device_id: int32
  ; memory: Nvml.memory_info
  ; temperature: int
  ; power: int
  ; utilisation: Nvml.utilization
  ; mutable refuses: call list  (** NVML calls this card refuses *)
}

and call =
  | Handle
  | Pci
  | Persistence
  | Memory
  | Temperature
  | Power
  | Utilisation

let card ?(pci_device_id = k1_pci_device_id) ?(refuses = []) n =
  {
    bus_id= Printf.sprintf "00000000:%02X:00.0" n
  ; pci_device_id
  ; memory= {total= 1000L; free= Int64.of_int (100 * n); used= 7L}
  ; temperature= 40 + n
  ; power= 100_000 + n
  ; utilisation= {gpu= 10 * n; memory= n}
  ; refuses
  }

(* NVML's error string for NVML_ERROR_NOT_SUPPORTED, which the stubs raise
   as Failure. *)
let nvml c call x =
  if List.mem call c.refuses then failwith "Not Supported" else x

module Fake = struct
  type interface = {cards: card array; mutable persistent: string list}

  type device = card

  let device_get_count h = Array.length h.cards

  let device_get_handle_by_index h i = nvml h.cards.(i) Handle h.cards.(i)

  let device_get_pci_info _ c =
    nvml c Pci
      {
        Nvml.bus_id= c.bus_id
      ; domain= 0l
      ; bus= 0l
      ; device= 0l
      ; pci_device_id= c.pci_device_id
      ; pci_subsystem_id= 0l
      }

  let device_set_persistence_mode h c _ =
    nvml c Persistence () ;
    h.persistent <- c.bus_id :: h.persistent

  let device_get_memory_info _ c = nvml c Memory c.memory

  let device_get_temperature _ c = nvml c Temperature c.temperature

  let device_get_power_usage _ c = nvml c Power c.power

  let device_get_utilization_rates _ c = nvml c Utilisation c.utilisation
end

module Dss = Gpumon_dss.Make (Fake)

let all_metrics =
  let open Gpumon_config in
  ([Free; Used], [Temperature; PowerUsage], [Compute; MemoryIO])

let required_metrics (pci : Nvml.pci_info) =
  if pci.pci_device_id = k1_pci_device_id then Some all_metrics else None

let host cards =
  (* Forget which calls failed in earlier tests. *)
  Hashtbl.reset Dss.failing ;
  {Fake.cards= Array.of_list cards; persistent= []}

let report h =
  let gpus = Dss.get_gpus ~required_metrics h in
  Dss.generate_all_gpu_dss h gpus

let string_of_value = function
  | Rrd.VT_Int64 i ->
      Int64.to_string i
  | Rrd.VT_Float f ->
      Printf.sprintf "%g" f
  | Rrd.VT_Unknown ->
      "unknown"

let describe (owner, (ds : Ds.ds)) =
  Printf.sprintf "%s %s=%s %s [%g,%g]"
    (match owner with Rrd.Host -> "host" | _ -> "other")
    ds.ds_name
    (string_of_value ds.ds_value)
    ds.ds_units ds.ds_min ds.ds_max

let assert_report ~msg expected actual =
  assert_equal ~msg
    ~printer:(fun l -> "\n" ^ String.concat "\n" l)
    expected (List.map describe actual)

(* Everything one healthy K1 publishes, in the order gpumon emits it. *)
let expected_card n =
  let bus = Printf.sprintf "00000000/%02x/00.0" n in
  [
    Printf.sprintf "host gpu_memory_free_%s=%d B [-inf,inf]" bus (100 * n)
  ; Printf.sprintf "host gpu_memory_used_%s=7 B [-inf,inf]" bus
  ; Printf.sprintf "host gpu_temperature_%s=%d °C [-inf,inf]" bus (40 + n)
  ; Printf.sprintf "host gpu_power_usage_%s=%d mW [-inf,inf]" bus (100_000 + n)
  ; Printf.sprintf "host gpu_utilisation_compute_%s=%g (fraction) [0,1]" bus
      (float_of_int (10 * n) /. 100.)
  ; Printf.sprintf "host gpu_utilisation_memory_io_%s=%g (fraction) [0,1]" bus
      (float_of_int n /. 100.)
  ]

(* (d) Without MIG every call succeeds: the report is exactly what gpumon
   published before CA-433505, card for card and value for value. A card
   that is not in the config is skipped. *)
let test_no_mig_unchanged _ =
  let other = card ~pci_device_id:0x12345678l 3 in
  let h = host [card 1; other; card 2] in
  assert_report ~msg:"report without MIG"
    (expected_card 2 @ expected_card 1)
    (report h) ;
  assert_equal ~msg:"persistence mode set on monitored cards only"
    ~printer:(String.concat ",")
    ["00000000:01:00.0"; "00000000:02:00.0"]
    (List.sort compare h.persistent)

(* A card with MIG mode on: NVML refuses utilisation, and only that. *)
let mig_card n = card ~refuses:[Utilisation] n

let on_card n (_, (ds : Ds.ds)) =
  let suffix = Printf.sprintf "_00000000/%02x/00.0" n in
  String.ends_with ~suffix ds.ds_name

let assert_card ~msg n expected report =
  assert_report ~msg expected (List.filter (on_card n) report)

let without_utilisation n = List.filteri (fun i _ -> i < 4) (expected_card n)

(* (a) NVML refuses utilisation on a MIG card: that card still publishes its
   memory, temperature and power readings, with the right values. *)
let test_mig_card_keeps_other_metrics _ =
  let report = report (host [mig_card 1; card 2]) in
  assert_card ~msg:"MIG card" 1 (without_utilisation 1) report

(* (b) The other cards are unaffected, whichever card fails first and however
   many of its calls fail. *)
let test_other_cards_unaffected _ =
  let healthy report =
    assert_card ~msg:"card 2" 2 (expected_card 2) report ;
    assert_card ~msg:"card 3" 3 (expected_card 3) report
  in
  (* The MIG card is the first one whose datasources are generated. *)
  healthy (report (host [mig_card 1; card 2; card 3])) ;
  (* A card that refuses every reading and persistence mode *)
  let broken =
    card ~refuses:[Persistence; Memory; Temperature; Power; Utilisation] 1
  in
  let report' = report (host [broken; card 2; card 3]) in
  healthy report' ;
  assert_card ~msg:"broken card publishes nothing" 1 [] report' ;
  (* A card that refuses even its PCI info; the last index is probed first *)
  let lost =
    card ~refuses:[Pci; Persistence; Memory; Temperature; Power; Utilisation] 1
  in
  let report'' = report (host [card 2; card 3; lost]) in
  healthy report'' ;
  assert_card ~msg:"lost card publishes nothing" 1 [] report''

(* (c) No utilisation datasource at all for the MIG card: not one reading 0,
   and not one with an unknown value. *)
let test_mig_card_no_utilisation _ =
  let report = report (host [mig_card 1; card 2]) in
  let utilisation =
    List.filter
      (fun ((_, (ds : Ds.ds)) as d) ->
        on_card 1 d && String.starts_with ~prefix:"gpu_utilisation_" ds.ds_name
      )
      report
  in
  assert_report ~msg:"utilisation datasources of the MIG card" [] utilisation

let string_of_event = function
  | Gpumon_dss.Refused {card; call; error} ->
      Printf.sprintf "refused %s %s: %s" card call error
  | Gpumon_dss.Back {card; call} ->
      Printf.sprintf "back %s %s" card call

(* A refusal is logged once, not every cycle, and again when the call works.
   Log lines name the card's PCI id and the call. *)
let test_log_once_and_on_recovery _ =
  let events = ref [] in
  let saved = !Dss.on_event in
  (Dss.on_event := fun e -> events := string_of_event e :: !events) ;
  Fun.protect ~finally:(fun () -> Dss.on_event := saved) @@ fun () ->
  let mig = mig_card 1 in
  let h = host [mig; card 2] in
  let cycle () =
    let report = report h in
    let seen = List.rev !events in
    events := [] ;
    (seen, List.length (List.filter (on_card 1) report))
  in
  let printer (seen, n) =
    Printf.sprintf "%d datasources; [%s]" n (String.concat "; " seen)
  in
  assert_equal ~msg:"first cycle" ~printer
    (["refused 00000000:01:00.0 utilisation rates: Not Supported"], 4)
    (cycle ()) ;
  assert_equal ~msg:"second cycle" ~printer ([], 4) (cycle ()) ;
  assert_equal ~msg:"third cycle" ~printer ([], 4) (cycle ()) ;
  mig.refuses <- [] ;
  assert_equal ~msg:"MIG turned off" ~printer
    (["back 00000000:01:00.0 utilisation rates"], 6)
    (cycle ()) ;
  assert_equal ~msg:"next cycle" ~printer ([], 6) (cycle ())

(* (f) gpumon shares one page per GPU that NVML knows, even when a card
   cannot be probed: given 0 pages, rrdd-plugin never asks for datasources
   again, so a card that refuses its PCI info at start-up would silence
   gpumon until it restarts. *)
let test_page_count_survives_refused_probe _ =
  let h = host [card ~refuses:[Pci] 1] in
  assert_equal ~msg:"no GPU can be reported yet" 0
    (List.length (Dss.get_gpus ~required_metrics h)) ;
  assert_equal ~msg:"pages shared with rrdd" ~printer:string_of_int 1
    (Dss.page_count h) ;
  let h = host [card ~refuses:[Handle] 1; card 2] in
  assert_equal ~msg:"pages, one card without a handle" ~printer:string_of_int 2
    (Dss.page_count h)

(* Collect the events of [f ()]. *)
let events_of f =
  let events = ref [] in
  let saved = !Dss.on_event in
  (Dss.on_event := fun e -> events := e :: !events) ;
  Fun.protect ~finally:(fun () -> Dss.on_event := saved) @@ fun () ->
  f () ; List.rev !events

let string_of_level = function
  | `Warn ->
      "warn"
  | `Error ->
      "error"
  | `Info ->
      "info"

let describe_line e =
  let level, line = Gpumon_dss.describe_event e in
  string_of_level level ^ ": " ^ line

(* (g) Log lines name the call that failed and say what that means for the
   report. "Not Supported" is a warning; any other NVML error is an error. *)
let test_log_lines _ =
  let printer = String.concat "\n" in
  let lines cards =
    events_of (fun () -> ignore (report (host cards))) |> List.map describe_line
  in
  assert_equal ~msg:"no handle" ~printer
    [
      "warn: GPU index 0: NVML refused device handle (Not Supported); leaving \
       the card out of the report"
    ]
    (lines [card ~refuses:[Handle] 1]) ;
  assert_equal ~msg:"no PCI info" ~printer
    [
      "warn: GPU index 0: NVML refused PCI info (Not Supported); leaving the \
       card out of the report"
    ]
    (lines [card ~refuses:[Pci] 1]) ;
  assert_equal ~msg:"no persistence mode, no utilisation" ~printer
    [
      "warn: GPU 00000000:01:00.0: NVML refused persistence mode (Not \
       Supported); still reporting its readings"
    ; "warn: GPU 00000000:01:00.0: NVML refused utilisation rates (Not \
       Supported); leaving it out of the report"
    ]
    (lines [card ~refuses:[Persistence; Utilisation] 1]) ;
  assert_equal ~msg:"another NVML error" ~printer
    [
      "error: GPU 00000000:01:00.0: NVML refused temperature (GPU is lost); \
       leaving it out of the report"
    ]
    [
      describe_line
        (Gpumon_dss.Refused
           {card= "00000000:01:00.0"; call= "temperature"; error= "GPU is lost"}
        )
    ]

(* (h) A card that leaves the report is forgotten: when it comes back still
   refusing a call, the refusal is logged again rather than assumed known. *)
let test_forget_cards_that_leave _ =
  let h = host [mig_card 1; card 2] in
  let cycle () =
    events_of (fun () -> ignore (report h)) |> List.map string_of_event
  in
  let printer = String.concat "; " in
  assert_equal ~msg:"first cycle" ~printer
    ["refused 00000000:01:00.0 utilisation rates: Not Supported"]
    (cycle ()) ;
  assert_equal ~msg:"second cycle" ~printer [] (cycle ()) ;
  (* Card 1 is no longer monitored (the config is read every cycle) ... *)
  h.cards.(0) <- card ~pci_device_id:0x12345678l 1 ;
  assert_equal ~msg:"card 1 not monitored" ~printer [] (cycle ()) ;
  (* ... and is monitored again, still with MIG mode on. *)
  h.cards.(0) <- mig_card 1 ;
  assert_equal ~msg:"card 1 back, MIG still on" ~printer
    ["refused 00000000:01:00.0 utilisation rates: Not Supported"]
    (cycle ()) ;
  assert_equal ~msg:"no other failure remembered" ~printer:string_of_int 1
    (Hashtbl.length Dss.failing)

let suite =
  "gpumon_dss"
  >::: [
         "(a) MIG card keeps its other metrics"
         >:: test_mig_card_keeps_other_metrics
       ; "(b) other cards unaffected" >:: test_other_cards_unaffected
       ; "(c) no utilisation datasource on a MIG card"
         >:: test_mig_card_no_utilisation
       ; "(d) no MIG: report unchanged" >:: test_no_mig_unchanged
       ; "(e) refusal logged once and on recovery"
         >:: test_log_once_and_on_recovery
       ; "(f) pages shared even when a probe is refused"
         >:: test_page_count_survives_refused_probe
       ; "(g) log lines name the call and its consequence" >:: test_log_lines
       ; "(h) cards that leave the report are forgotten"
         >:: test_forget_cards_that_leave
       ]

let () = run_test_tt_main suite
