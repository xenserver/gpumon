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
}

let card ?(pci_device_id = k1_pci_device_id) n =
  {
    bus_id= Printf.sprintf "00000000:%02X:00.0" n
  ; pci_device_id
  ; memory= {total= 1000L; free= Int64.of_int (100 * n); used= 7L}
  ; temperature= 40 + n
  ; power= 100_000 + n
  ; utilisation= {gpu= 10 * n; memory= n}
  }

module Fake = struct
  type interface = {cards: card array; mutable persistent: string list}

  type device = card

  let device_get_count h = Array.length h.cards

  let device_get_handle_by_index h i = h.cards.(i)

  let device_get_pci_info _ c =
    {
      Nvml.bus_id= c.bus_id
    ; domain= 0l
    ; bus= 0l
    ; device= 0l
    ; pci_device_id= c.pci_device_id
    ; pci_subsystem_id= 0l
    }

  let device_set_persistence_mode h c _ =
    h.persistent <- c.bus_id :: h.persistent

  let device_get_memory_info _ c = c.memory

  let device_get_temperature _ c = c.temperature

  let device_get_power_usage _ c = c.power

  let device_get_utilization_rates _ c = c.utilisation
end

module Dss = Gpumon_dss.Make (Fake)

let all_metrics =
  let open Gpumon_config in
  ([Free; Used], [Temperature; PowerUsage], [Compute; MemoryIO])

let required_metrics (pci : Nvml.pci_info) =
  if pci.pci_device_id = k1_pci_device_id then Some all_metrics else None

let host cards = {Fake.cards= Array.of_list cards; persistent= []}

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

let suite =
  "gpumon_dss" >::: ["(d) no MIG: report unchanged" >:: test_no_mig_unchanged]

let () = run_test_tt_main suite
