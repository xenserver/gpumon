(** Discover the GPUs to monitor and generate their RRD datasources.

    This is a functor over the NVML calls it makes, so that tests can supply
    a fake NVML that refuses calls on chosen cards. The daemon instantiates
    it with [Nvml]. *)

module type NVML = sig
  type interface

  type device

  val device_get_count : interface -> int

  val device_get_handle_by_index : interface -> int -> device

  val device_get_pci_info : interface -> device -> Nvml.pci_info

  val device_set_persistence_mode :
    interface -> device -> Nvml.enable_state -> unit

  val device_get_memory_info : interface -> device -> Nvml.memory_info

  val device_get_temperature : interface -> device -> int

  val device_get_power_usage : interface -> device -> int

  val device_get_utilization_rates : interface -> device -> Nvml.utilization
end

(* Adding colons to datasource names confuses RRD parsers, so replace all
 * colons with "/" *)
let escape_bus_id bus_id = String.concat "/" (String.split_on_char ':' bus_id)

module D = Debug.Make (struct let name = __MODULE__ end)

(** What a failed NVML call means for the report. *)
type event =
  | Refused of {card: string; call: string; error: string}
      (** [call] failed on [card] for the first time, or with a new error *)
  | Back of {card: string; call: string}
      (** [call] works again on [card] after failing *)

(* NVML's error string for NVML_ERROR_NOT_SUPPORTED. A card refuses such a
   call for good (utilisation on a MIG-enabled card), which is a warning; any
   other error (the GPU is lost, a timeout, ...) is logged as an error. *)
let not_supported = "Not Supported"

(** The log level and line for an [event]. *)
let describe_event = function
  | Refused {card; call; error} ->
      let consequence =
        match call with
        | "persistence mode" ->
            "still reporting its readings"
        | "device handle" | "PCI info" ->
            "leaving the card out of the report"
        | _ ->
            "leaving it out of the report"
      in
      ( (if error = not_supported then `Warn else `Error)
      , Printf.sprintf "GPU %s: NVML refused %s (%s); %s" card call error
          consequence
      )
  | Back {card; call} ->
      ( `Info
      , Printf.sprintf "GPU %s: NVML %s works again; reporting it" card call
      )

let log_event event =
  match describe_event event with
  | `Warn, line ->
      D.warn "%s" line
  | `Error, line ->
      D.error "%s" line
  | `Info, line ->
      D.info "%s" line

module Make (N : NVML) = struct
  (** Called on each [event]; tests replace it to watch the events. *)
  let on_event = ref log_event

  (* (card, call) -> error of the calls that are failing now. Only the
     reporter thread uses it. [get_gpus] forgets the cards it no longer
     sees, so a card that comes back is reported afresh. *)
  let failing : (string * string, string) Hashtbl.t = Hashtbl.create 16

  (** [attempt ~card ~call f] runs the NVML call [f]. If NVML refuses it (the
      stubs raise [Failure]), it returns [None] so that only what depends on
      that call is left out: NVML refuses some calls on some cards for good,
      such as utilisation on a MIG-enabled card (CA-433505), and one refusal
      must not lose the readings that work, or the other cards. Each failure
      is reported once, and again when the call works again. *)
  let attempt ~card ~call f =
    let key = (card, call) in
    match f () with
    | x ->
        if Hashtbl.mem failing key then (
          Hashtbl.remove failing key ;
          !on_event (Back {card; call})
        ) ;
        Some x
    | exception Failure error ->
        if Hashtbl.find_opt failing key <> Some error then (
          Hashtbl.replace failing key error ;
          !on_event (Refused {card; call; error})
        ) ;
        None

  type gpu = {
      device: N.device
    ; bus_id: string
    ; bus_id_escaped: string
    ; memory_metrics: Gpumon_config.memory_metric list
    ; utilisation_metrics: Gpumon_config.utilisation_metric list
    ; other_metrics: Gpumon_config.other_metric list
  }

  (** The number of pages to share with rrdd: one per GPU that NVML knows.
      It is not the number of GPUs [get_gpus] returns, which can be 0 for a
      while (a card that refuses its PCI info at start-up), and rrdd-plugin
      never asks for datasources again once it is given 0 pages. *)
  let page_count interface = N.device_get_count interface

  (** Forget the failures of the cards that are not in [seen]. *)
  let forget_unseen seen =
    let stale =
      Hashtbl.fold
        (fun ((card, _) as key) _ acc ->
          if List.mem card seen then acc else key :: acc
        )
        failing []
    in
    List.iter (Hashtbl.remove failing) stale

  (** Get the list of devices recognised by NVML. [required_metrics] returns
      the metrics to report for a device, or [None] to skip it. *)
  let get_gpus ~required_metrics interface =
    let device_count = N.device_get_count interface in
    let rec make_gpu_list acc index =
      if index >= 0 then
        let card = Printf.sprintf "index %d" index in
        let probe =
          Option.bind
            (attempt ~card ~call:"device handle" (fun () ->
                 N.device_get_handle_by_index interface index
             )
            )
          @@ fun device ->
          attempt ~card ~call:"PCI info" (fun () ->
              (device, N.device_get_pci_info interface device)
          )
        in
        match probe with
        | None ->
            make_gpu_list acc (index - 1)
        | Some (device, pci_info) -> (
          match required_metrics pci_info with
          | Some (memory_metrics, other_metrics, utilisation_metrics) ->
              let bus_id = String.lowercase_ascii pci_info.Nvml.bus_id in
              attempt ~card:bus_id ~call:"persistence mode" (fun () ->
                  N.device_set_persistence_mode interface device Nvml.Enabled
              )
              |> ignore ;
              let gpu =
                {
                  device
                ; bus_id
                ; bus_id_escaped= escape_bus_id bus_id
                ; memory_metrics
                ; other_metrics
                ; utilisation_metrics
                }
              in
              make_gpu_list (gpu :: acc) (index - 1)
          | None ->
              make_gpu_list acc (index - 1)
        )
      else
        acc
    in
    let gpus = make_gpu_list [] (device_count - 1) in
    forget_unseen
      (List.init device_count (Printf.sprintf "index %d")
      @ List.map (fun gpu -> gpu.bus_id) gpus
      ) ;
    gpus

  (** Generate datasources for one GPU. *)
  let generate_gpu_dss interface gpu =
    let memory_dss =
      match gpu.memory_metrics with
      | [] ->
          []
      | metrics -> (
          let read () = N.device_get_memory_info interface gpu.device in
          match attempt ~card:gpu.bus_id ~call:"memory info" read with
          | None ->
              []
          | Some memory_info ->
              List.map
                (function
                  | Gpumon_config.Free ->
                      ( Rrd.Host
                      , Ds.ds_make
                          ~name:("gpu_memory_free_" ^ gpu.bus_id_escaped)
                          ~description:"Unallocated framebuffer memory"
                          ~value:(Rrd.VT_Int64 memory_info.Nvml.free)
                          ~ty:Rrd.Gauge ~default:false ~units:"B" ()
                      )
                  | Gpumon_config.Used ->
                      ( Rrd.Host
                      , Ds.ds_make
                          ~name:("gpu_memory_used_" ^ gpu.bus_id_escaped)
                          ~description:"Allocated framebuffer memory"
                          ~value:(Rrd.VT_Int64 memory_info.Nvml.used)
                          ~ty:Rrd.Gauge ~default:false ~units:"B" ()
                      )
                  )
                metrics
        )
    in
    let other_dss =
      List.filter_map
        (function
          | Gpumon_config.PowerUsage ->
              let read () = N.device_get_power_usage interface gpu.device in
              attempt ~card:gpu.bus_id ~call:"power usage" read
              |> Option.map @@ fun power_usage ->
                 ( Rrd.Host
                 , Ds.ds_make
                     ~name:("gpu_power_usage_" ^ gpu.bus_id_escaped)
                     ~description:"Power usage of this GPU"
                     ~value:(Rrd.VT_Int64 (Int64.of_int power_usage))
                     ~ty:Rrd.Gauge ~default:false ~units:"mW" ()
                 )
          | Gpumon_config.Temperature ->
              let read () = N.device_get_temperature interface gpu.device in
              attempt ~card:gpu.bus_id ~call:"temperature" read
              |> Option.map @@ fun temperature ->
                 ( Rrd.Host
                 , Ds.ds_make
                     ~name:("gpu_temperature_" ^ gpu.bus_id_escaped)
                     ~description:"Temperature of this GPU"
                     ~value:(Rrd.VT_Int64 (Int64.of_int temperature))
                     ~ty:Rrd.Gauge ~default:false ~units:"°C" ()
                 )
          )
        gpu.other_metrics
    in
    let utilisation_dss =
      match gpu.utilisation_metrics with
      | [] ->
          []
      | metrics -> (
          (* NVML refuses this on a MIG-enabled card: leave utilisation out
             rather than report 0. *)
          let read () = N.device_get_utilization_rates interface gpu.device in
          match attempt ~card:gpu.bus_id ~call:"utilisation rates" read with
          | None ->
              []
          | Some utilization ->
              List.map
                (function
                  | Gpumon_config.Compute ->
                      ( Rrd.Host
                      , Ds.ds_make
                          ~name:("gpu_utilisation_compute_" ^ gpu.bus_id_escaped)
                          ~description:
                            ("Proportion of time over the past sample period \
                              during"
                            ^ " which one or more kernels was executing on \
                               this GPU"
                            )
                          ~value:
                            (Rrd.VT_Float
                               (float_of_int utilization.Nvml.gpu /. 100.0)
                            )
                          ~ty:Rrd.Gauge ~default:false ~min:0.0 ~max:1.0
                          ~units:"(fraction)" ()
                      )
                  | Gpumon_config.MemoryIO ->
                      ( Rrd.Host
                      , Ds.ds_make
                          ~name:
                            ("gpu_utilisation_memory_io_" ^ gpu.bus_id_escaped)
                          ~description:
                            ("Proportion of time over the past sample period \
                              during"
                            ^ " which global (device) memory was being read or \
                               written on this GPU"
                            )
                          ~value:
                            (Rrd.VT_Float
                               (float_of_int utilization.Nvml.memory /. 100.0)
                            )
                          ~ty:Rrd.Gauge ~default:false ~min:0.0 ~max:1.0
                          ~units:"(fraction)" ()
                      )
                  )
                metrics
        )
    in
    List.fold_left
      (fun acc metrics -> List.rev_append metrics acc)
      []
      [memory_dss; other_dss; utilisation_dss]

  (** Generate datasources for all GPUs. *)
  let generate_all_gpu_dss interface gpus =
    List.fold_left
      (fun acc gpu ->
        let dss = generate_gpu_dss interface gpu in
        List.rev_append dss acc
      )
      [] gpus
end
