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

module Make (N : NVML) = struct
  type gpu = {
      device: N.device
    ; bus_id: string
    ; bus_id_escaped: string
    ; memory_metrics: Gpumon_config.memory_metric list
    ; utilisation_metrics: Gpumon_config.utilisation_metric list
    ; other_metrics: Gpumon_config.other_metric list
  }

  (** Get the list of devices recognised by NVML. [required_metrics] returns
      the metrics to report for a device, or [None] to skip it. *)
  let get_gpus ~required_metrics interface =
    let device_count = N.device_get_count interface in
    let rec make_gpu_list acc index =
      if index >= 0 then
        let device = N.device_get_handle_by_index interface index in
        let pci_info = N.device_get_pci_info interface device in
        match required_metrics pci_info with
        | Some (memory_metrics, other_metrics, utilisation_metrics) ->
            N.device_set_persistence_mode interface device Nvml.Enabled ;
            let bus_id = String.lowercase_ascii pci_info.Nvml.bus_id in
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
      else
        acc
    in
    make_gpu_list [] (device_count - 1)

  (** Generate datasources for one GPU. *)
  let generate_gpu_dss interface gpu =
    let memory_dss =
      match gpu.memory_metrics with
      | [] ->
          []
      | metrics ->
          let memory_info = N.device_get_memory_info interface gpu.device in
          List.map
            (function
              | Gpumon_config.Free ->
                  ( Rrd.Host
                  , Ds.ds_make
                      ~name:("gpu_memory_free_" ^ gpu.bus_id_escaped)
                      ~description:"Unallocated framebuffer memory"
                      ~value:(Rrd.VT_Int64 memory_info.Nvml.free) ~ty:Rrd.Gauge
                      ~default:false ~units:"B" ()
                  )
              | Gpumon_config.Used ->
                  ( Rrd.Host
                  , Ds.ds_make
                      ~name:("gpu_memory_used_" ^ gpu.bus_id_escaped)
                      ~description:"Allocated framebuffer memory"
                      ~value:(Rrd.VT_Int64 memory_info.Nvml.used) ~ty:Rrd.Gauge
                      ~default:false ~units:"B" ()
                  )
              )
            metrics
    in
    let other_dss =
      List.map
        (function
          | Gpumon_config.PowerUsage ->
              let power_usage = N.device_get_power_usage interface gpu.device in
              ( Rrd.Host
              , Ds.ds_make
                  ~name:("gpu_power_usage_" ^ gpu.bus_id_escaped)
                  ~description:"Power usage of this GPU"
                  ~value:(Rrd.VT_Int64 (Int64.of_int power_usage))
                  ~ty:Rrd.Gauge ~default:false ~units:"mW" ()
              )
          | Gpumon_config.Temperature ->
              let temperature = N.device_get_temperature interface gpu.device in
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
      | metrics ->
          let utilization =
            N.device_get_utilization_rates interface gpu.device
          in
          List.map
            (function
              | Gpumon_config.Compute ->
                  ( Rrd.Host
                  , Ds.ds_make
                      ~name:("gpu_utilisation_compute_" ^ gpu.bus_id_escaped)
                      ~description:
                        ("Proportion of time over the past sample period during"
                        ^ " which one or more kernels was executing on this GPU"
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
                      ~name:("gpu_utilisation_memory_io_" ^ gpu.bus_id_escaped)
                      ~description:
                        ("Proportion of time over the past sample period during"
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
