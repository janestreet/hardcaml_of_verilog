open Base
open Hardcaml

module Make (I : Hardcaml.Interface.S) (O : Hardcaml.Interface.S) = struct
  module Circuit = Circuit.With_interface (I) (O)

  let inputs (i : _ I.t) =
    I.map2 I.port_names i ~f:(fun name signal ->
      { Verilog_circuit.Port.name; value = signal })
    |> I.to_list
  ;;

  let outputs (o : _ Verilog_circuit.Port.t list) =
    Or_error.try_with (fun () ->
      O.map O.port_names ~f:(fun port -> (Verilog_circuit.Port.find_exn o port).value))
  ;;

  let create ?verbose ?passes verilog_design =
    let%bind.Or_error netlist = Netlist.create ?verbose ?passes verilog_design in
    let%bind.Or_error circuit =
      Verilog_circuit.create netlist ~top_name:(Verilog_design.top_name verilog_design)
    in
    let create_fn = Verilog_circuit.create_fn circuit in
    Ok
      (fun i ->
        let inputs = inputs i in
        let%bind.Or_error o = create_fn inputs in
        outputs o)
  ;;

  let create_from_hardcaml ?verbose ?passes ~extra_verilog_files create_fn =
    let top_name = "hardcaml_of_verilog_top" in
    let top_verilog_file = Filename_unix.temp_file top_name ".v" in
    Exn.protect
      ~f:(fun () ->
        let circuit = Circuit.create_exn ~name:top_name create_fn in
        let rtl =
          Rtl.create Verilog [ circuit ] |> Rtl.full_hierarchy |> Rope.to_string
        in
        Stdio.Out_channel.write_all top_verilog_file ~data:rtl;
        let instantiates =
          List.mapi extra_verilog_files ~f:(fun index path ->
            Verilog_design.Module.create
              ~module_name:[%string "external_verilog_%{index#Int}"]
              ~path
              ())
        in
        let design =
          Verilog_design.create
            ~top:
              (Verilog_design.Module.create
                 ~module_name:top_name
                 ~path:top_verilog_file
                 ~instantiates
                 ())
            ()
        in
        create ?verbose ?passes design)
      ~finally:(fun () -> Stdlib.Sys.remove top_verilog_file)
  ;;
end
