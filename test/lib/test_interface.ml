open! Core
open Hardcaml_of_verilog
open Expect_test_helpers_core

module I = struct
  type 'a t = { a : 'a } [@@deriving hardcaml]
end

module O = struct
  type 'a t = { b : 'a } [@@deriving hardcaml]
end

module Conv = With_interface.Make (I) (O)

let verilog = {| module testme (input [2:0] a, output b); assign b = !a; endmodule |}

let%expect_test "load simple design" =
  let tmp = Filename_unix.temp_file "hardcaml_of_verilog_interface_" ".v" in
  Out_channel.write_all tmp ~data:verilog;
  let f =
    Conv.create
      Verilog_design.(create ~top:(Module.create ~module_name:"testme" ~path:tmp ()) ())
  in
  Core_unix.unlink tmp;
  require_does_not_raise (fun () ->
    let f = Or_error.ok_exn f in
    let o = f { a = Hardcaml.Signal.wire 3 } |> Or_error.ok_exn in
    print_s [%message (o : _ O.t)]);
  [%expect {| (o ((b _))) |}]
;;

let%expect_test "convert a Hardcaml top with external Verilog" =
  let module Behavioral_I = struct
    type 'a t = { a : 'a [@bits 3] } [@@deriving hardcaml]
  end
  in
  let module Behavioral_O = struct
    type 'a t = { b : 'a } [@@deriving hardcaml]
  end
  in
  let module Behavioral_Conv = With_interface.Make (Behavioral_I) (Behavioral_O) in
  let module Behavioral_Sim =
    Hardcaml.Cyclesim.With_interface (Behavioral_I) (Behavioral_O)
  in
  let source = Filename_unix.temp_file "hardcaml_of_verilog_external_" ".v" in
  let f =
    Exn.protect
      ~f:(fun () ->
        Out_channel.write_all
          source
          ~data:"module external_not(input [2:0] a, output b); assign b = !a; endmodule";
        let create { Behavioral_I.a } =
          let outputs =
            Hardcaml.Instantiation.create
              ()
              ~name:"external_not"
              ~inputs:[ "a", a ]
              ~outputs:[ "b", 1 ]
            |> Hardcaml.Instantiation.outputs
          in
          { Behavioral_O.b = Map.find_exn outputs "b" }
        in
        Behavioral_Conv.create_from_hardcaml ~extra_verilog_files:[ source ] create)
      ~finally:(fun () -> Core_unix.unlink source)
  in
  let f = Or_error.ok_exn f in
  let sim = Behavioral_Sim.create (fun inputs -> f inputs |> Or_error.ok_exn) in
  let inputs = Hardcaml.Cyclesim.inputs sim in
  let outputs = Hardcaml.Cyclesim.outputs sim in
  let check a =
    inputs.a := Hardcaml.Bits.of_unsigned_int ~width:3 a;
    Hardcaml.Cyclesim.cycle sim;
    printf "a=%d b=%d\n" a (Hardcaml.Bits.to_unsigned_int !(outputs.b))
  in
  check 0;
  check 5;
  [%expect
    {|
    a=0 b=1
    a=5 b=0
    |}]
;;
