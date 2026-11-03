open! Core
open Hardcaml
open Hardcaml_of_verilog

module I = struct
  type 'a t =
    { a : 'a [@bits 8]
    ; shift : 'a [@bits 32]
    ; very_wide_shift : 'a [@bits 64]
    }
  [@@deriving hardcaml ~rtlmangle:false]
end

module O = struct
  type 'a t =
    { logical_left : 'a [@bits 8]
    ; logical_right : 'a [@bits 8]
    ; arithmetic_left : 'a [@bits 8]
    ; arithmetic_right : 'a [@bits 8]
    ; wide_logical_left : 'a [@bits 8]
    ; wide_arithmetic_right : 'a [@bits 8]
    }
  [@@deriving hardcaml ~rtlmangle:false]
end

module Convert = With_interface.Make (I) (O)
module Sim = Cyclesim.With_interface (I) (O)

let verilog =
  {|
module wide_shifts(
  input wire [7:0] a,
  input wire [31:0] shift,
  input wire [63:0] very_wide_shift,
  output wire [7:0] logical_left,
  output wire [7:0] logical_right,
  output wire [7:0] arithmetic_left,
  output wire [7:0] arithmetic_right,
  output wire [7:0] wide_logical_left,
  output wire [7:0] wide_arithmetic_right
);
  assign logical_left = a << shift;
  assign logical_right = a >> shift;
  assign arithmetic_left = $signed(a) <<< shift;
  assign arithmetic_right = $signed(a) >>> shift;
  assign wide_logical_left = a << very_wide_shift;
  assign wide_arithmetic_right = $signed(a) >>> very_wide_shift;
endmodule
|}
;;

let create_simulator () =
  let source = Filename_unix.temp_file "hardcaml-of-verilog-wide-shifts" ".v" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all source ~data:verilog;
      let create =
        Convert.create
          Verilog_design.(
            create ~top:(Module.create ~module_name:"wide_shifts" ~path:source ()) ())
        |> Or_error.ok_exn
      in
      Sim.create (fun inputs -> create inputs |> Or_error.ok_exn))
    ~finally:(fun () -> Core_unix.unlink source)
;;

let%expect_test "shift amounts wider than the result" =
  let sim = create_simulator () in
  let inputs = Cyclesim.inputs sim in
  let outputs = Cyclesim.outputs sim in
  let open Bits in
  let check shift =
    inputs.a <--. 0x81;
    inputs.shift := shift;
    Cyclesim.cycle sim;
    [%message
      ""
        ~input_data:(!(inputs.a) : Bits.Hex.t)
        (shift : Bits.Hex.t)
        ~logical_left:(!(outputs.logical_left) : Bits.Hex.t)
        ~logical_right:(!(outputs.logical_right) : Bits.Hex.t)
        ~arithmetic_left:(!(outputs.arithmetic_left) : Bits.Hex.t)
        ~arithmetic_right:(!(outputs.arithmetic_right) : Bits.Hex.t)]
  in
  Expectable.print
    [ check (Bits.of_unsigned_int ~width:32 1)
    ; check (Bits.of_unsigned_int ~width:32 8)
    ; check (Bits.of_int32_trunc ~width:32 Int32.min_value)
    ];
  [%expect
    {|
    ┌────────────┬──────────────┬──────────────┬───────────────┬─────────────────┬──────────────────┐
    │ input_data │ shift        │ logical_left │ logical_right │ arithmetic_left │ arithmetic_right │
    ├────────────┼──────────────┼──────────────┼───────────────┼─────────────────┼──────────────────┤
    │ 8'h81      │ 32'h00000001 │ 8'h02        │ 8'h40         │ 8'h02           │ 8'hc0            │
    │ 8'h81      │ 32'h00000008 │ 8'h00        │ 8'h00         │ 8'h00           │ 8'hff            │
    │ 8'h81      │ 32'h80000000 │ 8'h00        │ 8'h00         │ 8'h00           │ 8'hff            │
    └────────────┴──────────────┴──────────────┴───────────────┴─────────────────┴──────────────────┘
    |}];
  inputs.very_wide_shift := Bits.of_string ("1" ^ String.make 63 '0');
  Cyclesim.cycle sim;
  print_s
    [%message
      "64-bit shift operand"
        ~wide_logical_left:(!(outputs.wide_logical_left) : Bits.Hex.t)
        ~wide_arithmetic_right:(!(outputs.wide_arithmetic_right) : Bits.Hex.t)];
  [%expect
    {|
    ("64-bit shift operand" (wide_logical_left 8'h00)
     (wide_arithmetic_right 8'hff))
    |}]
;;
