open! Core
open Hardcaml
open Hardcaml_of_verilog

module I = struct
  type 'a t =
    { clock : 'a
    ; enable : 'a
    ; address : 'a [@bits 3]
    }
  [@@deriving hardcaml ~rtlmangle:false]
end

module O = struct
  type 'a t =
    { async_q : 'a [@bits 8]
    ; sync_q : 'a [@bits 32]
    ; sparse_q : 'a [@bits 8]
    }
  [@@deriving hardcaml ~rtlmangle:false]
end

module Convert = With_interface.Make (I) (O)
module Sim = Cyclesim.With_interface (I) (O)

let verilog directory =
  let sync_rom_data = directory ^/ "sync_rom.dat" in
  [%string
    {|
module initialized_roms(
  input wire clock,
  input wire enable,
  input wire [2:0] address,
  output wire [7:0] async_q,
  output reg [31:0] sync_q,
  output wire [7:0] sparse_q
);
  reg [7:0] async_rom [0:3];
  reg [31:0] sync_rom [0:3];
  reg [7:0] sparse_rom [0:7];

  initial begin
    async_rom[0] = 8'h0a;
    async_rom[1] = 8'h14;
    async_rom[2] = 8'h1e;
    async_rom[3] = 8'h28;
    $readmemh("%{sync_rom_data}", sync_rom);
    sparse_rom[0] = 8'h01;
    sparse_rom[7] = 8'h80;
  end

  assign async_q = async_rom[address];
  assign sparse_q = sparse_rom[address];

  always @(posedge clock) begin
    if (enable)
      sync_q <= sync_rom[address];
  end
endmodule
|}]
;;

let create_simulator () =
  let directory =
    Filename_unix.temp_dir "hardcaml-of-verilog-rom-init" "" |> Filename_unix.realpath
  in
  let source = directory ^/ "initialized_roms.v" in
  let data = directory ^/ "sync_rom.dat" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all source ~data:(verilog directory);
      Out_channel.write_all data ~data:"10203040\n50607080\n90a0b0c0\nd0e0f000\n";
      let create =
        Convert.create
          Verilog_design.(
            create ~top:(Module.create ~module_name:"initialized_roms" ~path:source ()) ())
        |> Or_error.ok_exn
      in
      Sim.create (fun inputs -> create inputs |> Or_error.ok_exn))
    ~finally:(fun () ->
      Core_unix.unlink source;
      Core_unix.unlink data;
      Core_unix.rmdir directory)
;;

let%expect_test "integer and readmemh ROM initialization, asynchronous and synchronous" =
  let sim = create_simulator () in
  let inputs = Cyclesim.inputs sim in
  let outputs = Cyclesim.outputs sim in
  let open Bits in
  inputs.enable := vdd;
  for address = 0 to 3 do
    inputs.address <--. address;
    Cyclesim.cycle sim;
    print_s
      [%message
        (address : int)
          ~async_q:(!(outputs.async_q) : Bits.Hex.t)
          ~sync_q:(!(outputs.sync_q) : Bits.Hex.t)]
  done;
  inputs.enable := gnd;
  inputs.address <--. 0;
  Cyclesim.cycle sim;
  print_s
    [%message
      "disabled"
        ~async_q:(!(outputs.async_q) : Bits.Hex.t)
        ~sync_q:(!(outputs.sync_q) : Bits.Hex.t)];
  inputs.address <--. 1;
  Cyclesim.cycle sim;
  print_s [%message "sparse default" ~sparse_q:(!(outputs.sparse_q) : Bits.Hex.t)];
  inputs.address <--. 7;
  Cyclesim.cycle sim;
  print_s [%message "sparse initialized" ~sparse_q:(!(outputs.sparse_q) : Bits.Hex.t)];
  [%expect
    {|
    ((address 0) (async_q 8'h0a) (sync_q 32'h10203040))
    ((address 1) (async_q 8'h14) (sync_q 32'h50607080))
    ((address 2) (async_q 8'h1e) (sync_q 32'h90a0b0c0))
    ((address 3) (async_q 8'h28) (sync_q 32'hd0e0f000))
    (disabled (async_q 8'h0a) (sync_q 32'hd0e0f000))
    ("sparse default" (sparse_q 8'h00))
    ("sparse initialized" (sparse_q 8'h80))
    |}]
;;

let initialized_ram_verilog =
  {|
module initialized_ram(
  input wire clock,
  input wire write_enable,
  input wire [1:0] address,
  input wire [7:0] write_data,
  output wire [7:0] read_data
);
  reg [7:0] ram [0:3];

  initial begin
    ram[0] = 8'h0a;
    ram[1] = 8'h14;
    ram[2] = 8'h1e;
    ram[3] = 8'h28;
  end

  always @(posedge clock) begin
    if (write_enable)
      ram[address] <= write_data;
  end

  assign read_data = ram[address];
endmodule
|}
;;

let convert_ram ~module_name verilog =
  let source = Filename_unix.temp_file "hardcaml-of-verilog-ram" ".v" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all source ~data:verilog;
      let design =
        Verilog_design.(create ~top:(Module.create ~module_name ~path:source ()) ())
      in
      let%bind.Or_error netlist = Netlist.create design in
      let%bind.Or_error circuit = Verilog_circuit.create netlist ~top_name:module_name in
      let%map.Or_error (_ : Circuit.t) = Verilog_circuit.to_hardcaml_circuit circuit in
      ())
    ~finally:(fun () -> Core_unix.unlink source)
;;

let%expect_test "initialized writable memories are rejected" =
  let expected = "Initialized writable memories are not supported" in
  (match convert_ram ~module_name:"initialized_ram" initialized_ram_verilog with
   | Ok () -> raise_s [%message "Expected initialized RAM conversion to fail"]
   | Error error ->
     let error = Error.to_string_hum error in
     if not (String.is_substring error ~substring:expected)
     then raise_s [%message "Unexpected conversion error" (error : string)];
     print_endline expected);
  [%expect {| Initialized writable memories are not supported |}]
;;

let uninitialized_ram_verilog =
  {|
module uninitialized_ram(
  input wire clock,
  input wire write_enable,
  input wire [1:0] address,
  input wire [7:0] write_data,
  output wire [7:0] read_data
);
  reg [7:0] ram [0:3];

  always @(posedge clock) begin
    if (write_enable)
      ram[address] <= write_data;
  end

  assign read_data = ram[address];
endmodule
|}
;;

let%expect_test "uninitialized writable memories are supported" =
  (match convert_ram ~module_name:"uninitialized_ram" uninitialized_ram_verilog with
   | Ok () -> print_endline "Uninitialized writable memory converted"
   | Error error -> raise_s [%message "Unexpected conversion error" (error : Error.t)]);
  [%expect {| Uninitialized writable memory converted |}]
;;

let zero_initialized_ram_verilog =
  {|
module zero_initialized_ram(
  input wire clock,
  input wire write_enable,
  input wire [3:0] address,
  input wire [31:0] write_data,
  output wire [31:0] read_data
);
  reg [31:0] ram [0:15];
  integer i;

  initial begin
    for (i = 0; i < 16; i = i + 1)
      ram[i] = 32'b0;
  end

  always @(posedge clock) begin
    if (write_enable)
      ram[address] <= write_data;
  end

  assign read_data = ram[address];
endmodule
|}
;;

let%expect_test "all-zero string INIT on a writable memory is supported" =
  (match convert_ram ~module_name:"zero_initialized_ram" zero_initialized_ram_verilog with
   | Ok () -> print_endline "Zero-initialized writable memory converted"
   | Error error -> raise_s [%message "Unexpected conversion error" (error : Error.t)]);
  [%expect {| Zero-initialized writable memory converted |}]
;;
