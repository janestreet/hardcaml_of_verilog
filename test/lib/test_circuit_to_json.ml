open! Core
open Hardcaml
open Signal
open Hardcaml_of_verilog

module I = struct
  type 'a t =
    { clocking : 'a Clocking.t
    ; a : 'a [@bits 1]
    ; b : 'a [@bits 1]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { y : 'a [@bits 1] } [@@deriving hardcaml]
end

let create (i : _ I.t) =
  let spec = Clocking.to_spec i.clocking in
  { O.y = reg spec ~enable:vdd (i.a +: i.b) }
;;

let%expect_test "simple adder to json" =
  let module Circuit = Hardcaml.Circuit.With_interface (I) (O) in
  let circuit = Circuit.create_exn ~name:"adder" create in
  let json =
    Circuit_to_json.convert ~debug:true circuit |> Expert.Yosys_netlist.to_string_hum
  in
  Out_channel.print_string json;
  [%expect
    {|
    (!ignore_set (12))
    (!driver_map ((7 3) (8 4) (9 5) (10 6) (14 13)))
    (!select_map ())
    Wire[id:14 bits:1 names:y deps:13] -> 13
    Reg[id:13 bits:1 names: deps:11,7,8,12]
    Op[id:11 bits:1 names: deps:9,10] = add
    Wire[id:9 bits:1 names: deps:5] -> 5
    Wire[id:5 bits:1 names:a deps:] -> ()
    Wire[id:10 bits:1 names: deps:6] -> 6
    Wire[id:6 bits:1 names:b deps:] -> ()
    Wire[id:7 bits:1 names: deps:3] -> 3
    Wire[id:3 bits:1 names:clock deps:] -> ()
    Wire[id:8 bits:1 names: deps:4] -> 4
    Wire[id:4 bits:1 names:clear deps:] -> ()
    Const[id:12 bits:1 names: deps:] = 0
    {
      "creator": "hardcaml",
      "modules": {
        "adder": {
          "ports": {
            "clock": {
              "direction": "input",
              "bits": [
                3
              ]
            },
            "clear": {
              "direction": "input",
              "bits": [
                4
              ]
            },
            "a": {
              "direction": "input",
              "bits": [
                5
              ]
            },
            "b": {
              "direction": "input",
              "bits": [
                6
              ]
            },
            "y": {
              "direction": "output",
              "bits": [
                13
              ]
            }
          },
          "cells": {
            "$gate11": {
              "hide_name": 0,
              "type": "$add",
              "parameters": {},
              "port_directions": {
                "A": "input",
                "B": "input",
                "Y": "output"
              },
              "connections": {
                "A": [
                  5
                ],
                "B": [
                  6
                ],
                "Y": [
                  11
                ]
              }
            },
            "$procdff$13": {
              "hide_name": 0,
              "type": "$our_dff",
              "parameters": {},
              "port_directions": {
                "CLK": "input",
                "CE": "input",
                "CLR": "input",
                "RST": "input",
                "D": "input",
                "Q": "output"
              },
              "connections": {
                "D": [
                  11
                ],
                "CLR": [
                  4
                ],
                "RST": [
                  0
                ],
                "CLK": [
                  3
                ],
                "CE": [
                  0
                ],
                "Q": [
                  13
                ]
              }
            }
          },
          "netnames": {}
        }
      }
    }
    |}]
;;
