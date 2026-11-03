open Base

module Make (I : Hardcaml.Interface.S) (O : Hardcaml.Interface.S) : sig
  val create
    :  ?verbose:bool
    -> ?passes:Pass.t list
    -> Verilog_design.t
    -> (Hardcaml.Signal.t I.t -> Hardcaml.Signal.t O.t Or_error.t) Or_error.t

  (** Where a hardcaml design instantiates Verilog modules. Emits the Hardcaml design as
      Verilog and converts it together with the external Verilog files. *)
  val create_from_hardcaml
    :  ?verbose:bool
    -> ?passes:Pass.t list
    -> extra_verilog_files:string list
    -> (Hardcaml.Signal.t I.t -> Hardcaml.Signal.t O.t)
    -> (Hardcaml.Signal.t I.t -> Hardcaml.Signal.t O.t Or_error.t) Or_error.t
end
