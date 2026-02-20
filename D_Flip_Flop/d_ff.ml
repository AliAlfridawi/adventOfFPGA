open Hardcaml

module I = struct
    type 'a t = {
        clock : 'a;
        d     : 'a;   
    } [@@deriving hardcaml]
end

module O = struct
    type 'a t = {
        q : 'a;
    } [@@deriving hardcaml]
end

let create (i : _ I.t) =
    let spec = Reg_spec.create ~clock:i.clock () in

    { O.q = Signal.reg spec i.d }

open Hardcaml_waveterm

(* 1. Create a simulation module tailored to our Inputs and Outputs *)
module Sim = Cyclesim.With_interface(I)(O)

let test () =
  (* Initialize the simulator with our flip-flop logic *)
  let sim = Sim.create create in
  
  (* Attach the waveform viewer to record the simulation *)
  let waves, sim = Waveform.create sim in
  
  (* Get a reference to the input ports so we can change their values *)
  let inputs = Cyclesim.inputs sim in

  (* --- Drive the Simulation --- *)
  
  (* Cycle 1: Set D to 1 *)
  inputs.d := Bits.vdd; (* vdd is logic high (1) *)
  Cyclesim.cycle sim;
  
  (* Cycle 2: Set D to 0 *)
  inputs.d := Bits.gnd; (* gnd is logic low (0) *)
  Cyclesim.cycle sim;
  
  (* Cycle 3: Set D to 1 *)
  inputs.d := Bits.vdd;
  Cyclesim.cycle sim;
  
  (* Cycle 4: Keep D at 1 for another cycle *)
  Cyclesim.cycle sim;

  (* --- Render the Results --- *)
  
  (* Print the recorded waveform directly to the terminal *)
  Waveform.print waves

(* Run the test function when the file is executed *)
let () = test ()