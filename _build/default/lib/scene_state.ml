open Opencv

type t = {
  prev_frame : Mat.t option;
  locked_hue : float option;
  frames_since_cut : int;
}

let initial_state =
  { prev_frame = None; locked_hue = None; frames_since_cut = 0 }

(* Determine if a cut happened based on pixel difference *)
let is_scene_cut prev_frame current_gray threshold =
  let diff = Mat.absdiff prev_frame current_gray in
  (* Assuming Mat.mean returns a scalar tuple; we take the first channel *)
  let mean_val = match Mat.mean diff with v, _, _, _ -> v in
  mean_val > threshold
