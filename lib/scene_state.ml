open Opencv

(* Immutable state threaded recursively through the frame loop. Keeping this a
   plain record (instead of global mutable variables) means the whole pipeline
   is a pure fold over the video stream: given a state and a frame, we produce
   the next state.

   - [prev_frame]        previous grayscale frame, for frame-differencing.
   - [locked_hue]        the protagonist hue locked for the current scene; it
                         stays constant until the next cut so colour does not
                         jitter within a scene.
   - [frames_since_cut]  how long we have been in the current scene; used to
                         enforce a minimum scene length.
   - [diff_ema]          exponential moving average of recent frame-diff means,
                         used for adaptive (relative) cut detection. *)
type t = {
  prev_frame : Cvdata.t option;
  locked_hue : float option;
  frames_since_cut : int;
  diff_ema : float;
}

let initial_state =
  { prev_frame = None; locked_hue = None; frames_since_cut = 0; diff_ema = 0.0 }

(* Smoothing factor for the running average of frame differences. *)
let ema_alpha = 0.1

(* Sum of a Scalar's channels. For the absolute difference of two single-channel
   (grayscale) frames the mean lands in one channel and the rest are zero, so
   the sum equals the grayscale mean regardless of which field the binding uses.
   This avoids depending on the exact Scalar field order. *)
let scalar_sum (s : Scalar.t) =
  s.Scalar.w +. s.Scalar.x +. s.Scalar.y +. s.Scalar.z

(* Mean absolute per-pixel difference between two grayscale frames. A large
   value means the picture changed a lot from one frame to the next. *)
let frame_diff prev_frame current_gray =
  scalar_sum (mean (absdiff prev_frame current_gray))

(* Fold [diff] into the running average. We reset (rather than blend) on the
   very first frame of a scene so a cut's own spike does not poison the
   baseline used to detect the *next* cut. *)
let update_diff_ema state diff =
  if state.frames_since_cut = 0 then diff
  else (ema_alpha *. diff) +. ((1.0 -. ema_alpha) *. state.diff_ema)

(* A scene cut is declared only when the difference is:
     1. past a minimum scene length (avoids re-triggering on a burst of noisy
        frames right after a cut),
     2. absolutely large (> [threshold]), and
     3. relatively large (> [adaptive_factor] × the recent running average).

   Requiring both an absolute and a relative spike makes detection robust to
   both slow, high-motion footage (where the baseline diff is high) and calm
   footage (where even a modest change is a real cut). *)
let is_scene_cut ~diff ~state ~threshold ~min_scene_len ~adaptive_factor =
  state.frames_since_cut >= min_scene_len
  && diff > threshold
  && diff > adaptive_factor *. state.diff_ema
