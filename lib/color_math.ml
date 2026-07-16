open Opencv
open Bigarray

(* ---
* Selective colourisation against the Calsign/ocaml-opencv bindings.

* Conventions of that binding used here:
* - Images are [Cvdata.t]; single-channel results too.
* - Functions are top-level snake_case (cvt_color, split, merge, threshold, bitwise_and, absdiff, mean ...).
* - Enum codes are passed with the [~~] prefix operator over polymorphic variants, e.g. [~~`COLOR_BGR2HSV].
* - [Mat.t] is an 8-bit unsigned [Genarray], so raw pixel values of an HSV frame can be read directly for the (infrequent) histogram computation.
* --- *)

(* Pixels that are too dark ("value" too low) or too washed-out ("saturation" too low) are treated as *colourless*; they never vote for the dominant hue and are never forced back to colour. *)
let default_saturation_floor = 60.0
let default_value_floor = 40.0

(* Read the H/S/V single-channel matrices of an HSV frame as raw bigarrays. *)
let hsv_channels (hsv_frame : Cvdata.t) =
  match split hsv_frame with
  | h :: s :: v :: _ -> (Cvdata.to_mat h, Cvdata.to_mat s, Cvdata.to_mat v)
  | _ -> invalid_arg "hsv_channels: expected a 3-channel HSV frame"

(* Read pixel (i, j) of a single-channel mat, tolerating either a 2-D (rows, cols) or a 3-D (rows, cols, 1) bigarray layout. *)
let px m i j =
  match Genarray.num_dims m with
  | 2 -> Genarray.get m [| i; j |]
  | _ -> Genarray.get m [| i; j; 0 |]

(* Find the "protagonist" hue of a frame from its HSV representation.

This walks the raw Hue channel, tallying only pixels with enough saturation and brightness, then circularly smooths the histogram and returns the peak hue. It is a per-pixel scan in 0Cam1, but it only runs at a scene cut (a handful of times per video), so the cost is negligible. *)
let calculate_dominant_hue ?(saturation_floor = default_saturation_floor)
    ?(value_floor = default_value_floor) (hsv_frame : Cvdata.t) : float =
  let hm, sm, vm = hsv_channels hsv_frame in
  let rows = Genarray.nth_dim hm 0 and cols = Genarray.nth_dim hm 1 in
  let hist = Array.make Hue_math.bins 0.0 in
  for i = 0 to rows - 1 do
    for j = 0 to cols - 1 do
      let s = float_of_int (px sm i j) and v = float_of_int (px vm i j) in
      if s >= saturation_floor && v >= value_floor then begin
        let h = px hm i j in
        let bin = if h >= Hue_math.bins then Hue_math.bins - 1 else h in
        hist.(bin) <- hist.(bin) +. 1.0
      end
    done
  done;
  let smoothed = Hue_math.smooth_circular hist 2 in
  Hue_math.hue_of_bin (Hue_math.argmax smoothed) ~bins:Hue_math.bins
    ~modulus:Hue_math.hue_modulus

(* Binary (0/255) mask of pixels whose single-channel value lies in [lo, hi],
    built with two thresholds and an AND -- no per-pixel OCaml loop. *)
let mask_between channel lo hi =
  let ge, _ = threshold channel lo 255.0 ~~`THRESH_BINARY in
  let le, _ = threshold channel hi 255.0 ~~`THRESH_BINARY_INV in
  bitwise_and ge le

(* Mask of pixels whose value is >= [floor]. *)
let mask_at_least channel floor =
  let m, _ = threshold channel floor 255.0 ~~`THRESH_BINARY in
  m

(* Keep colour only for pixels whose hue is near [target_hue]; drive everything
    else to grayscale by zeroing its Saturation while leaving Value (brightness)
    intact.

    Implemented entirely with matrix ops:
    - a hue mask from one or two wrap-around [inRange]-style bands, OR-ed;
    - AND-ed with saturation/value validity so near-grey pixels that merely
    land on the target hue are not artificially colourised;
    - [bitwise_and s keep_mask] keeps S where the mask is 255 and zeroes it
    where the mask is 0 (grayscale);
    - re-merge [h; new_s; v]. *)
let apply_selective_color ?(saturation_floor = default_saturation_floor)
    ?(value_floor = default_value_floor) (hsv_frame : Cvdata.t)
    (target_hue : float) (target_tolerance : float) : Cvdata.t =
  match split hsv_frame with
  | h :: s :: v :: _ ->
      let ranges =
        Hue.math.hue_band ~target:target_hue ~tol:target_tolerance
          ~modulus:Hue.math.hue_modulus
      in
      let hue_mask =
        match ranges with
        | [] -> mask_between h 1.0 0.0 (* empty -> all zero *)
        | (lo0, hi0) :: rest ->
            List.fold_left
              (fun acc (lo, hi) -> bitwise_or acc (mask_between h lo hi))
              (mask_between h lo0 hi0) rest
      in
      let sat_mask = mask_at_least s saturation_floor in
      let val_mask = mask_at_least v value_floor in
      let keep_mask = bitwise_and hue_mask (bitwise_and sat_mask val_mask) in
      let new_s = bitwise_and s keep_mask in
      merge [ h; new_s; v ]
  | _ -> invalid_arg "apply selective color: expected a 3-channel HSV frame"
