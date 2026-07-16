(* Pure, OpenCV-independent hue mathematics. 

   This module deliberately has no dependency on the OpenCV bindings so that the
   tricky circular-hue logic (wrap-around bands, histogram smoothing, peak
   picking) can be unit-tested without a working OpenCV/OWL install.

   OpenCV stores the Hue of an 8-bit HSV image in the range [0, 180) (one unit =
   2 real degrees), so the hue wheel wraps around modulo 180. *)

let hue_modulus = 180.0
let bins = 180

(* Shortest distance between two hues on a circular wheel of size [modulus]. *)
let circular_distance a b modulus =
  let d = Float.abs (a -. b) in
  Float.min d (modulus -. d)

(* Moving-average smoothing of a *circular* histogram. Because hue wraps, the
   window at the ends wraps around to the other side. Smoothing lets a broad,
   coherent colour region out-vote a single noisy spike, which is what makes the
   "protagonist" colour feel natural rather than picked from one stray pixel. *)
let smooth_circular hist radius =
  let n = Array.length hist in
  if n = 0 || radius <= 0 then Array.copy hist
  else
    Array.init n (fun i ->
        let acc = ref 0.0 in
        for k = -radius to radius do
          let idx = (((i + k) mod n) + n) mod n in
          acc := !acc +. hist.(idx)
        done;
        !acc /. float_of_int ((2 * radius) + 1))

(* Index of the largest bin. *)
let argmax hist =
  let n = Array.length hist in
  if n = 0 then 0
  else begin
    let best = ref 0 in
    for i = 1 to n - 1 do
      if hist.(i) > hist.(!best) then best := i
    done;
    !best
  end

(* Hue at the centre of histogram bin [bin]. *)
let hue_of_bin bin ~bins ~modulus =
  (float_of_int bin +. 0.5) *. (modulus /. float_of_int bins)

(* The one or two inclusive [lo, hi] hue ranges covered by a +/- [tol] band
   around [target], accounting for wrap-around on the circular wheel.

   Keeping a *band* (rather than a single hue) is deliberate: it preserves a
   small range of similar colours so the coloured region looks like a real
   object instead of a hard-thresholded stencil. *)
let hue_band ~target ~tol ~modulus =
  let max_index = modulus -. 1.0 in
  let lo = target -. tol and hi = target +. tol in
  if tol *. 2.0 >= modulus then [ (0.0, max_index) ] (* whole wheel *)
  else if lo < 0.0 then [ (0.0, hi); (modulus +. lo, max_index) ]
  else if hi > max_index then [ (lo, max_index); (0.0, hi -. modulus) ]
  else [ (lo, hi) ]
