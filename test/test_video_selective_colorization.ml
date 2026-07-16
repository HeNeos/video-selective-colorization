open Hue_math

let failures = ref 0

let check name cond =
  if cond then Printf.printf "ok - %s\n" name
  else begin
    Printf.printf "FAIL - %s\n" name;
    incr failures
  end

let approx a b = Float.abs (a -. b) < 1e-6

let () =
  (* --- circular_distance --- *)
  check "circ: plain" (approx (circular_distance 10.0 20.0 180.0) 10.0);
  check "circ: wraps the short way"
    (approx (circular_distance 1.0 179.0 180.0) 2.0);
  check "circ: symmetric"
    (approx
       (circular_distance 5.0 170.0 180.0)
       (circular_distance 170.0 5.0 180.0));

  (* --- hue_band --- *)
  check "band: no wrap -> single range"
    (List.length (hue_band ~target:90.0 ~tol:15.0 ~modulus:180.0) = 1);
  check "band: wraps below 0 -> two ranges"
    (List.length (hue_band ~target:5.0 ~tol:15.0 ~modulus:180.0) = 2);
  check "band: wraps above max -> two ranges"
    (List.length (hue_band ~target:175.0 ~tol:15.0 ~modulus:180.0) = 2);
  check "band: huge tolerance -> whole wheel"
    (match hue_band ~target:90.0 ~tol:100.0 ~modulus:180.0 with
    | [ (lo, hi) ] -> approx lo 0.0 && approx hi 179.0
    | _ -> false);
  check "band: low-wrap ranges are correct"
    (match hue_band ~target:5.0 ~tol:15.0 ~modulus:180.0 with
    | [ (0.0, hi); (lo2, hi2) ] ->
        approx hi 20.0 && approx lo2 170.0 && approx hi2 179.0
    | _ -> false);

  (* --- argmax --- *)
  check "argmax: picks max index" (argmax [| 1.0; 5.0; 3.0 |] = 1);
  check "argmax: empty is 0" (argmax [||] = 0);

  (* --- smooth_circular --- *)
  check "smooth: preserves length"
    (Array.length (smooth_circular [| 1.0; 2.0; 3.0; 4.0 |] 1) = 4);
  check "smooth: radius 0 is identity"
    (smooth_circular [| 1.0; 2.0; 3.0 |] 0 = [| 1.0; 2.0; 3.0 |]);
  check "smooth: a lone spike still peaks at its bin"
    (let h = Array.make 10 0.0 in
     h.(4) <- 100.0;
     argmax (smooth_circular h 2) = 4);

  (* --- hue_of_bin --- *)
  check "hue_of_bin: bin centre"
    (approx (hue_of_bin 0 ~bins:180 ~modulus:180.0) 0.5);
  check "hue_of_bin: last bin"
    (approx (hue_of_bin 179 ~bins:180 ~modulus:180.0) 179.5);

  if !failures = 0 then print_endline "All tests passed."
  else begin
    Printf.printf "%d test(s) failed.\n" !failures;
    exit 1
  end
