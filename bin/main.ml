open Opencv
open Video_selective_colorization

(* Configuration *)

type config = {
  input : string;
  output : string;
  threshold : float; (* absolute mean-diff needed for a cut *)
  tolerance : float; (* hue band half-width, OpenCV units (0-179) *)
  saturation_floor : float; (* min S to count a pixel as coloured *)
  value_floor : float; (* min V to count a pixel as coloured *)
  min_scene_len : int; (* min frames between cuts *)
  adaptive_factor : float; (* cut must exceed this x running-avg diff *)
}

let usage =
  "Usage: video-selective-colorization <input> <output>\n\
  \ [--threshold F] scene-cut sensitivity (mean frame diff, default 15)\n\
  \ [--tolerance F] hue band half-width, 0-179 scale (default 15)\n\
  \ [--sat-min F] min saturation to keep colour (default 60)\n\
  \ [--val-min F] min brightness to keep colour (default 40)\n\
  \ [--min-scene-len N] min frames between scene cuts (default 0)\n\
  \ [--adaptive-factor F] cut must exceed F x running-avg diff (default 2.5)"

let parse_args () =
  let input = ref None and output = ref None in
  let threshold = ref 15.0 and tolerance = ref 15.0 in
  let sat = ref 60.0 and vfl = ref 4.0 in
  let minlen = ref 8 and adaptive = ref 2.5 in
  let positional s =
    if !input = None then input := Some s
    else if !output = None then output := Some s
    else raise (Arg.Bad ("unexpected argument: " ^ s))
  in
  let spec =
    [
      ("--threshold", Arg.Set_float threshold, " scene-cut sensitivity");
      ("--tolerance", Arg.Set_float tolerance, " hue band half-width (0-179)");
      ("--sat-min", Arg.Set_float sat, " min saturation to keep colour");
      ("--val-min", Arg.Set_float vfl, " min brightness to keep colour");
      ("--min-scene-len", Arg.Set_int minlen, " min frames between cuts");
      ("--adaptive-factor", Arg.Set_float adaptive, " relative cut factor");
    ]
  in
  Arg.parse spec positional usage;
  match (!input, !output) with
  | Some input, Some output ->
      Ok
        {
          input;
          output;
          threshold = !threshold;
          tolerance = !tolerance;
          saturation_floor = !sat;
          value_floor = !vfl;
          min_scene_len = !minlen;
          adaptive_factor = !adaptive;
        }
  | _ -> Error usage

(* ---------------------------------------------------------------------------------
  Frame loop: a pure fold of Scene_state.t over the video stream.
  [Video_capture.read] returns [(frame, ok)]; [ok] is false at end of stream.
 ----------------------------------------------------------------------------------- *)

let rec process_video cfg capture writer state =
  let frame, ok = Video_capture.read capture in
  if not ok then ()
  else begin
    let current_gray = cvt_color frame ~~`COLOR_BGR2GRAY in
    (* 1. Scene-change decision. The very first frame always starts a scene. *)
    let is_new_scene, diff =
      match state.Scene_state.prev_frame with
      | None -> (true, 0.0)
      | Some prev ->
          let d = Scene_state.frame_diff prev current_gray in
          let cut =
            Scene_state.is_scene_cut ~diff:d ~state ~threshold:cfg.threshold
              ~min_scene_len:cfg.min_scene_len
              ~adaptive_factor:cfg.adaptive_factor
          in
          (cut, d)
    in
    (* 2. Determine the hue to use. It is (re)computed only at a cut and then
      locked for the whole scene, guaranteeing no colour jitter within a
      scene while still adapting across cuts. *)
    let hsv_frame = cvt_color frame ~~`COLOR_BGR2HSV in
    let active_hue =
      if is_new_scene then begin
        let hue =
          Color_math.calculate_dominant_hue
            ~saturation_floor:cfg.saturation_floor ~value_floor:cfg.value_floor
            hsv_frame
        in
        Printf.printf "Scene cut (diff %.2f) -> locked hue %.1f\n%!" diff hue;
        hue
      end
      else Option.get state.Scene_state.locked_hue
    in
    (* 3. Selective colourisation + convert back to BGR for writing. *)
    let processed_hsv =
      Color_math.apply_selective_color ~saturation_floor:cfg.saturation_floor
        ~value_floor:cfg.value_floor hsv_frame active_hue cfg.tolerance
    in
    let final_frame = cvt_color processed_hsv ~~`COLOR_HSV2BGR in
    Video_writer.write writer final_frame;
    (* 4. Build next state and recurse *)
    let next_state =
      {
        Scene_state.prev_frame = Some current_gray;
        locked_hue = Some active_hue;
        frames_since_cut =
          (if is_new_scene then 0 else state.frames_since_cut + 1);
        diff_ema = Scene_state.update_diff_ema state diff;
      }
    in
    process_video cfg capture writer next_state
  end

let mux_audio ~video_only ~original ~output =
  let cmd =
    Printf.sprintf
      "ffmpeg -y -loglevel error -i %s -i %s -map 0:v:0 -map 1:a:0> -c:v copy \
       -c:a aac -shortest %s"
      (Filename.quote video_only)
      (Filename.quote original) (Filename.quote output)
  in
  match Sys.command cmd with
  | 0 -> Ok ()
  | code -> Error (Printf.sprintf "ffmpeg audio mux failed (exit %d)" code)

let run cfg =
  if not (Sys.file_exists cfg.input) then
    Error (Printf.sprintf "Input file not found: %s" cfg.input)
  else begin
    print_endline "Initializing video capture...";
    let capture = Video_capture.video_capture2 cfg.input in
    if not (Video_capture.is_opened capture) then
      Error (Printf.sprintf "Could not open video: %s" cfg.input)
    else begin
      let fps =
        let f = Video_capture.get capture ~~`CAP_PROP_FPS in
        if f <= 0.0 then 25.0 else f
      in
      let width =
        int_of_float (Video_capture.get capture ~~`CAP_PROP_FRAME_WIDTH)
      in
      let height =
        int_of_float (Video_capture.get capture ~~`CAP_PROP_FRAME_HEIGHT)
      in
      let fourcc = Video_writer.fourcc 'm' 'p' '4' 'v' in
      let size = { width; height } in
      let tmp = Filename.remove_extension cfg.output ^ ".video.mp4" in
      let writer = Video_writer.video_writer2 tmp fourcc fps size in
      if not (Video_writer.is_opened writer) then begin
        Video_capture.release capture;
        Error (Printf.sprintf "Could not open writer for: %s" tmp)
      end
      else begin
        process_video cfg capture writer Scene_state.initial_state;
        Video_capture.release capture;
        Video_writer.release writer;
        let result =
          mux_audio ~video_only:tmp ~original:cfg.input ~output:cfg.output
        in
        (try Sys.remove tmp with _ -> ());
        result
      end
    end
  end

let () =
  match parse_args () with
  | Error msg ->
      prerr_endline msg;
      exit 2
  | Ok cfg -> (
      match run cfg with
      | Ok () -> Printf.printf "Done. Wrote %s\n" cfg.output
      | Error e ->
          prerr_endline ("Error: " ^ e);
          exit 1)
