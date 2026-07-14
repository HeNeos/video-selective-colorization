open Opencv
open Video_selective_colorization

let threshold = 15.0
let tolerance = 15.0

let rec process_video capture writer state =
  match VideoCapture.read capture with
  | None -> print_endline "Finished processing video."
  | Some frame ->
      let current_gray =
        Imgproc.cvtColor frame Imgproc.ColorConversion.BGR2GRAY
      in
      let hsv_frame = Imgproc.cvtColor frame Imgproc.ColorConversion.BGR2HSV in

      (* 1. Check for Scene Change *)
      let is_new_scene =
        match state.Scene_state.prev_frame with
        | None -> true
        | Some prev -> Scene_state.is_scene_cut prev current_gray threshold
      in

      (* 2. Determine Dominant Hue *)
      let active_hue =
        if is_new_scene then begin
          print_endline "Scene cut detected! Calculating new dominant color...";
          Color_math.calculate_dominant_hue hsv_frame
        end
        else Option.get state.Scene_state.locked_hue
      in

      (* 3. Apply the Grayscale Mask *)
      let processed_hsv =
        Color_math.apply_selective_color hsv_frame active_hue tolerance
      in
      let final_frame =
        Imgproc.cvtColor processed_hsv Imgproc.ColorConversion.HSV2BGR
      in

      (* 4. Write to disk and loop *)
      VideoWriter.write writer final_frame;

      let next_state =
        {
          Scene_state.prev_frame = Some current_gray;
          locked_hue = Some active_hue;
          frames_since_cut =
            (if is_new_scene then 0 else state.frames_since_cut + 1);
        }
      in
      process_video capture writer next_state

let () =
  let input_path = "input.mp4" in
  let output_path = "output.mp4" in

  print_endline "Initializing video capture...";
  let capture = VideoCapture.create input_path in

  let fps = VideoCapture.get capture VideoCapture.Property.FPS in
  let width =
    int_of_float (VideoCapture.get capture VideoCapture.Property.FRAME_WIDTH)
  in
  let height =
    int_of_float (VideoCapture.get capture VideoCapture.Property.FRAME_HEIGHT)
  in
  let size = (width, height) in

  (* Define the codec (mp4v is standard for mp4) *)
  let fourcc = VideoWriter.fourcc 'm' 'p' '4' 'v' in
  let writer = VideoWriter.create output_path fourcc fps size in

  process_video capture writer Scene_state.initial_state;

  VideoCapture.release capture;
  VideoWriter.release writer
