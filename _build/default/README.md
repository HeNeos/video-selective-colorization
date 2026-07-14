# OCaml Selective Colorizer

A functional video processing pipeline written in OCaml using OpenCV C-bindings. This tool takes a video file, detects scene changes, calculates the "protagonist" (dominant) color of each scene, and turns the rest of the frame grayscale, dynamically updating only when a camera cut occurs.

## Architecture & Implementation

The project relies on **Dune** for the build system and **OpenCV** for heavy matrix operations and video I/O. By using C-bindings, we bypass OCaml's performance bottlenecks in raw video encoding/decoding, while keeping the logic strictly functional and safe.

### The Pipeline
1. **State Machine:** We avoid global mutability by passing a `Scene_state.t` record recursively through the frame-processing loop. This holds the previous frame and the currently locked hue.
2. **Scene Detection:** We perform frame differencing. We convert frames to grayscale, calculate the absolute difference matrix, and find the mean. A spike in this mean indicates a camera cut.
3. **Selective Colorization:** The frame is converted to HSV space. We calculate the dominant hue using a histogram on the `H` channel. For pixels falling outside a specified tolerance around the dominant hue, we zero out the `S` (Saturation) channel, forcing them to grayscale.

## Current Plan
- [x] Set up Dune build environment and link OpenCV.
- [x] Implement the recursive State Machine for video I/O.
- [x] Implement Scene Change Detection via frame differencing.
- [ ] Implement Histogram math to find the peak Hue.
- [ ] Implement matrix masking to selectively zero out saturation.
- [ ] Add command-line argument parsing (input/output paths).

## What is Missing / Next Steps

1. **Matrix Splitting & Masking:** OpenCV bindings in OCaml can be syntactically verbose for element-wise array operations. The `apply_selective_color` function currently has stubs and needs the specific OpenCV `inRange` and `bitwise_and` operations mapped to OCaml to effectively mask the image without iterating pixel-by-pixel (which would be too slow).
2. **Audio Preservation:** OpenCV's `VideoWriter` **does not** handle audio. It only writes video frames. To keep the original audio, a final step must be added where OCaml uses `Sys.command` to invoke FFmpeg to merge `output.mp4` with the audio stream extracted from `input.mp4`.
3. **Histogram Implementation:** The logic to find the dominant color requires iterating over the H-channel matrix, throwing out pixels with low Value (blacks) or low Saturation (whites/grays), and tallying the remaining hues. 
4. **Error Handling:** Currently, the code panics if `input.mp4` is not found. We need robust handling using `Result` or `Option` types for file I/O.
