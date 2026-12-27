# MfWebCamStreamerMFex
  
  
This camera sample extends **MfWebCamStreamerMF** with automatic motion-triggered MP4 recording through the **TMfMotionDetector** component.
  
The original camera preview, microphone input, camera controls and FxServe/browser publication remain available.
Recording uses the same camera samples, so a second camera capture is not opened.
A separate H.264/AAC MP4 writer creates each clip; stopping a clip leaves motion monitoring, preview and streaming running.
  
  
Version: 4.1.0
  
NOTES:
  
* This release is updated for compiler version 17 up to 34.
* SDK version 10.0.28000.2705 (Win 11)
* Requires Windows 7 or later.
* Minimum supported MfPack version: 4.1.0
  
  
## First run
  
1. Select the camera and microphone, as in the original sample. Both inputs are required by the inherited live A/V capture path.
2. Choose a **FxServe folder** for the live files. The default is a private writable folder under `%LOCALAPPDATA%\FactoryX\MfWebCamStreamerMFex\WebCam`. FxServe does not need to be running for local preview and recording. To view the live stream in a browser, choose/configure the WebCam folder served by your FxServe installation and set its browser URL.
3. Choose a private **Record folder**. Its default is `%USERPROFILE%\Videos\MfWebCamStreamerMFex`. The default is separate from the public website. Clips are not added to the live manifest or a recordings gallery; keep this folder outside the web root for private recordings.
4. Leave **Record on motion to:** checked. Click **Start streaming** to start capture, local preview and motion monitoring.
5. Move within a detection area. After the minimum motion period, a new `.mp4` clip starts. The recording label and status memo show its path.
6. Remain still. After the quiet period, the clip is finalized. Capture keeps running and the next movement starts another clip.
7. Click **Stop** to end monitoring, close an active clip and stop streaming. Closing the application also finalizes the clip before releasing the camera.
  
Uncheck **Record on motion to:** to close the active clip and continue monitoring without saving recordings.
Check it again to resume automatic recording; if movement is already confirmed, a clip starts immediately.
  
No camera or microphone is opened just by launching the application.
Capture starts only when you click Start streaming.
  
## Motion settings
  
Edit the numbers, then click **Apply settings** to use them for motion detection.
  
| Field | Allowed values | What it does |
| --- | --- | --- |
| Sensitivity | Integer 0-100; default 50 | Higher values detect smaller brightness changes. Zero is least sensitive; it does not switch detection off. |
| Changed area | Integer 1-100%; default 2% | Percentage of points inside the enabled areas that must change to count as movement. Increase it to reject small changes or camera noise. |
| Min motion | Integer 0-60000 ms; default 200 ms | Confirmation span before recording starts. Zero accepts the first qualifying changed frame. |
| Stop quiet | Integer 0-60000 ms; default 2000 ms | How long recording continues without another detected movement. Each new detection restarts this countdown. |
  
### Automatic value checks
  
The four number fields are checked when you leave a field, for example by pressing Tab or clicking another control. **Apply settings** checks them again.
  
- A number below the allowed minimum becomes the minimum.
- A number above the allowed maximum becomes the maximum.
- An empty field or non-numeric text returns to the value currently applied to the detector.
- Whole numbers are required. Surrounding spaces are removed.
  
For example:
  
| Entry | Corrected value |
| --- | --- |
| Sensitivity `140` | `100` |
| Changed area `0` | `1` |
| Min motion `-10` | `0` |
| Stop quiet `90000` | `60000` |
| Empty or `abc` in a field currently applied as `200` | `200` |
  
Correcting a number does not activate the changes. Click **Apply settings** when you are ready. Applying closes an active recording clip and uses the next camera frame as a fresh baseline. Preview and streaming continue.
  
### Detection areas
  
Each grid row describes an area using **Name**, **On**, **Left**, **Top**, **Right** and **Bottom**.
Coordinates are percentages of the camera picture.
Right and Bottom are end coordinates, rather than width and height.
  
- In **On**, positive integers become `1` (enabled); zero or negative integers become `0` (disabled).
- Numeric coordinates below `0` become `0`, and those above `100` become `100`.
- **Right must be greater than Left**, and **Bottom must be greater than Top**. Each pair keeps at least one percentage point between its edges.
- When you edit an edge, the opposite edge moves if necessary. The edited value is preserved where possible. At the outer limits the pair becomes `99-100` or `0-1`.
  
For example, changing Left to `70` while Right is `60` makes the pair `70-71`.
Changing Right to `20` while Left is `70` makes it `19-20`.
Setting Left to `100` produces `99-100`; setting Bottom to `0` produces Top `0`, Bottom `1`.
If you apply several conflicting values together, Left and Top take priority where possible and Right and Bottom are adjusted.
  
Grid checks run when you leave a numeric cell, leave the grid, or click **Apply settings**.
Complete any partly filled row before applying.
Empty or non-numeric grid cells are not replaced with the detector's values; a partly filled or invalid row is reported in the status log.
  
Use **Add area** and **Remove area** to edit the list, then click **Apply settings**.
The initial row monitors the whole frame.
Remove all rows and apply to restore whole-frame monitoring.
If rows remain but all have On=`0`, no area is monitored.
Overlapping enabled areas are treated as one combined region.
  
For example, Left=`60`, Top=`10`, Right=`95`, Bottom=`100` watches the lower-right part of the picture.
  
### Motion confirmation and stopping
  
Positive **Min motion** values require repeated above-threshold changes spanning the specified time.
Camera drivers may repeat images or produce brief quiet gaps between updates.
Gaps up to 250 ms are tolerated during confirmation, bounded by MaximumFrameGap; a longer gap cancels pending confirmation.
One changed frame alone never confirms motion with a positive minimum.
After recording stops, a new movement must complete a fresh confirmation period.
  
For initial testing, keep Min motion=`200 ms`, Stop quiet=`2000 ms`, Sensitivity=`50` and Changed area=`2%`, then move across a substantial part of the picture.
Increase sensitivity gradually if needed.
If camera noise starts recordings, reduce sensitivity or increase Changed area.
Min motion=`0` bypasses confirmation and can start recording on a single noise spike.
  
**Stop quiet is a delay after movement, rather than a fixed clip length.** With Stop quiet=`4000 ms`, detection at 0 seconds starts a recording and further detection at 3 seconds keeps that same clip open until about 7 seconds.
Further detected movement restarts the delay again.
Stop quiet=`0` closes the clip on the first quiet frame.
  
The Motion label shows the current state and percentage of changed points.
The percentage can briefly rise and return to zero even while recording continues through the quiet delay.
The Recording label shows whether a file is being recorded.
  
Applied settings, area definitions, recording folder and automatic-recording choice are saved in `MfWebCamStreamerMFex.ini` beside that executable.
Unapplied changes are not saved as detector settings.
The original sample's INI is not modified.
  
## Recording behaviour
  
- Every event creates a new `Motion_yyyymmdd_hhnnss_zzz_<id>.mp4` filename. Existing files are never overwritten.
- Clips contain H.264 video and AAC microphone audio from the selected devices. Each clip has an independent zero-based timeline and can be played without the live stream's init/fragments.
- The recorder clones the sample wrapper and rebases only that clone's timestamps. It does not change timestamps or buffer contents used by the live writer/preview.
- Recording starts after motion is confirmed, at the next available frame. There is no pre-trigger buffer. QuietTime supplies a period of continued recording after movement ends.
- Continuous movement keeps the current clip open until quiet, automatic recording is disabled, settings are applied, capture fails, or the application stops. There is no fixed clip-length rotation in this example.
- A stop before the first video sample removes the empty clip. A real encode/finalize failure is reported; a potentially recoverable partial file is retained.
- A recording or motion-processing error disables automatic recording and closes the active writer. The status memo shows the problem. Live capture is retained where possible; fix the folder/device/codec issue and recheck automatic recording to resume.
- A camera/capture failure stops monitoring and finalizes recording. Restart capture after resolving it. If video silently stalls longer than MaximumFrameGap (2000 ms by default), the status timer closes the clip and resets detection; a fresh baseline is taken when frames resume.
  
The second encoder adds CPU/encoder load even though there is only one camera reader.
Use a sensible camera resolution and check the status on the intended PC.
The detector is based on brightness differences: moving shadows, exposure changes or camera shake may trigger it; a stationary person eventually counts as quiet.
It does not identify people or objects.
  
## For programmers
  
`MotionDetector` is a real TMfMotionDetector component stored in `Form.Main.dfm` or `Form.Main.lfm`.
Its OnMotionStarted, OnMotionStopped and OnError events are wired in the form resource.
All added controls, the detection grid and the folder browser are also designer-owned.
  
- **Form.Main.pas:** settings UI, events, unique filenames, status reporting and start/stop policy.
- **SimpleAvCapture.pas:** feeds decoded NV12 frames while the current buffer is locked; serializes recorder access with the capture lock. IMF2DBuffer supplies the actual surface pitch, including negative pitches. A contiguous CPU buffer uses the negotiated stride.
- **MfMotionRecorder.pas:** independent MP4 writer. Configure uses the live input media types, Start reserves a new path, WriteSample clones/timestamps samples, Stop finalizes and releases the writer.
- **Samples/MfComponents/MfMotionDetector.pas:** shared detector for that distribution. The project references it through the component search path rather than keeping a separate copy.
  
Motion events run on the UI thread. The capture callback submits frames to the detector and never calls the UI.
The capture lock ensures that recorder start, sample writes, finalization and detector attachment cannot race each other.
Form shutdown stops capture and detaches the detector before owned components are freed.
  
Resetting/disabling the detector does not synthesize OnMotionStopped, so the form explicitly closes the clip when settings are applied or monitoring ends.
That is important if you reuse this pattern elsewhere.
  
StartMotionRecording and StopMotionRecording are protected virtual methods so an application can replace the policy or another recording backend without changing the detector.
Manual UI input errors and automatic-recording errors are written to the status memo.
  
For the full detector API and buffer-layout contract, see [MfMotionDetector.md](../MfComponents/MfMotionDetector.md).
  
Project: Media Foundation - MFPack - Samples  
Project location: https://github.com/FactoryXCode/MfPack  
https://sourceforge.net/projects/MFPack  
  
First release date: 13/08/2026  
Final release date: 27/12/2026  
  
Copyright © FactoryX. All rights reserved.

