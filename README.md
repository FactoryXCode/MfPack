# About MfPack
  
 Delphi translations for Microsoft Media Foundation and related APIs.
  
# MfPack covers the Delphi translations of:
  
- Core Audio APIs:
  * Windows Audio Session API (WASAPI) 
  * DeviceTopology API
  * EndpointVolume API
  * Multimedia Device (MMDevice) API
- Microsoft Media Foundation API (successor of DirectShow).
- XAudio2 API (XBox game development, successor of DirectSound).
- Microsoft DirectX APIs (D2D1, D3D9, D3D11, D3D12, DirectComposition, DXGI,  
  DirectWrite and DXVA) Note that D3D11 and above are part of Media Foundation.
- Windows Imaging Component (WIC) API.
- MPEG2 API.
- The complete Windows Media (WinMM) API.
  
# MfPack APIs and Samples
  
- Cast V2.2 API (Chromecast)
- FxServe V1.1 API (Reverse Proxy Server)
- [Denon and Marantz HEOS-CLI API](https://github.com/FactoryXCode/FactoryX-Denon-HEOS)
- Media Foundation, WASAPI, XAudio2 and streaming samples.
  
  
# <u>Latest release:</u> 
  
# MfPack Version 4.1.0  
Delphi XE2 (minimum recommended version: Delphi XE7) up to and including Delphi 13.1  
SDK version: 10.0.28000.2705 (Windows 11).  
This completely revised MfPack version covers many bug fixes and updates.
### [DOWNLOAD this version of MfPack](https://github.com/FactoryXCode/MfPack/archive/refs/heads/Master.zip)  
![RL](MfPack/Pic/RL.svg)
  
  
# Free Pascal / Lazarus  
MfPack has been ported to FPC 3.2.2 / Lazarus 4.8.  
[Go to MfPack-FPC](https://github.com/FactoryXCode/MfPack-FPC).  
  
**Important note:**  
The latest Windows 11 versions do not support Dolby AC-3 and H.265 (hvec) encoders, except for those versions that where updated from version 22H2.  
Those you can buy from Microsoft Store or download elsewhere.  
To preserve Dolby AC-3 and HEVC codecs from Windows versions 23H2 and earlier, read [this](MfPack/Docs/Dolby%20and%20HEVC%20for%20Windows%2011.md)   
  
  
# Samples
  
## MfVideoThumbNails Sample

Demonstrates how to use the source reader to get video thumbnail images.  
For indepth information see the [VideoThumbNails example and documentation.](https://learn.microsoft.com/en-us/windows/win32/medfound/videothumbnail-sample)
  
*This sample app needs the D2D1 Api. If your Delphi version doesn't have the D2D1 API, May 2019 update or later, use the D2D1 MfPack version.*
  
![](MfPack/Pic/VideoThumbNailsSample.jpg)
  
![RL](MfPack/Pic/RL.svg)

## MediaEngine Player Samples  

**MfMediaEnginePlayer 1 Sample**  

This is the basic class of MfMediaEnginePlayer (IMFMediaEngine), containing the necessary methodes to play a mediafile.
  
  
**MfMediaEnginePlayer 2 & IMFTimedText Sample**
  
MediaEngine player (IMFMediaEngine(Ex)) with support for subtitles (closed captions) using the IMFTimedTextNotify interface.
The application has options to use a layer to project subtitles or burned in subtitles in the videostream.  
  
![](MfPack/Pic/MediaEnginePlayer2.jfif)
  
![RL](MfPack/Pic/RL.svg)  
  
## MfTranscode Samples
  
Demonstrates using the transcode API to transcode a source file (audio or video) to  
a different format (audio or video).  
  
**MfTranscode Sample 1**

Demonstrates using the transcode API to transcode a source file to a Windows Media format (wma or wmv).  

  
**MfTranscode Sample 2**  
  
Demonstrates using the transcode API to transcode a source file (audio or video) to a different format (audio or video) supported by Media Foundation.  
The sample audio can be configured in detail, dependent of the audio codec supported by Media Foundation.  
The video format can be configured within the margins of the resolution format.  
  
Supported, but not limited, formats in this sample are:  
  
Audio  
Waveform Audio File Format (wav)  
MPEG Audio Layer III (mp3)  
Free Lossless Audio Codec (flac)  
MPEG-4 Audio (m4a)  
Windows Media Audio (wma)  
  
Video   
Audio Video Interleave (avi)  
MPEG-4 Video with AAC Audio (mp4)  
MPEG-4 Video with Dolby AC-3 Audio (mp4)  
Windows Media Video (wmv)  
  
![](MfPack/Pic/MfTranscode%20Sample%202.png)
  
![RL](MfPack/Pic/RL.svg) 
  
## MfSimpleCapture Samples
  
**Sample 1**
This example shows, how you have to implement capturing within a session.  
Note: The old MS sample used the deprecated IMFplayer interface.  
  
![](MfPack/Pic/MfSimpleCapture.png)

**Sample 2**  
This sample uses the DirectShow IAMCameraControl and IAMVideoProcAmp interfaces to control camera settings.  
  
![](MfPack/Pic/MfSimpleCapture_2.png)  

**Sample 3**  
This sample is based on MfSimpleCapture Sample 2.  
It uses the Media Foundation camera source, Media Session, partial capture topology and EVR preview and uses native source controls and the newer MF camera interfaces for configuration.  
  
![](MfPack/Pic/MfSimpleCapture_3.png)  

![RL](MfPack/Pic/RL.svg)  

## MfComponents Samples

This package contains the following -installable- components:  
  
* TQTimer - Queue Timer component. For precise timing.
* MfAudioEndPoint - Audio EndPoint component that responds to volume changes.
  Uses: IAudioEndpointVolumeEx, IAudioEndpointVolumeCallback and IMMDeviceEnumerator.
* TThreadedQTimer - A threaded queue timer (experimental)

***Visual controls***

**MfPeakMeter, MfPeakMeterEx MfPeakMeterMmcs component samples**
  
Those samples shows how to create a peakmeter also known as VUmeter control.
  
![](MfPack/Pic/MfPeakmeter.jfif)
  
An example about how to create a MfAudioVisualizer control - A visual component that uses loopback, Peak/RMS, optional spectrum bars or VU.  
This sample is part of the Samples/MfComponents package.  

![](MfPack/Pic/MfAudioVisualizer.png)
  
**WASAPI player / dsp / mft components:**
  
* MfWasApiPlayerEngineComponent - WasApi renderer component supporting the MfWasApiEffectsRack and effects.
* MfParametricEqComponent - Parametric equalizer component.
* MfFlangerEchoComponent - Flanger / Echo component.
* MfCompressorLimiterComponent - Compressor / Limiter component.
* MfPitchTempoComponent - Pitching / tempo component.
* MfChorusComponent - Chorus component.
* MfWasApiEffectsRack - Effects rack component that controls FX DSP's and MFT's.
  
Note: On how to use these components, please read the WasApiPlayer sample 5 documentation.
  
**Other files and helpers for the components.**  
  
* PcmLib.pas - A convenient unit that is capable of recoding diverse WAV formats.
* WASAPIEngine.pas - Universal WASAPIEngine.
* MfLWFileBrowser - A lightweigth filebrowser with fast network support. 
  
![RL](MfPack/Pic/RL.svg) 
  
## AudioClip, AudioClipEx and AudioClipEx2 samples
  
Demonstrates using the IMFSourceReader API to extract uncompressed media data from a media file.
This sample application reads audio data from a media file and writes the uncompressed audio to a WAVE file.  
The AudioClipEx sample demonstrates using the IMFSourceReader and IMFSourceReaderCallback API to extract uncompressed audiodata from a media file.  
  
The AudioClipEx2 sample demonstrates using the IMFSourceReader, 
IMFSourceReaderCallback and IMFSinkWriter API to extract uncompressed audiodata from a media file and write the audio to a wav.
It also uses threads for better responsiveness.  
  
![](MfPack/Pic/AudioClipExSample.jpg)
  
![RL](MfPack/Pic/RL.svg) 

## MfPlayer Samples  
  
Player samples, based on the original Microsoft CPlayer sample.  
There are 4 samples in 4 project degrees.  
  
- **MfPlayer I** : The basic player sample.  
- **MfPlayer II** : The extended version I sample.  
- **MfPlayer X** : This is an example that shows how to use the IMFTimer, language tags, subtitles (SubRip, MicroDvd and WebVTT), RegEx (Regular Expressions) and how to get media properties.  
- **MfPlayer X2** : This example is based on the MfPlayer X project, but replaces the floating subtitle overlay with a real video-frame subtitle pipeline.  
  Subtitles are now injected into the decoded video for local playback.  
  Added MP4 export and Chromecast/Android TV/Google TV streaming support.  
  The Player also demonstrates how Media Foundation playback, timed text,  
  MFT processing, Source Reader/Sink Writer transcoding, IMFByteStream,  
  mDNS, TLS, MfPack Cast V2.2 messages and a local HTTP server can work together  
  inside a Delphi application, without using 3th party components.  
  
![](MfPack/Pic/MfMediaPlayer_X.jfif)

![RL](MfPack/Pic/RL.svg)   
  
  
## MfPlaylist Samples  

**MfPlayList**  
  
This is a VCL implementation of Microsoft's [How to Create a Playlist](https://learn.microsoft.com/en-us/windows/win32/medfound/how-to-create-a-playlist).  

**About this sample**

| Microsoft step | Sample implementation |
| --- | --- |
| 1. Create the Media Session | `TMfPlaylistPlayer.BuildPlaylist`: `MFCreateMediaSession`, callback subscription and presentation clock |
| 2. Create the Sequencer Source | `BuildPlaylist`: `MFCreateSequencerSource`, query `IMFMediaSource` and `IMFMediaSourceTopologyProvider` |
| 3. Create native media sources | `AddSegment`: `IMFSourceResolver.CreateObjectFromURL` and the native source's presentation descriptor |
| 4. Create partial topologies | `CreateTopology`: source-stream nodes connected to audio renderer and EVR output nodes; the topology loader inserts decoders |
| 5. Append topologies | `AddSegment`: `AppendTopology`, with `SequencerTopologyFlags_Last` on the final entry; clear the previous last flag as each entry is added |
| 6. Queue the first topology | `BuildPlaylist` obtains the **sequencer's** presentation descriptor; `QueuePresentation` gets the provider's rewritten topology and submits it to the session |
| 7. Handle session events | `ProcessEvent`: `MENewPresentation` supplies the next descriptor to `QueuePresentation`; status events drive the UI and active segment |
| 8. Shut down | `ClosePlaylist`: shut down the sequencer's media source, close and await the session's close notification, then shut down the session |

![](MfPack/Pic/MfPlaylist_s.png)
  
**MfPlayList 2**  

This is the extended MfPlayList sample, that supports:
- Drag & Drop.
- Chromecast.
-.
- Save and load playlist files (.m3u8).
- Playlists in playlist files.
- Artwork for audio.
- Dedicated volume control for local playback, Chromecast or HEOS.
  
![](MfPack/Pic/MfPlaylist2_s.png)  
  
![RL](MfPack/Pic/RL.svg)   
    
## MfProtectedPlayback Sample
  
This sample demonstrates playback of clear and protected media with Microsoft Media Foundation and the Protected Media Path (PMP).
It is a close Delphi translation of Microsoft's `ProtectedPlayback` C++ sample.  
  
The translation of this Microsoft sample preserves the structure, class names, method names and control flow of the original sample wherever Delphi permits them. 
The sample includes the original C++ code for references.  

![](MfPack/Pic/MfProtectedPlayback.png)

![RL](MfPack/Pic/RL.svg)   
  
## Volume Ducking Samples  
  
**Ducking Media Player**
  
This sample implements a simple media player that responds to the "ducking" feature in Windows 7 and later.  
It also implements a volume control which tracks to the volume control in the volume mixer.  
  
![](MfPack/Pic/DuckingMediaPlayerSample.jpg)
  
---
  
**Ducking Capture Sample**
  
This sample implements a simple "Chat" that demonstrates the Windows audio ducking feature.  
In capture mode, audio from the default communications capture endpoint is routed to the default playback endpoint.  
Select 'Use default input device' in the application to hear the routed input.  
  
![](MfPack/Pic/ChatDemo.jfif)
  
![RL](MfPack/Pic/RL.svg)  

## WebCamStreamer Samples  
  
**MfSimpleWebCamStreamer**
  
This sample demonstrates how to capture from a webcam and microphone with Microsoft Media Foundation, encoding the result as H.264
and AAC and publishing the live stream directly to a web browser through fragmented MP4 and Media Source Extensions (MSE).  
It demonstrates the complete path from Media Foundation capture to a browser-playable live stream without requiring another external media server on a local network.

![](MfPack/Pic/MfSimpleWebCamStreamer.png)
  
![RL](MfPack/Pic/RL.svg)  
  
**MfWebCamStreamer**
  
This sample is the extended version of MfSimpleWebCamStreamer, that uses FxServe to stream over the internet.  
Within a browser or installable PWA, users can watch the video and are able to take snapshots or record the camera stream.  
Note: A PWA operates like an app, that can be installed via the Install option in any modern browser.  
There is no need to get a PWA from any "Store". See [What's a PWA?](MfPack/Docs/What%20is%20a%20PWA.md)  
  
The browser player includes:  
  
- A live elapsed timer;
- PNG snapshots of the current camera frame;
- Client-side recording through `MediaRecorder` (downloaded as WebM);
- Live viewer count with privacy-masked IP addresses;
- Sound, playback, reconnect and live-edge controls.
  
![](MfPack/Pic/MfWebCamStreamer.png)

**MfWebCamStreamerMF**

is an FxServe-based follow-up to `MfWebCamStreamer`.  
It captures webcam video and microphone audio with Media Foundation, 
encodes one H.264/AAC fragmented-MP4 stream and publishes that stream into an FxServe web root for LAN or public (WAN) HTTPS viewing.  
  
It uses the modern Media Foundation camera settings interfaces:  
  
- IMFExtendedCameraController and IMFExtendedCameraControl: Introduced in Windows 10 Build 19041 to query capabilities, get or set flags, lock raw payloads, and commit KSPROPERTYSETID_ExtendedCameraControl settings to the camera driver.
- IMFCameraControlDefaults: Configures default values, inspects accepted range, step size, and default metadata (GetRangeInfo), checks whether a control applies before or after streaming begins (GetType), and edits the control payload directly (LockControlData / UnlockControlData).
- IMFCameraControlDefaultsCollection: Collects control default entries, including adding extended controls from KSPROPERTYSETID_ExtendedCameraControl via GetOrAddExtendedControl.
- IMFCameraControlMonitor and IMFCameraControlNotify: Subscribes to camera controls (AddControlSubscription / RemoveControlSubscription), starts or stops monitoring (Start / Stop), and delivers IMFCameraControlNotify::OnChange callbacks when control state changes.

**MfWebCamStreamerMFex**

MfWebCamStreamerMFex is a follow-up of MfWebCamStreamerMF.  
This camera sample extends **MfWebCamStreamerMF** with automatic motion-triggered MP4 recording through the **TMfMotionDetector** component sample.
  
The original camera preview, microphone input, camera controls and FxServe/browser publication remain available.
A separate H.264/AAC MP4 writer creates each clip; stopping a clip leaves motion monitoring, preview and streaming running.
  
![](MfPack/Pic/MfWebCamStreamerMFex.png)


![RL](MfPack/Pic/RL.svg)  

## CastPlayer Samples  

  
**MfSimpleCastPlayer Sample**  
  
**This sample demonstrates:**  
  
- Asynchronous Chromecast discovery.
- Device selection.
- Casting a compatible local file through a built-in HTTP server.
- Casting a directly reachable HTTP/HTTPS media URL.
- Play, pause, stop, seek, volume, mute and disconnect.
- External subtitle files and embedded text-subtitle enumeration. External subtitle files are preferred when the same language exists in both sources.
- Exact embedded-track selection and subtitle switching while casting.
  
The sample enables the optional Media Foundation conversion stack.
Compatible MP4/H.264/AAC, WebM, MP3, M4A and AAC sources use direct play.
Containers such as MKV are converted to fragmented MP4 and published by the build-in HTTP server.  
Please read the white paper document [MfPack_Chromecast_API_White_Paper.txt](MfPack/Cast/MfPack_Chromecast_API_White_Paper.txt) for full details using the MfPack Cast API.  
  
![](MfPack/Pic/MfSimpleCastPlayer.png)
  
---
  
**MfCastPlayer Sample**
  
This it the extended version of MfSimpleCastPlayer.  
  
**This sample demonstrates the following additions of MfSimpleCastPlayer:**
  
- Casting a YouTube URL through an application-provided `IMfCastSourceResolver` implementation;
- A fast YouTube mode that resolves a combined H.264/AAC stream for direct playback;
- A best-quality YouTube mode that downloads separate video and audio streams and merges them into an MP4 file;
- Local video and audio preview through the `TMfCast` main interface;
- Audio-only playback with optional JPG, PNG, BMP, or GIF artwork;
- Heartbeat monitoring and automatic cleanup when the receiver is switched off or stops responding.
  
The sample enables the optional Media Foundation conversion stack.  
Compatible MP4/H.264/AAC, WebM, MP3, M4A, AAC, FLAC, WAV and Ogg sources can use direct playback.
Other containers and codecs, including AVI and MKV when required, are remuxed or converted to fragmented MP4 and published by the build-in HTTP server.  
  
Please read [MfPack_Chromecast_API_White_Paper.txt](MfPack/Cast/MfPack_Chromecast_API_White_Paper.txt) for full details about using the MfPack Cast API.  
  
![](MfPack/Pic/MfCastPlayer.png)
  
---

**MfCastPlayer Sample II**
  
This is the alternative version of MfCastPlayer.  
  
**This sample demonstrates the following differences of MfCastPlayer:**  
  
The sample uses DXGI desktop duplication to make it possible casting from for example browser or other player content.  
It avoids installing 3th party apps viewing web content like YouTube.  
There is some trade off: The quality of origin is downgraded to the monitor resolution it play's on.

![RL](MfPack/Pic/RL.svg)  

## Frame/Snapshot Capture Samples  
  
**MFFrameCapture sample**
  
Demonstrates how to capture an image (synchronous or A-synchronous) using the IMFSourceReader.
  
![](MfPack/Pic/MfFrameCapture.png)

---
  
**CameraFrameCapture sample**
  
Demonstrates how to capture a still image or so called snapshot (A-synchronous) from a 
capture device such as a webcam or camera using the IMFSourceReader.
  
![](MfPack/Pic/CameraFrameCaptureSample.png)
  
---
  
**CaptureEngineVideoCapture sample**
  
Demonstrates how to capture a snapshot or a recording (A-synchronous) from a capture device,  
such as a webcam using the IMFCaptureEngine and IMFCapturePreviewSink.  
This sample also demonstrates how to use the MfMediaTypeDebug API.  
  
![](MfPack/Pic/MFCaptureEngineVideoCapture.jpg)
  
![RL](MfPack/Pic/RL.svg)  

## SinkWriterToEncodeVideo Samples  
  
  
**Example 1**  
Creates a simple green bitmap (640x480) and store it to a file with a length of 20 seconds.  
  
**Example 2**  
Demonstrates how to use the SinkWriter to create a video from one or more bitmap files.  
  
![](MfPack/Pic/SinkWriterSample.png)
  
**Example 3**  
Demonstrates how to use the SinkWriter to create a video from one or more image files including audio.
  
![](MfPack/Pic/ImageToVideo_3.jpg)

  
![RL](MfPack/Pic/RL.svg)
  
## LoopBackCapture Samples  
  
**LoopBackCapture Sample 1**
  
This sample shows, how to capture sound from your soundcard using  and save this capture  
with the quality that is supported by your soundcard.  
  
![](MfPack/Pic/LoopBackCapture.png)
  
---
  
**LoopBackCapture Sample 2**
  
This sample demonstrates how to capture system audio either from a specific process tree or for all process except 
a process tree and the use of ActivateAudioInterfaceAsync Win32 API with a new initialization structure.  
The new data structure makes it possible to restrict captured audio data to that rendered by a specific process and any of its child processes.  
Windows 10 has always supported capturing all audio that is played on an audio endpoint (referred to as "system" loopback capture),  
which captures all audio from all apps that are playing sounds on the chosen audio endpoint.  
  
With the new structure, only audio from the specified process,  
and its children, will be captured. Audio rendered by other processes will not be captured.  
A flag is also provided to reverse the behavior, capturing all system audio *except* those from the the specified process (and its children).  
Furthermore, the capture is not tied to a specific audio endpoint, eliminating the need to create a separate IAudioClient to capture from each physical audio endpoint.  
  
If the processes whose audio will be captured does not have any audio rendering streams,  
then the capturing process receives silence.  
  
It also demonstrates how to get a process by using the tlhelp32 API, to list a snapshot of running processes and be able to pick one.  
The application is provided with a dialog to select a running process from the process tree you want to pick and has a button to get the current PID of your application.  
  
The application is using MMCSS and runs the rendering part in a separate thread.  
  
![](MfPack/Pic/LoopbackCapture2.png)
  
---
  
**Threaded Loopback Capture Sample**
  
Demonstrates how to capture sound from a rendering or capture device (one of the soundcard's endpoints) using in combination with mmio to write wav-files.  
This sample lets you to choose between different latency's and buffersize for better sound to eliminate buffer related gliches.  
  
*It has some more advanced features like:*  
   - The rendering part is running in a separate thread to eliminate glitches.
   - Able to use MMCSS (Multimedia Class Scheduler service).
   - Stream switch detection.
   - Possibility to write wav data in native format 44.1 kHz/ 16 bit PCM or
     the soundcard's audio format (including Uncompressed IEEE floating-point audio).
  
![](MfPack/Pic/ThreadedLoopbackCapture.png)
  
![RL](MfPack/Pic/RL.svg)

  
## XAudio2Player Samples  
  
XAudio2 is the long-awaited replacement for DirectSound.  
It addresses several outstanding issues and feature requests, like low latency etc.  
  
**XAudio2Player Basic Player Sample**
    
This sample demonstrates how to use XAudio2 to render different file formats like WAV, FLAC, MP3 etc.  
The sample uses the IMFSourceReader to decode the format suitable for playing in XAudio2.  
It shows you the basics of using XAudio2 without formatting the mediatypes yourself.  
The sample uses the MfPeakMeter component. This requires that you install the MfComponents.  
In your projectsettings you have to add ..MfPack\Samples\MfComponents in the project options searchpath.  
  
![](MfPack/Pic/XAudio_Basic_Sample.png)
  
---
  
**XAudio2Player Sample 2**
  
This sample shows you how to implement the IXAudio2VoiceCallback.  
The sample uses the MfPeakMeter component. This requires that you install the MfComponents.  
In your projectsettings you must add ..MfPack\Samples\MfComponents in the project options searchpath.  
It also has a pitch control.  
  
![](MfPack/Pic/XAudio2_Sample2.png)
  
---
  
**XAudio2Player Sample 3**
  
This sample demonstrates how to implement XAudio2 effects and  
how to go forward or backward during playing with a progressbar and keeping up progress.  
  
It shows you how to implement events and methods instead of using messages from the XaudioEngine.  
The sample uses the MfPeakMeter component. This requires that you install the MfComponents.  
In your projectsettings you have to add ..MfPack\Samples\MfComponents in the project options searchpath.  
  
![](MfPack/Pic/XAudio2_Sample3.png)
  
---
  
**XAudio2Player Sample 4**
  
This sample demonstrates a Media Foundation–based streaming audio player built on top of XAudio2.  
  
Audio files (WAV, MP3, FLAC, AAC, etc.) are decoded on-the-fly using the  
Media Foundation Source Reader and rendered through XAudio2 using a multi-buffer* *streaming model.  
Playback control (Play, Pause, Stop, Replay, Seek) is fully thread-safe and  
handled by a dedicated worker thread, avoiding UI blocking and audio glitches.  
  
*The sample also shows how to:*
  
⦁	*Apply XAudio2 effects (reverb, mastering limiter).*
⦁	*Perform sample-accurate seeking during playback.*
⦁	*Update a progress bar and timing UI based on streamed audio.*
⦁	*Implement thread-safe callbacks and events instead of message-based signaling.*
⦁	*Track real-time audio levels using the MfPeakMeter component.*
  
Unlike earlier samples, this version does not load the entire audio file into memory.  
It uses Media Foundation streaming decode + multiple XAudio2 buffers,  
making it suitable for large audio files (e.g. FLAC > 100 MB).  
  
![](MfPack/Pic/XAudio2_Sample4.png)
  
![RL](MfPack/Pic/RL.svg)   

## WASAPI Player Samples
  
**Player Sample 1**
  
This sample demonstrates how to use the IAudioClient to render different  
audio formats like WAV, FLAC, MP3 etc.  
using the IMFSourceReader to decode the format suitable for playing in  
's IAudioClient and renderer.  
  
The sample plays formats like WAV (pcm and floatingpoint), MP3 and FLAC.  
It shows you the basics of using the IAudioClient, iAudioRenderer,  
IAudioClock and IAudioStreamVolume interfaces.  
The sample uses the MfPeakMeter component. This requires that you install the MfComponents.  
In your projectsettings you have to add ..MfPack\Samples\MfComponents in the project options searchpath.  
  
![](MfPack/Pic/WasApiPlayer1.png)
  
---
  
**Player Sample 2**
  
This sample is based on Sample 1, but includes full threaded code,  
using threadsafe events and also uses a custom MFT for bass and treble control.  
  
![](MfPack/Pic/WasApiPlayer2.png)
  
---
  
**Player Sample 3**
  
This sample is based on Sample 2, instead of a bass/treble MFT, this one is equiped with  
a 3 band High, Mid(Peaking or Notch) and Low EQ MFT and a spectrum analizer.  
It also stores and read back settings for the MFT.  
  
![](MfPack/Pic/WasApiPlayer3.png)
  
---
  
**Player Sample 4**
  
This sample demonstrates a **real-time audio playback engine on Windows** using:
  
- **** (event-driven, shared mode)
- **Media Foundation SourceReader**
- A custom **3-band EQ** implemented as an **IMFTransform (MFT)**
- A **Compressor / Limiter DSP**
- Thread-safe **GUI and engine** command routing
- Persistent EQ settings stored via **INI file**
  
**Features**
  
- Glitch-free real-time playback.
- Low / Mid / High EQ with live control.
- Mid band supports **Peaking** or **Notch** mode.
- Adjustable **Q (bandwidth)** and shelf slopes.
- Settings dialog with persistent storage.
- Compressor / Limiter DSP with live control from the settings menu.
  
**Note:**  
This is not a sample for absolute beginners. Please read the documents included with this sample.  
  
![](MfPack/Pic/WasApiPlayer4.png)
  
---
  
**Player Sample 5**
  
This is a non-visual components application sample.  
The sample shows you how to build a real-time audio playback engine for  
Windows using Delphi style components.  
  
**Features**  
This sample also demonstrates how to create and implement a:
  
- Compressor/Limiter component using a MFT.
- Parametric Equalizer component using a MFT.
- Flanger/Echo component using a MFT.
- WASAPI effects rack that connects al MFT components to the WASAPI renderer.
- PlayerEngine component, using a WASAPI renderer.
  
**Note:**  
This is not a sample for absolute beginners.  
Please read the documents included with this sample.  
  
![](MfPack/Pic/WasApiPlayer5.png)
  
![RL](MfPack/Pic/RL.svg)   

## Capture Video From GPU Samples
  
**MfCaptureVideoFromGPU Sample 1**  
  
This sample demonstrates how to capture from screen using your videocard GPU.  
  
![](MfPack/Pic/CaptureVideoFromGPUSample.png)
  
---
  
**MfCaptureVideoFromGPU Sample 2**
  
This sample demonstrates how to capture a selected monitor (screen)  
connected with the graphics card GPU using DXGI Desktop Duplication,  
optionally captures system audio via WASAPI loopback, shows a live preview,  
and writes the result to a file (typically MP4 with H.264 video and AAC or FLAC audio).  
  
Audio-only recording can be done separately to WAV or FLAC using the dedicated recorder unit.  
  
**Note:**  
You need good knowledge of Media Foundation, DirectX and GPU processing.  
  
![](MfPack/Pic/MfCaptureVideoFromScreen2s.png)
  
![RL](MfPack/Pic/RL.svg)   
  
**MfMftExplorer sample**

This sample demonstrates how to discover Media Foundation Transforms (MFTs) installed on a Windows system and their properties. 

![](MfPack/Pic/MfMftExplorer.png)
  
---
  
***Educational samples***
  
**MfCustomMFT samples**  
Small, beginner-oriented examples that introduce custom Media Foundation Transforms one step at a time.  
The project has 15 samples where each sample is lifted from the previous one.  
At sample 7 a programmer should be able to build a simple registered MFT and how to use it in Media Foundation.  
  
[Read about it in details](MfPack/Samples/MfCustomMFT/Readme.md)
  
  
![Sample 1](MfPack/Pic/MfCustomMft_S1.png)

![RL](MfPack/Pic/RL.svg)   
  
## Complex Samples
  
## RDJ Samples  
  
**All WASAPI, MfCast,-CLI, FxServe and MFT sample code comes together in these sample projects.**  
**A binary installer with the compiled projects can be downloaded [HERE](https://github.com/FactoryXCode/FactoryX-RDJ/releases/tag/DJSuite)**  
  
**RDJ Mixer sample**  
This application demonstrates how to build an audio mixer,  
effects and how to implement IceCast/Caddy for internet broadcasting.  
The Mixer is fully adjustable for audio endpoint assignments, mixer decks and loopback decks. 
  
**Notes:**  
 You have to know the principles of WASAPI, MFT's (see MFT samples) and audio manipulation.  
 Before compiling this sample make sure, you have all needed components compiled and installed (see instructions).
 
 This sample has been moved to the [RDJ repository](https://github.com/FactoryXCode/FactoryX-RDJ)
  
![](MfPack/Pic/RDJ_Interface_s.png)
  
  
**RDJ Pro Mixer sample**  
RDJ Pro is the extended version of RDJ.
  
Where RDJ mainly demonstrates DJ-style audio playback and mixing with MfPack, 
RDJ Pro adds a complete live broadcast layer around the mixer.  
The application include all RDJ functions: channel decks, 
loopback decks, microphone input, effects, PFL/cue monitoring, playlist editing, tag editing and local recording.  
  
The Pro version expands this into an audio/video streaming application.  
It can combine the live program audio with camera video or a static video source, 
encode the result with Microsoft Media Foundation and publish it as a browser-playable stream.  
The main technical difference is the broadcast pipeline.  
  
MfRDJ Pro uses Media Foundation Sink Writer and the MPEG-4 media sink to create fragmented MP4.  
The application observes the generated MP4 byte stream, extracts and patches fMP4 fragments, 
writes a rolling live.json manifest and serves the result through FxServe or an alternative proxy server like Caddy.  
Modern browsers can then play the stream using Media Source Extensions.  
The application also writes now-playing metadata, artwork links, on-air state and listener counts to JSON files for the web interface.  
It includes safeguards for long-running broadcasts, such as bounded queues,
fragment cleanup, FxServe mirroring, sleep prevention options and clean shutdown handling.  
It supports casting to Cromecast and supported devices on your local network using the MfPack Cast V2 and HEOS CLI 1.1.2 protocols.  
  
**Note:**  
You have to know the principles of WASAPI, MFT's (see MFT samples), MfPack Cast V2.2, HEOS-CLI API, FxServe and audio manipulation.  
Before compiling this sample make sure, you have all needed components compiled and installed (see instructions). 
  
  
**Live Sample**  
For a live sample, you can connect with [FactoryXradio](https://factoryxradio.asuscomm.com)  
The camera is off and an artwork picture is shown, the audio is served by Dj Playlist ;-)  


This sample has been moved to the [RDJ repository](https://github.com/FactoryXCode/FactoryX-RDJ)  

![](MfPack/Pic/RDJPro_Interface_s.png)
  
![RL](MfPack/Pic/RL.svg)   

  
# Media Servers

**FxServe**
  
FxServe is a light weight reverse proxy HTTP/HTTPS server for RDJ,  
RDJ Pro or other apps that stream audio/video on LAN/WAN.  
It serves web and local network players and generated media files and forwards the 
small set of live endpoints, in the same way 3th party servers as Caddy do.  
  
FxServe can run interactively as a console application or as a native Windows 
service. Its LAN listener remains on port 8080. An optional HTTP.sys front end 
adds HTTPS on port 443 and redirects port 80 to HTTPS for WAN use.  
WAN mode is disabled by default.  
When WAN HTTPS is enabled, FxServe obtains, installs, renews, validates and binds its certificate itself.  
MfPack includes a Zip file that contains the necessary files that needs to be 
copied to your server of local machine that should run the service, 
typically a remote server in your network. No installation app is needed.  
FxServe has an FxServeAdmin app, to install, configure and control FxServe as a Windows service.  

    
***Caddy***
  
Caddy is a 3th party proxy server with much more features than FxServe.  
Use this app as a service, just like FxServe for LAN/WAN streaming.  
The Caddy version in MfPack is packed in a zip file together with the needed files to run on a server or local PC.  
The Caddy version also has a CaddyAdmin app, to install, configure and control Caddy as a Windows service.  

**DDNS \& routers**  
  
A brief explanation and a list of routers that supports DDNS is available [here](MfPack/FxServe/DDNS-Routers.md)  
  
  
---  

***MfCast V2.2***
  
MfCast is an independent Chromecast subsystem for Delphi.
It handles device discovery, receiver control, local media serving, 
media preparation, subtitles, track selection  
and optional remuxing/transcoding behind a small public API.  
  
MfCast can be used by:
  
- MfPack media-player samples
- Audio players
- Radio applications
- Slideshow or image applications
- Dedicated Chromecast control applications
- Third-party Delphi applications that use MfPack
- Applications that do not otherwise use MfPack player classes

Samples using MfCast are:
- MfSimpleCastPlayer
- MfCastPlayer
- MfCastPlayerII
- MfPlayer X2
- RDJ Pro.
  
![RL](MfPack/Pic/RL.svg)   
  
# HEOS CLI and AVR

MfPack HEOS CLI provides Delphi APIs for controlling HEOS-enabled audio devices from Denon and Marantz.
It supports player control, volume and mute, music browsing, queues, playlists, grouping and receiver events.
The APIs use native Windows sockets; no Indy or third-party JSON libraries are needed.

**AVR control**

The AVR API adds receiver power, Main Zone and Zone 2 activation, input selection, volume, mute, balance and tone controls.
It also provides surround mode and Dynamic EQ commands.
HEOS playback and AVR settings use separate protocols, with availability depending on the receiver, firmware and music service.

**Remote samples**

The API's have the following samples:
- A simple HEOS remote demonstrates the CLI with standard Delphi VCL components.

![](https://github.com/FactoryXCode/FactoryX-Denon-HEOS/blob/main/Pic/SimpleHEOSRemote_s.png)  
  
- The complete HEOS Remote application adds playlist editing, file streaming, playlist streaming and Windows audio (loopback) streaming.
Its controls and form layouts are included for editing in the Delphi IDE.

![](https://github.com/FactoryXCode/FactoryX-Denon-HEOS/blob/main/Pic/HEOSRemoteEx_s.png)
  
You can find the complete HEOS/AVR Delphi API and samples [HERE](https://github.com/FactoryXCode/FactoryX-Denon-HEOS)  
  
![RL](MfPack/Pic/RL.svg) 
  
# Tools
  
**HResult Lookup Tool Application**
  
This tool can be used to determine HResult or Error codes returned by the Windows OS, 
featuring a detailed build in "HResult Lookup tool", the "Windows System Error Code Lookup Tool" and 
the "System.SysUtils.SysErrorMessage" function, that provides the localized translation (language of your OS) of the HResult.  
  
![](MfPack/Pic/HResultLookUpToolApp.png)
  
  
**(c) FactoryX. All rights reserved.**
