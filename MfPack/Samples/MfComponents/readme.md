# MfComponents
  
Version: 4.1.0  
  
  
NOTES:  
  
* This release is updated for compiler version 17 up to 35.
* SDK version: 10.0.28000.2705 (Win 11)
* Requires Windows 10 or later.
* Minimum supported MfPack version: 3.1.9
  
```
  
# MfPack Visual Components and classes
  
This package contains the following -installable- components:  
  
* TQTimer - Queue Timer component. For precise timing.
* MfPeakMeter - Simple PeakMeter control.
* MfPeakMeterEx - Enhanged PeakMeter control.
* MfPeakMeterMmcs - Derived from MfPeakMeterEx with MMCS support and direct feed from external source.
* MfAudioEndPoint - Audio EndPoint component that responds to volume changes.
  Uses: IAudioEndpointVolumeEx, IAudioEndpointVolumeCallback and IMMDeviceEnumerator.
* TThreadedQTimer - A threaded queue timer (experimental)
* MfAudioVisualizer - A visual component that uses WASAPI loopback, Peak/RMS, optional spectrum bars or VU.
* MfAudioVisualizerEx - Extended MfAudioVisualizer.
  
# WASAPI player / dsp / mft components:
  
* MfWasApiPlayerEngineComponent - WasApi renderer component supporting the MfWasApiEffectsRack and effects.
* MfParametricEqComponent - Parametric equalizer component.
* MfFlangerEchoComponent - Flanger / Echo component.
* MfCompressorLimiterComponent - Compressor / Limiter component.
* MfPitchTempoComponent - Pitching / tempo component.
* MfChorusComponent - Chorus component.
* MfWasApiEffectsRack - Effects rack component that controls FX DSP's and MFT's.
  
Note: On how to use these components, please read the WasApiPlayer sample 5 documentation.
  
# Other files/ helpers for the components.
* PcmLib.pas - A very convenient unit that is capable of recoding diverse WAV formats.
* WASAPIEngine.pas - Universal WASAPIEngine 
```
   
Project: Media Foundation - MFPack - Samples  
Project location: https://github.com/FactoryXCode/MfPack  
https://sourceforge.net/projects/MFPack  
  
```
  
First release date: 05-02-2016  
Final release date: 05-05-2026  
  
Copyright © FactoryX. All rights reserved.


## Lightweight file browser (RDJPro implementation)

`TMfLWFileBrowser` in `MfLWFileBrowser.pas` is a nonvisual Delphi/VCL dialog component extracted from the current RDJPro `LWFileBrowserExDlg` source. The dialog layout, network browsing, audio/image filters, image preview and duration display are preserved. Its dialog and scanner sources all live in this directory; applications do not need RDJ units or its Controls directory. Go, OK and Cancel use standard TButton controls.

Rebuild/install the Win32 `MfComponents` package to add it to the **MfPack Dialog Samples** palette. The dialog uses standard VCL buttons and needs no custom button registration. After updating the package, close the shared dialog designer, rebuild/install `MfComponents`, and reopen the form. Win64 runtime package builds require a matching Win64 `MfPackX410` dependency. The package now explicitly requires `vclx` and `vclimg` for its standard file controls and image decoders. Existing installed IDE packages are not replaced by the validation builds.

A component placed on a form can be used as follows:

```pascal
uses MfLWFileBrowser;

Browser.FileFilter := fbxAudio; // Also fbxVideo, fbxPlayList, fbxMedia, fbxGraphics.
Browser.InitialDirectory := 'D:\Music';
if Browser.Execute then
  Edit1.Text := Browser.FileURI;
```

Properties: `FileFilter`, `InitialDirectory`, optional `Title`, and `AutoDiscoverNetwork` (default True). Results: `FileName` is the basename, `FileURI` is the full local/UNC filesystem path retained from RDJPro's API, and `AudioDuration` is the formatted audio duration. `OnSelection` fires only for an accepted selection. Cancel clears previous results. The component remembers the last browsed directory; assigning a different InitialDirectory resets that remembered location.

The component creates its dialog only during Execute and balances its COM/Media Foundation initialization. Set `AutoDiscoverNetwork := False` to disable automatic background station discovery. RDJPro uses a TMfLWFileBrowser component on each consuming form. Its callers set/read component properties and call Execute; the former global dialog and compatibility adapter have been removed.

Example: `Examples/LWFileBrowser/BrowserDemo.dpr`. Add `Samples/MfComponents` and MfPack `src` to a new application's search path. The example uses only the component and standard VCL units.

Regression tests: `Tests/LWFileBrowser/BrowserComponentTests.dpr` and `Test-Component.py`. The runner accepts `--components`, `--output`, and optional `--source-root` paths. Tests disable discovery and cover Unicode selection, preview/filter behavior, real audio duration extraction, cancellation, exception cleanup, re-entry protection and component-property streaming. Both Win32/Win64 component/package builds, example startup and RDJPro component integration startup were verified on 10 December 2026.
FileFilter exposes all five predefined filter groups. fbxMedia combines audio, video and M3U8 playlists. Audio duration extraction also works for audio files selected in fbxMedia mode. Existing audio/graphics enum values are preserved.
