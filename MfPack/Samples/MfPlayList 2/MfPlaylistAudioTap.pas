// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistAudioTap.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Clocked Float32 audio tap for simultaneous local and network playback.
//
// Organisation: FactoryX
// Initiator(s): Ciaran
// Contributor(s): Ciaran, Tony (maXcomX), Carmen (carmenh)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 27/11/2026 FactoryX            Added playlist receiver output and preferences.
//------------------------------------------------------------------------------
//
// Remarks: Requires Windows 10 (2H20) or later.
//
// Related objects: -
// Related projects: MfPack/Samples/MfPlayList 2
//
// Compiler version: 23 up to 35
// SDK version: 10.0.28000.2705
//
// Todo: -
//
//==============================================================================
// Source: MfPack Cast and FactoryX HEOS CLI.
//==============================================================================
//
// LICENSE
//
// The contents of this file are subject to the Mozilla Public License
// Version 2.0 (the "License"); you may not use this file except in
// compliance with the License. You may obtain a copy of the License at
// https://www.mozilla.org/en-US/MPL/2.0/
//
// Software distributed under the License is distributed on an "AS IS"
// basis, WITHOUT WARRANTY OF ANY KIND, either express or implied. See the
// License for the specific language governing rights and limitations
// under the License.
//
// Non commercial users may distribute this sourcecode provided that this
// header is included in full at the top of the file.
// Commercial users are not allowed to distribute this sourcecode as part of
// their product.
//
//==============================================================================
unit MfPlaylistAudioTap;

{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  Windows,
{$ELSE}
  Winapi.Windows,
{$ENDIF}
  WinApi.MediaFoundationApi.MfObjects,
  WinApi.MediaFoundationApi.MfIdl;

type
  TMfPlaylistAudioSamples = procedure(AData: PSingle;
                                      AFrames: Integer;
                                      ASampleRate: Integer) of object;

function CreatePlaylistAudioTap(const AOnSamples: TMfPlaylistAudioSamples;
                                out AActivate: IMFActivate): HRESULT;

implementation

uses
  WinApi.MediaFoundationApi.MfApi;

type

  // The native callback inherits IMFClockStateSink. Keep the complete native
  // vtable here; older MfPack declarations expose only its three new methods.
  IPlaylistGrabberCallback = interface(IMFClockStateSink)
    ['{8C7B80BF-EE42-4B59-B1DF-55668E1BDCA8}']
    function OnSetPresentationClock(AClock: IMFPresentationClock): HRESULT; stdcall;
    function OnProcessSample(const AMajorType: TGUID;
                             AFlags: DWORD;
                             ATime: Int64;
                             ADuration: Int64;
                             ABuffer: PByte;
                             ASize: DWORD): HRESULT; stdcall;
    function OnShutdown(): HRESULT; stdcall;
  end;

  TPlaylistGrabber = class(TInterfacedObject,
                           IPlaylistGrabberCallback,
                           IMFClockStateSink)

  private
    FOnSamples: TMfPlaylistAudioSamples;

  public

    constructor Create(const AOnSamples: TMfPlaylistAudioSamples);

    function OnClockStart(ASystemTime: Int64;
                          AOffset: Int64): HRESULT; stdcall;

    function OnClockStop(ASystemTime: Int64): HRESULT; stdcall;
    function OnClockPause(ASystemTime: Int64): HRESULT; stdcall;
    function OnClockRestart(ASystemTime: Int64): HRESULT; stdcall;

    function OnClockSetRate(ASystemTime: Int64;
                            ARate: Single): HRESULT; stdcall;

    function OnSetPresentationClock(AClock: IMFPresentationClock): HRESULT; stdcall;

    function OnProcessSample(const AMajorType: TGUID;
                             AFlags: DWORD;
                             ATime: Int64;
                             ADuration: Int64;
                             ABuffer: PByte;
                             ASize: DWORD): HRESULT; stdcall;

    function OnShutdown(): HRESULT; stdcall;
  end;


function NativeCreateGrabber(AType: IMFMediaType;
                             ACallback: IPlaylistGrabberCallback;
                             out AActivate: IMFActivate): HRESULT; stdcall;
  external 'mf.dll' name 'MFCreateSampleGrabberSinkActivate';


constructor TPlaylistGrabber.Create(const AOnSamples: TMfPlaylistAudioSamples);

begin

  inherited Create();
  FOnSamples := AOnSamples;
end;


function TPlaylistGrabber.OnClockStart(ASystemTime: Int64;
                                       AOffset: Int64): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnClockStop(ASystemTime: Int64): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnClockPause(ASystemTime: Int64): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnClockRestart(ASystemTime: Int64): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnClockSetRate(ASystemTime: Int64;
                                         ARate: Single): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnSetPresentationClock(AClock: IMFPresentationClock): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnShutdown(): HRESULT;

begin

  Result := S_OK;
end;


function TPlaylistGrabber.OnProcessSample(const AMajorType: TGUID;
                                          AFlags: DWORD;
                                          ATime: Int64;
                                          ADuration: Int64;
                                          ABuffer: PByte;
                                          ASize: DWORD): HRESULT;

begin

  Result := S_OK;
  // The stream type is fixed to interleaved stereo Float32 at 48 kHz. The
  // handler only copies into the bounded encoder queue, never into GUI controls.
  if Assigned(FOnSamples) and (ABuffer <> nil) and (ASize >= 8) then
  try
    FOnSamples(PSingle(ABuffer),
               ASize div 8,
               48000);
  except
    // A failed remote output must never interrupt the local renderer.
  end;
end;


function CreatePlaylistAudioTap(const AOnSamples: TMfPlaylistAudioSamples;
                                out AActivate: IMFActivate): HRESULT;
var
  MediaType: IMFMediaType;
  Callback: IPlaylistGrabberCallback;

begin

  AActivate := nil;
  Result := MFCreateMediaType(MediaType);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetGUID(MF_MT_MAJOR_TYPE,
                              MFMediaType_Audio);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetGUID(MF_MT_SUBTYPE,
                              MFAudioFormat_Float);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetUINT32(MF_MT_AUDIO_NUM_CHANNELS,
                                2);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND,
                                48000);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetUINT32(MF_MT_AUDIO_BITS_PER_SAMPLE,
                                32);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetUINT32(MF_MT_AUDIO_BLOCK_ALIGNMENT,
                                8);
  if Failed(Result) then
    Exit;

  Result := MediaType.SetUINT32(MF_MT_AUDIO_AVG_BYTES_PER_SECOND,
                                384000);
  if Failed(Result) then
    Exit;

  Callback := TPlaylistGrabber.Create(AOnSamples);
  Result := NativeCreateGrabber(MediaType,
                                Callback,
                                AActivate);
end;

end.
