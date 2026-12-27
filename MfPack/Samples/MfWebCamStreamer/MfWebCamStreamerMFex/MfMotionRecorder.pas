// FactoryX
//
// Copyright: © FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfMotionRecorder.pas
// Kind: Pascal Unit
// Release date: 25-12-2026
// Language: ENU
//
// Revision Version: 4.1.0
// Description: Independent MP4 motion clips from the existing decoded stream.
//
// Organisation: FactoryX
// Initiator(s): Tony (maXcomX), Carmen (carmenh)
// Contributor(s): Tony Kalf (maXcomX), Carmen (carmenh)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 15/11/2026 All                 Eels release  SDK 10.0.28000.2705 (Windows 11)
//------------------------------------------------------------------------------
//
// Remarks: The capture lock serializes all access. No camera is opened here.
//          Each clip has a fresh H.264/AAC writer and its own zero-based time.
//
// Related objects: -
// Related projects: MfPackX410
// Known Issues: -
//
// Compiler version: 23 up to 35
// SDK version: 10.0.28000.2705
//
// Todo: -
//
//==============================================================================
// Source: https://learn.microsoft.com/en-us/windows/win32/api/mfidl/nn-mfidl-imfextendedcameracontrol
//
// Copyright (c) Microsoft. All rights reserved.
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
unit MfMotionRecorder;

interface

uses

  {WinApi}
  WinApi.Windows,
  {System}
  System.SysUtils,
  {MediaFoundationApi}
  WinApi.MediaFoundationApi.MfApi,
  WinApi.MediaFoundationApi.MfObjects,
  WinApi.MediaFoundationApi.MfReadWrite;

type

  TMfMotionRecorder = class
  private

    FWriter: IMFSinkWriter;
    FVideoInput: IMFMediaType;
    FAudioInput: IMFMediaType;
    FVideoIndex: DWORD;
    FAudioIndex: DWORD;
    FBaseTime: Int64;
    FFileName: string;
    FLastError: HRESULT;
    FVideoSamples: UInt64;
    FAudioSamples: UInt64;
    FOwnsFile: Boolean;

    function CreateVideoType(out AType: IMFMediaType): HRESULT;
    function CreateAudioType(out AType: IMFMediaType): HRESULT;

    function CopySample(ASource: IMFSample;
                         const ATime: Int64;
                         out ADestination: IMFSample): HRESULT;

    function GetActive(): Boolean;

  public

    constructor Create();
    destructor Destroy(); override;

    procedure Configure(AVideoType: IMFMediaType;
                        AAudioType: IMFMediaType);

    function Start(const AFileName: string): HRESULT;
    function Stop(): HRESULT;

    function WriteSample(const AVideo: Boolean;
                         ASample: IMFSample): HRESULT;

    property Active: Boolean read GetActive;
    property FileName: string read FFileName;
    property LastError: HRESULT read FLastError;
    property VideoSamples: UInt64 read FVideoSamples;
    property AudioSamples: UInt64 read FAudioSamples;
  end;

implementation

uses

  WinApi.MediaFoundationApi.MfError;


constructor TMfMotionRecorder.Create();
begin

  inherited Create();
  FBaseTime := -1;
end;


destructor TMfMotionRecorder.Destroy();
begin

  Stop();
  inherited Destroy();
end;


procedure TMfMotionRecorder.Configure(AVideoType: IMFMediaType;
                                      AAudioType: IMFMediaType);
begin

  Stop();
  FVideoInput := AVideoType;
  FAudioInput := AAudioType;
  FLastError := S_OK;
  FFileName := '';
  FBaseTime := -1;
end;


function TMfMotionRecorder.CreateVideoType(out AType: IMFMediaType): HRESULT;
var
  Attributes: array[0..2] of TGUID;
  I: Integer;
  Value: UINT64;

begin

  Attributes[0] := MF_MT_FRAME_SIZE;
  Attributes[1] := MF_MT_FRAME_RATE;
  Attributes[2] := MF_MT_PIXEL_ASPECT_RATIO;
  Result := MFCreateMediaType(AType);

  if SUCCEEDED(Result) then
    Result := AType.SetGUID(MF_MT_MAJOR_TYPE,
                            MFMediaType_Video);

  if SUCCEEDED(Result) then
    Result := AType.SetGUID(MF_MT_SUBTYPE,
                            MFVideoFormat_H264);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AVG_BITRATE,
                              4000000);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_INTERLACE_MODE,
                              MFVideoInterlace_Progressive);

  for I := Low(Attributes) to High(Attributes) do
    if SUCCEEDED(Result) then
      begin
        Result := FVideoInput.GetUINT64(Attributes[I],
                                        Value);

        if FAILED(Result) and (I = 2) then
          begin
            Value := (UINT64(1) shl 32) or 1;
            Result := S_OK;
          end;

        if SUCCEEDED(Result) then
          Result := AType.SetUINT64(Attributes[I], Value);
      end;
end;


function TMfMotionRecorder.CreateAudioType(out AType: IMFMediaType): HRESULT;
var
  Channels: UINT32;
  Rate: UINT32;

begin

  Result := FAudioInput.GetUINT32(MF_MT_AUDIO_NUM_CHANNELS,
                                  Channels);
  if SUCCEEDED(Result) then
    Result := FAudioInput.GetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND,
                                    Rate);

  if SUCCEEDED(Result) then
    Result := MFCreateMediaType(AType);

  if SUCCEEDED(Result) then
    Result := AType.SetGUID(MF_MT_MAJOR_TYPE,
                            MFMediaType_Audio);

  if SUCCEEDED(Result) then
    Result := AType.SetGUID(MF_MT_SUBTYPE,
                            MFAudioFormat_AAC);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AUDIO_NUM_CHANNELS,
                              Channels);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AUDIO_SAMPLES_PER_SECOND,
                              Rate);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AUDIO_AVG_BYTES_PER_SECOND,
                              24000);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AUDIO_BITS_PER_SAMPLE,
                              16);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AAC_PAYLOAD_TYPE,
                              0);

  if SUCCEEDED(Result) then
    Result := AType.SetUINT32(MF_MT_AAC_AUDIO_PROFILE_LEVEL_INDICATION,
                              $29);
end;


function TMfMotionRecorder.Start(const AFileName: string): HRESULT;
var
  VideoType: IMFMediaType;
  AudioType: IMFMediaType;
  Settings: IMFAttributes;
  Reservation: THandle;

begin

  if Assigned(FWriter) or not Assigned(FVideoInput) then
    Exit(MF_E_INVALIDREQUEST);

  FLastError := S_OK;
  FBaseTime := -1;
  FVideoSamples := 0;
  FAudioSamples := 0;
  FFileName := AFileName;
  FOwnsFile := False;

  // Reserve a new path; a motion clip must never overwrite an existing file.
  Reservation := CreateFileW(PWideChar(AFileName), GENERIC_WRITE, 0, nil,
                             CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  if Reservation = INVALID_HANDLE_VALUE then
    begin
      Result := HRESULT($80070000 or (GetLastError() and $FFFF));
      FLastError := Result;
      Exit;
    end;

  CloseHandle(Reservation);
  FOwnsFile := True;
  Result := CreateVideoType(VideoType);

  if SUCCEEDED(Result) and Assigned(FAudioInput) then
    Result := CreateAudioType(AudioType);

  if SUCCEEDED(Result) then
    Result := MFCreateAttributes(Settings,
                                 1);

  if SUCCEEDED(Result) then
    Result := Settings.SetUINT32(MF_SINK_WRITER_DISABLE_THROTTLING,
                                 1);

  if SUCCEEDED(Result) then
    Result := MFCreateSinkWriterFromURL(PWideChar(AFileName),
                                        nil,
                                        Settings,
                                        FWriter);

  if SUCCEEDED(Result) then
    Result := FWriter.AddStream(VideoType,
                                FVideoIndex);

  if SUCCEEDED(Result) then
    Result := FWriter.SetInputMediaType(FVideoIndex,
                                        FVideoInput,
                                        nil);

  if SUCCEEDED(Result) and Assigned(FAudioInput) then
    Result := FWriter.AddStream(AudioType,
                                FAudioIndex);

  if SUCCEEDED(Result) and Assigned(FAudioInput) then
    Result := FWriter.SetInputMediaType(FAudioIndex,
                                        FAudioInput,
                                        nil);

  if SUCCEEDED(Result) then
    Result := FWriter.BeginWriting();

  if FAILED(Result) then
    begin
      FLastError := Result;
      FWriter := nil;
      DeleteFileW(PWideChar(AFileName));
      FOwnsFile := False;
    end;
end;


function TMfMotionRecorder.CopySample(ASource: IMFSample;
                                      const ATime: Int64;
                                      out ADestination: IMFSample): HRESULT;
var
  Count: DWORD;
  I: DWORD;
  Buffer: IMFMediaBuffer;
  Duration: Int64;

begin

  Count := 0;
  Result := MFCreateSample(ADestination);

  if SUCCEEDED(Result) then
    Result := ASource.CopyAllItems(ADestination);

  if SUCCEEDED(Result) then
    Result := ASource.GetBufferCount(@Count);

  if SUCCEEDED(Result) and (Count > 0) then
    for I := 0 to Count - 1 do
      begin
        Result := ASource.GetBufferByIndex(I, @Buffer);
        if SUCCEEDED(Result) then
          Result := ADestination.AddBuffer(Buffer);
        if FAILED(Result) then
          Break;
      end;

  if SUCCEEDED(Result) then
    Result := ADestination.SetSampleTime(ATime);

  if SUCCEEDED(Result) and SUCCEEDED(ASource.GetSampleDuration(@Duration)) then
    Result := ADestination.SetSampleDuration(Duration);
end;


function TMfMotionRecorder.WriteSample(const AVideo: Boolean;
                                       ASample: IMFSample): HRESULT;
var
  Time: Int64;
  Copy: IMFSample;
  Index: DWORD;

begin

  Result := S_OK;

  if not GetActive() or not Assigned(ASample) then
    Exit;

  if not AVideo and not Assigned(FAudioInput) then
    Exit;

  Result := ASample.GetSampleTime(@Time);

  if SUCCEEDED(Result) then
    begin
      if (FBaseTime < 0) and AVideo then
        FBaseTime := Time;

      if (FBaseTime < 0) or (Time < FBaseTime) then
        Exit(S_OK);

      Result := CopySample(ASample,
                           Time - FBaseTime,
                           Copy);
    end;

  if AVideo then
    Index := FVideoIndex
  else
    Index := FAudioIndex;

  if SUCCEEDED(Result) then
    Result := FWriter.WriteSample(Index,
                                  Copy);

  if FAILED(Result) then
    FLastError := Result
  else
    if AVideo then
      Inc(FVideoSamples)
  else
    Inc(FAudioSamples);
end;


function TMfMotionRecorder.Stop(): HRESULT;
var
  Writer: IMFSinkWriter;

begin

  Writer := FWriter;
  FWriter := nil;
  Result := S_OK;

  if Assigned(Writer) then
    Result := Writer.Finalize();

  Writer := nil;

  if (FVideoSamples = 0) and (Result = MF_E_SINK_NO_SAMPLES_PROCESSED) then
    Result := S_OK;

  if FAILED(Result) then
    FLastError := Result;

  // A clip stopped before its first video sample is not a useful recording.
  if FOwnsFile and (FFileName <> '') and (FVideoSamples = 0) and SUCCEEDED(Result) then
    DeleteFileW(PWideChar(FFileName));

  FOwnsFile := False;
end;


function TMfMotionRecorder.GetActive(): Boolean;
begin

  Result := Assigned(FWriter) and SUCCEEDED(FLastError);
end;

end.
