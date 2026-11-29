// FactoryX
//
// Copyright (c) FactoryX, Netherlands/Australia/Germany. All rights reserved.
//
// Project: Media Foundation - MFPack - Cast
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfCastTypes.pas
// Kind: Pascal Unit
// Release date: 29-07-2026
// Language: ENU
//
// Revision Version: 4.1.0
// Description: Shared enums, device information, media information,
//              load requests, status records, codec profiles, and all configurable settings.
//
// Company: FactoryX
// Intiator(s): Tony (maXcomX), Carmen (carmenh).
// Contributor(s): Tony Kalf (maXcomX), Carmen (carmenh).
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 15/11/2026 All                 Eels release  SDK 10.0.28000.2705 (Windows 11)
//------------------------------------------------------------------------------
//
// Remarks: Requires Windows 10 or higher.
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
// =============================================================================
// Source: -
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
unit MfCastTypes;

interface

uses

  {WinApi}
  WinApi.Windows,
  WinApi.WinApiTypes,
  {WinApi}
  System.SysUtils,
  {WinApi}
  System.Classes;

const
  MFCAST_API_VERSION = '4.1.0';
  MFCAST_API_VERSION_MAJOR = 4;
  MFCAST_API_VERSION_MINOR = 1;
  MFCAST_API_VERSION_RELEASE = 0;
  MFCAST_API_VERSION_BUILD = 0;

type

  TMfCastLogLevel = (cllTrace,
                     cllDebug,
                     cllInfo,
                     cllWarning,
                     cllError);

  TMfCastState = (csIdle,
                  csDiscovering,
                  csConnecting,
                  csConnected,
                  csLaunchingReceiver,
                  csPreparingMedia,
                  csBuffering,
                  csPlaying,
                  csPaused,
                  csStopping,
                  csStopped,
                  csError);

  TMfCastMediaMode = (cmmAutomatic,
                      cmmDirectFile,
                      cmmDirectWithTextTrack,
                      cmmTranscodeBurnedSubtitles,
                      cmmTranscodeAudioWithArtwork,
                      cmmRemuxFile,
                      cmmTranscodeAudioOnly);

  TMfCastSubtitleMode = (csmAutomatic,
                         csmNone,
                         csmExternalTextTrack,
                         csmBurnIntoVideo);

  TMfCastTrackKind = (ctkUnknown,
                      ctkVideo,
                      ctkAudio,
                      ctkSubtitle);

  TMfCastTrackSource = (ctsUnknown,
                        ctsMediaFoundation,
                        ctsMatroska,
                        ctsSidecar);

  TMfCastOutputMode = (comProgressiveMp4,
                       comFragmentedMp4,
                       comHlsFmp4);

  TMfCastStreamType = (cstBuffered,
                       cstLive,
                       cstNone);

  // V2.1 real-time capture settings. The selected codec is resolved before
  // capture starts and remains fixed until that capture session is stopped.
  TMfCastCaptureSourceKind = (ccskDesktop,
                              ccskWindow);

  TMfCastVideoCodecPreference = (cvcpAutomatic,
                                 cvcpH264,
                                 cvcpHEVC);

  TMfCastVideoCodec = (cvcNone,
                       cvcH264,
                       cvcHEVC);

  TMfCastTxtEntry = record
    Name: string;
    Value: string;
    procedure Reset();
  end;

  TMfCastTxtEntryArray = array of TMfCastTxtEntry;

  TMfCastDevice = record
    Id: string;
    ServiceInstance: string;
    FriendlyName: string;
    ModelName: string;
    HostName: string;
    Address: string;
    Port: Word;
    RawCapabilities: Cardinal;
    TxtEntries: TMfCastTxtEntryArray;
    LastSeenUtc: TDateTime;

    procedure Reset();
  end;

  TMfCastDeviceArray = array of TMfCastDevice;

  TMfCastSubtitleAsset = record
    TrackId: Int64;
    StreamIndex: DWORD;
    HasStreamIndex: Boolean;
    Enabled: Boolean;
    Embedded: Boolean;
    ContentType: string;
    Language: string;
    Name: string;
    SourceName: string;
    AspectRatio: Single;
    Data: TBytes;

    procedure Reset();
  end;

  TMfCastSubtitleChoiceSource = (cscsSidecar,
                                 cscsEmbedded);

  TMfCastSubtitleChoice = record
    Source: TMfCastSubtitleChoiceSource;
    Language: string;
    DisplayName: string;
    SourceName: string;
    TrackId: Int64;
    StreamIndex: DWORD;
    HasStreamIndex: Boolean;

    procedure Reset();
  end;

  TMfCastSubtitleChoiceArray = array of TMfCastSubtitleChoice;

  TMfCastTrackInfo = record
    TrackId: Int64;
    Kind: TMfCastTrackKind;
    Source: TMfCastTrackSource;
    StreamIndex: DWORD;
    // For audio tracks, True means Media Foundation can instantiate the
    // complete decoder path required by the Cast transcoder.
    Supported: Boolean;
    Selected: Boolean;
    TrackType: string;
    ContentId: string;
    ContentType: string;
    Name: string;
    Language: string;
    SubType: string;

    procedure Reset();
  end;

  TMfCastTrackInfoArray = array of TMfCastTrackInfo;
  TMfCastInt64Array = array of Int64;
  TMfCastGuidArray = array of TGUID;
  TMfCastStringArray = array of string;

  TMfCastMediaInfo = record
    SourceName: string;
    Title: string;
    ContentType: string;
    ContainerName: string;
    Duration100ns: Int64;
    IsLive: Boolean;
    IsSeekable: Boolean;
    HasVideo: Boolean;
    HasAudio: Boolean;
    HasTimedText: Boolean;
    VideoSubtype: TGUID;
    AudioSubtype: TGUID;
    VideoWidth: Cardinal;
    VideoHeight: Cardinal;
    FrameRateNumerator: Cardinal;
    FrameRateDenominator: Cardinal;
    VideoBitrate: Cardinal;
    AudioBitrate: Cardinal;
    AudioSampleRate: Cardinal;
    AudioChannels: Cardinal;

    procedure Reset();
  end;

  TMfCastDeviceProfile = record
    Name: string;
    AllowedContentTypes: TMfCastStringArray;
    AllowedVideoSubtypes: TMfCastGuidArray;
    AllowedAudioSubtypes: TMfCastGuidArray;
    MaxVideoWidth: Cardinal;
    MaxVideoHeight: Cardinal;
    MaxFrameRateNumerator: Cardinal;
    MaxFrameRateDenominator: Cardinal;
    MaxVideoBitrate: Cardinal;
    AllowUnknownFormats: Boolean;

    procedure Reset();
  end;

  TMfCastLoadRequest = record
    ContentId: string;
    ContentType: string;
    StreamType: TMfCastStreamType;
    Title: string;
    StartTime100ns: Int64;
    AutoPlay: Boolean;
    Tracks: TMfCastTrackInfoArray;
    ActiveTrackIds: TMfCastInt64Array;

    procedure Reset();
  end;

  // Receiver device volume is independent of media-stream volume and PCM gain.
  // HasLevel/HasMuted distinguish an unknown value from zero/False.
  TMfCastReceiverVolumeStatus = record
    Level: Single;
    Muted: Boolean;
    HasLevel: Boolean;
    HasMuted: Boolean;
    ControlType: string;

    procedure Reset();
  end;

  TMfCastMediaStatus = record
    MediaSessionId: Int64;
    PlayerState: string;
    IdleReason: string;
    CurrentTime100ns: Int64;
    Duration100ns: Int64;
    Volume: Single;
    Muted: Boolean;

    procedure Reset();
  end;

  TMfCastErrorInfo = record
    HResult: HRESULT;
    Stage: string;
    MessageText: string;
    Detail: string;

    procedure Reset();
  end;

  TMfCastCancellationCheck = function(): Boolean of object;

  TMfCastSimpleEvent = procedure of object;
  TMfCastDeviceEvent = procedure(const ADevice: TMfCastDevice) of object;
  TMfCastDeviceRemovedEvent = procedure(const ADeviceId: string) of object;
  TMfCastErrorEvent = procedure(const AError: TMfCastErrorInfo) of object;

  TMfCastStateChangedEvent = procedure(const AOldState: TMfCastState;
                                       const ANewState: TMfCastState) of object;

  TMfCastReceiverVolumeEvent = procedure(const AStatus: TMfCastReceiverVolumeStatus) of object;

  TMfCastMediaStatusEvent = procedure(const AStatus: TMfCastMediaStatus) of object;

  TMfCastReceiverReadyEvent = procedure(const ASessionId: string;
                                        const ATransportId: string) of object;

  TMfCastDiscoveryCallbacks = record
    OnStarted: TMfCastSimpleEvent;
    OnStopped: TMfCastSimpleEvent;
    OnDeviceAdded: TMfCastDeviceEvent;
    OnDeviceUpdated: TMfCastDeviceEvent;
    OnDeviceRemoved: TMfCastDeviceRemovedEvent;
    OnError: TMfCastErrorEvent;

    procedure Reset();
  end;

  TMfCastChannelCallbacks = record
    OnReceiverReady: TMfCastReceiverReadyEvent;
    OnReceiverClosed: TMfCastSimpleEvent;
    OnMediaStatus: TMfCastMediaStatusEvent;
    OnReceiverVolumeChanged: TMfCastReceiverVolumeEvent;
    OnError: TMfCastErrorEvent;

    procedure Reset();
  end;

  TMfCastControllerCallbacks = record
    OnConnectCancelRequested: TMfCastCancellationCheck;
    OnDeviceAdded: TMfCastDeviceEvent;
    OnDeviceUpdated: TMfCastDeviceEvent;
    OnDeviceRemoved: TMfCastDeviceRemovedEvent;
    OnStateChanged: TMfCastStateChangedEvent;
    OnMediaStatus: TMfCastMediaStatusEvent;
    OnReceiverVolumeChanged: TMfCastReceiverVolumeEvent;
    OnError: TMfCastErrorEvent;

    procedure Reset();
  end;

  TMfCastProtocolSettings = record
    DiscoveryServiceName: string;
    ControlPort: Word;
    ReceiverApplicationId: string;
    SenderId: string;
    ReceiverId: string;
    NamespaceConnection: string;
    NamespaceHeartbeat: string;
    NamespaceReceiver: string;
    NamespaceMedia: string;
    NamespaceDeviceAuth: string;
    ConnectTimeoutMs: Cardinal;
    ReadTimeoutMs: Cardinal;
    WriteTimeoutMs: Cardinal;
    ReceiverLaunchTimeoutMs: Cardinal;
    HeartbeatIntervalMs: Cardinal;
    HeartbeatTimeoutMs: Cardinal;
    MediaStatusIntervalMs: Cardinal;
    VerifyTlsPeer: Boolean;
    TlsServerName: string;

    procedure Reset();
  end;

  TMfCastDiscoverySettings = record
    LocalInterfaceAddress: string;
    QueryTimeoutMs: Cardinal;
    ResponseWindowMs: Cardinal;
    RefreshIntervalMs: Cardinal;
    DeviceExpiryMs: Cardinal;
    IncludeIPv4: Boolean;
    IncludeIPv6: Boolean;

    procedure Reset();
  end;

  TMfCastHttpSettings = record
    BindAddress: string;
    AdvertisedAddress: string;
    ListenPort: Word;
    UseTls: Boolean;
    BasePath: string;
    ResourceTokenBytes: Cardinal;
    EnableCors: Boolean;
    AllowRangeRequests: Boolean;
    MaxConnections: Cardinal;
    HeaderTimeoutMs: Cardinal;
    ReadTimeoutMs: Cardinal;
    WriteTimeoutMs: Cardinal;
    IdleTimeoutMs: Cardinal;

    procedure Reset();
  end;

  TMfCastEncodingSettings = record
    OutputMode: TMfCastOutputMode;
    VideoSubtype: TGUID;
    AudioSubtype: TGUID;
    VideoBitrate: Cardinal;
    AudioBitrate: Cardinal;
    AudioSampleRate: Cardinal;
    AudioChannels: Cardinal;
    MaxWidth: Cardinal;
    MaxHeight: Cardinal;
    FrameRateNumerator: Cardinal;
    FrameRateDenominator: Cardinal;
    KeyFrameIntervalSeconds: Cardinal;
    SegmentDurationMs: Cardinal;
    FragmentDurationMs: Cardinal;
    UseHardwareTransforms: Boolean;
    LowLatency: Boolean;
    EnableLocalPreview: Boolean;

    procedure Reset();
  end;

  TMfCastSettings = record
    Protocol: TMfCastProtocolSettings;
    Discovery: TMfCastDiscoverySettings;
    Http: TMfCastHttpSettings;
    Encoding: TMfCastEncodingSettings;
    PreferredMediaMode: TMfCastMediaMode;
    PreferredSubtitleMode: TMfCastSubtitleMode;
    class function CreateDefault(): TMfCastSettings; static;
  end;

  TMfCastTranscodeRequest = record
    SourceName: string;
    Title: string;
    StartTime100ns: Int64;
    StopTime100ns: Int64;
    SubtitleMode: TMfCastSubtitleMode;
    SubtitleSourceName: string;
    SubtitleLanguage: string;
    SubtitleTrackId: Int64;
    SubtitleStreamIndex: DWORD;
    HasSubtitleStreamIndex: Boolean;
    SubtitleAspectRatio: Single;
    SubtitleData: TBytes;
    AudioTrackId: Int64;
    AudioStreamIndex: DWORD;
    HasAudioStreamIndex: Boolean;
    AudioOnly: Boolean;
    ArtworkSourceName: string;
    ArtworkFrameRate: Cardinal;
    Encoding: TMfCastEncodingSettings;

    procedure Reset();
  end;

  TMfCastCaptureSettings = record
    SourceKind: TMfCastCaptureSourceKind;
    SourceWindow: HWND;
    OutputIndex: Cardinal;
    AudioOnly: Boolean;
    IncludeCursor: Boolean;
    CaptureSystemAudio: Boolean;
    ArtworkSourceName: string;
    CodecPreference: TMfCastVideoCodecPreference;
    Width: Cardinal;
    Height: Cardinal;
    FrameRateNumerator: Cardinal;
    FrameRateDenominator: Cardinal;
    VideoBitrate: Cardinal;
    AudioBitrate: Cardinal;

    procedure Reset();
  end;

  TMfCastCaptureCapabilities = record
    AudioOnly: Boolean;
    HardwareH264EncoderAvailable: Boolean;
    HardwareHEVCEncoderAvailable: Boolean;
    ReceiverSupportsH264: Boolean;
    ReceiverSupportsHEVC: Boolean;
    SelectedCodec: TMfCastVideoCodec;
    SelectedVideoSubtype: TGUID;
    SelectionReason: string;

    procedure Reset();
  end;

  TMfCastRemuxRequest = record
    SourceName: string;
    Title: string;
    StartTime100ns: Int64;
    VideoStreamIndex: DWORD;
    HasVideoStreamIndex: Boolean;
    AudioStreamIndex: DWORD;
    HasAudioStreamIndex: Boolean;

    procedure Reset();
  end;

function MfCastStateToString(const AState: TMfCastState): string;
function MfCastLogLevelToString(const ALevel: TMfCastLogLevel): string;
function MfCastFormatLogLine(const AText: string;
                             const ATimestamp: TDateTime): string;
function MfCastMediaModeToString(const AMode: TMfCastMediaMode): string;
function MfCastSubtitleModeToString(const AMode: TMfCastSubtitleMode): string;
function MfCastStreamTypeToString(const AStreamType: TMfCastStreamType): string;
function MfCastDeviceIsAudioOnly(const ADevice: TMfCastDevice): Boolean;

function MfCastMakeTrackId(const AKind: TMfCastTrackKind;
                           const ASource: TMfCastTrackSource;
                           const AStreamIndex: DWORD): Int64;

function MfCastDecodeTrackId(const ATrackId: Int64;
                             out AKind: TMfCastTrackKind;
                             out ASource: TMfCastTrackSource;
                             out AStreamIndex: DWORD): Boolean;

function MfCastStablePathIndex(const AFileName: string): DWORD;


implementation

const
  // Standard subtype GUIDs kept local so the public settings types do not
  // require the Media Foundation declaration units.
  MFCAST_DEFAULT_VIDEO_SUBTYPE_H264: TGUID = '{34363248-0000-0010-8000-00AA00389B71}';
  MFCAST_DEFAULT_AUDIO_SUBTYPE_AAC: TGUID = '{00001610-0000-0010-8000-00AA00389B71}';


procedure TMfCastTxtEntry.Reset();

begin

  Name := '';
  Value := '';
end;


procedure TMfCastDevice.Reset();

begin

  Id := '';
  ServiceInstance := '';
  FriendlyName := '';
  ModelName := '';
  HostName := '';
  Address := '';
  Port := 0;
  RawCapabilities := 0;
  SetLength(TxtEntries,
            0);
  LastSeenUtc := 0;
end;


procedure TMfCastSubtitleAsset.Reset();

begin

  TrackId := 0;
  StreamIndex := 0;
  HasStreamIndex := False;
  Enabled := False;
  Embedded := False;
  ContentType := '';
  Language := '';
  Name := '';
  SourceName := '';
  AspectRatio := 0.0;
  SetLength(Data,
            0);
end;


procedure TMfCastTrackInfo.Reset();

begin

  TrackId := 0;
  Kind := ctkUnknown;
  Source := ctsUnknown;
  StreamIndex := 0;
  Supported := False;
  Selected := False;
  TrackType := '';
  ContentId := '';
  ContentType := '';
  Name := '';
  Language := '';
  SubType := '';
end;


procedure TMfCastMediaInfo.Reset();

begin

  SourceName := '';
  Title := '';
  ContentType := '';
  ContainerName := '';
  Duration100ns := 0;
  IsLive := False;
  IsSeekable := False;
  HasVideo := False;
  HasAudio := False;
  HasTimedText := False;
  VideoSubtype := GUID_NULL;
  AudioSubtype := GUID_NULL;
  VideoWidth := 0;
  VideoHeight := 0;
  FrameRateNumerator := 0;
  FrameRateDenominator := 0;
  VideoBitrate := 0;
  AudioBitrate := 0;
  AudioSampleRate := 0;
  AudioChannels := 0;
end;


procedure TMfCastDeviceProfile.Reset();

begin

  Name := '';
  SetLength(AllowedContentTypes,
            0);
  SetLength(AllowedVideoSubtypes,
            0);
  SetLength(AllowedAudioSubtypes,
            0);
  MaxVideoWidth := 0;
  MaxVideoHeight := 0;
  MaxFrameRateNumerator := 0;
  MaxFrameRateDenominator := 0;
  MaxVideoBitrate := 0;
  AllowUnknownFormats := False;
end;


procedure TMfCastLoadRequest.Reset();

begin

  ContentId := '';
  ContentType := '';
  StreamType := cstBuffered;
  Title := '';
  StartTime100ns := 0;
  AutoPlay := True;
  SetLength(Tracks,
            0);
  SetLength(ActiveTrackIds,
            0);
end;


procedure TMfCastReceiverVolumeStatus.Reset();

begin

  Level := 0.0;
  Muted := False;
  HasLevel := False;
  HasMuted := False;
  ControlType := '';
end;


procedure TMfCastMediaStatus.Reset();

begin

  MediaSessionId := 0;
  PlayerState := '';
  IdleReason := '';
  CurrentTime100ns := 0;
  Duration100ns := 0;
  Volume := 0;
  Muted := False;
end;


procedure TMfCastErrorInfo.Reset();

begin

  HResult := S_OK;
  Stage := '';
  MessageText := '';
  Detail := '';
end;


procedure TMfCastDiscoveryCallbacks.Reset();

begin

  OnStarted := nil;
  OnStopped := nil;
  OnDeviceAdded := nil;
  OnDeviceUpdated := nil;
  OnDeviceRemoved := nil;
  OnError := nil;
end;


procedure TMfCastChannelCallbacks.Reset();

begin

  OnReceiverReady := nil;
  OnReceiverClosed := nil;
  OnMediaStatus := nil;
  OnReceiverVolumeChanged := nil;
  OnError := nil;
end;


procedure TMfCastControllerCallbacks.Reset();

begin

  OnConnectCancelRequested := nil;
  OnDeviceAdded := nil;
  OnDeviceUpdated := nil;
  OnDeviceRemoved := nil;
  OnStateChanged := nil;
  OnMediaStatus := nil;
  OnReceiverVolumeChanged := nil;
  OnError := nil;
end;


procedure TMfCastProtocolSettings.Reset();

begin

  DiscoveryServiceName := '';
  ControlPort := 0;
  ReceiverApplicationId := '';
  SenderId := '';
  ReceiverId := '';
  NamespaceConnection := '';
  NamespaceHeartbeat := '';
  NamespaceReceiver := '';
  NamespaceMedia := '';
  NamespaceDeviceAuth := '';
  ConnectTimeoutMs := 0;
  ReadTimeoutMs := 0;
  WriteTimeoutMs := 0;
  ReceiverLaunchTimeoutMs := 0;
  HeartbeatIntervalMs := 0;
  HeartbeatTimeoutMs := 0;
  MediaStatusIntervalMs := 0;
  VerifyTlsPeer := False;
  TlsServerName := '';
end;


procedure TMfCastDiscoverySettings.Reset();

begin

  LocalInterfaceAddress := '';
  QueryTimeoutMs := 0;
  ResponseWindowMs := 0;
  RefreshIntervalMs := 0;
  DeviceExpiryMs := 0;
  IncludeIPv4 := True;
  IncludeIPv6 := False;
end;


procedure TMfCastHttpSettings.Reset();

begin

  BindAddress := '';
  AdvertisedAddress := '';
  ListenPort := 0;
  UseTls := False;
  BasePath := '';
  ResourceTokenBytes := 0;
  EnableCors := True;
  AllowRangeRequests := True;
  MaxConnections := 0;
  HeaderTimeoutMs := 0;
  ReadTimeoutMs := 0;
  WriteTimeoutMs := 0;
  IdleTimeoutMs := 0;
end;


procedure TMfCastEncodingSettings.Reset();

begin

  OutputMode := comHlsFmp4;
  VideoSubtype := GUID_NULL;
  AudioSubtype := GUID_NULL;
  VideoBitrate := 0;
  AudioBitrate := 0;
  AudioSampleRate := 0;
  AudioChannels := 0;
  MaxWidth := 0;
  MaxHeight := 0;
  FrameRateNumerator := 0;
  FrameRateDenominator := 0;
  KeyFrameIntervalSeconds := 0;
  SegmentDurationMs := 0;
  FragmentDurationMs := 0;
  UseHardwareTransforms := True;
  LowLatency := False;
  EnableLocalPreview := True;
end;


class function TMfCastSettings.CreateDefault(): TMfCastSettings;

begin

  Result.Protocol.Reset();
  Result.Discovery.Reset();
  Result.Http.Reset();
  Result.Encoding.Reset();

  Result.Protocol.DiscoveryServiceName := '_googlecast._tcp.local';
  Result.Protocol.ControlPort := 8009;
  Result.Protocol.ReceiverApplicationId := 'CC1AD845';
  Result.Protocol.SenderId := 'sender-0';
  Result.Protocol.ReceiverId := 'receiver-0';
  Result.Protocol.NamespaceConnection := 'urn:x-cast:com.google.cast.tp.connection';
  Result.Protocol.NamespaceHeartbeat := 'urn:x-cast:com.google.cast.tp.heartbeat';
  Result.Protocol.NamespaceReceiver := 'urn:x-cast:com.google.cast.receiver';
  Result.Protocol.NamespaceMedia := 'urn:x-cast:com.google.cast.media';
  Result.Protocol.NamespaceDeviceAuth := 'urn:x-cast:com.google.cast.tp.deviceauth';
  Result.Protocol.ConnectTimeoutMs := 5000;
  Result.Protocol.ReadTimeoutMs := 3000;
  Result.Protocol.WriteTimeoutMs := 5000;
  Result.Protocol.ReceiverLaunchTimeoutMs := 30000;
  Result.Protocol.HeartbeatIntervalMs := 5000;
  Result.Protocol.HeartbeatTimeoutMs := 15000;
  Result.Protocol.MediaStatusIntervalMs := 1000;
  Result.Protocol.VerifyTlsPeer := False;

  Result.Discovery.QueryTimeoutMs := 3000;
  Result.Discovery.ResponseWindowMs := 1500;
  Result.Discovery.RefreshIntervalMs := 30000;
  Result.Discovery.DeviceExpiryMs := 120000;
  Result.Discovery.IncludeIPv4 := True;
  Result.Discovery.IncludeIPv6 := False;

  Result.Http.BindAddress := '0.0.0.0';
  Result.Http.AdvertisedAddress := '';
  Result.Http.ListenPort := 0;
  Result.Http.UseTls := False;
  Result.Http.BasePath := '/mfcast';
  Result.Http.ResourceTokenBytes := 16;
  Result.Http.EnableCors := True;
  Result.Http.AllowRangeRequests := True;
  Result.Http.MaxConnections := 8;
  Result.Http.HeaderTimeoutMs := 5000;
  Result.Http.ReadTimeoutMs := 15000;
  Result.Http.WriteTimeoutMs := 15000;
  Result.Http.IdleTimeoutMs := 30000;

  Result.Encoding.OutputMode := comHlsFmp4;
  Result.Encoding.VideoSubtype := MFCAST_DEFAULT_VIDEO_SUBTYPE_H264;
  Result.Encoding.AudioSubtype := MFCAST_DEFAULT_AUDIO_SUBTYPE_AAC;
  Result.Encoding.VideoBitrate := 4000000;
  Result.Encoding.AudioBitrate := 128000;
  Result.Encoding.AudioSampleRate := 48000;
  Result.Encoding.AudioChannels := 2;
  Result.Encoding.MaxWidth := 1920;
  Result.Encoding.MaxHeight := 1080;
  Result.Encoding.FrameRateNumerator := 30;
  Result.Encoding.FrameRateDenominator := 1;
  Result.Encoding.KeyFrameIntervalSeconds := 2;
  Result.Encoding.SegmentDurationMs := 4000;
  Result.Encoding.FragmentDurationMs := 1000;
  Result.Encoding.UseHardwareTransforms := True;
  Result.Encoding.LowLatency := False;
  Result.Encoding.EnableLocalPreview := True;

  Result.PreferredMediaMode := cmmAutomatic;
  Result.PreferredSubtitleMode := csmAutomatic;
end;


procedure TMfCastTranscodeRequest.Reset();

begin

  SourceName := '';
  Title := '';
  StartTime100ns := 0;
  StopTime100ns := 0;
  SubtitleMode := csmAutomatic;
  SubtitleSourceName := '';
  SubtitleLanguage := '';
  SubtitleTrackId := 0;
  SubtitleStreamIndex := 0;
  HasSubtitleStreamIndex := False;
  SubtitleAspectRatio := 0.0;
  SetLength(SubtitleData,
            0);
  AudioTrackId := 0;
  AudioStreamIndex := 0;
  HasAudioStreamIndex := False;
  AudioOnly := False;
  ArtworkSourceName := '';
  ArtworkFrameRate := 25;
  Encoding.Reset();
end;


procedure TMfCastCaptureSettings.Reset();

begin

  SourceKind := ccskDesktop;
  SourceWindow := 0;
  OutputIndex := 0;
  AudioOnly := False;
  IncludeCursor := True;
  CaptureSystemAudio := True;
  ArtworkSourceName := '';
  CodecPreference := cvcpAutomatic;
  Width := 1920;
  Height := 1080;
  FrameRateNumerator := 30;
  FrameRateDenominator := 1;
  // Desktop capture is a live, latency-sensitive stream. Keep enough network
  // headroom for receivers on variable Wi-Fi; file transcoding has its own
  // independent bitrate settings.
  VideoBitrate := 4000000;
  AudioBitrate := 192000;
end;


procedure TMfCastCaptureCapabilities.Reset();

begin

  AudioOnly := False;
  HardwareH264EncoderAvailable := False;
  HardwareHEVCEncoderAvailable := False;
  ReceiverSupportsH264 := True;
  ReceiverSupportsHEVC := False;
  SelectedCodec := cvcNone;
  SelectedVideoSubtype := GUID_NULL;
  SelectionReason := '';
end;


procedure TMfCastRemuxRequest.Reset();

begin

  SourceName := '';
  Title := '';
  StartTime100ns := 0;
  VideoStreamIndex := 0;
  HasVideoStreamIndex := False;
  AudioStreamIndex := 0;
  HasAudioStreamIndex := False;
end;


procedure TMfCastSubtitleChoice.Reset();

begin

  Source := cscsSidecar;
  Language := '';
  DisplayName := '';
  SourceName := '';
  TrackId := 0;
  StreamIndex := 0;
  HasStreamIndex := False;
end;


function MfCastMakeTrackId(const AKind: TMfCastTrackKind;
                           const ASource: TMfCastTrackSource;
                           const AStreamIndex: DWORD): Int64;

begin

  Result := (Int64(Ord(AKind) + 1) shl 56) or
    (Int64(Ord(ASource) + 1) shl 48) or
    Int64(AStreamIndex);
end;


function MfCastDecodeTrackId(const ATrackId: Int64;
                             out AKind: TMfCastTrackKind;
                             out ASource: TMfCastTrackSource;
                             out AStreamIndex: DWORD): Boolean;
var
  KindValue: Integer;
  SourceValue: Integer;

begin

  AKind := ctkUnknown;
  ASource := ctsUnknown;
  AStreamIndex := 0;

  KindValue := Integer((ATrackId shr 56) and $FF) - 1;
  SourceValue := Integer((ATrackId shr 48) and $FF) - 1;

  Result := (KindValue >= Ord(Low(TMfCastTrackKind))) and
    (KindValue <= Ord(High(TMfCastTrackKind))) and
    (SourceValue >= Ord(Low(TMfCastTrackSource))) and
    (SourceValue <= Ord(High(TMfCastTrackSource)));
  if not Result then
    Exit;

  AKind := TMfCastTrackKind(KindValue);
  ASource := TMfCastTrackSource(SourceValue);
  AStreamIndex := DWORD(ATrackId and $FFFFFFFF);
end;


function MfCastStablePathIndex(const AFileName: string): DWORD;
var
  I: Integer;
  Text: string;

begin

  Result := 2166136261;
  Text := LowerCase(ExpandFileName(AFileName));
  for I := 1 to Length(Text) do
    begin

      Result := Result xor Ord(Text[I]);
      Result := Result * 16777619;
    end;
end;


function MfCastStateToString(const AState: TMfCastState): string;

begin

  case AState of
    csIdle: Result := 'Idle';
    csDiscovering: Result := 'Discovering';
    csConnecting: Result := 'Connecting';
    csConnected: Result := 'Connected';
    csLaunchingReceiver: Result := 'Launching receiver';
    csPreparingMedia: Result := 'Preparing media';
    csBuffering: Result := 'Buffering';
    csPlaying: Result := 'Playing';
    csPaused: Result := 'Paused';
    csStopping: Result := 'Stopping';
    csStopped: Result := 'Stopped';
    csError: Result := 'Error';
    else
      Result := 'Unknown';
  end;
end;


function MfCastFormatLogLine(const AText: string;
                             const ATimestamp: TDateTime): string;

begin

  Result := '[' + FormatDateTime('hh:nn:ss.zzz',
                                 ATimestamp) + '] ' + AText;
end;


function MfCastLogLevelToString(const ALevel: TMfCastLogLevel): string;

begin

  case ALevel of
    cllTrace: Result := 'TRACE';
    cllDebug: Result := 'DEBUG';
    cllInfo: Result := 'INFO';
    cllWarning: Result := 'WARNING';
    cllError: Result := 'ERROR';
    else
      Result := 'UNKNOWN';
  end;
end;


function MfCastMediaModeToString(const AMode: TMfCastMediaMode): string;

begin

  case AMode of
    cmmAutomatic: Result := 'Automatic';
    cmmDirectFile: Result := 'DirectFile';
    cmmDirectWithTextTrack: Result := 'DirectWithTextTrack';
    cmmTranscodeBurnedSubtitles: Result := 'TranscodeBurnedSubtitles';
    cmmTranscodeAudioWithArtwork: Result := 'TranscodeAudioWithArtwork';
    cmmRemuxFile: Result := 'RemuxFile';
    cmmTranscodeAudioOnly: Result := 'TranscodeAudioOnly';
    else
      Result := 'Unknown';
  end;
end;


function MfCastDeviceIsAudioOnly(const ADevice: TMfCastDevice): Boolean;
const
  MFCAST_CAPABILITY_VIDEO_OUT = Cardinal(1) shl 0;

begin

  // Zero means unknown because some older/incomplete DNS-SD replies omit ca.
  Result := (ADevice.RawCapabilities <> 0) and
    ((ADevice.RawCapabilities and MFCAST_CAPABILITY_VIDEO_OUT) = 0);
end;


function MfCastSubtitleModeToString(const AMode: TMfCastSubtitleMode): string;

begin

  case AMode of
    csmAutomatic: Result := 'Automatic';
    csmNone: Result := 'None';
    csmExternalTextTrack: Result := 'ExternalTextTrack';
    csmBurnIntoVideo: Result := 'BurnIntoVideo';
    else
      Result := 'Unknown';
  end;
end;


function MfCastStreamTypeToString(const AStreamType: TMfCastStreamType): string;

begin

  case AStreamType of
    cstBuffered: Result := 'BUFFERED';
    cstLive: Result := 'LIVE';
    cstNone: Result := 'NONE';
    else
      Result := 'BUFFERED';
  end;
end;

end.
