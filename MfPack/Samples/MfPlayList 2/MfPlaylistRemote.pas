// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistRemote.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Exclusive Cast or HEOS output alongside local playlist playback.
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
unit MfPlaylistRemote;

{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  Windows,
  SysUtils,
  Classes,
  SyncObjs,
{$ELSE}
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
{$ENDIF}
  MfCast,
  MfCastTypes,
  Heos.Cli,
  Heos.Commands,
  RDJ.HeosOutput,
  MfPlaylistPlayer,
  MfPlaylistOutputSettings;

type
  TPlaylistCastRequest = record
    Serial: Cardinal;
    Active: Boolean;
    Settings: TPlaylistOutputSettings;
    Source: string;
    Artwork: string;
    Track: Integer;
    State: TMfPlaylistState;
    Position100ns: Int64;
    SentAt: UInt64;
    SeekSerial: Cardinal;
  end;

  IPlaylistCastSession = interface
    ['{F272A65D-5368-4B78-9805-0EE18B8A1766}']
    function Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
    function Load(const ASource: string;
                  const AArtwork: string;
                  APosition: Double): HRESULT;
    function Play(): HRESULT;
    function Pause(): HRESULT;
    function Stop(): HRESULT;
    function Seek(APosition: Double): HRESULT;
    function TakeError(): string;
    function TakeWarning(): string;
    function HasMediaSession(): Boolean;
  end;

  TPlaylistCastWorker = class(TThread)

  private
    FLock: TCriticalSection;
    FWake: TEvent;
    FRequest: TPlaylistCastRequest;
    FSession: IPlaylistCastSession;
    FMessages: TStringList;
    FResultSerial: Cardinal;
    FResultStatus: HRESULT;

    procedure Complete(const ASerial: Cardinal;
                       const AStatus: HRESULT);
    function ConnectCancelled(): Boolean;
    procedure Message(const AText: string);
    function Current(out ARequest: TPlaylistCastRequest): Boolean;

  protected
    procedure Execute(); override;

  public

    constructor Create(const ASession: IPlaylistCastSession = nil);
    destructor Destroy(); override;

    procedure Submit(const ARequest: TPlaylistCastRequest);
    function RequestResult(const ASerial: Cardinal;
                           out AStatus: HRESULT): Boolean;
    procedure TakeMessages(const AMessages: TStrings);
  end;


  TPlaylistRemote = class

  private
    FSettings: TPlaylistOutputSettings;
    FCastWorker: TPlaylistCastWorker;
    FHeosOutput: TRdjHeosOutput;
    FHeosClient: THeosClient;
    FHeosIssued: Boolean;
    FHeosStartPending: Boolean;
    FLastState: TMfPlaylistState;
    FLastTrack: Integer;
    FSerial: Cardinal;
    FSeekSerial: Cardinal;
    FHeosDrainAt: UInt64;
    FStatus: string;
    FMessages: TStringList;
    FPendingSeek: Boolean;
    FPreparedCastTrack: Integer;
    FPendingSeekTrack: Integer;
    FPendingSeekPosition: Int64;

    procedure HeosMessage(Sender: TObject;
                          AMessage: THeosMessage);

    procedure StopHeos(const ASendStop: Boolean);
    procedure StartHeos();
    procedure QueueMessage(const AText: string);

  public

    constructor Create(const ASession: IPlaylistCastSession = nil);
    destructor Destroy(); override;

    procedure Configure(const ASettings: TPlaylistOutputSettings);

    function PrepareCastStart(const ATrack: Integer;
                              const ASource: string;
                              const AArtwork: string;
                              const APosition100ns: Int64): Cardinal;

    function CastStartResult(const ASerial: Cardinal;
                             out AStatus: HRESULT): Boolean;

    procedure Synchronize(const AState: TMfPlaylistState;
                          const ATrack: Integer;
                          const ASource: string;
                          const AArtwork: string;
                          const APosition100ns: Int64);

    procedure NotifySeek(const ATrack: Integer;
                         const APosition100ns: Int64);

    procedure PushAudio(AData: PSingle;
                        AFrames: Integer;
                        ASampleRate: Integer);

    procedure Poll(const AMessages: TStrings);
    procedure Stop();

    property Status: string read FStatus;
    property Settings: TPlaylistOutputSettings read FSettings;
  end;


implementation

uses
  {WinApi}
  WinApi.ComBaseApi,
  {ActiveX}
  WinApi.ActiveX.ObjBase;

type
  TPlaylistCastDiagnostic = procedure(const AText: string) of object;

  TCastSession = class(TInterfacedObject,
                       IPlaylistCastSession)

  private
    FCast: TMfCast;
    FErrorLock: TCriticalSection;
    FOnDiagnostic: TPlaylistCastDiagnostic;
    FReceiverState: string;
    FReceiverSessionId: Int64;
    FError: string;

    procedure CastError(const AError: TMfCastErrorInfo);
    procedure CastMediaStatus(const AStatus: TMfCastMediaStatus);

    procedure CastStateChanged(const AOldState: TMfCastState;
                               const ANewState: TMfCastState);

    procedure CastLog(Sender: TObject;
                      const ALevel: TMfCastLogLevel;
                      const ASource: string;
                      const AMessage: string);

  public

    constructor Create(const ADiagnostic: TPlaylistCastDiagnostic;
                       const ACancelCheck: TMfCastCancellationCheck);
    destructor Destroy(); override;

    function Connect(const ASettings: TPlaylistOutputSettings): HRESULT;

    function Load(const ASource: string;
                  const AArtwork: string;
                  APosition: Double): HRESULT;

    function Play(): HRESULT;
    function Pause(): HRESULT;
    function Stop(): HRESULT;
    function Seek(APosition: Double): HRESULT;
    function TakeError(): string;
    function TakeWarning(): string;
    function HasMediaSession(): Boolean;
  end;


constructor TCastSession.Create(const ADiagnostic: TPlaylistCastDiagnostic;
                                const ACancelCheck: TMfCastCancellationCheck);

begin

  inherited Create();

  FErrorLock := TCriticalSection.Create();
  FOnDiagnostic := ADiagnostic;
  FCast := TMfCast.Create(True);
  FCast.SetPreviewWindow(0);
  FCast.OnConnectCancelRequested := ACancelCheck;
  FCast.OnError := CastError;
  FCast.OnLog := CastLog;
  FCast.OnMediaStatus := CastMediaStatus;
  FCast.OnStateChanged := CastStateChanged;
end;


destructor TCastSession.Destroy();

begin

  if Assigned(FCast) then
    begin
      FCast.OnError := nil;
      FCast.OnLog := nil;
      FCast.OnMediaStatus := nil;
      FCast.OnStateChanged := nil;
    end;

  FCast.Free();
  FErrorLock.Free();
  inherited Destroy();
end;


function TCastSession.Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
var
  Device: TMfCastDevice;

begin

  Device.Reset();
  Device.Address := ASettings.CastHost;
  Device.Port := ASettings.CastPort;
  Device.Id := ASettings.CastId;

  if (Device.Id = '') then
    Device.Id := Device.Address;

  Device.FriendlyName := ASettings.CastName;

  if (Device.FriendlyName = '') then
    Device.FriendlyName := Device.Address;

  Result := FCast.Connect(Device);
end;


function TCastSession.Load(const ASource: string;
                           const AArtwork: string;
                           APosition: Double): HRESULT;
var
  Subtitle: TMfCastSubtitleAsset;

begin

  Result := FCast.SetAudioArtwork(AArtwork);

  if Failed(Result) then
    Exit;

  Subtitle.Reset();
  Result := FCast.Load(ASource,
                       Subtitle,
                       cmmAutomatic,
                       csmNone,
                       APosition);
end;


function TCastSession.Play(): HRESULT;

begin

  Result := FCast.Play();
end;


function TCastSession.Pause(): HRESULT;

begin

  Result := FCast.Pause();
end;


function TCastSession.Stop(): HRESULT;

begin

  Result := FCast.Stop();
end;


function TCastSession.Seek(APosition: Double): HRESULT;

begin

  Result := FCast.Seek(APosition);
end;


procedure TCastSession.CastError(const AError: TMfCastErrorInfo);

begin

  FErrorLock.Acquire();
  try
    FError := 'Cast: ' + AError.Stage + ': ' + AError.MessageText;

    if (AError.Detail <> '') then
      FError := FError + ' Details: ' + Copy(AError.Detail,
                                             1,
                                             2048);
  finally
    FErrorLock.Release();
  end;
end;


procedure TCastSession.CastMediaStatus(const AStatus: TMfCastMediaStatus);
var
  State: string;
  Text: string;

begin

  State := UpperCase(Trim(AStatus.PlayerState));
  if State = '' then
    Exit;

  if (State = 'PLAYING') then
    Text := 'Playing'
  else
    if (State = 'PAUSED') then
      Text := 'Paused'
    else
      if (State = 'BUFFERING') or (State = 'LOADING') then
        Text := 'Buffering'
      else
        if (State = 'IDLE') then
          begin
            Text := 'Idle';

            if (AStatus.IdleReason <> '') then
              Text := Text + ' (' + AStatus.IdleReason + ')';
          end
        else
          Text := State;

  FErrorLock.Acquire();

  try
    if (FReceiverState = Text) and (FReceiverSessionId = AStatus.MediaSessionId) then
      Exit;

    FReceiverState := Text;
    FReceiverSessionId := AStatus.MediaSessionId;

  finally
    FErrorLock.Release();
  end;

  if Assigned(FOnDiagnostic) then
    FOnDiagnostic('Cast: Receiver: ' + Text);
end;


procedure TCastSession.CastStateChanged(const AOldState: TMfCastState;
                                        const ANewState: TMfCastState);

begin

  if ANewState in [csConnecting, csStopped] then
    begin

      FErrorLock.Acquire();

      try
        FReceiverState := '';
        FReceiverSessionId := 0;
      finally
        FErrorLock.Release();
      end;

    end;

  if (ANewState = csStopped) then
    CastLog(nil,
            cllInfo,
            'Receiver',
            'Stopped');
end;


procedure TCastSession.CastLog(Sender: TObject;
                               const ALevel: TMfCastLogLevel;
                               const ASource: string;
                               const AMessage: string);

begin

  if not (ALevel in [cllInfo, cllWarning, cllError]) and not ((ALevel = cllDebug) and
    ((Pos('Local HTTP server started:',
          AMessage) = 1) or
    (Pos('Sending media LOAD:',
         AMessage) = 1) or
    (Pos('Media LOAD destination:',
         AMessage) = 1))) then
    Exit;

  if Assigned(FOnDiagnostic) then
    FOnDiagnostic('Cast: ' + ASource + ': ' + AMessage);
end;


function TCastSession.TakeWarning(): string;

begin

  // Native callbacks queue messages directly, including while Connect is blocking.
  Result := '';
end;


function TCastSession.HasMediaSession(): Boolean;

begin

  Result := FCast.State() in [csBuffering, csPlaying, csPaused];
end;


function TCastSession.TakeError(): string;

begin

  FErrorLock.Acquire();

  try
    Result := FError;
    FError := '';

  finally
    FErrorLock.Release();
  end;
end;


constructor TPlaylistCastWorker.Create(const ASession: IPlaylistCastSession);

begin

  inherited Create(True);

  FreeOnTerminate := False;
  FLock := TCriticalSection.Create();
  FWake := TEvent.Create(nil,
                         False,
                         False,
                         '');
  FMessages := TStringList.Create();
  FSession := ASession;
  FRequest.Serial := 0;
end;


destructor TPlaylistCastWorker.Destroy();

begin

  Terminate();
  FWake.SetEvent();

  if Suspended then
    Start();

  WaitFor();
  FMessages.Free();
  FWake.Free();
  FLock.Free();

  inherited Destroy();
end;


function TPlaylistCastWorker.ConnectCancelled(): Boolean;

begin

  Result := Terminated;
  if Result then
    Exit;

  FLock.Acquire();

  try
    Result := not FRequest.Active;

  finally
    FLock.Release();
  end;
end;


procedure TPlaylistCastWorker.Message(const AText: string);

begin

  FLock.Acquire();

  try
    if (FMessages.Count >= 64) then
      FMessages.Delete(0);
    FMessages.Add(AText);

  finally
    FLock.Release();
  end;
end;


procedure TPlaylistCastWorker.TakeMessages(const AMessages: TStrings);

begin

  FLock.Acquire();

  try
    AMessages.AddStrings(FMessages);
    FMessages.Clear();
  finally
    FLock.Release();
  end;
end;


procedure TPlaylistCastWorker.Complete(const ASerial: Cardinal;
                                       const AStatus: HRESULT);

begin

  FLock.Acquire();

  try
    if (FRequest.Serial = ASerial) and FRequest.Active then
      begin
        FResultSerial := ASerial;
        FResultStatus := AStatus;
      end;

  finally
    FLock.Release();
  end;
end;


function TPlaylistCastWorker.RequestResult(const ASerial: Cardinal;
                                           out AStatus: HRESULT): Boolean;

begin

  FLock.Acquire();
  try
    Result := (ASerial <> 0) and (FResultSerial = ASerial) and (FRequest.Serial = ASerial) and FRequest.Active;
    AStatus := FResultStatus;

  finally
    FLock.Release();
  end;
end;


procedure TPlaylistCastWorker.Submit(const ARequest: TPlaylistCastRequest);

begin

  FLock.Acquire();

  try
    FRequest := ARequest;

  finally
    FLock.Release();
  end;
  FWake.SetEvent();
end;


function TPlaylistCastWorker.Current(out ARequest: TPlaylistCastRequest): Boolean;

begin

  FLock.Acquire();

  try
    ARequest := FRequest;

  finally
    FLock.Release();
  end;
  Result := not Terminated;
end;


procedure TPlaylistCastWorker.Execute();
var
  Request: TPlaylistCastRequest;
  Latest: TPlaylistCastRequest;
  Previous: TPlaylistCastRequest;
  ConnectedHost: string;
  ConnectedPort: Word;
  Applied: Cardinal;
  Hr: HRESULT;
  Position: Double;
  ComStarted: Boolean;
  HavePrevious: Boolean;
  RetrySerial: Cardinal;
  RetryCount: Integer;
  RetryAt: UInt64;
  Error: string;
  I: Integer;


  procedure RetryCurrentRequest();
  begin

    if Terminated or not Request.Active then
      Exit;

    if (RetryCount >= 2) then
      begin
        Complete(Request.Serial,
                 Hr);
        Exit;
      end;

    Inc(RetryCount);
    RetryAt := GetTickCount64() + Cardinal(RetryCount * 1000);
    Applied := 0;

    Message(Format('Cast: retrying the current item in %d ms (attempt %d of 2).',
                   [RetryCount * 1000, RetryCount]));
  end;


  procedure StopAndForgetSession();
  var
    Status: HRESULT;

  begin

    HavePrevious := False;
    ConnectedHost := '';
    ConnectedPort := 0;

    if not Assigned(FSession) then
      Exit;

    try
      Status := FSession.Stop();
      if Failed(Status) then
        Message(Format('Cast stop failed ($%.8x).',
                       [DWORD(Status)]));

    except
      on E: Exception do
        Message('Cast stop failed: ' + E.Message);
    end;
  end;

begin

  ComStarted := CoInitializeEx(nil,
                               COINIT_MULTITHREADED) >= 0;
  ConnectedHost := '';
  ConnectedPort := 0;
  Applied := 0;
  RetrySerial := 0;
  RetryCount := 0;
  RetryAt := 0;
  HavePrevious := False;

  try
    while not Terminated do
      begin

        FWake.WaitFor(250);

        if not Current(Request) then
          Break;

        if (Request.Serial <> RetrySerial) then
          begin
            RetrySerial := Request.Serial;
            RetryCount := 0;
            RetryAt := 0;
          end;

        if Assigned(FSession) then
          begin

            for I := 1 to 128 do
              begin
                Error := FSession.TakeWarning();

                if (Error = '') then
                  Break;
                Message(Error);
              end;

            Error := FSession.TakeError();

            if (Error <> '') and Request.Active then
              begin

                Message(Error);
                HavePrevious := False;
                ConnectedHost := '';

                if (RetryAt = 0) then
                  begin
                    Hr := E_FAIL;
                    RetryCurrentRequest();
                  end;
              end;
          end;

        if (Request.Serial = Applied) then
          Continue;

        if (RetryAt <> 0) and (GetTickCount64() < RetryAt) then
          Continue;

        RetryAt := 0;
        Applied := Request.Serial;

        try
          if not Request.Active then
            begin

              StopAndForgetSession();
              Continue;
            end;

          if not Assigned(FSession) then
            FSession := TCastSession.Create(Message,
                                            ConnectCancelled);

          if HavePrevious and not FSession.HasMediaSession() then
            begin
              HavePrevious := False;
              ConnectedHost := '';
              ConnectedPort := 0;
            end;

          if (ConnectedHost <> Request.Settings.CastHost) or (ConnectedPort <> Request.Settings.CastPort) then
            begin

              Message('Cast: connecting to ' + Request.Settings.CastHost);
              Hr := FSession.Connect(Request.Settings);
              if Failed(Hr) then
                begin

                  if (Hr <> E_ABORT) or not ConnectCancelled() then
                    Message(Format('Cast connection failed ($%.8x).',
                                   [DWORD(Hr)]));
                  StopAndForgetSession();
                  if RetryAt = 0 then
                    RetryCurrentRequest();
                  Continue;
                end;

              ConnectedHost := Request.Settings.CastHost;
              ConnectedPort := Request.Settings.CastPort;
              HavePrevious := False;
            end;

          if not Current(Latest) then
            Break;

          if (Latest.Serial <> Request.Serial) then
            begin

              FWake.SetEvent();
              Continue;
            end;

          Position := Request.Position100ns / 10000000.0;

          if Request.State = plsPlaying then
            Position := Position + (GetTickCount64() - Request.SentAt) / 1000.0;

          if (Request.State = plsReady) or not HavePrevious or (Previous.Track <> Request.Track) or (Previous.Source <> Request.Source) then
            begin

              Hr := FSession.Load(Request.Source,
                                  Request.Artwork,
                                  Position);
              if Succeeded(Hr) and (Request.State = plsPaused) then
                Hr := FSession.Pause();
            end
          else
            if (Previous.SeekSerial <> Request.SeekSerial) then
              Hr := FSession.Seek(Position)
            else
              if (Request.State = plsPaused) then
                Hr := FSession.Pause()
              else
                Hr := FSession.Play();

          if Failed(Hr) then
            begin

              Message(Format('Cast playback failed ($%.8x).',
                             [DWORD(Hr)]));

              StopAndForgetSession();
              RetryCurrentRequest();
              Continue;
            end;

          if not Current(Latest) or not Latest.Active then
            begin
              StopAndForgetSession();
            end
          else
            begin

              Complete(Request.Serial,
                       S_OK);
              Previous := Request;
              HavePrevious := True;
              Message('Cast: ' + ExtractFileName(Request.Source));
            end;

        except
          on E: Exception do
            begin

              Message(E.Message);
              StopAndForgetSession();
              Complete(Request.Serial,
                       E_FAIL);
            end;
        end;
      end;

  finally
    StopAndForgetSession();
    FSession := nil;

    if ComStarted then
      CoUninitialize();
  end;
end;


constructor TPlaylistRemote.Create(const ASession: IPlaylistCastSession);

begin

  inherited Create();

  FSettings.Reset();
  FHeosOutput := TRdjHeosOutput.Create();
  // Seed the fixed tap format before the encoder sees its first audio packet.
  FHeosOutput.PushFloat32(nil,
                          0,
                          48000);
  FMessages := TStringList.Create();
  FCastWorker := TPlaylistCastWorker.Create(ASession);
  FCastWorker.Start();
  FLastState := plsEmpty;
  FLastTrack := -1;
  FStatus := 'Local playback';
end;


destructor TPlaylistRemote.Destroy();

begin

  Stop();
  FreeAndNil(FCastWorker);
  FreeAndNil(FHeosClient);
  FreeAndNil(FHeosOutput);
  FMessages.Free();

  inherited Destroy();
end;


procedure TPlaylistRemote.QueueMessage(const AText: string);

begin

  FStatus := AText;

  if (FMessages.Count >= 64) then
    FMessages.Delete(0);
  FMessages.Add(AText);
end;


procedure TPlaylistRemote.StopHeos(const ASendStop: Boolean);

begin

  if ASendStop and Assigned(FHeosClient) and FHeosIssued then
    FHeosClient.Enqueue(THeosCommands.SetPlayState(FSettings.HeosPlayerId,
                                                   hpsStop));
  FHeosIssued := False;
  FHeosStartPending := False;
  FHeosDrainAt := 0;
  FHeosOutput.Stop();
end;


procedure TPlaylistRemote.Stop();
var
  Request: TPlaylistCastRequest;

begin

  Inc(FSerial);
  Request.Serial := FSerial;
  Request.Active := False;
  FCastWorker.Submit(Request);
  StopHeos(True);
  FLastState := plsEmpty;
  FLastTrack := -1;
  FPendingSeek := False;
  FPreparedCastTrack := -1;
end;


procedure TPlaylistRemote.Configure(const ASettings: TPlaylistOutputSettings);

begin

  Stop();
  FSettings := ASettings;

  case FSettings.Kind of
    pokNone: FStatus := 'Local playback';
    pokCast: if Trim(FSettings.CastHost) = '' then
               FStatus := 'Configure a Cast receiver'
             else
               FStatus := 'Cast ready; local playback stays active';
    pokHeos: if (Trim(FSettings.HeosHost) = '') or (FSettings.HeosPlayerId = 0) then
               FStatus := 'Configure a HEOS player'
      else
        FStatus := 'HEOS ready; local playback stays active';
  end;
end;


procedure TPlaylistRemote.StartHeos();
var
  Hr: HRESULT;

begin

  if (Trim(FSettings.HeosHost) = '') or (FSettings.HeosPlayerId = 0) then
    Exit;

  if Assigned(FHeosClient) and (FHeosClient.Host <> FSettings.HeosHost) then
    FreeAndNil(FHeosClient);

  if not Assigned(FHeosClient) then
    begin
      FHeosClient := THeosClient.Create(FSettings.HeosHost);
      FHeosClient.OnError := HeosMessage;
      FHeosClient.OnReply := HeosMessage;
    end;

  Hr := FHeosOutput.Start(FSettings.HeosHost,
                          FSettings.HeosHttpPort,
                          FSettings.HeosLocalAddress,
                          FSettings.HeosBitrateKbps,
                          2);
  if Failed(Hr) then
    QueueMessage('HEOS: ' + FHeosOutput.ErrorText())
  else
    begin
      FHeosStartPending := True;
      QueueMessage('HEOS: preparing audio stream');
    end;
end;


procedure TPlaylistRemote.HeosMessage(Sender: TObject;
                                      AMessage: THeosMessage);

begin

  if (FSettings.Kind <> pokHeos) then
    Exit;

  if not AMessage.Success then
    begin

      if (AMessage.LocalError <> '') then
        QueueMessage('HEOS: ' + AMessage.LocalError)
      else
        QueueMessage('HEOS: ' + AMessage.ErrorText);

      if AMessage.Command = 'browse/play_stream' then
        StopHeos(False);
    end
  else
    if (AMessage.Command = 'browse/play_stream') then
      QueueMessage('HEOS: streaming playlist audio');
end;


procedure TPlaylistRemote.NotifySeek(const ATrack: Integer;
                                     const APosition100ns: Int64);

begin

  FPendingSeek := True;
  FPendingSeekTrack := ATrack;
  FPendingSeekPosition := APosition100ns;
end;


procedure TPlaylistRemote.PushAudio(AData: PSingle;
                                    AFrames: Integer;
                                    ASampleRate: Integer);

begin

  FHeosOutput.PushFloat32(AData,
                          AFrames,
                          ASampleRate);
end;


function TPlaylistRemote.PrepareCastStart(const ATrack: Integer;
                                          const ASource: string;
                                          const AArtwork: string;
                                          const APosition100ns: Int64): Cardinal;
var
  Request: TPlaylistCastRequest;

begin

  Result := 0;

  if (FSettings.Kind <> pokCast) or (Trim(FSettings.CastHost) = '') then
    Exit;

  Inc(FSerial);
  Request.Serial := FSerial;
  Request.Settings := FSettings;
  Request.Active := True;
  Request.Track := ATrack;
  Request.Source := ASource;
  Request.Artwork := AArtwork;

  // Ready is a fixed-position LOAD. PC playback has not started, so connection
  // and retry time must never be added to the requested media position.
  Request.State := plsReady;
  Request.Position100ns := APosition100ns;
  Request.SentAt := GetTickCount64();
  Request.SeekSerial := FSeekSerial;
  FCastWorker.Submit(Request);
  FLastState := plsPlaying;
  FLastTrack := ATrack;
  FPendingSeek := False;
  FPreparedCastTrack := ATrack;
  Result := Request.Serial;
end;


function TPlaylistRemote.CastStartResult(const ASerial: Cardinal;
                                         out AStatus: HRESULT): Boolean;

begin

  Result := FCastWorker.RequestResult(ASerial,
                                      AStatus);
end;


procedure TPlaylistRemote.Synchronize(const AState: TMfPlaylistState;
                                      const ATrack: Integer;
                                      const ASource: string;
                                      const AArtwork: string;
                                      const APosition100ns: Int64);
var
  Request: TPlaylistCastRequest;
  Changed: Boolean;
  Seeked: Boolean;

begin

  // Starting is a local transition, not an instruction to stop the receiver.
  if AState in [plsStarting, plsBuilding] then
    Exit;

  if (AState = plsPlaying) and (ATrack = FPreparedCastTrack) then
    begin
      FPendingSeek := False;
      FPreparedCastTrack := -1;
    end;

  Seeked := FPendingSeek and (ATrack = FPendingSeekTrack) and
    (Abs(APosition100ns - FPendingSeekPosition) < 10000000);

  if Seeked then
    begin
      FPendingSeek := False;
      Inc(FSeekSerial);
    end;

  Changed := (AState <> FLastState) or (ATrack <> FLastTrack) or Seeked;

  if not Changed then
    Exit;

  if FSettings.Kind = pokCast then
    begin

      Inc(FSerial);
      Request.Serial := FSerial;
      Request.Settings := FSettings;
      Request.Active := (Trim(FSettings.CastHost) <> '') and (ATrack >= 0) and (AState in [plsPlaying, plsPaused]);
      Request.Track := ATrack;
      Request.State := AState;
      Request.Source := ASource;
      Request.Artwork := AArtwork;
      Request.Position100ns := APosition100ns;
      Request.SentAt := GetTickCount64();
      Request.SeekSerial := FSeekSerial;
      FCastWorker.Submit(Request);
    end
  else if FSettings.Kind = pokHeos then
    begin

      if AState in [plsReady, plsPlaying] then
        begin

          FHeosDrainAt := 0;
          if Seeked then
            StopHeos(True);

          if not FHeosOutput.Active() then
            StartHeos()
          else
            if FHeosIssued and (FLastState = plsPaused) then
              FHeosClient.Enqueue(THeosCommands.SetPlayState(FSettings.HeosPlayerId,
                                                             hpsPlay));
        end
      else
        if (AState = plsPaused) and FHeosIssued then
          FHeosClient.Enqueue(THeosCommands.SetPlayState(FSettings.HeosPlayerId,
                                                         hpsPause))
        else
          if (AState = plsEnded) and FHeosOutput.Active() then
            FHeosDrainAt := GetTickCount64() + 2000
          else
            if AState in [plsEmpty, plsStopped, plsError] then
              StopHeos(True);
    end;

  FLastState := AState;
  FLastTrack := ATrack;
end;


procedure TPlaylistRemote.Poll(const AMessages: TStrings);
var
  List: TStringList;
  I: Integer;
  Error: string;

begin

  List := TStringList.Create();

  try
    FCastWorker.TakeMessages(List);

    if FSettings.Kind = pokCast then
      for I := 0 to List.Count - 1 do
        QueueMessage(List[I]);

    if Assigned(FHeosClient) then
      FHeosClient.Dispatch();

    if (FSettings.Kind = pokHeos) and FHeosOutput.Active() then
      begin

        Error := FHeosOutput.ErrorText();
        if (Error <> '') then
          begin
            QueueMessage('HEOS: ' + Error);
            StopHeos(True);
          end
        else
          if FHeosStartPending and FHeosOutput.Ready() then
            begin

              FHeosStartPending := False;
              FHeosIssued := True;
              FHeosClient.Enqueue(THeosCommands.PlayUrl(FSettings.HeosPlayerId,
                                                        FHeosOutput.Url()));
              if (FLastState = plsPaused) then
                FHeosClient.Enqueue(THeosCommands.SetPlayState(FSettings.HeosPlayerId,
                                                               hpsPause));
            end;

        if (FHeosDrainAt <> 0) and (GetTickCount64() >= FHeosDrainAt) then
          StopHeos(False);
      end;

    AMessages.AddStrings(FMessages);
    FMessages.Clear();

  finally
    List.Free();
  end;
end;

end.
