// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistReceiverVolume.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Read and control receiver volume without starting playback.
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
unit MfPlaylistReceiverVolume;

interface

uses
  {WinApi}
  WinApi.Windows,
  {System}
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  {Application}
  MfPlaylistOutputSettings,
  {HEOS}
  Heos.Cli;

type
  TPlaylistReceiverVolumeState = record
    Available: Boolean;
    CanSet: Boolean;
    Level: Integer;
    ErrorCode: HRESULT;
  end;

  IPlaylistVolumeConnection = interface
    ['{18CB7091-2C6D-40C8-95DB-099EF8492491}']
    function Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
    function ReadVolume(out ALevel: Integer;
                        out ACanSet: Boolean): HRESULT;
    function SetVolume(const ALevel: Integer): HRESULT;
    procedure Disconnect();
  end;

  TUnavailableVolumeConnection = class(TInterfacedObject,
                                       IPlaylistVolumeConnection)
    function Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
    function ReadVolume(out ALevel: Integer;
                        out ACanSet: Boolean): HRESULT;
    function SetVolume(const ALevel: Integer): HRESULT;
    procedure Disconnect();
  end;

  TPlaylistReceiverVolume = class(TThread)

  private
    FLock: TCriticalSection;
    FWake: TEvent;
    FInjected: IPlaylistVolumeConnection;
    FSettings: TPlaylistOutputSettings;
    FGeneration: Cardinal;
    FCommandSerial: Cardinal;
    FPending: Boolean;
    FConfirmPending: Boolean;
    FLastChange: Cardinal;
    FLevel: Integer;
    FState: TPlaylistReceiverVolumeState;

  protected
    procedure Execute(); override;

  public
    constructor Create(const AConnection: IPlaylistVolumeConnection = nil);
    destructor Destroy(); override;
    procedure Configure(const ASettings: TPlaylistOutputSettings);
    function SetVolume(const ALevel: Integer): Boolean;
    function Snapshot(): TPlaylistReceiverVolumeState;
  end;

function TryHeosReceiverVolume(const AMessage: THeosMessage;
                               const APlayerId: Int64;
                               out ALevel: Integer): Boolean;

implementation

uses
  MfCastTypes,
  MfCastInterfaces,
  MfCastChannel,
  MfCastTransport,
  Heos.Commands;

type
  TCastVolumeConnection = class(TInterfacedObject,
                                IPlaylistVolumeConnection)

  private
    FChannel: TMfCastChannel;

  public
    destructor Destroy(); override;
    function Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
    function ReadVolume(out ALevel: Integer;
                        out ACanSet: Boolean): HRESULT;
    function SetVolume(const ALevel: Integer): HRESULT;
    procedure Disconnect();
  end;

  THeosVolumeConnection = class(TInterfacedObject,
                                IPlaylistVolumeConnection)

  private
    FClient: THeosClient;
    FPlayerId: Int64;
    FRevision: Cardinal;
    FLevel: Integer;
    procedure Reply(Sender: TObject;
                    AMessage: THeosMessage);

  public
    destructor Destroy(); override;
    function Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
    function ReadVolume(out ALevel: Integer;
                        out ACanSet: Boolean): HRESULT;
    function SetVolume(const ALevel: Integer): HRESULT;
    procedure Disconnect();
  end;


function TryHeosReceiverVolume(const AMessage: THeosMessage;
                               const APlayerId: Int64;
                               out ALevel: Integer): Boolean;

begin

  ALevel := -1;
  Result := Assigned(AMessage) and AMessage.Success and
    (AMessage.IntegerParameter('pid',
                               0) = APlayerId) and
    ((AMessage.Command = 'player/get_volume') or (AMessage.Command = 'player/set_volume') or
    (AMessage.Command = 'event/player_volume_changed'));
  if Result then
    begin

      ALevel := StrToIntDef(AMessage.Parameter('level',
                                               ''),
                            -1);
      Result := (ALevel >= 0) and (ALevel <= 100);
    end;
end;


destructor TCastVolumeConnection.Destroy();

begin

  Disconnect();
  inherited Destroy();
end;


procedure TCastVolumeConnection.Disconnect();

begin

  FreeAndNil(FChannel);
end;


function TCastVolumeConnection.Connect(const ASettings: TPlaylistOutputSettings): HRESULT;
var
  Protocol: TMfCastProtocolSettings;
  Defaults: TMfCastSettings;
  Device: TMfCastDevice;

begin

  Disconnect();
  Defaults := TMfCastSettings.CreateDefault();
  Protocol := Defaults.Protocol;
  // Never join the running media application while observing device volume.
  Protocol.ReceiverApplicationId := 'mfplaylist-volume-only';
  Protocol.SenderId := 'mfplaylist-volume-' + IntToStr(GetCurrentProcessId());
  Protocol.ConnectTimeoutMs := 1500;
  Protocol.ReadTimeoutMs := 1000;
  Protocol.WriteTimeoutMs := 1000;
  FChannel := TMfCastChannel.Create(TMfCastTcpTransport.Create());
  Result := FChannel.Configure(Protocol);
  if Failed(Result) then
    Exit;
  Device.Reset();
  Device.Address := ASettings.CastHost;
  Device.Port := ASettings.CastPort;
  Result := FChannel.Connect(Device);
end;


function TCastVolumeConnection.ReadVolume(out ALevel: Integer;
                                          out ACanSet: Boolean): HRESULT;
var
  Status: TMfCastReceiverVolumeStatus;

begin

  ALevel := 0;
  ACanSet := False;
  if not Assigned(FChannel) then
    Exit(E_UNEXPECTED);
  Result := FChannel.SynchronizeReceiverVolume(3000);
  if Result <> S_OK then
    Exit;
  Result := FChannel.GetReceiverVolume(Status);
  if (Result = S_OK) and Status.HasLevel then
    begin

      ALevel := Round(Status.Level * 100);
      ACanSet := not SameText(Status.ControlType,
                              'fixed');
    end
  else
    Result := E_FAIL;
end;


function TCastVolumeConnection.SetVolume(const ALevel: Integer): HRESULT;

begin

  if not Assigned(FChannel) then
    Exit(E_UNEXPECTED);
  Result := FChannel.SetReceiverVolume(ALevel / 100.0);
end;


destructor THeosVolumeConnection.Destroy();

begin

  Disconnect();
  inherited Destroy();
end;


procedure THeosVolumeConnection.Disconnect();

begin

  FreeAndNil(FClient);
end;


function THeosVolumeConnection.Connect(const ASettings: TPlaylistOutputSettings): HRESULT;

begin

  Disconnect();
  FPlayerId := ASettings.HeosPlayerId;
  FRevision := 0;
  FClient := THeosClient.Create(ASettings.HeosHost,
                                1255,
                                1000);
  FClient.OnReply := Reply;
  FClient.OnEvent := Reply;
  FClient.Enqueue(THeosCommands.RegisterForChangeEvents(True));
  Result := S_OK;
end;


procedure THeosVolumeConnection.Reply(Sender: TObject;
                                      AMessage: THeosMessage);
var
  Level: Integer;

begin

  if TryHeosReceiverVolume(AMessage, FPlayerId, Level) then
    begin

      FLevel := Level;
      Inc(FRevision);
    end;
end;


function THeosVolumeConnection.ReadVolume(out ALevel: Integer;
                                          out ACanSet: Boolean): HRESULT;
var
  Before, Started: Cardinal;

begin

  ALevel := 0;
  ACanSet := False;
  if not Assigned(FClient) then
    Exit(E_UNEXPECTED);
  FClient.Dispatch();
  Before := FRevision;
  FClient.Enqueue(THeosCommands.GetPlayerVolume(FPlayerId));
  Started := GetTickCount();
  repeat
    FClient.Dispatch();
    if FRevision <> Before then
      begin

        ALevel := FLevel;
        ACanSet := True;
        Exit(S_OK);
      end;
    Sleep(5);
  until GetTickCount() - Started >= 1500;
  Result := HRESULT(DWORD($800705B4));
end;


function THeosVolumeConnection.SetVolume(const ALevel: Integer): HRESULT;

begin

  if not Assigned(FClient) then
    Exit(E_UNEXPECTED);
  FClient.Enqueue(THeosCommands.SetPlayerVolume(FPlayerId,
                                                ALevel));
  Result := S_OK;
end;


function TUnavailableVolumeConnection.Connect(const ASettings: TPlaylistOutputSettings): HRESULT;

begin

  Result := E_NOTIMPL;
end;


function TUnavailableVolumeConnection.ReadVolume(out ALevel: Integer;
                                                 out ACanSet: Boolean): HRESULT;

begin

  ALevel := 0;
  ACanSet := False;
  Result := E_NOTIMPL;
end;


function TUnavailableVolumeConnection.SetVolume(const ALevel: Integer): HRESULT;

begin

  Result := E_NOTIMPL;
end;


procedure TUnavailableVolumeConnection.Disconnect();

begin

end;


constructor TPlaylistReceiverVolume.Create(const AConnection: IPlaylistVolumeConnection);

begin

  inherited Create(True);
  FLock := TCriticalSection.Create();
  FWake := TEvent.Create(nil,
                         False,
                         False,
                         '');
  FSettings.Reset();
  FInjected := AConnection;
end;


destructor TPlaylistReceiverVolume.Destroy();

begin

  Terminate();
  FWake.SetEvent();
  if Suspended then
    Start();
  WaitFor();
  FWake.Free();
  FLock.Free();
  inherited Destroy();
end;


procedure TPlaylistReceiverVolume.Configure(const ASettings: TPlaylistOutputSettings);

begin

  FLock.Acquire();
  try
    FSettings := ASettings;
    Inc(FGeneration);
    FPending := False;
    FConfirmPending := False;
    FState.Available := False;
    FState.CanSet := False;
    FState.Level := 0;
    FState.ErrorCode := S_FALSE;
  finally
    FLock.Release();
  end;
  FWake.SetEvent();
end;


function TPlaylistReceiverVolume.Snapshot(): TPlaylistReceiverVolumeState;

begin

  FLock.Acquire();
  try
    Result := FState;
  finally
    FLock.Release();
  end;
end;


function TPlaylistReceiverVolume.SetVolume(const ALevel: Integer): Boolean;

begin

  FLock.Acquire();
  try
    Result := FState.Available and FState.CanSet and (ALevel >= 0) and (ALevel <= 100);
    if Result then
      begin

        FLevel := ALevel;
        FState.Level := ALevel;
        FPending := True;
        FConfirmPending := True;
        FLastChange := GetTickCount();
        Inc(FCommandSerial);
      end;
  finally
    FLock.Release();
  end;
  if Result then
    FWake.SetEvent();
end;


procedure TPlaylistReceiverVolume.Execute();
var
  Connection: IPlaylistVolumeConnection;
  Settings: TPlaylistOutputSettings;
  Generation, Applied, Command: Cardinal;
  Connected, Pending, CanSet: Boolean;
  Level, Requested: Integer;
  Hr: HRESULT;
  WaitMs, Elapsed: Cardinal;

begin

  Applied := High(Cardinal);
  Connected := False;
  try
    while not Terminated do
      begin

        WaitMs := 0;
        FLock.Acquire();
        try
          Settings := FSettings;
          Generation := FGeneration;
          Command := FCommandSerial;
          Pending := FPending;
          Requested := FLevel;
          if Pending then
            begin

              // Like RDJPro, coalesce rapid trackbar changes before sending.
              Elapsed := GetTickCount() - FLastChange;
              if Elapsed < 150 then
                WaitMs := 150 - Elapsed
              else
                FPending := False;
            end;
        finally
          FLock.Release();
        end;
        if WaitMs > 0 then
          begin

            FWake.WaitFor(WaitMs);
            Continue;
          end;
        WaitMs := 1000;
        Hr := E_UNEXPECTED;
        Level := 0;
        CanSet := False;
        try
          if Generation <> Applied then
            begin

              if Assigned(Connection) then
                Connection.Disconnect();
              Connection := nil;
              Connected := False;
              Applied := Generation;
              if Settings.Kind <> pokNone then
                if Assigned(FInjected) then
                  Connection := FInjected
                else if Settings.Kind = pokCast then
                  Connection := TCastVolumeConnection.Create()
                else
                  Connection := THeosVolumeConnection.Create();
            end;
          if Assigned(Connection) and
            (((Settings.Kind = pokCast) and (Trim(Settings.CastHost) <> '')) or
            ((Settings.Kind = pokHeos) and (Trim(Settings.HeosHost) <> '') and (Settings.HeosPlayerId <> 0))) then
            begin

              Hr := S_OK;
              if not Connected then
                begin

                  Hr := Connection.Connect(Settings);
                  Connected := Hr = S_OK;
                end;
              if (Hr = S_OK) and Pending then
                Hr := Connection.SetVolume(Requested);
              if Hr = S_OK then
                Hr := Connection.ReadVolume(Level,
                                            CanSet);
              if Hr <> S_OK then
                begin

                  Connection.Disconnect();
                  Connected := False;
                  WaitMs := 1000;
                end;
            end;
        except
          Hr := E_FAIL;
          Connected := False;
          WaitMs := 1000;
          if Assigned(Connection) then
            Connection.Disconnect();
        end;
        FLock.Acquire();
        try
          if (FGeneration = Generation) and (FCommandSerial = Command) then
            begin

              FState.ErrorCode := Hr;
              FState.Available := (Hr = S_OK) and (Level >= 0) and (Level <= 100);
              FState.CanSet := FState.Available and CanSet;
              // A successful write can be followed by an older status reply.
              // Keep the requested position until confirmed, with a bounded
              // grace period if the receiver rejects or rounds the request.
              if FConfirmPending and
                ((Hr <> S_OK) or not CanSet or (Abs(Level - FLevel) <= 1) or
                (GetTickCount() - FLastChange >= 3000)) then
                FConfirmPending := False;
              if not FConfirmPending then
                FState.Level := Level;
            end;
        finally
          FLock.Release();
        end;
        if not Terminated then
          FWake.WaitFor(WaitMs);
      end;
  finally
    if Assigned(Connection) then
      Connection.Disconnect();
    Connection := nil;
  end;
end;

end.
