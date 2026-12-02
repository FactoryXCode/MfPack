// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistCastDiscovery.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Cancellable Cast discovery with saved-receiver wake recovery.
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
unit MfPlaylistCastDiscovery;

{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses

  {WinApi}
  WinApi.Windows,
  {System}
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  {Cast}
  MfCastTypes,
  MfCastInterfaces;

type

  IPlaylistCastDiscoveryWake = interface
    ['{BC4DA898-C147-44EF-B491-1F8855EBE6F0}']
    // S_FALSE means no known hardware address; normal discovery still runs.
    function Wake(const ADevice: TMfCastDevice): HRESULT;
  end;

  TPlaylistCastSearch = class(TThread)

  private
    FDiscovery: IMfCastDiscovery;
    FWake: IPlaylistCastDiscoveryWake;
    FTarget: TMfCastDevice;
    FRecoveryMs: Cardinal;
    FLock: TCriticalSection;
    FStatus: string;
    FResult: HRESULT;
    FDone: Boolean;

    procedure SetStatus(const AText: string);
    function TargetFound(): Boolean;

  protected

    procedure Execute(); override;

  public

    constructor Create(const ATarget: TMfCastDevice;
                       const ADiscovery: IMfCastDiscovery = nil;
                       const AWake: IPlaylistCastDiscoveryWake = nil;
                       const ARecoveryMs: Cardinal = 75000);
    destructor Destroy(); override;

    procedure Cancel();
    function Snapshot(out ADevices: TMfCastDeviceArray;
                      out AStatus: string;
                      out ADone: Boolean): HRESULT;
  end;


implementation

uses
  {WinApi}
  WinApi.WinSock,
  {MediaFoundationApi}
  WinApi.MediaFoundationApi.MfUtils,
  {Cast}
  MfCastDiscovery,
  MfCastWakeOnLan;

type
  TPlaylistCastWake = class(TInterfacedObject,
                            IPlaylistCastDiscoveryWake)

    function Wake(const ADevice: TMfCastDevice): HRESULT;
  end;


function TPlaylistCastWake.Wake(const ADevice: TMfCastDevice): HRESULT;
var
  Target: TMfCastWakeTarget;
  Wsa: TWSAData;

begin

  Result := S_FALSE;

  if WSAStartup($0202, Wsa) <> 0 then
    Exit(E_FAIL);

  try
    if MfCastGetWakeTarget(ADevice, Target) then
      Result := MfCastSendWakeOnLan(Target);

  finally
    WSACleanup();
  end;
end;


constructor TPlaylistCastSearch.Create(const ATarget: TMfCastDevice;
                                       const ADiscovery: IMfCastDiscovery;
                                       const AWake: IPlaylistCastDiscoveryWake;
                                       const ARecoveryMs: Cardinal);

begin

  inherited Create(True);

  FLock := TCriticalSection.Create();
  FTarget := ATarget;
  FRecoveryMs := ARecoveryMs;
  FResult := S_OK;
  FDiscovery := ADiscovery;

  if not Assigned(FDiscovery) then
    FDiscovery := TMfCastMdnsDiscovery.Create();

  FWake := AWake;

  if not Assigned(FWake) then
    FWake := TPlaylistCastWake.Create();

  FStatus := 'Searching for Cast receivers...';
end;


destructor TPlaylistCastSearch.Destroy();

begin

  Cancel();

  if Suspended then
    Start();

  WaitFor();
  FWake := nil;
  FDiscovery := nil;
  FLock.Free();

  inherited Destroy();
end;


procedure TPlaylistCastSearch.Cancel();

begin

  Terminate();

  if Assigned(FDiscovery) then
    FDiscovery.Stop();
end;


procedure TPlaylistCastSearch.SetStatus(const AText: string);

begin

  FLock.Acquire();

  try
    FStatus := AText;

  finally
    FLock.Release();
  end;
end;


function TPlaylistCastSearch.Snapshot(out ADevices: TMfCastDeviceArray;
                                      out AStatus: string;
                                      out ADone: Boolean): HRESULT;

begin

  FDiscovery.GetDevices(ADevices);
  FLock.Acquire();

  try
    AStatus := FStatus;
    ADone := FDone;
    Result := FResult;

  finally
    FLock.Release();
  end;
end;


function TPlaylistCastSearch.TargetFound(): Boolean;
var
  Devices: TMfCastDeviceArray;
  I: Integer;
  Match: Boolean;

begin

  Result := False;
  FDiscovery.GetDevices(Devices);

  for I := 0 to High(Devices) do
    begin

      if (FTarget.Id <> '') then
        Match := SameText(Devices[I].Id,
                          FTarget.Id)
      else
        Match := (FTarget.Address <> '') and SameText(Devices[I].Address,
                                                      FTarget.Address) and
          ((FTarget.Port = 0) or (Devices[I].Port = FTarget.Port));

      if Match and (Devices[I].Address <> '') and (Devices[I].Port <> 0) then
        Exit(True);
    end;
end;


procedure TPlaylistCastSearch.Execute();
var
  Settings: TMfCastSettings;
  Started, Elapsed, Remaining: UInt64;
  Hr: HRESULT;
  WakeResult: HRESULT;
  First: Boolean;

begin

  Hr := S_OK;
  WakeResult := S_FALSE;
  First := True;

  try
    try
      if Terminated then
        Exit;

      if Trim(FTarget.Address) <> '' then
        WakeResult := FWake.Wake(FTarget);

      if WakeResult = S_OK then
        SetStatus('Wake-on-LAN sent; searching for the saved receiver and other Cast devices...');

      Started := GetTickCount64();

      repeat
        if Terminated then
          Break;

        Settings := TMfCastSettings.CreateDefault();

        // Each individual scan stays short so closing the dialog cancels it.
        // Allow a slow TV to finish waking while retaining late announcements.
        if (WakeResult = S_OK) then
          begin

            Elapsed := GetTickCount64() - Started;

            if (not First) and (Elapsed >= FRecoveryMs) then
              Break;

            if (Elapsed < FRecoveryMs) then
              Remaining := FRecoveryMs - Elapsed
            else
              Remaining := 1;

            if (Remaining < Settings.Discovery.QueryTimeoutMs) then
              begin

                Settings.Discovery.QueryTimeoutMs := Cardinal(Remaining);
                Settings.Discovery.ResponseWindowMs := Cardinal(Remaining);
              end;
          end;

        FDiscovery.Stop();

        Hr := FDiscovery.Configure(Settings.Protocol,
                                   Settings.Discovery);

        if Failed(Hr) then
          Break;

        if Terminated then
          Break;

        // Ordinary browsing retains responses queued between scan windows.
        // Targeted discovery drains those packets for a freshness check.
        Hr := FDiscovery.Start();
        First := False;

        if Failed(Hr) or Terminated or TargetFound() or (WakeResult <> S_OK) then
          Break;

      until GetTickCount64() - Started >= FRecoveryMs;

      if Terminated then
        begin

          Hr := E_ABORT;
          SetStatus('Search cancelled.');
        end
      else
        if Failed(Hr) then
          SetStatus(Format('Discovery failed ($%.8x). You can enter the address manually.',
                           [DWORD(Hr)]))
        else
          if (WakeResult = S_OK) and not TargetFound() then
            SetStatus('Wake-on-LAN was sent, but the saved receiver did not answer. Other devices remain selectable.')
          else
            if Failed(WakeResult) and not TargetFound() then
              SetStatus(Format('Wake-on-LAN failed ($%.8x); the saved receiver did not answer. Other devices remain selectable.',
                               [DWORD(WakeResult)]))
            else
              if (WakeResult <> S_OK) and (FTarget.Address <> '') and not TargetFound() then
                SetStatus('The saved receiver did not answer; no usable wake address was available. Other devices remain selectable.')
              else
                SetStatus('Search complete. Select a receiver, then choose OK.');

    except
      on E: Exception do
        begin
          Hr := E_FAIL;
          SetStatus('Discovery failed: ' + E.Message);
        end;
    end;

  finally
    FDiscovery.Stop();
    FLock.Acquire();

    try
      FResult := Hr;
      FDone := True;
    finally
      FLock.Release();
    end;
  end;
end;

end.
