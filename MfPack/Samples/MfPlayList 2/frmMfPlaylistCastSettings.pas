// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: frmMfPlaylistCastSettings.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Cast receiver discovery and settings dialog.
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
unit frmMfPlaylistCastSettings;

{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  Windows,
  SysUtils,
  Classes,
  Controls,
  Forms,
  StdCtrls,
  ExtCtrls,
{$ELSE}
  {WinApi}
  WinApi.Windows,
  {System}
  System.SysUtils,
  System.Classes,
  {Vcl}
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
{$ENDIF}

  MfCast,
  MfCastTypes,
  MfPlaylistCastDiscovery,
  MfPlaylistOutputSettings;

type
  TPlaylistCastSettingsDialog = class(TForm)
    lblReceiver: TLabel;
    lblHost: TLabel;
    lblPort: TLabel;
    lblName: TLabel;
    lblStatus: TLabel;
    lstReceivers: TListBox;
    edtHost: TEdit;
    edtPort: TEdit;
    edtName: TEdit;
    btnDiscover: TButton;
    btnRenameReceiver: TButton;
    btnOK: TButton;
    btnCancel: TButton;
    tmrPoll: TTimer;

    procedure AddressChanged(Sender: TObject);
    procedure DiscoverClick(Sender: TObject);
    procedure RenameClick(Sender: TObject);
    procedure Poll(Sender: TObject);
    procedure DeviceClick(Sender: TObject);
    procedure SaveClick(Sender: TObject);

  private
    FDiscovery: TMfCast;
    FSearch: TPlaylistCastSearch;
    FDevices: TMfCastDeviceArray;
    FDiscoveredDevices: TMfCastDeviceArray;
    FSelectedId: string;
    FSavedDevice: TMfCastDevice;
    FUpdatingFields: Boolean;
    procedure StopSearch();
    procedure RefreshList(const ADiscovered: TMfCastDeviceArray);
    procedure UpdateRenameButton();

  public
    destructor Destroy(); override;
    function Execute(var ASettings: TPlaylistOutputSettings): Boolean;
  end;


function FindPlaylistCastReceiver(const ADevices: TMfCastDeviceArray;
                                  const AId: string;
                                  const AAddress: string;
                                  const APort: Integer): Integer;
function BuildPlaylistCastReceiverList(const ADiscovered: TMfCastDeviceArray;
                                       const ASaved: TMfCastDevice;
                                       AItems: TStrings;
                                       out ADevices: TMfCastDeviceArray): Integer;

implementation

uses
  dlgCastRename;

{$IFDEF FPC}
{$R *.lfm}
{$ELSE}
{$R *.dfm}

{$ENDIF}


function FindPlaylistCastReceiver(const ADevices: TMfCastDeviceArray;
                                  const AId: string;
                                  const AAddress: string;
                                  const APort: Integer): Integer;
var
  I: Integer;

begin

  Result := -1;
  for I := 0 to High(ADevices) do
    if (AId <> '') and (ADevices[I].Id <> '') then
      begin

        if SameText(ADevices[I].Id, AId) then
          begin

            Result := I;
            Exit;
          end;
      end
    else if SameText(ADevices[I].Address, AAddress) and
      (ADevices[I].Port = APort) then
      begin

        Result := I;
        Exit;
      end;
end;


function BuildPlaylistCastReceiverList(const ADiscovered: TMfCastDeviceArray;
                                       const ASaved: TMfCastDevice;
                                       AItems: TStrings;
                                       out ADevices: TMfCastDeviceArray): Integer;
var
  I: Integer;
  Name: string;

begin

  Result := -1;
  ADevices := Copy(ADiscovered,
                   0,
                   Length(ADiscovered));
  if (Trim(ASaved.Address) <> '') and
    (FindPlaylistCastReceiver(ADevices,
                              ASaved.Id,
                              ASaved.Address,
                              ASaved.Port) < 0) then
    begin

      Result := Length(ADevices);
      SetLength(ADevices,
                Result + 1);
      ADevices[Result] := ASaved;
    end;
  AItems.Clear();
  for I := 0 to High(ADevices) do
    begin

      Name := Trim(ADevices[I].FriendlyName);
      if Name = '' then
        Name := 'Cast receiver';
      Name := Name + ' (' + ADevices[I].Address + ')';
      if I = Result then
        Name := Name + ' [saved; not discovered]';
      AItems.Add(Name);
    end;
end;


destructor TPlaylistCastSettingsDialog.Destroy();

begin

  if Assigned(tmrPoll) then
    tmrPoll.Enabled := False;
  StopSearch();
  FDiscovery.Free();
  inherited Destroy();
end;


procedure TPlaylistCastSettingsDialog.UpdateRenameButton();
var
  Port: Integer;

begin

  btnRenameReceiver.Enabled := not Assigned(FSearch) and (Trim(edtHost.Text) <> '') and
    TryStrToInt(Trim(edtPort.Text),
                Port) and
    (Port > 0) and (Port <= 65535);
end;


procedure TPlaylistCastSettingsDialog.RenameClick(Sender: TObject);
var
  Device: TMfCastDevice;
  Index: Integer;
  WasPolling: Boolean;

begin

  UpdateRenameButton();
  if not btnRenameReceiver.Enabled then
    Exit;
  Index := FindPlaylistCastReceiver(FDevices,
                                    FSelectedId,
                                    Trim(edtHost.Text),
                                    StrToInt(edtPort.Text));
  if Index >= 0 then
    Device := FDevices[Index]
  else
    begin

      Device.Reset();
      Device.Address := Trim(edtHost.Text);
      Device.Port := StrToInt(edtPort.Text);
      Device.Id := FSelectedId;
      Device.FriendlyName := Trim(edtName.Text);
    end;
  if not Assigned(FDiscovery) then
    FDiscovery := TMfCast.Create(False);
  WasPolling := tmrPoll.Enabled;
  tmrPoll.Enabled := False;
  try
    if TCastRenameDialog.ExecuteDialog(Self, FDiscovery, Device) then
      begin

        edtName.Text := Device.FriendlyName;
        FSelectedId := Device.Id;
        Index := FindPlaylistCastReceiver(FDiscoveredDevices,
                                          Device.Id,
                                          Device.Address,
                                          Device.Port);
        if Index >= 0 then
          FDiscoveredDevices[Index] := Device;
        if ((Device.Id <> '') and SameText(FSavedDevice.Id, Device.Id)) or
          ((FSavedDevice.Id = '') and SameText(FSavedDevice.Address,
                                               Device.Address) and
          (FSavedDevice.Port = Device.Port)) then
          FSavedDevice := Device;
        RefreshList(FDiscoveredDevices);
        lblStatus.Caption := 'Receiver name verified. Choose OK to save the settings.';
      end;
  finally
    tmrPoll.Enabled := WasPolling;
  end;
end;


procedure TPlaylistCastSettingsDialog.StopSearch();

begin

  if Assigned(FSearch) then
    begin

      FSearch.Cancel();
      FreeAndNil(FSearch);
    end;
end;


procedure TPlaylistCastSettingsDialog.DiscoverClick(Sender: TObject);
var
  Target: TMfCastDevice;
  Port: Integer;

begin

  if Assigned(FSearch) then
    Exit;
  Target.Reset();
  Target.Address := Trim(edtHost.Text);
  Port := StrToIntDef(edtPort.Text,
                      8009);
  if (Port < 1) or (Port > 65535) then
    Port := 8009;
  Target.Port := Port;
  Target.Id := FSelectedId;
  if (Target.Id = '') and SameText(Target.Address, FSavedDevice.Address) and (Target.Port = FSavedDevice.Port) then
    Target.Id := FSavedDevice.Id;
  Target.FriendlyName := Trim(edtName.Text);
  try
    FSearch := TPlaylistCastSearch.Create(Target);
    btnDiscover.Enabled := False;
    UpdateRenameButton();
    lblStatus.Caption := 'Searching for Cast receivers and waking the saved receiver when possible...';
    tmrPoll.Enabled := True;
    FSearch.Start();
  except
    on E: Exception do
      begin

        StopSearch();
        btnDiscover.Enabled := True;
        UpdateRenameButton();
        lblStatus.Caption := E.Message;
      end;
  end;
end;


procedure TPlaylistCastSettingsDialog.RefreshList(const ADiscovered: TMfCastDeviceArray);
var
  Items: TStringList;
  Devices: TMfCastDeviceArray;
  Selected: Integer;
  SavedIndex: Integer;

begin

  Items := TStringList.Create();
  try
    SavedIndex := BuildPlaylistCastReceiverList(ADiscovered,
                                                FSavedDevice,
                                                Items,
                                                Devices);
    Selected := FindPlaylistCastReceiver(Devices,
                                         FSelectedId,
                                         Trim(edtHost.Text),
                                         StrToIntDef(edtPort.Text,
                                                     0));
    FDevices := Devices;
    if lstReceivers.Items.Text <> Items.Text then
      lstReceivers.Items.Assign(Items);
    lstReceivers.ItemIndex := Selected;
    // A stable device ID also follows a receiver whose DHCP address changed.
    if (Selected >= 0) and (FSelectedId <> '') then
      DeviceClick(nil);
    if SavedIndex >= 0 then
      lblStatus.Caption := 'The saved receiver did not answer discovery; it can still be selected.'
    else if Length(Devices) > 0 then
      lblStatus.Caption := 'Select a receiver, then choose OK.';
  finally
    Items.Free();
  end;
end;


procedure TPlaylistCastSettingsDialog.AddressChanged(Sender: TObject);

begin

  if FUpdatingFields then
    Exit;
  FSelectedId := '';
  lstReceivers.ItemIndex := -1;
  UpdateRenameButton();
end;


procedure TPlaylistCastSettingsDialog.Poll(Sender: TObject);
var
  Devices: TMfCastDeviceArray;
  Status: string;
  Done: Boolean;

begin

  if not Assigned(FSearch) then
    Exit;
  FSearch.Snapshot(Devices,
                   Status,
                   Done);
  FDiscoveredDevices := Devices;
  RefreshList(FDiscoveredDevices);
  lblStatus.Caption := Status;
  if Done then
    begin

      tmrPoll.Enabled := False;
      FreeAndNil(FSearch);
      btnDiscover.Enabled := True;
      UpdateRenameButton();
    end;
end;


procedure TPlaylistCastSettingsDialog.DeviceClick(Sender: TObject);
var
  I: Integer;

begin

  I := lstReceivers.ItemIndex;
  if (I < 0) or (I >= Length(FDevices)) then
    Exit;
  FUpdatingFields := True;
  try
    edtHost.Text := FDevices[I].Address;
    edtPort.Text := IntToStr(FDevices[I].Port);
    if Sender <> nil then
      edtName.Text := FDevices[I].FriendlyName;
    FSelectedId := FDevices[I].Id;
  finally
    FUpdatingFields := False;
  end;
  UpdateRenameButton();
end;


procedure TPlaylistCastSettingsDialog.SaveClick(Sender: TObject);
var
  Port: Integer;

begin

  Port := StrToIntDef(Trim(edtPort.Text),
                      0);
  if (Trim(edtHost.Text) = '') or (Port <= 0) or (Port > 65535) then
    begin

      lblStatus.Caption := 'Enter a receiver address and a port from 1 to 65535.';
      Exit;
    end;
  ModalResult := mrOk;
end;


function TPlaylistCastSettingsDialog.Execute(var ASettings: TPlaylistOutputSettings): Boolean;

begin

  tmrPoll.Enabled := False;
  StopSearch();
  btnDiscover.Enabled := True;
  FSavedDevice.Reset();
  FSavedDevice.Address := Trim(ASettings.CastHost);
  FSavedDevice.Port := ASettings.CastPort;
  FSavedDevice.FriendlyName := ASettings.CastName;
  FSavedDevice.Id := ASettings.CastId;
  FUpdatingFields := True;
  try
    edtHost.Text := ASettings.CastHost;
    edtPort.Text := IntToStr(ASettings.CastPort);
    edtName.Text := ASettings.CastName;
    FSelectedId := ASettings.CastId;
  finally
    FUpdatingFields := False;
  end;
  SetLength(FDiscoveredDevices,
            0);
  RefreshList(FDiscoveredDevices);
  UpdateRenameButton();
  Result := ShowModal() = mrOk;
  tmrPoll.Enabled := False;
  StopSearch();
  if Result then
    begin

      ASettings.CastHost := Trim(edtHost.Text);
      ASettings.CastPort := StrToInt(Trim(edtPort.Text));
      ASettings.CastName := Trim(edtName.Text);
      ASettings.CastId := FSelectedId;
    end;
end;

end.
