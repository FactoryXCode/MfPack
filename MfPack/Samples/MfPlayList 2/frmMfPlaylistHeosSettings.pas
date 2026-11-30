// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: frmMfPlaylistHeosSettings.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: HEOS discovery, player selection and audio-stream settings dialog.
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
unit frmMfPlaylistHeosSettings;
{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  SysUtils,
  Classes,
  Controls,
  Forms,
  StdCtrls,
  ExtCtrls,
  Heos.Fpc.JSON,
{$ELSE}
  System.SysUtils,
  System.Classes,
  System.JSON,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
{$ENDIF}
  Heos.Cli,
  Heos.Commands,
  Heos.Discovery,
  Heos.Sockets,
  MfPlaylistOutputSettings;

type
  TPlaylistHeosSettingsDialog = class(TForm)
    lblDevices: TLabel;
    lblHost: TLabel;
    lblPlayer: TLabel;
    lblPlayerId: TLabel;
    lblAddress: TLabel;
    lblPort: TLabel;
    lblBitrate: TLabel;
    lblStatus: TLabel;
    lstReceivers: TListBox;
    cbxPlayers: TComboBox;
    edtHost: TEdit;
    edtPlayerId: TEdit;
    edtAddress: TEdit;
    edtPort: TEdit;
    cbxBitrate: TComboBox;
    btnDiscover: TButton;
    btnLoadPlayers: TButton;
    btnOK: TButton;
    btnCancel: TButton;
    tmrPoll: TTimer;

    procedure DiscoverClick(Sender: TObject);
    procedure LoadPlayersClick(Sender: TObject);
    procedure Poll(Sender: TObject);
    procedure DeviceClick(Sender: TObject);
    procedure PlayerClick(Sender: TObject);
    procedure SaveClick(Sender: TObject);

  private
    FDiscovery: THeosDiscovery;
    FDevices: TArray<THeosDevice>;
    FClient: THeosClient;
    FPlayerIds: array of Int64;

    procedure Reply(Sender: TObject;
                    AMessage: THeosMessage);

  public

    destructor Destroy(); override;

    function Execute(var ASettings: TPlaylistOutputSettings): Boolean;
  end;

implementation

{$IFDEF FPC}
{$R *.lfm}
{$ELSE}
{$R *.dfm}

{$ENDIF}


destructor TPlaylistHeosSettingsDialog.Destroy();

begin

  if Assigned(tmrPoll) then
    tmrPoll.Enabled := False;

  if Assigned(FDiscovery) then
    begin
      FDiscovery.Terminate();
      FDiscovery.WaitFor();
      FDiscovery.Free();
    end;

  FClient.Free();

  inherited Destroy();
end;


procedure TPlaylistHeosSettingsDialog.DiscoverClick(Sender: TObject);

begin

  if Assigned(FDiscovery) then
    Exit;

  FDiscovery := THeosDiscovery.Create();
  FDiscovery.Start();
  lblStatus.Caption := 'Searching for HEOS devices...';
end;


procedure TPlaylistHeosSettingsDialog.DeviceClick(Sender: TObject);
var
  I: Integer;

begin

  I := lstReceivers.ItemIndex;

  if (I >= 0) and (I < Length(FDevices)) then
    edtHost.Text := FDevices[I].Address;
end;


procedure TPlaylistHeosSettingsDialog.LoadPlayersClick(Sender: TObject);

begin

  if not IPv4Valid(Trim(edtHost.Text)) then
    begin
      lblStatus.Caption := 'Enter a valid receiver IPv4 address.';
      Exit;
    end;

  FreeAndNil(FClient);
  cbxPlayers.Clear();
  SetLength(FPlayerIds,
            0);
  FClient := THeosClient.Create(Trim(edtHost.Text));
  FClient.OnReply := Reply;
  FClient.OnError := Reply;
  FClient.Enqueue(THeosCommands.GetPlayers());
  lblStatus.Caption := 'Loading HEOS players...';
end;


procedure TPlaylistHeosSettingsDialog.PlayerClick(Sender: TObject);
var
  I: Integer;

begin

  I := cbxPlayers.ItemIndex;
  if (I >= 0) and (I < Length(FPlayerIds)) then
    edtPlayerId.Text := IntToStr(FPlayerIds[I]);
end;


procedure TPlaylistHeosSettingsDialog.Reply(Sender: TObject;
                                            AMessage: THeosMessage);
var
  Items: TJSONArray;
  Item: TJSONObject;
  Value: TJSONValue;
  I: Integer;
  Index: Integer;
  Id: Int64;
  Name: string;

begin

  if not AMessage.Success then
    begin
      if AMessage.LocalError <> '' then
        lblStatus.Caption := AMessage.LocalError
      else
        lblStatus.Caption := AMessage.ErrorText;
      Exit;
    end;

  if (AMessage.Command <> 'player/get_players') or not (AMessage.Payload is TJSONArray) then
    Exit;

  Items := TJSONArray(AMessage.Payload);
  cbxPlayers.Clear();
  SetLength(FPlayerIds,
            0);
  for I := 0 to Items.Count - 1 do
    begin
      if not (Items.Items[I] is TJSONObject) then
        Continue;

      Item := TJSONObject(Items.Items[I]);
      Value := Item.GetValue('pid');

      if not Assigned(Value) then
        Continue;

      Id := StrToInt64Def(Value.Value,
                          0);
      if (Id = 0) then
        Continue;

      Value := Item.GetValue('name');

      if Assigned(Value) then
        Name := Value.Value
      else
        Name := IntToStr(Id);

      Index := cbxPlayers.Items.Add(Name + ' (' + IntToStr(Id) + ')');

      SetLength(FPlayerIds,
                Index + 1);

      FPlayerIds[Index] := Id;
    end;

  if (cbxPlayers.Items.Count > 0) then
    begin
      cbxPlayers.ItemIndex := 0;
      PlayerClick(nil);
      lblStatus.Caption := 'Choose a player, then OK.';
    end
  else
    lblStatus.Caption := 'The receiver returned no HEOS players.';
end;


procedure TPlaylistHeosSettingsDialog.Poll(Sender: TObject);
var
  I: Integer;

begin

  if Assigned(FDiscovery) and FDiscovery.Finished then
    begin
      FDevices := Copy(FDiscovery.Devices);
      lstReceivers.Clear();

      for I := 0 to Length(FDevices) - 1 do
        lstReceivers.Items.Add(FDevices[I].Name + ' (' + FDevices[I].Address + ')');

      if (lstReceivers.Count > 0) then
        lblStatus.Caption := 'Select a device and click Load players.'
      else
        if (FDiscovery.ErrorText <> '') then
          lblStatus.Caption := FDiscovery.ErrorText
        else
          lblStatus.Caption := 'No HEOS devices replied. You can enter the address manually.';

      FreeAndNil(FDiscovery);
    end;

  if Assigned(FClient) then
    FClient.Dispatch();
end;


procedure TPlaylistHeosSettingsDialog.SaveClick(Sender: TObject);
var
  Id: Int64;
  Port: Integer;

begin

  Port := StrToIntDef(Trim(edtPort.Text),
                      -1);
  if not IPv4Valid(Trim(edtHost.Text)) or not TryStrToInt64(Trim(edtPlayerId.Text), Id) or (Id = 0) then
    begin
      lblStatus.Caption := 'Choose a receiver and player, or enter its IPv4 address and player ID.';
      Exit;
    end;

  if (Trim(edtAddress.Text) <> '') and not IPv4Valid(Trim(edtAddress.Text)) then
    begin
      lblStatus.Caption := 'Enter a valid PC IPv4 address or leave it blank for automatic selection.';
      Exit;
    end;

  if (Port < 0) or (Port > 65535) or (cbxBitrate.ItemIndex < 0) then
    begin
      lblStatus.Caption := 'Choose an AAC bitrate and an HTTP port from 0 to 65535.';
      Exit;
    end;

  ModalResult := mrOk;
end;


function TPlaylistHeosSettingsDialog.Execute(var ASettings: TPlaylistOutputSettings): Boolean;

begin

  edtHost.Text := ASettings.HeosHost;
  edtPlayerId.Text := IntToStr(ASettings.HeosPlayerId);
  edtAddress.Text := ASettings.HeosLocalAddress;
  edtPort.Text := IntToStr(ASettings.HeosHttpPort);
  cbxBitrate.ItemIndex := cbxBitrate.Items.IndexOf(IntToStr(ASettings.HeosBitrateKbps));
  Result := ShowModal() = mrOk;

  if Result then
    begin
      ASettings.HeosHost := Trim(edtHost.Text);
      ASettings.HeosPlayerId := StrToInt64(edtPlayerId.Text);
      ASettings.HeosLocalAddress := Trim(edtAddress.Text);
      ASettings.HeosHttpPort := StrToInt(edtPort.Text);
      ASettings.HeosBitrateKbps := StrToInt(cbxBitrate.Items[cbxBitrate.ItemIndex]);
    end;
end;

end.
