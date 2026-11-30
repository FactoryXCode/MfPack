// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistOutputSettings.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Output and GUI preferences stored beside the executable.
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
unit MfPlaylistOutputSettings;
{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  SysUtils,
  IniFiles;
{$ELSE}
  System.SysUtils,
  System.IniFiles;
{$ENDIF}
type
  TPlaylistOutputKind = (pokNone,
                         pokCast,
                         pokHeos);

  TPlaylistOutputSettings = record
    Kind: TPlaylistOutputKind;
    ShowLog: Boolean;
    LoopPlaylist: Boolean;
    ShufflePlaylist: Boolean;
    CastHost: string;
    CastPort: Word;
    CastName: string;
    CastId: string;
    HeosHost: string;
    HeosPlayerId: Int64;
    HeosLocalAddress: string;
    HeosHttpPort: Word;
    HeosBitrateKbps: Integer;
    procedure Reset();
  end;

function PlaylistSettingsFile(): string;
procedure LoadPlaylistOutputSettings(const AFileName: string;
                                     out ASettings: TPlaylistOutputSettings);
procedure SavePlaylistOutputSettings(const AFileName: string;
                                     const ASettings: TPlaylistOutputSettings);

implementation


function PlaylistSettingsFile(): string;

begin

  Result := ExtractFilePath(ParamStr(0)) + 'MfPlayList2.ini';
end;


procedure TPlaylistOutputSettings.Reset();

begin

  Kind := pokNone;
  ShowLog := True;
  LoopPlaylist := False;
  ShufflePlaylist := False;
  CastHost := '';
  CastPort := 8009;
  CastName := '';
  CastId := '';
  HeosHost := '';
  HeosPlayerId := 0;
  HeosLocalAddress := '';
  HeosHttpPort := 0;
  HeosBitrateKbps := 192;
end;


procedure LoadPlaylistOutputSettings(const AFileName: string;
                                     out ASettings: TPlaylistOutputSettings);
var
  Ini: TMemIniFile;
  Value: Integer;

begin

  ASettings.Reset();
{$IFDEF FPC}
  Ini := TMemIniFile.Create(AFileName);
{$ELSE}
  Ini := TMemIniFile.Create(AFileName,
                            TEncoding.UTF8);
{$ENDIF}
  try
    Value := Ini.ReadInteger('Output',
                             'Mode',
                             0);
    if (Value >= Ord(Low(TPlaylistOutputKind))) and (Value <= Ord(High(TPlaylistOutputKind))) then
      ASettings.Kind := TPlaylistOutputKind(Value);
    ASettings.ShowLog := Ini.ReadBool('GUI',
                                      'ShowLog',
                                      True);
    ASettings.LoopPlaylist := Ini.ReadBool('Playback',
                                           'Loop',
                                           False);
    ASettings.ShufflePlaylist := Ini.ReadBool('Playback',
                                              'Shuffle',
                                              False);
    ASettings.CastHost := Ini.ReadString('Cast',
                                         'Host',
                                         '');
    ASettings.CastName := Ini.ReadString('Cast',
                                         'Name',
                                         '');
    ASettings.CastId := Ini.ReadString('Cast',
                                       'Id',
                                       '');
    Value := Ini.ReadInteger('Cast',
                             'Port',
                             8009);
    if (Value > 0) and (Value <= 65535) then
      ASettings.CastPort := Value;
    ASettings.HeosHost := Ini.ReadString('HEOS',
                                         'Host',
                                         '');
    ASettings.HeosPlayerId := StrToInt64Def(Ini.ReadString('HEOS',
                                                           'PlayerId',
                                                           '0'),
                                            0);
    ASettings.HeosLocalAddress := Ini.ReadString('HEOS',
                                                 'LocalAddress',
                                                 '');
    Value := Ini.ReadInteger('HEOS',
                             'HttpPort',
                             0);
    if (Value >= 0) and (Value <= 65535) then
      ASettings.HeosHttpPort := Value;
    Value := Ini.ReadInteger('HEOS',
                             'BitrateKbps',
                             192);
    if Value in [96, 128, 160, 192] then
      ASettings.HeosBitrateKbps := Value;
  finally
    Ini.Free();
  end;
end;


procedure SavePlaylistOutputSettings(const AFileName: string;
                                     const ASettings: TPlaylistOutputSettings);
var
  Ini: TMemIniFile;

begin

{$IFDEF FPC}
  Ini := TMemIniFile.Create(AFileName);
{$ELSE}
  Ini := TMemIniFile.Create(AFileName,
                            TEncoding.UTF8);
{$ENDIF}
  try
    Ini.WriteInteger('Output',
                     'Mode',
                     Ord(ASettings.Kind));
    Ini.WriteBool('GUI',
                  'ShowLog',
                  ASettings.ShowLog);
    Ini.WriteBool('Playback',
                  'Loop',
                  ASettings.LoopPlaylist);
    Ini.WriteBool('Playback',
                  'Shuffle',
                  ASettings.ShufflePlaylist);
    Ini.WriteString('Cast',
                    'Host',
                    ASettings.CastHost);
    Ini.WriteInteger('Cast',
                     'Port',
                     ASettings.CastPort);
    Ini.WriteString('Cast',
                    'Name',
                    ASettings.CastName);
    Ini.WriteString('Cast',
                    'Id',
                    ASettings.CastId);
    Ini.WriteString('HEOS',
                    'Host',
                    ASettings.HeosHost);
    Ini.WriteString('HEOS',
                    'PlayerId',
                    IntToStr(ASettings.HeosPlayerId));
    Ini.WriteString('HEOS',
                    'LocalAddress',
                    ASettings.HeosLocalAddress);
    Ini.WriteInteger('HEOS',
                     'HttpPort',
                     ASettings.HeosHttpPort);
    Ini.WriteInteger('HEOS',
                     'BitrateKbps',
                     ASettings.HeosBitrateKbps);
    Ini.UpdateFile();
  finally
    Ini.Free();
  end;
end;

end.
