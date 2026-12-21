// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfLWFileBrowserFileControls.pas
// Kind: Pascal Unit
// Release date: 18-11-2022
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: File-list control for cached network directory snapshots.
//
// Organisation: FactoryX
// Initiator(s): Tony Kalf
// Contributor(s): Tony (maXcomX), Carmen (carmenh)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 15/11/2026 All                 Eels release  SDK 10.0.28000.2705 (Windows 11)
// 02/11/2026 Carmen              Changed default disk names, to user disk names.
//------------------------------------------------------------------------------
//
// Remarks: Requires Windows 10 (2H20) or later.
//
// Related objects: -
// Related projects: MfPackX410
//
// Compiler version: 23 up to 35
// SDK version: 10.0.28000.2705
//
// Todo: -
//
//==============================================================================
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
unit MfLWFileBrowserFileControls;

interface

uses
  {WinApi}
  WinApi.Windows,
  {System}
  System.SysUtils,
  System.Classes,
  System.Masks,
  {Vcl}
  {$WARN UNIT_PLATFORM OFF}
  Vcl.FileCtrl;
  {$WARN UNIT_PLATFORM ON}

type

  TMfLWRemoteFileListBox = class(TFileListBox)
  private

    FSnapshot: TStringList;
    FSnapshotMode: Boolean;

    procedure RenderSnapshot();

  protected

    procedure ReadFileNames(); override;

  public

    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;

    procedure LoadSnapshot(const ADirectory: string;
                              AFiles: TStrings);

    procedure LoadLocalDirectory(const ADirectory: string);
    function SnapshotContains(const AName: string): Boolean;

    property SnapshotMode: Boolean read FSnapshotMode;
  end;


implementation

uses
  {Application}
  MfLWFileBrowserRemote;


constructor TMfLWRemoteFileListBox.Create(AOwner: TComponent);
begin

  FSnapshot := TStringList.Create();
  FSnapshot.CaseSensitive := False;
  FSnapshotMode := True;

  inherited Create(AOwner);

  FSnapshotMode := MfLWIsRemotePath(Directory);
end;


destructor TMfLWRemoteFileListBox.Destroy();
begin

  FreeAndNil(FSnapshot);

  inherited Destroy();
end;


function TMfLWRemoteFileListBox.SnapshotContains(const AName: string): Boolean;
begin

  Result := Assigned(FSnapshot) and (FSnapshot.IndexOf(AName) >= 0);
end;


procedure TMfLWRemoteFileListBox.LoadSnapshot(const ADirectory: string;
                                                 AFiles: TStrings);
begin

  FSnapshotMode := True;
  FSnapshot.Clear();

  if Assigned(AFiles) then
    FSnapshot.Assign(AFiles);

  FDirectory := IncludeTrailingPathDelimiter(ADirectory);
  RenderSnapshot();
end;


procedure TMfLWRemoteFileListBox.LoadLocalDirectory(const ADirectory: string);
begin

  FSnapshotMode := False;
  FSnapshot.Clear();
  FDirectory := IncludeTrailingPathDelimiter(ADirectory);

  inherited ReadFileNames();
end;


procedure TMfLWRemoteFileListBox.ReadFileNames();
begin

  if FSnapshotMode then
    RenderSnapshot()
  else
    inherited ReadFileNames();
end;


procedure TMfLWRemoteFileListBox.RenderSnapshot();
var
  Masks: TStringList;
  I: Integer;
  M: Integer;
  Pattern: string;
  Name: string;
  Attributes: NativeUInt;

begin

  if not Assigned(FSnapshot) then
    Exit;

  Masks := TStringList.Create();
  Items.BeginUpdate();

  try
    Masks.StrictDelimiter := True;
    Masks.Delimiter := ';';
    Masks.DelimitedText := Mask;

    if (Masks.Count = 0) then
      Masks.Add('*');

    Items.Clear();

    for I := 0 to FSnapshot.Count - 1 do
      begin

        Name := FSnapshot[I];
        Attributes := NativeUInt(FSnapshot.Objects[I]);

        if ((Attributes and FILE_ATTRIBUTE_HIDDEN) <> 0) and not (ftHidden in FileType) then
          Continue;

        if ((Attributes and FILE_ATTRIBUTE_SYSTEM) <> 0) and not (ftSystem in FileType) then
          Continue;

        for M := 0 to Masks.Count - 1 do
          begin

            Pattern := Masks[M];

            if (Pattern = '*.*') or (Pattern = '') then
              Pattern := '*';

            if MatchesMask(Name,
                           Pattern) then
              begin

                Items.AddObject(Name,
                                   UnknownBMP);
                Break;
              end;
          end;
      end;

    ItemIndex := -1;

  finally
    Items.EndUpdate();
    Masks.Free();
  end;
  Change();
end;


initialization
  RegisterClass(TMfLWRemoteFileListBox);

finalization
  UnRegisterClass(TMfLWRemoteFileListBox);

end.
