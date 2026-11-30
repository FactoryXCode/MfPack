// FactoryX
//
// Copyright: � FactoryX. All rights reserved.
//
// Project: MfPack - Shared
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistFile.pas
// Kind: Pascal / Delphi unit
// Release date: 26-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
// Description: UTF-8 M3U8 persistence for ordered local media paths.
//
// Organisation: FactoryX
// Initiator(s): Tony (maXcomX)
// Contributor(s): Tony Kalf (maXcomX), Carmen (Carmenh)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 15/11/2026 All                 Eels release  SDK 10.0.28000.2705 (Windows 11)
//------------------------------------------------------------------------------
//
// Remarks: Requires Windows 10 or later.
//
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
// Source: https://learn.microsoft.com/en-us/windows/win32/medfound/sequencer-source-example-code
//
// Copyright (c) Microsoft Corporation. All rights reserved.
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
unit MfPlaylistFile;

{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  Windows,
  SysUtils,
  Classes;
{$ELSE}
  Winapi.Windows,
  System.SysUtils,
  System.Classes;
{$ENDIF}

type
  TPlaylistRowMap = array of Integer;

// Expands playlist references for playback while retaining their visible parent row.
procedure ExpandPlaylistEntries(const AEntries: TStrings;
                                const AMedia: TStrings;
                                var ARows: TPlaylistRowMap);

// Builds a playback order without changing the saved list; inserted playlists stay together.
procedure PreparePlaylistPlayback(const AEntries: TStrings;
                                  const AShuffle: Boolean;
                                  const AMedia: TStrings;
                                  var ARows: TPlaylistRowMap);

// Reorders upcoming media as visible-row groups; finishes an active inserted playlist first.
procedure ArrangeUpcomingPlayback(const AFiles: TStrings;
                                  const ARows: TPlaylistRowMap;
                                  const ACurrentRow: Integer;
                                  const AShuffle: Boolean;
                                  const AOrdered: TStrings;
                                  var AOrderedRows: TPlaylistRowMap);

function PlaylistStorageDirectory(const AExecutable: string): string;

// Load changes AFiles only after the whole document has been read successfully.
procedure LoadM3u8(const AFileName: string;
                   const AFiles: TStrings);

// Save replaces the destination atomically after writing a temporary sibling.
procedure SaveM3u8(const AFileName: string;
                   const AFiles: TStrings);

implementation


procedure ExpandPlaylistEntries(const AEntries: TStrings;
                                const AMedia: TStrings;
                                var ARows: TPlaylistRowMap);
var
  Media: TStringList;
  Stack: TStringList;
  Rows: TPlaylistRowMap;
  I: Integer;


  procedure ExpandEntry(const AFileName: string;
                        const ARow: Integer);
  var
    FileName: string;
    Entries: TStringList;
    J: Integer;
    Index: Integer;

  begin

    FileName := ExpandFileName(AFileName);
    if not FileExists(FileName) then
      raise EConvertError.Create('Media or playlist not found: ' + FileName);
    if not SameText(ExtractFileExt(FileName), '.m3u8') then
      begin

        Index := Media.Add(FileName);
        SetLength(Rows,
                  Index + 1);
        Rows[Index] := ARow;
        Exit;
      end;
    if Stack.IndexOf(FileName) >= 0 then
      raise EConvertError.Create('Circular playlist reference: ' + FileName);
    if Stack.Count >= 32 then
      raise EConvertError.Create('Playlist nesting exceeds 32 levels: ' + FileName);
    Entries := TStringList.Create();
    Stack.Add(FileName);
    try
      LoadM3u8(FileName,
               Entries);
      if Entries.Count = 0 then
        raise EConvertError.Create('The inserted playlist is empty: ' + FileName);
      for J := 0 to Entries.Count - 1 do
        ExpandEntry(Entries[J],
                    ARow);
    finally
      Stack.Delete(Stack.Count - 1);
      Entries.Free();
    end;
  end;

begin

  Media := TStringList.Create();
  Stack := TStringList.Create();
  try
    Stack.CaseSensitive := False;
    for I := 0 to AEntries.Count - 1 do
      ExpandEntry(AEntries[I],
                  I);
    AMedia.Assign(Media);
    ARows := Rows;
  finally
    Stack.Free();
    Media.Free();
  end;
end;


procedure PreparePlaylistPlayback(const AEntries: TStrings;
                                  const AShuffle: Boolean;
                                  const AMedia: TStrings;
                                  var ARows: TPlaylistRowMap);
var
  Order: TPlaylistRowMap;
  Rows: TPlaylistRowMap;
  Entries: TStringList;
  I, J, Value: Integer;

begin

  SetLength(Order,
            AEntries.Count);
  for I := 0 to High(Order) do
    Order[I] := I;
  if AShuffle then
    for I := High(Order) downto 1 do
      begin

        J := Random(I + 1);
        Value := Order[I];
        Order[I] := Order[J];
        Order[J] := Value;
      end;
  Entries := TStringList.Create();
  try
    for I := 0 to High(Order) do
      Entries.Add(AEntries[Order[I]]);
    ExpandPlaylistEntries(Entries,
                          AMedia,
                          Rows);
    for I := 0 to High(Rows) do
      Rows[I] := Order[Rows[I]];
    ARows := Rows;
  finally
    Entries.Free();
  end;
end;


procedure ArrangeUpcomingPlayback(const AFiles: TStrings;
                                  const ARows: TPlaylistRowMap;
                                  const ACurrentRow: Integer;
                                  const AShuffle: Boolean;
                                  const AOrdered: TStrings;
                                  var AOrderedRows: TPlaylistRowMap);
var
  Groups, Rows: TPlaylistRowMap;
  Media: TStringList;
  First, I, J, N, Value: Integer;

begin

  if AFiles.Count <> Length(ARows) then
    raise EArgumentException.Create('Playback files and visible rows do not match.');
  Media := TStringList.Create();
  try
    SetLength(Rows,
              Length(ARows));
    First := 0;
    while (First < Length(ARows)) and (ARows[First] = ACurrentRow) do
      begin

        Rows[Media.Add(AFiles[First])] := ARows[First];
        Inc(First);
      end;
    I := First;
    while I < Length(ARows) do
      begin

        N := Length(Groups);
        SetLength(Groups,
                  N + 1);
        Groups[N] := I;
        Value := ARows[I];
        repeat
          Inc(I);
        until (I >= Length(ARows)) or (ARows[I] <> Value);
      end;
    if AShuffle then
      for I := High(Groups) downto 1 do
        begin

          J := Random(I + 1);
          Value := Groups[I];
          Groups[I] := Groups[J];
          Groups[J] := Value;
        end
    else
      for I := 1 to High(Groups) do
        begin

          Value := Groups[I];
          J := I - 1;
          while (J >= 0) and (ARows[Groups[J]] > ARows[Value]) do
            begin

              Groups[J + 1] := Groups[J];
              Dec(J);
            end;
          Groups[J + 1] := Value;
        end;
    for I := 0 to High(Groups) do
      begin

        J := Groups[I];
        Value := ARows[J];
        repeat
          Rows[Media.Add(AFiles[J])] := ARows[J];
          Inc(J);
        until (J >= Length(ARows)) or (ARows[J] <> Value);
      end;
    AOrdered.Assign(Media);
    AOrderedRows := Rows;
  finally
    Media.Free();
  end;
end;


function PlaylistStorageDirectory(const AExecutable: string): string;
var
  Directory: string;
  Parent: string;
  Level: Integer;

begin

  Directory := ExtractFilePath(ExpandFileName(AExecutable));
  Result := IncludeTrailingPathDelimiter(Directory) + 'Playlists';
  // Development outputs share the sample's folder across Debug and Release.
  // A deployed executable without the source files keeps its own Playlists folder.
  for Level := 0 to 4 do
    begin

      if FileExists(IncludeTrailingPathDelimiter(Directory) + 'MfPlayList2.dpr') and
        FileExists(IncludeTrailingPathDelimiter(Directory) + 'frmMfPlaylist.pas') then
        begin

          Result := IncludeTrailingPathDelimiter(Directory) + 'Playlists';
          Exit;
        end;

      Parent := ExtractFileDir(ExcludeTrailingPathDelimiter(Directory));
      if SameText(ExcludeTrailingPathDelimiter(Directory), Parent) then
        Break;
      Directory := Parent;
    end;
end;


function ResolveEntry(const ADirectory,
                      AEntry: string): string;

begin

  if Pos('://', AEntry) > 0 then
    raise EConvertError.Create('This sample supports local media paths, not URLs.');

  if (Length(AEntry) >= 2) and (AEntry[2] = ':') then
    begin

      if (Length(AEntry) < 3) or not CharInSet(AEntry[3], ['\', '/']) then
        raise EConvertError.Create('Drive-relative playlist paths are ambiguous.');
      Result := ExpandFileName(AEntry);
    end
  else if Copy(AEntry, 1, 2) = '\\' then
    Result := ExpandFileName(AEntry)
  else if (AEntry[1] = '\') or (AEntry[1] = '/') then
    Result := ExpandFileName(ExtractFileDrive(ADirectory) + AEntry)
  else
    Result := ExpandFileName(IncludeTrailingPathDelimiter(ADirectory) + AEntry);
end;


procedure LoadM3u8(const AFileName: string;
                   const AFiles: TStrings);
var
  Stream: TFileStream;
  Bytes: UTF8String;
  Text, Line, Directory: string;
  Lines, Entries: TStringList;
  I: Integer;

begin

  Stream := TFileStream.Create(AFileName,
                               fmOpenRead or fmShareDenyWrite);
  try
    if (Stream.Size > MaxInt) then
      raise EReadError.Create('The playlist is too large.');

    SetLength(Bytes,
              Integer(Stream.Size));

    if (Length(Bytes) > 0) then
      Stream.ReadBuffer(Bytes[1],
                        Length(Bytes));
  finally
    Stream.Free();
  end;

  if (Length(Bytes) >= 3) then
    if (Ord(Bytes[1]) = $EF) and (Ord(Bytes[2]) = $BB) and (Ord(Bytes[3]) = $BF) then
      Delete(Bytes,
             1,
             3);

  if (Pos(AnsiChar(#0), Bytes) > 0) then
    raise EConvertError.Create('The playlist contains a null character.');

  Text := UTF8ToString(Bytes);   // Symbol 'UTF8Decode' is deprecated: Use UTF8ToWideString or UTF8ToString

  if (UTF8Encode(Text) <> Bytes) then
    raise EConvertError.Create('The playlist is not valid UTF-8.');

  Lines := TStringList.Create();
  Entries := TStringList.Create();

  try
    Lines.Text := Text;
    Directory := ExtractFilePath(ExpandFileName(AFileName));

    for I := 0 to Lines.Count - 1 do
      begin

        Line := Lines[I];
        if (Trim(Line) = '') then
          Continue;

        if Line[1] = '#' then
          Continue;
        Entries.Add(ResolveEntry(Directory,
                                 Line));
      end;

    AFiles.Assign(Entries);

  finally
    Entries.Free();
    Lines.Free();
  end;
end;


procedure SaveM3u8(const AFileName: string;
                   const AFiles: TStrings);
var
  Lines: TStringList;
  Bytes: UTF8String;
  Directory: string;
  Destination: string;
  Entry: string;
  TemporaryName: string;
  Temporary: array[0..MAX_PATH] of WideChar;
  Stream: TFileStream;
  I: Integer;

begin

  Destination := ExpandFileName(AFileName);
  Directory := ExtractFilePath(Destination);
  Lines := TStringList.Create();
  TemporaryName := '';

  try
    Lines.Add('#EXTM3U');
    for I := 0 to AFiles.Count - 1 do
      begin

        Entry := AFiles[I];

        if (Trim(Entry) = '') or (Pos(#0, Entry) > 0) or
          (Pos(#10,
               Entry) > 0) or (Pos(#13,
                                   Entry) > 0) then
          raise EConvertError.Create('A media path is empty or contains a line break or null character.');

        if Pos('://', Entry) > 0 then
          raise EConvertError.Create('This sample supports local media paths, not URLs.');

        Entry := ExpandFileName(Entry);
        Entry := ExtractRelativePath(Destination,
                                     Entry);
        if Entry[1] = '#' then
          Entry := '.\' + Entry;

        Lines.Add(Entry);
      end;

    Bytes := UTF8Encode(Lines.Text);

    if GetTempFileNameW(PWideChar(Directory), 'mpl', 0, @Temporary[0]) = 0 then
      RaiseLastOSError();

    TemporaryName := Temporary;
    Stream := TFileStream.Create(TemporaryName,
                                 fmOpenWrite or fmShareExclusive);
    try
      if (Length(Bytes) > 0) then
        Stream.WriteBuffer(Bytes[1],
                           Length(Bytes));

      if not FlushFileBuffers(Stream.Handle) then
        RaiseLastOSError();
    finally
      Stream.Free();
    end;

    if not MoveFileExW(PWideChar(TemporaryName),
      PWideChar(Destination),
      MOVEFILE_REPLACE_EXISTING or $00000008 { MOVEFILE_WRITE_THROUGH }) then
      RaiseLastOSError();

    TemporaryName := '';

  finally
    if (TemporaryName <> '') then
      DeleteFileW(PWideChar(TemporaryName));

    Lines.Free();
  end;
end;

end.
