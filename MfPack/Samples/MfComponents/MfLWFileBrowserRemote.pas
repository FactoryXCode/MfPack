// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfLWFileBrowserRemote.pas
// Kind: Pascal Unit
// Release date: 18-11-2022
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Background snapshots for remote shares and folders.
//
// Organisation: FactoryX
// Initiator(s): Ciaran
// Contributor(s): Ciaran, Tony (maXcomX)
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
// Related projects: MfPackX410/Samples/MFCaptureEngineVideoCapture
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
unit MfLWFileBrowserRemote;

interface

uses
  {WinApi}
  Winapi.Windows,
  {System}
  System.SysUtils,
  System.Classes;

type

  TMfLWRemoteOperation = (roDirectory,
                             roChildren,
                             roShares,
                             roAddress,
                             roCreate);

  TMfLWRemoteSnapshot = class
  public

    Generation: Integer;
    Operation: TMfLWRemoteOperation;
    Path: string;
    ErrorText: string;
    Address: string;
    Files: TStringList;
    Folders: TStringList;

    constructor Create();
    destructor Destroy(); override;
  end;

  TMfLWRemoteLoader = class
  private

    FShared: IInterface;
    FWorkerHandle: THandle;
    function GetBusy(): Boolean;

  public

    constructor Create();
    destructor Destroy(); override;

    procedure Cancel(AGeneration: Integer);
    procedure Request(AGeneration: Integer;
                         AOperation: TMfLWRemoteOperation;
                         const APath: string);
    function PopResult(): TMfLWRemoteSnapshot;

    property Busy: Boolean read GetBusy;
  end;

  function MfLWIsRemotePath(const APath: string): Boolean;

implementation

uses
  {WinApi}
  Winapi.WinSock,
  {System}
  System.SyncObjs;

type

  TMfLWRemoteRequest = class
  public

    Generation: Integer;
    Operation: TMfLWRemoteOperation;
    Path: string;
  end;

  TMfLWRemoteShared = class;

  IMfLWRemoteShared = interface
    ['{45BC9D40-2394-4338-A5BA-8DC3908D29AD}']
    function Data(): TMfLWRemoteShared;
  end;

  TMfLWRemoteShared = class(TInterfacedObject,
                               IMfLWRemoteShared)
  public

    Lock: TCriticalSection;
    Wake: TEvent;
    Pending: TList;
    Results: TList;
    Generation: Integer;
    Closed: Boolean;
    Working: Boolean;

    constructor Create();
    destructor Destroy(); override;
    function Data(): TMfLWRemoteShared;
    function IsCurrent(AGeneration: Integer): Boolean;
  end;

  TMfLWRemoteThread = class(TThread)
  private

    FShared: IMfLWRemoteShared;

    procedure ReadDirectory(AResult: TMfLWRemoteSnapshot);
    procedure ReadShares(AResult: TMfLWRemoteSnapshot);
    procedure ReadAddress(AResult: TMfLWRemoteSnapshot);

  protected

    procedure Execute(); override;

  public

    constructor Create(const AShared: IMfLWRemoteShared);
  end;

  PMfLWRemoteShareInfo = ^TMfLWRemoteShareInfo;
  TMfLWRemoteShareInfo = record
    Name: PWideChar;
    Kind: DWORD;
    Remark: PWideChar;
  end;

  function RemoteShareEnum(Server: PWideChar;
                              Level: DWORD;
                              var Buffer: Pointer;
                              Preferred: DWORD;
                              var ReadCount: DWORD;
                              var TotalCount: DWORD;
                              var Resume: DWORD): DWORD; stdcall; forward;

  function RemoteBufferFree(Buffer: Pointer): DWORD; stdcall; forward;

  function RemoteCancelIo(Thread: THandle): BOOL; stdcall; forward;

  function RemoteConnection(LocalName: PWideChar;
                               RemoteName: PWideChar;
                               var Size: DWORD): DWORD; stdcall; forward;

var
  RemoteThreads: TList;
  RemoteStates: TInterfaceList;
  RemoteThreadsLock: TCriticalSection;


function WidePath(const APath: string): UnicodeString;
begin

  Result := APath;
end;


function NativePath(const APath: UnicodeString): string;
begin

  Result := APath;
end;


function MfLWIsRemotePath(const APath: string): Boolean;
begin

  Result := Copy(APath,
                    1,
                    2) = '\\';
  if not Result and (Length(APath) >= 2) and (APath[2] = ':') then
    Result := GetDriveTypeW(PWideChar(WidePath(Copy(APath,
                                                       1,
                                                       2) + '\'))) = DRIVE_REMOTE;
end;


procedure FreeList(AItems: TList);
var
  I: Integer;

begin

  if AItems = nil then
    Exit;

  for I := 0 to AItems.Count - 1 do
    TObject(AItems[I]).Free();
  AItems.Clear();
end;


constructor TMfLWRemoteSnapshot.Create();
begin

  inherited Create();
  Files := TStringList.Create();
  Folders := TStringList.Create();
  Files.Sorted := True;
  Files.CaseSensitive := False;
  Files.Duplicates := dupIgnore;
  Folders.Sorted := True;
  Folders.CaseSensitive := False;
  Folders.Duplicates := dupIgnore;
end;


destructor TMfLWRemoteSnapshot.Destroy();
begin

  Folders.Free();
  Files.Free();
  inherited Destroy();
end;


constructor TMfLWRemoteShared.Create();
begin

  inherited Create();
  Lock := TCriticalSection.Create();
  Wake := TEvent.Create(nil,
                           False,
                           False,
                           '');
  Pending := TList.Create();
  Results := TList.Create();
end;


destructor TMfLWRemoteShared.Destroy();
begin

  FreeList(Pending);
  FreeList(Results);
  Pending.Free();
  Results.Free();
  Wake.Free();
  Lock.Free();
  inherited Destroy();
end;


function TMfLWRemoteShared.Data(): TMfLWRemoteShared;
begin

  Result := Self;
end;


function TMfLWRemoteShared.IsCurrent(AGeneration: Integer): Boolean;
begin

  Lock.Acquire();
  try
    Result := not Closed and (Generation = AGeneration);
  finally
    Lock.Release();
  end;
end;


constructor TMfLWRemoteThread.Create(const AShared: IMfLWRemoteShared);
begin

  inherited Create(True);
  FreeOnTerminate := True;
  FShared := AShared;
end;


procedure TMfLWRemoteThread.ReadDirectory(AResult: TMfLWRemoteSnapshot);
var
  Data: WIN32_FIND_DATAW;
  Handle: THandle;
  Attributes: DWORD;
  Error: DWORD;
  Name: string;
  Directory: UnicodeString;

begin

  Directory := WidePath(AResult.Path);
  if AResult.Operation = roCreate then
    if not CreateDirectoryW(PWideChar(Directory),
                               nil) then
      RaiseLastOSError();

  Attributes := GetFileAttributesW(PWideChar(Directory));
  if Attributes = INVALID_FILE_ATTRIBUTES then
    RaiseLastOSError();
  if (Attributes and FILE_ATTRIBUTE_DIRECTORY) = 0 then
    raise EInOutError.Create('The selected path is not a folder.');

  Directory := WidePath(IncludeTrailingPathDelimiter(AResult.Path) + '*');
  Handle := FindFirstFileW(PWideChar(Directory),
                              Data);
  if Handle = INVALID_HANDLE_VALUE then
    begin

      Error := GetLastError();
      if Error <> ERROR_FILE_NOT_FOUND then
        RaiseLastOSError(Error);
      Exit;
    end;

  try
    repeat
      if not FShared.Data.IsCurrent(AResult.Generation) then
        Exit;
      Name := NativePath(UnicodeString(PWideChar(@Data.cFileName[0])));
      if (Name <> '.') and (Name <> '..') then
        if (Data.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY) <> 0 then
          begin

            if (Data.dwFileAttributes and (FILE_ATTRIBUTE_HIDDEN or FILE_ATTRIBUTE_SYSTEM)) = 0 then
              AResult.Folders.Add(Name);
          end
        else if AResult.Operation <> roChildren then
          AResult.Files.AddObject(Name,
                                     TObject(NativeUInt(Data.dwFileAttributes)));
    until not FindNextFileW(Handle,
                               Data);
    Error := GetLastError();
    if Error <> ERROR_NO_MORE_FILES then
      RaiseLastOSError(Error);
  finally
    Winapi.Windows.FindClose(Handle);
  end;
end;


procedure TMfLWRemoteThread.ReadShares(AResult: TMfLWRemoteSnapshot);
var
  Buffer: Pointer;
  ReadCount: DWORD;
  TotalCount: DWORD;
  Resume: DWORD;
  Status: DWORD;
  I: DWORD;
  Info: PMfLWRemoteShareInfo;
  Name: string;

begin

  Resume := 0;
  repeat
    Buffer := nil;
    ReadCount := 0;
    TotalCount := 0;
    Status := RemoteShareEnum(PWideChar(WidePath(AResult.Path)),
                                 1,
                                 Buffer,
                                 DWORD(-1),
                                 ReadCount,
                                 TotalCount,
                                 Resume);
    try
      if (Status <> 0) and (Status <> ERROR_MORE_DATA) then
        RaiseLastOSError(Status);
      I := 0;
      while (I < ReadCount) and (Buffer <> nil) do
        begin

          if not FShared.Data.IsCurrent(AResult.Generation) then
            Exit;
          Info := PMfLWRemoteShareInfo(NativeUInt(Buffer) + NativeUInt(I) * SizeOf(TMfLWRemoteShareInfo));
          if (Info^.Kind and $FF = 0) and (Info^.Name <> nil) then
            begin

              Name := NativePath(UnicodeString(Info^.Name));
              if (Name <> '') and (Name[Length(Name)] <> '$') then
                AResult.Folders.Add(Name);
            end;
          Inc(I);
        end;
    finally
      if Buffer <> nil then
        RemoteBufferFree(Buffer);
    end;
  until Status <> ERROR_MORE_DATA;
end;


procedure TMfLWRemoteThread.ReadAddress(AResult: TMfLWRemoteSnapshot);
var
  Host: string;
  I: Integer;
  RemoteName: array[0..32767] of WideChar;
  Size: DWORD;
  Data: TWSAData;
  Entry: PHostEnt;
  Address: PInAddr;
  AnsiHost: AnsiString;

begin

  Host := AResult.Path;
  if (Length(Host) >= 2) and (Host[2] = ':') then
    begin

      Size := Length(RemoteName);
      if RemoteConnection(PWideChar(WidePath(Copy(Host,
                                                     1,
                                                     2))),
                             @RemoteName[0],
                             Size) <> 0 then
        Exit;
      Host := NativePath(UnicodeString(PWideChar(@RemoteName[0])));
    end;
  if Copy(Host,
             1,
             2) <> '\\' then
    Exit;
  Delete(Host,
            1,
            2);
  I := Pos('\',
              Host);
  if I > 0 then
    Host := Copy(Host,
                    1,
                    I - 1);
  if WSAStartup($0202,
                   Data) <> 0 then
    Exit;
  try
    AnsiHost := AnsiString(Host);
    Entry := gethostbyname(PAnsiChar(AnsiHost));
    if Assigned(Entry) and (Entry^.h_addrtype = AF_INET) and
       Assigned(Entry^.h_addr_list) and Assigned(Entry^.h_addr_list^) then
      begin

        Address := PInAddr(Entry^.h_addr_list^);
        AResult.Address := string(AnsiString(inet_ntoa(Address^)));
      end;
  finally
    WSACleanup();
  end;
end;


procedure TMfLWRemoteThread.Execute();
var
  State: TMfLWRemoteShared;
  Request: TMfLWRemoteRequest;
  Snapshot: TMfLWRemoteSnapshot;

begin

  State := FShared.Data;
  while True do
    begin

      Request := nil;
      State.Lock.Acquire();
      try
        if State.Closed then
          Exit;
        if State.Pending.Count > 0 then
          begin

            Request := TMfLWRemoteRequest(State.Pending[0]);
            State.Pending.Delete(0);
            State.Working := True;
          end;
      finally
        State.Lock.Release();
      end;
      if Request = nil then
        begin

          State.Wake.WaitFor(INFINITE);
          Continue;
        end;
      Snapshot := nil;
      try
        Snapshot := TMfLWRemoteSnapshot.Create();
        Snapshot.Generation := Request.Generation;
        Snapshot.Operation := Request.Operation;
        Snapshot.Path := Request.Path;
        try
          case Request.Operation of
            roShares:
              ReadShares(Snapshot);
            roAddress:
              ReadAddress(Snapshot);
          else
            ReadDirectory(Snapshot);
          end;
        except
          on E: Exception do
            Snapshot.ErrorText := E.Message;
        end;
        State.Lock.Acquire();
        try
          State.Working := False;
          if not State.Closed and (State.Generation = Snapshot.Generation) then
            begin

              State.Results.Add(Snapshot);
              Snapshot := nil;
            end;
        finally
          State.Lock.Release();
        end;
      finally
        Snapshot.Free();
        Request.Free();
      end;
    end;
end;


constructor TMfLWRemoteLoader.Create();
var
  Thread: TMfLWRemoteThread;
  I: Integer;

begin

  inherited Create();
  FShared := TMfLWRemoteShared.Create();
  Thread := TMfLWRemoteThread.Create(FShared as IMfLWRemoteShared);
  if not DuplicateHandle(GetCurrentProcess(),
                            Thread.Handle,
                            GetCurrentProcess(),
                            @FWorkerHandle,
                            0,
                            False,
                            DUPLICATE_SAME_ACCESS) then
    begin

      Thread.FreeOnTerminate := False;
      Thread.Terminate();
      (FShared as IMfLWRemoteShared).Data.Closed := True;
      Thread.Free();
      RaiseLastOSError();
    end;
  RemoteThreadsLock.Acquire();
  try
    for I := RemoteThreads.Count - 1 downto 0 do
      if WaitForSingleObject(THandle(NativeUInt(RemoteThreads[I])),
                                0) = WAIT_OBJECT_0 then
        begin

          CloseHandle(THandle(NativeUInt(RemoteThreads[I])));
          RemoteThreads.Delete(I);
          RemoteStates.Delete(I);
        end;
    RemoteThreads.Add(Pointer(NativeUInt(FWorkerHandle)));
    RemoteStates.Add(FShared);
  finally
    RemoteThreadsLock.Release();
  end;
  Thread.Start();
end;


destructor TMfLWRemoteLoader.Destroy();
var
  State: TMfLWRemoteShared;

begin

  if FShared <> nil then
    begin

      State := (FShared as IMfLWRemoteShared).Data;
      State.Lock.Acquire();
      try
        State.Closed := True;
        FreeList(State.Pending);
        FreeList(State.Results);
        State.Wake.SetEvent();
      finally
        State.Lock.Release();
      end;
      if FWorkerHandle <> 0 then
        RemoteCancelIo(FWorkerHandle);
    end;
  FShared := nil;
  inherited Destroy();
end;


procedure TMfLWRemoteLoader.Cancel(AGeneration: Integer);
var
  State: TMfLWRemoteShared;

begin

  State := (FShared as IMfLWRemoteShared).Data;
  State.Lock.Acquire();
  try
    State.Generation := AGeneration;
    FreeList(State.Pending);
    FreeList(State.Results);
  finally
    State.Lock.Release();
  end;
  RemoteCancelIo(FWorkerHandle);
end;


procedure TMfLWRemoteLoader.Request(AGeneration: Integer;
                                       AOperation: TMfLWRemoteOperation;
                                       const APath: string);
var
  State: TMfLWRemoteShared;
  Request: TMfLWRemoteRequest;

begin

  State := (FShared as IMfLWRemoteShared).Data;
  Request := TMfLWRemoteRequest.Create();
  try
    Request.Generation := AGeneration;
    Request.Operation := AOperation;
    Request.Path := ExcludeTrailingPathDelimiter(APath);
    State.Lock.Acquire();
    try
      if not State.Closed and (State.Generation = AGeneration) then
        begin

          State.Pending.Add(Request);
          Request := nil;
          State.Wake.SetEvent();
        end;
    finally
      State.Lock.Release();
    end;
  finally
    Request.Free();
  end;
end;


function TMfLWRemoteLoader.PopResult(): TMfLWRemoteSnapshot;
var
  State: TMfLWRemoteShared;

begin

  Result := nil;
  State := (FShared as IMfLWRemoteShared).Data;
  State.Lock.Acquire();
  try
    if State.Results.Count > 0 then
      begin

        Result := TMfLWRemoteSnapshot(State.Results[0]);
        State.Results.Delete(0);
      end;
  finally
    State.Lock.Release();
  end;
end;


function TMfLWRemoteLoader.GetBusy(): Boolean;
var
  State: TMfLWRemoteShared;

begin

  State := (FShared as IMfLWRemoteShared).Data;
  State.Lock.Acquire();
  try
    Result := State.Working or (State.Pending.Count > 0) or (State.Results.Count > 0);
  finally
    State.Lock.Release();
  end;
end;


procedure FinishRemoteThreads();
var
  I: Integer;
  Handle: THandle;
  State: TMfLWRemoteShared;

begin

  // Dialog close never waits. Drain cancelled workers before this unit unloads.
  for I := 0 to RemoteThreads.Count - 1 do
    begin

      State := (RemoteStates[I] as IMfLWRemoteShared).Data;
      State.Lock.Acquire();
      try
        State.Closed := True;
        FreeList(State.Pending);
        FreeList(State.Results);
        State.Wake.SetEvent();
      finally
        State.Lock.Release();
      end;
      Handle := THandle(NativeUInt(RemoteThreads[I]));
      while WaitForSingleObject(Handle,
                                   100) = WAIT_TIMEOUT do
        RemoteCancelIo(Handle);
      CloseHandle(Handle);
    end;
end;


// External declarations  ------------------------------------------------------

const

  NetApiLib = 'netapi32.dll';
  KernelLib = 'kernel32.dll';
  NetworkLib = 'mpr.dll';

function RemoteShareEnum;     external NetApiLib name 'NetShareEnum';
function RemoteBufferFree;    external NetApiLib name 'NetApiBufferFree';
function RemoteCancelIo;      external KernelLib name 'CancelSynchronousIo';
function RemoteConnection;    external NetworkLib name 'WNetGetConnectionW';

initialization

  RemoteThreads := TList.Create();
  RemoteStates := TInterfaceList.Create();
  RemoteThreadsLock := TCriticalSection.Create();

finalization

  FinishRemoteThreads();
  RemoteThreads.Free();
  RemoteStates.Free();
  RemoteThreadsLock.Free();
end.
