// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: LWFileBrowserExDlg.pas
// Kind: Pascal Unit
// Release date: 18-11-2022
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: A very lightweight filebrowser dialog with network support.
//
// Organisation: FactoryX
// Initiator(s): Ciaran
// Contributor(s): Ciaran, Tony (maXcomX), Carmen (carmenh)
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
unit LWFileBrowserExDlg;

interface

uses

  {WinApi}
  Winapi.Windows,
  Winapi.WinSock,
  Winapi.Messages,
  Winapi.ShellAPI,
  Winapi.CommCtrl,
  Winapi.WinNetWk, // << do not remove!
  {System}
  System.SysUtils,
  System.Classes,
  System.Types,
  System.UITypes,
  {Vcl}
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.Dialogs,
  {$WARN UNIT_PLATFORM OFF}
  Vcl.FileCtrl,
  {$WARN UNIT_PLATFORM ON}
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Vcl.ImgList,
  Vcl.Imaging.jpeg,
  Vcl.Imaging.pngimage,
  {MediaFoundationApi}
  Winapi.MediaFoundationApi.MfMetLib,
  Winapi.MediaFoundationApi.MfUtils,
  {Applicati, Vcl.ComCtrlson}
  RDJ_NetWorkStationsScanner;

const

  CLWAudioFilter = 'Audio Files (*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus)|*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus|' +
    'MP3 Files (*.mp3)|*.mp3|' +
    'WAV Files (*.wav)|*.wav|' +
    'FLAC Files (*.flac)|*.flac|' +
    'OGG Files (*.ogg)|*.ogg|' +
    'M4A Files (*.m4a)|*.m4a|' +
    'AAC Files (*.aac)|*.aac|' +
    'WMA Files (*.wma)|*.wma|' +
    'Opus Files (*.opus)|*.opus|' +
    'All Files (*.*)|*.*';

  CLWVideoFilter = '(*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm)|*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm|' +
    'MP4 files (*.mp4)|*.mp4' +
    'M4V files (*.m4v)|*.m4v' +
    'WMV files (*.wmv)|*.wmv' +
    'AVI files (*.avi)|*.avi' +
    'MOV files (*.mov)|*.mov' +
    'MKV files (*.mkv)|*.mkv' +
    'WEBM files (*.webm)|*.webm' +
    'All files (*.*)|*.*';

  CLWPlayListFilter = 'Playlists (*.m3u8)|*.m3u8|' +
    'M3U8 files (*.m3u8)|*.m3u8' +
    'All files (*.*)|*.*';

  CLWMediaFilter = 'Media and playlists (*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus;*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm;*.m3u8)|*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus;*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm;*.m3u8|' +
    'MP3 Files (*.mp3)|*.mp3|' +
    'WAV Files (*.wav)|*.wav|' +
    'FLAC Files (*.flac)|*.flac|' +
    'OGG Files (*.ogg)|*.ogg|' +
    'M4A Files (*.m4a)|*.m4a|' +
    'AAC Files (*.aac)|*.aac|' +
    'WMA Files (*.wma)|*.wma|' +
    'Opus Files (*.opus)|*.opus|' +
    'MP4 files (*.mp4)|*.mp4|' +
    'M4V files (*.m4v)|*.m4v|' +
    'WMV files (*.wmv)|*.wmv|' +
    'AVI files (*.avi)|*.avi|' +
    'MOV files (*.mov)|*.mov|' +
    'MKV files (*.mkv)|*.mkv|' +
    'WEBM files (*.webm)|*.webm|' +
    'M3U8 files (*.m3u8)|*.m3u8|' +
    'All files (*.*)|*.*';

  CLWGraphicsFilter = 'Graphic Files (*.png;*.bmp;*.jpg;*.jpeg)|*.png;*.bmp;*.jpg;*.jpeg|' +
    'PNG Files (*.png)|*.png|' +
    'BMP Files (*.bmp)|*.bmp|' +
    'JPG Files (*.jpg;*.jpeg)|*.jpg;*.jpeg|' +
    'All Files (*.*)|*.*';

  LW_NERR_SUCCESS = 0;
  LW_MAX_PREFERRED_LENGTH = DWORD(-1);
  LW_ERROR_MORE_DATA = 234;

  LW_SV_TYPE_WORKSTATION = $00000001;
  LW_SV_TYPE_SERVER = $00000002;

  LW_STYPE_DISKTREE = $00000000;
  LW_STYPE_MASK = $000000FF;

type

  PLWServerInfo100 = ^TLWServerInfo100;

  TLWServerInfo100 = record
    sv100_platform_id: DWORD;
    sv100_name: PWideChar;
  end;

  PLWShareInfo1 = ^TLWShareInfo1;

  TLWShareInfo1 = record
    shi1_netname: PWideChar;
    shi1_type: DWORD;
    shi1_remark: PWideChar;
  end;

  // External methods
  function NetServerEnum(servername: PWideChar;
                         level: DWORD;
                         var bufptr: Pointer;
                         prefmaxlen: DWORD;
                         var entriesread: DWORD;
                         var totalentries: DWORD;
                         servertype: DWORD;
                         domain: PWideChar;
                         var resume_handle: DWORD): DWORD; stdcall;

  function NetShareEnum(servername: PWideChar;
                        level: DWORD;
                        var bufptr: Pointer;
                        prefmaxlen: DWORD;
                        var entriesread: DWORD;
                        var totalentries: DWORD;
                        var resume_handle: DWORD): DWORD; stdcall;

  function NetApiBufferFree(Buffer: Pointer): DWORD; stdcall;


type

  TLWFileBrowserExFilter = (fbxAudio,
                            fbxVideo,
                            fbxPlayLists,
                            fbxGraphics,
                            fbxMedia);

  TLWFolderData = class

  public
    Path: string;
    Loaded: Boolean;
  end;

  TLWFileBrowserExDlg = class(TForm)
    pnlTop: TPanel;
    lblLocation: TLabel;
    cbxLocations: TComboBox;
    lblIPv4Address: TLabel;
    edtIPv4Address: TEdit;
    edtPath: TEdit;
    cbxFileFilter: TFilterComboBox;
    pnlBottom: TPanel;
    lblSelectedFile: TLabel;
    lblDuration: TLabel;
    pnlLeft: TPanel;
    tvFolders: TTreeView;
    Splitter1: TSplitter;
    flbFiles: TFileListBox;
    pnlPreview: TPanel;
    lblPreview: TLabel;
    imgPreview: TImage;
    SplitterPreview: TSplitter;
    btnGo: TButton;
    btnOk: TButton;
    btnCancel: TButton;
    Label1: TLabel;
    Label2: TLabel;

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure btnOkClick(Sender: TObject);
    procedure btnGoClick(Sender: TObject);
    procedure cbxLocationsSelect(Sender: TObject);

    procedure cbxLocationsDrawItem(Control: TWinControl;
                                   Index: Integer;
                                   Rect: TRect;
                                   State: TOwnerDrawState);

    procedure edtPathKeyDown(Sender: TObject;
                             var Key: Word;
                             Shift: TShiftState);

    procedure flbFilesChange(Sender: TObject);
    procedure flbFilesDblClick(Sender: TObject);
    procedure btnScanNetworkClick(Sender: TObject);
    procedure btnNetStationsSearchClick(Sender: TObject);

    procedure FolderTreeChange(Sender: TObject;
                               Node: TTreeNode);

    procedure FolderTreeExpanding(Sender: TObject;
                                  Node: TTreeNode;
                                  var AllowExpansion: Boolean);

    procedure FolderTreeDeletion(Sender: TObject;
                                 Node: TTreeNode);

  private

    FOnAddFiles: TNotifyEvent;
    FLocationPaths: TStringList;
    FSelectedFilter: TLWFileBrowserExFilter;
    FSelectedFile: TFileName;
    FSelectedFilePath: string;
    FFileDuration: string;
    FCurrentDirectory: string;
    FRootPath: string;
    FSmallSysImages: HIMAGELIST;
    FUpdatingUi: Boolean;
    FSyncingTree: Boolean;
    FNetworkScanRunning: Boolean;
    FNetworkFinder: TNetworkDiscoveryThread;

    // Leave code here for network scan example .
    // procedure NetworkDiscoveryFinished(Sender: TObject);
    procedure StartNetworkStationDiscovery();

    procedure InitSystemImageList();
    procedure FillLocationCombo();

    procedure CollectNetworkResourcesToStrings(const AResource: PNetResource;
                                               const ADepth: Integer;
                                               const AItems: TStrings);

    procedure FillNetworkServerFolderList(const AServerName: string;
                                          const ASelectServer: Boolean = True);

    function IsNetworkServerPath(const ARemoteName: string): Boolean;
    function IsSelectableNetworkShare(const ARemoteName: string): Boolean;
    function GetRemoteHostName(const APath: string): string;
    function GetLocalHostName(): string;

    function TryResolveIPv4Address(const AHostName: string;
                                   out AIPv4Address: string): Boolean;

    procedure UpdateIPv4Address(const APath: string);
    procedure NetworkStationFound(const AStation: string);
    procedure NetworkDiscoveryFinished(Sender: TObject);

    procedure AddLocationItem(const APath: string);
    procedure AddCurrentLocationIfNeeded(const APath: string);

    procedure FileFilterDrawItem(Control: TWinControl;
                                 Index: Integer;
                                 Rect: TRect;
                                 State: TOwnerDrawState);
    procedure InitFolderImages();

    function AddFolderNode(const AParent: TTreeNode;
                           const ACaption: string;
                           const APath: string): TTreeNode;

    function FindFolderChild(const AParent: TTreeNode;
                             const APath: string): TTreeNode;

    procedure LoadFolderChildren(const ANode: TTreeNode);
    procedure SyncFolderTree();
    procedure ClearSelection();
    procedure UpdateOkState();
    procedure UpdatePreview();
    procedure UpdateDuration();
    procedure SetSelectedFilter(AValue: TLWFileBrowserExFilter);
    function GetSelectedFilter(): TLWFileBrowserExFilter;
    function IsGraphicFile(const AFileName: string): Boolean;
    function IsAudioFile(const AFileName: string): Boolean;
    function IsUncPath(const APath: string): Boolean;
    function NormalizeDirectory(const ADirectory: string): string;

    function TrySetBrowserDirectory(const ADirectory: string;
                                    const AShowError: Boolean): Boolean;

    function GetDisplayPathFromLocationItem(const AText: string): string;

    function GetShellIconIndex(const APath: string;
                               const AAttributes: DWORD;
                               const AUseAttributes: Boolean): Integer;

    procedure DrawShellItem(ACanvas: TCanvas;
                            const ARect: TRect;
                            const AText: string;
                            const AIconIndex: Integer;
                            const ASelected: Boolean;
                            const ABackgroundColor: TColor;
                            const AFont: TFont);


  protected

    procedure DoShow; override;

  public

    procedure GetSelectedFiles(const AFiles: TStrings);
    function FolderNodePath(const ANode: TTreeNode): string;
    procedure SetInitialDirectory(const ADirectory: string);
    property OnAddFiles: TNotifyEvent read FOnAddFiles write FOnAddFiles;

  published

    property FileFilter: TLWFileBrowserExFilter read GetSelectedFilter write SetSelectedFilter default fbxAudio;
    property FileName: TFileName read FSelectedFile;
    property FileURI: string read FSelectedFilePath;
    property AudioDuration: string read FFileDuration;
  end;


  function BrowseLWFileEx(const AOwner: TComponent;
                          const AFilter: TLWFileBrowserExFilter;
                          out AFileName: TFileName;
                          out AFileURI: string;
                          out AAudioDuration: string;
                          const AInitialDirectory: string = ''): Boolean;

var
  DlgLWFileBrowserEx: TLWFileBrowserExDlg;


implementation

type
  TLWComboBoxAccess = class(TCustomComboBox);

{$R *.dfm}

var
  // Accessed only on the VCL thread, including synchronized discovery callbacks.
  KnownNetworkStations: TStringList;


function BrowseLWFileEx(const AOwner: TComponent;
                        const AFilter: TLWFileBrowserExFilter;
                        out AFileName: TFileName;
                        out AFileURI: string;
                        out AAudioDuration: string;
                        const AInitialDirectory: string = ''): Boolean;
var
  Dlg: TLWFileBrowserExDlg;

begin

  AFileName := '';
  AFileURI := '';
  AAudioDuration := '';

  Dlg := TLWFileBrowserExDlg.Create(AOwner);

  try

    Dlg.FileFilter := AFilter;
    Dlg.SetInitialDirectory(AInitialDirectory);

    Result := Dlg.ShowModal() = mrOk;

    if Result then
        begin

          AFileName := Dlg.FileName;
          AFileURI := Dlg.FileURI;
          AAudioDuration := Dlg.AudioDuration;
        end;
  finally

    Dlg.Free();
  end;
end;


procedure TLWFileBrowserExDlg.DoShow;
var
  RowHeight: Integer;
  TextHeight: Integer;
  IconWidth: Integer;
  IconHeight: Integer;
  Padding: Integer;

begin

  cbxFileFilter.ParentColor := False;
  cbxFileFilter.ParentFont := False;
  cbxFileFilter.Color := TColor($00002400);
  cbxFileFilter.Font.Color := clWhite;
{$IFNDEF FPC}
  cbxFileFilter.StyleElements := cbxFileFilter.StyleElements - [seClient, seFont];
{$ENDIF}
  TLWComboBoxAccess(cbxFileFilter).Style := csOwnerDrawFixed;
  TLWComboBoxAccess(cbxFileFilter).OnDrawItem := FileFilterDrawItem;

  // Apply metrics after the DFM, font scaling and native handles are ready.
  // Owner-drawn combo boxes have separate list and closed-field heights.
  Padding := MulDiv(4,
                    PixelsPerInch,
                    96);
  Canvas.Font.Assign(cbxLocations.Font);
  RowHeight := Canvas.TextHeight('Wg');
  Canvas.Font.Assign(tvFolders.Font);
  TextHeight := Canvas.TextHeight('Wg');
  if TextHeight > RowHeight then
    RowHeight := TextHeight;
  Canvas.Font.Assign(flbFiles.Font);
  TextHeight := Canvas.TextHeight('Wg');
  if TextHeight > RowHeight then
    RowHeight := TextHeight;
  IconHeight := GetSystemMetrics(SM_CYSMICON);
  if FSmallSysImages <> 0 then
    ImageList_GetIconSize(FSmallSysImages,
                          IconWidth,
                          IconHeight);
  if IconHeight > RowHeight then
    RowHeight := IconHeight;
  Inc(RowHeight,
      Padding);

  TLWComboBoxAccess(cbxFileFilter).ItemHeight := RowHeight;
  cbxFileFilter.Perform(CB_SETITEMHEIGHT,
                        0,
                        RowHeight);
  cbxFileFilter.Perform(CB_SETITEMHEIGHT,
                        WPARAM(-1),
                        RowHeight);
  cbxLocations.ItemHeight := RowHeight;
  cbxLocations.Perform(CB_SETITEMHEIGHT,
                       0,
                       RowHeight);
  cbxLocations.Perform(CB_SETITEMHEIGHT,
                       WPARAM(-1),
                       RowHeight);
{$IFDEF FPC}
  tvFolders.DefaultItemHeight := RowHeight;
{$ELSE}
  tvFolders.Perform(TVM_SETITEMHEIGHT,
                    RowHeight,
                    0);
{$ENDIF}
  flbFiles.ItemHeight := RowHeight;
  flbFiles.Perform(LB_SETITEMHEIGHT,
                   0,
                   RowHeight);
  inherited DoShow;
end;


procedure TLWFileBrowserExDlg.FormCreate(Sender: TObject);
var
  I: Integer;

begin

  FLocationPaths := TStringList.Create;
  FUpdatingUi := False;
  FNetworkScanRunning := False;
  FSelectedFilter := fbxAudio;
  FSelectedFile := '';
  FSelectedFilePath := '';
  FFileDuration := '';
  FCurrentDirectory := '';

  InitSystemImageList();
  InitFolderImages();
  FillLocationCombo();
  for I := 0 to KnownNetworkStations.Count - 1 do
    AddLocationItem(KnownNetworkStations[I]);
  SetSelectedFilter(fbxAudio);
  StartNetworkStationDiscovery();

  if not TrySetBrowserDirectory(ExtractFilePath(ParamStr(0)),
    False) then
    TrySetBrowserDirectory('C:\',
                           False);


  UpdateOkState();
end;


procedure TLWFileBrowserExDlg.FormDestroy(Sender: TObject);

begin

  if Assigned(FNetworkFinder) then
      begin

        // The worker frees itself. Detach callbacks without blocking dialog close
        // on a network API call; its next synchronized callback sees nil handlers.
        FNetworkFinder.Terminate();
        FNetworkFinder.OnStationFound := nil;
        FNetworkFinder.OnFinished := nil;
        FNetworkFinder := nil;
      end;

  FSyncingTree := True;
  tvFolders.Items.Clear();
  FreeAndNil(FLocationPaths);

  // NOTE: FSmallSysImages is the shared system image list. Do not destroy it.
end;


procedure TLWFileBrowserExDlg.btnCancelClick(Sender: TObject);

begin

  if fsModal in FormState then
    ModalResult := mrCancel
  else
    Close();
end;


procedure TLWFileBrowserExDlg.btnOkClick(Sender: TObject);

begin

  if Assigned(FOnAddFiles) then
    FOnAddFiles(Self)
  else if FileExists(FSelectedFilePath) then
    ModalResult := mrOk;
end;


procedure TLWFileBrowserExDlg.btnGoClick(Sender: TObject);
var
  PathText: string;

begin

  PathText := NormalizeDirectory(edtPath.Text);

  if IsNetworkServerPath(PathText) then
      begin

        FillNetworkServerFolderList(PathText);
        Exit;
      end;

  TrySetBrowserDirectory(PathText,
                         True);
end;


procedure TLWFileBrowserExDlg.cbxLocationsSelect(Sender: TObject);

begin

  if FUpdatingUi then
    Exit;

  if (cbxLocations.ItemIndex < 0) or
    (cbxLocations.ItemIndex >= FLocationPaths.Count) then
    Exit;
  FRootPath := FLocationPaths[cbxLocations.ItemIndex];
  UpdateIPv4Address(FRootPath);

  if IsNetworkServerPath(FRootPath) then
      begin

        FillNetworkServerFolderList(FRootPath);
        Exit;
      end;

  TrySetBrowserDirectory(FRootPath,
                         True);
end;


function TLWFileBrowserExDlg.GetRemoteHostName(const APath: string): string;
const
  CRemotePathBufferSize = 32768;

var
  PathText: string;
  RemotePath: string;
  LocalDevice: string;
  BufferSize: DWORD;
  P: Integer;

begin

  Result := '';
  PathText := GetDisplayPathFromLocationItem(APath);

  { Convert a mapped network drive, such as Z:, to its UNC path. }
  if (Length(PathText) >= 2) and
    (PathText[2] = ':') and
    (GetDriveType(PChar(Copy(PathText,
                             1,
                             3))) = DRIVE_REMOTE) then
      begin

        LocalDevice := Copy(PathText,
                            1,
                            2);
        BufferSize := CRemotePathBufferSize;
        SetLength(RemotePath,
                  BufferSize);

        if (WNetGetConnection(PChar(LocalDevice),
          PChar(RemotePath),
          BufferSize) <> NO_ERROR) then
          Exit;

        SetLength(RemotePath,
                  StrLen(PChar(RemotePath)));
        PathText := RemotePath;
      end;

  if not IsUncPath(PathText) then
    Exit;

  Delete(PathText,
         1,
         2);
  P := Pos('\',
           PathText);

  if (P > 0) then
    Result := Copy(PathText,
                   1,
                   P - 1)
  else
    Result := PathText;

  Result := Trim(Result);
end;


function TLWFileBrowserExDlg.GetLocalHostName(): string;
var
  ComputerName: array[0..MAX_COMPUTERNAME_LENGTH] of Char;
  ComputerNameLength: DWORD;

begin

  Result := '';
  ComputerNameLength := Length(ComputerName);

  if GetComputerName(ComputerName,
    ComputerNameLength) then
    SetString(Result,
              ComputerName,
              ComputerNameLength);
end;


function TLWFileBrowserExDlg.TryResolveIPv4Address(const AHostName: string;
                                                   out AIPv4Address: string): Boolean;
var
  WsaData: TWSAData;
  HostName: AnsiString;
  HostEntry: PHostEnt;
  Address: PInAddr;

begin

  Result := False;
  AIPv4Address := '';

  if (Trim(AHostName) = '') then
    Exit;

  if (WSAStartup($0202,
    WsaData) <> 0) then
    Exit;

  try

    HostName := AnsiString(AHostName);
    HostEntry := gethostbyname(PAnsiChar(HostName));

    if not Assigned(HostEntry) or
      (HostEntry^.h_addrtype <> AF_INET) or not Assigned(HostEntry^.h_addr_list) or not Assigned(HostEntry^.h_addr_list^) then
      Exit;

    Address := PInAddr(HostEntry^.h_addr_list^);
    AIPv4Address := string(AnsiString(inet_ntoa(Address^)));
    Result := AIPv4Address <> '';
  finally

    WSACleanup();
  end;
end;


procedure TLWFileBrowserExDlg.UpdateIPv4Address(const APath: string);
var
  HostName: string;
  IPv4Address: string;
  PathText: string;

begin

  edtIPv4Address.Clear();
  HostName := GetRemoteHostName(APath);

  { A drive path without a remote host belongs to this computer. }
  if (HostName = '') then
      begin

        PathText := GetDisplayPathFromLocationItem(APath);

        if (Length(PathText) >= 2) and
          (PathText[2] = ':') then
          HostName := GetLocalHostName();
      end;

  if (HostName = '') then
    Exit;

  if TryResolveIPv4Address(HostName,
    IPv4Address) then
    edtIPv4Address.Text := IPv4Address
  else
    edtIPv4Address.Text := 'Not found';
end;


procedure TLWFileBrowserExDlg.edtPathKeyDown(Sender: TObject;
                                             var Key: Word;
                                             Shift: TShiftState);
var
  PathText: string;

begin

  if (Key = VK_RETURN) then
      begin

        Key := 0;

        PathText := NormalizeDirectory(edtPath.Text);

        if IsNetworkServerPath(PathText) then
            begin

              FillNetworkServerFolderList(PathText);
              Exit;
            end;

        TrySetBrowserDirectory(PathText,
                               True);
      end;
end;


procedure TLWFileBrowserExDlg.flbFilesChange(Sender: TObject);

begin

  FSelectedFile := '';
  FSelectedFilePath := '';
  FFileDuration := '';

  if (flbFiles.ItemIndex >= 0) then
      begin

        FSelectedFile := flbFiles.Items[flbFiles.ItemIndex];
        FSelectedFilePath := IncludeTrailingPathDelimiter(FCurrentDirectory) + FSelectedFile;

        lblSelectedFile.Caption := FSelectedFile;
        lblSelectedFile.Hint := FSelectedFilePath;

        UpdateDuration();
      end
  else
      begin

        lblSelectedFile.Caption := 'Selected file:';
        lblSelectedFile.Hint := '';
        lblDuration.Caption := 'Duration: 00:00:00';
      end;

  UpdatePreview();
  UpdateOkState();
end;


procedure TLWFileBrowserExDlg.flbFilesDblClick(Sender: TObject);

begin

  if btnOk.Enabled then
    btnOkClick(Sender);
end;


// Scan network for network stations (>= Win 10)
procedure TLWFileBrowserExDlg.StartNetworkStationDiscovery();

begin

  if FNetworkScanRunning then
    Exit;

  if Assigned(FNetworkFinder) then
    Exit;

  FNetworkScanRunning := True;
  FNetworkFinder := TNetworkDiscoveryThread.Create();
  FNetworkFinder.FreeOnTerminate := True;
  FNetworkFinder.OnStationFound := NetworkStationFound;
  FNetworkFinder.OnFinished := NetworkDiscoveryFinished;
  FNetworkFinder.Start();
end;


procedure TLWFileBrowserExDlg.InitSystemImageList();
var
  SFI: TSHFileInfo;

begin

  ZeroMemory(@SFI,
             SizeOf(SFI));

  FSmallSysImages := SHGetFileInfo('C:\',
                                   FILE_ATTRIBUTE_DIRECTORY,
                                   SFI,
                                   SizeOf(SFI),
                                   SHGFI_SYSICONINDEX or
    SHGFI_SMALLICON or
    SHGFI_USEFILEATTRIBUTES);
end;


procedure TLWFileBrowserExDlg.FillLocationCombo();
var
  DriveBits: DWORD;
  I: Integer;
  Root: string;
  DriveType: UINT;
  DisplayText: string;
  VolumeName: array[0..MAX_PATH] of Char;
  MaximumComponentLength: DWORD;
  FileSystemFlags: DWORD;
  PreviousErrorMode: DWORD;
  IgnoredErrorMode: DWORD;
  RemoteName: array[0..MAX_PATH] of Char;
  RemoteNameLength: DWORD;

begin

  cbxLocations.Items.BeginUpdate();

  try
    cbxLocations.Items.Clear();
    FLocationPaths.Clear();

    DriveBits := GetLogicalDrives();

    for I := 0 to 25 do
        begin

          if (DriveBits and (DWORD(1) shl I)) = 0 then
            Continue;

          Root := Char(Ord('A') + I) + ':\';
          DriveType := GetDriveType(PChar(Root));

          DisplayText := 'Drive (' + Copy(Root,
                                          1,
                                          2) + ')';

          // Volume labels describe local media; the icon already shows its type.
          // Never probe a remote volume just to populate the combo.
          if (DriveType in [DRIVE_FIXED, DRIVE_REMOVABLE, DRIVE_CDROM, DRIVE_RAMDISK]) and
            SetThreadErrorMode(SEM_FAILCRITICALERRORS,
                               PreviousErrorMode) then
          try
            FillChar(VolumeName,
                     SizeOf(VolumeName),
                     0);
            if GetVolumeInformation(PChar(Root), @VolumeName[0], Length(VolumeName),
              nil, MaximumComponentLength, FileSystemFlags, nil, 0) and
              (VolumeName[0] <> #0) then
              DisplayText := string(PChar(@VolumeName[0])) + ' (' + Copy(Root,
                                                                         1,
                                                                         2) + ')';
          finally
            SetThreadErrorMode(PreviousErrorMode,
                               IgnoredErrorMode);
          end;

          if DriveType = DRIVE_REMOTE then
              begin

                RemoteNameLength := Length(RemoteName);
                if WNetGetConnection(PChar(Copy(Root, 1, 2)), @RemoteName[0],
                  RemoteNameLength) = NO_ERROR then
                  DisplayText := GetRemoteHostName(string(PChar(@RemoteName[0])));
              end;

          FLocationPaths.Add(Root);
          cbxLocations.Items.Add(DisplayText);
        end;

  finally

    cbxLocations.Items.EndUpdate();
  end;
end;


function TLWFileBrowserExDlg.IsNetworkServerPath(const ARemoteName: string): Boolean;
var
  S: string;
  SlashCount: Integer;
  I: Integer;

begin

  Result := False;
  S := ExcludeTrailingPathDelimiter(Trim(ARemoteName));

  if not IsUncPath(S) then
    Exit;

  SlashCount := 0;

  for I := 1 to Length(S) do
      begin

        if (S[I] = '\') then
          Inc(SlashCount);
      end;

  { \SERVER has exactly two slash characters. }
  Result := SlashCount = 2;
end;


function TLWFileBrowserExDlg.IsSelectableNetworkShare(const ARemoteName: string): Boolean;
var
  S: string;
  SlashCount: Integer;
  I: Integer;

begin

  Result := False;
  S := ExcludeTrailingPathDelimiter(Trim(ARemoteName));

  if not IsUncPath(S) then
    Exit;

  SlashCount := 0;

  for I := 1 to Length(S) do
      begin

        if S[I] = '\' then
          Inc(SlashCount);
      end;

  { \SERVER\Share has at least three slash characters. }
  Result := SlashCount >= 3;
end;


procedure TLWFileBrowserExDlg.NetworkStationFound(const AStation: string);

begin

  if KnownNetworkStations.IndexOf(AStation) < 0 then
    KnownNetworkStations.Add(AStation);
  AddLocationItem(AStation);
end;


procedure TLWFileBrowserExDlg.NetworkDiscoveryFinished(Sender: TObject);

begin

  FNetworkScanRunning := False;
  FNetworkFinder := nil; // FreeOnTerminate owns the finished worker.
end;


procedure TLWFileBrowserExDlg.btnScanNetworkClick(Sender: TObject);

begin

  StartNetworkStationDiscovery();
end;


procedure TLWFileBrowserExDlg.CollectNetworkResourcesToStrings(const AResource: PNetResource;
                                                               const ADepth: Integer;
                                                               const AItems: TStrings);
const
  CBufferSize = 64 * 1024;
  CMaxDepth = 5;

var
  EnumHandle: THandle;
  EnumResult: DWORD;
  Count: DWORD;
  BufferSize: DWORD;
  Buffer: Pointer;
  NetRes: PNetResource;
  I: DWORD;
  RemoteName: string;
  IsContainer: Boolean;

begin

  if (AItems = nil) then
    Exit;

  if (ADepth > CMaxDepth) then
    Exit;

  EnumHandle := 0;

  EnumResult := WNetOpenEnum(RESOURCE_GLOBALNET,
                             RESOURCETYPE_ANY,
                             0,
                             AResource,
                             EnumHandle);

  if (EnumResult <> NO_ERROR) then
    Exit;

  try

    GetMem(Buffer,
           CBufferSize);
    try
      repeat

        Count := DWORD(-1);
        BufferSize := CBufferSize;

        ZeroMemory(Buffer,
                   BufferSize);

        EnumResult := WNetEnumResource(EnumHandle,
                                       Count,
                                       Buffer,
                                       BufferSize);

        if (EnumResult = NO_ERROR) then
            begin

              NetRes := PNetResource(Buffer);

              for I := 0 to Count - 1 do
                  begin

                    RemoteName := '';

                    if (NetRes^.lpRemoteName <> nil) then
                      RemoteName := Trim(NetRes^.lpRemoteName);

                    if (IsNetworkServerPath(RemoteName) or
                      IsSelectableNetworkShare(RemoteName)) and
                      (AItems.IndexOf(RemoteName) < 0) then
                      AItems.Add(RemoteName);

                    IsContainer := (NetRes^.dwUsage and RESOURCEUSAGE_CONTAINER) <> 0;

                    if IsContainer then
                      CollectNetworkResourcesToStrings(NetRes,
                                                       ADepth + 1,
                                                       AItems);

                    Inc(NetRes);
                  end;
            end;

      until EnumResult = ERROR_NO_MORE_ITEMS;
    finally

      FreeMem(Buffer);
    end;

  finally

    WNetCloseEnum(EnumHandle);
  end;
end;


procedure TLWFileBrowserExDlg.FillNetworkServerFolderList(const AServerName: string;
                                                          const ASelectServer: Boolean);
var
  ServerPath: string;
  Buffer: Pointer;
  EntriesRead: DWORD;
  TotalEntries: DWORD;
  ResumeHandle: DWORD;
  Status: DWORD;
  ShareInfo: PLWShareInfo1;
  I: DWORD;
  ShareName: string;
  SharePath: string;
  ServerNode: TTreeNode;
  WasUpdating: Boolean;

begin

  ServerPath := ExcludeTrailingPathDelimiter(Trim(AServerName));

  if not IsNetworkServerPath(ServerPath) then
    Exit;

  WasUpdating := FUpdatingUi;
  FUpdatingUi := True;

  try

    if ASelectServer then
        begin

          FCurrentDirectory := ServerPath;
          edtPath.Text := ServerPath;
          flbFiles.Clear();
          ClearSelection();
          ServerNode := tvFolders.Items.GetFirstNode();
          if Assigned(ServerNode) and SameText(FolderNodePath(ServerNode), ServerPath) then
              begin

                tvFolders.Selected := ServerNode;
                ServerNode.Expand(False);
                Exit;
              end;
        end;

    tvFolders.Items.BeginUpdate();
    cbxLocations.Items.BeginUpdate();

    try

      tvFolders.Items.Clear();
      ServerNode := AddFolderNode(nil,
                                  ServerPath,
                                  ServerPath);
      ServerNode.DeleteChildren();
      TLWFolderData(ServerNode.Data).Loaded := True;
      AddCurrentLocationIfNeeded(ServerPath);

      ResumeHandle := 0;

      repeat

        Buffer := nil;
        EntriesRead := 0;
        TotalEntries := 0;

        Status := NetShareEnum(PWideChar(WideString(ServerPath)),
                               1,
                               Buffer,
                               LW_MAX_PREFERRED_LENGTH,
                               EntriesRead,
                               TotalEntries,
                               ResumeHandle);

        if (Status <> LW_NERR_SUCCESS) and
          (Status <> LW_ERROR_MORE_DATA) then
          Break;

      try
        ShareInfo := PLWShareInfo1(Buffer);

        if EntriesRead > 0 then
          for I := 0 to EntriesRead - 1 do
              begin

                if (ShareInfo^.shi1_netname <> nil) then
                    begin

                      if ((ShareInfo^.shi1_type and LW_STYPE_MASK) = LW_STYPE_DISKTREE) then
                          begin

                            ShareName := string(ShareInfo^.shi1_netname);

                            if (ShareName <> '') and
                              (ShareName[Length(ShareName)] <> '$') then
                                begin

                                  SharePath := ServerPath + '\' + ShareName;

                                  if not Assigned(FindFolderChild(ServerNode, SharePath)) then
                                    AddFolderNode(ServerNode,
                                                  ShareName,
                                                  SharePath);

                                  AddLocationItem(SharePath);
                                end;
                          end;
                    end;

                Inc(ShareInfo);
              end;
      finally

        if (Buffer <> nil) then
          NetApiBufferFree(Buffer);
      end;

      until (Status <> LW_ERROR_MORE_DATA);
      ServerNode.Expand(False);
      if ASelectServer then
        tvFolders.Selected := ServerNode;
    finally

      cbxLocations.Items.EndUpdate();
      tvFolders.Items.EndUpdate();
    end;

  finally

    FUpdatingUi := WasUpdating;
  end;
end;


procedure TLWFileBrowserExDlg.AddLocationItem(const APath: string);
var
  DisplayText: string;

begin

  if (Trim(APath) = '') or (FLocationPaths.IndexOf(APath) >= 0) then
    Exit;

  DisplayText := ExcludeTrailingPathDelimiter(APath);
  if IsUncPath(DisplayText) then
    Delete(DisplayText,
           1,
           2);
  FLocationPaths.Add(APath);
  cbxLocations.Items.Add(DisplayText);
end;


procedure TLWFileBrowserExDlg.AddCurrentLocationIfNeeded(const APath: string);
var
  LocationPath: string;
  LocationIndex: Integer;

begin

  // The combo represents the drive or network computer containing the folder.
  // Select by its stored path, never by a potentially duplicated display name.
  if IsUncPath(APath) then
      begin

        LocationPath := '\\' + GetRemoteHostName(APath);
        if KnownNetworkStations.IndexOf(LocationPath) < 0 then
          KnownNetworkStations.Add(LocationPath);
      end
  else
    LocationPath := IncludeTrailingPathDelimiter(ExtractFileDrive(ExpandFileName(APath)));

  if LocationPath = '' then
    Exit;
  AddLocationItem(LocationPath);
  LocationIndex := FLocationPaths.IndexOf(LocationPath);
  cbxLocations.ItemIndex := LocationIndex;
  FRootPath := LocationPath;
  UpdateIPv4Address(APath);
end;


procedure TLWFileBrowserExDlg.FileFilterDrawItem(Control: TWinControl;
                                                 Index: Integer;
                                                 Rect: TRect;
                                                 State: TOwnerDrawState);
var
  Text: string;

begin

  cbxFileFilter.Canvas.Font.Assign(cbxFileFilter.Font);
  cbxFileFilter.Canvas.Brush.Color := cbxFileFilter.Color;
  if (odSelected in State) and not (odComboBoxEdit in State) then
      begin

        cbxFileFilter.Canvas.Brush.Color := clHighlight;
        cbxFileFilter.Canvas.Font.Color := clHighlightText;
      end;
  cbxFileFilter.Canvas.FillRect(Rect);
  if (Index < 0) or (Index >= cbxFileFilter.Items.Count) then
    Exit;
  Text := cbxFileFilter.Items[Index];
  Inc(Rect.Left,
      4);
  Dec(Rect.Right,
      4);
  DrawTextW(cbxFileFilter.Canvas.Handle,
            PWideChar(WideString(Text)),
            Length(Text),
            Rect,
            DT_SINGLELINE or DT_VCENTER or DT_END_ELLIPSIS or DT_NOPREFIX);
end;


procedure TLWFileBrowserExDlg.InitFolderImages();
var
  Images: TImageList;
  Icon: TIcon;
  Info: TSHFileInfoW;
  Flags: UINT;
  I: Integer;

begin

  Images := TImageList.Create(Self);
  Images.Width := GetSystemMetrics(SM_CXSMICON);
  Images.Height := GetSystemMetrics(SM_CYSMICON);
  Icon := TIcon.Create();
  try
    for I := 0 to 1 do
        begin

          ZeroMemory(@Info,
                     SizeOf(Info));
          Flags := SHGFI_ICON or SHGFI_SMALLICON or SHGFI_USEFILEATTRIBUTES;
          if I = 1 then
            Flags := Flags or SHGFI_OPENICON;
          if SHGetFileInfoW(PWideChar(WideString('C:\')), FILE_ATTRIBUTE_DIRECTORY,
            Info, SizeOf(Info), Flags) <> 0 then
              begin

                Icon.Handle := Info.hIcon;
                Images.AddIcon(Icon);
              end;
        end;
    tvFolders.Images := Images;
  finally
    Icon.Free();
  end;
end;


function TLWFileBrowserExDlg.FolderNodePath(const ANode: TTreeNode): string;

begin

  Result := '';
  if Assigned(ANode) and Assigned(ANode.Data) then
    Result := TLWFolderData(ANode.Data).Path;
end;


function TLWFileBrowserExDlg.AddFolderNode(const AParent: TTreeNode;
                                           const ACaption: string;
                                           const APath: string): TTreeNode;
var
  Data: TLWFolderData;

begin

  Data := TLWFolderData.Create();
  try
    Data.Path := ExcludeTrailingPathDelimiter(APath);
    Result := tvFolders.Items.AddChild(AParent,
                                       ACaption);
    Result.Data := Data;
  except
    Data.Free();
    raise;
  end;
  Result.ImageIndex := 0;
  Result.SelectedIndex := 1;
  // A placeholder makes the expand button available until this branch is visited.
  tvFolders.Items.AddChild(Result,
                           '');
end;


function TLWFileBrowserExDlg.FindFolderChild(const AParent: TTreeNode;
                                             const APath: string): TTreeNode;
var
  Node: TTreeNode;

begin

  Result := nil;
  Node := AParent.GetFirstChild();
  while Assigned(Node) do
      begin

        if SameText(FolderNodePath(Node), ExcludeTrailingPathDelimiter(APath)) then
            begin

              Result := Node;
              Exit;
            end;
        Node := Node.GetNextSibling();
      end;
end;


procedure TLWFileBrowserExDlg.LoadFolderChildren(const ANode: TTreeNode);
var
  Data: TLWFolderData;
  Search: TSearchRec;
  Folders: TStringList;
  I: Integer;
  SearchPath: string;

begin

  if not Assigned(ANode) or not Assigned(ANode.Data) then
    Exit;
  Data := TLWFolderData(ANode.Data);
  if Data.Loaded then
    Exit;
  Folders := TStringList.Create();
  try
    SearchPath := IncludeTrailingPathDelimiter(Data.Path) + '*';
    if FindFirst(SearchPath, faDirectory, Search) = 0 then
    try
      repeat
        if ((Search.Attr and faDirectory) <> 0) and (Search.Name <> '.') and (Search.Name <> '..') then
          Folders.Add(Search.Name);
      until FindNext(Search) <> 0;
    finally
      FindClose(Search);
    end;
    Folders.Sort();
    ANode.DeleteChildren();
    for I := 0 to Folders.Count - 1 do
      AddFolderNode(ANode,
                    Folders[I],
                    IncludeTrailingPathDelimiter(Data.Path) + Folders[I]);
    Data.Loaded := True;
  finally
    Folders.Free();
  end;
end;


procedure TLWFileBrowserExDlg.SyncFolderTree();
var
  RootPath: string;
  TargetPath: string;
  Remaining: string;
  Part: string;
  Path: string;
  Node: TTreeNode;
  Child: TTreeNode;
  P: Integer;
  WasSyncing: Boolean;

begin

  if FCurrentDirectory = '' then
    Exit;
  WasSyncing := FSyncingTree;
  FSyncingTree := True;
  tvFolders.Items.BeginUpdate();
  try
    TargetPath := ExcludeTrailingPathDelimiter(FCurrentDirectory);
    if IsUncPath(TargetPath) then
      RootPath := '\\' + GetRemoteHostName(TargetPath)
    else
      RootPath := ExcludeTrailingPathDelimiter(ExtractFileDrive(TargetPath));
    Node := tvFolders.Items.GetFirstNode();
    if not Assigned(Node) or not SameText(FolderNodePath(Node), RootPath) then
        begin

          if IsNetworkServerPath(RootPath) then
            FillNetworkServerFolderList(RootPath,
                                        False)
          else
              begin

                tvFolders.Items.Clear();
                AddFolderNode(nil,
                              IncludeTrailingPathDelimiter(RootPath),
                              RootPath);
              end;
          Node := tvFolders.Items.GetFirstNode();
        end;
    if not Assigned(Node) then
      Exit;
    Remaining := Copy(TargetPath,
                      Length(RootPath) + 2,
                      MaxInt);
    Path := RootPath;
    while Remaining <> '' do
        begin

          P := Pos('\',
                   Remaining);
          if P = 0 then
            P := Length(Remaining) + 1;
          Part := Copy(Remaining,
                       1,
                       P - 1);
          Delete(Remaining,
                 1,
                 P);
          Path := IncludeTrailingPathDelimiter(Path) + Part;
          LoadFolderChildren(Node);
          Child := FindFolderChild(Node,
                                   Path);
          if not Assigned(Child) then
            Child := AddFolderNode(Node,
                                   Part,
                                   Path);
          Node.Expand(False);
          Node := Child;
        end;
    LoadFolderChildren(Node);
    Node.Expand(False);
    tvFolders.Selected := Node;
    Node.MakeVisible();
  finally
    tvFolders.Items.EndUpdate();
    FSyncingTree := WasSyncing;
  end;
end;


procedure TLWFileBrowserExDlg.FolderTreeChange(Sender: TObject;
                                               Node: TTreeNode);
var
  Path: string;

begin

  if FUpdatingUi or FSyncingTree or (csDestroying in ComponentState) then
    Exit;
  Path := FolderNodePath(Node);
  if Path = '' then
    Exit;
  if SameText(Path, ExcludeTrailingPathDelimiter(FCurrentDirectory)) then
    Exit;
  if not TrySetBrowserDirectory(Path, True) then
    SyncFolderTree();
end;


procedure TLWFileBrowserExDlg.FolderTreeExpanding(Sender: TObject;
                                                  Node: TTreeNode;
                                                  var AllowExpansion: Boolean);

begin

  LoadFolderChildren(Node);
  AllowExpansion := True;
end;


procedure TLWFileBrowserExDlg.FolderTreeDeletion(Sender: TObject;
                                                 Node: TTreeNode);

begin

  TLWFolderData(Node.Data).Free();
  Node.Data := nil;
end;


procedure TLWFileBrowserExDlg.ClearSelection();

begin

  FSelectedFile := '';
  FSelectedFilePath := '';
  FFileDuration := '';

  lblSelectedFile.Caption := 'Selected file:';
  lblSelectedFile.Hint := '';

  if (FSelectedFilter = fbxAudio) then
    lblDuration.Caption := 'Duration: 00:00:00'
  else
    lblDuration.Caption := 'Image preview';

  if Assigned(imgPreview.Picture) then
    imgPreview.Picture.Assign(nil);

  UpdateOkState();
end;


procedure TLWFileBrowserExDlg.UpdateOkState();

begin

  btnOk.Enabled := FileExists(FSelectedFilePath);
end;


procedure TLWFileBrowserExDlg.UpdatePreview();

begin

  if not Assigned(imgPreview) then
    Exit;

  imgPreview.Picture.Assign(nil);

  if (FSelectedFilePath = '') then
    Exit;

  if not FileExists(FSelectedFilePath) then
    Exit;

  if not IsGraphicFile(FSelectedFilePath) then
    Exit;

  try

    imgPreview.Picture.LoadFromFile(FSelectedFilePath);
  except

    imgPreview.Picture.Assign(nil);
  end;
end;


procedure TLWFileBrowserExDlg.UpdateDuration();
var
  Duration: Int64;

begin

  FFileDuration := '';

  if FSelectedFilter = fbxMedia then
      begin

        lblDuration.Caption := 'Drag selected files into the playlist';
        Exit;
      end;

  if (FSelectedFilter <> fbxAudio) then
      begin

        lblDuration.Caption := 'Image preview';
        Exit;
      end;

  if not IsAudioFile(FSelectedFilePath) then
      begin

        lblDuration.Caption := 'Duration: 00:00:00';
        Exit;
      end;

  Duration := 0;

  try

    GetFileDuration(PWideChar(WideString(FSelectedFilePath)),
                    Duration);

    FFileDuration := HnsTimeToStr(Duration,
                                  False);

    lblDuration.Caption := Format('Duration: %s',
                                  [FFileDuration]);
  except

    FFileDuration := '';
    lblDuration.Caption := 'Duration: 00:00:00';
  end;
end;


procedure TLWFileBrowserExDlg.SetSelectedFilter(AValue: TLWFileBrowserExFilter);

begin

  FSelectedFilter := AValue;

  case FSelectedFilter of
        fbxMedia:    begin
                       Caption := 'Browse media files';
                       cbxFileFilter.Filter := CLWMediaFilter;
                       pnlPreview.Visible := False;
                       SplitterPreview.Visible := False;
                       lblDuration.Caption := 'Drag selected files into the playlist';
                     end;

        fbxAudio:    begin
                       Caption := 'Select an audio file';
                       cbxFileFilter.Filter := CLWAudioFilter;
                       pnlPreview.Visible := False;
                       SplitterPreview.Visible := False;
                       lblDuration.Caption := 'Duration: 00:00:00';
                      end;

        fbxVideo:     begin
                        Caption := 'Select a video file';
                        cbxFileFilter.Filter := CLWVideoFilter;
                        pnlPreview.Visible := False;
                        SplitterPreview.Visible := False;
                        lblDuration.Caption := 'Duration: 00:00:00';
                      end;

        fbxPlayLists: begin
                        Caption := 'Select a playlist file';
                        cbxFileFilter.Filter := CLWPlayListFilter;
                        pnlPreview.Visible := False;
                        SplitterPreview.Visible := False;
                        lblDuration.Caption := 'Duration: 00:00:00';
                      end;



        fbxGraphics:  begin
                        Caption := 'Select an image file';
                        cbxFileFilter.Filter := CLWGraphicsFilter;
                        pnlPreview.Visible := True;
                        SplitterPreview.Visible := True;
                        lblDuration.Caption := 'Image preview';
                      end;
  end;

  ClearSelection();
end;


function TLWFileBrowserExDlg.GetSelectedFilter(): TLWFileBrowserExFilter;

begin

  Result := FSelectedFilter;
end;


function TLWFileBrowserExDlg.IsGraphicFile(const AFileName: string): Boolean;
var
  Ext: string;

begin

  Ext := LowerCase(ExtractFileExt(AFileName));

  Result := (Ext = '.jpg') or
    (Ext = '.jpeg') or
    (Ext = '.png') or
    (Ext = '.bmp');
end;


function TLWFileBrowserExDlg.IsAudioFile(const AFileName: string): Boolean;
var
  Ext: string;

begin

  Ext := LowerCase(ExtractFileExt(AFileName));

  Result := (Ext = '.mp3') or
    (Ext = '.wav') or
    (Ext = '.flac') or
    (Ext = '.ogg') or
    (Ext = '.m4a') or
    (Ext = '.aac') or
    (Ext = '.wma') or
    (Ext = '.opus');
end;


function TLWFileBrowserExDlg.IsUncPath(const APath: string): Boolean;

begin

  Result := Copy(Trim(APath),
                 1,
                 2) = '\\';
end;


function TLWFileBrowserExDlg.NormalizeDirectory(const ADirectory: string): string;

begin

  Result := Trim(ADirectory);

  if (Result = '') then
    Exit;

  if (Length(Result) = 2) and
    (Result[2] = ':') then
    Result := Result + '\';

  if (Length(Result) >= 3) and
    (Result[2] = ':') and
    (Result[3] <> '\') then
    Result := Copy(Result,
                   1,
                   2) + '\';
end;


function TLWFileBrowserExDlg.TrySetBrowserDirectory(const ADirectory: string;
                                                    const AShowError: Boolean): Boolean;
var
  Dir: string;

begin

  Result := False;
  Dir := NormalizeDirectory(ADirectory);

  if (Dir = '') then
    Exit;

  if IsNetworkServerPath(Dir) then
      begin

        FillNetworkServerFolderList(Dir);
        Exit(True);
      end;

  if not System.SysUtils.DirectoryExists(Dir) then
      begin

        if AShowError then
          MessageDlg('Directory not found:'#13#10 + Dir,
                     mtWarning,
                     [mbOk],
                     0);
        Exit;
      end;

  FUpdatingUi := True;

  try

    flbFiles.Directory := IncludeTrailingPathDelimiter(Dir);
    FCurrentDirectory := IncludeTrailingPathDelimiter(flbFiles.Directory);
    edtPath.Text := FCurrentDirectory;
    AddCurrentLocationIfNeeded(FCurrentDirectory);
    SyncFolderTree();
    ClearSelection();
  finally

    FUpdatingUi := False;
  end;

  Result := True;
end;


function TLWFileBrowserExDlg.GetDisplayPathFromLocationItem(const AText: string): string;
var
  P: Integer;

begin

  P := cbxLocations.Items.IndexOf(AText);
  if (P >= 0) and (P < FLocationPaths.Count) then
      begin

        Result := FLocationPaths[P];
        Exit;
      end;

  Result := Trim(AText);

  if (Result = '') then
    Exit;

  if IsUncPath(Result) then
    Exit;

  P := Pos('  ',
           Result);
  if (P > 0) then
    Result := Copy(Result,
                   1,
                   P - 1);
end;


function TLWFileBrowserExDlg.GetShellIconIndex(const APath: string;
                                               const AAttributes: DWORD;
                                               const AUseAttributes: Boolean): Integer;
var
  SFI: TSHFileInfo;
  Flags: UINT;

begin

  Result := 0;

  ZeroMemory(@SFI,
             SizeOf(SFI));

  Flags := SHGFI_SYSICONINDEX or SHGFI_SMALLICON;

  if AUseAttributes then
    Flags := Flags or SHGFI_USEFILEATTRIBUTES;

  if (SHGetFileInfo(PChar(APath),
                    AAttributes,
                    SFI,
                    SizeOf(SFI),
                    Flags) <> 0) then
    Result := SFI.iIcon;
end;


procedure TLWFileBrowserExDlg.DrawShellItem(ACanvas: TCanvas;
                                            const ARect: TRect;
                                            const AText: string;
                                            const AIconIndex: Integer;
                                            const ASelected: Boolean;
                                            const ABackgroundColor: TColor;
                                            const AFont: TFont);
var
  TextRect: TRect;
  IconY: Integer;
  Flags: UINT;

begin

  ACanvas.Font.Assign(AFont);
  ACanvas.Brush.Style := bsSolid;

  if ASelected then
      begin

        ACanvas.Brush.Color := clHighlight;
        ACanvas.Font.Color := clHighlightText;
      end
  else
      begin

        ACanvas.Brush.Color := ABackgroundColor;
        ACanvas.Font.Color := AFont.Color;
      end;

  ACanvas.FillRect(ARect);

  IconY := ARect.Top + (((ARect.Bottom - ARect.Top) - GetSystemMetrics(SM_CYSMICON)) div 2);

  if (FSmallSysImages <> 0) then
    ImageList_Draw(FSmallSysImages,
                   AIconIndex,
                   ACanvas.Handle,
                   ARect.Left + 4,
                   IconY,
                   ILD_TRANSPARENT);

  TextRect := ARect;
  TextRect.Left := TextRect.Left + 28;
  TextRect.Right := TextRect.Right - 4;

  Flags := DT_SINGLELINE or DT_VCENTER or DT_END_ELLIPSIS;

  DrawText(ACanvas.Handle,
           PChar(AText),
           Length(AText),
           TextRect,
           Flags);
end;


procedure TLWFileBrowserExDlg.cbxLocationsDrawItem(Control: TWinControl;
                                                   Index: Integer;
                                                   Rect: TRect;
                                                   State: TOwnerDrawState);
var
  TextValue: string;
  PathValue: string;
  IconIndex: Integer;

begin

  if (Index < 0) then
    Exit;

  TextValue := cbxLocations.Items[Index];
  PathValue := FLocationPaths[Index];

  if IsUncPath(PathValue) then
    IconIndex := GetShellIconIndex(PathValue,
                                   FILE_ATTRIBUTE_DIRECTORY,
                                   True)
  else
    IconIndex := GetShellIconIndex(PathValue,
                                   FILE_ATTRIBUTE_DIRECTORY,
                                   False);

  DrawShellItem(cbxLocations.Canvas,
                Rect,
                TextValue,
                IconIndex,
                odSelected in State,
                cbxLocations.Color,
                cbxLocations.Font);
end;


procedure TLWFileBrowserExDlg.btnNetStationsSearchClick(Sender: TObject);

begin

  StartNetworkStationDiscovery();
end;


procedure TLWFileBrowserExDlg.GetSelectedFiles(const AFiles: TStrings);
var
  I: Integer;
  Name: string;

begin

  AFiles.Clear();
  for I := 0 to flbFiles.Items.Count - 1 do
    if flbFiles.Selected[I] then
        begin

          Name := IncludeTrailingPathDelimiter(flbFiles.Directory) + flbFiles.Items[I];
          if FileExists(Name) then
            AFiles.Add(Name);
        end;
end;


procedure TLWFileBrowserExDlg.SetInitialDirectory(const ADirectory: string);

begin

  if (Trim(ADirectory) <> '') then
    TrySetBrowserDirectory(ADirectory,
                           False);
end;

//--------------------- External definitions ---------------------------------

const
  Netapi32Lib = 'Netapi32.dll';

{$WARN SYMBOL_PLATFORM OFF}

  function NetServerEnum;    external Netapi32Lib name 'NetServerEnum' {$IF COMPILERVERSION > 20.0} delayed {$ENDIF};
  function NetShareEnum;     external Netapi32Lib name 'NetShareEnum' {$IF COMPILERVERSION > 20.0} delayed {$ENDIF};
  function NetApiBufferFree; external Netapi32Lib name 'NetApiBufferFree' {$IF COMPILERVERSION > 20.0} delayed {$ENDIF};

{$WARN SYMBOL_PLATFORM ON}


initialization
  KnownNetworkStations := TStringList.Create;
  KnownNetworkStations.Sorted := True;
  KnownNetworkStations.CaseSensitive := False;

finalization
  KnownNetworkStations.Free;

end.
