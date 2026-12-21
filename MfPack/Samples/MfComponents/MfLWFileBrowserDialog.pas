// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfLWFileBrowserDialog.pas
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
unit MfLWFileBrowserDialog;

interface

uses

  {WinApi}
  WinApi.Windows,
  WinApi.WinSock,
  WinApi.Messages,
  WinApi.ShellAPI,
  WinApi.CommCtrl,
  WinApi.WinNetWk, // << do not remove!
  {System}
  System.SysUtils,
  System.Classes,
  System.Types,
  System.Masks,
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
  Vcl.Imaging.GIFImg,
  {MediaFoundationApi}
  WinApi.MediaFoundationApi.MfMetLib,
  WinApi.MediaFoundationApi.MfUtils,
  {Application}
  MfLWFileBrowserNetwork,
  MfLWFileBrowserRemote;

const

  CLWAudioFilter = 'Audio Files (*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus;*.m3u8)|*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus;*.m3u8|' +
    'MP3 Files (*.mp3)|*.mp3|' +
    'WAV Files (*.wav)|*.wav|' +
    'FLAC Files (*.flac)|*.flac|' +
    'OGG Files (*.ogg)|*.ogg|' +
    'M4A Files (*.m4a)|*.m4a|' +
    'AAC Files (*.aac)|*.aac|' +
    'WMA Files (*.wma)|*.wma|' +
    'Opus Files (*.opus)|*.opus|' +
    'M3U8 Playlist Files (*.m3u8)|*.m3u8|' +
    'All Files (*.*)|*.*';

  CLWVideoFilter = 'Video Files (*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm)|*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm|' +
    'MP4 files (*.mp4)|*.mp4|' +
    'M4V files (*.m4v)|*.m4v|' +
    'WMV files (*.wmv)|*.wmv|' +
    'AVI files (*.avi)|*.avi|' +
    'MOV files (*.mov)|*.mov|' +
    'MKV files (*.mkv)|*.mkv|' +
    'WEBM files (*.webm)|*.webm|' +
    'All files (*.*)|*.*';

  CLWPlayListFilter = 'Playlists (*.m3u8)|*.m3u8|' +
    'M3U8 Playlist Files (*.m3u8)|*.m3u8|' +
    'All Files (*.*)|*.*';

  CLWMediaFilter = 'Media and playlists (*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus;*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm;*.m3u8)|*.mp3;*.wav;*.flac;*.ogg;*.m4a;*.aac;*.wma;*.opus;*.mp4;*.m4v;*.wmv;*.avi;*.mov;*.mkv;*.webm;*.m3u8|' +
    'MP3 Files (*.mp3)|*.mp3|' +
    'WAV Files (*.wav)|*.wav|' +
    'FLAC Files (*.flac)|*.flac|' +
    'OGG Files (*.ogg)|*.ogg|' +
    'M4A Files (*.m4a)|*.m4a|' +
    'AAC Files (*.aac)|*.aac|' +
    'WMA Files (*.wma)|*.wma|' +
    'Opus Files (*.opus)|*.opus|' +
    'MP4 Files (*.mp4)|*.mp4|' +
    'M4V Files (*.m4v)|*.m4v|' +
    'WMV Files (*.wmv)|*.wmv|' +
    'AVI Files (*.avi)|*.avi|' +
    'MOV Files (*.mov)|*.mov|' +
    'MKV Files (*.mkv)|*.mkv|' +
    'WEBM Files (*.webm)|*.webm|' +
    'M3U8 Playlist Files (*.m3u8)|*.m3u8|' +
    'All Files (*.*)|*.*';

  CLWGraphicsFilter = 'Graphic Files (*.png;*.bmp;*.jpg;*.jpeg;*.gif)|*.png;*.bmp;*.jpg;*.jpeg;*.gif|' +
    'PNG Files (*.png)|*.png|' +
    'BMP Files (*.bmp)|*.bmp|' +
    'JPG Files (*.jpg;*.jpeg)|*.jpg;*.jpeg|' +
    'GIF Files (*.gif)|*.gif|' +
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

  // NETAPI --------------------------------------------------------------------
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
  // ---------------------------------------------------------------------------

type

  TLWFileBrowserExFilter = (fbxAudio,
                            fbxGraphics,
                            fbxVideo,
                            fbxPlayList,
                            fbxMedia);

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


  TLWFolderData = class

  public
    Path: string;
    Loaded: Boolean;
  end;

  TMfLWFileBrowserDialog = class(TForm)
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
    flbFiles: TMfLWRemoteFileListBox;
    pnlPreview: TPanel;
    lblPreview: TLabel;
    imgPreview: TImage;
    SplitterPreview: TSplitter;
    btnGo: TButton;
    btnOk: TButton;
    btnCancel: TButton;
    btnNewFolder: TButton;
    tmrRemoteLoads: TTimer;
    Label1: TLabel;

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure btnNewFolderClick(Sender: TObject);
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
    procedure RemoteLoadsTimer(Sender: TObject);
    procedure btnNetStationsSearchClick(Sender: TObject);

    procedure FolderTreeChange(Sender: TObject;
                               Node: TTreeNode);

    procedure FolderTreeExpanding(Sender: TObject;
                                  Node: TTreeNode;
                                  var AllowExpansion: Boolean);

    procedure FolderTreeDeletion(Sender: TObject;
                                 Node: TTreeNode);

  private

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
    FNetworkStationsFound: Integer;
    FAutoDiscoverNetwork: Boolean;
    FFastNetworkBrowsing: Boolean;
    FCustomFilter: string;
    FSelectFolder: Boolean;
    FRequiredFile: string;
    FAllowCreateFolder: Boolean;
    FNetworkFinder: TMfLWNetworkDiscoveryThread;
    FRemoteLoader: TMfLWRemoteLoader;
    FRemoteGeneration: Integer;
    FTreeSelectionPath: string;
    FNavigationPending: Boolean;
    FRemoteValid: Boolean;
    FPendingFolders: TStringList;
    FLoadStatus: string;
    FDiscoveryStatus: string;

    procedure BeginRemoteDirectory(const APath: string;
                                       AOperation: TMfLWRemoteOperation);
    procedure CancelRemoteLoads();
    procedure QueueRemoteChildren(ANode: TTreeNode);
    procedure ApplyRemoteResult(AResult: TMfLWRemoteSnapshot);
    procedure UpdateNetworkStatus();
    function GetLoading(): Boolean;
    function GetNetworkStatus(): string;

    // Leave code here for network scan example .
    // procedure NetworkDiscoveryFinished(Sender: TObject);
    procedure SetCustomFilter(const Value: string);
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

    constructor Create(AOwner: TComponent); override;
    constructor CreateConfigured(AOwner: TComponent; const AAutoDiscoverNetwork: Boolean;
                                   const AFastNetworkBrowsing: Boolean = False);

    property Loading: Boolean read GetLoading;
    property NetworkScanning: Boolean read FNetworkScanRunning;
    property NetworkStatus: string read GetNetworkStatus;

    function FolderNodePath(const ANode: TTreeNode): string;
    procedure SetInitialDirectory(const ADirectory: string);
    procedure ConfigureSelection(ASelectFolder: Boolean;
                                    const ARequiredFile: string;
                                    AAllowCreateFolder: Boolean);

  published

    property FileFilter: TLWFileBrowserExFilter read GetSelectedFilter write SetSelectedFilter default fbxAudio;
    property FileName: TFileName read FSelectedFile;
    property FileURI: string read FSelectedFilePath;
    property AudioDuration: string read FFileDuration;
    property CustomFilter: string read FCustomFilter write SetCustomFilter;
  end;

  function BrowseLWFileEx(const AOwner: TComponent;
                          const AFilter: TLWFileBrowserExFilter;
                          out AFileName: TFileName;
                          out AFileURI: string;
                          out AAudioDuration: string;
                          const AInitialDirectory: string = ''): Boolean;



implementation

type
  TLWComboBoxAccess = class(TCustomComboBox);

{$R *.dfm}

var
  // Accessed only on the VCL thread, including synchronized discovery callbacks.
  KnownNetworkStations: TStringList;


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
    if Masks.Count = 0 then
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


procedure TMfLWFileBrowserDialog.UpdateNetworkStatus();
begin

end;


function TMfLWFileBrowserDialog.GetNetworkStatus(): string;
begin

  if FLoadStatus <> '' then
    Result := FLoadStatus
  else
    Result := FDiscoveryStatus;
end;


function TMfLWFileBrowserDialog.GetLoading(): Boolean;
begin

  Result := FNavigationPending or (FPendingFolders.Count > 0);
end;


procedure TMfLWFileBrowserDialog.CancelRemoteLoads();
begin

  Inc(FRemoteGeneration);
  if Assigned(FRemoteLoader) then
    FRemoteLoader.Cancel(FRemoteGeneration);
  FPendingFolders.Clear();
  FNavigationPending := False;
  FLoadStatus := '';
end;


procedure TMfLWFileBrowserDialog.BeginRemoteDirectory(const APath: string;
                                                         AOperation: TMfLWRemoteOperation);
begin

  CancelRemoteLoads();
  if not Assigned(FRemoteLoader) then
    FRemoteLoader := TMfLWRemoteLoader.Create();
  FRemoteLoader.Cancel(FRemoteGeneration);
  FCurrentDirectory := ExcludeTrailingPathDelimiter(APath);
  FRemoteValid := False;
  FNavigationPending := True;
  FLoadStatus := 'Opening ' + FCurrentDirectory + '...';
  FUpdatingUi := True;
  try
    edtPath.Text := FCurrentDirectory;
    edtIPv4Address.Clear();
    flbFiles.LoadSnapshot(FCurrentDirectory,
                             nil);
    ClearSelection();
  finally
    FUpdatingUi := False;
  end;
  FRemoteLoader.Request(FRemoteGeneration,
                           AOperation,
                           FCurrentDirectory);
  tmrRemoteLoads.Enabled := True;
  UpdateNetworkStatus();
end;


procedure TMfLWFileBrowserDialog.QueueRemoteChildren(ANode: TTreeNode);
var
  Path: string;
  Operation: TMfLWRemoteOperation;

begin

  if FNavigationPending or not Assigned(ANode) or not Assigned(ANode.Data) then
    Exit;
  Path := FolderNodePath(ANode);
  if FPendingFolders.IndexOf(Path) >= 0 then
    Exit;
  if not Assigned(FRemoteLoader) then
    begin

      FRemoteLoader := TMfLWRemoteLoader.Create();
      FRemoteLoader.Cancel(FRemoteGeneration);
    end;
  FPendingFolders.Add(Path);
  if IsNetworkServerPath(Path) then
    Operation := roShares
  else
    Operation := roChildren;
  FRemoteLoader.Request(FRemoteGeneration,
                           Operation,
                           Path);
  FLoadStatus := 'Loading folders in ' + Path + '...';
  if ANode.Count = 1 then
    if FolderNodePath(ANode.GetFirstChild()) = '' then
      ANode.GetFirstChild().Text := 'Loading...';
  tmrRemoteLoads.Enabled := True;
  UpdateNetworkStatus();
end;


procedure TMfLWFileBrowserDialog.ApplyRemoteResult(AResult: TMfLWRemoteSnapshot);
var
  Node: TTreeNode;
  SelectedNode: TTreeNode;
  I: Integer;
  Index: Integer;
  ChildPath: string;
  Navigation: Boolean;
  WasSyncing: Boolean;
  WasUpdating: Boolean;

begin

  if AResult.Generation <> FRemoteGeneration then
    Exit;
  if AResult.Operation = roAddress then
    begin

      if SameText(AResult.Path,
                     ExcludeTrailingPathDelimiter(FCurrentDirectory)) then
        if AResult.Address <> '' then
          edtIPv4Address.Text := AResult.Address
        else
          edtIPv4Address.Text := 'Not found';
      Exit;
    end;

  Index := FPendingFolders.IndexOf(AResult.Path);
  Navigation := FNavigationPending and SameText(AResult.Path,
                                                   ExcludeTrailingPathDelimiter(FCurrentDirectory));
  if not Navigation and (Index < 0) then
    Exit;
  if Index >= 0 then
    FPendingFolders.Delete(Index);
  if Navigation then
    FNavigationPending := False;

  if AResult.ErrorText <> '' then
    begin

      FLoadStatus := 'Cannot open ' + AResult.Path + ': ' + AResult.ErrorText;
      UpdateOkState();
      UpdateNetworkStatus();
      Exit;
    end;

  WasSyncing := FSyncingTree;
  WasUpdating := FUpdatingUi;
  FSyncingTree := True;
  FUpdatingUi := True;
  SelectedNode := tvFolders.Selected;
  if Assigned(SelectedNode) and (FolderNodePath(SelectedNode) = '') then
    SelectedNode := nil;
  tvFolders.Items.BeginUpdate();
  try
    if Navigation then
      begin

        FRemoteValid := True;
        flbFiles.LoadSnapshot(AResult.Path,
                                 AResult.Files);
        AddCurrentLocationIfNeeded(AResult.Path);
        if IsNetworkServerPath(AResult.Path) then
          begin

            tvFolders.Items.Clear();
            AddFolderNode(nil,
                             AResult.Path,
                             AResult.Path);
          end
        else
          SyncFolderTree();
      end;
    Node := nil;
    for I := 0 to tvFolders.Items.Count - 1 do
      if SameText(FolderNodePath(tvFolders.Items[I]),
                     AResult.Path) then
        begin

          Node := tvFolders.Items[I];
          Break;
        end;
    if Assigned(Node) then
      begin

        // A worker carries paths, never tree-node pointers. Preserve existing
        // path nodes when expanding an ancestor of the selected directory.
        for I := Node.Count - 1 downto 0 do
          if FolderNodePath(Node[I]) = '' then
            Node[I].Delete();
        for I := 0 to AResult.Folders.Count - 1 do
          begin

            ChildPath := IncludeTrailingPathDelimiter(AResult.Path) + AResult.Folders[I];
            if not Assigned(FindFolderChild(Node,
                                               ChildPath)) then
              AddFolderNode(Node,
                               AResult.Folders[I],
                               ChildPath);
            if IsNetworkServerPath(AResult.Path) then
              AddLocationItem(ChildPath);
          end;
        TLWFolderData(Node.Data).Loaded := True;
        Node.Expand(False);
        if Navigation then
          begin

            FTreeSelectionPath := FolderNodePath(Node);
            tvFolders.Selected := Node;
            Node.MakeVisible();
          end
        else if Assigned(SelectedNode) then
          tvFolders.Selected := SelectedNode;
      end;
    if Navigation then
      begin

        ClearSelection();
        if not FFastNetworkBrowsing then
          begin

            edtIPv4Address.Text := 'Looking up...';
            FRemoteLoader.Request(FRemoteGeneration,
                                     roAddress,
                                     AResult.Path);
          end;
      end;
  finally
    tvFolders.Items.EndUpdate();
    FUpdatingUi := WasUpdating;
    FSyncingTree := WasSyncing;
  end;
  FLoadStatus := Format('Loaded %s: %d folders, %d files.',
                           [AResult.Path, AResult.Folders.Count, AResult.Files.Count]);
  UpdateOkState();
  UpdateNetworkStatus();
end;


procedure TMfLWFileBrowserDialog.RemoteLoadsTimer(Sender: TObject);
var
  Snapshot: TMfLWRemoteSnapshot;

begin

  if not Assigned(FRemoteLoader) then
    Exit;
  repeat
    Snapshot := FRemoteLoader.PopResult();
    if Snapshot = nil then
      Break;
    try
      ApplyRemoteResult(Snapshot);
    finally
      Snapshot.Free();
    end;
  until False;
  tmrRemoteLoads.Enabled := FRemoteLoader.Busy;
end;


function BrowseLWFileEx(const AOwner: TComponent;
                        const AFilter: TLWFileBrowserExFilter;
                        out AFileName: TFileName;
                        out AFileURI: string;
                        out AAudioDuration: string;
                        const AInitialDirectory: string = ''): Boolean;
var
  Dlg: TMfLWFileBrowserDialog;

begin

  AFileName := '';
  AFileURI := '';
  AAudioDuration := '';
  Dlg := TMfLWFileBrowserDialog.Create(AOwner);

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


procedure TMfLWFileBrowserDialog.DoShow;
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
  cbxFileFilter.StyleElements := cbxFileFilter.StyleElements - [seClient, seFont];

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

  if (TextHeight > RowHeight) then
    RowHeight := TextHeight;

  Canvas.Font.Assign(flbFiles.Font);
  TextHeight := Canvas.TextHeight('Wg');

  if (TextHeight > RowHeight) then
    RowHeight := TextHeight;

  IconHeight := GetSystemMetrics(SM_CYSMICON);

  if (FSmallSysImages <> 0) then
    ImageList_GetIconSize(FSmallSysImages,
                          IconWidth,
                          IconHeight);

  if (IconHeight > RowHeight) then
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

  tvFolders.Perform(TVM_SETITEMHEIGHT,
                    RowHeight,
                    0);

  flbFiles.ItemHeight := RowHeight;
  flbFiles.Perform(LB_SETITEMHEIGHT,
                   0,
                   RowHeight);
  inherited DoShow;
end;


constructor TMfLWFileBrowserDialog.Create(AOwner: TComponent);
begin

  FAutoDiscoverNetwork := True;

  inherited Create(AOwner);
end;


constructor TMfLWFileBrowserDialog.CreateConfigured(AOwner: TComponent;
                                                   const AAutoDiscoverNetwork: Boolean;
                                                   const AFastNetworkBrowsing: Boolean);
begin

  FAutoDiscoverNetwork := AAutoDiscoverNetwork;
  FFastNetworkBrowsing := AFastNetworkBrowsing;

  inherited Create(AOwner);
end;


procedure TMfLWFileBrowserDialog.FormCreate(Sender: TObject);
var
  I: Integer;

begin

  FPendingFolders := TStringList.Create();
  FPendingFolders.CaseSensitive := False;
  FDiscoveryStatus := 'Shared computers are discovered automatically when enabled.';
  btnNewFolder.Visible := False;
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

  if FAutoDiscoverNetwork then
    StartNetworkStationDiscovery();

  if not TrySetBrowserDirectory(ExtractFilePath(ParamStr(0)),
                                                False) then
    TrySetBrowserDirectory('C:\',
                           False);


  UpdateOkState();
end;


procedure TMfLWFileBrowserDialog.FormDestroy(Sender: TObject);

begin

  tmrRemoteLoads.Enabled := False;
  FreeAndNil(FRemoteLoader);
  FreeAndNil(FPendingFolders);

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


procedure TMfLWFileBrowserDialog.btnCancelClick(Sender: TObject);

begin

  ModalResult := mrCancel;
end;


procedure TMfLWFileBrowserDialog.btnOkClick(Sender: TObject);
begin

  UpdateOkState();
  if not btnOk.Enabled then
    Exit;
  if FSelectFolder then
    begin
      FSelectedFilePath := ExcludeTrailingPathDelimiter(FCurrentDirectory);
      FSelectedFile := ExtractFileName(FSelectedFilePath);
    end;
  ModalResult := mrOk;
end;

procedure TMfLWFileBrowserDialog.btnGoClick(Sender: TObject);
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


procedure TMfLWFileBrowserDialog.cbxLocationsSelect(Sender: TObject);

begin

  if FUpdatingUi then
    Exit;

  if (cbxLocations.ItemIndex < 0) or (cbxLocations.ItemIndex >= FLocationPaths.Count) then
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


function TMfLWFileBrowserDialog.GetRemoteHostName(const APath: string): string;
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
  if (Length(PathText) >= 2) and (PathText[2] = ':') and (GetDriveType(PChar(Copy(PathText,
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


function TMfLWFileBrowserDialog.GetLocalHostName(): string;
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


function TMfLWFileBrowserDialog.TryResolveIPv4Address(const AHostName: string;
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
      (HostEntry^.h_addrtype <> AF_INET) or not
       Assigned(HostEntry^.h_addr_list) or not
       Assigned(HostEntry^.h_addr_list^) then
      Exit;

    Address := PInAddr(HostEntry^.h_addr_list^);
    AIPv4Address := string(AnsiString(inet_ntoa(Address^)));
    Result := AIPv4Address <> '';

  finally

    WSACleanup();
  end;
end;


procedure TMfLWFileBrowserDialog.UpdateIPv4Address(const APath: string);
var
  HostName: string;
  IPv4Address: string;
  PathText: string;

begin

  edtIPv4Address.Clear();
  if FFastNetworkBrowsing or MfLWIsRemotePath(APath) then
    Exit;
  HostName := GetRemoteHostName(APath);

  { A drive path without a remote host belongs to this computer. }
  if (HostName = '') then
    begin

      PathText := GetDisplayPathFromLocationItem(APath);

      if (Length(PathText) >= 2) and (PathText[2] = ':') then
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


procedure TMfLWFileBrowserDialog.edtPathKeyDown(Sender: TObject;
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


procedure TMfLWFileBrowserDialog.flbFilesChange(Sender: TObject);

begin

  if FUpdatingUi or FNavigationPending then
    Exit;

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


procedure TMfLWFileBrowserDialog.flbFilesDblClick(Sender: TObject);

begin

  if btnOk.Enabled then
    btnOkClick(Sender);
end;


// Scan network for network stations (>= Win 10)
procedure TMfLWFileBrowserDialog.StartNetworkStationDiscovery();

begin

  if FNetworkScanRunning then
    Exit;

  if Assigned(FNetworkFinder) then
    Exit;

  if not GetLoading() then
    FLoadStatus := '';
  FNetworkScanRunning := True;
  FNetworkStationsFound := 0;

  FDiscoveryStatus := 'Scanning for shared computers. Results appear in Location.';
  FNetworkFinder := TMfLWNetworkDiscoveryThread.Create();
  FNetworkFinder.FreeOnTerminate := True;
  FNetworkFinder.OnStationFound := NetworkStationFound;
  FNetworkFinder.OnFinished := NetworkDiscoveryFinished;
  FNetworkFinder.Start();
  UpdateNetworkStatus();
end;


procedure TMfLWFileBrowserDialog.InitSystemImageList();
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


procedure TMfLWFileBrowserDialog.FillLocationCombo();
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
        if (DriveType in [DRIVE_FIXED, DRIVE_REMOVABLE, DRIVE_CDROM, DRIVE_RAMDISK]) and SetThreadErrorMode(SEM_FAILCRITICALERRORS,
                             PreviousErrorMode) then
        try
          FillChar(VolumeName,
                   SizeOf(VolumeName),
                   0);

          if GetVolumeInformation(PChar(Root),
                                  @VolumeName[0],
                                  Length(VolumeName),
                                  nil,
                                  MaximumComponentLength,
                                  FileSystemFlags,
                                  nil,
                                  0) and (VolumeName[0] <> #0) then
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

            if WNetGetConnection(PChar(Copy(Root, 1, 2)),
                                 @RemoteName[0],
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


function TMfLWFileBrowserDialog.IsNetworkServerPath(const ARemoteName: string): Boolean;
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


function TMfLWFileBrowserDialog.IsSelectableNetworkShare(const ARemoteName: string): Boolean;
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


procedure TMfLWFileBrowserDialog.NetworkStationFound(const AStation: string);

begin

  if (KnownNetworkStations.IndexOf(AStation) < 0) then
    KnownNetworkStations.Add(AStation);

  AddLocationItem(AStation);
  Inc(FNetworkStationsFound);
  FDiscoveryStatus := Format('Scanning: %d shared computers found. Open Location to choose one.',
                                      [FNetworkStationsFound]);
  UpdateNetworkStatus();
end;


procedure TMfLWFileBrowserDialog.NetworkDiscoveryFinished(Sender: TObject);

begin

  FNetworkScanRunning := False;
  FNetworkFinder := nil; // FreeOnTerminate owns the finished worker.

  if (FNetworkStationsFound = 0) then
    FDiscoveryStatus := 'No shared computers found. Enter a known UNC path.'
  else
    FDiscoveryStatus := Format('%d shared computers found. Open Location to choose one.',
                                        [FNetworkStationsFound]);
  UpdateNetworkStatus();
end;


procedure TMfLWFileBrowserDialog.CollectNetworkResourcesToStrings(const AResource: PNetResource;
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

                if (IsNetworkServerPath(RemoteName) or IsSelectableNetworkShare(RemoteName)) and (AItems.IndexOf(RemoteName) < 0) then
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


procedure TMfLWFileBrowserDialog.FillNetworkServerFolderList(const AServerName: string;
                                                               const ASelectServer: Boolean);
var
  ServerPath: string;

begin

  ServerPath := ExcludeTrailingPathDelimiter(Trim(AServerName));
  if not IsNetworkServerPath(ServerPath) then
    Exit;
  if ASelectServer then
    BeginRemoteDirectory(ServerPath, roShares)
  else
    begin

      tvFolders.Items.Clear();
      AddFolderNode(nil, ServerPath, ServerPath);
    end;
end;


procedure TMfLWFileBrowserDialog.AddLocationItem(const APath: string);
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


procedure TMfLWFileBrowserDialog.AddCurrentLocationIfNeeded(const APath: string);
var
  LocationPath: string;
  LocationIndex: Integer;

begin

  // The combo represents the drive or network computer containing the folder.
  // Select by its stored path, never by a potentially duplicated display name.
  if IsUncPath(APath) then
    begin
      LocationPath := '\\' + GetRemoteHostName(APath);
      if (KnownNetworkStations.IndexOf(LocationPath) < 0) then
        KnownNetworkStations.Add(LocationPath);
    end
  else
    LocationPath := IncludeTrailingPathDelimiter(ExtractFileDrive(ExpandFileName(APath)));

  if (LocationPath = '') then
    Exit;

  AddLocationItem(LocationPath);
  LocationIndex := FLocationPaths.IndexOf(LocationPath);
  cbxLocations.ItemIndex := LocationIndex;
  FRootPath := LocationPath;
  UpdateIPv4Address(APath);
end;


procedure TMfLWFileBrowserDialog.FileFilterDrawItem(Control: TWinControl;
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


procedure TMfLWFileBrowserDialog.InitFolderImages();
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

        if SHGetFileInfoW(PWideChar(WideString('C:\')),
                          FILE_ATTRIBUTE_DIRECTORY,
                          Info,
                          SizeOf(Info),
                          Flags) <> 0 then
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


function TMfLWFileBrowserDialog.FolderNodePath(const ANode: TTreeNode): string;

begin

  Result := '';
  if Assigned(ANode) and Assigned(ANode.Data) then
    Result := TLWFolderData(ANode.Data).Path;
end;


function TMfLWFileBrowserDialog.AddFolderNode(const AParent: TTreeNode;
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


function TMfLWFileBrowserDialog.FindFolderChild(const AParent: TTreeNode;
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


procedure TMfLWFileBrowserDialog.LoadFolderChildren(const ANode: TTreeNode);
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
  if MfLWIsRemotePath(Data.Path) then
    begin

      if not FSyncingTree then
        QueueRemoteChildren(ANode);
      Exit;
    end;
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


procedure TMfLWFileBrowserDialog.SyncFolderTree();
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
      RootPath := ExcludeTrailingPathDelimiter(ExtractFileDrive(TargetPath))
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
        if not MfLWIsRemotePath(TargetPath) then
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
    FTreeSelectionPath := FolderNodePath(Node);
    tvFolders.Selected := Node;
    Node.MakeVisible();
  finally
    tvFolders.Items.EndUpdate();
    FSyncingTree := WasSyncing;
  end;
end;


procedure TMfLWFileBrowserDialog.FolderTreeChange(Sender: TObject;
                                               Node: TTreeNode);
var
  Path: string;

begin

  if FUpdatingUi or FSyncingTree or (csDestroying in ComponentState) then
    Exit;
  if Node <> tvFolders.Selected then
    Exit;
  Path := FolderNodePath(Node);
  if SameText(Path, FTreeSelectionPath) then
    Exit;
  FTreeSelectionPath := Path;
  if Path = '' then
    Exit;
  if SameText(Path, ExcludeTrailingPathDelimiter(FCurrentDirectory)) then
    Exit;
  if not TrySetBrowserDirectory(Path, True) then
    SyncFolderTree();
end;


procedure TMfLWFileBrowserDialog.FolderTreeExpanding(Sender: TObject;
                                                  Node: TTreeNode;
                                                  var AllowExpansion: Boolean);
var
  WasSyncing: Boolean;
begin

  AllowExpansion := True;
  if MfLWIsRemotePath(FolderNodePath(Node)) then
    begin

      if not FSyncingTree then
        LoadFolderChildren(Node);
      Exit;
    end;
  if FFastNetworkBrowsing and FSyncingTree then
    Exit;
  WasSyncing := FSyncingTree;
  if FFastNetworkBrowsing then
    FSyncingTree := True;
  try
    LoadFolderChildren(Node);
  finally
    FSyncingTree := WasSyncing;
  end;
  if FFastNetworkBrowsing and not WasSyncing then
    SyncFolderTree();
end;

procedure TMfLWFileBrowserDialog.FolderTreeDeletion(Sender: TObject;
                                                 Node: TTreeNode);

begin

  TLWFolderData(Node.Data).Free();
  Node.Data := nil;
end;


procedure TMfLWFileBrowserDialog.ClearSelection();

begin

  FSelectedFile := '';
  FSelectedFilePath := '';
  FFileDuration := '';

  lblSelectedFile.Caption := 'Selected file:';
  lblSelectedFile.Hint := '';

  if (FSelectedFilter in [fbxAudio, fbxMedia]) then
    lblDuration.Caption := 'Duration: 00:00:00'
  else if (FSelectedFilter = fbxGraphics) then
    lblDuration.Caption := 'Image preview'
  else
    lblDuration.Caption := '';

  if Assigned(imgPreview.Picture) then
    imgPreview.Picture.Assign(nil);

  UpdateOkState();
end;


procedure TMfLWFileBrowserDialog.UpdateOkState();
begin

  if MfLWIsRemotePath(FCurrentDirectory) then
    begin

      btnNewFolder.Enabled := FRemoteValid and not FNavigationPending and
                              not IsNetworkServerPath(FCurrentDirectory);
      if FSelectFolder then
        begin

          btnOk.Enabled := btnNewFolder.Enabled;
          if FRequiredFile <> '' then
            begin

              btnOk.Enabled := btnOk.Enabled and flbFiles.SnapshotContains(FRequiredFile);
              if btnOk.Enabled then
                lblDuration.Caption := FRequiredFile + ' found'
              else
                lblDuration.Caption := 'No ' + FRequiredFile + ' in this folder';
            end
          else
            lblDuration.Caption := 'Select this folder, or open a subfolder.';
        end
      else
        btnOk.Enabled := FRemoteValid and not FNavigationPending and
                         (FSelectedFile <> '') and flbFiles.SnapshotContains(FSelectedFile);
      if FNavigationPending then
        lblDuration.Caption := 'Loading folder...';
      Exit;
    end;

  if FSelectFolder then
    begin
      btnOk.Enabled := (FCurrentDirectory <> '') and not IsNetworkServerPath(FCurrentDirectory);
      btnNewFolder.Enabled := btnOk.Enabled;
      if FRequiredFile <> '' then
        begin
          btnOk.Enabled := btnOk.Enabled and
            FileExists(IncludeTrailingPathDelimiter(FCurrentDirectory) + FRequiredFile);
          if btnOk.Enabled then
            lblDuration.Caption := FRequiredFile + ' found'
          else
            lblDuration.Caption := 'No ' + FRequiredFile + ' in this folder';
        end
      else
        lblDuration.Caption := 'Select this folder, or open a subfolder.';
    end
  else
    btnOk.Enabled := FileExists(FSelectedFilePath);
end;

procedure TMfLWFileBrowserDialog.UpdatePreview();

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


procedure TMfLWFileBrowserDialog.UpdateDuration();
var
  Duration: Int64;

begin

  FFileDuration := '';

  if (FCustomFilter <> '') or FSelectFolder or not (FSelectedFilter in [fbxAudio, fbxMedia]) then
    begin

      if (FSelectedFilter = fbxGraphics) then
        lblDuration.Caption := 'Image preview'
      else
        lblDuration.Caption := '';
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


procedure TMfLWFileBrowserDialog.SetSelectedFilter(AValue: TLWFileBrowserExFilter);

begin

  FSelectedFilter := AValue;

  case FSelectedFilter of
    fbxAudio:
      begin
        Caption := 'Select an audio file';
        cbxFileFilter.Filter := CLWAudioFilter;
      end;

    fbxGraphics:
      begin
        Caption := 'Select an image file';
        cbxFileFilter.Filter := CLWGraphicsFilter;
      end;

    fbxVideo:
      begin
        Caption := 'Select a video file';
        cbxFileFilter.Filter := CLWVideoFilter;
      end;

    fbxPlayList:
      begin
        Caption := 'Select a playlist';
        cbxFileFilter.Filter := CLWPlayListFilter;
      end;

    fbxMedia:
      begin
        Caption := 'Select a media file or playlist';
        cbxFileFilter.Filter := CLWMediaFilter;
      end;
  end;

  if FCustomFilter <> '' then
    cbxFileFilter.Filter := FCustomFilter;
  cbxFileFilter.ItemIndex := 0;
  flbFiles.Mask := cbxFileFilter.Mask;
  pnlPreview.Visible := FSelectedFilter = fbxGraphics;
  SplitterPreview.Visible := pnlPreview.Visible;

  ClearSelection();
end;


function TMfLWFileBrowserDialog.GetSelectedFilter(): TLWFileBrowserExFilter;

begin

  Result := FSelectedFilter;
end;


function TMfLWFileBrowserDialog.IsGraphicFile(const AFileName: string): Boolean;
var
  Ext: string;

begin

  Ext := LowerCase(ExtractFileExt(AFileName));

  Result := (Ext = '.jpg') or
    (Ext = '.jpeg') or
    (Ext = '.png') or
    (Ext = '.bmp') or
    (Ext = '.gif');
end;


function TMfLWFileBrowserDialog.IsAudioFile(const AFileName: string): Boolean;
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


function TMfLWFileBrowserDialog.IsUncPath(const APath: string): Boolean;

begin

  Result := Copy(Trim(APath),
                 1,
                 2) = '\\';
end;


function TMfLWFileBrowserDialog.NormalizeDirectory(const ADirectory: string): string;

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


function TMfLWFileBrowserDialog.TrySetBrowserDirectory(const ADirectory: string;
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

  if MfLWIsRemotePath(Dir) then
    begin

      BeginRemoteDirectory(Dir, roDirectory);
      Exit(True);
    end;

  CancelRemoteLoads();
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

    flbFiles.LoadLocalDirectory(Dir);
    FRemoteValid := True;
    FCurrentDirectory := IncludeTrailingPathDelimiter(flbFiles.Directory);
    edtPath.Text := FCurrentDirectory;
    AddCurrentLocationIfNeeded(FCurrentDirectory);
    SyncFolderTree();
    ClearSelection();
  finally

    FUpdatingUi := False;
  end;

  UpdateNetworkStatus();
  Result := True;
end;


function TMfLWFileBrowserDialog.GetDisplayPathFromLocationItem(const AText: string): string;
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


function TMfLWFileBrowserDialog.GetShellIconIndex(const APath: string;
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

  if AUseAttributes or MfLWIsRemotePath(APath) then
    Flags := Flags or SHGFI_USEFILEATTRIBUTES;

  if (SHGetFileInfo(PChar(APath),
    AAttributes,
    SFI,
    SizeOf(SFI),
    Flags) <> 0) then
    Result := SFI.iIcon;
end;


procedure TMfLWFileBrowserDialog.DrawShellItem(ACanvas: TCanvas;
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


procedure TMfLWFileBrowserDialog.cbxLocationsDrawItem(Control: TWinControl;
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


procedure TMfLWFileBrowserDialog.btnNetStationsSearchClick(Sender: TObject);

begin

  StartNetworkStationDiscovery();
end;


procedure TMfLWFileBrowserDialog.SetCustomFilter(const Value: string);
begin

  FCustomFilter := Value;
  SetSelectedFilter(FSelectedFilter);
end;


procedure TMfLWFileBrowserDialog.ConfigureSelection(ASelectFolder: Boolean;
                                                       const ARequiredFile: string;
                                                       AAllowCreateFolder: Boolean);
begin

  if ASelectFolder and (ARequiredFile <> '') and ((ExtractFileName(ARequiredFile) <> ARequiredFile) or
     (Pos('/', ARequiredFile) > 0) or (Pos('\', ARequiredFile) > 0) or (Pos(':', ARequiredFile) > 0)) then
    raise EArgumentException.Create('RequiredFile must be a file name without a path.');
  FSelectFolder := ASelectFolder;
  if FSelectFolder then
    FRequiredFile := ARequiredFile
  else
    FRequiredFile := '';
  FAllowCreateFolder := FSelectFolder and AAllowCreateFolder;
  btnNewFolder.Visible := FSelectFolder and FAllowCreateFolder;
  if FSelectFolder then
    btnOk.Caption := 'Select folder'
  else
    btnOk.Caption := 'Ok';
  flbFiles.ItemIndex := -1;
  SetSelectedFilter(FSelectedFilter);
end;


procedure TMfLWFileBrowserDialog.btnNewFolderClick(Sender: TObject);
var
  Name: string;
  Path: string;
begin

  if not FSelectFolder or not FAllowCreateFolder or (FCurrentDirectory = '') or
     IsNetworkServerPath(FCurrentDirectory) then
    Exit;

  Name := '';

  if not InputQuery('New folder', 'Folder name:', Name) then
    Exit;

  if (Trim(string(Name)) = '') or (string(Name) = '.') or (string(Name) = '..') or
     (ExtractFileName(string(Name)) <> string(Name)) or (Pos('/', string(Name)) > 0) or
     (Pos('\', string(Name)) > 0) or (Pos(':', string(Name)) > 0) then
    begin
      lblDuration.Caption := 'Enter a single folder name.';
      Exit;
    end;

  Path := IncludeTrailingPathDelimiter(FCurrentDirectory) + string(Name);
  if MfLWIsRemotePath(Path) then
    begin

      BeginRemoteDirectory(Path, roCreate);
      Exit;
    end;

  if System.SysUtils.DirectoryExists(Path) then
    begin
      lblDuration.Caption := 'That folder already exists.';
      Exit;
    end;

  if System.SysUtils.ForceDirectories(Path) then
    TrySetBrowserDirectory(Path, True)
  else
    lblDuration.Caption := 'Could not create the folder.';
end;

procedure TMfLWFileBrowserDialog.SetInitialDirectory(const ADirectory: string);

begin

  if (Trim(ADirectory) <> '') then
    TrySetBrowserDirectory(ADirectory,
                           False);
end;


//--------------------- External definitions -----------------------------------

const
  Netapi32Lib = 'Netapi32.dll';

{$WARN SYMBOL_PLATFORM OFF}

function NetServerEnum;    external Netapi32Lib name 'NetServerEnum' {$IF COMPILERVERSION > 20.0} delayed {$ENDIF};
function NetShareEnum;     external Netapi32Lib name 'NetShareEnum' {$IF COMPILERVERSION > 20.0} delayed {$ENDIF};
function NetApiBufferFree; external Netapi32Lib name 'NetApiBufferFree' {$IF COMPILERVERSION > 20.0} delayed {$ENDIF};

{$WARN SYMBOL_PLATFORM ON}

initialization
  RegisterClass(TMfLWRemoteFileListBox);
  KnownNetworkStations := TStringList.Create;
  KnownNetworkStations.Sorted := True;
  KnownNetworkStations.CaseSensitive := False;

finalization
  UnRegisterClass(TMfLWRemoteFileListBox);
  KnownNetworkStations.Free;

end.
