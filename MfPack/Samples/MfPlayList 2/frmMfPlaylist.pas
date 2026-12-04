// FactoryX
//
// Copyright: © FactoryX. All rights reserved.
//
// Project: MfPack - Shared
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: frmMfPlaylist.pas
// Kind: Pascal / Delphi unit
// Release date: 26-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
// Description: This sample is based on Microsoft's "Sequencer Source Example",
//              translated to a VCL interface for the sequencer-source playlist walkthrough.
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
unit frmMfPlaylist;

// Native Windows dialogs are intentional in this Windows-only form.
{$WARN SYMBOL_PLATFORM OFF}

interface

uses

  {WinApi}
  WinApi.Windows,
  WinApi.Messages,
  Winapi.ShellAPI,
  {System}
  System.SysUtils,
  System.Types,
  System.UITypes,
  System.Classes,
  {Vcl}
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Vcl.Dialogs,
  Vcl.Menus,
  {Application}
  LWFileBrowserExDlg,
  RDJ.FilenameParser,
  MfArtworkCaption,
  MfPlaylistFile,
  MfPlaylistOutputSettings,
  MfPlaylistRemote,
  MfPlaylistReceiverVolume,
  frmMfPlaylistCastSettings,
  frmMfPlaylistHeosSettings,
  MfPlaylistPlayer;

type

  TMfPlaylistForm = class(TForm)
    pnlOutput: TPanel;
    lblOutput: TLabel;
    cbxOutput: TComboBox;
    btnCastSettings: TButton;
    btnHeosSettings: TButton;
    lblOutputStatus: TLabel;
    mnuView: TMenuItem;
    mnuShowLog: TMenuItem;
    pnlTransport: TPanel;
    btnPlay: TButton;
    btnPause: TButton;
    btnStop: TButton;
    btnPlaySelected: TButton;
    lblState: TLabel;
    pnlLog: TPanel;
    lblLog: TLabel;
    memLog: TMemo;
    pnlContent: TPanel;
    pnlPlaylist: TPanel;
    lblPlaylist: TLabel;
    lstPlaylist: TListBox;
    pnlEdit: TPanel;
    btnAdd: TButton;
    btnRemove: TButton;
    btnClear: TButton;
    btnUp: TButton;
    btnDown: TButton;
    Splitter: TSplitter;
    pnlPreview: TPanel;
    lblPreview: TLabel;
    pnlVideo: TPanel;
    pnlArtwork: TPanel;
    imgArtwork: TImage;
    pmProgress: TPopupMenu;
    mnuPlayFromHere: TMenuItem;
    PositionTimer: TTimer;
    PlaylistMenu: TMainMenu;
    mnuFile: TMenuItem;
    mnuNewPlaylist: TMenuItem;
    mnuOpenPlaylist: TMenuItem;
    mnuSavePlaylist: TMenuItem;
    mnuSavePlaylistAs: TMenuItem;
    OpenPlaylistDialog: TFileOpenDialog;
    SavePlaylistDialog: TFileSaveDialog;
    lblCurrent: TLabel;
    prbSegment: TProgressBar;
    lblTime: TLabel;
    trkReceiverVolume: TTrackBar;
    lblReceiverVolume: TLabel;
    btnBuild: TButton;
    btnRelease: TButton;
    Bevel1: TBevel;
    chkLoop: TCheckBox;
    chkShuffle: TCheckBox;

    procedure PlaylistStartDrag(Sender: TObject;
                                var DragObject: TDragObject);

    procedure PlaylistEndDrag(Sender: TObject;
                              Target: TObject;
                              X,
                              Y: Integer);

    procedure PlaylistDragOver(Sender,
                               Source: TObject;
                               X,
                               Y: Integer;
                               State: TDragState;
                               var Accept: Boolean);

    procedure PlaylistDragDrop(Sender,
                               Source: TObject;
                               X,
                               Y: Integer);

    procedure NewPlaylistClick(Sender: TObject);
    procedure OpenPlaylistClick(Sender: TObject);
    procedure SavePlaylistClick(Sender: TObject);
    procedure SavePlaylistAsClick(Sender: TObject);

    procedure FormCloseQuery(Sender: TObject;
                             var CanClose: Boolean);

    procedure OutputModeChanged(Sender: TObject);
    procedure CastSettingsClick(Sender: TObject);
    procedure HeosSettingsClick(Sender: TObject);
    procedure ShowLogClick(Sender: TObject);
    procedure ReceiverVolumeChanged(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure AddClick(Sender: TObject);
    procedure RemoveClick(Sender: TObject);
    procedure ClearClick(Sender: TObject);
    procedure UpClick(Sender: TObject);
    procedure DownClick(Sender: TObject);
    procedure PlaybackModeChanged(Sender: TObject);
    procedure BuildClick(Sender: TObject);
    procedure PlayClick(Sender: TObject);
    procedure PauseClick(Sender: TObject);
    procedure StopClick(Sender: TObject);
    procedure PlaySelectedClick(Sender: TObject);
    procedure ReleaseClick(Sender: TObject);
    procedure SelectionChanged(Sender: TObject);
    procedure PositionTimerTimer(Sender: TObject);
    procedure PlayFromHereClick(Sender: TObject);
    procedure ProgressMouseDown(Sender: TObject;
                                Button: TMouseButton;
                                Shift: TShiftState;
                                X: Integer;
                                Y: Integer);
    procedure ProgressContextPopup(Sender: TObject;
                                   MousePos: TPoint;
                                   var Handled: Boolean);

  private
    FRemote: TPlaylistRemote;
    FInjectedCastSession: IPlaylistCastSession;
    FInjectedVolumeConnection: IPlaylistVolumeConnection;
    FReceiverVolume: TPlaylistReceiverVolume;
    FUpdatingReceiverVolume: Boolean;
    FReceiverVolumeAvailable: Boolean;
    FReceiverVolumeError: HRESULT;
    FOutputSettings: TPlaylistOutputSettings;
    FLogEnabled: Boolean;
    FSettingsError: string;
    FUpdatingOutput: Boolean;
    FLoopPlayAllowed: Boolean;
    FPendingShuffleFiles: TStringList;
    FPendingShuffleRows: TPlaylistRowMap;
    FShuffleRequested: Boolean;
    FShuffleBoundary: Boolean;
    FPlaybackSubset: Boolean;
    FNeedFullPlayback: Boolean;
    FStartAfterBuild: Boolean;
    FStartRow: Integer;
    FStartOffsetAfterBuild: Int64;
    FCastStartSerial: Cardinal;
    FCastStartSegment: Integer;
    FCastStartOffset: Int64;
    FCastPreviewPending: Boolean;
    FPlayer: TMfPlaylistPlayer;
    FFileBrowser: TLWFileBrowserExDlg;
    FFiles: TStringList;
    FSegmentRows: TPlaylistRowMap;
    FRowTrackCounts: TPlaylistRowMap;
    FPlaylistFileName: string;
    FPlaylistModified: Boolean;
    FClosing: Boolean;
    FPlaylistsDirectory: string;
    FDragIndex: Integer;
    FNotifyWindow: HWND;
    FListWindowProc: TWndMethod;
    FDropListHandle: HWND;
    FVideoWindowProc: TWndMethod;
    FPreviewIndex: Integer;
    FArtworkFileName: string;
    FCastArtworkFileName: string;
    FCastArtworkFiles: TStringList;
    FUsingDefaultArtwork: Boolean;
    FArtworkArtist: string;
    FArtworkTitle: string;
    FArtworkCaptionRendered: Boolean;
    FSeekIndex: Integer;
    FSeekOffset: Int64;

    function StartPlaybackSegment(const ASegment: Integer;
                                  const AOffset100ns: Int64 = 0): HRESULT;
    procedure RefreshReceiverVolume();
    procedure BuildFullPlayback(const AStart: Boolean;
                                const ASelectedRow: Integer);
    procedure PrepareLiveShuffle();
    procedure StartPendingShuffle(const AOffset100ns: Int64 = 0);
    procedure PrepareCastSegment(const ASegment: Integer;
                                 const AOffset100ns: Int64 = 0);
    procedure SaveOutputPreferences();
    procedure UpdateRemoteOutput();
    procedure BrowserAddFiles(Sender: TObject);
    procedure RegisterPlaylistDropTarget();
    procedure ListWindowProc(var Message: TMessage);
    function PreparePlaylistFolder(): Boolean;
    procedure WMDropFiles(var Message: TWMDropFiles); message WM_DROPFILES;
    procedure PlaylistChanged(Sender: TObject);
    procedure UpdatePlaylistTitle();
    function ConfirmPlaylistChanges(): Boolean;
    function SaveCurrentPlaylist(const ASaveAs: Boolean): Boolean;
    procedure PlaylistWindowProc(var Message: TMessage);
    procedure VideoWindowProc(var Message: TMessage);
    function PrepareProgressPosition(const APoint: TPoint): Boolean;
    procedure UpdatePreview(const AIndex: Integer = -1);
    function PrepareCastArtwork(): string;
    procedure LoadDefaultArtwork();
    procedure LoadArtwork(const AMediaFile: string);
    procedure Log(const AText: string);

    procedure Report(const AOperation: string;
                     const AStatus: HRESULT);

    procedure UpdateControls();
    procedure RefreshPlaylist(const ASelection: Integer);
    function PlaybackSegmentForRow(const ARow: Integer): Integer;
    function PlaylistRowForSegment(const ASegment: Integer): Integer;
    procedure UpdateTime();
    procedure MoveItem(const AOffset: Integer);
    procedure DrainEvents();

  protected
    procedure CreateWnd(); override;

  public

    constructor CreateWithVolumeConnection(AOwner: TComponent;
                                           const AConnection: IPlaylistVolumeConnection);

    constructor CreateWithCastSession(AOwner: TComponent;
                                      const ASession: IPlaylistCastSession);

    procedure AddFiles(const AFiles: TStrings);
    procedure HandleDroppedFiles(const AFiles: TStrings);

    procedure MovePlaylistItem(const AFrom: Integer;
                               const ATo: Integer);

    procedure LoadPlaylistFile(const AFileName: string);
    procedure SavePlaylistFile(const AFileName: string);

    property FileBrowser: TLWFileBrowserExDlg read FFileBrowser;
    property PlaylistsDirectory: string read FPlaylistsDirectory;

    property PlaylistFileName: string read FPlaylistFileName;
    property PlaylistModified: Boolean read FPlaylistModified;

    property Player: TMfPlaylistPlayer read FPlayer;
    property ArtworkArtist: string read FArtworkArtist;
    property ArtworkTitle: string read FArtworkTitle;
    property ArtworkCaptionRendered: Boolean read FArtworkCaptionRendered;
    property UsingDefaultArtwork: Boolean read FUsingDefaultArtwork;
    property ArtworkFileName: string read FArtworkFileName;
    property CastArtworkFileName: string read FCastArtworkFileName;
  end;

var
  MfPlaylistForm: TMfPlaylistForm;


implementation

uses

  {Vcl}
  Vcl.Graphics,
  Vcl.Imaging.jpeg,
  Vcl.Imaging.pngimage;


{$R *.dfm}

procedure TMfPlaylistForm.UpdatePlaylistTitle();
var
  Name: string;

begin

  if (FPlaylistFileName = '') then
    Name := 'Untitled'
  else
    Name := ChangeFileExt(ExtractFileName(FPlaylistFileName),
                          '');
  if FPlaylistModified then
    Name := Name + ' *';

  Caption := 'MfPlayList2 - ' + Name;
end;


procedure TMfPlaylistForm.PlaylistChanged(Sender: TObject);

begin

  FPlaylistModified := True;
  UpdatePlaylistTitle();
end;


procedure TMfPlaylistForm.LoadPlaylistFile(const AFileName: string);
var
  Entries: TStringList;
  I: Integer;
  Missing: Integer;

begin

  Entries := TStringList.Create();

  try
    LoadM3u8(AFileName,
             Entries);
    // Read completely before releasing the existing session.
    if FPlayer.HasPlaylist or (FPlayer.State <> plsEmpty) then
      ReleaseClick(nil);

    FFiles.Assign(Entries);
    FPlaylistFileName := ExpandFileName(AFileName);
    FPlaylistModified := False;
    RefreshPlaylist(0);
    UpdatePlaylistTitle();
    UpdateControls();
    Missing := 0;

    for I := 0 to FFiles.Count - 1 do
      if not FileExists(FFiles[I]) then
        begin

          Inc(Missing);
          Log('Missing media: ' + FFiles[I]);
        end;

    Log(Format('Opened %s (%d entries; %d missing).',
               [FPlaylistFileName, FFiles.Count, Missing]));

    BuildClick(nil);

  finally
    Entries.Free();
  end;
end;


procedure TMfPlaylistForm.SavePlaylistFile(const AFileName: string);

begin

  SaveM3u8(AFileName,
           FFiles);

  FPlaylistFileName := ExpandFileName(AFileName);
  FPlaylistModified := False;
  UpdatePlaylistTitle();
  Log('Saved playlist: ' + FPlaylistFileName);
end;


function TMfPlaylistForm.SaveCurrentPlaylist(const ASaveAs: Boolean): Boolean;
var
  FileName: string;

begin

  Result := False;
  FileName := FPlaylistFileName;

  if ASaveAs or (FileName = '') then
    begin

      if not PreparePlaylistFolder() then
        Exit;

      SavePlaylistDialog.FileName := ExtractFileName(FileName);

      if not SavePlaylistDialog.Execute() then
        Exit;

      FileName := SavePlaylistDialog.FileName;
    end;

  try
    SavePlaylistFile(FileName);
    Result := True;

  except
    on E: Exception do
      MessageDlg('Could not save the playlist: ' + E.Message,
                 mtError,
                 [mbOK],
                 0);
  end;
end;


function TMfPlaylistForm.ConfirmPlaylistChanges(): Boolean;

begin

  Result := True;
  if not FPlaylistModified then
    Exit;

  case MessageDlg('Save changes to this playlist before continuing?',
                  mtConfirmation,
                  [mbYes, mbNo, mbCancel],
                  0) of
    mrYes: Result := SaveCurrentPlaylist(False);
    mrNo: Result := True;
    else
      Result := False;
  end;
end;


procedure TMfPlaylistForm.NewPlaylistClick(Sender: TObject);

begin

  if FPlayer.HasPlaylist or not ConfirmPlaylistChanges() then
    Exit;

  FFiles.Clear();
  FPlaylistFileName := '';
  FPlaylistModified := False;
  RefreshPlaylist(-1);
  UpdatePlaylistTitle();
  UpdateControls();
end;


procedure TMfPlaylistForm.OpenPlaylistClick(Sender: TObject);

begin

  if not PreparePlaylistFolder() then
    Exit;

  OpenPlaylistDialog.FileName := '';

  if not OpenPlaylistDialog.Execute() then
    Exit;

  if not ConfirmPlaylistChanges() then
    Exit;

  try
    LoadPlaylistFile(OpenPlaylistDialog.FileName);

  except
    on E: Exception do
      MessageDlg('Could not open the playlist: ' + E.Message,
                 mtError,
                 [mbOK],
                 0);
  end;
end;


procedure TMfPlaylistForm.SavePlaylistClick(Sender: TObject);

begin

  SaveCurrentPlaylist(False);
end;


procedure TMfPlaylistForm.SavePlaylistAsClick(Sender: TObject);

begin

  SaveCurrentPlaylist(True);
end;


procedure TMfPlaylistForm.FormCloseQuery(Sender: TObject;
                                         var CanClose: Boolean);

begin

  CanClose := ConfirmPlaylistChanges();
end;


function TimeText(const ATime100ns: Int64): string;
var
  Seconds: Int64;

begin

  Seconds := ATime100ns div 10000000;
  if (Seconds < 0) then
    Seconds := 0;

  Result := Format('%.2d:%.2d:%.2d',
                   [Seconds div 3600, (Seconds div 60) mod 60, Seconds mod 60]);
end;


function TMfPlaylistForm.PreparePlaylistFolder(): Boolean;

begin

  Result := False;

  try
    if not DirectoryExists(FPlaylistsDirectory) then
      if not ForceDirectories(FPlaylistsDirectory) then
        raise Exception.Create('Cannot create ' + FPlaylistsDirectory);

    OpenPlaylistDialog.DefaultFolder := FPlaylistsDirectory;
    SavePlaylistDialog.DefaultFolder := FPlaylistsDirectory;
    Result := True;

  except
    on E: Exception do
      Log('Cannot prepare the Playlists folder: ' + E.Message);
  end;
end;


procedure TMfPlaylistForm.HandleDroppedFiles(const AFiles: TStrings);
var
  Files: TStringList;
  FileName: string;
  I: Integer;

begin

  if FClosing or not Assigned(FPlayer) or (AFiles = nil) or (AFiles.Count = 0) then
    Exit;

  if FPlayer.HasPlaylist then
    begin

      Log('Release the playback sequence before dropping files.');
      Exit;
    end;

  Files := TStringList.Create();
  try
    for I := 0 to AFiles.Count - 1 do
      begin

        FileName := ExpandFileName(AFiles[I]);

        if DirectoryExists(FileName) then
          Log('Drop media files rather than a folder: ' + FileName)
        else
          if not FileExists(FileName) then
            Log('Dropped file not found: ' + FileName)
          else
            Files.Add(FileName);
      end;

    if (Files.Count > 0) then
      AddFiles(Files);

  finally
    Files.Free();
  end;
end;


procedure TMfPlaylistForm.MovePlaylistItem(const AFrom: Integer;
                                           const ATo: Integer);

begin

  if FPlayer.HasPlaylist or
    (AFrom < 0) or
    (AFrom >= FFiles.Count) or
    (ATo < 0) or
    (ATo >= FFiles.Count) or
    (AFrom = ATo) then
    Exit;

  FFiles.Move(AFrom,
              ATo);

  RefreshPlaylist(ATo);
  UpdateControls();
end;


procedure TMfPlaylistForm.PlaylistStartDrag(Sender: TObject;
                                            var DragObject: TDragObject);

begin

  FDragIndex := -1;
  if (Sender = lstPlaylist) and not FPlayer.HasPlaylist then
    FDragIndex := lstPlaylist.ItemIndex;
end;


procedure TMfPlaylistForm.PlaylistEndDrag(Sender: TObject;
                                          Target: TObject;
                                          X: Integer;
                                          Y: Integer);

begin

  FDragIndex := -1;
end;


procedure TMfPlaylistForm.PlaylistDragOver(Sender: TObject;
                                           Source: TObject;
                                           X: Integer;
                                           Y: Integer;
                                           State: TDragState;
                                           var Accept: Boolean);

begin

  Accept := False;
  if FClosing or not Assigned(FPlayer) or FPlayer.HasPlaylist or (Sender <> lstPlaylist) then
    Exit;

  if Assigned(FFileBrowser) and (Source = FFileBrowser.flbFiles) then
    Accept := FFileBrowser.flbFiles.SelCount > 0
  else
    Accept := (Source = lstPlaylist) and (FDragIndex >= 0) and (FDragIndex < FFiles.Count);
end;


procedure TMfPlaylistForm.PlaylistDragDrop(Sender: TObject;
                                           Source: TObject;
                                           X: Integer;
                                           Y: Integer);
var
  Destination: Integer;
  Accept: Boolean;

begin

  PlaylistDragOver(Sender,
                   Source,
                   X,
                   Y,
                   dsDragMove,
                   Accept);
  if not Accept then
    Exit;

  if Assigned(FFileBrowser) and (Source = FFileBrowser.flbFiles) then
    begin

      BrowserAddFiles(Source);
      Exit;
    end;

  Destination := lstPlaylist.ItemAtPos(Point(X,
                                             Y),
                                       True);
  if (Destination < 0) then
    Destination := FFiles.Count - 1;

  MovePlaylistItem(FDragIndex,
                   Destination);
  FDragIndex := -1;
end;


procedure TMfPlaylistForm.CreateWnd();

begin

  inherited CreateWnd();
  // Register once per HWND. Playback editability is checked by the drop handler.
  DragAcceptFiles(Handle,
                  True);
end;


procedure TMfPlaylistForm.WMDropFiles(var Message: TWMDropFiles);
var
  Files: TStringList;
  FileName: string;
  Count, I: Integer;
  Size: Cardinal;
  Drop: HDROP;

begin

  Message.Result := 0;
  Drop := Message.Drop;
  Files := TStringList.Create();

  try
    try
      Count := DragQueryFileW(Drop,
                              $FFFFFFFF,
                              nil,
                              0);

      for I := 0 to Count - 1 do
        begin
          Size := DragQueryFileW(Drop,
                                 I,
                                 nil,
                                 0);
          SetLength(FileName,
                    Size + 1);

          Size := DragQueryFileW(Drop,
                                 I,
                                 PWideChar(FileName),
                                 Size + 1);
          SetLength(FileName,
                    Size);

          if (FileName <> '') then
            Files.Add(FileName);
        end;

    finally
      DragFinish(Drop);
    end;

    HandleDroppedFiles(Files);

  finally
    Files.Free();
  end;
end;


procedure TMfPlaylistForm.RegisterPlaylistDropTarget();

begin

  if lstPlaylist.HandleAllocated then
    if (FDropListHandle <> lstPlaylist.Handle) then
      begin
        DragAcceptFiles(lstPlaylist.Handle,
                        True);

        FDropListHandle := lstPlaylist.Handle;
      end;
end;


procedure TMfPlaylistForm.ListWindowProc(var Message: TMessage);

begin

  if Message.Msg = WM_DROPFILES then
    WMDropFiles(TWMDropFiles(Message))
  else
    begin
      FListWindowProc(Message);

      if (Message.Msg = WM_CREATE) and not FClosing then
        RegisterPlaylistDropTarget();
    end;
end;


constructor TMfPlaylistForm.CreateWithVolumeConnection(AOwner: TComponent;
                                                       const AConnection: IPlaylistVolumeConnection);

begin

  FInjectedVolumeConnection := AConnection;
  inherited Create(AOwner);
end;


constructor TMfPlaylistForm.CreateWithCastSession(AOwner: TComponent;
                                                  const ASession: IPlaylistCastSession);

begin

  FInjectedCastSession := ASession;
  FInjectedVolumeConnection := TUnavailableVolumeConnection.Create();
  inherited Create(AOwner);
end;


procedure TMfPlaylistForm.FormCreate(Sender: TObject);

begin

  Randomize();
  FStartRow := -1;
  FPendingShuffleFiles := TStringList.Create();
  FCastArtworkFiles := TStringList.Create();
  FLogEnabled := True;
  LoadPlaylistOutputSettings(PlaylistSettingsFile(),
                             FOutputSettings);
  FLogEnabled := FOutputSettings.ShowLog;
  pnlLog.Visible := FLogEnabled;
  mnuShowLog.Checked := FLogEnabled;
  FUpdatingOutput := True;
  cbxOutput.ItemIndex := Ord(FOutputSettings.Kind);
  chkLoop.Checked := FOutputSettings.LoopPlaylist;
  chkShuffle.Checked := FOutputSettings.ShufflePlaylist;
  FUpdatingOutput := False;
  FRemote := TPlaylistRemote.Create(FInjectedCastSession);
  FInjectedCastSession := nil;
  FRemote.Configure(FOutputSettings);
  FReceiverVolume := TPlaylistReceiverVolume.Create(FInjectedVolumeConnection);
  FReceiverVolume.Start();
  FInjectedVolumeConnection := nil;
  FReceiverVolume.Configure(FOutputSettings);
  RefreshReceiverVolume();
  FFiles := TStringList.Create();
  FFiles.OnChange := PlaylistChanged;
  UpdatePlaylistTitle();
  FPlaylistsDirectory := PlaylistStorageDirectory(ParamStr(0));
  FDragIndex := -1;
  FPreviewIndex := -2;
  FSeekIndex := -1;
  HandleNeeded();
  pnlVideo.HandleNeeded();
  FVideoWindowProc := pnlVideo.WindowProc;
  pnlVideo.WindowProc := VideoWindowProc;

  // A dedicated window survives any recreation of the main form's HWND.
  FNotifyWindow := AllocateHWnd(PlaylistWindowProc);

  FPlayer := TMfPlaylistPlayer.Create(FNotifyWindow,
                                      pnlVideo.Handle);

  FPlayer.OnLog := Log;
  FPlayer.OnAudioSamples := FRemote.PushAudio;
  PreparePlaylistFolder();
  OpenPlaylistDialog.Options := OpenPlaylistDialog.Options + [fdoNoChangeDir];
  SavePlaylistDialog.Options := SavePlaylistDialog.Options + [fdoNoChangeDir];
  lstPlaylist.DragMode := dmAutomatic;
  lstPlaylist.OnStartDrag := PlaylistStartDrag;
  lstPlaylist.OnEndDrag := PlaylistEndDrag;
  lstPlaylist.OnDragOver := PlaylistDragOver;
  lstPlaylist.OnDragDrop := PlaylistDragDrop;

  lstPlaylist.HandleNeeded();
  FListWindowProc := lstPlaylist.WindowProc;
  lstPlaylist.WindowProc := ListWindowProc;
  RegisterPlaylistDropTarget();

  // Brief howto explanation:
  // Use File > Open playlist to restore an M3U8, or add files and save a named playlist.
  // 1. Add or drop media files, then drag rows to arrange their order.
  // 2. Build playlist: create and append partial topologies to the sequencer.
  // 3. Play: MENewPresentation queues following segments before they are needed.
  // Release the playlist before editing its file list.

  PositionTimer.Enabled := True;
  UpdateControls();
end;


procedure TMfPlaylistForm.DrainEvents();
var
  Message: TMsg;

begin

  if FNotifyWindow = 0 then
    Exit;

  while PeekMessage(Message,
      FNotifyWindow,
      WM_MFPLAYLIST_EVENT,
      WM_MFPLAYLIST_EVENT,
      PM_REMOVE) do
    TMfPlaylistEventPacket(Message.LParam).Free();
end;


procedure TMfPlaylistForm.FormDestroy(Sender: TObject);
var
  I: Integer;

begin

  FClosing := True;
  FreeAndNil(FReceiverVolume);
  FreeAndNil(FFileBrowser);
  PositionTimer.Enabled := False;

  if Assigned(FVideoWindowProc) then
    pnlVideo.WindowProc := FVideoWindowProc;

  if Assigned(FPlayer) then
    begin
      FPlayer.OnLog := nil;
      FPlayer.ClosePlaylist();
    end;

  // Release posted event interfaces before either owner calls MFShutdown.
  DrainEvents();
  FreeAndNil(FPlayer);
  FreeAndNil(FRemote);

  if Assigned(FCastArtworkFiles) then
    for I := 0 to FCastArtworkFiles.Count - 1 do
      DeleteFile(FCastArtworkFiles[I]);

  FreeAndNil(FCastArtworkFiles);

  if Assigned(FListWindowProc) then
    begin
      if lstPlaylist.HandleAllocated then
        DragAcceptFiles(lstPlaylist.Handle,
                        False);
      lstPlaylist.WindowProc := FListWindowProc;
    end;

  FDropListHandle := 0;
  DrainEvents();

  if (FNotifyWindow <> 0) then
    DeallocateHWnd(FNotifyWindow);

  FNotifyWindow := 0;
  FreeAndNil(FFiles);
  FreeAndNil(FPendingShuffleFiles);
end;


procedure TMfPlaylistForm.VideoWindowProc(var Message: TMessage);

begin

  FVideoWindowProc(Message);

  if Assigned(FPlayer) and (not FClosing) then
    case Message.Msg of
      WM_PAINT: FPlayer.RepaintVideo();
      WM_SIZE:  FPlayer.ResizeVideo();
    end;
end;


procedure TMfPlaylistForm.Log(const AText: string);

begin

  if FClosing or not FLogEnabled then
    Exit;

  memLog.Lines.Add(FormatDateTime('hh:nn:ss.zzz',
                                  Now()) + '  ' + AText);

  while (memLog.Lines.Count > 500) do
    memLog.Lines.Delete(0);
end;


procedure TMfPlaylistForm.Report(const AOperation: string;
                                 const AStatus: HRESULT);

begin

  if FAILED(AStatus) then
    Log(Format('%s failed (HRESULT $%.8x). %s',
               [AOperation, DWORD(AStatus), FPlayer.LastError]));

  UpdateControls();
end;


procedure TMfPlaylistForm.AddFiles(const AFiles: TStrings);
var
  I: Integer;

begin

  if FPlayer.HasPlaylist or (AFiles = nil) then
    Exit;

  for I := 0 to AFiles.Count - 1 do
    FFiles.Add(ExpandFileName(AFiles[I]));

  RefreshPlaylist(FFiles.Count - 1);

  UpdateControls();
end;


procedure TMfPlaylistForm.RefreshPlaylist(const ASelection: Integer);
var
  I: Integer;
  Text: string;
  Segment: Integer;


begin

  lstPlaylist.Items.BeginUpdate();

  try
    lstPlaylist.Clear();

    for I := 0 to FFiles.Count - 1 do
      begin

        Text := Format('%d. %s',
                       [I + 1, ExtractFileName(FFiles[I])]);

        if SameText(ExtractFileExt(FFiles[I]), '.m3u8') then
          Text := Text + '  [playlist]';

        Segment := PlaybackSegmentForRow(I);

        if FPlayer.HasPlaylist then
          if SameText(ExtractFileExt(FFiles[I]), '.m3u8') and (I < Length(FRowTrackCounts)) then
            Text := Text + Format('  [%d tracks]',
                                  [FRowTrackCounts[I]])
          else
            if (Segment >= 0) then
              Text := Text + Format('  [segment %d]',
                                    [FPlayer.SegmentId(Segment)]);

        lstPlaylist.Items.Add(Text);
      end;

    if (ASelection >= 0) and (ASelection < lstPlaylist.Count) then
      lstPlaylist.ItemIndex := ASelection;

  finally
    lstPlaylist.Items.EndUpdate();
  end;
end;


procedure TMfPlaylistForm.UpdateControls();
var
  Editable: Boolean;
  Built: Boolean;
  Index: Integer;
  State: TMfPlaylistState;

begin

  if not Assigned(FPlayer) then
    Exit;

  Built := FPlayer.HasPlaylist;
  Editable := not Built;
  RegisterPlaylistDropTarget();
  mnuNewPlaylist.Enabled := Editable;
  mnuOpenPlaylist.Enabled := True;
  Index := lstPlaylist.ItemIndex;
  State := FPlayer.State;
  btnAdd.Enabled := Editable;
  btnRemove.Enabled := Editable and (Index >= 0);
  btnClear.Enabled := Editable and (FFiles.Count > 0);
  btnUp.Enabled := Editable and (Index > 0);
  btnDown.Enabled := Editable and (Index >= 0) and (Index < FFiles.Count - 1);
  btnBuild.Enabled := Editable and (FFiles.Count > 0);
  chkShuffle.Enabled := True;
  btnRelease.Enabled := Built;
  btnPlay.Enabled := (FCastStartSerial = 0) and Built and (State in [plsReady, plsPaused, plsStopped, plsEnded]);

  if (State = plsPaused) then
    btnPlay.Caption := 'Resume'
  else
    btnPlay.Caption := 'Play';

  btnPause.Enabled := Built and (State = plsPlaying);
  btnStop.Enabled := Built and ((FCastStartSerial <> 0) or (State in [plsStarting, plsPlaying, plsPaused]));
  btnPlaySelected.Enabled := Built and (Index >= 0) and (State in [plsReady, plsPlaying, plsPaused, plsStopped, plsEnded]);
  lblState.Caption := 'State: ' + MfPlaylistStateText(State);
  if FCastStartSerial <> 0 then
    lblState.Caption := 'Waiting for Cast LOAD acceptance';

  if (Index >= 0) and (Index < FFiles.Count) then
    lstPlaylist.Hint := FFiles[Index]
  else
    lstPlaylist.Hint := '';

  UpdateTime();
  UpdatePreview();
end;


function TMfPlaylistForm.PlaybackSegmentForRow(const ARow: Integer): Integer;
var
  I: Integer;

begin

  Result := -1;
  for I := 0 to High(FSegmentRows) do
    if FSegmentRows[I] = ARow then
      begin

        Result := I;
        Exit;
      end;
end;


function TMfPlaylistForm.PlaylistRowForSegment(const ASegment: Integer): Integer;

begin

  Result := -1;
  if (ASegment >= 0) and (ASegment < Length(FSegmentRows)) then
    Result := FSegmentRows[ASegment];
end;


procedure TMfPlaylistForm.UpdateTime();
var
  Presentation: Int64;
  Position: Int64;
  Duration: Int64;
  Index: Integer;
  Row: Integer;

begin

  if not Assigned(FPlayer) then
    Exit;

  Index := FPlayer.CurrentIndex;

  Row := PlaylistRowForSegment(Index);
  if (Index >= 0) and (Index < FPlayer.Count) and (Row >= 0) and (Row < FFiles.Count) then
    begin

      if SameText(ExtractFileExt(FFiles[Row]), '.m3u8') then
        lblCurrent.Caption := Format('Item %d of %d: %s > %s',
                                     [Row + 1, FFiles.Count, ExtractFileName(FFiles[Row]),
          ExtractFileName(FPlayer.SegmentFileName(Index))])
      else
        lblCurrent.Caption := Format('Item %d of %d: %s',
                                     [Row + 1, FFiles.Count,
          ExtractFileName(FPlayer.SegmentFileName(Index))]);
    end
  else
    lblCurrent.Caption := 'No segment is playing';

  if (FPlayer.GetPlaybackTime(Presentation,
    Position,
    Duration) = S_OK) then
    begin

      lblTime.Caption := Format('Segment %s / %s     Presentation clock %s',
                                [TimeText(Position), TimeText(Duration), TimeText(Presentation)]);

      if (Duration > 0) then
        begin

          if (Position > Duration) then
            Position := Duration;

          prbSegment.Position := Round((Position / Duration) * prbSegment.Max);
        end
      else
        prbSegment.Position := 0;
    end
  else
    begin

      lblTime.Caption := 'Segment 00:00:00 / 00:00:00     Presentation clock 00:00:00';
      prbSegment.Position := 0;
    end;

  UpdatePreview();
  UpdateRemoteOutput();
end;


procedure TMfPlaylistForm.LoadDefaultArtwork();
var
  FileName: string;

begin

  FileName := ExtractFilePath(ParamStr(0)) + 'DefaultArtwork.png';
  if not FileExists(FileName) then
    begin

      Log('Default artwork file not found: ' + FileName);
      Exit;
    end;
  try
    imgArtwork.Picture.LoadFromFile(FileName);

    if Assigned(imgArtwork.Picture.Graphic) and (not imgArtwork.Picture.Graphic.Empty) then
      begin

        FArtworkFileName := FileName;
        FUsingDefaultArtwork := True;
        Log('Audio artwork: default (' + FileName + ')');
      end;

  except
    on E: Exception do
      begin

        imgArtwork.Picture.Assign(nil);
        Log('Cannot load default artwork: ' + E.Message);
      end;
  end;
end;


procedure TMfPlaylistForm.LoadArtwork(const AMediaFile: string);
const
  Extensions: array[0..3] of string = ('.jpg',
                                       '.png',
                                       '.bmp',
                                       '.jpeg');

  Names: array[0..4] of string = ('Art',
                                  'Cover',
                                  'Folder',
                                  'Front',
                                  'Album');
var
  Candidates: TStringList;
  Others: TStringList;
  Search: TSearchRec;
  Folder: string;
  Candidate: string;
  Extension: string;
  I: Integer;
  J: Integer;

begin

  FArtworkFileName := '';
  FUsingDefaultArtwork := False;
  imgArtwork.Picture.Assign(nil);
  Folder := ExtractFilePath(AMediaFile);
  Candidates := TStringList.Create();
  Others := TStringList.Create();

  try

    // Prefer a track-specific image, then conventional album-art names.
    for I := Low(Extensions) to High(Extensions) do
      Candidates.Add(ChangeFileExt(AMediaFile,
                                   Extensions[I]));
    for I := Low(Names) to High(Names) do
      for J := Low(Extensions) to High(Extensions) do
        Candidates.Add(Folder + Names[I] + Extensions[J]);

    if (FindFirst(Folder + '*', faAnyFile, Search) = 0) then
    try
      repeat
        Extension := LowerCase(ExtractFileExt(Search.Name));

        if ((Search.Attr and faDirectory) = 0) and
          ((Extension = '.jpg') or
          (Extension = '.jpeg') or
          (Extension = '.png') or
          (Extension = '.bmp')) then
          Others.Add(Folder + Search.Name);
      until (FindNext(Search) <> 0);

    finally
      FindClose(Search);
    end;

    Others.Sort();

    for I := 0 to Others.Count - 1 do
      if (Candidates.IndexOf(Others[I]) < 0) then
        Candidates.Add(Others[I]);

    for I := 0 to Candidates.Count - 1 do
      begin

        Candidate := Candidates[I];

        // The application default is a fallback, even when media is beside the EXE.
        if SameText(ExpandFileName(Candidate),
          ExpandFileName(ExtractFilePath(ParamStr(0)) + 'DefaultArtwork.png')) then
          Continue;

        if not FileExists(Candidate) then
          Continue;

        try
          imgArtwork.Picture.LoadFromFile(Candidate);

          if Assigned(imgArtwork.Picture.Graphic) and (not imgArtwork.Picture.Graphic.Empty) then
            begin

              FArtworkFileName := Candidate;
              Log('Audio artwork: ' + ExtractFileName(Candidate));
              Break;
            end;

        except
          on E: Exception do
            begin

              imgArtwork.Picture.Assign(nil);
              Log('Cannot load artwork ' + ExtractFileName(Candidate) + ': ' + E.Message);
            end;
        end;
      end;

  finally
    Others.Free();
    Candidates.Free();
  end;

  if (FArtworkFileName = '') then
    LoadDefaultArtwork();
end;


function TMfPlaylistForm.PrepareCastArtwork(): string;
var
  Buffer: array[0..MAX_PATH] of WideChar;
  Count: Cardinal;
  Id: TGUID;
  FileName: string;

begin

  if (FCastArtworkFileName = '') and FArtworkCaptionRendered then
    begin

      FCastArtworkFileName := FArtworkFileName;
      FileName := '';

      try
        Count := GetTempPathW(Length(Buffer),
                              @Buffer[0]);

        if (Count = 0) or (Count >= Cardinal(Length(Buffer))) then
          raise Exception.Create('Cannot locate the temporary artwork folder.');

        if CreateGUID(Id) <> 0 then
          raise Exception.Create('Cannot create a unique artwork name.');

        FileName := IncludeTrailingPathDelimiter(string(PWideChar(@Buffer[0]))) +
          'MfPlayList2-' + GUIDToString(Id) + '.png';

        SaveArtworkCaptionPng(imgArtwork.Picture,
                              FileName);

        FCastArtworkFiles.Add(FileName);
        FCastArtworkFileName := FileName;

      except
        on E: Exception do
          begin

            if (FileName <> '') then
              DeleteFile(FileName);
            Log('Cannot prepare Cast artwork: ' + E.Message);
          end;
      end;
    end;

  Result := FCastArtworkFileName;

  if (Result = '') then
    Result := FArtworkFileName;
end;


procedure TMfPlaylistForm.UpdatePreview(const AIndex: Integer);
var
  Index: Integer;

begin

  if FCastPreviewPending and (FPlayer.CurrentIndex = FCastStartSegment) and (FPlayer.State = plsPlaying) then
    FCastPreviewPending := False;
  Index := AIndex;
  if Index < 0 then
    if FCastPreviewPending then
      Index := FCastStartSegment
    else
      Index := FPlayer.CurrentIndex;

  if (FPlayer.State = plsError) then
    Index := -1;

  if (Index = FPreviewIndex) then
    Exit;

  FPreviewIndex := Index;
  FCastArtworkFileName := '';
  FArtworkArtist := '';
  FArtworkTitle := '';
  FArtworkCaptionRendered := False;
  FArtworkFileName := '';
  FUsingDefaultArtwork := False;
  imgArtwork.Picture.Assign(nil);

  if (Index >= 0) and (not FPlayer.SegmentHasVideo(Index)) then
    begin

      pnlVideo.Visible := False;
      pnlArtwork.Visible := True;
      TFileNameParser.ResolveArtistTitle(FPlayer.SegmentFileName(Index),
                                         '',
                                         '',
                                         FArtworkArtist,
                                         FArtworkTitle);
      if Trim(FArtworkArtist) = '' then
        FArtworkArtist := 'Unknown Artist';

      if Trim(FArtworkTitle) = '' then
        FArtworkTitle := ChangeFileExt(ExtractFileName(FPlayer.SegmentFileName(Index)),
                                       '');
      LoadArtwork(FPlayer.SegmentFileName(Index));

      if (FArtworkFileName <> '') then
      try
        RenderArtworkCaption(FArtworkFileName,
                             FArtworkArtist,
                             FArtworkTitle,
                             imgArtwork.Picture);
        FArtworkCaptionRendered := True;

      except
        on E: Exception do
          Log('Cannot render artwork caption: ' + E.Message);
      end;

      if FUsingDefaultArtwork then
        lblPreview.Caption := 'Audio artwork: default'
      else if (FArtworkFileName <> '') then
        lblPreview.Caption := 'Audio artwork: ' + ExtractFileName(FArtworkFileName)
      else
        lblPreview.Caption := 'Audio artwork (no readable JPG, BMP or PNG found)';
    end
  else
    begin

      pnlArtwork.Visible := False;
      pnlVideo.Visible := True;
      lblPreview.Caption := 'Video preview / audio artwork';
      pnlVideo.Invalidate();
      FPlayer.ResizeVideo();
    end;
end;


function TMfPlaylistForm.PrepareProgressPosition(const APoint: TPoint): Boolean;
var
  Presentation: Int64;
  Position: Int64;
  Duration: Int64;
  Width: Integer;

begin

  Result := False;
  FSeekIndex := -1;

  if not PtInRect(prbSegment.ClientRect,
    APoint) then
    Exit;

  if not Assigned(FPlayer) or
    (not (FPlayer.State in [plsPlaying, plsPaused, plsStopped, plsEnded])) then
    Exit;

  if (FPlayer.CurrentIndex < 0) or
    (FPlayer.GetPlaybackTime(Presentation,
                             Position,
                             Duration) <> S_OK) or
    (Duration <= 0) then
    Exit;

  Width := prbSegment.ClientWidth - 1;

  if (Width <= 0) then
    Exit;

  FSeekOffset := Round((APoint.X / Width) * Duration);

  // MF segment offsets must be strictly before the segment end.
  if (FSeekOffset >= Duration) then
    FSeekOffset := Duration - 1;

  FSeekIndex := FPlayer.CurrentIndex;
  mnuPlayFromHere.Caption := 'Play from this position (' + TimeText(FSeekOffset) + ')';
  Result := True;
end;


procedure TMfPlaylistForm.ProgressMouseDown(Sender: TObject;
                                            Button: TMouseButton;
                                            Shift: TShiftState;
                                            X: Integer;
                                            Y: Integer);

begin

  if (Sender = prbSegment) and (Button = mbLeft) and (not FClosing) and PrepareProgressPosition(Point(X,
    Y)) then
    PlayFromHereClick(nil);
end;


procedure TMfPlaylistForm.ProgressContextPopup(Sender: TObject;
                                               MousePos: TPoint;
                                               var Handled: Boolean);
var
  ScreenPoint: TPoint;

begin

  Handled := True;

  if (Sender = prbSegment) and (not FClosing) and PrepareProgressPosition(MousePos) then
    begin

      ScreenPoint := prbSegment.ClientToScreen(MousePos);
      pmProgress.Popup(ScreenPoint.X,
                       ScreenPoint.Y);
    end;
end;


procedure TMfPlaylistForm.PlayFromHereClick(Sender: TObject);
var
  Status: HRESULT;

begin

  if (FSeekIndex >= 0) and (FSeekIndex = FPlayer.CurrentIndex) then
    begin

      Status := StartPlaybackSegment(FSeekIndex,
                                     FSeekOffset);
      if Succeeded(Status) then
        begin

          FLoopPlayAllowed := True;
          FRemote.NotifySeek(FSeekIndex,
                             FSeekOffset);
        end;
      Report('Play from this position',
             Status);
    end;
end;


procedure TMfPlaylistForm.SaveOutputPreferences();

begin

  try
    SavePlaylistOutputSettings(PlaylistSettingsFile(),
                               FOutputSettings);
    FSettingsError := '';

  except
    on E: Exception do
      begin

        FSettingsError := 'Cannot save settings: ' + E.Message;
        lblOutputStatus.Caption := FSettingsError;
        Log(lblOutputStatus.Caption);
      end;
  end;
end;


procedure TMfPlaylistForm.OutputModeChanged(Sender: TObject);

begin

  if FUpdatingOutput or not Assigned(FRemote) or (cbxOutput.ItemIndex < 0) then
    Exit;

  FCastStartSerial := 0;
  FCastPreviewPending := False;
  FOutputSettings.Kind := TPlaylistOutputKind(cbxOutput.ItemIndex);
  if FOutputSettings.Kind = pokCast then
    FPlayer.SingleSegmentPlayback := True;
  FRemote.Configure(FOutputSettings);

  if Assigned(FReceiverVolume) then
    FReceiverVolume.Configure(FOutputSettings);
  SaveOutputPreferences();
  UpdateRemoteOutput();
end;


procedure TMfPlaylistForm.CastSettingsClick(Sender: TObject);
var
  Dialog: TPlaylistCastSettingsDialog;

begin

  Dialog := TPlaylistCastSettingsDialog.Create(Self);

  try
    if Dialog.Execute(FOutputSettings) then
      begin

        if FOutputSettings.Kind = pokCast then
          begin

            FCastStartSerial := 0;
            FCastPreviewPending := False;
            FRemote.Configure(FOutputSettings);

            if Assigned(FReceiverVolume) then
              FReceiverVolume.Configure(FOutputSettings);
          end;

        SaveOutputPreferences();
        UpdateRemoteOutput();
      end;

  finally
    Dialog.Free();
  end;
end;


procedure TMfPlaylistForm.HeosSettingsClick(Sender: TObject);
var
  Dialog: TPlaylistHeosSettingsDialog;

begin

  Dialog := TPlaylistHeosSettingsDialog.Create(Self);

  try
    if Dialog.Execute(FOutputSettings) then
      begin

        if FOutputSettings.Kind = pokHeos then
          FRemote.Configure(FOutputSettings);

        if Assigned(FReceiverVolume) then
          FReceiverVolume.Configure(FOutputSettings);

        SaveOutputPreferences();
        UpdateRemoteOutput();
      end;

  finally
    Dialog.Free();
  end;
end;


procedure TMfPlaylistForm.ShowLogClick(Sender: TObject);

begin

  FLogEnabled := not FLogEnabled;
  FOutputSettings.ShowLog := FLogEnabled;
  mnuShowLog.Checked := FLogEnabled;

  // A workaround to keep pnlLog beneath pnlTransport.
  pnlTransport.Visible := False;
  pnlLog.Visible := FLogEnabled;
  pnlTransport.Visible := True;

  SaveOutputPreferences();
end;


procedure TMfPlaylistForm.UpdateRemoteOutput();
var
  Presentation: Int64;
  Position: Int64;
  Duration: Int64;
  Index: Integer;
  Source: string;
  Artwork: string;
  Messages: TStringList;
  I: Integer;
  Status: HRESULT;
  Segment: Integer;
  Offset: Int64;

begin

  if FClosing or not Assigned(FPlayer) or not Assigned(FRemote) then
    Exit;

  Position := 0;
  FPlayer.GetPlaybackTime(Presentation,
                          Position,
                          Duration);
  Index := FPlayer.CurrentIndex;
  Source := '';

  if (Index >= 0) and (Index < FPlayer.Count) then
    Source := FPlayer.SegmentFileName(Index);

  Artwork := FArtworkFileName;

  if FOutputSettings.Kind = pokCast then
    Artwork := PrepareCastArtwork();

  if FCastStartSerial = 0 then
    FRemote.Synchronize(FPlayer.State,
                        Index,
                        Source,
                        Artwork,
                        Position);

  Messages := TStringList.Create();

  try
    FRemote.Poll(Messages);
    for I := 0 to Messages.Count - 1 do
      Log(Messages[I]);

  finally
    Messages.Free();
  end;

  if (FSettingsError <> '') then
    lblOutputStatus.Caption := FSettingsError
  else
    lblOutputStatus.Caption := FRemote.Status;
  if (FCastStartSerial <> 0) and FRemote.CastStartResult(FCastStartSerial, Status) then
    begin

      if Succeeded(Status) and (FPlayer.State = plsStopping) then
        Exit;
      Segment := FCastStartSegment;
      Offset := FCastStartOffset;
      FCastStartSerial := 0;
      if Succeeded(Status) then
        begin

          Log('Cast LOAD accepted; starting PC playback.');
          Status := FPlayer.PlaySegment(Segment,
                                        Offset);
        end;
      if Failed(Status) then
        begin

          FLoopPlayAllowed := False;
          FRemote.Stop();
          Report('Start PC playback after Cast LOAD',
                 Status);
        end;
      UpdateControls();
    end;

end;


procedure TMfPlaylistForm.BrowserAddFiles(Sender: TObject);
var
  Files: TStringList;

begin

  if FClosing or not Assigned(FFileBrowser) then
    Exit;

  Files := TStringList.Create();

  try
    FFileBrowser.GetSelectedFiles(Files);
    HandleDroppedFiles(Files);

  finally
    Files.Free();
  end;
end;


procedure TMfPlaylistForm.AddClick(Sender: TObject);

begin

  if FPlayer.HasPlaylist then
    Exit;

  if not Assigned(FFileBrowser) then
    begin

      FFileBrowser := TLWFileBrowserExDlg.Create(Self);
      FFileBrowser.FileFilter := fbxMedia;
      FFileBrowser.FormStyle := fsStayOnTop;
      FFileBrowser.flbFiles.MultiSelect := True;
      FFileBrowser.flbFiles.ExtendedSelect := True;
      FFileBrowser.flbFiles.DragMode := dmAutomatic;
      FFileBrowser.flbFiles.OnEndDrag := PlaylistEndDrag;
      FFileBrowser.OnAddFiles := BrowserAddFiles;
      FFileBrowser.btnOk.Caption := 'Add selected';
      FFileBrowser.btnCancel.Caption := 'Close';
    end;

  FFileBrowser.Show();
  FFileBrowser.BringToFront();
end;


procedure TMfPlaylistForm.RemoveClick(Sender: TObject);
var
  Index: Integer;

begin

  Index := lstPlaylist.ItemIndex;

  if FPlayer.HasPlaylist or (Index < 0) then
    Exit;

  FFiles.Delete(Index);

  if (Index >= FFiles.Count) then
    Index := FFiles.Count - 1;

  RefreshPlaylist(Index);
  UpdateControls();
end;


procedure TMfPlaylistForm.ClearClick(Sender: TObject);

begin

  if FPlayer.HasPlaylist then
    Exit;

  FFiles.Clear();
  RefreshPlaylist(-1);
  UpdateControls();
end;


procedure TMfPlaylistForm.MoveItem(const AOffset: Integer);
var
  Index: Integer;

begin

  Index := lstPlaylist.ItemIndex;
  MovePlaylistItem(Index,
                   Index + AOffset);
end;


procedure TMfPlaylistForm.UpClick(Sender: TObject);

begin

  MoveItem(-1);
end;


procedure TMfPlaylistForm.DownClick(Sender: TObject);

begin

  MoveItem(1);
end;


procedure TMfPlaylistForm.BuildFullPlayback(const AStart: Boolean;
                                            const ASelectedRow: Integer);

begin

  FCastStartSerial := 0;
  FCastPreviewPending := False;
  FRemote.Stop();
  FShuffleRequested := False;
  FShuffleBoundary := False;
  FNeedFullPlayback := False;
  FPlaybackSubset := False;
  FPendingShuffleFiles.Clear();
  FStartOffsetAfterBuild := 0;
  FStartAfterBuild := AStart;
  FStartRow := ASelectedRow;
  FPlayer.ClosePlaylist();
  FPreviewIndex := -2;
  BuildClick(nil);

  if not FPlayer.HasPlaylist then
    FStartAfterBuild := False;
end;


procedure TMfPlaylistForm.PrepareLiveShuffle();
var
  Media: TStringList;
  Rows: TPlaylistRowMap;
  I, Current: Integer;
  Status: HRESULT;

begin

  if (FCastStartSerial <> 0) or not FShuffleRequested or not FPlayer.HasPlaylist then
    Exit;

  if FPlayer.State in [plsPlaying, plsPaused] then
    begin

      Current := FPlayer.CurrentIndex;
      if Current < 0 then
        Exit;

      Media := TStringList.Create();

      try
        SetLength(Rows,
                  FPlayer.Count - Current - 1);
        for I := Current + 1 to FPlayer.Count - 1 do
          begin

            Media.Add(FPlayer.SegmentFileName(I));
            Rows[I - Current - 1] := FSegmentRows[I];
          end;

        ArrangeUpcomingPlayback(Media,
                                Rows,
                                PlaylistRowForSegment(Current),
                                chkShuffle.Checked,
                                FPendingShuffleFiles,
                                FPendingShuffleRows);

        Status := FPlayer.FinishCurrentTrack();

        if Succeeded(Status) then
          begin

            FShuffleRequested := False;
            FShuffleBoundary := True;
            Log('Shuffle change queued for the next track; current playback continues.');
          end
        else
          Log(Format('Cannot change the upcoming order ($%.8x).',
                     [DWORD(Status)]));
      finally
        Media.Free();
      end;
    end
  else if FPlayer.State in [plsReady, plsStopped, plsEnded] then
    BuildFullPlayback(FStartAfterBuild,
                      FStartRow);
end;


procedure TMfPlaylistForm.PrepareCastSegment(const ASegment: Integer;
                                             const AOffset100ns: Int64);
var
  I, Current: Integer;

begin

  if FCastStartSerial <> 0 then
    FRemote.Stop();
  FCastStartSerial := 0;
  FCastPreviewPending := False;
  Current := ASegment - 1;
  FPendingShuffleFiles.Clear();
  SetLength(FPendingShuffleRows,
            FPlayer.Count - Current - 1);
  for I := Current + 1 to FPlayer.Count - 1 do
    begin

      FPendingShuffleFiles.Add(FPlayer.SegmentFileName(I));
      FPendingShuffleRows[I - Current - 1] := FSegmentRows[I];
    end;
  // Build a fresh local sequence at the boundary. The sequencer must not
  // advance the next source while the receiver's LOAD remains pending.
  StartPendingShuffle(AOffset100ns);
end;


procedure TMfPlaylistForm.StartPendingShuffle(const AOffset100ns: Int64);
var
  Status: HRESULT;

begin

  FShuffleBoundary := False;
  FNeedFullPlayback := True;

  if FPendingShuffleFiles.Count = 0 then
    Exit;

  FPlaybackSubset := True;
  FSegmentRows := Copy(FPendingShuffleRows,
                       0,
                       Length(FPendingShuffleRows));

  FPreviewIndex := -2;
  FStartAfterBuild := True;
  FStartRow := -1;
  FStartOffsetAfterBuild := AOffset100ns;
  Status := FPlayer.BuildPlaylist(FPendingShuffleFiles);
  FPendingShuffleFiles.Clear();

  if Failed(Status) then
    FStartAfterBuild := False;

  RefreshPlaylist(lstPlaylist.ItemIndex);
  Report('Apply upcoming playback order',
         Status);
end;


procedure TMfPlaylistForm.PlaybackModeChanged(Sender: TObject);

begin

  if FUpdatingOutput then
    Exit;

  FOutputSettings.LoopPlaylist := chkLoop.Checked;
  FOutputSettings.ShufflePlaylist := chkShuffle.Checked;
  SaveOutputPreferences();

  if (Sender = chkShuffle) and Assigned(FPlayer) and FPlayer.HasPlaylist then
    begin

      FShuffleRequested := True;
      PrepareLiveShuffle();
    end;
end;


procedure TMfPlaylistForm.BuildClick(Sender: TObject);
var
  I: Integer;
  Status: HRESULT;
  Media: TStringList;
  Rows: TPlaylistRowMap;

begin

  if FPlayer.HasPlaylist or (FFiles.Count = 0) then
    Exit;

  Media := TStringList.Create();
  Screen.Cursor := crHourGlass;

  try
    try
      PreparePlaylistPlayback(FFiles,
                              chkShuffle.Checked,
                              Media,
                              Rows);
      FSegmentRows := Rows;

      SetLength(FRowTrackCounts,
                FFiles.Count);

      for I := 0 to High(FRowTrackCounts) do
        FRowTrackCounts[I] := 0;

      for I := 0 to High(Rows) do
        Inc(FRowTrackCounts[Rows[I]]);

      FPlayer.SingleSegmentPlayback := FOutputSettings.Kind = pokCast;
      FPlayer.VideoWindow := pnlVideo.Handle;
      Status := FPlayer.BuildPlaylist(Media);

      if FAILED(Status) then
        SetLength(FSegmentRows,
                  0);

    except
      on E: Exception do
        begin

          SetLength(FSegmentRows,
                    0);

          Log('Cannot build playlist: ' + E.Message);
          Status := E_FAIL;
        end;
    end;

  finally
    Media.Free();
    Screen.Cursor := crDefault;
  end;

  RefreshPlaylist(lstPlaylist.ItemIndex);
  Report('Build playlist',
         Status);
end;


function TMfPlaylistForm.StartPlaybackSegment(const ASegment: Integer;
                                              const AOffset100ns: Int64): HRESULT;

begin

  if (ASegment < 0) or (ASegment >= FPlayer.Count) then
    Exit(E_INVALIDARG);
  if FOutputSettings.Kind <> pokCast then
    Exit(FPlayer.PlaySegment(ASegment,
                             AOffset100ns));
  if Trim(FOutputSettings.CastHost) = '' then
    Exit(E_INVALIDARG);
  if (ASegment <> 0) or (FPlayer.CurrentIndex >= 0) then
    begin

      PrepareCastSegment(ASegment,
                         AOffset100ns);
      Exit(S_OK);
    end;
  FCastStartSerial := 0;
  if FPlayer.State in [plsPlaying, plsPaused, plsStarting] then
    begin

      Result := FPlayer.Stop();
      if Failed(Result) then
        Exit;
    end;
  FPlayer.SingleSegmentPlayback := True;
  FCastPreviewPending := True;
  FCastStartSegment := ASegment;
  FCastStartOffset := AOffset100ns;
  UpdatePreview(ASegment);
  FCastStartSerial := FRemote.PrepareCastStart(ASegment,
                                               FPlayer.SegmentFileName(ASegment),
                                               PrepareCastArtwork(),
                                               AOffset100ns);
  FLoopPlayAllowed := True;
  Log(Format('Waiting for Cast LOAD acceptance for item %d before starting the PC.',
             [ASegment + 1]));
  UpdateControls();
  Result := S_OK;
end;


procedure TMfPlaylistForm.PlayClick(Sender: TObject);
var
  Status: HRESULT;

begin

  if FNeedFullPlayback and (FPlayer.State in [plsReady, plsStopped, plsEnded]) then
    begin

      BuildFullPlayback(True,
                        -1);
      Exit;
    end;

  if (FOutputSettings.Kind = pokCast) and (FPlayer.State <> plsPaused) then
    Status := StartPlaybackSegment(0)
  else
    Status := FPlayer.Play();

  if Succeeded(Status) then
    FLoopPlayAllowed := True;

  Report('Play',
         Status);
end;


procedure TMfPlaylistForm.PauseClick(Sender: TObject);

begin

  Report('Pause',
         FPlayer.Pause());
end;


procedure TMfPlaylistForm.StopClick(Sender: TObject);

begin

  FCastStartSerial := 0;
  FCastPreviewPending := False;
  FRemote.Stop();
  FLoopPlayAllowed := False;
  FNeedFullPlayback := FNeedFullPlayback or FShuffleBoundary or FShuffleRequested;
  FShuffleBoundary := False;
  FShuffleRequested := False;
  FStartAfterBuild := False;
  FPendingShuffleFiles.Clear();

  Report('Stop',
         FPlayer.Stop());
end;


procedure TMfPlaylistForm.PlaySelectedClick(Sender: TObject);
var
  Segment: Integer;
  Status: HRESULT;

begin

  if btnPlaySelected.Enabled then
    begin

      if FShuffleBoundary or FShuffleRequested or FNeedFullPlayback then
        begin

          BuildFullPlayback(True,
                            lstPlaylist.ItemIndex);
          Exit;
        end;

      Segment := PlaybackSegmentForRow(lstPlaylist.ItemIndex);
      Status := StartPlaybackSegment(Segment);

      if Succeeded(Status) then
        begin

          FLoopPlayAllowed := True;
          if FOutputSettings.Kind <> pokCast then
            FRemote.NotifySeek(Segment,
                               0);
        end;
      Report('Play selected segment',
             Status);
    end;
end;


procedure TMfPlaylistForm.ReleaseClick(Sender: TObject);

begin

  FLoopPlayAllowed := False;
  FShuffleBoundary := False;
  FShuffleRequested := False;
  FNeedFullPlayback := False;
  FPlaybackSubset := False;
  FStartAfterBuild := False;
  FPendingShuffleFiles.Clear();
  FCastStartSerial := 0;
  FCastPreviewPending := False;
  FRemote.Stop();
  FPlayer.ClosePlaylist();

  SetLength(FSegmentRows,
            0);

  DrainEvents();
  pnlVideo.Invalidate();
  RefreshPlaylist(lstPlaylist.ItemIndex);
  Log('Sequence and session released. The file list can now be edited.');
  UpdateControls();
end;


procedure TMfPlaylistForm.SelectionChanged(Sender: TObject);

begin

  UpdateControls();
end;


procedure TMfPlaylistForm.RefreshReceiverVolume();
var
  State: TPlaylistReceiverVolumeState;
  Caption: string;

begin

  if FClosing or not Assigned(FReceiverVolume) then
    Exit;
  // Polling must never reposition the thumb while the user is dragging it.
  if trkReceiverVolume.HandleAllocated and (GetCapture() = trkReceiverVolume.Handle) then
    Exit;
  State := FReceiverVolume.Snapshot();
  case FOutputSettings.Kind of
    pokCast: Caption := 'Chromecast volume';
    pokHeos: Caption := 'HEOS volume';
    else
      Caption := 'Receiver volume';
  end;
  if FOutputSettings.Kind <> pokNone then
    begin

      if State.Available and not FReceiverVolumeAvailable then
        Log(Format('%s initialized: %d%%',
                   [Caption, State.Level]))
      else if Failed(State.ErrorCode) and (State.ErrorCode <> FReceiverVolumeError) then
        Log(Format('%s read failed ($%.8x); retrying independently of playback.',
                   [Caption, DWORD(State.ErrorCode)]));
    end;
  FReceiverVolumeAvailable := State.Available;
  FReceiverVolumeError := State.ErrorCode;
  FUpdatingReceiverVolume := True;
  try
    trkReceiverVolume.Enabled := State.Available and State.CanSet and (FOutputSettings.Kind <> pokNone);
    if State.Available then
      begin

        trkReceiverVolume.Position := State.Level;
        lblReceiverVolume.Caption := Format('%s: %d%%',
                                            [Caption, State.Level]);
        if (FOutputSettings.Kind = pokCast) and not State.CanSet then
          lblReceiverVolume.Caption := lblReceiverVolume.Caption + ' (fixed)';
      end
    else
      begin

        trkReceiverVolume.Position := 0;
        if FOutputSettings.Kind = pokNone then
          lblReceiverVolume.Caption := Caption + ': --'
        else
          lblReceiverVolume.Caption := Caption + ': waiting for receiver...';
      end;
  finally
    FUpdatingReceiverVolume := False;
  end;
end;


procedure TMfPlaylistForm.ReceiverVolumeChanged(Sender: TObject);

begin

  if FUpdatingReceiverVolume or not Assigned(FReceiverVolume) or not trkReceiverVolume.Enabled then
    Exit;
  if FReceiverVolume.SetVolume(trkReceiverVolume.Position) then
    lblReceiverVolume.Caption := Format('Receiver volume: %d%%',
                                        [trkReceiverVolume.Position]);
end;


procedure TMfPlaylistForm.PositionTimerTimer(Sender: TObject);

begin

  RefreshReceiverVolume();
  UpdateTime();
end;


procedure TMfPlaylistForm.PlaylistWindowProc(var Message: TMessage);
var
  Packet: TMfPlaylistEventPacket;
  PreviousState: TMfPlaylistState;
  Status: HRESULT;

begin

  if (Message.Msg <> WM_MFPLAYLIST_EVENT) then
    begin

      Message.Result := DefWindowProc(FNotifyWindow,
                                      Message.Msg,
                                      Message.WParam,
                                      Message.LParam);
      Exit;
    end;

  Packet := TMfPlaylistEventPacket(Message.LParam);

  try
    if Assigned(FPlayer) and (not FClosing) then
      begin

        PreviousState := FPlayer.State;
        FPlayer.ProcessEvent(Packet);

        if FShuffleBoundary and (FPlayer.State = plsEnded) and FLoopPlayAllowed then
          StartPendingShuffle();

        PrepareLiveShuffle();

        if FStartAfterBuild and (FPlayer.State = plsReady) then
          begin

            FStartAfterBuild := False;

            if (FStartRow >= 0) then
              Status := StartPlaybackSegment(PlaybackSegmentForRow(FStartRow),
                                             FStartOffsetAfterBuild)
            else
              Status := StartPlaybackSegment(0,
                                             FStartOffsetAfterBuild);

            if Succeeded(Status) then
              begin

                FLoopPlayAllowed := True;

                if FOutputSettings.Kind <> pokCast then
                  if (FStartRow >= 0) then
                    FRemote.NotifySeek(PlaybackSegmentForRow(FStartRow),
                                       0)
                  else
                    FRemote.NotifySeek(0,
                                       0);
              end;

            Report('Start updated playback order',
                   Status);
          end;

        if (PreviousState <> plsEnded) and (FPlayer.State = plsEnded) and
          (FCastStartSerial = 0) and FLoopPlayAllowed and FPlayer.SingleSegmentPlayback and
          (FPlayer.CurrentIndex + 1 < FPlayer.Count) then
          PrepareCastSegment(FPlayer.CurrentIndex + 1);

        if (PreviousState <> plsEnded) and (FPlayer.State = plsEnded) and
          (FCastStartSerial = 0) and FLoopPlayAllowed and chkLoop.Checked and (FPlayer.Count > 0) then
          begin

            if FPlaybackSubset or FNeedFullPlayback or chkShuffle.Checked then
              BuildFullPlayback(True,
                                -1)
            else
              begin

                Status := StartPlaybackSegment(0);

                if Succeeded(Status) then
                  begin

                    FRemote.NotifySeek(0,
                                       0);
                    Log('Loop: restarting the playlist.');
                  end
                else
                  begin

                    FLoopPlayAllowed := False;
                    Log(Format('Cannot loop the playlist ($%.8x).',
                               [DWORD(Status)]));
                  end;
              end;
          end;
        UpdateControls();
      end;

  finally
    Packet.Free();
  end;

  Message.Result := 0;
end;

end.
