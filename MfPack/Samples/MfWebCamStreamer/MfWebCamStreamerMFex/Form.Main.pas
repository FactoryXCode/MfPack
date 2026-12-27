// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: Form.Main.pas
// Kind: Pascal Unit
// Release date: 25-08-2026
// Language: ENU
//
// Revision Version: 4.1.0
// Description: Webcam/microphone capture published through FxServe.
//
// Organisation: FactoryX
// Initiator(s): Tony (maXcomX), Carmen (carmenh)
// Contributor(s): Tony Kalf (maXcomX), Carmen (carmenh)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 15/11/2026 All                 Eels release  SDK 10.0.28000.2705 (Windows 11)
//------------------------------------------------------------------------------
//
// Remarks: Requires Windows 10 or higher.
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
unit Form.Main;

interface

uses

  {WinApi}
  WinApi.Windows,
  WinApi.Messages,
  WinApi.ShellAPI,
  WinApi.WinSock,
  WinApi.WinNetWk,
  {System}
  System.Classes,
  System.IniFiles,
  System.SysUtils,
  System.UITypes,
  {Vcl}
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.Dialogs,
  {$WARN UNIT_PLATFORM OFF}
  Vcl.FileCtrl,
  {$WARN UNIT_PLATFORM ON}
  Vcl.ExtCtrls,
  {MediaFoundationApi}
  WinApi.MediaFoundationApi.MfApi,
  WinApi.MediaFoundationApi.MfIdl,
  WinApi.MediaFoundationApi.MfObjects,
  Vcl.Grids,
  {Application}
  SimpleAvCapture,
  FxServePublisher,
  dlgMfCameraControls,
  MfMotionDetector,
  MfLWFileBrowser;

type
  TfrmMain = class(TForm)
    pnlTop: TPanel;
    pnlPreview: TPanel;
    lblCamera: TLabel;
    lblMicrophone: TLabel;
    lblPublishFolder: TLabel;
    lblPublicUrl: TLabel;
    cbCamera: TComboBox;
    cbMicrophone: TComboBox;
    edPublishFolder: TEdit;
    btnBrowsePublishFolder: TButton;
    edPublicUrl: TEdit;
    btnStart: TButton;
    btnStop: TButton;
    btnOpenBrowser: TButton;
    chkMonitorAudio: TCheckBox;
    memStatus: TMemo;
    tmrStatus: TTimer;
    btnSelectBrowserUrl: TButton;
    btnCameraControls: TButton;
    pnlMotion: TPanel;
    chkAutoRecord: TCheckBox;
    edRecordingFolder: TEdit;
    btnBrowseRecordFolder: TButton;
    edSensitivity: TEdit;
    edChangedPercent: TEdit;
    edMinimumMotionTime: TEdit;
    edQuietTime: TEdit;
    btnApplyMotion: TButton;
    grdMotionAreas: TStringGrid;
    btnAddMotionArea: TButton;
    btnRemoveMotionArea: TButton;
    lblMotion: TLabel;
    lblRecording: TLabel;
    lblSensitivity: TLabel;
    lblChangedPercent: TLabel;
    lblMinimumMotionTime: TLabel;
    lblQuietTime: TLabel;
    lblMotionAreas: TLabel;
    MotionDetector: TMfMotionDetector;
    RecordingFolderBrowser: TMfLWFileBrowser;

    procedure grdMotionAreasSelectCell(Sender: TObject;
                                       ACol: Integer;
                                       ARow: Integer;
                                       var CanSelect: Boolean);
    procedure grdMotionAreasExit(Sender: TObject);
    procedure MotionSettingExit(Sender: TObject);
    procedure btnApplyMotionClick(Sender: TObject);
    procedure btnAddMotionAreaClick(Sender: TObject);
    procedure btnRemoveMotionAreaClick(Sender: TObject);
    procedure btnBrowseRecordFolderClick(Sender: TObject);
    procedure chkAutoRecordClick(Sender: TObject);
    procedure MotionStarted(Sender: TObject);
    procedure MotionStopped(Sender: TObject);
    procedure MotionError(Sender: TObject; const AMessage: string);
    procedure btnCameraControlsClick(Sender: TObject);

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure btnStartClick(Sender: TObject);
    procedure btnStopClick(Sender: TObject);
    procedure btnBrowsePublishFolderClick(Sender: TObject);
    procedure btnOpenBrowserClick(Sender: TObject);
    procedure tmrStatusTimer(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure btnSelectBrowserUrlClick(Sender: TObject);

  private

    FStoppingMotion: Boolean;
    FMotionSignalLost: Boolean;
    FUpdatingMotion: Boolean;
    FLastRecordingError: HRESULT;
    FLastMotionError: HRESULT;
    FVideoDevices: TSimpleDeviceList;
    FAudioDevices: TSimpleDeviceList;
    FCameraDialog: TMfCameraControlsDialog;
    FCapture: TSimpleAvCapture;
    FPublisher: TFxServePublisher;
    FLastFragmentCount: UInt64;
    FLastPublisherError: string;
    FLastPreviewError: HRESULT;
    FPreviewWarningShown: Boolean;
    FOldPreviewWindowProc: TWndMethod;

    procedure FillDeviceLists();
    procedure AddStatus(const S: string);
    procedure UpdateControls();
    procedure StopStreaming();
    function IniFileName(): string;
    procedure LoadSettings();
    procedure SaveSettings();
    function DefaultPublishFolder(): string;
    function FindPlayerSource(): string;
    function GetHostNameFromPath(const APath: string;
                                 out AHostName: string): Boolean;
    function ResolveIPv4Address(const AHostName: string;
                                out AAddress: string): Boolean;
    function ReadFxServeLanUrl(const AWebCamFolder: string;
                               out ALanUrl: string): Boolean;
    function BuildBrowserUrl(const ALanUrl: string;
                             const AIPv4Address: string): string;
    procedure PreviewWindowProc(var Message: TMessage);
    function DefaultRecordingFolder(): string;
    procedure NormalizeMotionSetting(AEdit: TEdit;
                                     const AMinimum: Integer;
                                     const AMaximum: Integer;
                                     const AFallback: Integer);
    procedure NormalizeMotionSettings();
    procedure NormalizeMotionAreaValues(const ARow: Integer;
                                        const AEditedColumn: Integer = 0);
    procedure InitializeMotionControls();
    procedure LoadMotionSettings();
    procedure SaveMotionSettings(AIni: TIniFile);

  protected

    procedure StartMotionRecording(); virtual;
    procedure StopMotionRecording(); virtual;
  end;

var
  frmMain: TfrmMain;


implementation

{$R *.dfm}

const
  WEBCAM_STREAM_PAGE = 'webcam_stream.html';
  WEBCAM_STREAM_URL_PATH = '/WebCam/webcam_stream.html';
  SETTINGS_SECTION = 'FxServe';
  SETTINGS_FOLDER = 'Folder';
  SETTINGS_BROWSER_URL = 'BrowserUrl';


procedure TfrmMain.LoadMotionSettings();
var
  Ini: TIniFile;
  Count: Integer;
  I: Integer;
  J: Integer;
  Section: string;

begin

  Ini := TIniFile.Create(IniFileName());

  try
    FUpdatingMotion := True;

    try
      chkAutoRecord.Checked := Ini.ReadBool('Motion',
                                            'Automatic',
                                            chkAutoRecord.Checked);

    finally
      FUpdatingMotion := False;
    end;

    edSensitivity.Text := Ini.ReadString('Motion',
                                         'Sensitivity',
                                         edSensitivity.Text);

    edChangedPercent.Text := Ini.ReadString('Motion',
                                            'ChangedPercent',
                                            edChangedPercent.Text);

    edMinimumMotionTime.Text := Ini.ReadString('Motion',
                                               'MinimumTime',
                                               edMinimumMotionTime.Text);

    edQuietTime.Text := Ini.ReadString('Motion',
                                       'QuietTime',
                                       edQuietTime.Text);

    Count := Ini.ReadInteger('Motion',
                             'AreaCount',
                             -1);

    if (Count >= 0) and (Count <= 64) then
      begin

        if (Count = 0) then
          grdMotionAreas.RowCount := 2
        else
          grdMotionAreas.RowCount := Count + 1;

        for I := 1 to grdMotionAreas.RowCount - 1 do
          for J := 0 to 5 do
            grdMotionAreas.Cells[J, I] := '';

        for I := 0 to Count - 1 do
          begin
            Section := 'MotionArea' + IntToStr(I);

            grdMotionAreas.Cells[0, I + 1] := Ini.ReadString(Section,
                                                             'Name',
                                                             'Area');

            grdMotionAreas.Cells[1, I + 1] := IntToStr(Ord(Ini.ReadBool(Section,
                                                                        'Enabled',
                                                                        True)));

            grdMotionAreas.Cells[2, I + 1] := IntToStr(Ini.ReadInteger(Section,
                                                                       'Left',
                                                                       0));

            grdMotionAreas.Cells[3, I + 1] := IntToStr(Ini.ReadInteger(Section,
                                                                       'Top',
                                                                       0));

            grdMotionAreas.Cells[4, I + 1] := IntToStr(Ini.ReadInteger(Section,
                                                                       'Right',
                                                                       100));

            grdMotionAreas.Cells[5, I + 1] := IntToStr(Ini.ReadInteger(Section,
                                                                       'Bottom',
                                                                       100));
          end;
      end;

  finally
    Ini.Free();
  end;

  btnApplyMotionClick(nil);
end;


procedure TfrmMain.SaveMotionSettings(AIni: TIniFile);
var
  I: Integer;
  Section: string;
  Area: TMfMotionArea;

begin

  AIni.WriteBool('Motion',
                 'Automatic',
                 chkAutoRecord.Checked);

  AIni.WriteInteger('Motion',
                    'Sensitivity',
                    MotionDetector.Sensitivity);

  AIni.WriteInteger('Motion',
                    'ChangedPercent',
                    MotionDetector.MinimumChangedPercent);

  AIni.WriteInteger('Motion',
                    'MinimumTime',
                    MotionDetector.MinimumMotionTime);

  AIni.WriteInteger('Motion',
                    'QuietTime',
                    MotionDetector.QuietTime);

  AIni.WriteInteger('Motion',
                    'AreaCount',
                    MotionDetector.Areas.Count);

  for I := 0 to MotionDetector.Areas.Count - 1 do
    begin
      Section := 'MotionArea' + IntToStr(I);

      Area := MotionDetector.Areas[I];

      AIni.WriteString(Section,
                       'Name',
                       Area.Name);

      AIni.WriteBool(Section,
                     'Enabled',
                     Area.Enabled);

      AIni.WriteInteger(Section,
                        'Left',
                        Area.Left);

      AIni.WriteInteger(Section,
                        'Top',
                        Area.Top);

      AIni.WriteInteger(Section,
                        'Right',
                        Area.Right);

      AIni.WriteInteger(Section,
                        'Bottom',
                        Area.Bottom);
    end;
end;



function TfrmMain.DefaultRecordingFolder(): string;
begin

  Result := GetEnvironmentVariable('USERPROFILE');

  if (Result = '') then
    Result := ExtractFilePath(Application.ExeName);

  Result := IncludeTrailingPathDelimiter(Result) + 'Videos\MfWebCamStreamerMFex';
end;


procedure TfrmMain.InitializeMotionControls();
var
  I: Integer;
  Area: TMfMotionArea;

begin

  grdMotionAreas.Cells[0, 0] := 'Name';
  grdMotionAreas.Cells[1, 0] := 'On (1/0)';
  grdMotionAreas.Cells[2, 0] := 'Left %';
  grdMotionAreas.Cells[3, 0] := 'Top %';
  grdMotionAreas.Cells[4, 0] := 'Right %';
  grdMotionAreas.Cells[5, 0] := 'Bottom %';

  if MotionDetector.Areas.Count > 0 then
    begin
      grdMotionAreas.RowCount := MotionDetector.Areas.Count + 1;

      for I := 0 to MotionDetector.Areas.Count - 1 do
        begin
          Area := MotionDetector.Areas[I];
          grdMotionAreas.Cells[0, I + 1] := Area.Name;
          grdMotionAreas.Cells[1, I + 1] := IntToStr(Ord(Area.Enabled));
          grdMotionAreas.Cells[2, I + 1] := IntToStr(Area.Left);
          grdMotionAreas.Cells[3, I + 1] := IntToStr(Area.Top);
          grdMotionAreas.Cells[4, I + 1] := IntToStr(Area.Right);
          grdMotionAreas.Cells[5, I + 1] := IntToStr(Area.Bottom);
        end;
    end
  else
    begin
      grdMotionAreas.Cells[0, 1] := 'Whole frame';
      grdMotionAreas.Cells[1, 1] := '1';
      grdMotionAreas.Cells[2, 1] := '0';
      grdMotionAreas.Cells[3, 1] := '0';
      grdMotionAreas.Cells[4, 1] := '100';
      grdMotionAreas.Cells[5, 1] := '100';
    end;
end;


procedure TfrmMain.NormalizeMotionAreaValues(const ARow: Integer;
                                             const AEditedColumn: Integer);
var
  I: Integer;
  Value: Int64;
  Text: string;
  Lower: Integer;
  Upper: Integer;

begin

  if (ARow < grdMotionAreas.FixedRows) or (ARow >= grdMotionAreas.RowCount) then
    Exit;

  for I := 1 to 5 do
    begin
      if not TryStrToInt64(Trim(grdMotionAreas.Cells[I, ARow]),
                          Value) then
        Continue;

      if (I = 1) then
        Value := Ord(Value > 0)
      else
        if (Value < 0) then
          Value := 0
        else
         if (Value > 100) then
           Value := 100;

      Text := IntToStr(Value);

      if (grdMotionAreas.Cells[I, ARow] <> Text) then
        grdMotionAreas.Cells[I, ARow] := Text;
    end;

  for I := 2 to 3 do
    begin
      if not TryStrToInt(grdMotionAreas.Cells[I, ARow],
                         Lower) or
         not TryStrToInt(grdMotionAreas.Cells[I + 2, ARow],
                         Upper) then
        Continue;

      if (Upper > Lower) then
        Continue;

      if (AEditedColumn = I + 2) then
        begin
          if (Upper = 0) then
            Upper := 1;

          Lower := Upper - 1;
        end
      else
        begin
          if (Lower = 100) then
            Lower := 99;

          Upper := Lower + 1;
        end;

      grdMotionAreas.Cells[I, ARow] := IntToStr(Lower);
      grdMotionAreas.Cells[I + 2, ARow] := IntToStr(Upper);
    end;
end;


procedure TfrmMain.grdMotionAreasSelectCell(Sender: TObject;
                                           ACol: Integer;
                                           ARow: Integer;
                                           var CanSelect: Boolean);
begin

  if (grdMotionAreas.Col >= 1) and (grdMotionAreas.Col <= 5) and
     ((ACol <> grdMotionAreas.Col) or (ARow <> grdMotionAreas.Row)) then
    begin
      grdMotionAreas.EditorMode := False;
      NormalizeMotionAreaValues(grdMotionAreas.Row, grdMotionAreas.Col);
    end;
end;


procedure TfrmMain.grdMotionAreasExit(Sender: TObject);
var
  I: Integer;

begin

  grdMotionAreas.EditorMode := False;
  NormalizeMotionAreaValues(grdMotionAreas.Row, grdMotionAreas.Col);

  for I := grdMotionAreas.FixedRows to grdMotionAreas.RowCount - 1 do
    NormalizeMotionAreaValues(I);
end;


procedure TfrmMain.NormalizeMotionSetting(AEdit: TEdit;
                                          const AMinimum: Integer;
                                          const AMaximum: Integer;
                                          const AFallback: Integer);
var
  Value: Int64;
  Text: string;

begin

  if not TryStrToInt64(Trim(AEdit.Text),
                      Value) then
    Value := AFallback;

  if (Value < AMinimum) then
    Value := AMinimum
  else
    if (Value > AMaximum) then
      Value := AMaximum;

  Text := IntToStr(Value);

  if (AEdit.Text <> Text) then
    AEdit.Text := Text;
end;


procedure TfrmMain.NormalizeMotionSettings();
begin

  NormalizeMotionSetting(edSensitivity,
                          0,
                          100,
                          MotionDetector.Sensitivity);

  NormalizeMotionSetting(edChangedPercent,
                          1,
                          100,
                          MotionDetector.MinimumChangedPercent);

  NormalizeMotionSetting(edMinimumMotionTime,
                          0,
                          60000,
                          Integer(MotionDetector.MinimumMotionTime));

  NormalizeMotionSetting(edQuietTime,
                          0,
                          60000,
                          Integer(MotionDetector.QuietTime));
end;


procedure TfrmMain.MotionSettingExit(Sender: TObject);
begin

  NormalizeMotionSettings();
end;


procedure TfrmMain.btnApplyMotionClick(Sender: TObject);
type
  TAreaValues = array[0..4] of Integer;

var
  Sensitivity: Integer;
  Changed: Integer;
  MinimumTime: Integer;
  Quiet: Integer;
  Values: array of TAreaValues;
  I: Integer;
  J: Integer;
  Value: Integer;
  RowHasData: Boolean;
  Area: TMfMotionArea;
  WasEnabled: Boolean;

begin

  try
    NormalizeMotionSettings();

    Sensitivity := StrToInt(Trim(edSensitivity.Text));
    Changed := StrToInt(Trim(edChangedPercent.Text));
    MinimumTime := StrToInt(Trim(edMinimumMotionTime.Text));
    Quiet := StrToInt(Trim(edQuietTime.Text));

    if (Sensitivity < 0) or (Sensitivity > 100) or (Changed < 1) or (Changed > 100) or
       (MinimumTime < 0) or (MinimumTime > 60000) or (Quiet < 0) or (Quiet > 60000) then
      raise Exception.Create('Sensitivity 0-100; changed area 1-100%; motion/quiet delays 0-60000 ms.');

    SetLength(Values,
              grdMotionAreas.RowCount);

    for I := 1 to grdMotionAreas.RowCount - 1 do
      begin
        RowHasData := False;

        for J := 0 to 5 do
          RowHasData := RowHasData or (Trim(grdMotionAreas.Cells[J, I]) <> '');

        if not RowHasData then
          begin
            Values[I][0] := -1;
            Continue;
          end;

        NormalizeMotionAreaValues(I);

        for J := 1 to 5 do
          begin
            Value := StrToInt(Trim(grdMotionAreas.Cells[J, I]));

            if (Value < 0) or (Value > 100) or ((J = 1) and (Value > 1)) then
              raise Exception.CreateFmt('Area row %d: use 1/0 for On and 0-100 for coordinates.', [I]);

            Values[I][J - 1] := Value;
          end;

        if (Values[I][3] <= Values[I][1]) or (Values[I][4] <= Values[I][2]) then
          raise Exception.CreateFmt('Area row %d: Right must exceed Left; Bottom must exceed Top.', [I]);
      end;

    StopMotionRecording();
    WasEnabled := MotionDetector.Enabled;
    MotionDetector.Enabled := False;

    try
      MotionDetector.Sensitivity := Sensitivity;
      MotionDetector.MinimumChangedPercent := Changed;
      MotionDetector.MinimumMotionTime := MinimumTime;
      MotionDetector.QuietTime := Quiet;
      MotionDetector.Areas.Clear();

      for I := 1 to grdMotionAreas.RowCount - 1 do
        if (Values[I][0] >= 0) then
          begin
            Area := MotionDetector.Areas.Add();
            Area.Name := grdMotionAreas.Cells[0, I];
            Area.Enabled := Values[I][0] <> 0;
            Area.Left := Values[I][1];
            Area.Top := Values[I][2];
            Area.Right := Values[I][3];
            Area.Bottom := Values[I][4];
          end;

    finally
      MotionDetector.Enabled := WasEnabled;
    end;

    AddStatus('Motion settings applied. The next frame establishes a new baseline.');

  except
    on E: Exception do
      AddStatus('Motion settings: ' + E.Message);
  end;
end;


procedure TfrmMain.btnAddMotionAreaClick(Sender: TObject);
var
  Row: Integer;

begin

  Row := grdMotionAreas.RowCount;
  grdMotionAreas.RowCount := Row + 1;
  grdMotionAreas.Cells[0, Row] := 'Area ' + IntToStr(Row);
  grdMotionAreas.Cells[1, Row] := '1';
  grdMotionAreas.Cells[2, Row] := '0';
  grdMotionAreas.Cells[3, Row] := '0';
  grdMotionAreas.Cells[4, Row] := '100';
  grdMotionAreas.Cells[5, Row] := '100';
  grdMotionAreas.Row := Row;
end;


procedure TfrmMain.btnRemoveMotionAreaClick(Sender: TObject);
var
  I: Integer;
  J: Integer;

begin

  for I := grdMotionAreas.Row to grdMotionAreas.RowCount - 2 do
    grdMotionAreas.Rows[I].Assign(grdMotionAreas.Rows[I + 1]);

  if (grdMotionAreas.RowCount > 2) then
    grdMotionAreas.RowCount := grdMotionAreas.RowCount - 1
  else
    for J := 0 to 5 do
      grdMotionAreas.Cells[J, 1] := '';
end;


procedure TfrmMain.btnBrowseRecordFolderClick(Sender: TObject);
begin

  RecordingFolderBrowser.InitialDirectory := edRecordingFolder.Text;

  if RecordingFolderBrowser.Execute() then
    edRecordingFolder.Text := RecordingFolderBrowser.SelectedDirectory;
end;


procedure TfrmMain.StartMotionRecording();
var
  Folder: string;
  FileName: string;
  Id: TGUID;
  Suffix: string;
  Hr: HRESULT;

begin

  if FStoppingMotion or not chkAutoRecord.Checked or not Assigned(FCapture) or
     (FCapture.State <> csCapturing) or FCapture.Recording then
    Exit;

  try
    Folder := Trim(edRecordingFolder.Text);

    if (Folder = '') or not System.SysUtils.ForceDirectories(Folder) then
      raise Exception.Create('Choose a writable recordings folder.');

    if CreateGUID(Id) <> S_OK then
      raise Exception.Create('Unable to generate a unique recording name.');

    Suffix := Copy(GUIDToString(Id), 2, 8);
    FileName := IncludeTrailingPathDelimiter(Folder) + 'Motion_' +
                FormatDateTime('yyyymmdd_hhnnss_zzz', Now) + '_' + Suffix + '.mp4';

    Hr := FCapture.StartRecording(FileName);
    if FAILED(Hr) then
      raise Exception.CreateFmt('Unable to start the MP4 clip: 0x%.8x', [Cardinal(Hr)]);

    lblRecording.Caption := 'Recording: ' + FileName;
    AddStatus(lblRecording.Caption);

  except
    on E: Exception do
      begin
        FUpdatingMotion := True;

        try
          chkAutoRecord.Checked := False;

        finally
          FUpdatingMotion := False;
        end;

        AddStatus('Automatic recording disabled: ' + E.Message);
      end;
  end;
end;


procedure TfrmMain.StopMotionRecording();
var
  Hr: HRESULT;
  FileName: string;

begin

  if not Assigned(FCapture) then
    Exit;

  FileName := FCapture.RecordingFileName;
  if not FCapture.Recording and not FAILED(FCapture.RecordingError) then
    Exit;

  Hr := FCapture.StopRecording();
  if FAILED(Hr) then
    AddStatus(Format('Clip finalize failed: 0x%.8x. File retained: %s',
                     [Cardinal(Hr), FileName]))
  else
    AddStatus('Clip closed: ' + FileName);
  lblRecording.Caption := 'Recording idle';
end;


procedure TfrmMain.MotionStarted(Sender: TObject);
begin

  lblMotion.Caption := 'Motion detected';

  if MotionDetector.MotionDetected then
    StartMotionRecording();
end;


procedure TfrmMain.MotionStopped(Sender: TObject);
begin

  lblMotion.Caption := 'Quiet';
  StopMotionRecording();
end;


procedure TfrmMain.MotionError(Sender: TObject;
                              const AMessage: string);
begin

  AddStatus('Motion detector: ' + AMessage);
  FUpdatingMotion := True;

  try
    chkAutoRecord.Checked := False;

  finally
    FUpdatingMotion := False;
  end;

  StopMotionRecording();
end;


procedure TfrmMain.chkAutoRecordClick(Sender: TObject);
begin

  if FUpdatingMotion then
    Exit;

  if not chkAutoRecord.Checked then
    StopMotionRecording()
  else
    if MotionDetector.MotionDetected then
      StartMotionRecording();
end;


procedure TfrmMain.AddStatus(const S: string);
var
  OldSelStart: Integer;
  OldSelLength: Integer;

begin

  OldSelStart := memStatus.SelStart;
  OldSelLength := memStatus.SelLength;
  memStatus.Lines.Add(FormatDateTime('hh:nn:ss',
                                     Now) + '  ' + S);

  if (OldSelLength > 0) then
    begin
      memStatus.SelStart := OldSelStart;
      memStatus.SelLength := OldSelLength;
    end
  else
    begin
      memStatus.SelStart := Length(memStatus.Text);
      memStatus.Perform(EM_SCROLLCARET,
                        0,
                        0);
    end;
end;


function TfrmMain.IniFileName(): string;

begin

  Result := ChangeFileExt(Application.ExeName,
                          '.ini');
end;


procedure TfrmMain.LoadSettings();
var
  Ini: TIniFile;
  SettingsFile: string;

begin

  SettingsFile := IniFileName();

  if not FileExists(SettingsFile) then
    begin

      // A new IDE build inherits this sample's settings on its first run.
      SettingsFile := ExpandFileName(ExtractFilePath(Application.ExeName) +
                                      '..\..\..\MfWebCamStreamerMFex.ini');

      if not FileExists(SettingsFile) then
        SettingsFile := IniFileName();
    end;

  Ini := TIniFile.Create(SettingsFile);

  try
    edRecordingFolder.Text := Ini.ReadString('Motion',
                                             'Recordings',
                                             edRecordingFolder.Text);

    edPublishFolder.Text := Ini.ReadString(SETTINGS_SECTION,
                                           SETTINGS_FOLDER,
                                           DefaultPublishFolder);

    edPublicUrl.Text := Ini.ReadString(SETTINGS_SECTION,
                                       SETTINGS_BROWSER_URL,
                                       'http://127.0.0.1:8080' +
                                       WEBCAM_STREAM_URL_PATH);
  finally
    Ini.Free;
  end;
end;


procedure TfrmMain.SaveSettings();
var
  Ini: TIniFile;

begin

  Ini := TIniFile.Create(IniFileName);

  try
    Ini.WriteString(SETTINGS_SECTION,
                    SETTINGS_FOLDER,
                    Trim(edPublishFolder.Text));

    Ini.WriteString(SETTINGS_SECTION,
                    SETTINGS_BROWSER_URL,
                    Trim(edPublicUrl.Text));

    Ini.WriteString('Motion',
                    'Recordings',
                    Trim(edRecordingFolder.Text));

    SaveMotionSettings(Ini);
    Ini.UpdateFile;

  finally
    Ini.Free;
  end;
end;


function TfrmMain.DefaultPublishFolder(): string;
begin

  Result := GetEnvironmentVariable('LOCALAPPDATA');

  if (Result = '') then
    Result := ExtractFilePath(Application.ExeName);

  Result := IncludeTrailingPathDelimiter(Result) + 'FactoryX\MfWebCamStreamerMFex\WebCam';
end;


function TfrmMain.FindPlayerSource(): string;
var
  Candidate: string;
  Folder: string;
  Parent: string;

begin

  Candidate := IncludeTrailingPathDelimiter(Trim(edPublishFolder.Text)) + WEBCAM_STREAM_PAGE;

  if FileExists(Candidate) then
    Exit(Candidate);

  Folder := ExtractFilePath(Application.ExeName);

  repeat
    Candidate := IncludeTrailingPathDelimiter(Folder) + 'www\' + WEBCAM_STREAM_PAGE;

    if FileExists(Candidate) then
      Exit(Candidate);

    Parent := ExtractFileDir(ExcludeTrailingPathDelimiter(Folder));

    if (Parent = '') or SameText(Parent,
                                 Folder) then
      Break;

    Folder := Parent;
  until False;
  Result := '';
end;


function TfrmMain.GetHostNameFromPath(const APath: string;
                                      out AHostName: string): Boolean;
const
  REMOTE_PATH_BUFFER_SIZE = 32768;

var
  PathText: string;
  RemotePath: string;
  LocalDevice: string;
  BufferSize: DWORD;
  SeparatorPosition: Integer;
  ComputerNameBuffer: array[0..MAX_COMPUTERNAME_LENGTH] of Char;
  ComputerNameLength: DWORD;

begin

  Result := False;
  AHostName := '';
  PathText := Trim(APath);

  // Convert a mapped network drive to its UNC share before extracting the
  // server. This makes X:\FxServe\www\WebCam work like a direct UNC path.
  if (Length(PathText) >= 3) and
     (PathText[2] = ':') and
     (GetDriveType(PChar(Copy(PathText,
                              1,
                              3))) = DRIVE_REMOTE) then
    begin
      LocalDevice := Copy(PathText,
                          1,
                          2);
      BufferSize := REMOTE_PATH_BUFFER_SIZE;
      SetLength(RemotePath,
                BufferSize);

      if WNetGetConnection(PChar(LocalDevice),
                           PChar(RemotePath),
                           BufferSize) <> NO_ERROR then
        Exit;

      SetLength(RemotePath,
                StrLen(PChar(RemotePath)));
      PathText := ExcludeTrailingPathDelimiter(RemotePath) +
                  Copy(PathText,
                       3,
                       MaxInt);
    end;

  if Copy(PathText, 1, 2) = '\\' then
    begin
      Delete(PathText,
             1,
             2);

      SeparatorPosition := Pos('\',
                               PathText);

      if SeparatorPosition > 0 then
        AHostName := Copy(PathText,
                          1,
                          SeparatorPosition - 1)
      else
        AHostName := PathText;
    end
  else
    begin

      // A local FxServe folder still needs the machine's LAN address rather
      // than 127.0.0.1 when the URL is opened on another device.
      ComputerNameLength := Length(ComputerNameBuffer);

      if GetComputerName(ComputerNameBuffer,
                         ComputerNameLength) then
        SetString(AHostName,
                  ComputerNameBuffer,
                  ComputerNameLength);
    end;

  AHostName := Trim(AHostName);
  Result := AHostName <> '';
end;


function TfrmMain.ResolveIPv4Address(const AHostName: string;
                                     out AAddress: string): Boolean;
var
  WsaData: TWSAData;
  HostName: AnsiString;
  HostEntry: PHostEnt;
  Address: PInAddr;

begin

  Result := False;
  AAddress := '';

  if Trim(AHostName) = '' then
    Exit;

  if (WSAStartup($0202,
                WsaData) <> 0) then
    Exit;

  try
    HostName := AnsiString(AHostName);
    HostEntry := gethostbyname(PAnsiChar(HostName));

    if not Assigned(HostEntry) or (HostEntry^.h_addrtype <> AF_INET) or
       not Assigned(HostEntry^.h_addr_list) or
       not Assigned(HostEntry^.h_addr_list^) then
      Exit;

    Address := PInAddr(HostEntry^.h_addr_list^);
    AAddress := string(AnsiString(inet_ntoa(Address^)));
    Result := AAddress <> '';

  finally
    WSACleanup();
  end;
end;


function TfrmMain.ReadFxServeLanUrl(const AWebCamFolder: string;
                                    out ALanUrl: string): Boolean;
var
  ConfigFile: string;
  Config: TStringList;
  Text: string;
  Position: Integer;
  EndPosition: Integer;

begin

  Result := False;
  ALanUrl := '';
  ConfigFile := IncludeTrailingPathDelimiter(ExtractFileDir(ExcludeTrailingPathDelimiter(AWebCamFolder))) + 'fxserve-config.json';

  if not FileExists(ConfigFile) then
    Exit;

  Config := TStringList.Create;

  try
    Config.LoadFromFile(ConfigFile);
    Text := Config.Text;
    Position := Pos('"lanUrl"',
                    Text);

    if (Position = 0) then
      Exit;

    Text := Copy(Text,
                 Position + Length('"lanUrl"'),
                 MaxInt);

    Position := Pos(':',
                    Text);

    if (Position = 0) then
      Exit;

    Text := Copy(Text,
                 Position + 1,
                 MaxInt);

    Position := Pos('"',
                    Text);

    if (Position = 0) then
      Exit;

    Text := Copy(Text,
                 Position + 1,
                 MaxInt);

    EndPosition := Pos('"',
                       Text);

    if (EndPosition = 0) then
      Exit;

    ALanUrl := Trim(Copy(Text,
                         1,
                         EndPosition - 1));

    Result := (ALanUrl <> '');

  finally
    Config.Free;
  end;
end;


function TfrmMain.BuildBrowserUrl(const ALanUrl: string;
                                  const AIPv4Address: string): string;
var
  BaseUrl: string;
  Scheme: string;
  Authority: string;
  PortSuffix: string;
  Position: Integer;
  SlashPosition: Integer;
  ColonPosition: Integer;

begin

  BaseUrl := Trim(ALanUrl);
  Scheme := 'http://';
  PortSuffix := ':8080';
  Position := Pos('://',
                  BaseUrl);

  if (Position > 0) then
    begin
      Scheme := Copy(BaseUrl,
                     1,
                     Position + 2);

      Authority := Copy(BaseUrl,
                        Position + 3,
                        MaxInt);

      SlashPosition := Pos('/',
                           Authority);

      if (SlashPosition > 0) then
        Authority := Copy(Authority,
                          1,
                          SlashPosition - 1);

      ColonPosition := LastDelimiter(':',
                                     Authority);
      if (ColonPosition > 0) then
        PortSuffix := Copy(Authority,
                           ColonPosition,
                           MaxInt)
      else
        PortSuffix := '';
    end;

  Result := Scheme + AIPv4Address + PortSuffix + WEBCAM_STREAM_URL_PATH;
end;


procedure TfrmMain.FormCreate(Sender: TObject);

begin

  FVideoDevices := TSimpleDeviceList.Create(MF_DEVSOURCE_ATTRIBUTE_SOURCE_TYPE_VIDCAP_GUID);
  FAudioDevices := TSimpleDeviceList.Create(MF_DEVSOURCE_ATTRIBUTE_SOURCE_TYPE_AUDCAP_GUID);

  FCapture := TSimpleAvCapture.Create();
  FPublisher := TFxServePublisher.Create();
  FOldPreviewWindowProc := pnlPreview.WindowProc;
  pnlPreview.WindowProc := PreviewWindowProc;

  FLastFragmentCount := 0;
  FLastPublisherError := '';
  FLastPreviewError := S_OK;
  FPreviewWarningShown := False;

  InitializeMotionControls();
  edRecordingFolder.Text := DefaultRecordingFolder();
  FCapture.SetMotionDetector(MotionDetector);
  LoadSettings;
  LoadMotionSettings();

  FillDeviceLists();
  UpdateControls();
  AddStatus('Select the FxServe WebCam folder, then click Start.');
end;


procedure TfrmMain.FormDestroy(Sender: TObject);

begin

  tmrStatus.Enabled := False;

  try
    SaveSettings;

  except
    on E: Exception do
      AddStatus('Unable to save settings: ' + E.Message);
  end;

  if Assigned(FOldPreviewWindowProc) then
    pnlPreview.WindowProc := FOldPreviewWindowProc;

  StopStreaming();

  FreeAndNil(FCameraDialog);
  FreeAndNil(FPublisher);
  FCapture.SetMotionDetector(nil);
  FreeAndNil(FCapture);
  FreeAndNil(FAudioDevices);
  FreeAndNil(FVideoDevices);
end;


procedure TfrmMain.FillDeviceLists();
var
  hr: HResult;
  I: UINT32;
  DeviceName: string;

begin

  cbCamera.Items.BeginUpdate;
  cbMicrophone.Items.BeginUpdate;

  try
    cbCamera.Clear();
    cbMicrophone.Clear();

    hr := FVideoDevices.Enumerate;

    if SUCCEEDED(hr) and (FVideoDevices.Count > 0) then
      begin
        for I := 0 to FVideoDevices.Count - 1 do
          if SUCCEEDED(FVideoDevices.GetFriendlyName(I,
                                                     DeviceName)) then
            cbCamera.Items.Add(DeviceName);
      end;

    hr := FAudioDevices.Enumerate;

    if SUCCEEDED(hr) and (FAudioDevices.Count > 0) then
      begin
        for I := 0 to FAudioDevices.Count - 1 do
          if SUCCEEDED(FAudioDevices.GetFriendlyName(I, DeviceName)) then
            cbMicrophone.Items.Add(DeviceName);
      end;

    if (cbCamera.Items.Count > 0) then
      cbCamera.ItemIndex := 0;

    if (cbMicrophone.Items.Count > 0) then
      cbMicrophone.ItemIndex := 0;

    AddStatus(Format('Found %d camera(s), %d microphone(s).',
                     [cbCamera.Items.Count, cbMicrophone.Items.Count]));
  finally
    cbCamera.Items.EndUpdate;
    cbMicrophone.Items.EndUpdate;
  end;
end;


procedure TfrmMain.UpdateControls();
var
  Capturing: Boolean;

begin

  Capturing := Assigned(FCapture) and (FCapture.State = csCapturing);

  btnStart.Enabled := not Capturing and
                      (cbCamera.ItemIndex >= 0) and
                      (cbMicrophone.ItemIndex >= 0);

  btnCameraControls.Enabled := Capturing;
  btnStop.Enabled := Capturing;
  btnOpenBrowser.Enabled := (Trim(edPublicUrl.Text) <> '');

  cbCamera.Enabled := not Capturing;
  cbMicrophone.Enabled := not Capturing;
  edPublishFolder.Enabled := not Capturing;
  btnBrowsePublishFolder.Enabled := not Capturing;
  btnSelectBrowserUrl.Enabled := not Capturing;
  chkMonitorAudio.Enabled := not Capturing;
end;


procedure TfrmMain.btnBrowsePublishFolderClick(Sender: TObject);
var
  Folder: string;

begin

  Folder := Trim(edPublishFolder.Text);

  if not System.SysUtils.DirectoryExists(Folder) then
    Folder := ExtractFileDir(Folder);

  if not System.SysUtils.DirectoryExists(Folder) then
    Folder := ExtractFilePath(Application.ExeName);

  if SelectDirectory('Select or create FxServe www\WebCam folder',
                     '',
                     Folder) then
    edPublishFolder.Text := ExcludeTrailingPathDelimiter(Folder);
end;


procedure TfrmMain.btnSelectBrowserUrlClick(Sender: TObject);
var
  SelectedFolder: string;
  WebCamFolder: string;
  PlayerFile: string;
  HostName: string;
  IPv4Address: string;
  LanUrl: string;

begin

  SelectedFolder := Trim(edPublishFolder.Text);

  if not System.SysUtils.DirectoryExists(SelectedFolder) then
    SelectedFolder := ExtractFilePath(Application.ExeName);

  if not SelectDirectory('Select the FxServe WebCam folder',
                         '',
                         SelectedFolder) then
    Exit;

  SelectedFolder := ExcludeTrailingPathDelimiter(SelectedFolder);

  if SameText(ExtractFileName(SelectedFolder),
              'WebCam') then
    WebCamFolder := SelectedFolder
  else
    if System.SysUtils.DirectoryExists(IncludeTrailingPathDelimiter(SelectedFolder) + 'WebCam') then
      WebCamFolder := IncludeTrailingPathDelimiter(SelectedFolder) + 'WebCam'
  else
    begin
      MessageDlg('The selected location does not contain a WebCam folder.',
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  PlayerFile := IncludeTrailingPathDelimiter(WebCamFolder) + WEBCAM_STREAM_PAGE;

  if not FileExists(PlayerFile) then
    begin
      MessageDlg(WEBCAM_STREAM_PAGE + ' was not found in:'#13#10 +
                 WebCamFolder,
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  if not GetHostNameFromPath(WebCamFolder, HostName) then
    begin
      MessageDlg('Unable to determine the server for the selected folder.',
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  if not ResolveIPv4Address(HostName, IPv4Address) then
    begin
      MessageDlg('Unable to resolve the IPv4 address of server "' +
                 HostName + '".',
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  // FxServeAdmin writes this file in the www root. It supplies the configured
  // LAN scheme and port. Older installations fall back to HTTP port 8080.
  if not ReadFxServeLanUrl(WebCamFolder, LanUrl) then
    LanUrl := 'http://' + HostName + ':8080/';

  edPublishFolder.Text := WebCamFolder;
  edPublicUrl.Text := BuildBrowserUrl(LanUrl,
                                      IPv4Address);
  AddStatus('FxServe server: ' + HostName + ' (' + IPv4Address + ').');
  AddStatus('Browser URL selected: ' + edPublicUrl.Text);
  UpdateControls;
end;


procedure TfrmMain.btnStartClick(Sender: TObject);
var
  hr: HResult;
  VideoActivate: IMFActivate;
  AudioActivate: IMFActivate;
  PlayerSource: string;
  PublishFolder: string;

begin

  PublishFolder := ExcludeTrailingPathDelimiter(Trim(edPublishFolder.Text));
  if (PublishFolder = '') then
    begin
      MessageDlg('Select an FxServe publication folder.',
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  PlayerSource := FindPlayerSource;
  if (PlayerSource = '') then
    begin
      MessageDlg(WEBCAM_STREAM_PAGE + ' was not found next to the executable or in the sample folder.',
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  if not FPublisher.Start(PublishFolder,
                          PlayerSource) then
    begin
      MessageDlg('Unable to prepare FxServe publication.'#13#10 + FPublisher.LastError,
                 mtError,
                 [mbOK],
                 0);
      Exit;
    end;

  hr := FVideoDevices.GetActivate(cbCamera.ItemIndex,
                                  VideoActivate);
  if SUCCEEDED(hr) then
    hr := FAudioDevices.GetActivate(cbMicrophone.ItemIndex,
                                    AudioActivate);

  if SUCCEEDED(hr) then
    hr := FCapture.Start(VideoActivate,
                         AudioActivate,
                         '',
                         pnlPreview.Handle,
                         chkMonitorAudio.Checked);

  if FAILED(hr) then
    begin
      FPublisher.Stop();

      AddStatus(Format('Start failed: 0x%.8x',
                       [Cardinal(HR)]));

      MessageDlg(Format('Unable to start capture.'#13#10'HRESULT = 0x%.8x',
                        [Cardinal(HR)]),
                 mtError,
                 [mbOK],
                 0);
    end
  else
    begin
      FLastFragmentCount := 0;
      FLastPublisherError := '';
      FLastPreviewError := S_OK;
      FPreviewWarningShown := False;
      pnlPreview.Caption := '';
      pnlPreview.Invalidate;
      MotionDetector.Enabled := True;
      FLastRecordingError := S_OK;
      FLastMotionError := S_OK;
      FStoppingMotion := False;
      FMotionSignalLost := False;

      AddStatus('Capture started: H.264 video + AAC audio; motion monitoring active.');
      AddStatus('Camera controls affect the preview and published video.');

      if chkMonitorAudio.Checked then
        AddStatus('Local microphone monitoring is enabled.')
      else
        AddStatus('Local microphone monitoring is disabled.');

      AddStatus('FxServe folder: ' + PublishFolder);
      AddStatus('Session: ' + FPublisher.SessionId);
      AddStatus('Browser: ' + Trim(edPublicUrl.Text));
      FormResize(nil);
    end;

  UpdateControls();
end;


procedure TfrmMain.StopStreaming();
var
  hr: HResult;
  PublishedCount: Integer;

begin

  FStoppingMotion := True;
  MotionDetector.Enabled := False;
  StopMotionRecording();

  if Assigned(FCameraDialog) then
    begin
      FCameraDialog.Bind(nil);
      FCameraDialog.Hide();
    end;

  if Assigned(FCapture) and (FCapture.State <> csStopped) then
    begin
      if Assigned(FPublisher) and FPublisher.Active then
        FPublisher.Service(FCapture,
                           PublishedCount);

      if Assigned(FPublisher) then
        FPublisher.Stop;

      hr := FCapture.Stop;
      if FAILED(hr) then
        AddStatus(Format('Stop/finalize failed: 0x%.8x',
                         [Cardinal(hr)]))
      else
        AddStatus('Capture stopped; live.json now reports live=false.');

      pnlPreview.Caption := 'Camera preview appears when streaming';
      pnlPreview.Invalidate;
    end
  else
    if Assigned(FPublisher) then
      FPublisher.Stop;
end;


procedure TfrmMain.btnCameraControlsClick(Sender: TObject);

begin

  if not Assigned(FCapture) or (FCapture.State <> csCapturing) then
    Exit;

  if not Assigned(FCameraDialog) then
    FCameraDialog := TMfCameraControlsDialog.Create(Self);

  FCameraDialog.Bind(FCapture.CameraControls);
  FCameraDialog.Show();
end;


procedure TfrmMain.btnStopClick(Sender: TObject);

begin

  StopStreaming();
  UpdateControls();
end;


procedure TfrmMain.btnOpenBrowserClick(Sender: TObject);
var
  Url: string;

begin

  Url := Trim(edPublicUrl.Text);

  if (Pos('http://',
          LowerCase(Url)) <> 1) and
     (Pos('https://',
          LowerCase(Url)) <> 1) then
    begin
      MessageDlg('Browser URL must be an HTTP or HTTPS address served by FxServe.'#13#10#13#10 +
                 'Example:'#13#10 +
                 'http://192.168.50.101:8080' + WEBCAM_STREAM_URL_PATH,
                 mtError,
                 [mbOK],
                 0);

      edPublicUrl.SetFocus;
      Exit;
    end;

  ShellExecute(Handle,
               'open',
               PChar(Url),
               nil,
               nil,
               SW_SHOWNORMAL);
end;


procedure TfrmMain.tmrStatusTimer(Sender: TObject);
var
  InitBytes: Integer;
  FragmentBytes: Integer;
  FragmentCount: UInt64;
  TotalBytes: UInt64;
  PublishedCount: Integer;

begin
  lblMotion.Caption := Format('Motion: %s - %.1f%% changed',
                               [BoolToStr(MotionDetector.MotionDetected, True), MotionDetector.MotionPercent]);
  if Assigned(FCapture) then
    begin
      if FCapture.State = csCapturing then
        begin
          if FCapture.VideoIdleMilliseconds > MotionDetector.MaximumFrameGap then
            begin
              if not FMotionSignalLost then
                begin
                  FMotionSignalLost := True;
                  StopMotionRecording();
                  MotionDetector.Reset();
                  AddStatus('No camera frames received. Clip closed; waiting for video to resume.');
                end;
            end
          else
            FMotionSignalLost := False;
          if FCapture.Recording and not MotionDetector.MotionDetected then
            StopMotionRecording();
        end;

      if FAILED(FCapture.RecordingError) and (FCapture.RecordingError <> FLastRecordingError) then
        begin
          FLastRecordingError := FCapture.RecordingError;
          MotionError(nil, Format('MP4 recording error 0x%.8x', [Cardinal(FLastRecordingError)]));
        end;

      if FAILED(FCapture.MotionError) and (FCapture.MotionError <> FLastMotionError) then
        begin
          FLastMotionError := FCapture.MotionError;
          MotionError(nil, Format('Camera pixel access failed: 0x%.8x', [Cardinal(FLastMotionError)]));
        end;

      if (FCapture.State = csError) then
        begin
          AddStatus(Format('Capture stopped after error 0x%.8x', [Cardinal(FCapture.LastError)]));
          StopStreaming();
          UpdateControls();
        end;
    end;

  if Assigned(FCapture) and (FCapture.State = csCapturing) then
    begin
      if not FPublisher.Service(FCapture,
                                PublishedCount) then
        begin
          if (FPublisher.LastError <> FLastPublisherError) then
            begin
              FLastPublisherError := FPublisher.LastError;
              AddStatus('Publish error: ' + FLastPublisherError);
            end;
        end
      else
        if (PublishedCount > 0) then
          AddStatus(Format('Published through FxServe: fragments %d-%d.',
                           [FPublisher.FirstPublishedSequence, FPublisher.LastPublishedSequence]));

      Caption := Format('MfWebCamStreamerMFex - Video %d / Audio %d / Preview %d',
                        [FCapture.VideoSamples,
                         FCapture.AudioSamples,
                         FCapture.PreviewVideoSamples]);

      if (FCapture.PreviewLastError <> S_OK) and
         (FCapture.PreviewLastError <> FLastPreviewError) then
        begin
          FLastPreviewError := FCapture.PreviewLastError;
          AddStatus(Format('EVR preview error: 0x%.8x',
                           [Cardinal(FLastPreviewError)]));
        end
      else
        if not FPreviewWarningShown and (FCapture.VideoSamples >= 30) and (FCapture.PreviewVideoSamples = 0) then
          begin
            FPreviewWarningShown := True;
            AddStatus(Format('EVR preview has no frames: requests=%d, preroll=%s, clock=%s.',
                             [FCapture.PreviewVideoRequests,
                             BoolToStr(FCapture.PreviewVideoPrerolled,
                                       True),
                             BoolToStr(FCapture.PreviewClockStarted,
                                       True)]));
          end;

      if FCapture.GetFmp4Diagnostics(InitBytes,
                                     FragmentBytes,
                                     FragmentCount,
                                     TotalBytes) and (FragmentCount <> FLastFragmentCount) then
        FLastFragmentCount := FragmentCount;
    end
  else
    Caption := 'MfWebCamStreamerMFex';
end;


procedure TfrmMain.FormResize(Sender: TObject);

begin

  if Assigned(FCapture) and Assigned(pnlPreview) then
    FCapture.ResizePreview(pnlPreview.ClientWidth,
                           pnlPreview.ClientHeight);
end;


procedure TfrmMain.PreviewWindowProc(var Message: TMessage);

begin

  if (Message.Msg = WM_ERASEBKGND) and Assigned(FCapture) and (FCapture.State = csCapturing) and
     (FCapture.PreviewVideoSamples > 0) then
    begin
      Message.Result := 1;
      Exit;
    end;

  FOldPreviewWindowProc(Message);

  if (Message.Msg = WM_PAINT) and Assigned(FCapture) and (FCapture.State = csCapturing) then
    FCapture.RepaintPreview();
end;

end.
