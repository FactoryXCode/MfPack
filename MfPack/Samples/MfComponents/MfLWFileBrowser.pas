// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfLWFileBrowser.pas
// Kind: Pascal Unit Component
// Release date: 18-11-2022
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Reusable RDJPro filebrowser dialog component with network support.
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
unit MfLWFileBrowser;

interface

uses

  {System}
  System.Classes,
  System.SysUtils,
  System.UITypes,
  {Vcl}
  Vcl.Forms,
  {MfComponents}
  MfLWFileBrowserDialog;

const

  fbxAudio = MfLWFileBrowserDialog.fbxAudio;
  fbxGraphics = MfLWFileBrowserDialog.fbxGraphics;
  fbxVideo = MfLWFileBrowserDialog.fbxVideo;
  fbxPlayList = MfLWFileBrowserDialog.fbxPlayList;
  fbxMedia = MfLWFileBrowserDialog.fbxMedia;

type

  TMfLWFileBrowserFilter = TLWFileBrowserExFilter;

  TMfLWFileBrowser = class(TComponent)
  private

    FFileFilter: TMfLWFileBrowserFilter;
    FInitialDirectory: string;
    FLastDirectory: string;
    FTitle: string;
    FFileName: TFileName;
    FFileURI: string;
    FAudioDuration: string;
    FAutoDiscoverNetwork: Boolean;
    FExecuting: Boolean;
    FCustomFilter: string;
    FSelectFolder: Boolean;
    FRequiredFile: string;
    FAllowCreateFolder: Boolean;
    FFastNetworkBrowsing: Boolean;
    FOnSelection: TNotifyEvent;

    procedure SetInitialDirectory(const Value: string);

  protected

    function CreateBrowserDialog(): TMfLWFileBrowserDialog; virtual;
    function ShowBrowserDialog(ADialog: TMfLWFileBrowserDialog): TModalResult; virtual;

  public

    constructor Create(AOwner: TComponent); override;

    function Execute(): Boolean;

    property FileName: TFileName read FFileName;
    property FileURI: string read FFileURI;
    property AudioDuration: string read FAudioDuration;
    property SelectedDirectory: string read FLastDirectory;

  published

    property FileFilter: TMfLWFileBrowserFilter read FFileFilter write FFileFilter default fbxAudio;
    property InitialDirectory: string read FInitialDirectory write SetInitialDirectory;
    property Title: string read FTitle write FTitle;
    property CustomFilter: string read FCustomFilter write FCustomFilter;
    property SelectFolder: Boolean read FSelectFolder write FSelectFolder default False;
    property RequiredFile: string read FRequiredFile write FRequiredFile;
    property AllowCreateFolder: Boolean read FAllowCreateFolder write FAllowCreateFolder default False;
    property FastNetworkBrowsing: Boolean read FFastNetworkBrowsing write FFastNetworkBrowsing default False;
    property AutoDiscoverNetwork: Boolean read FAutoDiscoverNetwork write FAutoDiscoverNetwork default True;
    property OnSelection: TNotifyEvent read FOnSelection write FOnSelection;
  end;

procedure Register();


implementation

uses

  {WinApi}
  Winapi.Windows,
  Winapi.ActiveX,
  {System}
  System.Win.ComObj,
  {MediaFoundationApi}
  WinApi.MediaFoundationApi.MfApi,
  WinApi.MediaFoundationApi.MfObjects;


constructor TMfLWFileBrowser.Create(AOwner: TComponent);
begin

  inherited Create(AOwner);

  FFileFilter := fbxAudio;
  FAutoDiscoverNetwork := True;
end;


procedure TMfLWFileBrowser.SetInitialDirectory(const Value: string);
begin

  if (FInitialDirectory <> Value) then
    begin
      FInitialDirectory := Value;
      FLastDirectory := '';
    end;
end;


function TMfLWFileBrowser.CreateBrowserDialog(): TMfLWFileBrowserDialog;
begin

  Result := TMfLWFileBrowserDialog.CreateConfigured(Self,
                                                    FAutoDiscoverNetwork,
                                                    FFastNetworkBrowsing);
end;


function TMfLWFileBrowser.ShowBrowserDialog(ADialog: TMfLWFileBrowserDialog): TModalResult;
begin

  Result := ADialog.ShowModal();
end;


function TMfLWFileBrowser.Execute(): Boolean;
var
  Dialog: TMfLWFileBrowserDialog;
  ComInitialized: Boolean;
  MfInitialized: Boolean;
  Status: HRESULT;

begin

  if FExecuting then
    raise EInvalidOperation.Create('The file browser is already executing.');

  FExecuting := True;
  FFileName := '';
  FFileURI := '';
  FAudioDuration := '';
  ComInitialized := False;
  MfInitialized := False;

  try
    Status := CoInitializeEx(nil,
                             COINIT_APARTMENTTHREADED);
    ComInitialized := Succeeded(Status);

    if not ComInitialized and (Status <> RPC_E_CHANGED_MODE) then
      OleCheck(Status);

    if (FCustomFilter = '') and not FSelectFolder and (FFileFilter in [fbxAudio, fbxVideo, fbxMedia]) then
      begin
        OleCheck(MFStartup(MF_VERSION,
                           MFSTARTUP_FULL));
        MfInitialized := True;
      end;

    Dialog := CreateBrowserDialog();

    try
      Dialog.FileFilter := FFileFilter;
      Dialog.CustomFilter := FCustomFilter;
      Dialog.ConfigureSelection(FSelectFolder,
                                  FRequiredFile,
                                  FAllowCreateFolder);

      if (FLastDirectory <> '') then
        Dialog.SetInitialDirectory(FLastDirectory)
      else
        Dialog.SetInitialDirectory(FInitialDirectory);

      if (FTitle <> '') then
        Dialog.Caption := FTitle;

      Result := ShowBrowserDialog(Dialog) = mrOk;
      FLastDirectory := Dialog.flbFiles.Directory;

      if Result then
        begin
          FFileName := Dialog.FileName;
          FFileURI := Dialog.FileURI;
          FAudioDuration := Dialog.AudioDuration;
        end;

    finally
      Dialog.Free();
    end;

  finally
    if MfInitialized then
      MFShutdown();

    if ComInitialized then
      CoUninitialize();

    FExecuting := False;
  end;

  if Result and Assigned(FOnSelection) then
    FOnSelection(Self);
end;


procedure Register();
begin

  System.Classes.RegisterComponents('MfPack Dialog Samples',
                                     [TMfLWFileBrowser]);
end;


initialization
  System.Classes.RegisterClass(TMfLWFileBrowser);

finalization
  System.Classes.UnRegisterClass(TMfLWFileBrowser);

end.
