// FactoryX
//
// Copyright: © FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfWebCamStreamerMFex.pas
// Kind: Pascal Unit
// Release date: 25-12-2026
// Language: ENU
//
// Revision Version: 4.1.0
// Description: dpr, project file.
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
// Remarks: -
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
// Source: https://learn.microsoft.com/en-us/windows/win32/api/mfidl/nn-mfidl-imfextendedcameracontrol
//
// Copyright (c) Microsoft. All rights reserved.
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
program MfWebCamStreamerMFex;

uses

  WinApi.ComBaseApi,
  WinApi.ActiveX.ObjBase,

  System.Win.ComObj,
  System.SysUtils,

  Vcl.Forms,

  WinApi.MediaFoundationApi.MfApi,


  Form.Main in 'Form.Main.pas' {frmMain},
  CamControl in 'CamControl.pas',
  dlgMfCameraControls in 'dlgMfCameraControls.pas' {MfCameraControlsDialog},
  FxServePublisher in 'FxServePublisher.pas',
  SimpleAvCapture in 'SimpleAvCapture.pas',
  SimpleFmp4ByteStream in 'SimpleFmp4ByteStream.pas',
  MfCameraSettings in 'MfCameraSettings.pas',
  MfMotionRecorder in 'MfMotionRecorder.pas';

{$R *.res}

begin

  OleCheck(CoInitializeEx(nil,
                          COINIT_APARTMENTTHREADED));

  try
    OleCheck(MFStartup(MF_VERSION,
                       MFSTARTUP_FULL));
    try
      Application.Initialize;
      Application.MainFormOnTaskbar := True;
      Application.Title := 'MfWebCamStreamerMFex';
      Application.CreateForm(TfrmMain, frmMain);

      try
        if (ParamCount = 1) and (ParamStr(1) = '--smoke') then
          begin
            Application.ProcessMessages();
            frmMain.Close();
            Application.ProcessMessages();
          end
        else
          Application.Run();

      finally
        FreeAndNil(frmMain);
      end;

    finally
      MFShutdown();
    end;

  finally
    CoUninitialize();
  end;
end.

