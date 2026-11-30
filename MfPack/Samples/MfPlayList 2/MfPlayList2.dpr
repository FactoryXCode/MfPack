program MfPlayList2;

{$APPTYPE GUI}

uses
  System.SysUtils,
  System.Math,
  Vcl.Forms,
  WinApi.ComBaseApi,
  WinApi.ActiveX.ObjBase,
  Vcl.Themes,
  Vcl.Styles,
  dlgCastRename in 'dlgCastRename.pas' {CastRenameDialog},
  frmMfPlaylist in 'frmMfPlaylist.pas' {MfPlaylistForm},
  frmMfPlaylistCastSettings in 'frmMfPlaylistCastSettings.pas' {PlaylistCastSettingsDialog},
  frmMfPlaylistHeosSettings in 'frmMfPlaylistHeosSettings.pas' {PlaylistHeosSettingsDialog},
  LWFileBrowserExDlg in 'LWFileBrowserExDlg.pas' {LWFileBrowserExDlg},
  MfArtworkCaption in 'MfArtworkCaption.pas',
  MfPlaylistAudioTap in 'MfPlaylistAudioTap.pas',
  MfPlaylistCastDiscovery in 'MfPlaylistCastDiscovery.pas',
  MfPlaylistFile in 'MfPlaylistFile.pas',
  MfPlaylistOutputSettings in 'MfPlaylistOutputSettings.pas',
  MfPlaylistPlayer in 'MfPlaylistPlayer.pas',
  MfPlaylistReceiverVolume in 'MfPlaylistReceiverVolume.pas',
  MfPlaylistRemote in 'MfPlaylistRemote.pas',
  MfPlaylistSettingsUi in 'MfPlaylistSettingsUi.pas',
  RDJ.FilenameParser in 'RDJ.FilenameParser.pas',
  RDJ.HeosAacEncoder in 'RDJ.HeosAacEncoder.pas',
  RDJ.HeosAudioServer in 'RDJ.HeosAudioServer.pas',
  RDJ.HeosOutput in 'RDJ.HeosOutput.pas',
  RDJ.RadioAudioServer in 'RDJ.RadioAudioServer.pas',
  RDJ_NetWorkStationsScanner in 'RDJ_NetWorkStationsScanner.pas';

{$R *.res}

var
  ComStatus: HRESULT;
  SavedMask: TFPUExceptionMask;
  Smoke: Boolean;

begin

  Smoke := (ParamCount = 1) and SameText(ParamStr(1),
                                         '--smoke');
  SavedMask := GetExceptionMask();
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  try
    try
      ComStatus := CoInitializeEx(nil,
                                  COINIT_APARTMENTTHREADED);
      if (ComStatus < 0) then
        raise Exception.CreateFmt('COM initialization failed (HRESULT $%.8x).',
                                  [Cardinal(ComStatus)]);
      try
        Application.Initialize();
        Application.Title := 'MfPlayList2 - Named Playlists';
        Application.MainFormOnTaskbar := True;
        Application.ShowMainForm := not Smoke;
        Application.CreateForm(TMfPlaylistForm, MfPlaylistForm);
  Application.CreateForm(TCastRenameDialog, CastRenameDialog);
  Application.CreateForm(TMfPlaylistForm, MfPlaylistForm);
  try
          if Smoke then
            Application.ProcessMessages()
          else
            Application.Run();
        finally
          FreeAndNil(MfPlaylistForm);
        end;
      finally
        CoUninitialize();
      end;
    except
      on E: Exception do
        begin

          if not Smoke then
            Application.ShowException(E);
          ExitCode := 1;
        end;
    end;
  finally
    ClearExceptions(False);
    SetExceptionMask(SavedMask);
  end;
end.
