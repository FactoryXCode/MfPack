object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'MfWebCamStreamerMFex'
  ClientHeight = 854
  ClientWidth = 724
  Color = clBtnFace
  Constraints.MinHeight = 800
  Constraints.MinWidth = 740
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'Tahoma'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnResize = FormResize
  PixelsPerInch = 96
  TextHeight = 13
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 724
    Height = 184
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lblCamera: TLabel
      Left = 4
      Top = 19
      Width = 104
      Height = 13
      Alignment = taRightJustify
      AutoSize = False
      Caption = 'Camera:'
    end
    object lblMicrophone: TLabel
      Left = 4
      Top = 47
      Width = 104
      Height = 13
      Alignment = taRightJustify
      AutoSize = False
      Caption = 'Microphone:'
    end
    object lblPublishFolder: TLabel
      Left = 4
      Top = 78
      Width = 104
      Height = 13
      Alignment = taRightJustify
      AutoSize = False
      Caption = 'FxServe folder:'
    end
    object lblPublicUrl: TLabel
      Left = 2
      Top = 108
      Width = 104
      Height = 13
      Alignment = taRightJustify
      AutoSize = False
      Caption = 'Browser URL:'
    end
    object btnCameraControls: TButton
      Left = 584
      Top = 12
      Width = 120
      Height = 27
      Caption = 'Camera controls...'
      Enabled = False
      TabOrder = 10
      OnClick = btnCameraControlsClick
    end
    object cbCamera: TComboBox
      Left = 114
      Top = 16
      Width = 459
      Height = 21
      Style = csDropDownList
      TabOrder = 0
    end
    object cbMicrophone: TComboBox
      Left = 112
      Top = 43
      Width = 461
      Height = 21
      Style = csDropDownList
      TabOrder = 1
    end
    object edPublishFolder: TEdit
      Left = 112
      Top = 73
      Width = 499
      Height = 21
      TabOrder = 2
    end
    object btnBrowsePublishFolder: TButton
      Left = 614
      Top = 68
      Width = 90
      Height = 29
      Caption = 'Select folder...'
      TabOrder = 3
      OnClick = btnBrowsePublishFolderClick
    end
    object edPublicUrl: TEdit
      Left = 112
      Top = 103
      Width = 499
      Height = 21
      TabOrder = 4
    end
    object btnOpenBrowser: TButton
      Left = 614
      Top = 135
      Width = 90
      Height = 29
      Caption = 'Open browser'
      TabOrder = 5
      OnClick = btnOpenBrowserClick
    end
    object btnStart: TButton
      Left = 112
      Top = 140
      Width = 90
      Height = 32
      Caption = 'Start streaming'
      TabOrder = 6
      OnClick = btnStartClick
    end
    object btnStop: TButton
      Left = 208
      Top = 140
      Width = 90
      Height = 32
      Caption = 'Stop'
      TabOrder = 7
      OnClick = btnStopClick
    end
    object chkMonitorAudio: TCheckBox
      Left = 318
      Top = 147
      Width = 188
      Height = 17
      Caption = 'Monitor microphone locally'
      TabOrder = 8
    end
    object btnSelectBrowserUrl: TButton
      Left = 614
      Top = 100
      Width = 90
      Height = 29
      Caption = 'Select folder...'
      TabOrder = 9
      OnClick = btnSelectBrowserUrlClick
    end
  end
  object pnlMotion: TPanel
    Left = 0
    Top = 184
    Width = 724
    Height = 248
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 3
    object lblSensitivity: TLabel
      Left = 8
      Top = 43
      Width = 80
      Height = 13
      Caption = 'Sensitivity 0-100'
    end
    object lblChangedPercent: TLabel
      Left = 150
      Top = 43
      Width = 82
      Height = 13
      Caption = 'Changed area %'
    end
    object lblMinimumMotionTime: TLabel
      Left = 304
      Top = 43
      Width = 75
      Height = 13
      Caption = 'Min motion (ms)'
    end
    object lblQuietTime: TLabel
      Left = 484
      Top = 43
      Width = 73
      Height = 13
      Caption = 'Stop quiet (ms)'
    end
    object lblMotionAreas: TLabel
      Left = 8
      Top = 68
      Width = 383
      Height = 13
      Caption = 
        'Detection areas: percentages; On is 1 or 0. Overlapping areas fo' +
        'rm one region.'
    end
    object lblMotion: TLabel
      Left = 8
      Top = 201
      Width = 700
      Height = 17
      Hint = 
        'Current frame change, not object presence. The percentage may re' +
        'turn to zero while recording continues through the quiet delay.'
      AutoSize = False
      Caption = 'Motion monitoring idle'
      ParentShowHint = False
      ShowHint = True
    end
    object lblRecording: TLabel
      Left = 8
      Top = 223
      Width = 700
      Height = 17
      AutoSize = False
      Caption = 'Recording idle'
    end
    object chkAutoRecord: TCheckBox
      Left = 8
      Top = 10
      Width = 182
      Height = 20
      Hint = 
        'Automatically open a new MP4 clip on motion and close it after t' +
        'he quiet delay. Preview and streaming continue.'
      Caption = 'Record on motion to:'
      Checked = True
      ParentShowHint = False
      ShowHint = True
      State = cbChecked
      TabOrder = 0
      OnClick = chkAutoRecordClick
    end
    object edRecordingFolder: TEdit
      Left = 194
      Top = 8
      Width = 416
      Height = 21
      Hint = 
        'Private folder for new MP4 clips. Existing files are never overw' +
        'ritten.'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 1
    end
    object btnBrowseRecordFolder: TButton
      Left = 616
      Top = 5
      Width = 98
      Height = 27
      Caption = 'Record folder...'
      TabOrder = 2
      OnClick = btnBrowseRecordFolderClick
    end
    object edSensitivity: TEdit
      Left = 94
      Top = 39
      Width = 45
      Height = 21
      Hint = 
        'Integer 0-100. Higher values detect smaller brightness changes. ' +
        'Zero is least sensitive.'#13#10'Checked when leaving a field or clicki' +
        'ng Apply: numbers are limited to the allowed range; empty or non' +
        '-numeric text restores the currently applied value. Click Apply ' +
        'settings to activate changes.'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 3
      Text = '50'
      OnExit = MotionSettingExit
    end
    object edChangedPercent: TEdit
      Left = 246
      Top = 39
      Width = 45
      Height = 21
      Hint = 
        'Integer 1-100%. Minimum percentage of the selected areas that mu' +
        'st change. Increase it to reject small changes or camera noise.'#13 +
        #10'Checked when leaving a field or clicking Apply: numbers are lim' +
        'ited to the allowed range; empty or non-numeric text restores th' +
        'e currently applied value. Click Apply settings to activate chan' +
        'ges.'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 4
      Text = '2'
      OnExit = MotionSettingExit
    end
    object edMinimumMotionTime: TEdit
      Left = 402
      Top = 39
      Width = 64
      Height = 21
      Hint = 
        'Integer 0-60000 ms. Positive values require repeated movement ov' +
        'er this span, tolerating gaps up to 250 ms. Zero can trigger on ' +
        'one noise spike.'#13#10'Checked when leaving a field or clicking Apply' +
        ': numbers are limited to the allowed range; empty or non-numeric' +
        ' text restores the currently applied value. Click Apply settings' +
        ' to activate changes.'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 5
      Text = '200'
      OnExit = MotionSettingExit
    end
    object edQuietTime: TEdit
      Left = 578
      Top = 39
      Width = 64
      Height = 21
      Hint = 
        'Integer 0-60000 ms of quiet before the clip closes. Each new det' +
        'ection restarts this countdown for the same recording. Zero stop' +
        's on the first quiet frame.'#13#10'Checked when leaving a field or cli' +
        'cking Apply: numbers are limited to the allowed range; empty or ' +
        'non-numeric text restores the currently applied value. Click App' +
        'ly settings to activate changes.'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 6
      Text = '2000'
      OnExit = MotionSettingExit
    end
    object grdMotionAreas: TStringGrid
      Left = 8
      Top = 87
      Width = 590
      Height = 106
      Hint = 
        'On: positive integers become 1; zero or negative integers become' +
        ' 0.'#13#10'Coordinates: 0-100%. Right must exceed Left; Bottom must ex' +
        'ceed Top. The opposite edge is adjusted where possible; boundary' +
        ' pairs become 99-100 or 0-1.'#13#10'Checked when leaving a cell or the' +
        ' grid, and on Apply. Complete partly filled rows; errors appear ' +
        'in the status log. Click Apply settings to activate changes.'
      ColCount = 6
      DefaultColWidth = 94
      FixedCols = 0
      RowCount = 2
      Options = [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine, goEditing]
      ParentShowHint = False
      ShowHint = True
      TabOrder = 7
      OnExit = grdMotionAreasExit
      OnSelectCell = grdMotionAreasSelectCell
    end
    object btnAddMotionArea: TButton
      Left = 608
      Top = 87
      Width = 106
      Height = 28
      Caption = 'Add area'
      TabOrder = 8
      OnClick = btnAddMotionAreaClick
    end
    object btnRemoveMotionArea: TButton
      Left = 608
      Top = 121
      Width = 106
      Height = 28
      Hint = 
        'Remove this row, then Apply settings. An empty list restores who' +
        'le-frame monitoring.'
      Caption = 'Remove area'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 9
      OnClick = btnRemoveMotionAreaClick
    end
    object btnApplyMotion: TButton
      Left = 608
      Top = 155
      Width = 106
      Height = 36
      Hint = 
        'Check all values and activate the settings. Numbers are limited ' +
        'to their ranges and area edges are corrected automatically. Empt' +
        'y or non-numeric setting fields restore their applied values. An' +
        ' active clip closes and the next frame establishes a new baselin' +
        'e.'
      Caption = 'Apply settings'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 10
      OnClick = btnApplyMotionClick
    end
  end
  object memStatus: TMemo
    Left = 0
    Top = 775
    Width = 724
    Height = 79
    Align = alBottom
    ReadOnly = True
    ScrollBars = ssVertical
    TabOrder = 2
  end
  object pnlPreview: TPanel
    Left = 0
    Top = 432
    Width = 724
    Height = 343
    Align = alClient
    BevelOuter = bvLowered
    Caption = 'Camera preview appears when streaming'
    Color = clBlack
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clSilver
    Font.Height = -11
    Font.Name = 'Tahoma'
    Font.Style = []
    ParentBackground = False
    ParentFont = False
    TabOrder = 1
  end
  object tmrStatus: TTimer
    Interval = 250
    OnTimer = tmrStatusTimer
    Left = 544
    Top = 134
  end
  object MotionDetector: TMfMotionDetector
    QuietTime = 2000
    Areas = <>
    OnMotionStarted = MotionStarted
    OnMotionStopped = MotionStopped
    OnError = MotionError
    Left = 40
    Top = 480
  end
  object RecordingFolderBrowser: TMfLWFileBrowser
    Title = 'Choose a private folder for motion recordings'
    CustomFilter = 'All files (*.*)|*.*'
    SelectFolder = True
    AllowCreateFolder = True
    FastNetworkBrowsing = True
    Left = 80
    Top = 480
  end
end
