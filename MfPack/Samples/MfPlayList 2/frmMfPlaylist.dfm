object MfPlaylistForm: TMfPlaylistForm
  Left = 0
  Top = 0
  Caption = 'MfPlayList2 - Untitled'
  ClientHeight = 746
  ClientWidth = 1084
  Color = clBtnFace
  Constraints.MinHeight = 805
  Constraints.MinWidth = 1100
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  Menu = PlaylistMenu
  OldCreateOrder = True
  Position = poScreenCenter
  OnCloseQuery = FormCloseQuery
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  PixelsPerInch = 96
  TextHeight = 17
  object pnlOutput: TPanel
    Left = 0
    Top = 0
    Width = 1084
    Height = 45
    Align = alTop
    BevelOuter = bvNone
    Color = clWindow
    ParentBackground = False
    TabOrder = 3
    ExplicitWidth = 1126
    DesignSize = (
      1084
      45)
    object lblOutput: TLabel
      Left = 16
      Top = 15
      Width = 40
      Height = 17
      Caption = 'Output'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
    end
    object lblOutputStatus: TLabel
      Left = 422
      Top = 15
      Width = 564
      Height = 23
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = 'Local playback'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
      ExplicitWidth = 600
    end
    object cbxOutput: TComboBox
      Left = 78
      Top = 14
      Width = 110
      Height = 25
      Style = csDropDownList
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
      TabOrder = 0
      OnChange = OutputModeChanged
      Items.Strings = (
        'None'
        'Cast'
        'HEOS')
    end
    object btnCastSettings: TButton
      Left = 200
      Top = 10
      Width = 100
      Height = 29
      Caption = 'Cast settings...'
      TabOrder = 1
      OnClick = CastSettingsClick
    end
    object btnHeosSettings: TButton
      Left = 306
      Top = 10
      Width = 100
      Height = 29
      Caption = 'HEOS settings...'
      TabOrder = 2
      OnClick = HeosSettingsClick
    end
  end
  object pnlTransport: TPanel
    Left = 0
    Top = 378
    Width = 1084
    Height = 206
    Align = alBottom
    BevelOuter = bvNone
    Color = clWindow
    ParentBackground = False
    TabOrder = 1
    ExplicitTop = 412
    ExplicitWidth = 1129
    object Bevel1: TBevel
      Left = 6
      Top = 6
      Width = 1115
      Height = 115
    end
    object lblState: TLabel
      Left = 448
      Top = 20
      Width = 301
      Height = 20
      AutoSize = False
      Caption = 'State: Empty'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object lblCurrent: TLabel
      AlignWithMargins = True
      Left = 12
      Top = 129
      Width = 1066
      Height = 25
      Margins.Left = 12
      Margins.Right = 6
      Align = alBottom
      AutoSize = False
      Caption = 'No segment is playing'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
      ExplicitLeft = 0
      ExplicitTop = 132
      ExplicitWidth = 1129
    end
    object lblTime: TLabel
      AlignWithMargins = True
      Left = 16
      Top = 182
      Width = 1065
      Height = 21
      Margins.Left = 16
      Align = alBottom
      AutoSize = False
      Caption = 'Segment 00:00:00 / 00:00:00     Presentation clock 00:00:00'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
      ExplicitTop = 151
      ExplicitWidth = 1110
    end
    object lblReceiverVolume: TLabel
      Left = 16
      Top = 63
      Width = 156
      Height = 20
      AutoSize = False
      Caption = 'Receiver volume: --'
    end
    object btnPlay: TButton
      Left = 12
      Top = 14
      Width = 84
      Height = 32
      Caption = 'Play'
      TabOrder = 0
      OnClick = PlayClick
    end
    object btnPause: TButton
      Left = 98
      Top = 14
      Width = 84
      Height = 32
      Caption = 'Pause'
      TabOrder = 1
      OnClick = PauseClick
    end
    object btnStop: TButton
      Left = 184
      Top = 14
      Width = 84
      Height = 32
      Caption = 'Stop'
      TabOrder = 2
      OnClick = StopClick
    end
    object btnPlaySelected: TButton
      Left = 270
      Top = 14
      Width = 85
      Height = 32
      Caption = 'Play selected'
      TabOrder = 3
      OnClick = PlaySelectedClick
    end
    object prbSegment: TProgressBar
      Left = 0
      Top = 157
      Width = 1084
      Height = 22
      Cursor = crHandPoint
      Hint = 
        'Click to play from this position in the current segment, or righ' +
        't-click for the menu.'
      Align = alBottom
      Max = 1000
      ParentShowHint = False
      PopupMenu = pmProgress
      ShowHint = True
      TabOrder = 5
      OnContextPopup = ProgressContextPopup
      OnMouseDown = ProgressMouseDown
      ExplicitLeft = 10
      ExplicitWidth = 1097
    end
    object trkReceiverVolume: TTrackBar
      Left = 16
      Top = 87
      Width = 423
      Height = 32
      Enabled = False
      Max = 100
      PageSize = 10
      Frequency = 10
      TabOrder = 4
      OnChange = ReceiverVolumeChanged
    end
  end
  object pnlLog: TPanel
    Left = 0
    Top = 584
    Width = 1084
    Height = 162
    Align = alBottom
    BevelOuter = bvNone
    Color = clBlack
    Padding.Left = 16
    Padding.Right = 16
    Padding.Bottom = 12
    ParentBackground = False
    TabOrder = 2
    ExplicitTop = 618
    ExplicitWidth = 1129
    object lblLog: TLabel
      AlignWithMargins = True
      Left = 19
      Top = 3
      Width = 1046
      Height = 22
      Margins.Bottom = 0
      Align = alTop
      AutoSize = False
      Caption = 'Session events and trace'
      Color = clBlack
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWhite
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentColor = False
      ParentFont = False
      Transparent = True
      ExplicitLeft = 22
      ExplicitWidth = 1091
    end
    object memLog: TMemo
      Left = 16
      Top = 25
      Width = 1052
      Height = 125
      Align = alClient
      BevelInner = bvNone
      BevelKind = bkSoft
      BevelOuter = bvRaised
      BorderStyle = bsNone
      Color = 1449478
      Ctl3D = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clAqua
      Font.Height = -12
      Font.Name = 'Consolas'
      Font.Style = []
      ParentCtl3D = False
      ParentFont = False
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 0
      WordWrap = False
      ExplicitLeft = 6
      ExplicitWidth = 1107
    end
  end
  object pnlContent: TPanel
    Left = 0
    Top = 45
    Width = 1084
    Height = 333
    Align = alClient
    BevelOuter = bvNone
    Color = clWindow
    Padding.Left = 16
    Padding.Right = 16
    ParentBackground = False
    TabOrder = 0
    ExplicitTop = 80
    ExplicitWidth = 1120
    ExplicitHeight = 327
    object Splitter: TSplitter
      Left = 439
      Top = 0
      Width = 9
      Height = 333
      MinSize = 340
      ExplicitLeft = 552
      ExplicitHeight = 362
    end
    object pnlPlaylist: TPanel
      Left = 16
      Top = 0
      Width = 423
      Height = 333
      Align = alLeft
      BevelOuter = bvNone
      Constraints.MinWidth = 340
      TabOrder = 0
      ExplicitHeight = 362
      object lblPlaylist: TLabel
        Left = 0
        Top = 0
        Width = 423
        Height = 23
        Align = alTop
        AutoSize = False
        Caption = 'Playlist order'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -13
        Font.Name = 'Segoe UI'
        Font.Style = [fsBold]
        ParentFont = False
        ExplicitWidth = 385
      end
      object pnlEdit: TPanel
        Left = 335
        Top = 23
        Width = 88
        Height = 310
        Align = alRight
        BevelOuter = bvNone
        TabOrder = 1
        ExplicitLeft = 329
        ExplicitHeight = 339
        object btnAdd: TButton
          Left = 6
          Top = 3
          Width = 75
          Height = 28
          Caption = 'Add files...'
          TabOrder = 0
          OnClick = AddClick
        end
        object btnRemove: TButton
          Left = 6
          Top = 37
          Width = 75
          Height = 28
          Caption = 'Remove'
          TabOrder = 1
          OnClick = RemoveClick
        end
        object btnClear: TButton
          Left = 7
          Top = 71
          Width = 75
          Height = 28
          Caption = 'Clear'
          TabOrder = 2
          OnClick = ClearClick
        end
        object btnUp: TButton
          Left = 6
          Top = 115
          Width = 75
          Height = 28
          Caption = 'Up'
          TabOrder = 3
          OnClick = UpClick
        end
        object btnDown: TButton
          Left = 6
          Top = 143
          Width = 75
          Height = 28
          Caption = 'Down'
          TabOrder = 4
          OnClick = DownClick
        end
        object btnBuild: TButton
          Left = 6
          Top = 183
          Width = 75
          Height = 28
          Hint = 'Build playlist'
          Caption = 'Build'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 5
          OnClick = BuildClick
        end
        object btnRelease: TButton
          Left = 6
          Top = 217
          Width = 75
          Height = 29
          Hint = 'Close the sequence and session so the playlist can be edited.'
          Caption = 'Release'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 6
          OnClick = ReleaseClick
        end
        object chkLoop: TCheckBox
          Left = 6
          Top = 263
          Width = 71
          Height = 23
          Hint = 'Repeat the whole playlist until stopped.'
          Caption = 'Loop'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clWindowText
          Font.Height = -13
          Font.Name = 'Segoe UI'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 7
          OnClick = PlaybackModeChanged
        end
        object chkShuffle: TCheckBox
          Left = 6
          Top = 287
          Width = 70
          Height = 23
          Hint = 
            'Build a random playback order. Release the playlist to change th' +
            'is option.'
          Caption = 'Shuffle'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clWindowText
          Font.Height = -13
          Font.Name = 'Segoe UI'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 8
          OnClick = PlaybackModeChanged
        end
      end
      object lstPlaylist: TListBox
        Left = 0
        Top = 23
        Width = 335
        Height = 310
        Align = alClient
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -13
        Font.Name = 'Segoe UI'
        Font.Style = []
        ItemHeight = 17
        ParentFont = False
        ParentShowHint = False
        ShowHint = True
        TabOrder = 0
        OnClick = SelectionChanged
        OnDblClick = PlaySelectedClick
        OnDragDrop = PlaylistDragDrop
        OnDragOver = PlaylistDragOver
        OnEndDrag = PlaylistEndDrag
        OnStartDrag = PlaylistStartDrag
        ExplicitWidth = 323
        ExplicitHeight = 339
      end
    end
    object pnlPreview: TPanel
      Left = 448
      Top = 0
      Width = 620
      Height = 333
      Align = alClient
      BevelOuter = bvNone
      Color = clWindow
      ParentBackground = False
      TabOrder = 1
      ExplicitLeft = 561
      ExplicitWidth = 552
      ExplicitHeight = 362
      object lblPreview: TLabel
        Left = 0
        Top = 0
        Width = 620
        Height = 23
        Align = alTop
        AutoSize = False
        Caption = 'Video preview / audio artwork'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -13
        Font.Name = 'Segoe UI'
        Font.Style = []
        ParentFont = False
        ExplicitLeft = -2
        ExplicitTop = -1
        ExplicitWidth = 552
      end
      object pnlVideo: TPanel
        Left = 0
        Top = 23
        Width = 620
        Height = 310
        Align = alClient
        BevelOuter = bvNone
        Color = clBlack
        ParentBackground = False
        TabOrder = 0
        ExplicitLeft = 60
        ExplicitTop = 50
        ExplicitWidth = 688
        ExplicitHeight = 264
      end
      object pnlArtwork: TPanel
        Left = 0
        Top = 23
        Width = 620
        Height = 310
        Align = alClient
        BevelOuter = bvNone
        Color = 1449478
        ParentBackground = False
        ShowCaption = False
        TabOrder = 1
        Visible = False
        ExplicitLeft = 139
        ExplicitTop = 55
        ExplicitWidth = 238
        ExplicitHeight = 232
        object imgArtwork: TImage
          Left = 0
          Top = 0
          Width = 620
          Height = 310
          Align = alClient
          Center = True
          Proportional = True
          Stretch = True
          ExplicitLeft = -2
          ExplicitWidth = 695
          ExplicitHeight = 304
        end
      end
    end
  end
  object PositionTimer: TTimer
    Enabled = False
    Interval = 250
    OnTimer = PositionTimerTimer
    Left = 782
    Top = 10
  end
  object pmProgress: TPopupMenu
    AutoPopup = False
    Left = 860
    Top = 8
    object mnuPlayFromHere: TMenuItem
      Caption = 'Play from this position'
      OnClick = PlayFromHereClick
    end
  end
  object PlaylistMenu: TMainMenu
    Left = 938
    Top = 6
    object mnuFile: TMenuItem
      Caption = '&File'
      object mnuNewPlaylist: TMenuItem
        Caption = '&New playlist'
        ShortCut = 16462
        OnClick = NewPlaylistClick
      end
      object mnuOpenPlaylist: TMenuItem
        Caption = '&Open playlist...'
        ShortCut = 16463
        OnClick = OpenPlaylistClick
      end
      object mnuSavePlaylist: TMenuItem
        Caption = '&Save playlist'
        ShortCut = 16467
        OnClick = SavePlaylistClick
      end
      object mnuSavePlaylistAs: TMenuItem
        Caption = 'Save playlist &as...'
        ShortCut = 24659
        OnClick = SavePlaylistAsClick
      end
    end
    object mnuView: TMenuItem
      Caption = '&View'
      object mnuShowLog: TMenuItem
        Caption = 'Show &log'
        Checked = True
        OnClick = ShowLogClick
      end
    end
  end
  object OpenPlaylistDialog: TFileOpenDialog
    DefaultExtension = 'm3u8'
    FavoriteLinks = <>
    FileTypes = <
      item
        DisplayName = 'UTF-8 playlists (*.m3u8)'
        FileMask = '*.m3u8'
      end>
    Options = [fdoNoChangeDir, fdoForceFileSystem, fdoPathMustExist, fdoFileMustExist]
    Title = 'Open a named playlist'
    Left = 882
    Top = 76
  end
  object SavePlaylistDialog: TFileSaveDialog
    DefaultExtension = 'm3u8'
    FavoriteLinks = <>
    FileTypes = <
      item
        DisplayName = 'UTF-8 playlists (*.m3u8)'
        FileMask = '*.m3u8'
      end>
    Options = [fdoOverWritePrompt, fdoStrictFileTypes, fdoNoChangeDir, fdoForceFileSystem, fdoPathMustExist]
    Title = 'Save playlist as'
    Left = 786
    Top = 76
  end
end
