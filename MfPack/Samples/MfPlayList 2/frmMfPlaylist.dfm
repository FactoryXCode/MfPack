object MfPlaylistForm: TMfPlaylistForm
  Left = 0
  Top = 0
  Caption = 'MfPlayList2 - Untitled'
  ClientHeight = 780
  ClientWidth = 1120
  Color = clBtnFace
  Constraints.MinHeight = 688
  Constraints.MinWidth = 980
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
    Width = 1120
    Height = 80
    Align = alTop
    BevelOuter = bvNone
    Color = clWindow
    ParentBackground = False
    TabOrder = 3
    DesignSize = (
      1120
      80)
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
      Width = 600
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
    end
    object cbxOutput: TComboBox
      Left = 78
      Top = 12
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
    Top = 407
    Width = 1120
    Height = 173
    Align = alBottom
    BevelOuter = bvNone
    Color = clWindow
    ParentBackground = False
    TabOrder = 1
    DesignSize = (
      1120
      173)
    object lblState: TLabel
      Left = 700
      Top = 20
      Width = 260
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
      Left = 16
      Top = 98
      Width = 1060
      Height = 19
      Anchors = [akLeft, akTop, akRight]
      AutoSize = False
      Caption = 'No segment is playing'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentFont = False
    end
    object lblTime: TLabel
      AlignWithMargins = True
      Left = 16
      Top = 149
      Width = 1101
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
    end
    object lblReceiverVolume: TLabel
      Left = 248
      Top = 59
      Width = 230
      Height = 20
      AutoSize = False
      Caption = 'Receiver volume: --'
    end
    object chkLoop: TCheckBox
      Left = 16
      Top = 56
      Width = 90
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
      TabOrder = 6
      OnClick = PlaybackModeChanged
    end
    object chkShuffle: TCheckBox
      Left = 104
      Top = 56
      Width = 100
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
      TabOrder = 7
      OnClick = PlaybackModeChanged
    end
    object btnBuild: TButton
      Left = 16
      Top = 12
      Width = 90
      Height = 32
      Caption = 'Build playlist'
      TabOrder = 0
      OnClick = BuildClick
    end
    object btnPlay: TButton
      Left = 209
      Top = 12
      Width = 84
      Height = 32
      Caption = 'Play'
      TabOrder = 1
      OnClick = PlayClick
    end
    object btnPause: TButton
      Left = 298
      Top = 12
      Width = 84
      Height = 32
      Caption = 'Pause'
      TabOrder = 2
      OnClick = PauseClick
    end
    object btnStop: TButton
      Left = 388
      Top = 12
      Width = 84
      Height = 32
      Caption = 'Stop'
      TabOrder = 3
      OnClick = StopClick
    end
    object btnPlaySelected: TButton
      Left = 478
      Top = 12
      Width = 85
      Height = 32
      Caption = 'Play selected'
      TabOrder = 4
      OnClick = PlaySelectedClick
    end
    object btnRelease: TButton
      Left = 108
      Top = 12
      Width = 90
      Height = 32
      Hint = 'Close the sequence and session so the playlist can be edited.'
      Caption = 'Release'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 5
      OnClick = ReleaseClick
    end
    object prbSegment: TProgressBar
      Left = 6
      Top = 123
      Width = 1088
      Height = 22
      Cursor = crHandPoint
      Hint = 
        'Click to play from this position in the current segment, or righ' +
        't-click for the menu.'
      Anchors = [akLeft, akTop, akRight]
      Max = 1000
      ParentShowHint = False
      PopupMenu = pmProgress
      ShowHint = True
      TabOrder = 8
      OnContextPopup = ProgressContextPopup
      OnMouseDown = ProgressMouseDown
    end
    object trkReceiverVolume: TTrackBar
      Left = 240
      Top = 83
      Width = 859
      Height = 32
      Enabled = False
      Max = 100
      PageSize = 10
      Frequency = 10
      TabOrder = 9
      OnChange = ReceiverVolumeChanged
    end
  end
  object pnlLog: TPanel
    Left = 0
    Top = 580
    Width = 1120
    Height = 200
    Align = alBottom
    BevelOuter = bvNone
    Color = clWindow
    Padding.Left = 16
    Padding.Right = 16
    Padding.Bottom = 12
    ParentBackground = False
    TabOrder = 2
    object lblLog: TLabel
      Left = 16
      Top = 0
      Width = 1088
      Height = 25
      Align = alTop
      AutoSize = False
      Caption = 'Session events and learning trace'
      Color = 4865081
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = []
      ParentColor = False
      ParentFont = False
      ExplicitTop = 2
    end
    object memLog: TMemo
      Left = 16
      Top = 25
      Width = 1088
      Height = 163
      Align = alClient
      BevelKind = bkSoft
      BevelOuter = bvNone
      BorderStyle = bsNone
      Color = 1449478
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clAqua
      Font.Height = -12
      Font.Name = 'Consolas'
      Font.Style = []
      ParentFont = False
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 0
      WordWrap = False
    end
  end
  object pnlContent: TPanel
    Left = 0
    Top = 80
    Width = 1120
    Height = 327
    Align = alClient
    BevelOuter = bvNone
    Color = clWindow
    Padding.Left = 16
    Padding.Right = 16
    ParentBackground = False
    TabOrder = 0
    object Splitter: TSplitter
      Left = 401
      Top = 0
      Width = 10
      Height = 327
      MinSize = 340
      ExplicitLeft = 394
      ExplicitHeight = 292
    end
    object pnlPlaylist: TPanel
      Left = 16
      Top = 0
      Width = 385
      Height = 327
      Align = alLeft
      BevelOuter = bvNone
      Constraints.MinWidth = 340
      TabOrder = 0
      object lblPlaylist: TLabel
        Left = 0
        Top = 0
        Width = 385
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
      end
      object pnlEdit: TPanel
        Left = 0
        Top = 287
        Width = 385
        Height = 40
        Align = alBottom
        BevelOuter = bvNone
        TabOrder = 1
        object btnAdd: TButton
          Left = 0
          Top = 10
          Width = 75
          Height = 28
          Caption = 'Add files...'
          TabOrder = 0
          OnClick = AddClick
        end
        object btnRemove: TButton
          Left = 76
          Top = 10
          Width = 75
          Height = 28
          Caption = 'Remove'
          TabOrder = 1
          OnClick = RemoveClick
        end
        object btnClear: TButton
          Left = 152
          Top = 10
          Width = 75
          Height = 28
          Caption = 'Clear'
          TabOrder = 2
          OnClick = ClearClick
        end
        object btnUp: TButton
          Left = 228
          Top = 10
          Width = 75
          Height = 28
          Caption = 'Up'
          TabOrder = 3
          OnClick = UpClick
        end
        object btnDown: TButton
          Left = 304
          Top = 10
          Width = 75
          Height = 28
          Caption = 'Down'
          TabOrder = 4
          OnClick = DownClick
        end
      end
      object lstPlaylist: TListBox
        Left = 0
        Top = 23
        Width = 385
        Height = 264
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
      end
    end
    object pnlPreview: TPanel
      Left = 411
      Top = 0
      Width = 693
      Height = 327
      Align = alClient
      BevelOuter = bvNone
      Color = clWindow
      ParentBackground = False
      TabOrder = 1
      object lblPreview: TLabel
        Left = 0
        Top = 0
        Width = 693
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
      end
      object pnlVideo: TPanel
        Left = 40
        Top = 28
        Width = 688
        Height = 264
        BevelOuter = bvNone
        Color = clBlack
        ParentBackground = False
        TabOrder = 0
      end
      object pnlArtwork: TPanel
        AlignWithMargins = True
        Left = 3
        Top = 26
        Width = 687
        Height = 298
        Align = alClient
        AutoSize = True
        BevelOuter = bvNone
        Color = clBlack
        ParentBackground = False
        ShowCaption = False
        TabOrder = 1
        Visible = False
        object imgArtwork: TImage
          Left = 0
          Top = 0
          Width = 687
          Height = 298
          Align = alClient
          Center = True
          Proportional = True
          Stretch = True
          ExplicitLeft = 6
          ExplicitTop = 5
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
    Left = 1044
    Top = 6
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
    Left = 1044
    Top = 56
  end
end
