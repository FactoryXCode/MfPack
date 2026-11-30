object PlaylistHeosSettingsDialog: TPlaylistHeosSettingsDialog
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'HEOS settings'
  ClientHeight = 526
  ClientWidth = 600
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  FormStyle = fsStayOnTop
  OldCreateOrder = True
  Position = poOwnerFormCenter
  PixelsPerInch = 96
  TextHeight = 17
  object lblDevices: TLabel
    Left = 16
    Top = 12
    Width = 400
    Height = 18
    AutoSize = False
    Caption = 'HEOS devices'
    FocusControl = lstReceivers
    WordWrap = True
  end
  object lblHost: TLabel
    Left = 16
    Top = 148
    Width = 350
    Height = 18
    AutoSize = False
    Caption = 'Receiver IPv4 address'
    FocusControl = edtHost
    WordWrap = True
  end
  object lblPlayer: TLabel
    Left = 16
    Top = 206
    Width = 350
    Height = 18
    AutoSize = False
    Caption = 'Player'
    FocusControl = cbxPlayers
    WordWrap = True
  end
  object lblPlayerId: TLabel
    Left = 402
    Top = 206
    Width = 180
    Height = 18
    AutoSize = False
    Caption = 'Player ID'
    FocusControl = edtPlayerId
    WordWrap = True
  end
  object lblAddress: TLabel
    Left = 16
    Top = 266
    Width = 370
    Height = 18
    AutoSize = False
    Caption = 'PC IPv4 address (blank = automatic)'
    FocusControl = edtAddress
    WordWrap = True
  end
  object lblPort: TLabel
    Left = 402
    Top = 266
    Width = 182
    Height = 18
    AutoSize = False
    Caption = 'HTTP port (0 = automatic)'
    FocusControl = edtPort
    WordWrap = True
  end
  object lblBitrate: TLabel
    Left = 16
    Top = 326
    Width = 400
    Height = 18
    AutoSize = False
    Caption = 'AAC bitrate (kbps), stereo, 48 kHz'
    FocusControl = cbxBitrate
    WordWrap = True
  end
  object lblStatus: TLabel
    Left = 16
    Top = 394
    Width = 568
    Height = 62
    AutoSize = False
    Caption = 
      'HEOS receives playlist audio, including the audio from video fil' +
      'es. Local playback stays active.'
    WordWrap = True
  end
  object lstReceivers: TListBox
    Left = 16
    Top = 36
    Width = 450
    Height = 100
    ItemHeight = 17
    TabOrder = 0
    OnClick = DeviceClick
  end
  object btnDiscover: TButton
    Left = 476
    Top = 36
    Width = 108
    Height = 30
    Caption = 'Discover'
    TabOrder = 1
    OnClick = DiscoverClick
  end
  object edtHost: TEdit
    Left = 16
    Top = 170
    Width = 450
    Height = 25
    TabOrder = 2
  end
  object btnLoadPlayers: TButton
    Left = 476
    Top = 168
    Width = 108
    Height = 30
    Caption = 'Load players'
    TabOrder = 3
    OnClick = LoadPlayersClick
  end
  object cbxPlayers: TComboBox
    Left = 16
    Top = 228
    Width = 370
    Height = 25
    Style = csDropDownList
    TabOrder = 4
    OnChange = PlayerClick
  end
  object edtPlayerId: TEdit
    Left = 402
    Top = 228
    Width = 182
    Height = 25
    TabOrder = 5
  end
  object edtAddress: TEdit
    Left = 16
    Top = 288
    Width = 370
    Height = 25
    TabOrder = 6
  end
  object edtPort: TEdit
    Left = 402
    Top = 288
    Width = 182
    Height = 25
    TabOrder = 7
  end
  object cbxBitrate: TComboBox
    Left = 16
    Top = 348
    Width = 180
    Height = 25
    Style = csDropDownList
    TabOrder = 8
    Items.Strings = (
      '96'
      '128'
      '160'
      '192')
  end
  object btnOK: TButton
    Left = 364
    Top = 480
    Width = 105
    Height = 30
    Caption = 'OK'
    Default = True
    TabOrder = 9
    OnClick = SaveClick
  end
  object btnCancel: TButton
    Left = 479
    Top = 480
    Width = 105
    Height = 30
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 10
  end
  object tmrPoll: TTimer
    Interval = 100
    OnTimer = Poll
    Left = 528
    Top = 84
  end
end
