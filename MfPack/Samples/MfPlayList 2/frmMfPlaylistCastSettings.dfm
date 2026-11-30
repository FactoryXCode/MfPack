object PlaylistCastSettingsDialog: TPlaylistCastSettingsDialog
  Left = 0
  Top = 0
  BorderStyle = bsDialog
  Caption = 'Cast settings'
  ClientHeight = 430
  ClientWidth = 600
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  FormStyle = fsStayOnTop
  Position = poOwnerFormCenter
  PixelsPerInch = 96
  TextHeight = 17
  object lblReceiver: TLabel
    Left = 16
    Top = 12
    Width = 400
    Height = 18
    AutoSize = False
    Caption = 'Cast receiver'
    WordWrap = True
    FocusControl = lstReceivers
  end
  object lstReceivers: TListBox
    Left = 16
    Top = 38
    Width = 450
    Height = 150
    TabOrder = 0
    OnClick = DeviceClick
  end
  object btnDiscover: TButton
    Left = 476
    Top = 38
    Width = 108
    Height = 30
    Caption = 'Discover'
    TabOrder = 1
    OnClick = DiscoverClick
  end
  object btnRenameReceiver: TButton
    Left = 476
    Top = 80
    Width = 108
    Height = 30
    Caption = 'Rename...'
    TabOrder = 2
    Enabled = False
    OnClick = RenameClick
  end
  object lblHost: TLabel
    Left = 16
    Top = 200
    Width = 200
    Height = 18
    AutoSize = False
    Caption = 'Receiver address'
    WordWrap = True
    FocusControl = edtHost
  end
  object edtHost: TEdit
    Left = 16
    Top = 222
    Width = 370
    Height = 25
    TabOrder = 3
    OnChange = AddressChanged
  end
  object lblPort: TLabel
    Left = 402
    Top = 200
    Width = 150
    Height = 18
    AutoSize = False
    Caption = 'Cast port'
    WordWrap = True
    FocusControl = edtPort
  end
  object edtPort: TEdit
    Left = 402
    Top = 222
    Width = 182
    Height = 25
    TabOrder = 4
    OnChange = AddressChanged
  end
  object lblName: TLabel
    Left = 16
    Top = 256
    Width = 200
    Height = 18
    AutoSize = False
    Caption = 'Receiver name'
    WordWrap = True
    FocusControl = edtName
  end
  object edtName: TEdit
    Left = 16
    Top = 278
    Width = 568
    Height = 25
    TabOrder = 5
  end
  object lblStatus: TLabel
    Left = 16
    Top = 318
    Width = 568
    Height = 34
    AutoSize = False
    Caption = 'Discover a receiver or enter its address. Local playback remains active.'
    WordWrap = True
  end
  object btnOK: TButton
    Left = 364
    Top = 384
    Width = 105
    Height = 30
    Caption = 'OK'
    TabOrder = 6
    Default = True
    OnClick = SaveClick
  end
  object btnCancel: TButton
    Left = 479
    Top = 384
    Width = 105
    Height = 30
    Caption = 'Cancel'
    TabOrder = 7
    Cancel = True
    ModalResult = 2
  end
  object tmrPoll: TTimer
    Enabled = False
    Interval = 300
    OnTimer = Poll
    Left = 528
    Top = 136
  end
end
