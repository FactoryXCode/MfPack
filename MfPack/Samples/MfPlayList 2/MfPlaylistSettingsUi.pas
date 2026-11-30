// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: MfPack - MediaFoundation
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfPlaylistSettingsUi.pas
// Kind: Pascal Unit
// Release date: 27-11-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Common layout helpers for separate receiver settings dialogs.
//
// Organisation: FactoryX
// Initiator(s): Ciaran
// Contributor(s): Ciaran, Tony (maXcomX), Carmen (carmenh)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 27/11/2026 FactoryX            Added playlist receiver output and preferences.
//------------------------------------------------------------------------------
//
// Remarks: Requires Windows 10 (2H20) or later.
//
// Related objects: -
// Related projects: MfPack/Samples/MfPlayList 2
//
// Compiler version: 23 up to 35
// SDK version: 10.0.28000.2705
//
// Todo: -
//
//==============================================================================
// Source: MfPack Cast and FactoryX HEOS CLI.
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
unit MfPlaylistSettingsUi;
{$IFDEF FPC}
{$I MfPack.Fpc.inc}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  Classes,
  Controls,
  Forms,
  StdCtrls;
{$ELSE}
  System.Classes,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls;
{$ENDIF}
type
  TPlaylistSettingsForm = class(TForm)

  protected
    function AddLabel(const ACaption: string;
                      ALeft: Integer;
                      ATop: Integer;
                      AWidth: Integer): TLabel;
    function AddEdit(ALeft: Integer;
                     ATop: Integer;
                     AWidth: Integer): TEdit;
    function AddButton(const ACaption: string;
                       ALeft: Integer;
                       ATop: Integer;
                       AWidth: Integer;
                       AHandler: TNotifyEvent): TButton;

  public
    constructor Create(AOwner: TComponent); override;
  end;

implementation


constructor TPlaylistSettingsForm.Create(AOwner: TComponent);

begin

  inherited CreateNew(AOwner);
  BorderStyle := bsDialog;
  Position := poOwnerFormCenter;
  FormStyle := fsStayOnTop;
  Font.Name := 'Segoe UI';
  Font.Height := -13;
  ClientWidth := 600;
  ClientHeight := 430;
end;


function TPlaylistSettingsForm.AddLabel(const ACaption: string;
                                        ALeft: Integer;
                                        ATop: Integer;
                                        AWidth: Integer): TLabel;

begin

  Result := TLabel.Create(Self);
  Result.Parent := Self;
  Result.AutoSize := False;
  Result.Caption := ACaption;
  Result.SetBounds(ALeft,
                   ATop,
                   AWidth,
                   34);
  Result.WordWrap := True;
end;


function TPlaylistSettingsForm.AddEdit(ALeft: Integer;
                                       ATop: Integer;
                                       AWidth: Integer): TEdit;

begin

  Result := TEdit.Create(Self);
  Result.Parent := Self;
  Result.SetBounds(ALeft,
                   ATop,
                   AWidth,
                   25);
end;


function TPlaylistSettingsForm.AddButton(const ACaption: string;
                                         ALeft: Integer;
                                         ATop: Integer;
                                         AWidth: Integer;
                                         AHandler: TNotifyEvent): TButton;

begin

  Result := TButton.Create(Self);
  Result.Parent := Self;
  Result.Caption := ACaption;
  Result.SetBounds(ALeft,
                   ATop,
                   AWidth,
                   30);
  Result.OnClick := AHandler;
end;

end.
