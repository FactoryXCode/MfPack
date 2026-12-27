// FactoryX
//
// Copyright: (c) FactoryX. All rights reserved.
//
// Project: Media Foundation - MFPack - Samples
// Project location: https://sourceforge.net/projects/MFPack
//                   https://github.com/FactoryXCode/MfPack
// Module: MfMotionDetector.pas
// Kind: Pascal Unit
// Release date: 25-12-2026
// Language: ENU
//
// Revision Version: 4.1.0
//
// Description: Reusable background motion detection for decoded video frames.
//
// Organisation: FactoryX
// Initiator(s): Tony, Carmen
// Contributor(s): Carmen (carmenh), Tony (maXcomX)
//
//------------------------------------------------------------------------------
// CHANGE LOG
// Date       Person              Reason
// ---------- ------------------- ----------------------------------------------
// 15/11/2026 All                 Eels release  SDK 10.0.28000.2705 (Windows 11)
//------------------------------------------------------------------------------
//
// Remarks: Create, configure and destroy on the VCL thread. SubmitFrame may
//          run on a capture thread. Stop frame producers before destruction.
//          Events run on the VCL thread; no camera is opened by this component.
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
unit MfMotionDetector;

interface

uses

  {System}
  System.Classes,
  {Vcl}
  Vcl.ExtCtrls;

type

  TMfMotionPixelFormat = (mpfGray8,
                          mpfBGR24,
                          mpfBGR32,
                          mpfYUY2,
                          mpfNV12);

  TMfMotionErrorEvent = procedure(Sender: TObject;
                                  const AMessage: string) of object;

  TMfMotionDetector = class;

  TMfMotionArea = class(TCollectionItem)
  private

    FName: string;
    FEnabled: Boolean;
    FLeft: Integer;
    FTop: Integer;
    FRight: Integer;
    FBottom: Integer;

    procedure SetName(const Value: string);
    procedure SetEnabled(const Value: Boolean);
    procedure SetLeft(const Value: Integer);
    procedure SetTop(const Value: Integer);
    procedure SetRight(const Value: Integer);
    procedure SetBottom(const Value: Integer);

  protected

    function GetDisplayName(): string; override;

  public

    constructor Create(Collection: TCollection); override;
    procedure Assign(Source: TPersistent); override;

  published

    property Name: string read FName write SetName;
    property Enabled: Boolean read FEnabled write SetEnabled default True;
    property Left: Integer read FLeft write SetLeft default 0;
    property Top: Integer read FTop write SetTop default 0;
    property Right: Integer read FRight write SetRight default 100;
    property Bottom: Integer read FBottom write SetBottom default 100;
  end;

  TMfMotionAreas = class(TOwnedCollection)
  private

    function GetItem(const AIndex: Integer): TMfMotionArea;

  protected

    procedure Update(Item: TCollectionItem); override;

  public

    constructor Create(AOwner: TMfMotionDetector);
    function Add(): TMfMotionArea;

    property Items[const AIndex: Integer]: TMfMotionArea read GetItem; default;
  end;

  TMfMotionDetector = class(TComponent)
  private

    FEnabled: Boolean;
    FSensitivity: Integer;
    FMinimumChangedPercent: Integer;
    FMinimumMotionTime: Cardinal;
    FQuietTime: Cardinal;
    FMaximumFrameGap: Cardinal;
    FAnalysisWidth: Integer;
    FAnalysisHeight: Integer;
    FAreas: TMfMotionAreas;
    FShared: TObject;
    FWorker: TThread;
    FTimer: TTimer;
    FDispatching: Boolean;
    FOnMotionStarted: TNotifyEvent;
    FOnMotionStopped: TNotifyEvent;
    FOnError: TMfMotionErrorEvent;

    procedure CheckMainThread();
    procedure SetEnabled(const Value: Boolean);
    procedure SetSensitivity(const Value: Integer);
    procedure SetMinimumChangedPercent(const Value: Integer);
    procedure SetMinimumMotionTime(const Value: Cardinal);
    procedure SetQuietTime(const Value: Cardinal);
    procedure SetMaximumFrameGap(const Value: Cardinal);
    procedure SetAnalysisWidth(const Value: Integer);
    procedure SetAnalysisHeight(const Value: Integer);
    procedure SetAreas(const Value: TMfMotionAreas);
    procedure ConfigurationChanged();
    procedure UpdateEnabled();
    procedure TimerTick(Sender: TObject);

    function GetMotionDetected(): Boolean;
    function GetMotionPercent(): Double;
    function GetLastError(): string;
    function GetProcessedFrames(): UInt64;
    function GetDroppedFrames(): UInt64;

  protected

    procedure Loaded(); override;

  public

    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;

    function SubmitFrame(const AData: Pointer;
                         const ADataSize: NativeInt;
                         const AWidth: Integer;
                         const AHeight: Integer;
                         const AStride: Integer;
                         const AFormat: TMfMotionPixelFormat;
                         const ATimestampMS: Int64 = -1): Boolean;
    procedure Reset();

    property MotionDetected: Boolean read GetMotionDetected;
    property MotionPercent: Double read GetMotionPercent;
    property LastError: string read GetLastError;
    property ProcessedFrames: UInt64 read GetProcessedFrames;
    property DroppedFrames: UInt64 read GetDroppedFrames;

  published

    property Enabled: Boolean read FEnabled write SetEnabled default False;
    property Sensitivity: Integer read FSensitivity write SetSensitivity default 50;
    property MinimumChangedPercent: Integer read FMinimumChangedPercent write SetMinimumChangedPercent default 2;
    property MinimumMotionTime: Cardinal read FMinimumMotionTime write SetMinimumMotionTime default 200;
    property QuietTime: Cardinal read FQuietTime write SetQuietTime default 1000;
    property MaximumFrameGap: Cardinal read FMaximumFrameGap write SetMaximumFrameGap default 2000;
    property AnalysisWidth: Integer read FAnalysisWidth write SetAnalysisWidth default 160;
    property AnalysisHeight: Integer read FAnalysisHeight write SetAnalysisHeight default 90;
    property Areas: TMfMotionAreas read FAreas write SetAreas;
    property OnMotionStarted: TNotifyEvent read FOnMotionStarted write FOnMotionStarted;
    property OnMotionStopped: TNotifyEvent read FOnMotionStopped write FOnMotionStopped;
    property OnError: TMfMotionErrorEvent read FOnError write FOnError;
  end;


  procedure Register();


implementation

uses

  {WinApi}
  Winapi.Windows,
  {System}
  System.SysUtils,
  System.SyncObjs;

const

  CMotionEventLimit = 128;
  CMotionConfirmationGap = 250;

type

  TMfMotionBytes = array of Byte;

  TMfMotionRectangle = record
    Left: Integer;
    Top: Integer;
    Right: Integer;
    Bottom: Integer;
  end;

  TMfMotionRectangles = array of TMfMotionRectangle;

  TMfMotionConfiguration = record
    Sensitivity: Integer;
    MinimumChangedPercent: Integer;
    MinimumMotionTime: Cardinal;
    QuietTime: Cardinal;
    MaximumFrameGap: Cardinal;
    Width: Integer;
    Height: Integer;
    WholeFrame: Boolean;
    Areas: TMfMotionRectangles;
  end;

  TMfMotionFrame = record
    Pixels: TMfMotionBytes;
    TimestampMS: Int64;
    SourceWidth: Integer;
    SourceHeight: Integer;
    SourceFormat: TMfMotionPixelFormat;
  end;

  TMfMotionTransition = record
    Generation: UInt64;
    Active: Boolean;
  end;

  TMfMotionTransitions = array of TMfMotionTransition;

  TMfMotionShared = class
  public

    Lock: TCriticalSection;
    Wake: TEvent;
    Enabled: Boolean;
    Generation: UInt64;
    Configuration: TMfMotionConfiguration;
    Frame: TMfMotionFrame;
    Pending: Boolean;
    LastTimestamp: Int64;
    Active: Boolean;
    Percent: Double;
    Processed: UInt64;
    Dropped: UInt64;
    ErrorText: string;
    ErrorPending: Boolean;
    Transitions: TMfMotionTransitions;

    constructor Create();
    destructor Destroy(); override;

    procedure ReportError(const AMessage: string);
  end;

  TMfMotionWorker = class(TThread)
  private

    FShared: TMfMotionShared;
    FPrevious: TMfMotionFrame;
    FGeneration: UInt64;
    FMask: TMfMotionBytes;
    FSelectedPixels: Integer;
    FActive: Boolean;
    FHotSince: Int64;
    FLastHotTime: Int64;
    FQuietSince: Int64;

    procedure BuildMask(const AConfiguration: TMfMotionConfiguration);

    procedure Analyze(const AFrame: TMfMotionFrame;
                      const AConfiguration: TMfMotionConfiguration;
                      const AGeneration: UInt64);

  protected

    procedure Execute(); override;

  public

    constructor Create(AShared: TMfMotionShared);
  end;


function MotionClockMS(): Int64;
var
  Counter: Int64;
  Frequency: Int64;

begin

  if not QueryPerformanceFrequency(Frequency) or (Frequency <= 0) or not QueryPerformanceCounter(Counter) then
    raise Exception.Create('The monotonic video clock is not available.');

  Result := (Counter div Frequency) * 1000 +
            ((Counter mod Frequency) * 1000) div Frequency;
end;


procedure CheckRange(const AName: string;
                     const AValue: Int64;
                     const AMinimum: Int64;
                     const AMaximum: Int64);
begin

  if (AValue < AMinimum) or (AValue > AMaximum) then
    raise ERangeError.CreateFmt('%s must be between %d and %d.',
                                [AName, AMinimum, AMaximum]);
end;


constructor TMfMotionArea.Create(Collection: TCollection);
begin

  FEnabled := True;
  FRight := 100;
  FBottom := 100;

  inherited Create(Collection);
end;


procedure TMfMotionArea.Assign(Source: TPersistent);
var
  Area: TMfMotionArea;

begin

  if Source is TMfMotionArea then
    begin
      Area := TMfMotionArea(Source);
      FName := Area.Name;
      FEnabled := Area.Enabled;
      FLeft := Area.Left;
      FTop := Area.Top;
      FRight := Area.Right;
      FBottom := Area.Bottom;
      Changed(False);
    end
  else
    inherited Assign(Source);
end;


function TMfMotionArea.GetDisplayName(): string;
begin

  if (FName <> '') then
    Result := FName
  else
    Result := inherited GetDisplayName();
end;


procedure TMfMotionArea.SetName(const Value: string);
begin

  if (FName = Value) then
    Exit;

  FName := Value;
  Changed(False);
end;


procedure TMfMotionArea.SetEnabled(const Value: Boolean);
begin

  if (FEnabled = Value) then
    Exit;

  FEnabled := Value;
  Changed(False);
end;


procedure TMfMotionArea.SetLeft(const Value: Integer);
begin

  CheckRange('Area Left', Value, 0, 100);

  if (FLeft = Value) then
    Exit;

  FLeft := Value;
  Changed(False);
end;


procedure TMfMotionArea.SetTop(const Value: Integer);
begin

  CheckRange('Area Top', Value, 0, 100);

  if (FTop = Value) then
    Exit;

  FTop := Value;
  Changed(False);
end;


procedure TMfMotionArea.SetRight(const Value: Integer);
begin

  CheckRange('Area Right',
             Value,
             0,
             100);

  if (FRight = Value) then
    Exit;

  FRight := Value;
  Changed(False);
end;


procedure TMfMotionArea.SetBottom(const Value: Integer);
begin

  CheckRange('Area Bottom',
             Value,
             0,
             100);

  if (FBottom = Value) then
    Exit;

  FBottom := Value;
  Changed(False);
end;


constructor TMfMotionAreas.Create(AOwner: TMfMotionDetector);
begin

  inherited Create(AOwner,
                   TMfMotionArea);
end;


function TMfMotionAreas.Add(): TMfMotionArea;
begin

  Result := TMfMotionArea(inherited Add());
end;


function TMfMotionAreas.GetItem(const AIndex: Integer): TMfMotionArea;
begin

  Result := TMfMotionArea(inherited Items[AIndex]);
end;


procedure TMfMotionAreas.Update(Item: TCollectionItem);
begin

  inherited Update(Item);

  if GetOwner() is TMfMotionDetector then
    TMfMotionDetector(GetOwner()).ConfigurationChanged();
end;


constructor TMfMotionShared.Create();
begin

  inherited Create();

  Lock := TCriticalSection.Create();

  Wake := TEvent.Create(nil,
                        False,
                        False,
                        '');
  LastTimestamp := -1;
end;


destructor TMfMotionShared.Destroy();
begin

  Wake.Free();
  Lock.Free();

  inherited Destroy();
end;


procedure TMfMotionShared.ReportError(const AMessage: string);
begin

  Lock.Acquire();

  try
    ErrorText := AMessage;
    ErrorPending := True;

  finally
    Lock.Release();
  end;
end;


constructor TMfMotionWorker.Create(AShared: TMfMotionShared);
begin

  inherited Create(True);

  FreeOnTerminate := False;
  FShared := AShared;
  FHotSince := -1;
  FLastHotTime := -1;
  FQuietSince := -1;
end;


procedure TMfMotionWorker.BuildMask(const AConfiguration: TMfMotionConfiguration);
var
  X: Integer;
  Y: Integer;
  I: Integer;
  Index: Integer;
  Area: TMfMotionRectangle;
  Selected: Boolean;

begin

  SetLength(FMask,
            AConfiguration.Width * AConfiguration.Height);

  FSelectedPixels := 0;
  for Y := 0 to AConfiguration.Height - 1 do
    for X := 0 to AConfiguration.Width - 1 do
      begin
        Selected := AConfiguration.WholeFrame;
        for I := 0 to Length(AConfiguration.Areas) - 1 do
          begin
            Area := AConfiguration.Areas[I];
            if ((2 * X + 1) * 100 >= 2 * Area.Left * AConfiguration.Width) and
               ((2 * X + 1) * 100 < 2 * Area.Right * AConfiguration.Width) and
               ((2 * Y + 1) * 100 >= 2 * Area.Top * AConfiguration.Height) and
               ((2 * Y + 1) * 100 < 2 * Area.Bottom * AConfiguration.Height) then
              begin
                Selected := True;
                Break;
              end;
          end;

        Index := Y * AConfiguration.Width + X;
        FMask[Index] := Ord(Selected);

        if Selected then
          Inc(FSelectedPixels);
      end;
end;


procedure TMfMotionWorker.Analyze(const AFrame: TMfMotionFrame;
                                  const AConfiguration: TMfMotionConfiguration;
                                  const AGeneration: UInt64);
var
  I: Integer;
  ChangedPixels: Integer;
  Threshold: Integer;
  Score: Double;
  Hot: Boolean;
  Transition: Boolean;
  Baseline: Boolean;
  Count: Integer;

begin

  Baseline := (FGeneration <> AGeneration) or
              (Length(FPrevious.Pixels) <> Length(AFrame.Pixels)) or
              (FPrevious.SourceWidth <> AFrame.SourceWidth) or
              (FPrevious.SourceHeight <> AFrame.SourceHeight) or
              (FPrevious.SourceFormat <> AFrame.SourceFormat) or
              (AFrame.TimestampMS - FPrevious.TimestampMS > AConfiguration.MaximumFrameGap);

  Transition := False;
  Score := 0;

  if Baseline then
    begin
      FGeneration := AGeneration;
      BuildMask(AConfiguration);
      FActive := False;
      FHotSince := -1;
      FLastHotTime := -1;
      FQuietSince := -1;
    end
  else
    begin
      Threshold := 2 + ((100 - AConfiguration.Sensitivity) * 62) div 100;
      ChangedPixels := 0;

      for I := 0 to Length(AFrame.Pixels) - 1 do
        if (FMask[I] <> 0) and
           (Abs(Integer(AFrame.Pixels[I]) - Integer(FPrevious.Pixels[I])) >= Threshold) then
          Inc(ChangedPixels);

      if (FSelectedPixels > 0) then
        Score := (100.0 * ChangedPixels) / FSelectedPixels;
      Hot := (FSelectedPixels > 0) and (Score >= AConfiguration.MinimumChangedPercent);

      // Camera drivers can repeat images between meaningful updates.
      // Bridge short gaps, but require another hot observation to confirm.
      if (FHotSince >= 0) and
         ((AFrame.TimestampMS - FLastHotTime > CMotionConfirmationGap) or
          (AFrame.TimestampMS - FLastHotTime > AConfiguration.MaximumFrameGap)) then
        FHotSince := -1;

      if Hot then
        begin
          FLastHotTime := AFrame.TimestampMS;
          FQuietSince := -1;

          if (FHotSince < 0) then
            FHotSince := AFrame.TimestampMS;

          if not FActive and (AFrame.TimestampMS - FHotSince >= AConfiguration.MinimumMotionTime) then
            begin
              FActive := True;
              Transition := True;
            end;
        end
      else
        begin
          if (FQuietSince < 0) then
            FQuietSince := AFrame.TimestampMS;

          if FActive and (AFrame.TimestampMS - FQuietSince >= AConfiguration.QuietTime) then
            begin
              FActive := False;
              FHotSince := -1;
              FLastHotTime := -1;
              Transition := True;
            end;
        end;
    end;

  FPrevious := AFrame;

  FShared.Lock.Acquire();

  try
    if not FShared.Enabled or (FShared.Generation <> AGeneration) or Terminated then
      Exit;

    Inc(FShared.Processed);
    FShared.Active := FActive;
    FShared.Percent := Score;

    if Transition then
      begin
        Count := Length(FShared.Transitions);

        if (Count >= CMotionEventLimit) then
          begin

            // A blocked GUI must not create an unbounded event queue.
            Inc(FShared.Generation);
            FShared.Active := False;
            FShared.Percent := 0;
            FShared.Transitions := nil;
            FShared.Frame.Pixels := nil;
            FShared.Pending := False;
            FShared.LastTimestamp := -1;
            FShared.ErrorText := 'Motion event queue overflow. Detection has been reset.';
            FShared.ErrorPending := True;
          end
        else
          begin
            SetLength(FShared.Transitions,
                      Count + 1);

            FShared.Transitions[Count].Generation := AGeneration;
            FShared.Transitions[Count].Active := FActive;
          end;
      end;
  finally
    FShared.Lock.Release();
  end;
end;


procedure TMfMotionWorker.Execute();
var
  Frame: TMfMotionFrame;
  Configuration: TMfMotionConfiguration;
  Generation: UInt64;
  HaveFrame: Boolean;

begin

  Generation := 0;

  while not Terminated do
    begin
      FShared.Wake.WaitFor(INFINITE);

      if Terminated then
        Exit;

      FShared.Lock.Acquire();

      try
        HaveFrame := FShared.Enabled and FShared.Pending;

        if HaveFrame then
          begin
            Frame := FShared.Frame;
            FShared.Frame.Pixels := nil;
            FShared.Pending := False;
            Configuration := FShared.Configuration;
            Generation := FShared.Generation;
          end;

      finally
        FShared.Lock.Release();
      end;

      if not HaveFrame then
        Continue;

      try
        Analyze(Frame,
                 Configuration,
                 Generation);

      except
        on E: Exception do
          begin
            FPrevious.Pixels := nil;
            FShared.ReportError('Motion analysis: ' + E.Message);
          end;
      end;
      Frame.Pixels := nil;
    end;
end;


constructor TMfMotionDetector.Create(AOwner: TComponent);
begin

  inherited Create(AOwner);

  FSensitivity := 50;
  FMinimumChangedPercent := 2;
  FMinimumMotionTime := 200;
  FQuietTime := 1000;
  FMaximumFrameGap := 2000;
  FAnalysisWidth := 160;
  FAnalysisHeight := 90;
  FShared := TMfMotionShared.Create();
  FAreas := TMfMotionAreas.Create(Self);
  FTimer := TTimer.Create(nil);
  FTimer.Enabled := False;
  FTimer.Interval := 25;
  FTimer.OnTimer := TimerTick;
  ConfigurationChanged();
end;


destructor TMfMotionDetector.Destroy();
var
  Shared: TMfMotionShared;

begin

  FEnabled := False;
  FreeAndNil(FTimer);
  Shared := TMfMotionShared(FShared);

  if Assigned(FWorker) then
    begin
      FWorker.Terminate();
      Shared.Wake.SetEvent();
      FWorker.WaitFor();
      FreeAndNil(FWorker);
    end;

  FreeAndNil(FAreas);
  FreeAndNil(FShared);

  inherited Destroy();
end;


procedure TMfMotionDetector.CheckMainThread();
begin

  if (GetCurrentThreadId() <> MainThreadID) then
    raise EInvalidOperation.Create('Configure the motion detector on the main thread.');
end;


procedure TMfMotionDetector.ConfigurationChanged();
var
  Shared: TMfMotionShared;
  Configuration: TMfMotionConfiguration;
  Area: TMfMotionArea;
  I: Integer;
  Count: Integer;

begin

  if not Assigned(FShared) or not Assigned(FAreas) or (csDestroying in ComponentState) then
    Exit;

  CheckMainThread();
  Configuration.Sensitivity := FSensitivity;
  Configuration.MinimumChangedPercent := FMinimumChangedPercent;
  Configuration.MinimumMotionTime := FMinimumMotionTime;
  Configuration.QuietTime := FQuietTime;
  Configuration.MaximumFrameGap := FMaximumFrameGap;
  Configuration.Width := FAnalysisWidth;
  Configuration.Height := FAnalysisHeight;
  Configuration.WholeFrame := FAreas.Count = 0;

  SetLength(Configuration.Areas,
             FAreas.Count);

  Count := 0;

  for I := 0 to FAreas.Count - 1 do
    begin

      Area := FAreas[I];

      if not Area.Enabled or (Area.Right <= Area.Left) or (Area.Bottom <= Area.Top) then
        Continue;

      Configuration.Areas[Count].Left := Area.Left;
      Configuration.Areas[Count].Top := Area.Top;
      Configuration.Areas[Count].Right := Area.Right;
      Configuration.Areas[Count].Bottom := Area.Bottom;
      Inc(Count);
    end;

  SetLength(Configuration.Areas,
            Count);

  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    Shared.Configuration := Configuration;
    Inc(Shared.Generation);

    Shared.Enabled := FEnabled and not (csDesigning in ComponentState) and not (csLoading in ComponentState);

    Shared.Pending := False;
    Shared.Frame.Pixels := nil;
    Shared.Transitions := nil;
    Shared.Active := False;
    Shared.Percent := 0;
    Shared.LastTimestamp := -1;
    Shared.ErrorText := '';
    Shared.ErrorPending := False;

  finally
    Shared.Lock.Release();
  end;
end;


procedure TMfMotionDetector.UpdateEnabled();
begin

  ConfigurationChanged();

  if FEnabled and not (csDesigning in ComponentState) and not (csLoading in ComponentState) then
    begin
      if not Assigned(FWorker) then
        begin
          FWorker := TMfMotionWorker.Create(TMfMotionShared(FShared));
          FWorker.Start();
        end;

      FTimer.Enabled := True;
    end
  else
    FTimer.Enabled := False;
end;


procedure TMfMotionDetector.Loaded();
begin

  inherited Loaded();

  UpdateEnabled();
end;


procedure TMfMotionDetector.SetEnabled(const Value: Boolean);
begin

  CheckMainThread();
  if (FEnabled = Value) then
    Exit;

  FEnabled := Value;
  UpdateEnabled();
end;


procedure TMfMotionDetector.SetSensitivity(const Value: Integer);
begin

  CheckMainThread();

  CheckRange('Sensitivity',
             Value,
             0,
             100);

  if (FSensitivity = Value) then
    Exit;

  FSensitivity := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetMinimumChangedPercent(const Value: Integer);
begin

  CheckMainThread();

  CheckRange('MinimumChangedPercent',
             Value,
             1,
             100);

  if (FMinimumChangedPercent = Value) then
    Exit;

  FMinimumChangedPercent := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetMinimumMotionTime(const Value: Cardinal);
begin

  CheckMainThread();
  CheckRange('MinimumMotionTime',
             Value,
             0,
             60000);

  if (FMinimumMotionTime = Value) then
    Exit;

  FMinimumMotionTime := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetQuietTime(const Value: Cardinal);
begin

  CheckMainThread();

  CheckRange('QuietTime',
             Value,
             0,
             60000);

  if (FQuietTime = Value) then
    Exit;

  FQuietTime := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetMaximumFrameGap(const Value: Cardinal);
begin

  CheckMainThread();
  CheckRange('MaximumFrameGap',
             Value,
             1,
             600000);

  if (FMaximumFrameGap = Value) then
    Exit;

  FMaximumFrameGap := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetAnalysisWidth(const Value: Integer);
begin

  CheckMainThread();
  CheckRange('AnalysisWidth',
             Value,
             16,
             640);

  if (FAnalysisWidth = Value) then
    Exit;

  FAnalysisWidth := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetAnalysisHeight(const Value: Integer);
begin

  CheckMainThread();
  CheckRange('AnalysisHeight',
             Value,
             16,
             480);

  if (FAnalysisHeight = Value) then
    Exit;

  FAnalysisHeight := Value;
  ConfigurationChanged();
end;


procedure TMfMotionDetector.SetAreas(const Value: TMfMotionAreas);
begin

  CheckMainThread();
  FAreas.Assign(Value);
end;


procedure TMfMotionDetector.Reset();
begin

  CheckMainThread();
  ConfigurationChanged();
end;


function TMfMotionDetector.SubmitFrame(const AData: Pointer;
                                       const ADataSize: NativeInt;
                                       const AWidth: Integer;
                                       const AHeight: Integer;
                                       const AStride: Integer;
                                       const AFormat: TMfMotionPixelFormat;
                                       const ATimestampMS: Int64): Boolean;
var
  Shared: TMfMotionShared;
  Configuration: TMfMotionConfiguration;
  Generation: UInt64;
  Frame: TMfMotionFrame;
  BytesPerPixel: Integer;
  RowBytes: Int64;
  Pitch: Int64;
  Required: Int64;
  RowOffset: Int64;
  X: Integer;
  Y: Integer;
  SourceX: Integer;
  SourceY: Integer;
  Offset: Integer;
  Row: PByte;
  B: Integer;
  G: Integer;
  R: Integer;

begin

  Result := False;
  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    if not Shared.Enabled then
      Exit;

      Configuration := Shared.Configuration;
      Generation := Shared.Generation;

  finally
    Shared.Lock.Release();
  end;

  try
    if not Assigned(AData) or (ADataSize <= 0) then
      raise EArgumentException.Create('The video buffer is empty.');

    CheckRange('Frame width',
               AWidth,
               1,
               32768);

    CheckRange('Frame height',
               AHeight,
               1,
               32768);

    BytesPerPixel := 1;

    case AFormat of
      mpfBGR24: BytesPerPixel := 3;
      mpfBGR32: BytesPerPixel := 4;
      mpfYUY2:
        begin
          if Odd(AWidth) then
            raise EArgumentException.Create('YUY2 frame width must be even.');
          BytesPerPixel := 2;
        end;
      mpfGray8,
      mpfNV12: ;
    else
      raise EArgumentException.Create('Unsupported video pixel format.');
    end;

    RowBytes := Int64(AWidth) * BytesPerPixel;
    Pitch := Abs(Int64(AStride));

    if (Pitch < RowBytes) then
      raise EArgumentException.Create('Video stride is smaller than one pixel row.');

    Required := (Int64(AHeight) - 1) * Pitch + RowBytes;

    if (Required > ADataSize) then
      raise EArgumentException.Create('The video buffer is smaller than its dimensions and stride.');

    if NativeUInt(AData) > High(NativeUInt) - NativeUInt(Required - 1) then
      raise EArgumentException.Create('The video buffer address range overflows.');

    Frame.TimestampMS := ATimestampMS;

    if (Frame.TimestampMS = -1) then
      Frame.TimestampMS := MotionClockMS();

    if (Frame.TimestampMS < 0) then
      raise EArgumentException.Create('Frame timestamps must be non-negative milliseconds.');

    Frame.SourceWidth := AWidth;
    Frame.SourceHeight := AHeight;
    Frame.SourceFormat := AFormat;

    SetLength(Frame.Pixels,
              Configuration.Width * Configuration.Height);

    // Sample a bounded luminance grid. The caller's buffer is never retained.
    for Y := 0 to Configuration.Height - 1 do
      begin
        SourceY := ((2 * Y + 1) * Int64(AHeight)) div (2 * Configuration.Height);

        if (AStride < 0) then
          RowOffset := (AHeight - 1 - SourceY) * Pitch
        else
          RowOffset := SourceY * Pitch;

        Row := PByte(NativeUInt(AData) + NativeUInt(RowOffset));

        for X := 0 to Configuration.Width - 1 do
          begin
            SourceX := ((2 * X + 1) * Int64(AWidth)) div (2 * Configuration.Width);
            Offset := SourceX * BytesPerPixel;
            B := PByte(NativeUInt(Row) + NativeUInt(Offset))^;

            if AFormat in [mpfBGR24, mpfBGR32] then
              begin
                G := PByte(NativeUInt(Row) + NativeUInt(Offset + 1))^;
                R := PByte(NativeUInt(Row) + NativeUInt(Offset + 2))^;
                B := (29 * B + 150 * G + 77 * R + 128) shr 8;
              end;

            Frame.Pixels[Y * Configuration.Width + X] := Byte(B);
          end;
      end;

    Shared.Lock.Acquire();

    try
      if not Shared.Enabled or (Generation <> Shared.Generation) then
        Exit;

      if (Frame.TimestampMS <= Shared.LastTimestamp) then
        Exit;

      Shared.LastTimestamp := Frame.TimestampMS;

      if Shared.Pending then
        Inc(Shared.Dropped);

      Shared.Frame := Frame;
      Shared.Pending := True;
      Result := True;
      Shared.Wake.SetEvent();

    finally
      Shared.Lock.Release();
    end;

  except
    on E: Exception do
      Shared.ReportError('Submit video frame: ' + E.Message);
  end;
end;


procedure TMfMotionDetector.TimerTick(Sender: TObject);
var
  Shared: TMfMotionShared;
  Events: TMfMotionTransitions;
  ErrorText: string;
  Generation: UInt64;
  I: Integer;
  Handler: TNotifyEvent;
  ErrorHandler: TMfMotionErrorEvent;

begin

  if FDispatching or not FEnabled then
    Exit;

  FDispatching := True;

  try
    Shared := TMfMotionShared(FShared);
    Shared.Lock.Acquire();

    try
      Events := Shared.Transitions;
      Shared.Transitions := nil;

      if Shared.ErrorPending then
        ErrorText := Shared.ErrorText;

      Shared.ErrorPending := False;
      Generation := Shared.Generation;

    finally
      Shared.Lock.Release();
    end;

    if (ErrorText <> '') then
      begin
        ErrorHandler := FOnError;
        if Assigned(ErrorHandler) then
          try
            ErrorHandler(Self,
                          ErrorText);
          except
            on E: Exception do
              begin
                Shared.Lock.Acquire();
                try
                  Shared.ErrorText := 'Motion error handler: ' + E.Message;
                finally
                  Shared.Lock.Release();
                end;
              end;
          end;
      end;

    for I := 0 to Length(Events) - 1 do
      begin
        Shared.Lock.Acquire();

        try
          if not Shared.Enabled or (Shared.Generation <> Generation) or
             (Events[I].Generation <> Generation) then
            Break;

        finally
          Shared.Lock.Release();
        end;

        if Events[I].Active then
          Handler := FOnMotionStarted
        else
          Handler := FOnMotionStopped;

        if Assigned(Handler) then
          try
            Handler(Self);

          except
            on E: Exception do
              Shared.ReportError('Motion event handler: ' + E.Message);
          end;
      end;

  finally
    FDispatching := False;
  end;
end;


function TMfMotionDetector.GetMotionDetected(): Boolean;
var
  Shared: TMfMotionShared;

begin

  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    Result := Shared.Active;

  finally
    Shared.Lock.Release();
  end;
end;


function TMfMotionDetector.GetMotionPercent(): Double;
var
  Shared: TMfMotionShared;

begin

  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    Result := Shared.Percent;

  finally
    Shared.Lock.Release();
  end;
end;


function TMfMotionDetector.GetLastError(): string;
var
  Shared: TMfMotionShared;

begin

  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    Result := Shared.ErrorText;

  finally
    Shared.Lock.Release();
  end;
end;


function TMfMotionDetector.GetProcessedFrames(): UInt64;
var
  Shared: TMfMotionShared;

begin

  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    Result := Shared.Processed;
  finally
    Shared.Lock.Release();
  end;
end;


function TMfMotionDetector.GetDroppedFrames(): UInt64;
var
  Shared: TMfMotionShared;

begin

  Shared := TMfMotionShared(FShared);
  Shared.Lock.Acquire();

  try
    Result := Shared.Dropped;
  finally
    Shared.Lock.Release();
  end;
end;


procedure Register();
begin

  RegisterComponents('MfPack Video Samples',
                     [TMfMotionDetector]);
end;


initialization
  System.Classes.RegisterClass(TMfMotionDetector);

finalization
  System.Classes.UnRegisterClass(TMfMotionDetector);

end.
