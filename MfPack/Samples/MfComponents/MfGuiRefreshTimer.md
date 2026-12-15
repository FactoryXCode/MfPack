# TMfGuiRefreshTimer (MfGuiRefreshTimer.pas)
  
`TMfGuiRefreshTimer` is a nonvisual Delphi/VCL component for refreshing a user interface periodically.  
It provides the familiar `Enabled`, `Interval` and `OnTimer` properties, but schedules refreshes through a shared worker thread
and a custom Windows message instead of a separate `WM_TIMER` for each instance.  
  
The worker decides **when a refresh is due**.  
The VCL main thread executes **your `OnTimer` handler**.  
You can update VCL controls in that handler without calling `Synchronize` or `Queue`.
  
  
## What it does
  
The component calls an event at an approximate display refresh interval.  
Your event handler supplies the work: reading a playback-position snapshot, updating a clock label, changing a progress indicator, or invalidating a display.  
  
The component itself does not read audio levels, retrieve playback positions, paint controls, or perform audio processing.  
It arranges calls to your handler.  
  
For example, with `Interval := 40`, the timer requests a refresh approximately 40 milliseconds after the preceding handler finishes.  
If that handler takes 5 milliseconds, successive handler starts are approximately 45 milliseconds apart, plus any delay in processing the Windows message queue.  
  
If the main thread is blocked for one second, the worker does not call your handler in the background.  
It remembers that the timer is due and leaves a refresh notification pending.  
When the main thread processes that notification, the handler runs once. It does not replay all the missed 40 ms intervals.
  
Use the handler to display the latest available state.  
For elapsed playback time, read the engine's position; do not calculate it by counting timer calls.  
  
## Why use it instead of TTimer?  
  
A standard VCL `TTimer` delivers events through `WM_TIMER`, which Windows generates when higher-priority messages are not waiting.  
A continuous stream of posted messages can therefore delay ordinary timer delivery.  
  
`TMfGuiRefreshTimer` uses its worker to post a custom message (`WM_APP + $379`) when refreshes become due.  
Its GUI notification participates in posted-message processing rather than waiting for `WM_TIMER` generation.  
It also combines notifications for multiple instances into one shared message.  
  
This helps GUI refresh scheduling under a busy message queue.  
It does not make the main thread faster: a blocking event handler, long paint operation or slow synchronous request still delays refreshes and user input.  
For a simple form whose existing `TTimer` works well, changing timers is not automatically needed.
  
## Properties and activation  
  
| Property | Type | Default | Behavior |
|---|---|---|---|
| `Enabled` | `Boolean` | `True` | Allows scheduling when the interval is nonzero and an event handler is assigned. |
| `Interval` | `Cardinal` | `1000` | Milliseconds from completion of a callback to its next due time. `0` suspends scheduling without changing `Enabled`. |
| `OnTimer` | `TNotifyEvent` | Unassigned | Called on the VCL main thread, with the timer component as `Sender`. |
  
Setting `Enabled := True` does not invoke the handler immediately.  
A newly registered timer first becomes due after one interval.  
  
Changing `Enabled` or `Interval` to a different value removes the old registration and, if the activation conditions are met, starts a new interval.  
Assigning `OnTimer` also rebuilds the registration; assigning `nil` stops it.  
Already-due work belonging to the old registration is discarded.  
  
Timers do not register while being loaded, designed or destroyed.  
`Loaded` applies the streamed properties after loading finishes.  
The constructor alone does not start the scheduler because no event handler has been assigned yet.  
  
## Using it in the form designer  
  
Rebuild/install `MfComponents.dpk`.  
The component appears on the **MfPack Timer Samples** palette.  
  
1. Place a `TMfGuiRefreshTimer` on the form.  
2. Set `Interval` to the required display refresh period.  
3. Assign `OnTimer` and update the required controls in that handler.  
4. Leave `Enabled` false until any services used by the handler are ready.  
  
It does not fire events or create a scheduler because of a design-time instance.  
  
Typical starting intervals are 33-50 ms for moving indicators and 1000 ms for a clock.  
Choose according to the display's needs and the cost of the handler.  
A 40 ms interval is a refresh request, not a guarantee of 25 updates per second.  
  
## Creating it in code  
  
Add `MfGuiRefreshTimer` to the form unit's `uses` clause.  
This example assumes the form also uses `System.SysUtils` and declares a private field `FRefreshTimer: TMfGuiRefreshTimer` and a method
`procedure RefreshDisplay(Sender: TObject)`.
  
```pascal
procedure TMyForm.FormCreate(Sender: TObject);
begin
  FRefreshTimer := TMfGuiRefreshTimer.Create(Self);
  FRefreshTimer.Enabled := False;
  FRefreshTimer.Interval := 1000;
  FRefreshTimer.OnTimer := RefreshDisplay;

  // Enable after initializing everything used by RefreshDisplay.
  FRefreshTimer.Enabled := True;
end;
  
procedure TMyForm.RefreshDisplay(Sender: TObject);
begin
  lblClock.Caption := FormatDateTime('hh:nn:ss', Now);
end;
  
procedure TMyForm.FormDestroy(Sender: TObject);
begin
  FreeAndNil(FRefreshTimer);
end;
```
  
Connect `FormCreate` and `FormDestroy` to the form's corresponding events.  
`Self` owns the timer, so it would also be freed automatically with the form.  
Explicitly freeing it first is useful when subsequent cleanup destroys services that the refresh handler uses.  
Stop it when closing begins if those services can be shut down before the form is destroyed.  
  
For a playback display, replace the clock example with a quick read of the engine's latest position or meter snapshot.  
If another thread produces those values, use that engine's synchronization or snapshot API; this timer does not make shared data thread-safe.  
  
## How the shared scheduler works  
  
All instances using this unit share one scheduler, created lazily when the first timer becomes active.  
It owns one worker thread, one hidden window, a wake event and a list of timer registrations protected by a critical section.  
  
1. Registering a timer assigns it a unique ID and a due time based on
   `GetTickCount64` plus its interval.
2. The worker marks expired registrations as due and posts a notification to
   the hidden window. At most one scheduler notification is pending for all
   timers together.
3. The worker waits for the next relevant deadline or a configuration-change
   notification. A due registration stays due rather than accumulating ticks.
4. On the main thread, the hidden window handles the notification and takes a
   snapshot of the due registration IDs.
5. Before each callback, the scheduler checks that its registration still
   exists. It invokes the event without holding the scheduler lock.
6. After the handler returns, the scheduler checks the ID again and, if still
   registered, sets its next due time to the current tick count plus its interval.
  
The tick count measures elapsed time rather than calendar time.  
Setting the Windows clock does not redefine the timer's deadlines.  
  
Once created, the scheduler remains until unit finalization.  
Disabling or freeing the last timer does not destroy its worker; with no active registrations, the worker sleeps until notified.  
No multimedia timer-resolution changes or audio-thread priority boosts are requested.  
  
## Callback and lifetime rules
  
- Create, configure and destroy timers on the VCL main thread. The component
  checks this and raises `EInvalidOperation` for calls from another thread.
- All refresh callbacks execute serially on that thread. A slow handler delays
  the other timers too.
- While dispatching callbacks, the scheduler prevents nested dispatch of all
  its timers. Calling `Application.ProcessMessages` or opening a modal dialog
  inside a handler does not reenter it or run another shared refresh callback.
  Other shared refresh callbacks wait until the current dispatch can continue.
- A handler may disable or free its own timer or another registered timer.
  Registration IDs are checked again before invoking callbacks and after they
  return. The posted Windows message contains no timer-object pointer.
- Disabling/freeing a timer prevents its pending callback from being invoked.
  It does not interrupt a handler that has already started.
- Exceptions from `OnTimer` are routed through `Application.HandleException`.
  The scheduler updates the registration afterward if it still exists.
- At unit finalization, the worker is signaled to stop and joined before the
  hidden window and synchronization objects are released. The worker never
  calls `Synchronize` or waits for the main thread to execute a callback.
  
## Suitable work and limitations  
  
Use it for short GUI refreshes that can skip intermediate states: time labels,
position displays, status indicators and lightweight updates from snapshots.  
Combining related display updates in one handler can avoid unnecessary work.  
  
Keep decoding, rendering, capture, encoding and blocking network operations on their existing workers.  
A timer callback can request asynchronous work, but should not wait for it to finish.  
  
This component is not an audio clock, precise frame scheduler or real-time timer.  
Its intervals have normal Windows scheduling and message-processing delays.  
It neither increases audio-processing capacity nor fixes a stalled audio engine, and it does not automatically replace other timers in an app.  
  
## RDJPro use  
  
The main form contains `tmrUiRefresh: TMfGuiRefreshTimer` as a normal designer component.  
Its DFM stores `Enabled = False`, `Interval = 1000` and `OnTimer = RefreshUi`.  
The code enables it after UI initialization and disables it before shutdown cleanup; Delphi manages its lifetime with the form.  
The shared timer supplies the main clock refresh and the existing handler's recovery/listener scheduling;
audio processing stays on its existing threads.  
  
See [RDJPro GUI refresh scheduler notes](../MFRDJ%20Samples/MfRdjPro/Docs/GUI-REFRESH-SCHEDULER.md).
  
```
   
Project: Media Foundation - MFPack - Samples - MfComponents  
Project location: https://github.com/FactoryXCode/MfPack  
https://sourceforge.net/projects/MFPack  
  
```
  
First release date: 05-02-2016  
Final release date: 12-12-2026  
  
Copyright © FactoryX. All rights reserved.  
  
  