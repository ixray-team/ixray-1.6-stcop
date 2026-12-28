# xrInsights: CPU and memory profiler

The engine records traces (`.ixtrace` files) of CPU work and heap memory. **xrInsights** (`xrInsights.exe`, next to the game binaries) opens them. It is laid out like Unreal Insights: a **Session** tab, **Timing Insights** for CPU and **Memory Insights** for RAM. Optick and Tracy are no longer used.

Recording is available in Debug and RelWithDebInfo builds with `IXRAY_PROFILER` (on by default). Release builds record nothing.

## Recording a trace

| Way | What to do |
| --- | --- |
| Console | `trace_start` records CPU and memory. `trace_start cpu` or `trace_start memory` records one channel. `trace_start cpu,memory,stacks` also records the call stack of every allocation. `trace_stop` finishes and saves. |
| Menu | **Debug → Trace Capture → CPU + Memory / CPU / Memory / CPU + Memory + Call stacks**, then **Debug → Stop Trace Capture**. |
| Level Editor | **Profiler → Start / Stop Trace Capture**. |
| Command line | `-trace`, `-trace=cpu,memory` or `-trace=cpu,memory,stacks` records from engine startup, once the file system is up. The capture ends with `trace_stop` or when the game exits. |

Captures are written to `$logs$/traces/ixray-<date>-<time>.ixtrace` while the game runs. The log prints the path at start and the size at the end. If the game crashes, every block already written is kept, so the viewer can still open the file.

What gets recorded:

- **CPU**: every `PROF_EVENT` scope with its thread, frame boundaries, `PROF_MESSAGE` log lines and annotations (object sections in the scheduler, editor tags). Lua markers (`PROF_EVENT_BEGIN/END/CLOSURE`) go to a separate **(Lua)** track under the thread they ran on.
- **Memory**: every engine heap allocation and free, with its thread, its memory tag and the CPU scope it happened in. You get full call paths when CPU and memory are recorded together.

Modules can group everything they allocate under one tag: `xrSound` puts its heap allocations (sources, caches, effects, decoding buffers) under `Sound`. Memory that third-party libraries take with `malloc` (Ogg/Vorbis, OpenAL) is not on the engine heap and is not recorded.

Memory tags currently in the engine: `Level` (level start), `Render: level` (renderer level load), `Render: textures` (texture loading). Allocations without an explicit tag are labelled by the allocator that made them: `Containers` for engine containers and strings (`xr_vector`, `xr_map`, `xr_hash_map`, `xr_list`, `xr_deque`, `xr_set`, `xr_string`, fixed maps) and `Lua: luabind` for luabind objects. An explicit tag wins: a vector filled during level start counts as `Level`. Everything else (`new`, `xr_malloc`) is `Untagged`. You can still break untagged memory down by thread or by scope.

## Comparing car workloads

Use one CPU recording on a warmed-up level. Keep the player position, weather, view distance and vehicle lineup fixed. During a CPU capture, `trace_mark <label>` adds a message and a `Trace.Mark` timing scope with the label. Exclude console interaction and camera movement from steady-state measurements.

1. Look at the parked cars. Run `trace_start cpu`, then `trace_mark idle`. Hold for 10 seconds.
2. Turn away without moving. Run `trace_mark away` and hold for 10 seconds.
3. Turn back, mark `trace_mark back` and wait another 10 seconds to check the baseline.
4. Mark `trace_mark shooting` and fire at several cars for 5 to 10 seconds. Avoid explosions.
5. Immediately mark `trace_mark settle`. Keep looking at the cars for 40 to 60 seconds or longer if needed. Run `trace_stop`. Use the recorded awake count to locate the return to idle.

Each level publishes a `Car.Counters` scope after its object update. Its text contains the following fields.

| Fields | Meaning |
| --- | --- |
| `frame`, `viewer`, `cars` | Device frame, parallel viewer flag and online cars excluding pending removals |
| `activeShells`, `awake`, `sleeping` | Active physics shells split into enabled and disabled shells. Cars without an active shell only contribute to the total car count. |
| `activeWheels` | Enabled, active wheel bodies on active joints of active shells |
| `wakes`, `sleeps` | Changes between consecutive snapshots. A wake and sleep within one interval can be missed. Spawns and removals are excluded. |
| `physicsUpdates` | Car physics data updates since the previous snapshot, summed over cars and steps |
| `sleepingWheelUpdates` | Subset of `physicsUpdates` using the reduced wheel update on sleeping ODE cars. Count full wheel updates with `Car.Wheels` and reduced updates with `Car.SleepingWheels`. |
| `contacts`, `bodyContacts`, `wheelContacts` | Body and wheel contact callbacks, including contacts later rejected. Both cars can report a collision. Ram handling adds no extra count. |
| `staticQueries`, `staticRays`, `staticBoxes`, `waterBoxes`, `waterRays` | Direct static geometry queries for water, camera, vehicle weapon visibility, door clearance and corpse placement. Water boxes and rays are subsets. Physics solver queries are excluded. |
| `waterSplashRequests` | Timed wheel splash requests queued at the water surface, including wheelspin with a stationary car |
| `skidParticleRequests` | Skid effect requests queued by wheel contacts on non-water surfaces, including material and dust fallbacks |

Both effect counters count queued requests, not rendered particles. With all wheels submerged, wheelspin should produce splash requests and zero skid particle requests. Check dry skids and wet-road smoke separately.

The first sample resets interval counts. Compare event rates per second and per physics update across stable windows. Compare `Car.UpdateCL` and `Car.VisualUpdate` while facing toward and away from the cars. Inspect `Car.PhDataUpdate`, `Car.PhTune`, contact scopes and the physics world after firing stops. Nested timings overlap. Use exclusive time for totals and check `Car.Counters` itself for measurement overhead.

## Opening a trace

Start `xrInsights.exe`, optionally with a file or folder: `xrInsights.exe path\to\capture.ixtrace`. With nothing open, the start page lists the `.ixtrace` files of a folder, newest first. By default that is `appdata/logs/traces`, `logs/traces` or `traces` under the current folder. Type another folder and press Enter or **Refresh**. Double-click a file, use **File → Open...** (Ctrl+O), or drop a file onto the window. Captures load in the background, with progress shown.

**View → Reset layout** restores the default panel layout. Panels can be docked anywhere, and the layout is saved in `xrInsights.ini`.

## Live capture

Autotests can keep the live server enabled. At the frame target, a timeout or an explicit test verdict, the engine finishes any active capture and stops the server and lock monitor before exiting. To verify, record CPU events during a short autotest. Check that the capture opens, the log reports PASS and the process returns 0. Repeat with the live server disabled and verify that a failed run still returns 1.

A game or Level Editor built with the profiler waits for xrInsights on `127.0.0.1:1950`. The log prints the address when it starts. Launch options:

- `-trace_port=<port>`: use another port, for example to run two games at once. If the port is taken, the log says so and only file captures work.
- `-trace_listen=0.0.0.0`: accept viewers from other machines. Anyone who can reach the port can start and stop captures, so use this only on a trusted network.
- `-trace_no_server`: do not listen.

On the start page, or above the tabs while connected, type `host:port` and press **Connect**. Then:

- Once connected, the menu bar holds the recording controls: tick **CPU**, **Memory**, **Call stacks** (turns Memory on) and **Sampling** (turns CPU on), then press **Start**; it becomes **Stop** while the game records. **Disconnect** is next to it, and the connection state (Connected, REC, with the address) is at the right. The channels cannot be changed while recording. The data streams into the tabs as it is recorded, and **LIVE** with the capture length shows in the menu bar.
- The timing view follows the newest data until you pan, zoom or click a frame. Tick **Follow** to go back. The memory graph shows the whole capture until you zoom or pan it.
- **Stop**, `trace_stop` in the game, or quitting the game ends the capture. The views finish and keep the data. The game still writes the `.ixtrace` file, and the Session tab then names it.
- A capture started from the game console while xrInsights is connected streams as well. Connecting while a capture already runs only shows **REC**: that capture is in the file, not in the viewer.
- **Disconnect** leaves a running capture going and still writes its file.

One viewer at a time can connect. A second one waits until the first disconnects.

## Session

File, application, recording date, duration, recorded channels, event count, frame count with average FPS, timers, messages, allocations and the list of threads with their scope count and depth.

## Timing Insights

| Panel | Use |
| --- | --- |
| Font | The window uses Roboto Mono (the editors' font, copied next to xrInsights at build time) at 15 px times the display scale, hinted with FreeType. Without that file it uses a system font (Segoe UI, DejaVu Sans or Arial), and without those the built-in pixel font. |
| Settings | **View → Settings...** opens a floating window with the display options: Frames height, bar width and Fit all (plus **Auto height**), the Seconds height, and for the Timing View Lua tracks, Hide idle threads, Group threads and Depth. They are saved in `xrInsights.ini` next to the program, together with the flame graph, Call Tree and Memory options and the recording channels ticked in the menu bar, and restored on the next start. |
| Frames | One bar per frame, with a fixed width and a horizontal scrollbar; the wheel scrolls, Ctrl+wheel or **Bar width** changes the width, **Fit all** squeezes the whole capture into the panel, and the axis labels the 16.7 / 33.3 ms budgets. Bars: green under 16.6 ms, yellow under 33.3 ms, red above. When frames outnumber pixels, a bar shows the slowest frame it covers. Hover for the frame time, click to show and select that frame. **Scale** sets the height. The blue box marks what the timing view shows.  Press and drag across the bars to step through frames under the mouse (the panel scrolls at its edges); with the panel focused, Left/Right arrows show the previous/next frame. |
| Seconds | Tab next to Frames: one column per second of the capture. Green is the average frame time, yellow the 1% low (99th percentile frame), orange the 0.1% low (99.9th percentile), the red whisker the worst frame; a red mark at the top means the worst frame is off the scale. The line above gives the same numbers in FPS and ms for the whole capture, or for the selection when there is one. Hover for the numbers of a second, click to show it in the timeline. With about 60 frames per second, the per-second 0.1% low equals the worst frame; the capture-wide figure is the meaningful one. |
| Timing View | Thread tracks with nested scopes. Under the ruler the **CPU** lane shows how many threads run a recorded scope at each moment: green is the first (main) thread, red all others; the label gives the peak and the number of threads. It is built from scopes only, so work outside `PROF_EVENT`, waits and other processes are not seen (unlike Optick, there is no OS context-switch data). **Depth** in the toolbar limits how many scope levels each thread draws (0: all; deeper scopes still count in Timers and the flame graph). Threads are ordered: Primary Thread always first, then those that start work in at least 90% of frames (primary, pre-render, game thread), then threads that work without a frame rhythm (loading, logger, sound), then idle threads with nothing recorded; pool workers go last within each class. Frames are separated by thin gray lines; the ruler has a time row and, below it, a frame row naming each frame (`#number` and its duration) when there is room, hovering the ruler shows the frame under the cursor, and clicking the frame row zooms to that frame without selecting it. Wheel zooms at the cursor (the panel does not scroll with it), Shift+wheel, a horizontal touchpad scroll or right/middle drag pans, Ctrl+wheel or the scrollbar scrolls the thread list. Left drag selects a time range. Click selects a scope and its timer; other timers are dimmed. Double-click selects the scope's time range. Click a track header to collapse it. **F** fits the selection or the whole capture. **Lua tracks** hides script tracks. **Hide idle threads** (on by default) hides threads with no scopes in the selection, or in the whole capture without one; panning and zooming never change the thread list. **Group threads** (on by default) puts threads whose names differ only by a trailing number, such as `X-Ray Worker 1` … `X-Ray Worker 16`, under one header showing how many of them are active in view; click the header to collapse the group. Scopes narrower than 3 px merge into grey blocks.  Under the header of a group (also when it is collapsed) a merged lane sums, per frame, the top-level work of all its threads by task: blocks follow each other from the frame start, largest first, labelled with the total time; if the threads ran in parallel and the sum exceeds the frame, blocks are scaled to fit and the tooltip says so. |
| Timers | Per timer: count, inclusive and exclusive total, average, minimum and maximum. Columns sort, and there is a filter and a thread filter. Covers scopes that begin inside the selection, or the whole capture without one. Click a row to select the timer.  Inclusive, Exclusive and Max cells are tinted from faint orange to red by their share of the largest value in the table, so the hottest timers stand out. |
| Callers / Callees | For the selected timer: what calls it, and what it calls, with times. |
| Call Tree | Tab next to Callers / Callees. Every call of the selected timer in the range (or selection) merged into one tree, with the calls it made below it, recursively: share of the root time (tinted), inclusive and exclusive time, count and average. With a scope clicked in the timing view, the tree shows that one call and everything it called (**Selected call**), or switches to **All calls** of its timer in the selection or capture. A new click in the timing view or a new range selection updates it at once. The first two levels open by default, the arrow expands deeper levels, clicking a row selects that timer and shows all its calls. With CPU sampling recorded, a blue **Sampled call stacks** branch under the root shows the C++ functions the sampler caught while that call ran (all calls of the timer in All calls mode), merged per function; frames shared by every sample are folded into the deepest common one. Its times are sample counts × the sample period, the Count column shows samples, and **Hide waits** drops blocked samples. |
| Flame Graph | CPU time per call path in the selection, one root per thread, heaviest callee first. Click a block to focus it, right-click to go back up. The breadcrumb jumps to any ancestor. Wheel zooms at the cursor (the panel does not scroll with it; Ctrl+wheel or the scrollbar scrolls deep trees), right or middle drag pans, **Reset zoom** shows the whole focused block. **Highlight...** outlines matching blocks and fades the rest. Hover for total and self time and the share of everything and of the parent. The toolbar shows the focused block's time and the number of call paths. During a live capture the focus is kept while new data arrives. |
| Log | `PROF_MESSAGE` lines with a filter. Click a line to centre the timing view on it. |

## Profiler overhead in the timeline

When recording costs a thread 20 µs or more, the recorder writes a scope on that thread so the stall is labelled instead of looking like a gap:

- `Trace: new buffer block`: the thread's 64 KB buffer was full (or a live viewer was due its data) and handing it to the writer or allocating the next one waited.
- `Trace: module scan`: a call stack pointed into a DLL not seen before, and the module list was read again (call stacks and sampling only).
- `Trace: module lock wait`: another thread was scanning modules; every thread that needs a stack waits for it.

A gap in a thread's track without such a scope is not the recorder's buffer or module work: it is code outside `PROF_EVENT`, a wait, or the CPU sampler briefly suspending the thread. Record with **CPU sampling** to see what ran there.

## Call stacks

The `stacks` channel answers "which function owns this memory", like the Visual Studio memory profiler. Every allocation (or every Nth) records up to 32 return addresses; identical stacks are stored once, and the capture lists the modules (DLLs) they point into.

- Cost: about 1–3 µs per recorded allocation. Allocation-heavy moments (level loading) slow down noticeably. `trace_stack_every N` in the console, or `-trace_stack_every=N` on the command line, records only every Nth allocation's stack; the others still count in every total, but show as `<not sampled>` in stack views.
- xrInsights resolves addresses to functions in the background, so the window never waits for a PDB: new frames first show as `module+0xoffset` and turn into names as lookups finish ("resolving N symbols" is shown meanwhile); views rebuild with the new names at most twice a second. During a live capture the Timing panels also refresh at most twice a second. Timers, the flame graph, Callers/Callees and the call tree are computed on a background thread and replace the old results when ready, so the window stays responsive on long captures; while that runs, newly received live data waits in the connection queue. On Windows it reads the `.pdb` files next to the recorded `.dll`/`.exe` (the same build must still be there; the first lookup in a large module such as `xrGame.dll` takes a few seconds). Linux uses `addr2line`, macOS `atos`. Without symbols, frames show as `module+0xoffset`.
- Frames of the allocator itself (`xrMemory`, `operator new`, containers, `std::`) are hidden by default, so an allocation is attributed to the first engine function below them.

## CPU sampling

The `samples` channel shows CPU time per function, including code without `PROF_EVENT`, like the Visual Studio CPU Usage tool. Windows x64 only; elsewhere the capture starts without samples and the log says so.

- Start: `trace_start cpu,samples`, **Debug → Trace Capture → CPU + Sampling**, `-trace=cpu,samples`, or **CPU sampling** in xrInsights.
- A sampler thread wakes 1000 times a second (`trace_sample_rate N` in the console or `-trace_sample_hz=N`, 10–10000) and, for each thread that has recorded anything, briefly suspends it and reads up to 64 frames of its stack. Threads that used no CPU since the previous sample (waiting) are skipped, so the result is CPU time, not wall time.
- Cost: a few percent of one core at 1 kHz with ~20 threads; every sampled thread pauses for a few microseconds per sample.
- In Timing Insights, **Flame Graph → Samples** shows thread → callers → function, weighted by the sampling period; **Inverted** puts the hottest functions on top with their callers below. It follows the selection and the thread filter like the scope flame graph. Symbols come from the PDBs, as for call stacks.
- Limits: statistical, so a function needs many samples (a 1 ms function in one frame is usually missed; over a minute it is accurate). Threads appear only after they recorded a scope or allocation in the capture. LuaJIT-compiled code and other code without unwind data ends the stack at that frame. Lua functions show as LuaJIT internals; use the Lua markers for them.

## Memory Insights

| Panel | Use |
| --- | --- |
| Memory Graph | Live bytes over time (white), the peak within each sample (grey) and the tags ticked in **Tags**. Left click places marker **A**, right click places **B**. Wheel zooms, middle drag pans, **Fit** resets. |
| Tags | Per tag: live bytes at A and B, the change, the peak, bytes at the end, allocation count and bytes allocated. The checkbox plots the tag on the graph. |
| Functions | Needs call stacks. Per allocating function (from the PDBs) and its module: live bytes at A and B, the change, bytes allocated and allocation count; columns sort, with a filter. Built on request (**Build** / **Refresh**), since resolving a large PDB takes seconds; it asks for a refresh after A, B or live data change. Without call stacks it says how to record them. |
| Threads | Per thread: allocations, frees, bytes allocated and freed. A free counts on the thread that releases the block. |
| Queries | Shows whether the capture has call stacks. Pick a rule, set A and B (also by sliders) and press **Run query**. |

Query rules: live at A; allocated in A..B and still live at B (growth, leaks); allocated and freed in A..B (short-lived); allocated in A..B; freed in A..B; live at the end of the capture.

The result opens in the **Allocations** window, which floats and can be docked:

- **Table**: every allocation (address, size, tag, thread, innermost scope, time, lifetime or "live"; with call stacks also the **Function** it is attributed to), largest first. Click a row to see its full call stack below the table: function, file and line, module; allocator frames are greyed out. **Group by** can also total them by tag, thread, innermost scope, function or module, with count, bytes, share and average size. **Hide allocator frames** switches the attribution between the first engine function and the raw innermost frame. The filter matches tag, thread, scope or function names.
- **Flame Graph**: bytes per call path, with the same controls as the CPU flame graph. With call stacks, **Call stacks** shows thread → callers → allocating function, and **Inverted** puts the allocating functions on top with their callers below (who holds the most memory). **Scopes** shows thread → `PROF_EVENT` scopes as before.

## Limitations

- Live memory counts only blocks allocated while recording. Frees of older blocks are counted separately in **Queries**. To see startup memory, record with `-trace`.
- Only the engine heap (`xr_malloc`, `new`) is recorded. LuaJIT, the GPU driver, OS and third-party libraries that use their own allocators are not.
- Scope names must be string literals, as with `PROF_EVENT` before. A dynamic name is recorded with its first text.
- The memory graph keeps one sample every 10 ms, so a shorter spike shows only as a peak. Queries use exact times.
- GPU timings are not recorded. RenderDoc/PIX markers (`GPU_EVENT`) still work, and their CPU side appears as scopes.
- Recording memory writes about 40 bytes per allocation and slows allocation-heavy code. Record CPU only when you are measuring time.
- One capture at a time. Starting another while one runs is refused.
- Live data comes in batches. A thread's events arrive about 50 ms after they happen, or when the thread records its next event. Memory is shown with about 0.5 s of delay so that frees and allocations of different threads are matched in order. Scopes that are still running are drawn up to the newest data and are not counted in timers or flame graphs until they end.
- If the viewer stops reading (for example, it hangs), the game waits for it. Disconnect, or close xrInsights, to release the game.

## Post-build checks

- Debug or RelWithDebInfo: load a level, run `trace_start`, play 10 s, run `trace_stop`. The log names the file and its size, and the file opens in xrInsights.
- Session shows both channels, frames with plausible FPS, and the Primary and worker threads.
- Timing: frames show bars, and clicking one zooms the timing view to that frame. Zoom, pan, drag selection, double-click and **F** work. Timers sort. Selecting a timer fills Callers/Callees and dims other scopes. The flame graph shows blocks for the whole capture, focuses and goes back, zooms with the wheel, and **Highlight...** outlines matching blocks. Frame separator lines are visible when zoomed to a few frames, and the ruler names the frames.
- Call a script with `PROF_EVENT_CLOSURE` during the capture. A **(Lua)** track shows the marker nested under its parent.
- Memory: place A before and B after loading a save, run "Allocated in A..B, still live at B". The Allocations window lists blocks, grouping by tag shows `Level` / `Render: textures`, and the flame graph shows call paths.
- `trace_start cpu` gives a capture whose Memory tab says it has no memory channel. `trace_start memory` gives no scopes but a working memory graph.
- Start with `-trace` and quit the game without `trace_stop`. The file is complete and opens.
- Kill the game during a capture. The truncated file still opens.
- `trace_start cpu,memory,stacks`, load a save, `trace_stop`. In xrInsights run "Allocated in A..B", Group by **Function**: rows are engine functions (not `xrMemory::mem_alloc` or `std::`), selecting a row in **None** shows a stack with file:line from the PDBs. The inverted flame graph shows allocating functions on top. Moving the PDBs away gives `module+0xoffset` frames without errors.
- `trace_start cpu,samples` for ten seconds of gameplay: Flame Graph → Samples shows engine functions under Primary Thread and the workers, file names resolve from the PDBs, Inverted lists hot functions; a frame with no scopes still has samples. The game keeps its frame rate within a few percent.
- `trace_stack_every 10` before the capture: allocations total the same as without stacks, most show `<not sampled>`, the capture is faster.
- Level Editor: **Profiler → Start/Stop Trace Capture** writes a capture.
- Live: start the game, connect xrInsights to `127.0.0.1:1950`, tick CPU and Memory and press **Start**. Frames and scopes appear within a second, the timing view follows, the memory graph grows. Press **Stop**: the views finish, Session names the saved file, and opening that file shows the same data.
- Live: `trace_start` in the game console while connected streams too. Closing xrInsights during a capture leaves the game running and the file complete.
- Start two games: the second logs that it cannot listen and still records files. `-trace_port=1951` lets xrInsights connect to it.
- Linux/macOS: connect from xrInsights on the same machine and on another machine with `-trace_listen=0.0.0.0`.

## Lock waits and deadlocks

The engine watches its own locks (`xrCriticalSection`, `xrSRWLock`) in every build, with or without a capture:

- A thread that has to wait for a lock is registered together with the lock and the thread that holds it. Every half second a watchdog follows the "waits for a lock held by" links; when they lead back to the first thread, the log gets one `! DEADLOCK` report listing each thread (by name) and the lock it waits for. A wait longer than 10 s that is not a cycle is reported once as `! Lock wait`.
- With the CPU channel recorded, contended waits of 50 us or more appear in the timeline as red **Lock wait** scopes on the waiting thread (the longest wait between two scope events of that thread). Deadlock and long-wait reports also appear, in red, in the **Log** panel.
- Limits: readers of an `xrSRWLock` are not tracked, so a writer blocked by readers shows no owner and cannot close a cycle; waits on other primitives (events, `std::mutex` in third-party code, GPU fences) are not seen.
