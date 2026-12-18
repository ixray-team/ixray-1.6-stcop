# Integrations
## RenderDoc
> [!IMPORTANT]  
> **Status**: Discontinued in 1.1 <br>
> **Minimum Version**: 1.0

![image](https://github.com/ixray-team/ixray-1.6-stcop/assets/13867290/15de1c4a-cb08-4dd2-a64a-4939e316a1e9)

Support for work (dx11 only) with the ability to connect in real-time (run with the `-renderdoc` key). Also, when running with this parameter, the debug mode for shaders is enabled, allowing you to modify them in RenderDoc
> [!WARNING]  
> As of version 1.1, only launches from the program are supported.  <br>
> To use shader debug mode, use the `-dxdebug` key
## Discord 
> [!IMPORTANT]  
> **Status**: Supported <br>
> **Minimum Version**: 1.0

![image](https://github.com/ixray-team/ixray-1.6-stcop/assets/13867290/c84a6d44-7514-49ec-9a7c-53c064dbe190)

Basic Discord activity integration. The title can be specified in ```engine_external.ltx``` in the `[general]` section in the `title` parameter. The section uses StringTable, which allows you to make translations for different languages. 

## LuaPanda
> [!IMPORTANT]  
> **Status**: Supported <br>
> **Minimum Version**: 1.0

**LuaPanda** - This is a VSCode plugin that allows you to debug Lua scripts. 
> [!WARNING]
> Integration is not available for Release configuration!

1. Install the plugin
2. Open the scripts folder as the root for VSCode 
3. Run the debugger 
4. Connect the game to VSCode 

![image](https://github.com/ixray-team/ixray-1.6-stcop/assets/13867290/537e34a5-3403-49cc-a5fc-dd91d7bdec12)

## IX-Ray Insights
> [!IMPORTANT]  
> **Status**: Supported

The built-in CPU and memory profiler replaces Optick and Tracy. The game records an `.ixtrace` capture and **xrInsights** (`xrInsights.exe` next to the game binaries) shows it in Timing Insights (frames, thread timeline, timers, callers/callees, flame graph, log) and Memory Insights (memory graph, tags, threads, queries and an allocations window with a flame graph).

> [!WARNING]
> Recording is not available in the Release configuration!

### Usage

1. Start the game and go to the scene to profile.
2. Start recording: the `trace_start` console command (CPU and memory), `trace_start cpu` or `trace_start memory`; or **Debug → Trace Capture**; or the `-trace` launch option to record from startup.
3. Stop with `trace_stop` or **Debug → Stop Trace Capture**. The log prints the file path (`$logs$/traces`).
4. Open the file in `xrInsights.exe`: double-click it in the list, use **File → Open...**, or drop it onto the window.

You can also watch live: the game waits for xrInsights on `127.0.0.1:1950` (change the port with `-trace_port=<port>`). Press **Connect** on the start page, then **Start CPU + Memory**. Data appears in the tabs as it is recorded, and after **Stop** the game still saves the file.

Panels and limitations are described in `docs/engine/insights.md`.
