@echo off
rem launch.bat gui|tui [options]   what run.bat and run_tui.bat call
rem launch.bat watch token|- [pid]  the watch a launch leaves, see :watch
rem launch.bat stop pid            stop a node and all it started, rack.bat's
rem launch.bat others pid          are nodes up that are not of that tree
rem
rem A session is the nodes one launch started, and those nodes started in
rem turn. Each has link names of its own, so two sessions on one machine do
rem not meet, and a session stops only itself. It lives while it has a
rem front, a terminal or a desktop, a way in to it. A desktop can be closed
rem and another opened, nodes -g, and when the last front has gone the rest
rem of the nodes are stopped.
rem
rem A node that starts more nodes leaves their process numbers in a note,
rem \tmp\chrysalisp_<its number>.session on the drive of the tree, a line
rem each, pid or front and the number, (node-start) in sys/lisp.inc. The
rem first node says its own number in \tmp\chrysalisp_<token>.launch, the
rem token this script's. That is all a launch needs to find its nodes, as
rem funcs.sh does on the other systems, with what Windows has always had:
rem tasklist to see if one is up and taskkill to stop it.
setlocal EnableExtensions DisableDelayedExpansion
set "ROOT=%~dp0"
set "TMPD=%~d0\tmp"
set "HOST=%ROOT%obj\x86_64\WIN64\Windows\chrysalisp.exe"
set "ME=%~f0"
if not exist "%TMPD%" mkdir "%TMPD%"
if /i "%~1"=="watch" goto watch
if /i "%~1"=="stop" goto stop_tree
if /i "%~1"=="others" goto others
set "MODE=%~1"
shift

rem 0 nodes is the network sized to the machine
set "NCPU=0"
set "NGUI=1"
set "SHAPE=full"
set "EMU="
set "FRONT="
set "HELP="
set "SCRIPT=apps/tui/tui.lisp"
set "WHO="
set "ALONE="
:args
if "%~1"=="" goto args_done
set "A=%~1"
shift
if "%A%"=="-i" goto arg_i
if "%A%"=="-s" goto arg_s
if "%A%"=="-e" goto arg_e
if "%A%"=="-V" goto arg_v
if "%A%"=="-f" goto arg_f
if "%A%"=="-g" goto arg_g
if "%A%"=="-n" goto arg_n
if "%A%"=="-t" goto arg_t
if "%A%"=="-u" goto arg_u
if "%A%"=="-a" goto arg_a
set "HELP=1"
goto args
:arg_i
rem an install keeps to itself, it is not to be the machine's member
set "SCRIPT=apps/tui/install.lisp"
set "ALONE=1"
goto args
:arg_s
set "SCRIPT=%~1"
shift
goto args
:arg_e
set "EMU=-e"
goto args
:arg_v
set "EMU=-V"
goto args
:arg_f
set "FRONT=1"
goto args
:arg_g
set "NGUI=%~1"
shift
goto args
:arg_n
set "NCPU=%~1"
shift
goto args
:arg_t
set "SHAPE=%~1"
shift
goto args
:arg_u
set "WHO=%~1"
shift
goto args
:arg_a
set "ALONE=1"
goto args
:args_done
if defined HELP goto help
if not exist "%HOST%" goto no_host

rem the notes of sessions that have gone and did not clear up
call :sweep

rem a token of this launch, one no launch note has
:token
set "TOKEN=%RANDOM%%RANDOM%%TIME:~-2%"
if exist "%TMPD%\chrysalisp_%TOKEN%.launch" goto token

rem what the first node runs. It says its own number for this script, is
rem told whose session it is, -u, and if it keeps to itself, -a, makes the
rem network in the shape asked for, -t, of as many nodes as asked for, -n,
rem or sized to the machine, (node-net) in sys/lisp.inc has the shapes,
rem and then runs the script it was given. The other desktops asked for,
rem -g, are for it to start as well, the first of the nodes it starts.
set "BOOT=obj/x86_64/WIN64/sys/boot_image"
if defined EMU set "BOOT=obj/vp64/VP64/sys/boot_image"
set "TOLD=(save (str (pii-pid)) {/tmp/chrysalisp_%TOKEN%.launch}) "
if defined WHO set "TOLD=%TOLD%(def *root_env* '*env_node_user* {%WHO%}) "
if defined ALONE set "TOLD=%TOLD%(def *root_env* '*env_node_solo* :t) "
set "WAIT=1"
set "GUIS=0"
if /i "%MODE%"=="tui" goto first
rem a desktop: none asked for is a script, in the background a desktop is
rem the first node, in the foreground a terminal is, with a desktop
set /a GUIS=NGUI-1
if "%NGUI%"=="0" set "GUIS=0"
if "%NGUI%"=="0" goto gui_script
if defined FRONT set "SCRIPT=apps/tui/tui_gui.lisp"
if not defined FRONT set "SCRIPT=service/gui/app.lisp"
:gui_script
if not defined FRONT set "WAIT="
:first
set "NET=(node-net :%SHAPE% %NCPU%)"
if %GUIS% gtr 0 set "NET=(node-net :%SHAPE% %NCPU% %GUIS% :gui {service/gui/app.lisp})"
set "RUN=(progn %TOLD%%NET% (import {%SCRIPT%}))"

pushd "%ROOT%"
if defined WAIT goto foreground

rem in the background: the first node is started and left, and a watch
rem stops the session when its last front has gone
start "" /b "%HOST%" %BOOT% %EMU% -run "%RUN%"
start "" /b cmd /d /c ""%ME%" watch %TOKEN%" <nul >nul 2>&1
popd
exit /b 0

:foreground
rem the first node has the terminal and is waited for. Then, if the
rem session has a front still, a desktop opened from the terminal, a watch
rem is left, else its nodes are stopped
"%HOST%" %BOOT% %EMU% -run "%RUN%"
set "STATUS=%ERRORLEVEL%"
popd
set "ROOTPID="
if exist "%TMPD%\chrysalisp_%TOKEN%.launch" set /p ROOTPID=<"%TMPD%\chrysalisp_%TOKEN%.launch"
del /q "%TMPD%\chrysalisp_%TOKEN%.launch" >nul 2>&1
if not defined ROOTPID exit /b %STATUS%
call :has_front
if errorlevel 1 goto foreground_stop
start "" /b cmd /d /c ""%ME%" watch - %ROOTPID%" <nul >nul 2>&1
exit /b %STATUS%
:foreground_stop
call :stop
exit /b %STATUS%

:watch
rem stop a session when its last front has gone. Given the token of a
rem launch, the first node's number is waited for, a minute at most; or
rem given the number
set "TOKEN=%~2"
set "ROOTPID=%~3"
if defined ROOTPID goto watch_loop
set /a TRIES=0
:watch_wait
if exist "%TMPD%\chrysalisp_%TOKEN%.launch" goto watch_have
set /a TRIES+=1
if %TRIES% geq 60 exit /b 0
call :nap
goto watch_wait
:watch_have
set /p ROOTPID=<"%TMPD%\chrysalisp_%TOKEN%.launch"
del /q "%TMPD%\chrysalisp_%TOKEN%.launch" >nul 2>&1
if not defined ROOTPID exit /b 0
:watch_loop
call :has_front
if errorlevel 1 goto watch_stop
call :nap
goto watch_loop
:watch_stop
call :stop
exit /b 0

:stop_tree
rem a node and every node it started, and those they started, stopped, and
rem their notes cleared away: the machine's member and what it started
set "ROOTPID=%~2"
if not defined ROOTPID exit /b 1
call :stop
exit /b 0

:others
rem errorlevel 0 if nodes are up on the machine that are not that node's,
rem nor of those it started: a desktop, say, beside the member
set "ROOTPID=%~2"
if not defined ROOTPID set "ROOTPID=0"
call :scan
for /f "tokens=2 delims=," %%p in ('tasklist /FI "IMAGENAME eq chrysalisp.exe" /FO CSV /NH 2^>nul') do call :other %%~p && exit /b 0
exit /b 1
:other
call set "REST=%%PIDS: %~1 = %%"
if "%REST%"=="%PIDS%" exit /b 0
exit /b 1

:nap
rem a second
ping -n 2 127.0.0.1 >nul 2>&1
exit /b 0

:alive
rem is a process up, and a node of ChrysaLisp: a number in a note may
rem since have been given to something else. Errorlevel 0 if it is
tasklist /FI "PID eq %~1" /FO CSV /NH 2>nul | findstr /B /I /C:"\"chrysalisp.exe\"" >nul 2>&1
exit /b %ERRORLEVEL%

:scan
rem every node of this session, PIDS, and its fronts, FRONTS, each a
rem number and a space: the first node, and by the notes the nodes it
rem started and those they started. NOTES the notes read
set "PIDS= "
set "FRONTS= %ROOTPID% "
set "TODO=%ROOTPID%"
set "NOTES="
:scan_next
if not defined TODO exit /b 0
for /f "tokens=1*" %%a in ("%TODO%") do set "P=%%a" & set "TODO=%%b"
call set "REST=%%PIDS: %P% = %%"
if not "%REST%"=="%PIDS%" goto scan_next
set "PIDS=%PIDS%%P% "
if not exist "%TMPD%\chrysalisp_%P%.session" goto scan_next
set "NOTES=%NOTES% %P%"
for /f "usebackq tokens=1,2" %%a in ("%TMPD%\chrysalisp_%P%.session") do call :scan_line %%a %%b
goto scan_next
:scan_line
if "%~1"=="pid" set "TODO=%TODO% %~2"
if "%~1"=="front" set "TODO=%TODO% %~2"
if "%~1"=="front" set "FRONTS=%FRONTS%%~2 "
exit /b 0

:has_front
rem a front is a way in to the session, a terminal or a desktop. A
rem session lives while it has one. Errorlevel 0 if it has
call :scan
for %%p in (%FRONTS%) do call :alive %%p && exit /b 0
exit /b 1

:stop
rem stop every node of this session, and clear away its notes
call :scan
for %%p in (%PIDS%) do call :alive %%p && taskkill /F /PID %%p >nul 2>&1
for %%p in (%NOTES%) do del /q "%TMPD%\chrysalisp_%%p.session" >nul 2>&1
exit /b 0

:sweep
rem the notes of sessions that have gone and did not clear up, one that
rem was killed say: the process a note is named for is not running. Left,
rem a note would be read as its own by a new node given that number
for /f "delims=" %%f in ('dir /b "%TMPD%\chrysalisp_*.session" 2^>nul') do call :sweep_note "%%~nf" "%TMPD%\%%f"
exit /b 0
:sweep_note
set "N=%~1"
call :alive %N:~11% || del /q "%~2" >nul 2>&1
exit /b 0

:no_host
echo no host program, install.bat
exit /b 1

:help
echo [-n cnt] number of nodes, the width of a mesh or a cube, 0 to size to the machine, the default
echo [-t shape] full, ring, star, tree, mesh or cube, full is the default
echo [-g cnt] number of guis
echo [-u name] the user of this session, a folder of usr/, not whoever last signed on
echo [-a] alone, the session does not join the mesh by itself
echo [-s script_name] script mode
echo [-e] emulator mode
echo [-V] emulator mode, validating: each load and store is said if not at its alignment
echo [-f] foreground mode
echo [-h] help
exit /b 0
