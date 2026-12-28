@echo off
rem rack.bat up [-f]|down|status|run command line
rem this machine's member of the mesh on Windows, as rack.sh is on the others,
rem a node that stays up, finds the other machines, links to them and takes a
rem sync, lib/task/rack_member.lisp.
rem   up      start it, if it is not up
rem   up -f   start it to follow the tree's git branch, a clone kept for it
rem   down    stop it, and the nodes it started, and no others
rem   status  is it up
rem   run     have it run a command line, and say what came of it
rem
rem Followed, up -f, the tree updates itself from where it was cloned, as
rem rack.sh's does, see docs/ai_digest/rack.md. Windows builds no host
rem programs: they come in snapshot.zip, made with every change to src/host,
rem so an update is git's commit, the snapshot of it unpacked, and the
rem system built by the emulator, as install.bat does. Each 10 minutes the
rem loop fetches the branch. If that has moved on, the tree is clean and the
rem new commit follows from the one it is at, the member is stopped, the tree
rem fast forwarded and installed. If the install fails the tree is put back
rem to the commit it was at and installed again, and that commit is not
rem tried again, a newer one is. A desktop or other nodes up on the machine
rem hold the host programs, Windows will not let them be written, so the
rem update waits till they have gone. What it did is in \tmp\chrysalisp_rack.log
rem on the drive of the tree.
rem
rem The member is kept by a loop, this file again, in a window of its own,
rem minimised, so it outlives the shell it was asked from. It runs as a copy
rem in \tmp: a batch file is read as it runs, and git may change this one
rem under it. The loop says what it is at in \tmp\chrysalisp_rack_loop, and
rem is told to end by \tmp\chrysalisp_rack_down. A node's tree, the nodes it
rem started, is by the notes they leave, launch.bat.
setlocal EnableExtensions DisableDelayedExpansion
set "WHAT=%~1"
set "ROOT=%~dp0"
if /i "%WHAT%"=="loop" set "ROOT=%~2"
set "DRIVE=%ROOT:~0,2%"
set "T=%DRIVE%\tmp"
if not exist "%T%" mkdir "%T%"
set "LOG=%T%\chrysalisp_rack.log"
set "EXE=%ROOT%obj\x86_64\WIN64\Windows\chrysalisp.exe"
set "IMAGE=obj/x86_64/WIN64/sys/boot_image"
set "GITDIR=%ROOT:~0,-1%"
set "STATE=%T%\chrysalisp_rack_loop"
set "DOWN=%T%\chrysalisp_rack_down"
if /i "%WHAT%"=="loop" goto loop

set "MEMBER=0"
if exist "%T%\chrysalisp_rack.pid" set /p MEMBER=<"%T%\chrysalisp_rack.pid"
set "UP="
call :alive %MEMBER% && set "UP=1"
if not defined UP call :loop_alive && set "UP=1"
if /i "%WHAT%"=="up" goto up
if /i "%WHAT%"=="down" goto down
if /i "%WHAT%"=="status" goto status
if /i "%WHAT%"=="run" goto run
echo rack.bat up [-f]^|down^|status^|run command line
exit /b 1

:up
set "FOLLOW="
if /i "%~2"=="-f" set "FOLLOW=1"
if not defined FOLLOW goto up_go
set "UPSTREAM="
for /f %%a in ('git -C "%GITDIR%" rev-parse -q --verify "@{u}" 2^>nul') do set "UPSTREAM=%%a"
if defined UPSTREAM goto up_go
echo -f follows a git clone's branch, and this tree has none
exit /b 1
:up_go
if defined UP echo up already, pid %MEMBER%
if defined UP exit /b 0
if exist "%EXE%" goto up_start
echo no host program, install.bat
exit /b 1
:up_start
del /q "%T%\chrysalisp_rack_follow" "%DOWN%" "%STATE%" "%T%\chrysalisp_rack.pid" >nul 2>&1
if defined FOLLOW type nul >"%T%\chrysalisp_rack_follow"
type nul >"%LOG%"
call :jobs_clear
call :loop_start
rem the member says its own number as it starts
set /a N=0
:up_wait
if exist "%T%\chrysalisp_rack.pid" goto up_said
set /a N+=1
if %N% geq 10 goto up_said
call :nap
goto up_wait
:up_said
set "MEMBER=0"
if exist "%T%\chrysalisp_rack.pid" set /p MEMBER=<"%T%\chrysalisp_rack.pid"
echo started, pid %MEMBER%
exit /b 0

:down
if not defined UP echo was not up
if not defined UP exit /b 0
rem the loop first, so it does not start it again
type nul >"%DOWN%"
call :alive %MEMBER% && call :member_leave %MEMBER%
rem the loop sees the member has gone, or the ask, in a few seconds, and
rem ends; one at an install ends when that has
set /a N=0
:down_wait
if not exist "%STATE%" goto down_done
set "DOING="
set /p DOING=<"%STATE%"
if /i "%DOING%"=="install" goto down_done
set /a N+=1
if %N% geq 8 goto down_gone
call :nap
goto down_wait
:down_gone
del /q "%STATE%" "%DOWN%" >nul 2>&1
:down_done
rem the copy a loop that has ended ran as
if not exist "%STATE%" del /q "%T%\chrysalisp_rack_loop_*.bat" >nul 2>&1
del /q "%T%\chrysalisp_rack.pid" "%T%\chrysalisp_rack_update" "%T%\chrysalisp_rack_follow" >nul 2>&1
call :jobs_clear
echo stopped, pid %MEMBER%
exit /b 0

:status
call :alive %MEMBER% && goto status_up
if defined UP echo updating, install, it starts again after
if not defined UP echo down
exit /b 0
:status_up
if not exist "%T%\chrysalisp_rack_follow" echo up, pid %MEMBER%
if not exist "%T%\chrysalisp_rack_follow" exit /b 0
set "BRANCH="
set "AT="
for /f %%a in ('git -C "%GITDIR%" rev-parse --abbrev-ref "@{u}" 2^>nul') do set "BRANCH=%%a"
for /f %%a in ('git -C "%GITDIR%" rev-parse --short HEAD 2^>nul') do set "AT=%%a"
echo up, pid %MEMBER%, following %BRANCH% at %AT%
exit /b 0

:run
if defined UP goto run_go
echo not up, rack.bat up
exit /b 1
:run_go
rem the job a file of its own, and its answer another, by a tag of this
rem run, so one sent while another is being run waits its turn and
rem neither has the other's answer. Written under another name and
rem then moved, so the member never reads half of it. Both go when this
rem does, a job not yet taken is not run
set "TAG=%RANDOM%%RANDOM%_%TIME:~-2%"
set "JOB=%T%\chrysalisp_rack_job_%TAG%"
set "RESULT=%T%\chrysalisp_rack_result_%TAG%"
set "LINE=%*"
set "LINE=%LINE:* =%"
>"%T%\chrysalisp_rack_tmp_%TAG%" echo %LINE%
move /y "%T%\chrysalisp_rack_tmp_%TAG%" "%JOB%" >nul
set /a N=0
:run_wait
if not exist "%RESULT%" goto run_not_yet
findstr /X /C:"DONE" "%RESULT%" >nul 2>&1 || goto run_not_yet
findstr /V /X /C:"DONE" "%RESULT%"
del /q "%JOB%" "%RESULT%" >nul 2>&1
exit /b 0
:run_not_yet
set /a N+=1
if %N% equ 20 if exist "%JOB%" echo waiting, the member is at a job sent before this one 1>&2
rem each look is as long as it takes to ask if the member is up
call :alive %MEMBER% && goto run_wait
del /q "%JOB%" "%RESULT%" >nul 2>&1
echo the member has gone
exit /b 1

rem ---- the loop, what up starts, in a window of its own

:loop_start
rem a copy of this file for the loop to run as, under a name of its own
set "COPY=%T%\chrysalisp_rack_loop_%RANDOM%%RANDOM%.bat"
copy /y "%ROOT%rack.bat" "%COPY%" >nul
>"%STATE%" echo start
start "ChrysaLisp rack" /min cmd /d /c ""%COPY%" loop "%ROOT%""
exit /b 0

:loop
rem the member, started again each time it asks to be after an install.
rem The copies other loops ran as, gone by now, are cleared away
set "ME=%~f0"
for /f "delims=" %%f in ('dir /b "%T%\chrysalisp_rack_loop_*.bat" 2^>nul') do if /i not "%T%\%%f"=="%ME%" del /q "%T%\%%f" >nul 2>&1
:loop_again
del /q "%T%\chrysalisp_rack_update" "%T%\chrysalisp_rack_stop" "%T%\chrysalisp_rack.pid" >nul 2>&1
if exist "%DOWN%" goto loop_end
if not exist "%EXE%" goto loop_end
>"%STATE%" echo run
pushd "%ROOT%"
start "" /b "%EXE%" %IMAGE% -run lib/task/rack_member.lisp >"%T%\chrysalisp_rack_member.log" 2>"%T%\chrysalisp_rack_member.err" <nul
popd
rem it says its own number as it starts
set /a N=0
:loop_said
if exist "%T%\chrysalisp_rack.pid" goto loop_has
set /a N+=1
if %N% geq 20 goto loop_end
call :nap
goto loop_said
:loop_has
set "MEMBER=0"
set /p MEMBER=<"%T%\chrysalisp_rack.pid"
call :member_wait
if not exist "%T%\chrysalisp_rack_update" goto loop_end
if exist "%DOWN%" goto loop_end
>"%STATE%" echo install
call "%ROOT%launch.bat" stop %MEMBER%
rem followed, the tree is taken to the new commit first
set "WAS="
set "NEW="
set "UPDATE="
set /p UPDATE=<"%T%\chrysalisp_rack_update"
for /f "tokens=1,2" %%a in ("%UPDATE%") do if /i "%%a"=="follow" set "NEW=%%b"
if not defined NEW goto loop_install
for /f %%a in ('git -C "%GITDIR%" rev-parse HEAD 2^>nul') do set "WAS=%%a"
git -C "%GITDIR%" merge -q --ff-only %NEW% >>"%LOG%" 2>&1
if not errorlevel 1 goto loop_taken
call :say "follow: %NEW% could not be taken"
>"%T%\chrysalisp_rack_skip" echo %NEW%
goto loop_again
:loop_taken
call :say "follow: %WAS:~0,9% to %NEW:~0,9%"
:loop_install
rem what runs now is kept, to be put back if the install fails
set "OSDIR=%ROOT%obj\x86_64\WIN64\Windows"
set "SYSDIR=%ROOT%obj\x86_64\WIN64\sys"
set "KEEP=%T%\chrysalisp_rack_keep"
if exist "%KEEP%" rmdir /s /q "%KEEP%"
mkdir "%KEEP%\os"
xcopy /e /i /y /q "%OSDIR%" "%KEEP%\os" >nul
copy /y "%SYSDIR%\boot_image" "%KEEP%\boot_image" >nul
call :say "update: install"
call :install && goto loop_installed
if not defined WAS goto loop_put_back
rem followed, back to the commit it was at, installed again, and the one
rem that failed is not tried again
call :say "follow: %NEW:~0,9% failed to install, back to %WAS:~0,9%"
>"%T%\chrysalisp_rack_skip" echo %NEW%
git -C "%GITDIR%" reset -q --hard %WAS% >>"%LOG%" 2>&1
call :install && goto loop_installed
:loop_put_back
call :say "update: install failed, what was there is put back"
copy /y "%KEEP%\boot_image" "%SYSDIR%\boot_image" >nul
xcopy /e /i /y /q "%KEEP%\os" "%OSDIR%" >nul
:loop_installed
if exist "%KEEP%" rmdir /s /q "%KEEP%"
if not defined NEW goto loop_again
if exist "%DOWN%" goto loop_end
rem followed, git may have changed this file: a new loop goes on as the
rem new one, and this one ends
call :loop_start & exit
:loop_end
del /q "%T%\chrysalisp_rack.pid" "%STATE%" "%DOWN%" >nul 2>&1
exit

:member_wait
rem wait for the member to end, and followed, look each 10 minutes for a
rem newer commit, and if there is one stop it and say so. The first look
rem is soon after it starts, so a machine that was off catches up
set "FIRST=60"
set "EVERY=600"
if defined CHRYSALISP_FOLLOW_FIRST set "FIRST=%CHRYSALISP_FOLLOW_FIRST%"
if defined CHRYSALISP_FOLLOW_EVERY set "EVERY=%CHRYSALISP_FOLLOW_EVERY%"
set /a LEFT=FIRST
:member_poll
call :alive %MEMBER% || exit /b 0
if exist "%DOWN%" exit /b 0
if not exist "%T%\chrysalisp_rack_follow" goto member_nap
if %LEFT% gtr 0 goto member_nap
set /a LEFT=EVERY
call :follow_new
if not defined NEWER goto member_nap
call "%ROOT%launch.bat" others %MEMBER% && goto member_held
>"%T%\chrysalisp_rack_update" echo follow %NEWER%
call :member_leave %MEMBER%
exit /b 0
:member_held
call :say "follow: %NEWER% waits, other nodes are up and hold the host programs"
:member_nap
ping -n 6 127.0.0.1 >nul 2>&1
set /a LEFT-=5
goto member_poll

:follow_new
rem the commit the tree's branch is at, NEWER, if the tree is to be taken
rem to it: newer, it follows from the tree's, the tree is clean, and it
rem was not tried and failed. Not defined if not
set "NEWER="
set "UPTO="
set "AT="
set "SKIP="
set "DIRTY="
git -C "%GITDIR%" fetch -q >nul 2>&1 || exit /b 0
for /f %%a in ('git -C "%GITDIR%" rev-parse -q --verify "@{u}" 2^>nul') do set "UPTO=%%a"
for /f %%a in ('git -C "%GITDIR%" rev-parse -q --verify HEAD 2^>nul') do set "AT=%%a"
if not defined UPTO exit /b 0
if not defined AT exit /b 0
if "%UPTO%"=="%AT%" exit /b 0
if exist "%T%\chrysalisp_rack_skip" set /p SKIP=<"%T%\chrysalisp_rack_skip"
if "%UPTO%"=="%SKIP%" exit /b 0
git -C "%GITDIR%" merge-base --is-ancestor %AT% %UPTO% >nul 2>&1 || exit /b 0
for /f "delims=" %%a in ('git -C "%GITDIR%" status --porcelain 2^>nul') do set "DIRTY=1"
if not defined DIRTY set "NEWER=%UPTO%"
if defined DIRTY call :say "follow: %UPTO% not taken, the tree has changes of its own"
exit /b 0

:install
rem as install.bat: the snapshot's host programs and release image, and
rem the system built by the emulator on a network sized to the machine.
rem Errorlevel 0 if it was, the installer leaves obj\install_failed if not
del /q "%ROOT%obj\install_failed" >nul 2>&1
rem what a VP64 node kept of the code it made goes with the image that made
rem it, the snapshot's may be of other ops, and the manifests of that code
rem with it, as install.bat
if exist "%ROOT%obj\vp64\VP64" rmdir /s /q "%ROOT%obj\vp64\VP64"
del /q "%ROOT%obj\make_vp64_VP64" "%ROOT%obj\make_vp64_VP64_names" >nul 2>&1
tar -xf "%ROOT%snapshot.zip" -C "%GITDIR%"
if not errorlevel 1 goto install_run
call :say "update: snapshot.zip could not be unpacked"
exit /b 1
:install_run
call "%ROOT%run_tui.bat" -n 0 -i -e -f >"%T%\chrysalisp_rack_install.log" 2>"%T%\chrysalisp_rack_install.err" <nul
if not exist "%EXE%" exit /b 1
if exist "%ROOT%obj\install_failed" exit /b 1
exit /b 0

:member_leave
rem ask a member to stop, its stores closed first so no volume is left
rem part written, and give it that long to: busy with a job it sees the
rem ask once the job is done. Then it, if it has not ended, and the nodes
rem it started are stopped
set "LEAVE=60"
if defined CHRYSALISP_STOP_WAIT set "LEAVE=%CHRYSALISP_STOP_WAIT%"
type nul >"%T%\chrysalisp_rack_stop"
set /a L=0
:member_leaving
call :alive %~1 || goto member_left
set /a L+=1
if %L% geq %LEAVE% goto member_left
call :nap
goto member_leaving
:member_left
del /q "%T%\chrysalisp_rack_stop" >nul 2>&1
call "%ROOT%launch.bat" stop %~1
exit /b 0

:loop_alive
rem is a loop up, with no member: at an install, or between a member and
rem the next. It says what it is at, and one that was killed left that
rem said: at an install nodes are up, and one that waits on a member goes
rem within seconds of it. Errorlevel 0 if it is
if not exist "%STATE%" exit /b 1
set "DOING="
set /p DOING=<"%STATE%"
if /i not "%DOING%"=="install" goto loop_waits
tasklist /FI "IMAGENAME eq chrysalisp.exe" /FO CSV /NH 2>nul | findstr /B /I /C:"\"chrysalisp.exe\"" >nul 2>&1
exit /b %ERRORLEVEL%
:loop_waits
ping -n 7 127.0.0.1 >nul 2>&1
if not exist "%STATE%" exit /b 1
set "ID=0"
if exist "%T%\chrysalisp_rack.pid" set /p ID=<"%T%\chrysalisp_rack.pid"
call :alive %ID% && set "MEMBER=%ID%"
call :alive %ID%
exit /b %ERRORLEVEL%

:jobs_clear
rem the files of jobs and their answers, left by a run that was killed, or
rem by a member that went part way through one
del /q "%T%\chrysalisp_rack_job_*" "%T%\chrysalisp_rack_result_*" "%T%\chrysalisp_rack_tmp_*" "%T%\chrysalisp_rack_job" "%T%\chrysalisp_rack_result" >nul 2>&1
exit /b 0

:say
>>"%LOG%" echo %~1, %DATE% %TIME%
exit /b 0

:nap
rem a second
ping -n 2 127.0.0.1 >nul 2>&1
exit /b 0

:alive
rem is a process up, and a node of ChrysaLisp. Errorlevel 0 if it is
if "%~1"=="" exit /b 1
if "%~1"=="0" exit /b 1
tasklist /FI "PID eq %~1" /FO CSV /NH 2>nul | findstr /B /I /C:"\"chrysalisp.exe\"" >nul 2>&1
exit /b %ERRORLEVEL%
