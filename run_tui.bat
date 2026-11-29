@echo off
rem a terminal, launch.bat has the launch: it keeps the session to itself,
rem and stops only the nodes it started
call "%~dp0launch.bat" tui %*
exit /b %ERRORLEVEL%
