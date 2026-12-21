@echo off
rem Builds the three standalone programs from the classes, then their ATC versions.
set "BASH=D:\Soft\Git\bin\bash.exe"
"%BASH%" "%~dp0generate_standalone.sh" || goto failed
"%BASH%" "%~dp0generate_standalone_diag.sh" || goto failed
"%BASH%" "%~dp0generate_standalone_mcp.sh" || goto failed
python "%~dp0generate_atc.py" || goto failed
echo.
echo All built.
pause
exit /b 0
:failed
echo.
echo FAILED: do not use the files in src, some of them are old.
pause
exit /b 1
