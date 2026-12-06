@echo off
setlocal
set D=%~dp0
if not exist "%D%bin" mkdir "%D%bin"
if not exist "%D%out" mkdir "%D%out"
"%D%tool\tcc\tcc\tcc.exe" -O2 -o "%D%bin\ombh.exe" "%D%src\ombh.c"
if errorlevel 1 exit /b 1
echo BUILD_OK %D%bin\ombh.exe
