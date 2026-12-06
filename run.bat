@echo off
setlocal
set D=%~dp0
set R=%~1
if "%R%"=="" set R=F:\Code
"%D%bin\ombh.exe" "%R%" > "%D%out\report.txt"
type "%D%out\report.txt"
