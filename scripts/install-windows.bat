@echo off
rem Installs Xide for the current user, or reinstalls it over an existing install.
rem
rem   scripts\install-windows.bat              build and (re)install
rem   scripts\install-windows.bat --uninstall  remove an install
rem
rem Installs (no administrator rights needed):
rem   %LOCALAPPDATA%\Programs\xide\                          the application with its own Java (sbt xide-app/packageApp)
rem   %APPDATA%\Microsoft\Windows\Start Menu\Programs\Xide.lnk  the Start menu entry
rem
rem Building needs sbt running on a full JDK 25 (jlink and jpackage); the installed app needs no Java.
rem A previous install, packaged or not, is removed completely before the new one takes its place.
setlocal EnableExtensions

set "APP_ID=xide"
set "APP_NAME=Xide"
for %%I in ("%~dp0..") do set "REPO=%%~fI"
set "APP_DIR=%LOCALAPPDATA%\Programs\%APP_ID%"
set "STAGE_DIR=%APP_DIR%.new"
set "BUILD_DIR=%REPO%\xide-app\target\package\image\%APP_ID%"
set "SHORTCUT=%APPDATA%\Microsoft\Windows\Start Menu\Programs\%APP_NAME%.lnk"

if "%~1"=="" goto install
if /i "%~1"=="--uninstall" goto uninstall
if /i "%~1"=="--help" goto help
if /i "%~1"=="-h" goto help
set "MESSAGE=unknown option '%~1' (use --help)"
goto fail

:help
echo Usage: scripts\install-windows.bat [--uninstall]
echo   (no option)   build and (re)install to %APP_DIR% with a Start menu entry
echo   --uninstall   remove an install
exit /b 0

:install
where sbt >nul 2>nul
if errorlevel 1 (set "MESSAGE=sbt is needed to build %APP_NAME%" & goto fail)
call :check_app_dir
if errorlevel 1 goto fail

rem Build before touching the old install, so a failed build leaves it working.
echo ==^> Building
pushd "%REPO%"
call sbt -batch --error xide-app/packageApp
set "BUILT=%ERRORLEVEL%"
popd
if not "%BUILT%"=="0" (set "MESSAGE=the build failed" & goto fail)
if not exist "%BUILD_DIR%\%APP_ID%.exe" (set "MESSAGE=build did not produce %BUILD_DIR%\%APP_ID%.exe" & goto fail)

call :check_not_running
if errorlevel 1 goto fail
if exist "%STAGE_DIR%" rmdir /s /q "%STAGE_DIR%"
xcopy "%BUILD_DIR%" "%STAGE_DIR%\" /e /i /q /y >nul
if errorlevel 1 (set "MESSAGE=could not copy the build to %STAGE_DIR%" & goto fail)

if exist "%APP_DIR%" (echo ==^> Replacing the existing install in %APP_DIR%) else (echo ==^> Installing to %APP_DIR%)
call :remove_app_dir
if errorlevel 1 goto fail
move "%STAGE_DIR%" "%APP_DIR%" >nul
if errorlevel 1 (set "MESSAGE=could not move %STAGE_DIR% to %APP_DIR%" & goto fail)

powershell -NoProfile -ExecutionPolicy Bypass -Command "$link = (New-Object -ComObject WScript.Shell).CreateShortcut($env:SHORTCUT); $link.TargetPath = Join-Path $env:APP_DIR 'xide.exe'; $link.WorkingDirectory = $env:USERPROFILE; $link.IconLocation = (Join-Path $env:APP_DIR 'xide.exe') + ',0'; $link.Description = 'IDE for Xast'; $link.Save()"
if errorlevel 1 (>&2 echo warning: could not create the Start menu shortcut)

echo ==^> Installed. Start %APP_NAME% from the Start menu, or run: "%APP_DIR%\%APP_ID%.exe"
exit /b 0

:uninstall
echo ==^> Removing %APP_NAME%
call :check_not_running
if errorlevel 1 goto fail
call :remove_app_dir
if errorlevel 1 goto fail
if exist "%STAGE_DIR%" rmdir /s /q "%STAGE_DIR%"
if exist "%SHORTCUT%" del /q "%SHORTCUT%"
echo ==^> Removed
exit /b 0

:check_not_running
tasklist /fi "imagename eq %APP_ID%.exe" /nh 2>nul | find "%APP_ID%.exe" >nul
if not errorlevel 1 (
    set "MESSAGE=%APP_NAME% is running; close it and try again"
    exit /b 1
)
exit /b 0

rem Only ever delete a folder that holds this app's launcher, never an unrelated one.
:check_app_dir
if not exist "%APP_DIR%" exit /b 0
if not exist "%APP_DIR%\%APP_ID%.exe" if not exist "%APP_DIR%\bin\%APP_ID%.bat" (
    set "MESSAGE=%APP_DIR% exists but is not a %APP_NAME% install; not touching it"
    exit /b 1
)
exit /b 0

:remove_app_dir
call :check_app_dir
if errorlevel 1 exit /b 1
if not exist "%APP_DIR%" exit /b 0
rmdir /s /q "%APP_DIR%"
if exist "%APP_DIR%" (
    set "MESSAGE=could not remove %APP_DIR%; is a file in it open?"
    exit /b 1
)
exit /b 0

:fail
>&2 echo error: %MESSAGE%
exit /b 1
