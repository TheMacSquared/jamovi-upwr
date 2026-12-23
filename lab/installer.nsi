; Instalator LOS-stat Lab dla Windows x64, bez uprawnien administratora.
; Uruchamia go lab/package_windows.ps1, ktory podaje VERSION i OUTPUT.
Unicode true
!define APPNAME "LOS-stat Lab"
!define EXE "los-stat-lab.exe"
!define COMPANY "Uniwersytet Przyrodniczy we Wrocławiu"
!define UNINST_KEY "Software\Microsoft\Windows\CurrentVersion\Uninstall\${APPNAME}"

Name "${APPNAME} ${VERSION}"
OutFile "${OUTPUT}"
InstallDir "$LOCALAPPDATA\Programs\${APPNAME}"
InstallDirRegKey HKCU "${UNINST_KEY}" "InstallLocation"
RequestExecutionLevel user
SetCompressor /SOLID lzma
Icon "icons\icon.ico"
UninstallIcon "icons\icon.ico"
BrandingText "${APPNAME} ${VERSION} - ${COMPANY}"
LoadLanguageFile "${NSISDIR}\Contrib\Language files\Polish.nlf"

Page directory
Page instfiles
UninstPage uninstConfirm
UninstPage instfiles

; Windows nie pozwala otworzyc do zapisu pliku dzialajacego programu.
!macro CheckClosed
    IfFileExists "$INSTDIR\${EXE}" 0 closed
retry:
    ClearErrors
    FileOpen $0 "$INSTDIR\${EXE}" a
    IfErrors 0 free
    MessageBox MB_ICONEXCLAMATION|MB_RETRYCANCEL \
        "${APPNAME} jest uruchomiony. Zapisz dokumenty, zamknij program i spróbuj ponownie." \
        /SD IDCANCEL IDRETRY retry
    SetErrorLevel 2
    Quit
free:
    FileClose $0
closed:
!macroend

; Tylko wlasne pliki, bo uzytkownik moze wskazac folder z innymi danymi.
!macro RemoveFiles
    Delete "$INSTDIR\${EXE}"
    RMDir /r "$INSTDIR\runtime"
    RMDir /r "$INSTDIR\shared"
!macroend

Section "install"
    !insertmacro CheckClosed
    IfFileExists "$INSTDIR\${EXE}" 0 fresh
    !insertmacro RemoveFiles
fresh:
    SetOutPath "$INSTDIR"
    File "target\release\${EXE}"
    File /r "runtime"
    File /r "shared"

    CreateShortcut "$SMPROGRAMS\${APPNAME}.lnk" "$INSTDIR\${EXE}"
    CreateShortcut "$DESKTOP\${APPNAME}.lnk" "$INSTDIR\${EXE}"

    WriteUninstaller "$INSTDIR\uninstall.exe"
    WriteRegStr HKCU "${UNINST_KEY}" "DisplayName" "${APPNAME}"
    WriteRegStr HKCU "${UNINST_KEY}" "DisplayVersion" "${VERSION}"
    WriteRegStr HKCU "${UNINST_KEY}" "Publisher" "${COMPANY}"
    WriteRegStr HKCU "${UNINST_KEY}" "DisplayIcon" "$INSTDIR\${EXE}"
    WriteRegStr HKCU "${UNINST_KEY}" "InstallLocation" "$INSTDIR"
    WriteRegStr HKCU "${UNINST_KEY}" "UninstallString" '"$INSTDIR\uninstall.exe"'
    WriteRegDWORD HKCU "${UNINST_KEY}" "NoModify" 1
    WriteRegDWORD HKCU "${UNINST_KEY}" "NoRepair" 1
SectionEnd

Section "uninstall"
    !insertmacro CheckClosed
    !insertmacro RemoveFiles
    Delete "$INSTDIR\uninstall.exe"
    RMDir "$INSTDIR"
    Delete "$SMPROGRAMS\${APPNAME}.lnk"
    Delete "$DESKTOP\${APPNAME}.lnk"
    DeleteRegKey HKCU "${UNINST_KEY}"
SectionEnd
