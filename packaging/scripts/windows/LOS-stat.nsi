; LOS-stat.nsi - installer NSIS (per-user, bez admina) dla natywnego buildu Windows.
; Budowanie (z katalogu packaging\scripts\windows\):
;   makensis LOS-stat.nsi
;   makensis /DVERSION=0.7.7 LOS-stat.nsi   ; nadpisanie wersji
; Zaklada gotowy payload w PAYLOAD (zmontowany LOS-stat\ przez build.ps1).
; Do 1.4.x program nazywal sie jUPWR (zadanie 31). Stara instalacja ma wlasny
; klucz deinstalacji, katalog i skroty, wiec instalator szuka tez jej
; (LEGACY_APPNAME) i proponuje odinstalowanie, zeby nie zostaly dwa programy.

!include FileFunc.nsh
!insertmacro GetParent

!define APPNAME    "LOS-stat"
!define LEGACY_APPNAME "jUPWR"                ; nazwa do wersji 1.4.x
!define COMPANY    "Uniwersytet Przyrodniczy we Wroclawiu"
!ifndef VERSION
  !define VERSION  "1.5.1"                   ; wersja LOS-stat (client/common/jupwr.ts)
!endif
!define PAYLOAD    "..\..\build\dist\LOS-stat"
!define ICON       "..\..\..\platform\app-icon.ico"

Name "${APPNAME} ${VERSION}"
OutFile "..\..\build\dist\${APPNAME}-${VERSION}-x64-setup.exe"
InstallDir "$LOCALAPPDATA\Programs\${APPNAME}"
RequestExecutionLevel user            ; instalacja per-user (bez admina, idealne dla pracowni)
SetCompressor /SOLID lzma
Unicode true
Icon "${ICON}"
UninstallIcon "${ICON}"
BrandingText "${APPNAME} ${VERSION} - ${COMPANY}"

Page directory
Page instfiles
UninstPage uninstConfirm
UninstPage instfiles

!define UNINST_KEY "Software\Microsoft\Windows\CurrentVersion\Uninstall\${APPNAME}"
!define LEGACY_UNINST_KEY "Software\Microsoft\Windows\CurrentVersion\Uninstall\${LEGACY_APPNAME}"

Var ExistingUninstaller
Var ExistingName
Var ExistingKey
Var ExistingVersion
Var ExistingUninstallerCopy
Var UninstallResult

Function .onInit
    StrCpy $ExistingName "${APPNAME}"
    StrCpy $ExistingKey "${UNINST_KEY}"
    ReadRegStr $ExistingUninstaller HKCU $ExistingKey "UninstallString"
    StrCmp $ExistingUninstaller "" 0 found
    ; brak LOS-stat: sprawdz stara nazwe (jUPWR 1.4.x)
    StrCpy $ExistingName "${LEGACY_APPNAME}"
    StrCpy $ExistingKey "${LEGACY_UNINST_KEY}"
    ReadRegStr $ExistingUninstaller HKCU $ExistingKey "UninstallString"
    StrCmp $ExistingUninstaller "" done

found:
    ; wartosc bywa w cudzyslowach - IfFileExists by ja odrzucilo
    StrCpy $0 $ExistingUninstaller 1
    StrCmp $0 '"' 0 +2
    StrCpy $ExistingUninstaller $ExistingUninstaller -1 1

    ReadRegStr $ExistingVersion HKCU $ExistingKey "DisplayVersion"
    StrCmp $ExistingVersion "" 0 haveVersion
    StrCpy $ExistingVersion "nieznana"

haveVersion:
    MessageBox MB_ICONQUESTION|MB_YESNO \
        "Wykryto istniejaca instalacje $ExistingName $ExistingVersion.$\r$\n$\r$\nOdinstalowac ja przed instalacja ${APPNAME} ${VERSION}?" \
        /SD IDYES IDYES uninstallExisting
    Abort "Instalacja przerwana. Odinstaluj poprzednia wersje $ExistingName albo uruchom instalator ponownie i potwierdz odinstalowanie."

uninstallExisting:
    IfFileExists $ExistingUninstaller 0 missingUninstaller
    StrCpy $ExistingUninstallerCopy "$TEMP\${APPNAME}-previous-uninstall.exe"
    CopyFiles /SILENT $ExistingUninstaller $ExistingUninstallerCopy
    ; _?= wskazuje katalog programu; bez tego $INSTDIR kopii to %TEMP%,
    ; ktory sekcja deinstalacji skasowalaby przez RMDir /r
    ${GetParent} $ExistingUninstaller $0
    ExecWait '"$ExistingUninstallerCopy" /S _?=$0' $UninstallResult
    Delete $ExistingUninstallerCopy
    IntCmp $UninstallResult 0 done
    Abort "Nie udalo sie odinstalowac poprzedniej wersji $ExistingName. Kod bledu: $UninstallResult"

missingUninstaller:
    MessageBox MB_ICONEXCLAMATION|MB_OK \
        "Wykryto wpis poprzedniej instalacji $ExistingName, ale nie znaleziono pliku odinstalowania:$\r$\n$ExistingUninstaller$\r$\n$\r$\nInstalator bedzie kontynuowal i nadpisze istniejace pliki." \
        /SD IDOK

done:
FunctionEnd

Section "install"
    SetOutPath "$INSTDIR"
    File /r "${PAYLOAD}\*.*"
    File "/oname=app-icon.ico" "${ICON}"   ; ikona dla skrotow

    ; skroty (ikona aplikacji)
    CreateDirectory "$SMPROGRAMS\${APPNAME}"
    CreateShortcut  "$SMPROGRAMS\${APPNAME}\${APPNAME}.lnk" "$INSTDIR\bin\${APPNAME}.exe" "" "$INSTDIR\app-icon.ico"
    CreateShortcut  "$DESKTOP\${APPNAME}.lnk"               "$INSTDIR\bin\${APPNAME}.exe" "" "$INSTDIR\app-icon.ico"

    ; rejestr - wpis w "Dodaj/usun programy"
    WriteRegStr   HKCU "${UNINST_KEY}" "DisplayName"     "${APPNAME} ${VERSION}"
    WriteRegStr   HKCU "${UNINST_KEY}" "DisplayVersion"  "${VERSION}"
    WriteRegStr   HKCU "${UNINST_KEY}" "Publisher"       "${COMPANY}"
    WriteRegStr   HKCU "${UNINST_KEY}" "DisplayIcon"     "$INSTDIR\app-icon.ico"
    WriteRegStr   HKCU "${UNINST_KEY}" "InstallLocation" "$INSTDIR"
    WriteRegStr   HKCU "${UNINST_KEY}" "UninstallString" "$INSTDIR\uninstall.exe"
    WriteRegDWORD HKCU "${UNINST_KEY}" "NoModify" 1
    WriteRegDWORD HKCU "${UNINST_KEY}" "NoRepair" 1

    ; skojarzenie .omv (opcjonalne) - odkomentuj, jesli potrzebne
    ; WriteRegStr HKCU "Software\Classes\.omv" "" "LOS-stat.Dataset"

    WriteUninstaller "$INSTDIR\uninstall.exe"
SectionEnd

Section "uninstall"
    Delete "$SMPROGRAMS\${APPNAME}\${APPNAME}.lnk"
    RMDir  "$SMPROGRAMS\${APPNAME}"
    Delete "$DESKTOP\${APPNAME}.lnk"
    DeleteRegKey HKCU "${UNINST_KEY}"
    RMDir /r "$INSTDIR"
SectionEnd
