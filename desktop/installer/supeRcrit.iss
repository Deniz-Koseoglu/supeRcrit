; Inno Setup 6 script for the supeRcrit desktop app (per-user install, no admin rights needed).
; Normally compiled by desktop/build_desktop.R, which passes the defines below:
;   ISCC /DAppVersion=0.9.0 /DStageDir=...\stage\supeRcrit /DOutputDir=... /DLauncherDir=...\desktop\launcher supeRcrit.iss

#ifndef AppVersion
  #define AppVersion "0.0.0"
#endif
#ifndef StageDir
  #error StageDir must be defined (the staged app folder made by build_desktop.R)
#endif
#ifndef OutputDir
  #define OutputDir "."
#endif
#ifndef LauncherDir
  #define LauncherDir "..\launcher"
#endif

#define AppName "supeRcrit"
#define AppPublisher "Deniz Can Koseoglu"
#define AppURL "https://github.com/Deniz-Koseoglu/supeRcrit"

[Setup]
; Keep this AppId forever: it is how new versions find (and upgrade) an existing installation.
AppId={{9707CB2A-8C0E-4873-A1C8-7F4FF02D332D}
AppName={#AppName}
AppVersion={#AppVersion}
AppVerName={#AppName} {#AppVersion}
AppPublisher={#AppPublisher}
AppPublisherURL={#AppURL}
AppSupportURL={#AppURL}/issues
AppUpdatesURL={#AppURL}
VersionInfoVersion={#AppVersion}
; Per-user install into %LOCALAPPDATA%\Programs\supeRcrit: no UAC prompt, and the app folder stays
; writable for the user (R may drop small temp files next to the app).
PrivilegesRequired=lowest
DefaultDirName={localappdata}\Programs\{#AppName}
; Fixed location (no folder page): simpler for users, and it guarantees the folder is ours alone, which the
; [InstallDelete]/[UninstallDelete] clean-up below relies on.
DisableDirPage=yes
DisableProgramGroupPage=yes
UsePreviousAppDir=yes
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
MinVersion=10.0
WizardStyle=modern
SetupIconFile={#LauncherDir}\supeRcrit.ico
UninstallDisplayIcon={app}\supeRcrit.exe
UninstallDisplayName={#AppName} {#AppVersion}
LicenseFile={#StageDir}\LICENSE.txt
OutputDir={#OutputDir}
OutputBaseFilename={#AppName}-{#AppVersion}-win64-setup
; ~700 MB of R + packages + JRE. lzma2/ultra (32 MB dictionary) needs ~0.4 GB RAM to compress and
; ~32 MB to install; ultra64 squeezes a little more but needs ~0.75 GB (x threads). One LZMA thread.
Compression=lzma2/ultra
SolidCompression=yes
LZMAUseSeparateProcess=yes
LZMANumBlockThreads=1
DiskSpanning=no
; Ask a running supeRcrit / self-test to close before files are replaced (the launcher holds these mutexes).
AppMutex=supeRcrit-desktop-launcher,supeRcrit-desktop-selftest
CloseApplications=yes
RestartApplications=no

[Languages]
Name: "english"; MessagesFile: "compiler:Default.isl"
Name: "turkish"; MessagesFile: "compiler:Languages\Turkish.isl"
Name: "russian"; MessagesFile: "compiler:Languages\Russian.isl"

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"

; Upgrades: the previous R / Java / app trees are moved aside before the new files are copied and deleted
; afterwards (see [Code]), so no stale package files survive - and a cancelled/failed upgrade puts them back.
; (Not [InstallDelete]: that deletion cannot be rolled back.)

[Files]
Source: "{#StageDir}\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs

[Icons]
Name: "{autoprograms}\{#AppName}"; Filename: "{app}\supeRcrit.exe"; WorkingDir: "{app}"; Comment: "Supercritical CO2 and subcritical water process development"
Name: "{autoprograms}\{#AppName} self-test"; Filename: "{app}\supeRcrit.exe"; Parameters: "--selftest"; WorkingDir: "{app}"; Comment: "Check that supeRcrit works on this PC"
Name: "{autodesktop}\{#AppName}"; Filename: "{app}\supeRcrit.exe"; WorkingDir: "{app}"; Tasks: desktopicon

[Run]
; Started through Explorer, i.e. as the normal user and not as a child of Setup: it then neither inherits
; Setup's process mitigations nor admin rights if someone ran the installer "as administrator".
Filename: "{win}\explorer.exe"; Parameters: """{app}\supeRcrit.exe"""; Description: "{cm:LaunchProgram,{#AppName}}"; Flags: nowait postinstall skipifsilent

[UninstallDelete]
; Our own subtrees (also any file R created inside them) - never "{app}" itself, so nothing outside the
; app's own folders can be touched - plus the launcher's runtime data (logs, port file, the app window's
; browser profile). The user's saved calculations/settings live elsewhere (R's user-data dir,
; %APPDATA%\R\data\R\supeRcrit) and are kept. The then-empty {app} folder is removed by the uninstaller.
Type: filesandordirs; Name: "{app}\R"
Type: filesandordirs; Name: "{app}\jre"
Type: filesandordirs; Name: "{app}\app"
Type: filesandordirs; Name: "{app}\R.old"
Type: filesandordirs; Name: "{app}\jre.old"
Type: filesandordirs; Name: "{app}\app.old"
Type: filesandordirs; Name: "{localappdata}\supeRcrit\desktop"
Type: dirifempty; Name: "{localappdata}\supeRcrit"

[Code]
// Upgrade safety. The previous version's R / jre / app folders are renamed to *.old just before the new
// files are copied (an instant same-drive rename), deleted once the new version is completely installed,
// and renamed back if the installation is cancelled or fails - so a broken upgrade never leaves the user
// without a working supeRcrit.
var
  SubDirs: array[0..2] of String;
  MovedAside: array[0..2] of Boolean;
  InstallDone: Boolean;

procedure CurStepChanged(CurStep: TSetupStep);
var
  i: Integer;
  D: String;
begin
  if CurStep = ssInstall then begin
    SubDirs[0] := 'R'; SubDirs[1] := 'jre'; SubDirs[2] := 'app';
    for i := 0 to 2 do begin
      D := ExpandConstant('{app}\' + SubDirs[i]);
      if DirExists(D + '.old') then DelTree(D + '.old', True, True, True);   // leftover of an interrupted run
      MovedAside[i] := False;
      if DirExists(D) then begin
        MovedAside[i] := RenameFile(D, D + '.old');
        if not MovedAside[i] then DelTree(D, True, True, True);   // cannot rename: fall back to deleting
      end;
    end;
  end else if CurStep = ssPostInstall then begin
    InstallDone := True;
    for i := 0 to 2 do
      if MovedAside[i] then DelTree(ExpandConstant('{app}\' + SubDirs[i] + '.old'), True, True, True);
  end;
end;

procedure DeinitializeSetup();
var
  i: Integer;
  D: String;
begin
  if InstallDone then Exit;
  // Cancelled or failed after the old folders were moved aside: Setup has already rolled back the new
  // files; remove any remains and restore the previous version.
  for i := 0 to 2 do
    if MovedAside[i] then begin
      D := ExpandConstant('{app}\' + SubDirs[i]);
      if DirExists(D) then DelTree(D, True, True, True);
      RenameFile(D + '.old', D);
    end;
end;
