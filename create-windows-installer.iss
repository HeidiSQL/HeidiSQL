; HeidiSQL setup script for Innosetup

; Set commonly used constants for preprocessor
#define ProgName "HeidiSQL"
#define ProgNameLower LowerCase(ProgName)
#define ProgExeName ProgNameLower + ".exe"
#define WebSite "https://www." + ProgNameLower + ".com/"
#define OutDir ".\out\"
#define ResourceDir ".\res\"
; Some effort to get the major.minor program version: "11.23"
#define ProgVerMajor
#define ProgVerMinor
#define ProgVerRevision
#define ProgVerBuild
#define ProgVersion GetVersionComponents(OutDir + ProgNameLower + ".exe", ProgVerMajor, ProgVerMinor, ProgVerRevision, ProgVerBuild)
#define ProgVersionStr Str(ProgVerMajor) + "." + Str(ProgVerMinor) + "." + Str(ProgVerRevision) + "." + Str(ProgVerBuild)

[Languages]
; English default messages, plus every translation shipped with Inno Setup.
; The translations are picked up by enumerating the compiler's Languages folder,
; so this list stays up to date when Inno Setup adds or removes a translation.
Name: "en"; MessagesFile: "compiler:Default.isl"
#define FindHandle
#define FindResult
#define Mask AddBackslash(CompilerPath) + "Languages\*.isl"
#sub AddLanguage
  #define FileName FindGetFileName(FindHandle)
Name: "{#Copy(FileName, 1, Pos('.isl', FileName) - 1)}"; MessagesFile: "compiler:Languages\{#FileName}"
#endsub
#for {FindHandle = FindResult = FindFirst(Mask, 0); FindResult; FindResult = FindNext(FindHandle)} AddLanguage
#if FindHandle
  #expr FindClose(FindHandle)
#endif
; Icelandic is no longer shipped with Inno Setup: since 6.4 it was demoted to
; "unofficial" (no maintainer), and since 6.7 it isn't installed at all anymore.

[Setup]
AppId={#ProgName}
AppName={#ProgName}
AppVerName={#ProgName} {#ProgVersion}
VersionInfoVersion={#ProgVersion}
; Displayed on the "Support" dialog of the Add/Remove Programs Control Panel applet:
AppVersion={#ProgVersionStr}
AppPublisher=Ansgar Becker
AppPublisherURL={#WebSite}
AppSupportURL={#WebSite}forum.php
AppUpdatesURL={#WebSite}download.php
AppContact=anse@heidisql.com
AppReadmeFile={#WebSite}help.php?place=installer
Compression=lzma2/ultra64
SolidCompression=yes
CloseApplications=yes
ShowLanguageDialog=auto
DefaultDirName={autopf}\{#ProgName}
DefaultGroupName={#ProgName}
AllowNoIcons=yes
LicenseFile=license.txt
ChangesAssociations=yes
WizardStyle=modern
WizardImageFile={#ResourceDir}installer-logo.bmp
WizardSmallImageFile={#ResourceDir}installer-small-logo.bmp
OutputDir={#OutDir}
OutputBaseFilename={#ProgName}_{#ProgVersionStr}_Setup
UninstallDisplayIcon={app}\{#ProgExeName}
SetupIconFile={#ResourceDir}heidisql.ico
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
UsePreviousAppDir=yes
DirExistsWarning=auto
PrivilegesRequired=admin
PrivilegesRequiredOverridesAllowed=commandline dialog
;SignedUninstaller=yes
;SignTool=signtool $f

[Tasks]
Name: "desktopicon"; Description: "Create a &desktop icon"; GroupDescription: "Local options:"; Flags: unchecked
Name: "associatesqlfiles"; Description: "Associate .&SQL files with {#ProgName}"; GroupDescription: "Local options:";
Name: "cleanup_libraries"; Description: "Remove files no longer supported from previous installations"; GroupDescription: "Local options:";

[Files]
Source: "{#OutDir}{#ProgNameLower}.exe"; DestDir: "{app}"; DestName: "{#ProgExeName}"; Flags: ignoreversion
Source: "license.txt"; DestDir: "{app}"; Flags: ignoreversion
Source: "LICENSE"; DestDir: "{app}"; Flags: ignoreversion
Source: "LICENSE-openssl"; DestDir: "{app}"; Flags: ignoreversion
Source: "extra\dll\plugins\*.dll"; DestDir: "{app}\plugins"; Flags: ignoreversion
; Just everything from the dll folder, including plink and some others
Source: "extra\dll\*.*"; DestDir: "{app}"; Flags: ignoreversion
; SQL function definitions
Source: "extra\ini\functions-*.ini"; DestDir: "{app}"; Flags: ignoreversion
; Translation files
Source: "extra\locale\*.mo"; DestDir: "{app}\locale"; Flags: ignoreversion

[InstallDelete]
; Outdated OpenSSL libraries from older installations, see issue #2681
Type: files; Name: "{app}\libeay32.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\ssleay32.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libcrypto-1_1-x64.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libssl-1_1-x64.dll"; Tasks: cleanup_libraries
; Obsolete MariaDB plugins: npipe is built into libmariadb, the others are server plugins or no plugin at all
Type: files; Name: "{app}\plugins\pvio_npipe.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\plugins\auth_ed25519.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\plugins\auth_gssapi.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\plugins\auth_named_pipe.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\plugins\authentication_windows_client.dll"; Tasks: cleanup_libraries
; Merged into functions-mysql.ini
Type: files; Name: "{app}\functions-mysql8.ini"; Tasks: cleanup_libraries
; Files from older v12 installations, no longer shipped or renamed
Type: files; Name: "{app}\sqlite3mc.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\fbclient.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\fbclient-4.0.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\gds32.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\gds32-14.1.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\ibclient64.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libpq.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libpq-10.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libpq-12.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libintl.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libintl-8.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libcrypto-1_1.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libssl-1_1.dll"; Tasks: cleanup_libraries
Type: files; Name: "{app}\libeay32.exe"; Tasks: cleanup_libraries
Type: files; Name: "{app}\ssleay32.exe"; Tasks: cleanup_libraries
Type: files; Name: "{app}\VC_redist.x64.exe"; Tasks: cleanup_libraries
Type: files; Name: "{app}\VC_redist.x86.exe"; Tasks: cleanup_libraries
Type: files; Name: "{app}\heidisql.exe.manifest"; Tasks: cleanup_libraries
Type: files; Name: "{app}\gpl.txt"; Tasks: cleanup_libraries
Type: files; Name: "{app}\readme.txt"; Tasks: cleanup_libraries
Type: files; Name: "{app}\function.txt"; Tasks: cleanup_libraries

[Icons]
Name: "{group}\{#ProgName}"; Filename: "{app}\{#ProgExeName}"
Name: "{group}\Website"; Filename: "{#Website}"
Name: "{group}\General help"; Filename: "{#Website}help.php?place=startmenu"
Name: "{autodesktop}\{#ProgName}"; Filename: "{app}\{#ProgExeName}"; Tasks: desktopicon

[Registry]
; Remove the generic "SQLScriptFile" ProgID from older installations, and the
; .sql default pointing to it
Root: HKA; Subkey: "Software\Classes\SQLScriptFile"; Flags: noerror deletekey
Root: HKA; Subkey: "Software\Classes\.sql"; ValueType: none; ValueName: ""; Flags: noerror deletevalue; Check: SqlDefaultIsOld
; Own ProgID, listed in "Open with" without taking .sql away from other programs.
; Set as .sql default only if no other program has claimed it.
Root: HKA; Subkey: "Software\Classes\{#ProgName}.SQLFile"; ValueType: string; ValueName: ""; ValueData: "SQL script"; Flags: noerror uninsdeletekey; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\{#ProgName}.SQLFile\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\{#ProgExeName},0"; Flags: noerror; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\{#ProgName}.SQLFile\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#ProgExeName}"" ""%1"""; Flags: noerror; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\.sql\OpenWithProgids"; ValueType: string; ValueName: "{#ProgName}.SQLFile"; ValueData: ""; Flags: noerror uninsdeletevalue; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\.sql"; ValueType: string; ValueName: ""; ValueData: "{#ProgName}.SQLFile"; Flags: noerror uninsdeletevalue; Tasks: associatesqlfiles; Check: SqlDefaultIsFree

[Run]
Filename: "{app}\{#ProgExeName}"; Description: "Launch {#ProgName}"; Flags: nowait postinstall skipifsilent

[Code]
var
  txt: TNewStaticText;
  btn: TButton;

function SqlDefault: String;
begin
  Result := '';
  RegQueryStringValue(HKA, 'Software\Classes\.sql', '', Result);
end;

function SqlDefaultIsOld: Boolean;
begin
  Result := SqlDefault = 'SQLScriptFile';
end;

function SqlDefaultIsFree: Boolean;
begin
  Result := (SqlDefault = '') or (SqlDefault = '{#ProgName}.SQLFile');
end;

procedure DonateClick(Sender: TObject);
var
  ErrorCode: Integer;
begin
  ShellExec('open', '{#WebSite}donatebutton.php?place=installer', '', '', SW_SHOWNORMAL, ewNoWait, ErrorCode);
end;

procedure InitializeWizard();
begin
  txt := TNewStaticText.Create(WizardForm);
  txt.Parent := WizardForm.FinishedPage;
  txt.Caption := '{#ProgName} is free software for database workers.'+#13#10+'Keep it alive with a donation:';
  txt.Left := WizardForm.FinishedLabel.Left;
  txt.Top := WizardForm.FinishedLabel.Top + WizardForm.FinishedLabel.Height + 80;

  btn := TButton.Create(WizardForm);
  btn.Parent := WizardForm.FinishedPage;
  btn.Left := txt.Left;
  btn.Top := txt.Top + txt.Height + 10;
  btn.Width := WizardForm.Width div 2;
  btn.Height := WizardForm.CancelButton.Height + 10;
  btn.Caption := 'Donate via Paypal';
  btn.OnClick := @DonateClick;
end;


procedure CurPageChanged(CurPageID: Integer);
begin
  if CurPageID = wpFinished then
    WizardForm.ActiveControl := btn;
end;
