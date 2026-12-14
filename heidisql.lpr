program heidisql;

{$mode delphi}{$H+}

uses
  {$IFDEF UNIX} cthreads, {$ENDIF}
  {$IFDEF DARWIN} iosxlocale, {$ENDIF}
  Interfaces, // this includes the LCL widgetset
  {$IFDEF WINDOWS} uMetaDarkStyle, uDarkStyleParams, uDarkStyleSchemes, {$ENDIF}
  SysUtils, Classes, Dialogs,
  Forms, printer4lazarus, datetimectrls, LCLTranslator, Translations,
  { you can add units after this }
  main, apphelpers, dbconnection, generic_types, crashdialog, FileInfo, loginform
  {$if defined(LINUX) and (defined(LCLQt5) or defined(LCLQt6))}
  , platformtheme
  {$endif};

{$R *.res}

// Subsystem version 6.0 like Delphi, otherwise Windows treats the exe as pre-Vista app, with legacy window frame metrics
{$IFDEF WINDOWS}
{$SETPEOSVERSION 6.0}
{$SETPESUBSYSVERSION 6.0}
{$ENDIF}
// FPC writes no DllCharacteristics by default: enable ASLR (relocations come from -WB -WR), DEP and high entropy ASLR
{$IFDEF WIN64}
{$SETPEOPTFLAGS $0160}
{$ENDIF}

// Export the callback from unit loginform, so that libmysqlclient's "dialog"
// authentication plugin can find it in the executable's export table.
// FPC only allows exports in the main program, not in units, and not on macOS
// (Mach-O does not support an exports section in the main executable).
{$IFNDEF DARWIN}
exports
  mysql_authentication_dialog_ask;
{$ENDIF}

var
  AppLanguage: String;
  WasDarkMode, IsDarkMode, FirstRun: Boolean;
  VI: TVersionInfo;
begin
  // Detect version of the executable file, early so that crash reports can use it.
  // Create is intentionally outside the try block: an exception there (e.g. out of
  // memory) must not be swallowed by the except below.
  VI := TVersionInfo.Create;
  try
    // Load can fail on exotic executables; treat that as "no version info"
    VI.Load(HINSTANCE);
    AppVerRevision := VI.FixedInfo.FileVersion[3];
    AppVersion := Format('%d.%d.%d.%d', [VI.FixedInfo.FileVersion[0], VI.FixedInfo.FileVersion[1], VI.FixedInfo.FileVersion[2], VI.FixedInfo.FileVersion[3]]);
  except
    // keep the defaults initialized in apphelpers
  end;
  VI.Free;

  PostponedLogLines := TStringList.Create;
  Application.{%H-}MainFormOnTaskBar := True; // hide warning: Symbol "MainFormOnTaskBar" is not portable

  // Use MySQL standard format for date/time variables: YYYY-MM-DD HH:MM:SS
  // Be aware that Delphi internally converts the slashes in ShortDateFormat to the DateSeparator
  Application.{%H-}UpdateFormatSettings := False;
  DefaultFormatSettings.DateSeparator := '-';
  DefaultFormatSettings.TimeSeparator := ':';
  DefaultFormatSettings.ShortDateFormat := 'yyyy/mm/dd';
  DefaultFormatSettings.LongTimeFormat := 'hh:nn:ss';

  // Issue #2189 and #2325:
  // Auto-replace French and Russian non-breaking white space, broken through the Char type
  // DefaultFormatSettings.ThousandSeparator:= #160;
  if DefaultFormatSettings.ThousandSeparator in [#226, #160] then
    DefaultFormatSettings.ThousandSeparator := ' ';

  // Issue #2366:
  // https://wiki.freepascal.org/Locale_settings_for_macOS
  // On macOS, initializing locale settings through iosxlocale mostly does not work, so we do it hardcoded here:
  if DefaultFormatSettings.DecimalSeparator = #0 then
    DefaultFormatSettings.DecimalSeparator  := '.';
  if DefaultFormatSettings.ThousandSeparator = #0 then
    DefaultFormatSettings.ThousandSeparator := ' ';

  AppSettings := TAppSettings.Create;

  AppLanguage := AppSettings.ReadString(asAppLanguage);
  // SysLanguage may be zh_CN, while we don't offer such a language, but anyway, this is just the current system language:
  SysLanguage := GetLanguageID.LanguageCode;
  LCLTranslator.SetDefaultLang(AppLanguage, '', GetApplicationName);
  InitMoFile(AppLanguage);

  RequireDerivedFormResource:=True;
  Application.Scaled:=True;

  // Prevent a second application instance, unless the user allows multiple
  // ones in the preferences. Simple check for another process with our name.
  // Application.Scaled etc. must be set before Initialize, which the dialog
  // below needs, and which would otherwise run with their default values.
  if (not AppSettings.ReadBool(asAllowMultipleInstances)) and CheckForSecondInstance then begin
    // Inform the user with a short-lived dialog, then quit
    Application.Initialize;
    InformAboutSecondInstance;
    AppSettings.Free;
    Halt;
  end;

  AppColorSchemes := TAppColorSchemes.Create(True);
  {$IFDEF WINDOWS}
  PreferredAppMode := pamAllowDark;
  case AppSettings.ReadInt(asThemeMode) of
    // 0: dark mode based on Windows setting
    0: if AppSettings.IsWindowsDarkApps then PreferredAppMode := pamForceDark;
    // 1: light, no change required, leave pamAllowDark
    2: PreferredAppMode := pamForceDark;
  end;
  if PreferredAppMode = pamForceDark then
    uMetaDarkStyle.ApplyMetaDarkStyle(DefaultDark);
  {$ENDIF}
  // Switch synedit and grid colors to dark mode and vice versa.
  // On a fresh installation, no setting was stored yet, so apply the scheme
  // matching the current theme once instead of keeping SynEdit's defaults.
  // Note: a false asCurrentThemeIsDark is never stored, as WriteBool skips
  // default values, so the flag alone cannot detect the first run.
  FirstRun := AppSettings.IsEmptyKey;
  WasDarkMode := AppSettings.ReadBool(asCurrentThemeIsDark);
  IsDarkMode := ThemeIsDark;
  if IsDarkMode and (FirstRun or (not WasDarkMode)) then
    AppColorSchemes.ApplyDark
  else if (not IsDarkMode) and (FirstRun or WasDarkMode) then
    AppColorSchemes.ApplyLight;
  AppSettings.WriteBool(asCurrentThemeIsDark, IsDarkMode);

  Application.Initialize;

  {$if defined(LINUX) and (defined(LCLQt5) or defined(LCLQt6))}
  // Let LCL install its Qt event hook before replacing the application palette.
  ApplyPlatformTheme(AppSettings.ReadInt(asThemeMode));
  {$endif}

  // Set the crash dialog handler before creating the main form, so that exceptions
  // in TMainForm.FormCreate are caught as well (Application.MainForm is still nil then)
  Application.OnException := TfrmCrashDialog.ShowCrashDialog;
  Application.CreateForm(TMainForm, MainForm);
  MainForm.AfterFormCreate;
  Application.OnDeactivate := MainForm.ApplicationDeActivate;
  Application.OnIdle := MainForm.ApplicationIdle;
  Application.OnShortcut := MainForm.ApplicationShortCut;
  Application.OnShowHint := MainForm.ApplicationShowHint;
  Application.Run;
end.

