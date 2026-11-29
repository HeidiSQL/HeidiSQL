unit updatecheck;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Forms, StdCtrls, IniFiles, Controls, Graphics,
  apphelpers, extra_controls, generic_types, Buttons, IpHtml;

type

  { TfrmUpdateCheck }

  TfrmUpdateCheck = class(TExtForm)
    btnCancel: TButton;
    HtmlRelease: TIpHtmlPanel;
    lblStatus: TLabel;
    btnDonate: TBitBtn;
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure HtmlReleaseHotClick(Sender: TObject);
  private
    { Private declarations }
    FCheckFileRead: Boolean;
    FUpdateAvailable: Boolean;
    FReleaseVersion: String;
    FReleaseDate: String;
    FReleaseNote: String;
    procedure Status(txt: String);
    function DownloadUrl: String;
    function InfoUrl: String;
    function FallbackHtml: String;
    procedure LoadReleaseInfo;
  public
    { Public declarations }
    procedure ReadCheckFile;
    property UpdateAvailable: Boolean read FUpdateAvailable;
  end;


implementation

uses main, dbconnection, StrUtils, fphttpclient;

{$R *.lfm}

{$I const.inc}


function HtmlColor(Color: TColor): String;
var
  RGB: TColor;
begin
  RGB := ColorToRGB(Color);
  Result := Format('#%.2x%.2x%.2x', [Red(RGB), Green(RGB), Blue(RGB)]);
end;


{**
  Set defaults
}
procedure TfrmUpdateCheck.FormCreate(Sender: TObject);
begin
  btnDonate.OnClick := MainForm.DonateClick;
  btnDonate.Visible := MainForm.HasDonated(False) = nbFalse;
  btnDonate.Caption := f_('Donate to the %s project', [APPNAME]);
  HtmlRelease.DefaultTypeFace := Screen.SystemFont.Name;
  if Screen.SystemFont.Size > 0 then
    HtmlRelease.DefaultFontSize := Screen.SystemFont.Size
  else
    HtmlRelease.DefaultFontSize := 9;
  HtmlRelease.BgColor := GetThemeColor(clWindow);
  HtmlRelease.TextColor := GetThemeColor(clWindowText);
  // Readable link color on dark and light background, same as on updatecheck-info.php
  if ThemeIsDark then
    HtmlRelease.LinkColor := $FFB46C
  else
    HtmlRelease.LinkColor := $C06000;
  HtmlRelease.VLinkColor := HtmlRelease.LinkColor;
  HtmlRelease.ALinkColor := HtmlRelease.LinkColor;
end;

{**
  Update status text
}
procedure TfrmUpdateCheck.Status(txt: String);
begin
  lblStatus.Caption := txt;
  lblStatus.Repaint;
end;


{**
  Download check file and release information
}
procedure TfrmUpdateCheck.FormShow(Sender: TObject);
begin
  Caption := f_('Check for %s updates', [APPNAME]) + ' ...';
  Screen.Cursor := crHourglass;
  try
    // The automatic check on startup has already downloaded the file
    if not FCheckFileRead then begin
      Status(_('Downloading check file')+' ...');
      ReadCheckFile;
    end;
    if FUpdateAvailable then
      Status(_('Updates available.'))
    else
      Status(f_('Your %s is up-to-date (no update available).', [APPNAME]));
  except
    // Do not popup errors, just display them in the status label
    on E:Exception do
      Status(E.Message);
  end;
  LoadReleaseInfo;
  Screen.Cursor := crDefault;
  btnCancel.TrySetFocus;
end;


{**
  Parse check file for updated version + release
}
procedure TfrmUpdateCheck.ReadCheckFile;

  // Major and minor part of a version string like "12.22" or "12.22.1.0",
  // combined into one comparable number
  function MajorMinor(Version: String): Integer;
  var
    Parts: TStringList;
  begin
    Parts := Explode('.', Version);
    Result := 0;
    if Parts.Count > 0 then
      Result := StrToIntDef(Parts[0], 0) * 10000;
    if Parts.Count > 1 then
      Result := Result + StrToIntDef(Parts[1], 0);
    Parts.Free;
  end;

var
  CheckfileDownload: THttpDownLoad;
  CheckFilename: String;
  Ini: TIniFile;
const
  INISECT_RELEASE = 'Release';
begin
  FUpdateAvailable := False;
  FReleaseVersion := '';
  FReleaseDate := '';
  FReleaseNote := '';

  // Prepare download
  CheckfileDownload := THttpDownload.Create(Self);
  CheckfileDownload.TimeOut := 5;
  CheckfileDownload.URL := APPDOMAIN+'updatecheck.php?r='+IntToStr(AppVerRevision)+'&bits='+IntToStr(GetExecutableBits)+'&os='+EncodeURLElement(GetOS.ToLower)+'&t='+EncodeURLElement(DateTimeToStr(Now));
  CheckFilename := GetTempDir + APPNAME + '_updatecheck.ini';

  try
    // Download the check file
    CheckfileDownload.SendRequest(CheckFilename);
    // Remember when we did the updatecheck to enable the automatic interval
    AppSettings.WriteString(asUpdatecheckLastrun, DateTimeToStr(Now));

    // Read [Release] section of check file
    Ini := TIniFile.Create(CheckFilename);
    if Ini.SectionExists(INISECT_RELEASE) then begin
      FReleaseVersion := Ini.ReadString(INISECT_RELEASE, 'Version', 'unknown');
      FReleaseDate := Ini.ReadString(INISECT_RELEASE, 'Date', '');
      FReleaseNote := Ini.ReadString(INISECT_RELEASE, 'Note', '');
      // Only major.minor counts, revisions are not compared
      FUpdateAvailable := MajorMinor(FReleaseVersion) > MajorMinor(AppVersion);
    end;
    Ini.Free;
  finally
    if FileExists(CheckFilename) then
      DeleteFile(CheckFilename);
    FreeAndNil(CheckfileDownload);
  end;
  FCheckFileRead := True;
end;


{**
  Load release information page into the HTML panel. Falls back to locally
  generated HTML from the check file if the page cannot be loaded.
}
procedure TfrmUpdateCheck.LoadReleaseInfo;
var
  InfoDownload: THttpDownload;
  Html: String;
begin
  Html := '';
  InfoDownload := THttpDownload.Create(Self);
  try
    try
      InfoDownload.TimeOut := 5;
      InfoDownload.URL := InfoUrl;
      Html := InfoDownload.Get(InfoDownload.URL);
      if InfoDownload.ResponseStatusCode <> 200 then
        raise Exception.CreateFmt(_('Got HTTP status %d from %s'), [InfoDownload.ResponseStatusCode, InfoDownload.URL]);
    except
      on E:Exception do begin
        MainForm.LogSQL(E.Message, lcDebug);
        Html := FallbackHtml;
      end;
    end;
  finally
    InfoDownload.Free;
  end;
  HtmlRelease.SetHtmlFromStr(Html);
end;


function TfrmUpdateCheck.InfoUrl: String;
var
  Lang: String;
begin
  Lang := AppSettings.ReadString(asAppLanguage);
  if Lang = '' then
    Lang := SysLanguage;
  Result := APPDOMAIN + 'updatecheck-info.php' +
    '?v=' + EncodeURLElement(AppVersion) +
    '&os=' + EncodeURLElement(GetOS.ToLower) +
    '&bits=' + IntToStr(GetExecutableBits) +
    '&portable=' + IfThen(AppSettings.PortableMode, '1', '0') +
    '&lang=' + EncodeURLElement(Lang) +
    '&dark=' + IfThen(ThemeIsDark, '1', '0');
end;


{**
  Release information from the check file, used while the info page is not reachable
}
function TfrmUpdateCheck.FallbackHtml: String;
var
  ReleasePackage: String;
begin
  Result := '<html><body bgcolor="' + HtmlColor(GetThemeColor(clWindow)) + '"'+
    ' text="' + HtmlColor(GetThemeColor(clWindowText)) + '"' +
    ' link="' + HtmlColor(HtmlRelease.LinkColor) + '"' +
    ' vlink="' + HtmlColor(HtmlRelease.LinkColor) + '"' +
    ' alink="' + HtmlColor(HtmlRelease.LinkColor) + '">';
  if FReleaseVersion <> '' then begin
    if AppSettings.PortableMode then
      ReleasePackage := 'portable'
    else
      ReleasePackage := {$IFDEF WINDOWS} 'installer' {$ELSE} 'package' {$ENDIF};
    Result := Result +
      '<p><b>' + HTMLSpecialChars(f_('Version %s (yours: %s)', [FReleaseVersion, AppVersion])) + '</b><br>' +
      HTMLSpecialChars(f_('Released: %s', [FReleaseDate])) + '</p>';
    if FReleaseNote <> '' then
      Result := Result + '<p>' + HTMLSpecialChars(_('Notes') + ': ' + FReleaseNote) + '</p>';
    Result := Result + '<p><a href="' + DownloadUrl + '">' +
      HTMLSpecialChars(f_('Download version %s (%s)', [FReleaseVersion, ReleasePackage])) + '</a></p>';
  end;
  Result := Result + '</body></html>';
end;


{**
  Open clicked links in the system's web browser
}
procedure TfrmUpdateCheck.HtmlReleaseHotClick(Sender: TObject);
begin
  // Decode &amp; in case IPro passes the href attribute undecoded
  if HtmlRelease.HotURL <> '' then
    ShellExec(StringReplace(HtmlRelease.HotURL, '&amp;', '&', [rfReplaceAll]));
end;


function TfrmUpdateCheck.DownloadUrl: String;
var
  DownloadParam: String;
begin
  if AppSettings.PortableMode then begin
    if GetExecutableBits = 64 then
      DownloadParam := 'download=portable-64'
    else
      DownloadParam := 'download=portable';
  end else begin
    DownloadParam := 'download=installer';
  end;
  Result := APPDOMAIN + 'download.php?' + DownloadParam +
    '&place=' + EncodeURLElement(HtmlRelease.Name) +
    '&os=' + EncodeURLElement(GetOS.ToLower);
end;


end.
