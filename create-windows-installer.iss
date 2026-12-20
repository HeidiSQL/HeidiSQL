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

[CustomMessages]
; Own texts. Unprefixed English is the fallback for languages without a translation
; here. A prefix must name a language from [Languages], otherwise compiling fails:
; remove a language's lines when Inno Setup stops shipping it.

CleanupFiles=Remove files no longer supported from previous installations
OtherOptions=Other options:
SqlFileType=SQL script
GeneralHelp=General help
DonateIntro1={#ProgName} is free software for database workers.
DonateIntro2=Keep it alive with a donation:
DonateButton=Make a donation

Arabic.CleanupFiles=إزالة الملفات التي لم تعد مدعومة من التثبيتات السابقة
Arabic.OtherOptions=خيارات أخرى:
Arabic.SqlFileType=سكربت SQL
Arabic.GeneralHelp=مساعدة عامة
Arabic.DonateIntro1={#ProgName} برنامج حر لكل من يعمل مع قواعد البيانات.
Arabic.DonateIntro2=ادعم استمراره بتبرع:
Arabic.DonateButton=تبرّع

Armenian.CleanupFiles=Հեռացնել նախորդ տեղադրումներից այլևս չաջակցվող ֆայլերը
Armenian.OtherOptions=Այլ ընտրանքներ՝
Armenian.SqlFileType=SQL սկրիպտ
Armenian.GeneralHelp=Ընդհանուր օգնություն
Armenian.DonateIntro1={#ProgName}-ը ազատ ծրագիր է տվյալների բազաների հետ աշխատողների համար։
Armenian.DonateIntro2=Աջակցեք դրա զարգացմանը նվիրատվությամբ՝
Armenian.DonateButton=Կատարել նվիրատվություն

BrazilianPortuguese.CleanupFiles=Remover arquivos não mais suportados de instalações anteriores
BrazilianPortuguese.OtherOptions=Outras opções:
BrazilianPortuguese.SqlFileType=Script SQL
BrazilianPortuguese.GeneralHelp=Ajuda geral
BrazilianPortuguese.DonateIntro1=O {#ProgName} é um software livre para quem trabalha com bancos de dados.
BrazilianPortuguese.DonateIntro2=Mantenha-o vivo com uma doação:
BrazilianPortuguese.DonateButton=Fazer uma doação

Bulgarian.CleanupFiles=Премахване на вече неподдържаните файлове от предишни инсталации
Bulgarian.OtherOptions=Други опции:
Bulgarian.SqlFileType=SQL скрипт
Bulgarian.GeneralHelp=Обща помощ
Bulgarian.DonateIntro1={#ProgName} е свободен софтуер за работещите с бази данни.
Bulgarian.DonateIntro2=Подкрепете го с дарение:
Bulgarian.DonateButton=Направете дарение

Catalan.CleanupFiles=Elimina els fitxers d'instal·lacions anteriors que ja no són compatibles
Catalan.OtherOptions=Altres opcions:
Catalan.SqlFileType=Script SQL
Catalan.GeneralHelp=Ajuda general
Catalan.DonateIntro1={#ProgName} és programari lliure per a qui treballa amb bases de dades.
Catalan.DonateIntro2=Manteniu-lo viu amb un donatiu:
Catalan.DonateButton=Fes un donatiu

Corsican.CleanupFiles=Caccià i schedarii d'installazioni precedenti chì ùn sò più supportati
Corsican.OtherOptions=Altre ozzioni :
Corsican.SqlFileType=Script SQL
Corsican.GeneralHelp=Aiutu generale
Corsican.DonateIntro1={#ProgName} hè un prugramma liberu per quelli chì travaglianu cù e basi di dati.
Corsican.DonateIntro2=Mantenitelu vivu cù un donu :
Corsican.DonateButton=Fà un donu

Czech.CleanupFiles=Odstranit soubory z předchozích instalací, které již nejsou podporovány
Czech.OtherOptions=Další možnosti:
Czech.SqlFileType=SQL skript
Czech.GeneralHelp=Obecná nápověda
Czech.DonateIntro1={#ProgName} je svobodný software pro všechny, kdo pracují s databázemi.
Czech.DonateIntro2=Podpořte jeho další vývoj darem:
Czech.DonateButton=Přispět

Danish.CleanupFiles=Fjern filer fra tidligere installationer, som ikke længere understøttes
Danish.OtherOptions=Andre indstillinger:
Danish.SqlFileType=SQL-script
Danish.GeneralHelp=Generel hjælp
Danish.DonateIntro1={#ProgName} er fri software til alle, der arbejder med databaser.
Danish.DonateIntro2=Hold det i live med en donation:
Danish.DonateButton=Giv en donation

Dutch.CleanupFiles=Bestanden van eerdere installaties verwijderen die niet meer worden ondersteund
Dutch.OtherOptions=Overige opties:
Dutch.SqlFileType=SQL-script
Dutch.GeneralHelp=Algemene help
Dutch.DonateIntro1={#ProgName} is vrije software voor iedereen die met databases werkt.
Dutch.DonateIntro2=Houd het in leven met een donatie:
Dutch.DonateButton=Doneren

Finnish.CleanupFiles=Poista aiemmista asennuksista tiedostot, joita ei enää tueta
Finnish.OtherOptions=Muut asetukset:
Finnish.SqlFileType=SQL-skripti
Finnish.GeneralHelp=Yleinen ohje
Finnish.DonateIntro1={#ProgName} on vapaa ohjelmisto tietokantojen parissa työskenteleville.
Finnish.DonateIntro2=Pidä se hengissä lahjoituksella:
Finnish.DonateButton=Lahjoita

French.CleanupFiles=Supprimer les fichiers des installations précédentes qui ne sont plus pris en charge
French.OtherOptions=Autres options :
French.SqlFileType=Script SQL
French.GeneralHelp=Aide générale
French.DonateIntro1={#ProgName} est un logiciel libre pour tous ceux qui travaillent avec des bases de données.
French.DonateIntro2=Soutenez-le par un don :
French.DonateButton=Faire un don

German.CleanupFiles=Nicht mehr unterstützte Dateien früherer Installationen entfernen
German.OtherOptions=Weitere Optionen:
German.SqlFileType=SQL-Skript
German.GeneralHelp=Allgemeine Hilfe
German.DonateIntro1={#ProgName} ist freie Software für alle, die mit Datenbanken arbeiten.
German.DonateIntro2=Halten Sie das Projekt mit einer Spende am Leben:
German.DonateButton=Spenden

Hebrew.CleanupFiles=הסרת קבצים שאינם נתמכים עוד מהתקנות קודמות
Hebrew.OtherOptions=אפשרויות נוספות:
Hebrew.SqlFileType=סקריפט SQL
Hebrew.GeneralHelp=עזרה כללית
Hebrew.DonateIntro1={#ProgName} היא תוכנה חופשית לכל מי שעובד עם מסדי נתונים.
Hebrew.DonateIntro2=עזרו לה להמשיך להתקיים בתרומה:
Hebrew.DonateButton=תרומה

Hungarian.CleanupFiles=A korábbi telepítések már nem támogatott fájljainak eltávolítása
Hungarian.OtherOptions=Egyéb beállítások:
Hungarian.SqlFileType=SQL-szkript
Hungarian.GeneralHelp=Általános súgó
Hungarian.DonateIntro1=A {#ProgName} szabad szoftver mindazoknak, akik adatbázisokkal dolgoznak.
Hungarian.DonateIntro2=Támogassa a fennmaradását adománnyal:
Hungarian.DonateButton=Adományozás

Italian.CleanupFiles=Rimuovi i file delle installazioni precedenti non più supportati
Italian.OtherOptions=Altre opzioni:
Italian.SqlFileType=Script SQL
Italian.GeneralHelp=Guida generale
Italian.DonateIntro1={#ProgName} è software libero per chi lavora con i database.
Italian.DonateIntro2=Mantienilo in vita con una donazione:
Italian.DonateButton=Fai una donazione

Japanese.CleanupFiles=以前のインストールからサポート対象外になったファイルを削除する
Japanese.OtherOptions=その他のオプション:
Japanese.SqlFileType=SQL スクリプト
Japanese.GeneralHelp=一般的なヘルプ
Japanese.DonateIntro1={#ProgName} はデータベースを扱うすべての人のためのフリーソフトウェアです。
Japanese.DonateIntro2=寄付で開発の継続を支えてください:
Japanese.DonateButton=寄付する

Korean.CleanupFiles=이전 설치에서 더 이상 지원되지 않는 파일 제거
Korean.OtherOptions=기타 옵션:
Korean.SqlFileType=SQL 스크립트
Korean.GeneralHelp=일반 도움말
Korean.DonateIntro1={#ProgName}은 데이터베이스를 다루는 모든 사람을 위한 자유 소프트웨어입니다.
Korean.DonateIntro2=기부로 프로젝트를 지원해 주세요:
Korean.DonateButton=기부하기

Norwegian.CleanupFiles=Fjern filer fra tidligere installasjoner som ikke lenger støttes
Norwegian.OtherOptions=Andre alternativer:
Norwegian.SqlFileType=SQL-skript
Norwegian.GeneralHelp=Generell hjelp
Norwegian.DonateIntro1={#ProgName} er fri programvare for alle som jobber med databaser.
Norwegian.DonateIntro2=Hold det i live med en donasjon:
Norwegian.DonateButton=Gi en donasjon

Polish.CleanupFiles=Usuń pliki z poprzednich instalacji, które nie są już obsługiwane
Polish.OtherOptions=Inne opcje:
Polish.SqlFileType=Skrypt SQL
Polish.GeneralHelp=Pomoc ogólna
Polish.DonateIntro1={#ProgName} to wolne oprogramowanie dla wszystkich, którzy pracują z bazami danych.
Polish.DonateIntro2=Wesprzyj jego rozwój darowizną:
Polish.DonateButton=Przekaż darowiznę

Portuguese.CleanupFiles=Remover ficheiros de instalações anteriores que já não são suportados
Portuguese.OtherOptions=Outras opções:
Portuguese.SqlFileType=Script SQL
Portuguese.GeneralHelp=Ajuda geral
Portuguese.DonateIntro1=O {#ProgName} é software livre para quem trabalha com bases de dados.
Portuguese.DonateIntro2=Mantenha-o vivo com um donativo:
Portuguese.DonateButton=Fazer um donativo

Russian.CleanupFiles=Удалить больше не поддерживаемые файлы предыдущих установок
Russian.OtherOptions=Другие параметры:
Russian.SqlFileType=SQL-скрипт
Russian.GeneralHelp=Общая справка
Russian.DonateIntro1={#ProgName} — свободная программа для всех, кто работает с базами данных.
Russian.DonateIntro2=Поддержите проект пожертвованием:
Russian.DonateButton=Сделать пожертвование

Slovak.CleanupFiles=Odstrániť súbory z predchádzajúcich inštalácií, ktoré už nie sú podporované
Slovak.OtherOptions=Ďalšie možnosti:
Slovak.SqlFileType=SQL skript
Slovak.GeneralHelp=Všeobecný pomocník
Slovak.DonateIntro1={#ProgName} je slobodný softvér pre všetkých, ktorí pracujú s databázami.
Slovak.DonateIntro2=Podporte jeho ďalší vývoj darom:
Slovak.DonateButton=Prispieť

Slovenian.CleanupFiles=Odstrani datoteke prejšnjih namestitev, ki niso več podprte
Slovenian.OtherOptions=Druge možnosti:
Slovenian.SqlFileType=Skript SQL
Slovenian.GeneralHelp=Splošna pomoč
Slovenian.DonateIntro1={#ProgName} je prosto programje za vse, ki delajo s podatkovnimi zbirkami.
Slovenian.DonateIntro2=Podprite njegov razvoj z donacijo:
Slovenian.DonateButton=Doniraj

Spanish.CleanupFiles=Eliminar los archivos de instalaciones anteriores que ya no son compatibles
Spanish.OtherOptions=Otras opciones:
Spanish.SqlFileType=Script SQL
Spanish.GeneralHelp=Ayuda general
Spanish.DonateIntro1={#ProgName} es software libre para quienes trabajan con bases de datos.
Spanish.DonateIntro2=Mantenlo vivo con una donación:
Spanish.DonateButton=Hacer una donación

Swedish.CleanupFiles=Ta bort filer från tidigare installationer som inte längre stöds
Swedish.OtherOptions=Övriga alternativ:
Swedish.SqlFileType=SQL-skript
Swedish.GeneralHelp=Allmän hjälp
Swedish.DonateIntro1={#ProgName} är fri programvara för alla som arbetar med databaser.
Swedish.DonateIntro2=Håll det vid liv med en donation:
Swedish.DonateButton=Ge en donation

Tamil.CleanupFiles=முந்தைய நிறுவல்களில் இனி ஆதரிக்கப்படாத கோப்புகளை அகற்று
Tamil.OtherOptions=பிற விருப்பங்கள்:
Tamil.SqlFileType=SQL ஸ்கிரிப்ட்
Tamil.GeneralHelp=பொது உதவி
Tamil.DonateIntro1={#ProgName} என்பது தரவுத்தளங்களுடன் பணிபுரியும் அனைவருக்குமான கட்டற்ற மென்பொருள்.
Tamil.DonateIntro2=நன்கொடை அளித்து இதைத் தொடர உதவுங்கள்:
Tamil.DonateButton=நன்கொடை அளி

Thai.CleanupFiles=ลบไฟล์ที่ไม่รองรับแล้วจากการติดตั้งครั้งก่อน
Thai.OtherOptions=ตัวเลือกอื่น:
Thai.SqlFileType=สคริปต์ SQL
Thai.GeneralHelp=ความช่วยเหลือทั่วไป
Thai.DonateIntro1={#ProgName} เป็นซอฟต์แวร์เสรีสำหรับทุกคนที่ทำงานกับฐานข้อมูล
Thai.DonateIntro2=ร่วมสนับสนุนด้วยการบริจาค:
Thai.DonateButton=บริจาค

Turkish.CleanupFiles=Önceki kurulumlardan artık desteklenmeyen dosyaları kaldır
Turkish.OtherOptions=Diğer seçenekler:
Turkish.SqlFileType=SQL betiği
Turkish.GeneralHelp=Genel yardım
Turkish.DonateIntro1={#ProgName}, veritabanlarıyla çalışan herkes için özgür bir yazılımdır.
Turkish.DonateIntro2=Bağış yaparak yaşamasına destek olun:
Turkish.DonateButton=Bağış yap

Ukrainian.CleanupFiles=Видалити файли попередніх встановлень, які більше не підтримуються
Ukrainian.OtherOptions=Інші параметри:
Ukrainian.SqlFileType=SQL-скрипт
Ukrainian.GeneralHelp=Загальна довідка
Ukrainian.DonateIntro1={#ProgName} — вільна програма для всіх, хто працює з базами даних.
Ukrainian.DonateIntro2=Підтримайте проєкт пожертвою:
Ukrainian.DonateButton=Зробити пожертву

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
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"; Flags: unchecked
Name: "associatesqlfiles"; Description: "{cm:AssocFileExtension,{#ProgName},.sql}"; GroupDescription: "{cm:OtherOptions}"
Name: "cleanup_libraries"; Description: "{cm:CleanupFiles}"; GroupDescription: "{cm:OtherOptions}"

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
; Start menu shortcuts named in English before the installer was translated
Type: files; Name: "{group}\Website.lnk"; Tasks: cleanup_libraries
Type: files; Name: "{group}\General help.lnk"; Tasks: cleanup_libraries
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
Name: "{group}\{cm:ProgramOnTheWeb,{#ProgName}}"; Filename: "{#Website}"
Name: "{group}\{cm:GeneralHelp}"; Filename: "{#Website}help.php?place=startmenu"
Name: "{autodesktop}\{#ProgName}"; Filename: "{app}\{#ProgExeName}"; Tasks: desktopicon

[Registry]
; Remove the generic "SQLScriptFile" ProgID from older installations, and the
; .sql default pointing to it
Root: HKA; Subkey: "Software\Classes\SQLScriptFile"; Flags: noerror deletekey
Root: HKA; Subkey: "Software\Classes\.sql"; ValueType: none; ValueName: ""; Flags: noerror deletevalue; Check: SqlDefaultIsOld
; Own ProgID, listed in "Open with" without taking .sql away from other programs.
; Set as .sql default only if no other program has claimed it.
Root: HKA; Subkey: "Software\Classes\{#ProgName}.SQLFile"; ValueType: string; ValueName: ""; ValueData: "{cm:SqlFileType}"; Flags: noerror uninsdeletekey; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\{#ProgName}.SQLFile\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\{#ProgExeName},0"; Flags: noerror; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\{#ProgName}.SQLFile\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#ProgExeName}"" ""%1"""; Flags: noerror; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\.sql\OpenWithProgids"; ValueType: string; ValueName: "{#ProgName}.SQLFile"; ValueData: ""; Flags: noerror uninsdeletevalue; Tasks: associatesqlfiles
Root: HKA; Subkey: "Software\Classes\.sql"; ValueType: string; ValueName: ""; ValueData: "{#ProgName}.SQLFile"; Flags: noerror uninsdeletevalue; Tasks: associatesqlfiles; Check: SqlDefaultIsFree

[Run]
Filename: "{app}\{#ProgExeName}"; Description: "{cm:LaunchProgram,{#ProgName}}"; Flags: nowait postinstall skipifsilent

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
  // Translations can be longer than the English text, so wrap at the page width
  txt.Width := WizardForm.FinishedLabel.Width;
  txt.WordWrap := True;
  txt.Caption := CustomMessage('DonateIntro1') + #13#10 + CustomMessage('DonateIntro2');
  txt.Left := WizardForm.FinishedLabel.Left;
  txt.Top := WizardForm.FinishedLabel.Top + WizardForm.FinishedLabel.Height + 80;

  btn := TButton.Create(WizardForm);
  btn.Parent := WizardForm.FinishedPage;
  btn.Left := txt.Left;
  btn.Top := txt.Top + txt.Height + 10;
  btn.Width := WizardForm.Width div 2;
  btn.Height := WizardForm.CancelButton.Height + 10;
  btn.Caption := #$2665 + ' ' + CustomMessage('DonateButton');
  btn.OnClick := @DonateClick;
end;


procedure CurPageChanged(CurPageID: Integer);
begin
  if CurPageID = wpFinished then
    WizardForm.ActiveControl := btn;
end;
