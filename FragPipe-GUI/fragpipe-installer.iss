; The build (makeReleaseInstaller) passes /DAppName=<name> from the edition in Edition.java, /DAppVersion=<version>
; from build.gradle, /DPackageDir=<the Windows package folder>, /DToolsEdition=<academic|commercial>, the edition of
; the engines the package holds (-Pedition), and the installer's folder and name (/O, /F, which override OutputDir and
; OutputBaseFilename); these defaults are for compiling by hand. (Not SourcePath, which the preprocessor always defines
; as the script's folder.)
#ifndef AppName
#define AppName "FragPipe"
#endif
#ifndef ToolsEdition
#define ToolsEdition "academic"
#endif
#ifndef AppVersion
#define AppVersion "25.0"
#endif
#define AppPublisher "Nesvizhskii Lab"
#define AppURL "https://fragpipe.nesvilab.org/"
#define AppExeName "fragpipe.exe"
#define ShortcutName AppName + " " + AppVersion
#ifndef PackageDir
#define PackageDir "build/github-release/" + AppName + "-" + AppVersion + "-windows/fragpipe-" + AppVersion
#endif
#define DefaultInstallPath "C:\" + AppName + "\" + AppName
; Four pages ([Code]) come before the installation folder. The first two inform and have only Next, as users accepted
; the University of Michigan Academic License when they registered to download FragPipe: what FragPipe is made of and
; how its parts are licensed (pointing to FRAGPIPE-COMPONENTS-AND-LICENSES.md, which [Files] installs into {app} with
; the lists of the libraries, LICENSE and license-texts/), and a reminder of who may use it under that license. Their
; texts are these files of the repository. The last two are license pages that must be accepted, of the Thermo and Bruker libraries MSFragger reads
; raw files with. Inno Setup's own license page is not used. ExtractTemporaryFile takes the first [Files] entry with a
; file's base name, so the pages' dontcopy entries stay above the wildcard, with distinct base names.
; A package of the commercial engines (ToolsEdition commercial), which come under their commercial licenses and not
; under the Academic License, has three: no reminder. Its components notice is installer\components-notice-commercial.txt,
; which must not announce the reminder; until the repository keeps one, the academic package's notice stands in for
; it, and the compiler says so.
#if ToolsEdition == "academic"
#define ComponentsNotice "installer\components-notice.txt"
#define AcademicReminder "installer\academic-reminder.txt"
#elif FileExists(AddBackslash(SourcePath) + "installer\components-notice-commercial.txt")
#define ComponentsNotice "installer\components-notice-commercial.txt"
#else
#pragma message "installer\components-notice-commercial.txt is missing: the components notice of this " + ToolsEdition + " installer announces an academic-use reminder that it does not show"
#define ComponentsNotice "installer\components-notice.txt"
#endif
; The texts of the License.doc and EULA TDF-SDK.pdf beside them, which MSFragger's zip ships for its readers of
; Thermo .raw and Bruker .d files, by their path in the package.
#define ThermoLicense "tools\engines\msfragger\ext\thermo\RawFileReader-License.txt"
#define BrukerLicense "tools\engines\msfragger\ext\bruker\EULA TDF-SDK.txt"
; TabRun.FRAGVIZ.windows(), under {app}
#define FragVizExe "tools\supporting\fragviz\windows\fragviz-windows-x86_64.exe"
; Versioned like the install dir, so uninstalling one version leaves the others' registrations alone.
#define FragVizProgId AppName + ".FragVizProject." + AppVersion
; Names the FragPipe version, so each installed version's FragViz shortcut stays distinct.
#define FragVizShortcutName "FragViz (" + ShortcutName + ")"

[Setup]
; NOTE: The value of AppId uniquely identifies this application. Do not use the same AppId value in installers for other applications.
; (To generate a new GUID, click Tools | Generate GUID inside the IDE.)
AppId={{715C6F6E-5626-4A8E-80C1-C8BF2BBB8753}}-{#AppVersion}
AppName={#AppName}
AppVersion={#AppVersion}
;AppVerName={#AppName} {#AppVersion}
AppPublisher={#AppPublisher}
AppPublisherURL={#AppURL}
AppSupportURL={#AppURL}
AppUpdatesURL={#AppURL}
DefaultDirName={#DefaultInstallPath}-{#AppVersion}
UsePreviousAppDir=no
UninstallDisplayIcon={app}\bin\{#AppExeName}
DisableProgramGroupPage=yes
DisableDirPage=no
; Remove the following line to run in administrative install mode (install for all users).
PrivilegesRequired=lowest
OutputBaseFilename={#AppName}-{#AppVersion}-installer
OutputDir=build/installer
SolidCompression=yes
WizardStyle=modern
; The FragPipe logo, as the icon of Setup (fragpipe.exe's) and at the top right of its pages, where Setup picks the
; image that fits the display scaling: 58x58 at 100%, up to 145x145 at 250%.
SetupIconFile=..\logo\fragpipe-256.ico
WizardSmallImageFile=installer\fragpipe-logo-*.bmp
ChangesAssociations=yes

[Languages]
Name: "english"; MessagesFile: "compiler:Default.isl"

[Tasks]
Name: "startmenuicon"; Description: "Create a {#AppName} Start menu shortcut"; GroupDescription: "{cm:AdditionalIcons}"
Name: "desktopicon"; Description: "Create a {#AppName} desktop shortcut"; GroupDescription: "{cm:AdditionalIcons}"
Name: "fragvizstartmenuicon"; Description: "Create a FragViz Start menu shortcut"; GroupDescription: "{cm:AdditionalIcons}"
Name: "fragvizdesktopicon"; Description: "Create a FragViz desktop shortcut"; GroupDescription: "{cm:AdditionalIcons}"
Name: "fragvizassoc"; Description: "{cm:AssocFileExtension,FragViz,.fragviz}"; GroupDescription: "File associations:"

[Files]
; The pages' files, for [Code] to extract; the wildcard below installs the license texts. First in [Files], so they
; come first in the solid archive and extracting them does not decompress the package before them.
Source: "{#ComponentsNotice}"; Flags: dontcopy
#ifdef AcademicReminder
Source: "{#AcademicReminder}"; Flags: dontcopy
#endif
Source: "{#PackageDir}\{#ThermoLicense}"; Flags: dontcopy
Source: "{#PackageDir}\{#BrukerLicense}"; Flags: dontcopy
Source: "{#PackageDir}\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs
; NOTE: Don't use "Flags: ignoreversion" on any shared system files

[Icons]
Name: "{autoprograms}\{#ShortcutName}"; Filename: "{app}\bin\{#AppExeName}"; Tasks: startmenuicon
Name: "{autodesktop}\{#ShortcutName}"; Filename: "{app}\bin\{#AppExeName}"; Tasks: desktopicon
Name: "{autoprograms}\{#FragVizShortcutName}"; Filename: "{app}\{#FragVizExe}"; Tasks: fragvizstartmenuicon
Name: "{autodesktop}\{#FragVizShortcutName}"; Filename: "{app}\{#FragVizExe}"; Tasks: fragvizdesktopicon

[Registry]
; HKA is HKCU in this non-administrative install mode. The extension's default names this version's ProgID, which
; Explorer opens it with unless the user has picked another app for .fragviz ("Open with" > "Always"). No
; OpenWithProgids entry: with another version's ProgID listed there too, Explorer asks which app to use instead.
Root: HKA; Subkey: "Software\Classes\.fragviz"; ValueType: string; ValueName: ""; ValueData: "{#FragVizProgId}"; Flags: uninsdeletekeyifempty; Tasks: fragvizassoc
Root: HKA; Subkey: "Software\Classes\{#FragVizProgId}"; ValueType: string; ValueName: ""; ValueData: "FragViz project"; Flags: uninsdeletekey; Tasks: fragvizassoc
Root: HKA; Subkey: "Software\Classes\{#FragVizProgId}\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: "{app}\{#FragVizExe},0"; Tasks: fragvizassoc
Root: HKA; Subkey: "Software\Classes\{#FragVizProgId}\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#FragVizExe}"" ""%1"""; Tasks: fragvizassoc

[UninstallDelete]
Type: filesandordirs; Name: "{app}"

[Run]
Filename: "{app}\bin\{#AppExeName}"; Description: "{cm:LaunchProgram,{#StringChange(AppName, '&', '&&')}}"; Flags: nowait postinstall skipifsilent

[Code]
// The pages are memo pages, one after the other. A license page has copies of the two radio buttons of Inno Setup's
// own license page, which this installer does not show; as there, "I do not accept" starts checked and Next is
// enabled only while "I accept" is.
var
  LicenseAcceptedRadios: array of TNewRadioButton;
  LastPageID: Integer;

// A radio button's Tag is the index of its page in LicenseAcceptedRadios.
procedure LicenseRadioClick(Sender: TObject);
begin
  WizardForm.NextButton.Enabled := LicenseAcceptedRadios[TComponent(Sender).Tag].Checked;
end;

// Inno Setup enables Next on every page change, Back included, before a page's OnActivate.
procedure LicensePageActivate(Sender: TWizardPage);
begin
  WizardForm.NextButton.Enabled := LicenseAcceptedRadios[Sender.Tag].Checked;
end;

// A silent install skips the pages, as it does Inno Setup's own; a license page left with Next disabled would abort it.
function PageShouldSkip(Sender: TWizardPage): Boolean;
begin
  Result := WizardSilent;
end;

function CloneLicenseRadio(Page: TWizardPage; Source: TNewRadioButton): TNewRadioButton;
begin
  Result := TNewRadioButton.Create(WizardForm);
  Result.Parent := Page.Surface;
  Result.Caption := Source.Caption;
  Result.Left := Source.Left;
  Result.Top := Source.Top;
  Result.Width := Source.Width;
  Result.Height := Source.Height;
  Result.Anchors := Source.Anchors;
  Result.Tag := Page.Tag;
  Result.OnClick := @LicenseRadioClick;
end;

// The lines of the file at Path, which [Files] holds with Flags: dontcopy. LoadStringsFromFile reads it as UTF-8 (with
// or without a BOM, LF or CRLF), or else in the system code page.
function ReadSetupFile(const Path: String): TArrayOfString;
var
  FileName: String;
begin
  FileName := ExtractFileName(Path);
  ExtractTemporaryFile(FileName);
  if not LoadStringsFromFile(ExpandConstant('{tmp}\' + FileName), Result) then
    RaiseException('Setup could not read ' + FileName + '.');
end;

// S as RTF: its RTF characters escaped, the characters outside ASCII as \u, and the text between two ** in bold.
function RtfText(const S: String): String;
var
  I, Code: Integer;
  Bold: Boolean;
begin
  Result := '';
  Bold := False;
  I := 1;
  while I <= Length(S) do begin
    if Copy(S, I, 2) = '**' then begin
      Bold := not Bold;
      if Bold then Result := Result + '\b ' else Result := Result + '\b0 ';
      I := I + 2;
    end else begin
      Code := Ord(S[I]);
      if (S[I] = '\') or (S[I] = '{') or (S[I] = '}') then
        Result := Result + '\' + S[I]
      else if Code > 127 then begin
        if Code > 32767 then Code := Code - 65536;
        Result := Result + '\u' + IntToStr(Code) + '?';
      end else
        Result := Result + S[I];
      I := I + 1;
    end;
  end;
end;

// Adds a page after the last one that informs and has only Next, showing the file at Path: its paragraphs, which
// blank lines part (the lines of one are joined, and the page wraps them), with the text between two ** in bold. No
// line above the text ("When you are ready to continue with Setup, click Next." on Inno Setup's information pages),
// so the text starts at the top.
procedure AddInfoPage(const Caption, Path: String);
var
  Lines: TArrayOfString;
  Paragraph, Rtf: String;
  I, Paragraphs: Integer;
  Page: TOutputMsgMemoWizardPage;
begin
  Lines := ReadSetupFile(Path);
  Paragraphs := 0;
  Rtf := '{\rtf1\ansi\deff0{\fonttbl{\f0 ' + WizardForm.Font.Name + ';}}\f0\fs'
    + IntToStr(WizardForm.Font.Size * 2) + ' ';
  Paragraph := '';
  for I := 0 to GetArrayLength(Lines) do begin
    if (I < GetArrayLength(Lines)) and (Trim(Lines[I]) <> '') then begin
      if Paragraph <> '' then Paragraph := Paragraph + ' ';
      Paragraph := Paragraph + Trim(Lines[I]);
    end else if Paragraph <> '' then begin
      if Paragraphs > 0 then Rtf := Rtf + '\par\par ';
      Rtf := Rtf + RtfText(Paragraph);
      Paragraphs := Paragraphs + 1;
      Paragraph := '';
    end;
  end;
  Rtf := Rtf + '}';

  Page := CreateOutputMsgMemoPage(LastPageID, Caption, SetupMessage(msgInfoBeforeLabel), '', '');
  Page.OnShouldSkipPage := @PageShouldSkip;
  Page.RichEditViewer.UseRichEdit := True;
  Page.RichEditViewer.RTFText := Rtf;
  LastPageID := Page.ID;
end;

// Adds a license page after the last one, showing the file of the package at PackagePath. The memo gets it as a
// String, as CreateOutputMsgMemoPage takes its text as an AnsiString, which loses the characters outside the system
// code page.
procedure AddLicensePage(const Caption, SubCaption, PackagePath: String);
var
  Text: String;
  Lines: TArrayOfString;
  I: Integer;
  Page: TOutputMsgMemoWizardPage;
  NotAccepted: TNewRadioButton;
begin
  Lines := ReadSetupFile(PackagePath);
  Text := '';
  for I := 0 to GetArrayLength(Lines) - 1 do
    Text := Text + Lines[I] + #13#10;

  Page := CreateOutputMsgMemoPage(LastPageID, Caption, SetupMessage(msgLicenseLabel), SubCaption, '');
  Page.Tag := GetArrayLength(LicenseAcceptedRadios);
  Page.OnActivate := @LicensePageActivate;
  Page.OnShouldSkipPage := @PageShouldSkip;
  // The memo ends where the one on Inno Setup's page does, above the radio buttons.
  Page.RichEditViewer.Height := WizardForm.LicenseMemo.Top + WizardForm.LicenseMemo.Height - Page.RichEditViewer.Top;
  Page.RichEditViewer.Lines.Text := Text;

  SetArrayLength(LicenseAcceptedRadios, Page.Tag + 1);
  LicenseAcceptedRadios[Page.Tag] := CloneLicenseRadio(Page, WizardForm.LicenseAcceptedRadio);
  NotAccepted := CloneLicenseRadio(Page, WizardForm.LicenseNotAcceptedRadio);
  NotAccepted.Checked := True;
  LastPageID := Page.ID;
end;

procedure InitializeWizard;
begin
  LastPageID := wpLicense;
  AddInfoPage('FragPipe Components and Licenses', '{#ComponentsNotice}');
#ifdef AcademicReminder
  AddInfoPage('Academic Use Reminder', '{#AcademicReminder}');
#endif
  AddLicensePage('Thermo Fisher Scientific RawFileReader License',
    'FragPipe uses Thermo Fisher Scientific RawFileReader to read Thermo RAW data files. You must accept the'
      + ' following license agreement before continuing with the installation.',
    '{#ThermoLicense}');
  AddLicensePage('Bruker TDF-SDK License',
    'FragPipe uses the Bruker TDF-SDK to read Bruker timsTOF data files. You must accept the following license'
      + ' agreement before continuing with the installation.',
    '{#BrukerLicense}');
end;

// The extension's default stays with a version installed after this one; clear it only if it still names this
// version, before the [Registry] entries are removed, so an emptied .fragviz key goes with them.
procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
var
  ProgId: String;
begin
  if (CurUninstallStep = usUninstall)
      and RegQueryStringValue(HKA, 'Software\Classes\.fragviz', '', ProgId)
      and (ProgId = '{#FragVizProgId}') then
    RegDeleteValue(HKA, 'Software\Classes\.fragviz', '');
end;
