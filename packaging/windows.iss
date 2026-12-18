; The Windows installer, built by .github/workflows/release.yml:
;
;     iscc /DVersion=1.0.0 /DBinary=path\to\cobblr.exe packaging\windows.iss
;
; It installs for the current user, so it needs no administrator.

[Setup]
AppId=Cobblr
AppName=Cobblr
AppVersion={#Version}
AppPublisher=Cobblr
AppPublisherURL=https://github.com/SaffronG/Cobblr
DefaultDirName={localappdata}\Programs\Cobblr
PrivilegesRequired=lowest
MinVersion=10.0
ArchitecturesAllowed=x64compatible
DisableWelcomePage=yes
DisableDirPage=yes
DisableProgramGroupPage=yes
DisableReadyPage=yes
ChangesEnvironment=yes
OutputDir=..\dist
OutputBaseFilename=cobblr-windows-x64-setup
Compression=lzma2
SolidCompression=yes
WizardStyle=modern

[Files]
Source: "{#Binary}"; DestDir: "{app}"; DestName: "cobblr.exe"; Flags: ignoreversion

[Registry]
Root: HKCU; Subkey: "Environment"; ValueType: expandsz; ValueName: "Path"; ValueData: "{olddata};{app}"; Check: not OnPath

; Offered on the last page when missing. Silent installs skip them.
[Run]
Filename: "{cmd}"; Parameters: "/C winget install --exact --id LLVM.LLVM || pause"; Description: "Install clang, which Cobblr needs to build programs"; Flags: postinstall skipifsilent; Check: ClangMissing
Filename: "{cmd}"; Parameters: "/C winget install --exact --id Microsoft.VisualStudio.2022.BuildTools --override ""--passive --wait --add Microsoft.VisualStudio.Workload.VCTools --includeRecommended"" || pause"; Description: "Install the Visual Studio C++ Build Tools, which clang needs (several GB)"; Flags: postinstall skipifsilent; Check: BuildToolsMissing

[Code]
function UserPath: String;
begin
  if not RegQueryStringValue(HKCU, 'Environment', 'Path', Result) then
    Result := '';
end;

function OnPath: Boolean;
begin
  Result := Pos(';' + Lowercase(ExpandConstant('{app}')) + ';', ';' + Lowercase(UserPath) + ';') > 0;
end;

function ClangMissing: Boolean;
begin
  Result := (FileSearch('clang.exe', GetEnv('PATH')) = '')
    and not FileExists(ExpandConstant('{commonpf64}\LLVM\bin\clang.exe'));
end;

function BuildToolsMissing: Boolean;
var
  Code: Integer;
begin
  // vswhere prints the folder of an install with the C++ tools, or nothing.
  Result := not Exec(ExpandConstant('{cmd}'),
    '/C ""' + ExpandConstant('{commonpf32}') + '\Microsoft Visual Studio\Installer\vswhere.exe" -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath | findstr ."',
    '', SW_HIDE, ewWaitUntilTerminated, Code) or (Code <> 0);
end;

procedure CurUninstallStepChanged(Step: TUninstallStep);
var
  Path: String;
  At: Integer;
begin
  if Step <> usPostUninstall then
    exit;
  Path := ';' + UserPath + ';';
  At := Pos(';' + Lowercase(ExpandConstant('{app}')) + ';', Lowercase(Path));
  if At = 0 then
    exit;
  Delete(Path, At, Length(ExpandConstant(';{app}')));
  // Without the separators added above.
  RegWriteExpandStringValue(HKCU, 'Environment', 'Path', Copy(Path, 2, Length(Path) - 2));
end;
