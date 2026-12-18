# Installs Cobblr on Windows:
#
#     irm https://github.com/SaffronG/Cobblr/releases/latest/download/install.ps1 | iex
#
# $env:COBBLR_VERSION     the release to install, such as v1.0.0 (default: the latest)
# $env:COBBLR_INSTALL_DIR where to put it (default: %LOCALAPPDATA%\Programs\Cobblr)

# In a block, so that `iex` does not change the caller's preferences.
& {
    $ErrorActionPreference = 'Stop'
    $ProgressPreference = 'SilentlyContinue' # It slows downloads in PowerShell 5.

    $releases = 'https://github.com/SaffronG/Cobblr/releases'
    $asset = 'cobblr-windows-x64.exe'
    $url = if ($env:COBBLR_VERSION) { "$releases/download/$env:COBBLR_VERSION/$asset" }
           else { "$releases/latest/download/$asset" }
    $dir = if ($env:COBBLR_INSTALL_DIR) { $env:COBBLR_INSTALL_DIR }
           else { Join-Path $env:LOCALAPPDATA 'Programs\Cobblr' }
    $exe = Join-Path $dir 'cobblr.exe'

    Write-Host "Downloading $url"
    New-Item -ItemType Directory -Force $dir | Out-Null
    # Downloaded beside the old version, which stays if this fails.
    Invoke-WebRequest $url -OutFile "$exe.new" -UseBasicParsing
    Move-Item -Force "$exe.new" $exe
    Write-Host "Installed $exe"

    # Through the registry, because [Environment] would expand any %VARIABLES%
    # already in the PATH and write them back expanded.
    $key = [Microsoft.Win32.Registry]::CurrentUser.OpenSubKey('Environment', $true)
    $path = [string]$key.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
    if (($path -split ';') -notcontains $dir) {
        $key.SetValue('Path', ($path.TrimEnd(';') + ";$dir").TrimStart(';'), 'ExpandString')
        # Setting any variable this way tells running programs about the change.
        [Environment]::SetEnvironmentVariable('COBBLR_INSTALLER', $null, 'User')
        Write-Host 'Added it to your PATH. Open a new terminal to use it.'
    }
    $key.Close()

    if (-not (Get-Command clang -ErrorAction SilentlyContinue) -and
        -not (Test-Path "$env:ProgramFiles\LLVM\bin\clang.exe")) {
        Write-Host 'Cobblr needs clang 15 or later to build programs: winget install LLVM.LLVM'
        Write-Host 'clang also needs the Visual Studio Build Tools, with the C++ workload.'
    }
}
