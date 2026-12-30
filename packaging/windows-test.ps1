# Runs the packaged Hermit on a Windows build machine against a stand-in model:
# it must start, send a message, save it encrypted, and open again afterwards.
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Windows.Forms, System.Drawing

$exe = (Resolve-Path 'dist/Hermit/hermit.exe').Path
$shots = (New-Item -ItemType Directory -Force 'dist/screenshots').FullName
$log = Join-Path (Resolve-Path 'dist').Path 'requests.log'
$data = Join-Path $env:APPDATA 'hermit'
$standin = Start-Process python -ArgumentList 'packaging/windows-standin.py', $log -PassThru -WindowStyle Hidden
# Nothing on the PATH but Windows itself, so only what the package carries is found.
$env:PATH = "$env:SystemRoot\System32;$env:SystemRoot"
Remove-Item Env:XDG_DATA_DIRS, Env:PKG_CONFIG_PATH -ErrorAction SilentlyContinue

Add-Type -Namespace Win -Name Api -MemberDefinition @'
[DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr window);
[DllImport("user32.dll")] public static extern IntPtr GetForegroundWindow();
[DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr window, out RECT rect);
public struct RECT { public int Left, Top, Right, Bottom; }
'@

function Fail($why) { Write-Host "::error::$why"; throw $why }

# What can be seen of the app, for the build log
function Describe($app, $moment) {
    $app.Refresh()
    $rect = New-Object Win.Api+RECT
    $null = [Win.Api]::GetWindowRect($app.MainWindowHandle, [ref]$rect)
    $front = [Win.Api]::GetForegroundWindow()
    Write-Host "[$moment] title='$($app.MainWindowTitle)' size=$($rect.Right - $rect.Left)x$($rect.Bottom - $rect.Top) in-front=$($front -eq $app.MainWindowHandle)"
    Write-Host "[$moment] files: $((Get-ChildItem $data -Recurse -File -ErrorAction SilentlyContinue | ForEach-Object Name) -join ', ')"
    Write-Host "[$moment] stand-in saw: $((Get-Content $log -ErrorAction SilentlyContinue | ForEach-Object { $_.Substring(0, [Math]::Min(80, $_.Length)) }) -join ' | ')"
    Get-Content "$shots/stderr.txt" -ErrorAction SilentlyContinue | Select-Object -First 20 | ForEach-Object { Write-Host "[$moment] stderr: $_" }
}

function Shot($name) {
    $area = [System.Windows.Forms.SystemInformation]::VirtualScreen
    $image = New-Object System.Drawing.Bitmap $area.Width, $area.Height
    $graphics = [System.Drawing.Graphics]::FromImage($image)
    $graphics.CopyFromScreen($area.Location, [System.Drawing.Point]::Empty, $area.Size)
    $image.Save((Join-Path $shots "$name.png"))
    $graphics.Dispose(); $image.Dispose()
}

function Send-Message($text, $name) {
    $app = Start-Process $exe -PassThru -RedirectStandardError "$shots/stderr.txt"
    Start-Sleep 20
    if ($app.HasExited) { Fail "Hermit exited at start with code $($app.ExitCode)" }
    $shell = New-Object -ComObject WScript.Shell
    $null = $shell.AppActivate($app.Id)
    $null = [Win.Api]::SetForegroundWindow($app.MainWindowHandle)
    Start-Sleep 2
    Describe $app "$name, before typing"
    [System.Windows.Forms.SendKeys]::SendWait("$text{ENTER}")
    Start-Sleep 8
    Describe $app "$name, after typing"
    Shot $name
    $others = Get-NetTCPConnection -OwningProcess $app.Id -ErrorAction SilentlyContinue |
        Where-Object { $_.RemoteAddress -notin '127.0.0.1', '0.0.0.0', '::1', '::' }
    if ($others) { Fail "Hermit connected to $($others.RemoteAddress -join ', ')" }
    $null = $app.CloseMainWindow()
    if (-not $app.WaitForExit(10000)) { $app.Kill(); Fail 'Hermit did not close' }
    if (-not (Test-Path $log) -or -not (Select-String -Path $log -SimpleMatch $text -Quiet)) {
        Fail "The stand-in model never received '$text'"
    }
}

try {
    Send-Message 'first message' 'first-run'
    if (-not (cmdkey /list | Select-String 'io.github.tdfb.Hermit')) { Fail 'No key in Credential Manager' }
    Send-Message 'second message' 'second-run'
    $chats = @(Get-ChildItem (Join-Path $data 'chats') -Filter '*.chat')
    if ($chats.Count -ne 2) { Fail "Expected 2 saved chats, found $($chats.Count)" }
    if ($chats | Select-String -SimpleMatch 'message') { Fail 'A saved chat is readable' }
    Write-Host 'Passed: started, sent, saved encrypted, reopened.'
} finally {
    Stop-Process -Id $standin.Id -ErrorAction SilentlyContinue
}
