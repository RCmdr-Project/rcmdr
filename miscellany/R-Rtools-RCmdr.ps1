# ==============================================================================
# Script Name: Install-R-Rtools-RCommander.ps1
# Description: Downloads and silently installs R, Rtools, and R-Commander (rcmdr).
# Option to auto-start Rcmdr via Rprofile.site is included.
# Requires: Administrator privileges
# Generated with Geminis AI
# ==============================================================================

# Ensure the script runs with elevated privileges (Administrator)
$currentPrincipal = [Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()
$isAdministrator = $currentPrincipal.IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)

if (-not $isAdministrator) {
    Write-Host "Elevating permissions to Administrator..." -ForegroundColor Yellow
    Start-Process powershell.exe -ArgumentList "-NoProfile -ExecutionPolicy Bypass -File `"$PSCommandPath`"" -Verb RunAs
    Exit
}

# Set error action preference to stop on major errors
$ErrorActionPreference = "Stop"

# Force PowerShell to use TLS 1.2 for secure connections
[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12

# Define temporary destinations
$tempDir = [System.IO.Path]::GetTempPath()
$rInstallerPath = Join-Path $tempDir "R_installer.exe"
$rtoolsInstallerPath = Join-Path $tempDir "Rtools_installer.exe"

try {
    # --------------------------------------------------------------------------
    # Step 1: Download and Install R
    # --------------------------------------------------------------------------
    Write-Host "[1/6] Fetching R download link..." -ForegroundColor Cyan
    
    $rBaseUrl = "https://cran.r-project.org/bin/windows/base/"
    $rPageContent = (Invoke-WebRequest -Uri $rBaseUrl -UseBasicParsing).Content

    # Regex search for the installer executable pattern (e.g., R-4.4.2-win.exe)
    if ($rPageContent -match 'href="(R-[0-9\.]+-win\.exe)"') {
        $rExeName = $Matches[1]
        $rDirectUrl = $rBaseUrl + $rExeName
    } else {
        throw "Could not parse R installer URL from CRAN base page."
    }

    Write-Host "Downloading R from: $rDirectUrl" -ForegroundColor Gray
    Invoke-WebRequest -Uri $rDirectUrl -OutFile $rInstallerPath -UseBasicParsing

    Write-Host "[2/6] Installing R silently..." -ForegroundColor Cyan
    Start-Process -FilePath $rInstallerPath -ArgumentList "/SILENT" -Wait

    # --------------------------------------------------------------------------
    # Step 2: Download and Install Rtools with Progress Indicator
    # --------------------------------------------------------------------------
    Write-Host "`n------------------------------------------------------------------" -ForegroundColor Yellow
    Write-Host "WARNING: Rtools is a large package (~500MB) and its installation" -ForegroundColor Yellow
    Write-Host "can take a significant amount of time depending on your system." -ForegroundColor Yellow
    Write-Host "Please be patient while Rtools downloads and installs..." -ForegroundColor Yellow
    Write-Host "------------------------------------------------------------------`n" -ForegroundColor Yellow

    Write-Host "[3/6] Fetching Rtools download link..." -ForegroundColor Cyan
    
    $rtoolsMainUrl = "https://cran.r-project.org/bin/windows/Rtools/"
    $rtoolsPageContent = (Invoke-WebRequest -Uri $rtoolsMainUrl -UseBasicParsing).Content

    # Look for subdirectories or direct links matching rtools pattern
    if ($rtoolsPageContent -match 'href="(rtools[0-9]+[^"]*)"') {
        $rtoolsTarget = $Matches[1]
        if ($rtoolsTarget -like "*.exe") {
            $rtoolsDirectUrl = $rtoolsMainUrl + $rtoolsTarget
        } else {
            # Target is a folder/page (e.g., rtools44/), fetch inner page for .exe
            $rtoolsSubUrl = $rtoolsMainUrl + $rtoolsTarget.TrimStart('/')
            $rtoolsSubContent = (Invoke-WebRequest -Uri $rtoolsSubUrl -UseBasicParsing).Content
            
            if ($rtoolsSubContent -match 'href="([^"]+rtools[0-9\.\-]+\.exe)"') {
                $exeRelative = $Matches[1]
                if ($exeRelative.StartsWith("http")) {
                    $rtoolsDirectUrl = $exeRelative
                } else {
                    $rtoolsDirectUrl = $rtoolsSubUrl.Substring(0, $rtoolsSubUrl.LastIndexOf('/') + 1) + $exeRelative.TrimStart('/')
                }
            } else {
                throw "Could not find .exe installer link inside Rtools subdirectory."
            }
        }
    } else {
        throw "Could not parse Rtools directory from CRAN."
    }

    Write-Host "Downloading Rtools from: $rtoolsDirectUrl" -ForegroundColor Gray
    Invoke-WebRequest -Uri $rtoolsDirectUrl -OutFile $rtoolsInstallerPath -UseBasicParsing

    Write-Host "[4/6] Installing Rtools silently..." -ForegroundColor Cyan
    
    # Launch Rtools installation process asynchronously to track progress
    $process = Start-Process -FilePath $rtoolsInstallerPath -ArgumentList "/VERYSILENT /NORESTART" -PassThru

    # Display progress indicator while the installer process is running
    $secondsElapsed = 0
    while (-not $process.HasExited) {
        $secondsElapsed += 2
        Write-Progress -Activity "Installing Rtools" -Status "Installation in progress... ($secondsElapsed seconds elapsed)" -PercentComplete -1
        Start-Sleep -Seconds 2
    }
    
    # Complete progress bar once finished
    Write-Progress -Activity "Installing Rtools" -Status "Completed" -Completed
    Write-Host "Rtools installation completed." -ForegroundColor Green

    # --------------------------------------------------------------------------
    # Step 3: Install R-Commander (rcmdr) package
    # --------------------------------------------------------------------------
    Write-Host "[5/6] Locating R script executable..." -ForegroundColor Cyan
    
    $rProgFiles = Join-Path $env:ProgramFiles "R"
    $rscriptPath = Get-ChildItem -Path $rProgFiles -Filter "Rscript.exe" -Recurse -ErrorAction SilentlyContinue | Select-Object -First 1 -ExpandProperty FullName

    if (-not $rscriptPath) {
        throw "Could not locate Rscript.exe in $rProgFiles. R installation may have failed."
    }

    Write-Host "[6/6] Installing R Commander package ('Rcmdr') and dependencies..." -ForegroundColor Cyan
    $rCommand = "install.packages('Rcmdr', repos='https://cloud.r-project.org/', dependencies=TRUE)"
    
    Start-Process -FilePath $rscriptPath -ArgumentList "-e `"$rCommand`"" -Wait

    Write-Host "`n[SUCCESS] R, Rtools, and R-Commander have been successfully installed!" -ForegroundColor Green

    # --------------------------------------------------------------------------
    # Step 4: Configure R Commander to auto-start on R launch (Optional)
    # --------------------------------------------------------------------------
    Write-Host "`n------------------------------------------------------------------" -ForegroundColor Cyan
    $autoStartResponse = Read-Host "Do you want R-Commander to launch automatically every time R starts? (Y/N)"

    if ($autoStartResponse -match '^[YySs]') {
        # Locate Rprofile.site in Program Files\R\R-X.X.X\etc\
        $rProfilePath = Get-ChildItem -Path $rProgFiles -Filter "Rprofile.site" -Recurse -ErrorAction SilentlyContinue | Select-Object -First 1 -ExpandProperty FullName

        if ($rProfilePath -and (Test-Path $rProfilePath)) {
            Write-Host "Configuring automatic startup in: $rProfilePath" -ForegroundColor Gray
            
            # Check if line is already present to avoid duplicate entries
            $existingContent = Get-Content -Path $rProfilePath -Raw
            if ($existingContent -notmatch 'library\("Rcmdr"\)') {
                Add-Content -Path $rProfilePath -Value "`nlibrary(`"Rcmdr`")"
                Write-Host "R-Commander configured to auto-start successfully!" -ForegroundColor Green
            } else {
                Write-Host "R-Commander auto-start entry already exists in Rprofile.site." -ForegroundColor Yellow
            }
        } else {
            Write-Host "[WARNING] Could not locate Rprofile.site file to append startup command." -ForegroundColor Yellow
        }
    } else {
        Write-Host "Skipped auto-start configuration." -ForegroundColor Gray
    }

} catch {
    Write-Host "`n[ERROR] An error occurred during execution:" -ForegroundColor Red
    Write-Host $_.Exception.Message -ForegroundColor Red
} finally {
    # Clean up downloaded setup files
    if (Test-Path $rInstallerPath) { Remove-Item $rInstallerPath -Force -ErrorAction SilentlyContinue }
    if (Test-Path $rtoolsInstallerPath) { Remove-Item $rtoolsInstallerPath -Force -ErrorAction SilentlyContinue }
}

# ------------------------------------------------------------------------------
# User confirmation before closing
# ------------------------------------------------------------------------------
Write-Host "`n=================================================================="
Read-Host -Prompt "Script execution finished. Press ENTER to exit"