# TeeGrid regression tests

Run from the samples repository in PowerShell 7 on Windows. Use a Delphi installation with the Win32 compiler, VCL, FireMonkey, DataSnap and FireDAC. Set BDS through the RAD Studio command prompt or pass -DelphiRoot. Point -GridSource at the full TeeGrid source directory containing Tee.GridData.DB.pas, VCL and FMX.

## Dataset tests

```powershell
$grid = 'C:\Root\TeeBI_VCL\Sources\Grid'
$delphi = 'C:\Program Files (x86)\Embarcadero\Studio\37.0'
.\Tests\RunTests.ps1 -GridSource $grid -DelphiRoot $delphi
```

DataSetRowTests.dpr runs without user input. By default it uses VCL and TClientDataSet. The runner builds four executables using TEST_FMX for FireMonkey and TEST_FIREDAC for TFDMemTable. Each runs Automatic, All and Partial. The tests check row contents, selection, dataset state and cursor after Insert, Append, edits, Post, Cancel, disabling and enabling controls, and inserting into an empty dataset. An underscore represents a blank cell in failure messages.

## Include the demos

The following example uses local source trees. Adjust the paths and match the TeeChart library version to your compiler.

```powershell
$chart = 'C:\Root\TeeChartVCL\sources9'
$bi = 'C:\GitHub\BI'
$options = @{
    GridSource = $grid
    DelphiRoot = $delphi
    ExtraPath = "$chart\Compiled\Delphi37.win32\Lib;$bi\sources;$bi\sources\vcl"
    ResourcePath = "$chart\VCL"
    BISamples = "$bi\sampledata"
    Demos = $true
}
.\Tests\RunTests.ps1 @options
```

-Demos discovers Delphi projects under demos/VCL and demos/VirtualData. Each demo accepts --autorun, -autorun or /autorun. Without a switch the demo runs interactively. Automatic mode creates and shows the main form, processes messages, checks every TeeGrid on the form for columns and rows, reads the first cell and closes the form. Use a Windows session with a desktop. These checks do not compare screenshots or exercise every menu command.

The join and master-detail demos use in-memory SQLite in automatic mode. The master-detail demo also checks that changing customer updates the order. The Pictures demo needs steema_logo.png and embarcadero_logo.png in its working directory. The runner copies both from the repository. For Customer Orders, pass a TeeBI sample directory containing SQLite_Demo.bi and SQLite_Demo.databi or configure the default TeeBI sample store.

## Results

The runner builds from source in separate temporary directories and prints their location. Each program has a build.log, stdout.txt and stderr.txt. Automatic demo exceptions also produce an .exe.log beside the executable when writable. The default runtime limit is 30 seconds per executable. Change it with -TimeoutSeconds.

For automation, run the script with pwsh -File and check the process exit code. Zero means all requested checks passed. Compilation failures, timeouts and failed checks return a nonzero result. The runner continues after individual failures. Add new dataset cases to TestRows so they run in all twelve combinations.
