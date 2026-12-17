# TeeGrid regression tests

Run from the samples repository in PowerShell 7 on Windows. Use a Delphi installation with the Win32 compiler, VCL, FireMonkey, DataSnap and FireDAC. Set BDS through the RAD Studio command prompt or pass -DelphiRoot. Point -GridSource at the full TeeGrid source directory containing Tee.GridData.DB.pas, VCL and FMX.

## Dataset tests

```powershell
$grid = 'C:\Root\TeeBI_VCL\Sources\Grid'
$delphi = 'C:\Program Files (x86)\Embarcadero\Studio\37.0'
.\Tests\RunTests.ps1 -GridSource $grid -DelphiRoot $delphi
```

Open DataSetRowTests.dpr in Delphi and run it without arguments for the VCL form. The default dataset is TClientDataSet. Define TEST_FIREDAC to use TFDMemTable instead. The sample data lives in memory.

Select a row in the grid. Insert creates a blank row before it, and Append adds one at the end. Edit opens the selected cell. Post saves the record, Cancel discards it and Delete removes the current sample record. Reset restores the six sample rows. The drop-down changes the fetch mode. The status shows the one-based grid row, the number of grid rows, RecNo and RecordCount. During an insertion the grid includes the pending row even if RecNo is -1.

The form enables two optional TeeGrid properties. Both default to False on a new grid and can be changed independently using the checkboxes while browsing.

- Grid.Editing.TabNavigation keeps the row in edit mode when Tab or Shift+Tab moves between editable columns. Use Post or Cancel to finish the record.
- Grid.Editing.AutoAppend starts an append when Down is pressed on the last record of a writable dataset. An untouched pending row stays open. Editing.EnterKey remains independent, including when set to NextRow.

Run DataSetRowTests.exe --autorun for unattended tests. VCL builds also exercise the form buttons. The TEST_FMX build is for automated testing only. The runner builds four executables using TEST_FMX for FireMonkey and TEST_FIREDAC for TFDMemTable. Each runs Automatic, All and Partial. The tests check row contents, selection, dataset state and cursor after Insert, Append, edits, Post, Cancel, disabling and enabling controls, and inserting into an empty dataset. An underscore represents a blank cell in failure messages.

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

-Demos discovers Delphi projects under demos/VCL and demos/VirtualData. Each demo accepts --autorun, -autorun or /autorun. Without a switch the demo runs interactively. Automatic mode shows the main form and verifies that each TeeGrid has columns, rows and a readable first cell before and after the demo's ExerciseDemo procedure. Use a Windows session with a desktop.

### Demo actions

The checks call the controls' Click methods, change control values or invoke the assigned events. They do not inject mouse input or compare screenshots.

| Demo | Actions and checks |
| --- | --- |
| Speed | Append, select, insert and delete rows, toggle formatting, run Go and check the last selected row and timing output |
| Row Heights and TStringGrid | Toggle multiline height or resize the grid, then run the 1,000-paint benchmark and check its result |
| Array and TList | Switch data types and check row counts, columns, footer or ancestor options |
| Matrix and Virtual Mode | Switch matrix bindings and edit a virtual cell, or read the last cell of 20,000 rows |
| ClientDataSet and DataSource | Switch bindings, run the scrolling benchmark, toggle row selection and reopen a dataset |
| Header/Footer and Custom Bands | Assign a grid, open the band editors, create a custom header and verify its labels, or repaint a floating footer |
| Cell Editors and Menu Column | Change editing options, apply cell and row formats, or change an option and check the CSV output |
| Locked Columns and Custom Sorting | Change lock positions or check ascending and descending name order |
| SparkLines, Themes and Ticker | Cycle spark styles, change font size and theme, or change the timer interval and trigger a tick |
| Static Charts, TChart Dataset and TeeChart in TeeGrid | Trigger header or chart selection and check the result, or select and paint the last chart row |
| Customer Orders, Join Two Tables and Master Detail | Change the expander, check joined values or navigate customers and verify the corresponding orders |
| Pictures | Select the second picture row and repaint |

Editor buttons open real VCL modal forms. DemoEditors.pas checks the expected form class and cancels the dialog. The Copy button is deliberately excluded to preserve the clipboard. To extend a scenario, add actions and Check calls to ExerciseDemo in the corresponding .dpr. Keep actions specific to that demo and avoid external side effects.

The join and master-detail demos use in-memory SQLite in automatic mode. The master-detail demo also checks that changing customer updates the order. The Pictures demo needs steema_logo.png and embarcadero_logo.png in its working directory. The runner copies both from the repository. For Customer Orders, pass a TeeBI sample directory containing SQLite_Demo.bi and SQLite_Demo.databi or configure the default TeeBI sample store.

## Results

The runner builds from source in separate temporary directories and prints their location. Each program has a build.log, stdout.txt and stderr.txt. Automatic demo exceptions also produce an .exe.log beside the executable when writable. The default runtime limit is 30 seconds per executable. Change it with -TimeoutSeconds.

For automation, run the script with pwsh -File and check the process exit code. Zero means all requested checks passed. Compilation failures, timeouts and failed checks return a nonzero result. The runner continues after individual failures. Add new dataset cases to TestRows so they run in all twelve combinations.
