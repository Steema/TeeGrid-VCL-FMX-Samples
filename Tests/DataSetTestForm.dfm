object RowTestForm: TRowTestForm
  Left = 0
  Top = 0
  Caption = 'TeeGrid - Dataset row tests'
  ClientWidth = 790
  ClientHeight = 536
  Constraints.MinWidth = 744
  Constraints.MinHeight = 440
  Color = clWhite
  Font.Name = 'Segoe UI'
  Font.Height = -15
  Position = poScreenCenter
  OnCreate = FormCreate
  object Toolbar: TPanel
    Align = alTop
    Height = 110
    Width = 790
    BevelOuter = bvNone
    ParentBackground = False
    Color = clWhite
    TabOrder = 0
    object Heading: TLabel
      Left = 20
      Top = 14
      Caption = 'TeeGrid'
      Font.Name = 'Segoe UI'
      Font.Height = -23
      Font.Color = 7350296
      Font.Style = [fsBold]
      ParentFont = False
    end
    object TabNavigation: TCheckBox
      Left = 320
      Top = 18
      Width = 128
      Height = 26
      Caption = 'Tab navigation'
      Checked = True
      State = cbChecked
      OnClick = OptionsClick
    end
    object AutoAppend: TCheckBox
      Left = 450
      Top = 18
      Width = 116
      Height = 26
      Caption = 'Auto append'
      Checked = True
      State = cbChecked
      OnClick = OptionsClick
    end
    object Mode: TComboBox
      Left = 570
      Top = 17
      Width = 154
      Style = csDropDownList
      Hint = 'Fetch mode'
      ShowHint = True
      ItemIndex = 0
      Items.Strings = (
        'Automatic'
        'All'
        'Partial')
      OnChange = ModeChange
    end
    object InsertButton: TButton
      Left = 20
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Insert'
      OnClick = EditClick
    end
    object AppendButton: TButton
      Left = 120
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Append'
      OnClick = EditClick
    end
    object EditButton: TButton
      Left = 220
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Edit'
      OnClick = EditClick
    end
    object PostButton: TSpeedButton
      Left = 320
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Post'
      OnClick = PostClick
    end
    object CancelButton: TSpeedButton
      Left = 420
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Cancel'
      OnClick = CancelClick
    end
    object DeleteButton: TButton
      Left = 520
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Delete'
      OnClick = DeleteClick
    end
    object ResetButton: TButton
      Left = 570
      Top = 58
      Width = 92
      Height = 34
      Caption = 'Reset'
      OnClick = ResetClick
    end
  end
  object Details: TPanel
    Align = alBottom
    Top = 462
    Width = 790
    Height = 74
    BevelOuter = bvNone
    ParentBackground = False
    Color = 16316146
    TabOrder = 2
    object Status: TLabel
      Left = 20
      Top = 12
      Font.Name = 'Segoe UI'
      Font.Height = -15
      Font.Style = [fsBold]
      Font.Color = 7350296
      ParentFont = False
      Caption = 'dsBrowse'
    end
    object HintLabel: TLabel
      Left = 20
      Top = 40
      Caption = 'Type directly in the grid. Post saves the row. Cancel discards changes. Reset restores the sample.'
      Font.Name = 'Segoe UI'
      Font.Height = -13
      Font.Color = clGrayText
      ParentFont = False
    end
  end
  object Grid: TTeeGrid
    Align = alClient
    Top = 110
    Width = 790
    Height = 352
    Columns = <>
    Editing.AutoAppend = True
    Editing.TabNavigation = True
    ReadOnly = False
    TabOrder = 1
    _Headers = (
      1
      'TColumnHeaderBand'
      <
        item
        end>)
  end
  object Source: TDataSource
    Left = 560
    Top = 176
  end
  object Events: TApplicationEvents
    OnIdle = Idle
    Left = 624
    Top = 176
  end
end
