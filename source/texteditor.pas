unit texteditor;

{$mode delphi}{$H+}

interface

uses
  Classes, Graphics, Forms, Controls, StdCtrls, laz.VirtualTrees,
  ComCtrls, Dialogs, SysUtils, Menus, LCLType, SynGutterCodeFolding,
  apphelpers, ActnList, extra_controls,
  ExtCtrls, dbconnection, SynEdit, SynEditHighlighter, customize_highlighter,
  Laz2_DOM, Laz2_XMLRead, Laz2_XMLWrite,
  reformatter, jsonparser, extfiledialog, lazaruscompat,

  SynHighlighterBat,
  SynHighlighterCpp, SynHighlighterCss,
  SynHighlighterHtml,
  SynHighlighterIni, SynHighlighterJScript,
  SynHighlighterJava,
  SynHighlighterPHP, SynHighlighterPas, SynHighlighterPerl,
  SynHighlighterPython,
  SynHighlighterSQL,
  SynHighlighterTeX, SynHighlighterUNIXShellScript,
  SynHighlighterVB,
  SynHighlighterXML
  ;

{$I const.inc}

type
  TfrmTextEditor = class(TExtForm)
    Panel1: TPanel;
    tlbStandard: TToolBar;
    btnWrap: TToolButton;
    btnLoadText: TToolButton;
    btnApply: TToolButton;
    btnCancel: TToolButton;
    lblTextLength: TLabel;
    btnLinebreaks: TToolButton;
    popupLinebreaks: TPopupMenu;
    menuWindowsLB: TMenuItem;
    menuUnixLB: TMenuItem;
    menuMacLB: TMenuItem;
    menuMixedLB: TMenuItem;
    menuWideLB: TMenuItem;
    btnSearchFind: TToolButton;
    btnSearchReplace: TToolButton;
    btnSearchFindNext: TToolButton;
    btnSeparator1: TToolButton;
    TimerMemoChange: TTimer;
    comboHighlighter: TComboBox;
    MemoText: TSynEdit;
    popupEditor: TPopupMenu;
    Copy1: TMenuItem;
    Paste1: TMenuItem;
    Selectall1: TMenuItem;
    Undo1: TMenuItem;
    Findtext1: TMenuItem;
    Findorreplaceagain1: TMenuItem;
    Replacetext1: TMenuItem;
    N1: TMenuItem;
    N2: TMenuItem;
    menuPrint: TMenuItem;
    ToolButton1: TToolButton;
    btnCustomizeHighlighter: TToolButton;
    popupHighlighter: TPopupMenu;
    menuCustomizeHighlighter: TMenuItem;
    menuFormatCodeOnce: TMenuItem;
    menuAlwaysFormatCode: TMenuItem;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure btnLoadTextClick(Sender: TObject);
    procedure btnWrapClick(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure MemoTextChange(Sender: TObject);
    procedure MemoTextKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure MemoTextClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure SelectLinebreaks(Sender: TObject);
    procedure TimerMemoChangeTimer(Sender: TObject);
    procedure comboHighlighterSelect(Sender: TObject);
    procedure btnCustomizeHighlighterClick(Sender: TObject);
    procedure menuFormatCodeOnceClick(Sender: TObject);
    procedure menuAlwaysFormatCodeClick(Sender: TObject);
  private
    { Private declarations }
    FModified: Boolean;
    FClosingByApplyButton: Boolean;
    FClosingByCancelButton: Boolean;
    FDetectedLineBreaks,
    FSelectedLineBreaks: TLineBreaks;
    FMaxLength: Int64;
    FTableColumn: TTableColumn;
    FHighlighter: TSynCustomHighlighter;
    FHighlighterFormatters: TStringList;
    FHexMode: Boolean;
    procedure SetModified(NewVal: Boolean);
    procedure CustomizeHighlighterChanged(Sender: TObject);
    procedure SetHexMode(Value: Boolean);
    function HexMaxBytes: Int64;
    function GetHexText: String;
    function FormatHex(const Hex: String): String;
    function HexLengthOk: Boolean;
  public
    // Hex mode: edit binary data as hex text. Set before SetText.
    property HexMode: Boolean read FHexMode write SetHexMode;
    function GetText: String;
    procedure SetText(text: String);
    procedure SetTitleText(Title: String);
    procedure SetMaxLength(len: Int64);
    procedure SetFont(font: TFont);
    property Modified: Boolean read FModified write SetModified;
    property TableColumn: TTableColumn read FTableColumn write FTableColumn;
  end;


implementation

uses main, Types;

{$R *.lfm}

const
  // Hex text is displayed in lines of this many bytes, as huge lines slow down the editor
  HexBytesPerLine = 32;


procedure TfrmTextEditor.SetHexMode(Value: Boolean);
begin
  FHexMode := Value;
  // Hide text specific controls
  btnLinebreaks.Visible := not FHexMode;
  ToolButton1.Visible := not FHexMode;
  btnCustomizeHighlighter.Visible := not FHexMode;
  comboHighlighter.Visible := not FHexMode;
  comboHighlighter.Enabled := not FHexMode;
  if FHexMode then begin
    Caption := _('Binary editor');
    btnLoadText.Caption := _('Load binary file');
    btnLoadText.Hint := btnLoadText.Caption;
  end;
end;


function TfrmTextEditor.HexMaxBytes: Int64;
begin
  // Lengths which do not fit into an Integer (e.g. High(Int64) for PostgreSQL bytea) mean no limit
  if (FMaxLength <= 0) or (FMaxLength > MaxInt div 2) then
    Result := 0
  else
    Result := FMaxLength;
end;


function TfrmTextEditor.FormatHex(const Hex: String): String;
var
  CharsPerLine, LineCount, i, SrcPos, DestPos, Chunk: Integer;
  LB: String;
begin
  // Split hex string into lines of HexBytesPerLine bytes
  CharsPerLine := HexBytesPerLine * 2;
  if Length(Hex) <= CharsPerLine then
    Exit(Hex);
  LB := sLineBreak;
  LineCount := (Length(Hex) + CharsPerLine - 1) div CharsPerLine;
  Result := '';
  SetLength(Result, Length(Hex) + (LineCount - 1) * Length(LB));
  SrcPos := 1;
  DestPos := 1;
  for i := 1 to LineCount do begin
    Chunk := Length(Hex) - SrcPos + 1;
    if Chunk > CharsPerLine then
      Chunk := CharsPerLine;
    Move(Hex[SrcPos], Result[DestPos], Chunk * SizeOf(Char));
    Inc(SrcPos, Chunk);
    Inc(DestPos, Chunk);
    if i < LineCount then begin
      Move(LB[1], Result[DestPos], Length(LB) * SizeOf(Char));
      Inc(DestPos, Length(LB));
    end;
  end;
end;


function TfrmTextEditor.GetHexText: String;
var
  Src: String;
  i, DestPos: Integer;
begin
  // Editor text without line breaks and other whitespace
  Src := MemoText.Text;
  Result := '';
  SetLength(Result, Length(Src));
  DestPos := 0;
  for i := 1 to Length(Src) do begin
    if Src[i] > ' ' then begin
      Inc(DestPos);
      Result[DestPos] := Src[i];
    end;
  end;
  SetLength(Result, DestPos);
end;


function TfrmTextEditor.HexLengthOk: Boolean;
var
  Bytes: Int64;
begin
  Bytes := Length(GetHexText) div 2;
  Result := (HexMaxBytes = 0) or (Bytes <= HexMaxBytes);
  if not Result then
    ErrorDialog(f_('Data too long: %s bytes, but the column allows a maximum of %s bytes.', [FormatNumber(Bytes), FormatNumber(HexMaxBytes)]));
end;


function TfrmTextEditor.GetText: String;
var
  LB, Hex: String;
  Bin: AnsiString;
begin
  if FHexMode then begin
    // Convert hex to binary string
    Hex := GetHexText;
    Bin := '';
    SetLength(Bin, Length(Hex) div 2);
    HexToBin(PChar(Hex), PAnsiChar(Bin), Length(Bin));
    Exit(String(Bin));
  end;
  Result := MemoText.Text;
  // SynEdit terminates every line with a linebreak, including the last one. See issue #2678 on GitHub
  if Result.EndsWith(sLineBreak) then
    SetLength(Result, Length(Result) - Length(sLineBreak));
  // Convert linebreaks back to selected
  LB := GetLineBreak(FSelectedLineBreaks);
  if LB <> CRLF then
    Result := StringReplace(Result, CRLF, LB, [rfReplaceAll]);
end;


procedure TfrmTextEditor.SetText(text: String);
var
  Detected, Item: TMenuItem;
  Conn: TDBConnection;
begin
  if FHexMode then begin
    // Strip '0x' or similar, and display in short lines
    Conn := MainForm.ActiveConnection;
    if not Conn.HexPrefix.IsEmpty then
      Delete(text, 1, Length(Conn.HexPrefix));
    if not Conn.HexPostfix.IsEmpty then
      Delete(text, Length(text) - Length(Conn.HexPostfix) + 1, Length(Conn.HexPostfix));
    MemoText.Text := FormatHex(text);
    MemoText.SelectAll;
    Modified := False;
    Exit;
  end;
  // Apply text string, and detect type of line breaks in it
  FDetectedLineBreaks := ScanLineBreaks(text);
  Detected := nil;
  if FDetectedLineBreaks = lbsNone then
    FDetectedLineBreaks := TLineBreaks(AppSettings.ReadInt(asLineBreakStyle));
  for Item in popupLinebreaks.Items do begin
    if Item.Tag = Integer(FDetectedLineBreaks) then begin
      Detected := Item;
    end;
  end;
  if Assigned(Detected) then
    SelectLineBreaks(Detected);
  if (Length(text) > SIZE_MB) then begin
    MainForm.LogSQL(_('Auto-disabling wordwrap and syntax highlighter for large text'));
    btnWrap.Enabled := False;
    comboHighlighter.Enabled := False;
    btnCustomizeHighlighter.Enabled := False;
  end else begin
    btnWrap.Enabled := True;
    comboHighlighter.Enabled := True;
    btnCustomizeHighlighter.Enabled := True;
  end;

  // SynEdit swallows one trailing linebreak. Add one, so an existing one is shown as an empty last line, and kept in GetText
  MemoText.Text := text + GetLineBreak(FDetectedLineBreaks);
  MemoText.SelectAll;
  Modified := False;
end;


procedure TfrmTextEditor.SetTitleText(Title: String);
begin
  // Add column name to window title bar
  if Title <> '' then
    Caption := Title + ' - ' + Caption;
end;


procedure TfrmTextEditor.TimerMemoChangeTimer(Sender: TObject);
var
  MaxLen, CursorPos: String;
begin
  // Timer based onchange handler, so we don't scan the whole text on every typed character
  TimerMemoChange.Enabled := False;
  if FHexMode then begin
    if HexMaxBytes > 0 then
      lblTextLength.Caption := f_('%s bytes (max: %s)', [FormatNumber(Length(GetHexText) / 2), FormatNumber(HexMaxBytes)])
    else
      lblTextLength.Caption := f_('%s bytes', [FormatNumber(Length(GetHexText) / 2)]);
    if MemoText.ReadOnly then
      lblTextLength.Caption := lblTextLength.Caption + ', ' + _('read-only');
    Exit;
  end;
  if FMaxLength = 0 then
    MaxLen := '?'
  else
    MaxLen := FormatNumber(FMaxLength);
  CursorPos := FormatNumber(MemoText.CaretY) + ':' + FormatNumber(MemoText.CaretX);
  lblTextLength.Caption := f_('%s characters (max: %s), %s lines, cursor at %s', [FormatNumber(Length(GetText)), MaxLen, FormatNumber(MemoText.Lines.Count), CursorPos]);
  if MemoText.ReadOnly then
    lblTextLength.Caption := lblTextLength.Caption + ', ' + _('read-only');
end;


procedure TfrmTextEditor.btnCustomizeHighlighterClick(Sender: TObject);
var
  Dialog: TfrmCustomizeHighlighter;
  Highlighters: TSynHighlighterList;
begin
  // let user customize highlighter colors
  Dialog := TfrmCustomizeHighlighter.Create(Self);
  if Assigned(MemoText.Highlighter) then
    Dialog.FriendlyLanguageName := MemoText.Highlighter.GetLanguageName
  else begin
    // Plain "Text" has no highlighter, preselect the first one
    Highlighters := SynEditHighlighter.GetPlaceableHighlighters;
    if Highlighters.Count > 0 then
      Dialog.FriendlyLanguageName := Highlighters[0].GetLanguageName;
  end;
  Dialog.OnChange := CustomizeHighlighterChanged;
  Dialog.ShowModal;
  Dialog.Free;
end;

procedure TfrmTextEditor.CustomizeHighlighterChanged(Sender: TObject);
var
  Dialog: TfrmCustomizeHighlighter;
begin
  Dialog := Sender as TfrmCustomizeHighlighter;
  comboHighlighter.ItemIndex := comboHighlighter.Items.IndexOf(Dialog.FriendlyLanguageName);
  comboHighlighter.OnSelect(comboHighlighter);
end;

procedure TfrmTextEditor.SelectLinebreaks(Sender: TObject);
var
  Selected, Item: TMenuItem;
begin
  Selected := Sender as TMenuItem;
  menuWindowsLB.Caption := _('Windows linebreaks');
  menuUnixLB.Caption := _('UNIX linebreaks');
  menuMacLB.Caption := _('Mac OS linebreaks');
  menuWideLB.Caption := _('Unicode linebreaks');
  menuMixedLB.Caption := _('Mixed linebreaks');
  for Item in popupLinebreaks.Items do begin
    if Item.Tag = Integer(FDetectedLineBreaks) then begin
      Item.Caption := Item.Caption + ' (' + _('detected') + ')';
    end;
  end;

  Selected.Default := True;
  btnLineBreaks.Hint := Selected.Caption;
  btnLineBreaks.ImageIndex := Selected.ImageIndex;
  FSelectedLineBreaks := TLineBreaks(Selected.Tag);
  Modified := True;
end;


procedure TfrmTextEditor.SetMaxLength(len: Int64);
begin
  // Input: Length in number of bytes.
  FMaxLength := len;
end;

procedure TfrmTextEditor.SetFont(font: TFont);
begin
  MemoText.Font.Name := font.Name;
  MemoText.Font.Size := font.Size;
end;

procedure TfrmTextEditor.FormCreate(Sender: TObject);
var
  Highlighters: TSynHighlighterList;
  i: Integer;
  CodeFoldingPart: TSynGutterCodeFolding;
begin
  FClosingByApplyButton := False;
  // Assign linebreak values to their menu item tags, to write less code later
  menuWindowsLB.Tag := Integer(lbsWindows);
  menuUnixLB.Tag := Integer(lbsUnix);
  menuMacLB.Tag := Integer(lbsMac);
  menuWideLB.Tag := Integer(lbsWide);
  menuMixedLB.Tag := Integer(lbsMixed);

  Highlighters := SynEditHighlighter.GetPlaceableHighlighters;
  comboHighlighter.Items.Add(_('Text'));
  for i:=0 to Highlighters.Count-1 do begin
    comboHighlighter.Items.Add(Highlighters[i].GetLanguageName);
  end;
  comboHighlighter.AutoSizeItemWidth;

  FTableColumn := nil;

  // Fix label position:
  lblTextLength.Top := tlbStandard.Top + (tlbStandard.Height-lblTextLength.Height) div 2;

  // Define highlighters for which we have a reformatter
  FHighlighterFormatters := TStringList.Create;
  FHighlighterFormatters.Add(TSynJScriptSyn.ClassName);
  FHighlighterFormatters.Add(TSynSQLSyn.ClassName);
  FHighlighterFormatters.Add(TSynXMLSyn.ClassName);

  MainForm.SetupSynEditor(MemoText);

  if AppSettings.ReadBool(asMemoEditorMaximized) then
    WindowState := wsMaximized;
  // Restore form dimensions
  if WindowState <> wsMaximized then begin
    Width := AppSettings.ReadInt(asMemoEditorWidth);
    Height := AppSettings.ReadInt(asMemoEditorHeight);
  end;
end;


procedure TfrmTextEditor.FormDestroy(Sender: TObject);
begin
  if WindowState <> wsMaximized then begin
    AppSettings.WriteInt(asMemoEditorWidth, ScaleFormToDesign(Width));
    AppSettings.WriteInt(asMemoEditorHeight, ScaleFormToDesign(Height));
  end;
  AppSettings.WriteBool(asMemoEditorMaximized, WindowState=wsMaximized);
  if btnWrap.Enabled then begin
    AppSettings.WriteBool(asMemoEditorWrap, btnWrap.Down);
  end;
  if Assigned(FTableColumn) then begin
    AppSettings.SessionPath := MainForm.GetRegKeyTable;
    if comboHighlighter.Text <> AppSettings.GetDefaultString(asMemoEditorHighlighter) then
      AppSettings.WriteString(asMemoEditorHighlighter, comboHighlighter.Text, FTableColumn.Name)
    else
      AppSettings.DeleteValue(asMemoEditorHighlighter, FTableColumn.Name);
  end;
  // Fixes EAccessViolation under 64-bit when using non-default themes
  if Assigned(Panel1) then
    Panel1.Parent := nil;
end;


procedure TfrmTextEditor.FormShow(Sender: TObject);
var
  HighlighterName: String;
begin
  if AppSettings.ReadBool(asMemoEditorWrap) and btnWrap.Enabled then begin
    btnWrap.Click;
  end;
  menuAlwaysFormatCode.Checked := AppSettings.ReadBool(asMemoEditorAlwaysFormatCode);

  // Select previously used highlighter
  HighlighterName := AppSettings.GetDefaultString(asMemoEditorHighlighter);
  if Assigned(FTableColumn) then begin
    AppSettings.SessionPath := MainForm.GetRegKeyTable;
    HighlighterName := AppSettings.ReadString(asMemoEditorHighlighter, FTableColumn.Name, HighlighterName);
  end;

  if MemoText.ReadOnly then begin
    MemoText.Color := clBtnFace;
  end;

  comboHighlighter.ItemIndex := comboHighlighter.Items.IndexOf(HighlighterName);
  comboHighlighter.OnSelect(comboHighlighter);
  // Trigger change event, which is not fired when text is empty. See #132.
  TimerMemoChangeTimer(Self);
  MemoText.TrySetFocus;
end;


procedure TfrmTextEditor.MemoTextKeyDown(Sender: TObject; var Key: Word; Shift:
    TShiftState);
begin
  TimerMemoChange.Enabled := False;
  TimerMemoChange.Enabled := True;
  case Key of
    // Cancel active dialog by Escape
    VK_ESCAPE: begin
      btnCancelClick(Sender);
    end;
    // Apply changes and end editing by Ctrl + Enter
    VK_RETURN: if ssCtrl in Shift then btnApplyClick(Sender);
    Ord('a'), Ord('A'): if (ssCtrl in Shift) and (not (ssAlt in Shift)) then Mainform.actSelectAllExecute(Sender);
  end;
end;

procedure TfrmTextEditor.MemoTextClick(Sender: TObject);
begin
  TimerMemoChange.Enabled := False;
  TimerMemoChange.Enabled := True;
end;

procedure TfrmTextEditor.btnWrapClick(Sender: TObject);
var
  WasModified: Boolean;
begin
  Screen.Cursor := crHourglass;
  // Changing the scrollbars invoke the OnChange event. We avoid thinking the text was really modified.
  WasModified := Modified;
  if MemoText.ScrollBars = ssBoth then begin
    MemoText.ScrollBars := ssVertical;
    ApplySynEditWordWrap(MemoText, True);
  end else begin
    MemoText.ScrollBars := ssBoth;
    ApplySynEditWordWrap(MemoText, False);
  end;
  btnWrap.Down := MemoText.ScrollBars = ssVertical;
  Modified := WasModified;
  Screen.Cursor := crDefault;
end;


procedure TfrmTextEditor.comboHighlighterSelect(Sender: TObject);
var
  Highlighters: TSynHighlighterList;
  i: Integer;
  SelBegin, SelEnd: TPoint;
begin
  // Code highlighter selected
  if not comboHighlighter.Enabled then
    Exit;
  SelBegin := MemoText.BlockBegin;
  SelEnd := MemoText.BlockEnd;
  MemoText.Highlighter := nil;
  FHighlighter.Free;
  FHighlighter := nil;
  Highlighters := SynEditHighlighter.GetPlaceableHighlighters;
  for i:=0 to Highlighters.Count-1 do begin
    if comboHighlighter.Text = Highlighters[i].GetLanguageName then begin
      FHighlighter := Highlighters[i].Create(Self);
      MemoText.Highlighter := FHighlighter;
      Break;
    end;
  end;

  menuFormatCodeOnce.Enabled := Assigned(FHighlighter) and (FHighlighterFormatters.IndexOf(FHighlighter.ClassName) > -1);
  if menuAlwaysFormatCode.Checked and menuFormatCodeOnce.Enabled then begin
    menuFormatCodeOnce.OnClick(Sender);
    SelBegin := Point(1, 1);
    SelEnd := SelBegin;
  end;

  if Assigned(FHighlighter) then begin
    // Load custom highlighter settings from ini file, if exists:
    MemoText.Highlighter.LoadFromFile(AppSettings.DirnameHighlighters + MemoText.Highlighter.LanguageName + '.ini');
  end;

  MemoText.BlockBegin := SelBegin;
  MemoText.BlockEnd := SelEnd;
end;

procedure TfrmTextEditor.btnLoadTextClick(Sender: TObject);
var
  d: TExtFileOpenDialog;
  Content: String;
begin
  AppSettings.ResetPath;
  d := TExtFileOpenDialog.Create(Self);
  if FHexMode then begin
    d.AddFileType('*.*', _('All files'));
    if d.Execute then try
      Screen.Cursor := crHourglass;
      MemoText.Text := FormatHex(BinToWideHex(ReadBinaryFile(d.FileName, HexMaxBytes)));
      // Assigning Text does not fire OnChange
      MemoTextChange(Self);
    finally
      Screen.Cursor := crDefault;
    end;
    d.Free;
    Exit;
  end;
  d.AddFileType('*.txt', _('Text files'));
  d.AddFileType('*.*', _('All files'));
  d.Encodings.Assign(MainForm.FileEncodings);
  d.EncodingIndex := AppSettings.ReadInt(asFileDialogEncoding, Self.Name);
  if d.Execute then try
    Screen.Cursor := crHourglass;
    Content := ReadTextFile(d.FileName, MainForm.GetEncodingByName(d.Encodings[d.EncodingIndex]));
    if (FMaxLength > 0) and (Length(Content) > FMaxLength) then
      Content := Copy(Content, 1, FMaxLength);
    MemoText.Text := Content + sLineBreak;
    // Assigning Text does not fire OnChange
    MemoTextChange(Self);
    AppSettings.WriteInt(asFileDialogEncoding, d.EncodingIndex, Self.Name);
  finally
    Screen.Cursor := crDefault;
  end;
  d.Free;
end;


procedure TfrmTextEditor.btnCancelClick(Sender: TObject);
begin
  FClosingByCancelButton := True;
  Close;
end;


procedure TfrmTextEditor.menuAlwaysFormatCodeClick(Sender: TObject);
begin
  // Change setting for "always reformat"
  AppSettings.WriteBool(asMemoEditorAlwaysFormatCode, menuAlwaysFormatCode.Checked);
  if menuAlwaysFormatCode.Checked and menuFormatCodeOnce.Enabled then begin
    menuFormatCodeOnce.OnClick(Sender);
  end;
end;


procedure TfrmTextEditor.menuFormatCodeOnceClick(Sender: TObject);
var
  JsonParser: TJSONParser;
  Doc: TXMLDocument;
  InStream, OutStream: TStringStream;
begin
  // Reformat code if possible
  try
    if FHighlighter is TSynJScriptSyn then begin
      JsonParser := TJSONParser.Create(MemoText.Text, []);
      MemoText.Text := JsonParser.Parse.FormatJSON();
      JsonParser.Free;
      MemoText.CaretXY := Point(1, 1);
      MemoText.ClearSelection;
    end
    else if FHighlighter is TSynSQLSyn then begin
      // Prefer old internal formatter here, so the user does not run into request limits
      frmReformatter := TfrmReformatter.Create(Self);
      MemoText.Text := frmReformatter.FormatSqlInternal(MemoText.Text);
      MemoText.CaretXY := Point(1, 1);
      MemoText.ClearSelection;
      frmReformatter.Free;
    end
    else if FHighlighter is TSynXMLSyn then begin
      InStream := TStringStream.Create(MemoText.Text);
      OutStream := TStringStream.Create('');
      try
        ReadXMLFile(Doc, InStream);  // parse XML
        try
          WriteXMLFile(Doc, OutStream); // pretty-print XML
        finally
          Doc.Free;
        end;
        MemoText.BeginUpdate;
        MemoText.Text := OutStream.DataString; // show formatted XML
        MemoText.EndUpdate;
        MemoText.CaretXY := Point(1, 1);
        MemoText.ClearSelection;
      finally
        InStream.Free;
        OutStream.Free;
      end;
    end
    else begin
      AppBeep(MB_ICONEXCLAMATION);
    end;
  except
    on E:Exception do begin
      AppBeep(MB_ICONERROR);
      MainForm.LogSQL(f_('Error in code formatting: %s', [E.Message]));
    end;
  end;
end;


procedure TfrmTextEditor.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  if Modified then begin
    if FClosingByCancelButton then
      ModalResult := mrCancel
    else if FClosingByApplyButton then
      ModalResult := mrYes
    else
      ModalResult := MessageDialog(_('Apply modifications?'), mtConfirmation, [mbYes, mbNo]);
    if FHexMode and (ModalResult = mrYes) and (not HexLengthOk) then begin
      // Keep the editor open for corrections
      FClosingByApplyButton := False;
      Action := caNone;
    end;
  end
  else
    ModalResult := mrCancel;
end;


procedure TfrmTextEditor.btnApplyClick(Sender: TObject);
begin
  FClosingByApplyButton := True;
  Close;
end;


procedure TfrmTextEditor.MemoTextChange(Sender: TObject);
begin
  Modified := True;
  TimerMemoChange.Enabled := False;
  TimerMemoChange.Enabled := True;
end;


procedure TfrmTextEditor.SetModified(NewVal: Boolean);
begin
  // Enables or disables "apply" button, and resets SynEdit's modification marker in its gutter
  if FModified <> NewVal then begin
    FModified := NewVal;
    if not FModified then
      MemoText.Modified := False;
    btnApply.Enabled := FModified;
  end;
end;


end.
