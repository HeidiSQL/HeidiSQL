unit bineditor;

{$mode delphi}{$H+}

interface

uses
  Classes, Graphics, Forms, Controls, StdCtrls, laz.VirtualTrees,
  ComCtrls, Dialogs, SysUtils, extra_controls, LCLType, extfiledialog, dbconnection,
  SynEdit;

{$I const.inc}

type
  TfrmBinEditor = class(TExtForm)
    tlbStandard: TToolBar;
    btnWrap: TToolButton;
    btnLoadBinary: TToolButton;
    btnApply: TToolButton;
    btnCancel: TToolButton;
    lblTextLength: TLabel;
    procedure btnApplyClick(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure btnLoadBinaryClick(Sender: TObject);
    procedure btnWrapClick(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure memoTextChange(Sender: TObject);
    procedure memoTextKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormCreate(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  private
    { Private declarations }
    FModified: Boolean;
    FStopping: Boolean;
    FMaxBytes: Int64;
    procedure SetModified(NewVal: Boolean);
    function GetHexText: String;
    function FormatHex(const Hex: String): String;
    function LengthOk: Boolean;
  public
    // Created at runtime, styled like the query editor by MainForm.SetupSynEditor.
    // A TMemo is very slow with large hex texts.
    memoText: TSynEdit;
    function GetText: String;
    procedure SetText(text: String);
    procedure SetTitleText(Title: String);
    procedure SetMaxLength(len: Int64);
    procedure SetFont(font: TFont);
    property Modified: Boolean read FModified write SetModified;
  end;


implementation

uses apphelpers, main;


{$R *.lfm}

const
  // Hex text is displayed in lines of this many bytes. A single huge line makes
  // the Windows edit control unresponsive, especially with word wrap.
  BytesPerLine = 32;


function TfrmBinEditor.FormatHex(const Hex: String): String;
var
  CharsPerLine, LineCount, i, SrcPos, DestPos, Chunk: Integer;
  LB: String;
begin
  // Split hex string into lines of BytesPerLine bytes
  CharsPerLine := BytesPerLine * 2;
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


function TfrmBinEditor.GetHexText: String;
var
  Src: String;
  i, DestPos: Integer;
begin
  // Memo text without line breaks and other whitespace
  Src := memoText.Text;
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


function TfrmBinEditor.GetText: String;
var
  Ansi: AnsiString;
  Hex: String;
begin
  // Convert hex to binary string before returning
  Hex := GetHexText;
  Ansi := '';
  SetLength(Ansi, Length(Hex) div 2);
  HexToBin(PChar(Hex), PAnsiChar(Ansi), Length(Ansi));
  Result := String(Ansi);
end;


function TfrmBinEditor.LengthOk: Boolean;
var
  Bytes: Int64;
begin
  // Replacement for memoText.MaxLength, which would count line breaks
  Bytes := Length(GetHexText) div 2;
  Result := (FMaxBytes <= 0) or (Bytes <= FMaxBytes);
  if not Result then
    ErrorDialog(f_('Data too long: %s bytes, but the column allows a maximum of %s bytes.', [FormatNumber(Bytes), FormatNumber(FMaxBytes)]));
end;

procedure TfrmBinEditor.SetText(text: String);
var
  Conn: TDBConnection;
begin
  // Skip '0x'.
  Conn := MainForm.ActiveConnection;
  if not Conn.HexPrefix.IsEmpty then
    Delete(text, 1, Length(Conn.HexPrefix));
  if not Conn.HexPostfix.IsEmpty then
    Delete(text, Length(text) - Length(Conn.HexPostfix) + 1, Length(Conn.HexPostfix));
  memoText.Text := FormatHex(text);
end;


procedure TfrmBinEditor.SetTitleText(Title: String);
begin
  // Add column name to window title bar
  if Title <> '' then
    Caption := Title + ' - ' + Caption;
end;


procedure TfrmBinEditor.SetMaxLength(len: Int64);
begin
  // Input: Length in bytes. Checked in LengthOk, not via memoText.MaxLength,
  // which would also count line breaks. Lengths which do not fit into an
  // Integer (e.g. High(Int64) for PostgreSQL bytea) mean no limit.
  if (len <= 0) or (len > MaxInt div 2) then
    FMaxBytes := 0
  else
    FMaxBytes := len;
end;

procedure TfrmBinEditor.SetFont(font: TFont);
begin
  memoText.Font.Name := font.Name;
  memoText.Font.Size := font.Size;
end;

procedure TfrmBinEditor.FormCreate(Sender: TObject);
begin
  memoText := TSynEdit.Create(Self);
  memoText.Name := 'memoText';
  memoText.Parent := Self;
  memoText.AnchorSideLeft.Control := Self;
  memoText.AnchorSideTop.Control := Self;
  memoText.AnchorSideRight.Control := Self;
  memoText.AnchorSideRight.Side := asrBottom;
  memoText.AnchorSideBottom.Control := tlbStandard;
  memoText.Anchors := [akTop, akLeft, akRight, akBottom];
  memoText.BorderSpacing.Around := 5;
  memoText.TabOrder := 0;
  memoText.Lines.Clear;
  // Font, colors, options and shortcuts from the query editor
  MainForm.SetupSynEditor(memoText);
  // Hex text has no use for tabs, and wrapping follows btnWrap, not the query editor
  memoText.WantTabs := False;
  memoText.ScrollBars := ssBoth;
  ApplySynEditWordWrap(memoText, False);
  memoText.OnChange := memoTextChange;
  memoText.OnKeyDown := memoTextKeyDown;

  Width := AppSettings.ReadInt(asMemoEditorWidth);
  Height := AppSettings.ReadInt(asMemoEditorHeight);
end;


procedure TfrmBinEditor.FormDestroy(Sender: TObject);
begin
  AppSettings.WriteInt(asMemoEditorWidth, ScaleFormToDesign(Width));
  AppSettings.WriteInt(asMemoEditorHeight, ScaleFormToDesign(Height));
  AppSettings.WriteBool(asMemoEditorWrap, btnWrap.Down);
end;


procedure TfrmBinEditor.FormShow(Sender: TObject);
begin
  // Restore form dimensions
  if AppSettings.ReadBool(asMemoEditorWrap) then
    btnWrap.Click;
  // Fix label position:
  lblTextLength.Top := tlbStandard.Top + (tlbStandard.Height-lblTextLength.Height) div 2;
  memoText.SelectAll;
  memoText.TrySetFocus;
  memoTextChange(Sender);
  Modified := False;
end;


procedure TfrmBinEditor.memoTextKeyDown(Sender: TObject; var Key: Word; Shift:
    TShiftState);
begin
  case Key of
    // Cancel by Escape
    VK_ESCAPE: btnCancelClick(Sender);
    // Apply changes and end editing by Ctrl + Enter
    VK_RETURN: if ssCtrl in Shift then btnApplyClick(Sender);
    Ord('a'), Ord('A'): if (ssCtrl in Shift) and (not (ssAlt in Shift)) then Mainform.actSelectAllExecute(Sender);
  end;
end;

procedure TfrmBinEditor.btnWrapClick(Sender: TObject);
var
  WasModified: Boolean;
begin
  Screen.Cursor := crHourglass;
  // Changing the scrollbars invoke the OnChange event. We avoid thinking the text was really modified.
  WasModified := Modified;
  if memoText.ScrollBars = ssBoth then begin
    memoText.ScrollBars := ssVertical;
    ApplySynEditWordWrap(memoText, True);
  end else begin
    memoText.ScrollBars := ssBoth;
    ApplySynEditWordWrap(memoText, False);
  end;
  TToolbutton(Sender).Down := memoText.ScrollBars = ssVertical;
  Modified := WasModified;
  Screen.Cursor := crDefault;
end;


procedure TfrmBinEditor.btnLoadBinaryClick(Sender: TObject);
var
  d: TExtFileOpenDialog;
begin
  d := TExtFileOpenDialog.Create(Self);
  d.AddFileType('*.*', _('All files'));
  if d.Execute then try
    Screen.Cursor := crHourglass;
    memoText.Text := FormatHex(BinToWideHex(ReadBinaryFile(d.FileName, FMaxBytes)));
  finally
    Screen.Cursor := crDefault;
  end;
  d.Free;
end;


procedure TfrmBinEditor.btnCancelClick(Sender: TObject);
begin
  if FStopping then
    Exit;
  FStopping := True;
  TCustomVirtualStringTree(Owner).CancelEditNode;
end;


procedure TfrmBinEditor.FormClose(Sender: TObject; var Action: TCloseAction);
var
  DoPost: Boolean;
begin
  if FStopping then
    Exit;
  FStopping := True;
  if Modified then
    DoPost := MessageDialog(_('Apply modifications?'), mtConfirmation, [mbYes, mbNo]) = mrYes
  else
    DoPost := False;
  if DoPost and (not LengthOk) then begin
    // Keep the editor open for corrections
    FStopping := False;
    Action := caNone;
    Exit;
  end;
  if DoPost then
    TCustomVirtualStringTree(Owner).EndEditNode
  else
    TCustomVirtualStringTree(Owner).CancelEditNode;
end;


procedure TfrmBinEditor.btnApplyClick(Sender: TObject);
begin
  if not LengthOk then
    Exit;
  FStopping := True;
  TCustomVirtualStringTree(Owner).EndEditNode;
end;


procedure TfrmBinEditor.memoTextChange(Sender: TObject);
var
  HexLen: Integer;
begin
  HexLen := Length(GetHexText);
  if FMaxBytes > 0 then
    lblTextLength.Caption := f_('%s bytes (max: %s)', [FormatNumber(HexLen / 2), FormatNumber(FMaxBytes)])
  else
    lblTextLength.Caption := f_('%s bytes', [FormatNumber(HexLen / 2)]);
  Modified := True;
end;


procedure TfrmBinEditor.SetModified(NewVal: Boolean);
begin
  if FModified <> NewVal then begin
    FModified := NewVal;
    btnApply.Enabled := FModified;
  end;
end;


end.
