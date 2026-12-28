unit extra_controls;

{$mode delphi}{$H+}

interface

uses
  Classes, SysUtils, Forms, Types, StdCtrls, Clipbrd, apphelpers,
  Graphics, Dialogs, ImgList, ComCtrls, Generics.Defaults,
  ExtCtrls, laz.VirtualTrees, RegExpr, Controls, EditBtn, Menus,
  LCLIntf, Math, LCLType, LMessages;

const
  // Posted by TExtForm.DeferFreeControl, see there. Value is WM_USER + $0D00,
  // written explicitly to avoid pulling in the Windows unit here.
  WM_HEIDISQL_DEFERREDFREE = $1100;
  // Style and index constants from winuser.h, same reason as above.
  WS_EX_COMPOSITED = $02000000;
  GWL_EXSTYLE = -20;
  WM_SETREDRAW = $000B;

{$IFDEF WINDOWS}
// user32 imports, same reason as above.
function GetWindowLongPtrA(hWnd: THandle; nIndex: Integer): PtrInt; stdcall; external 'user32';
function SetWindowLongPtrA(hWnd: THandle; nIndex: Integer; dwNewLong: PtrInt): PtrInt; stdcall; external 'user32';
{$ENDIF}

type
  TMonitorDpiChangedEvent = procedure(Sender: TObject; OldDPI: Integer; NewDPI: Integer) of object;

  // Form with a sizegrip in the lower right corner, without the need for a statusbar

  { TExtForm }

  TExtForm = class(TForm)
    private
      FCurrentPPI: Integer;
      FOnMonitorDpiChanged: TMonitorDpiChangedEvent;
    protected
      procedure FilterNodesByEdit(Edit: TEditButton; Tree: TLazVirtualStringTree);
      procedure WMDeferredFree(var Message: TLMessage); message WM_HEIDISQL_DEFERREDFREE;
      procedure WMDPIChanged(var Msg: TLMessage); message LM_DPICHANGED;
      procedure DoShow; override;
      procedure DoMonitorDpiChanged(OldDPI, NewDPI: Integer); virtual;
      // Applies WS_EX_COMPOSITED to every TStatusBar owned by the form, so
      // Windows paints the bar through a composition buffer instead of
      // erasing and repainting it directly on screen: the panel texts don't
      // flicker on live window resizes. Re-applied on each show and DPI
      // change, as the bit is lost when a handle was recreated.
      procedure PreventStatusbarFlicker;
      // Suspends or resumes painting of all visible controls on the form
      procedure SetControlsRedraw(Enable: Boolean);
    public
      constructor Create(AOwner: TComponent); override;
      // Applies the tree font/height fixes for the given DPI and fires
      // OnMonitorDpiChanged if the DPI changed. Called from WMDPIChanged and
      // once at startup from DoShow.
      procedure ApplyDPIFix(NewDPI: Integer);
      // Same font/header/height fix as ApplyDPIFix, but for an arbitrary
      // component subtree. Public so lazily created TFrames (the object editor
      // frames created in TMainForm.PlaceObjectEditor) can be fixed right
      // away after parenting: they do not pass through their host form's
      // DoShow, and no WM_DPICHANGED fires when the app started on a
      // high-DPI monitor already.
      procedure FixTreeFontsOnDPIChange(Owner: TComponent; NewDPI: Integer);
      procedure DeferFreeControl(AControl: TControl);
      class procedure InheritFont(AFont: TFont);
      // Translates Items of combo boxes, list boxes, radio and check groups owned by Root
      class procedure TranslateItemLists(Root: TComponent);
      class procedure SaveListSetup(List: TLazVirtualStringTree);
      class procedure RestoreListSetup(List: TLazVirtualStringTree);
      class function GetCurrentPPI(Control: TControl): Integer;
      function ScaleFromDesign(x: Extended): Integer; overload;
      class function ScaleFromDesign(x: Extended; Control: TControl): Integer; overload;
      // Returns a PPI-aware width of a space character
      function Space(Multiply: Integer=1): Integer;
      // Moves the form to the nearest monitor when a restored position is no longer reachable,
      // e.g. because the monitor it was saved on has been detached. Call after setting bounds.
      procedure MoveIntoVisibleArea;
      class procedure PageControlTabHighlight(PageControl: TPageControl);
      class procedure ShowPopup(ClickedControl: TControl; PopupMenu: TPopupMenu);
      property OnMonitorDpiChanged: TMonitorDpiChangedEvent read FOnMonitorDpiChanged write FOnMonitorDpiChanged;
  end;

  TExtComboBox = class(TComboBox)
    private
      FcbHintIndex: Integer;
      FHintWindow: THintWindow;
    protected
      procedure Change; override;
      procedure DropDown; override;
      procedure CloseUp; override;
      procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    public
      procedure InitiateAction; override;
  end;

  TTabClosableEvent = function(Sender: TObject; Page: TTabSheet): Boolean of object;
  TTabCloseEvent = procedure(Sender: TObject; Page: TTabSheet) of object;

  // Base for small buttons painted over the tab strip of a TPageControl.
  // Sits on the PageControl's parent, over the tab strip, as the widgetsets paint over
  // child controls in the tab area. Polls the tab and mouse positions, as mouse events
  // on the tab strip are not reliable across widgetsets, and changes of the tab layout
  // are not notified.
  TTabStripButton = class(TCustomControl)
    private
      FTimer: TTimer;
      procedure TimerTimer(Sender: TObject);
    protected
      FPageControl: TPageControl;
      FHot: Boolean;
      FPressed: Boolean;
      procedure Notification(AComponent: TComponent; Operation: TOperation); override;
      function PageControlShowing: Boolean;
      function GetTabRectInParent(Sheet: TTabSheet): TRect;
      procedure PaintHotState;
      function GlyphThickness: Integer;
      procedure HideButton;
      procedure DoButtonClick; virtual; abstract;
      procedure MouseEnter; override;
      procedure MouseLeave; override;
      procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
      procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    public
      constructor Create(AOwner: TComponent; APageControl: TPageControl); reintroduce; virtual;
      procedure UpdatePosition; virtual; abstract;
  end;

  // Subtle close button, shown on the closable tab of a TPageControl below the mouse cursor.
  TTabCloseButton = class(TTabStripButton)
    private
      FTabSheet: TTabSheet;
      FCloseRequested: TTabSheet;
      FTabRect: TRect;
      FTabSelected: Boolean;
      FOnIsClosable: TTabClosableEvent;
      FOnCloseTab: TTabCloseEvent;
      procedure SetTabSheet(Value: TTabSheet);
      procedure AsyncCloseTab(Data: PtrInt);
    protected
      procedure Notification(AComponent: TComponent; Operation: TOperation); override;
      procedure Paint; override;
      procedure DoButtonClick; override;
    public
      const
        // Append to captions of closable tabs, leaves space for the button
        CaptionPadding = '     ';
      destructor Destroy; override;
      procedure UpdatePosition; override;
      // Ask whether the given tab gets a close button
      property OnIsClosable: TTabClosableEvent read FOnIsClosable write FOnIsClosable;
      // Fired asynchronously after a click on the button
      property OnCloseTab: TTabCloseEvent read FOnCloseTab write FOnCloseTab;
  end;

  // "+" button right after the last visible tab of a TPageControl, for adding a new tab.
  // Hidden when the tab strip has no room left for it.
  TTabAddButton = class(TTabStripButton)
    protected
      procedure Paint; override;
      procedure DoButtonClick; override;
    public
      procedure UpdatePosition; override;
      property OnClick;
  end;


implementation

uses generic_types, Themes;

{ TExtForm }

constructor TExtForm.Create(AOwner: TComponent);
var
  OldImageList: TCustomImageList;
begin
  FCurrentPPI := 0;
  inherited;

  InheritFont(Font);
  TranslateItemLists(Self);
end;

class procedure TExtForm.TranslateItemLists(Root: TComponent);
var
  i, j, OldIndex: Integer;
  Comp: TComponent;
  Checked: array of Boolean;

  procedure TranslateList(List: TStrings);
  var
    j: Integer;
    Translated: String;
  begin
    List.BeginUpdate;
    try
      for j:=0 to List.Count-1 do begin
        if List[j].IsEmpty then
          Continue;
        Translated := _(List[j]);
        if Translated <> List[j] then
          List[j] := Translated;
      end;
    finally
      List.EndUpdate;
    end;
  end;

begin
  // LCL's TDefaultTranslator only handles TTranslateString properties read
  // through TReader.ReadPropValue. TStrings contents from .lfm files
  // (Items.Strings) are read via TReader.ReadString and never translated, so
  // we do that here. Lists without a matching msgid stay as they are.
  for i:=0 to Root.ComponentCount-1 do begin
    Comp := Root.Components[i];
    if Comp is TCustomComboBox then begin
      OldIndex := TCustomComboBox(Comp).ItemIndex;
      TranslateList(TCustomComboBox(Comp).Items);
      TCustomComboBox(Comp).ItemIndex := OldIndex;
    end
    else if Comp is TCustomListBox then begin
      OldIndex := TCustomListBox(Comp).ItemIndex;
      TranslateList(TCustomListBox(Comp).Items);
      TCustomListBox(Comp).ItemIndex := OldIndex;
    end
    else if Comp is TCustomRadioGroup then begin
      OldIndex := TCustomRadioGroup(Comp).ItemIndex;
      TranslateList(TCustomRadioGroup(Comp).Items);
      TCustomRadioGroup(Comp).ItemIndex := OldIndex;
    end
    else if Comp is TCustomCheckGroup then begin
      Checked := nil;
      SetLength(Checked, TCustomCheckGroup(Comp).Items.Count);
      for j:=0 to High(Checked) do
        Checked[j] := TCustomCheckGroup(Comp).Checked[j];
      TranslateList(TCustomCheckGroup(Comp).Items);
      for j:=0 to High(Checked) do
        TCustomCheckGroup(Comp).Checked[j] := Checked[j];
    end;
  end;
end;

procedure TExtForm.WMDPIChanged(var Msg: TLMessage);
var
  NewDPI: Integer;
begin
  // The new DPI comes directly from the message
  NewDPI := (Msg.wParam shr 16) and $FFFF;
  SetControlsRedraw(False);
  try
    // Scale the form font before the LCL does: AutoAdjustLayout scales the
    // innermost controls first, and then each parent passes its changed font
    // down again, so nested controls get a new font once per nesting level.
    // With the form font passed down first, these later changes are no-ops.
    Font.BeginUpdate;
    try
      ScaleFontsPPI(NewDPI, NewDPI / PixelsPerInch);
    finally
      Font.EndUpdate;
    end;
    // Let the LCL scale fonts and bounds (AutoAdjustLayout inside
    // TCustomForm.WMDPIChanged)
    inherited;
    ApplyDPIFix(NewDPI);
    // A DPI change can recreate window handles, re-apply, see PreventStatusbarFlicker
    PreventStatusbarFlicker;
  finally
    SetControlsRedraw(True);
  end;
end;

procedure TExtForm.SetControlsRedraw(Enable: Boolean);
{$IFDEF WINDOWS}
var
  i: Integer;
begin
  // Applied to the controls, not to the form itself: WM_SETREDRAW temporarily
  // hides the window, which has side effects on a top level window.
  for i := 0 to ControlCount - 1 do begin
    if (Controls[i] is TWinControl) and Controls[i].Visible and TWinControl(Controls[i]).HandleAllocated then
      SendMessage(TWinControl(Controls[i]).Handle, WM_SETREDRAW, WPARAM(Enable), 0);
  end;
  if Enable then
    RedrawWindow(Handle, nil, 0, RDW_INVALIDATE or RDW_ERASE or RDW_FRAME or RDW_ALLCHILDREN or RDW_UPDATENOW);
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TExtForm.DoShow;
begin
  inherited;
  // Trigger the DPI fix once at startup (and when re-shown on a monitor with a
  // different DPI): on a high-DPI primary monitor no WM_DPICHANGED is sent at
  // startup, so without this the tree fonts/heights would not be scaled.
  ApplyDPIFix(Monitor.PixelsPerInch);
  // Not to be called in a constructor or OnCreate: forcing the window handle
  // there crashes on unready menus/tabs, see PreventStatusbarFlicker
  PreventStatusbarFlicker;
end;

procedure TExtForm.PreventStatusbarFlicker;
var
  i: Integer;
  SB: TStatusBar;
{$IFDEF WINDOWS}
  ExStyle: PtrInt;
{$ENDIF}
begin
  for i := 0 to ComponentCount - 1 do begin
    if Components[i] is TStatusBar then begin
      SB := TStatusBar(Components[i]);
      {$IFDEF WINDOWS}
      ExStyle := GetWindowLongPtrA(SB.Handle, GWL_EXSTYLE);
      if ExStyle and WS_EX_COMPOSITED = 0 then
        SetWindowLongPtrA(SB.Handle, GWL_EXSTYLE, ExStyle or WS_EX_COMPOSITED);
      {$ENDIF}
    end;
  end;
end;

procedure TExtForm.ApplyDPIFix(NewDPI: Integer);
var
  OldDPI: Integer;
begin
  OldDPI := FCurrentPPI;
  if OldDPI <= 0 then
    OldDPI := 96; // design-time DPI
  if (NewDPI > 0) and (NewDPI <> FCurrentPPI) then begin
    // Moving window to a different screen or user changed the DPI setting.
    FCurrentPPI := NewDPI;
    FixTreeFontsOnDPIChange(Self, NewDPI);
    DoMonitorDpiChanged(OldDPI, NewDPI);
  end;
end;

procedure TExtForm.FixTreeFontsOnDPIChange(Owner: TComponent; NewDPI: Integer);
var
  i: Integer;
  VT: TLazVirtualStringTree;
  Node: PVirtualNode;
  LineHeight: Integer;
begin
  // Recurse through owned components: query tabs etc. are owned by the form,
  // but their trees are owned by panels/tabsheets owned by them.
  for i := 0 to Owner.ComponentCount - 1 do begin
    if Owner.Components[i] is TLazVirtualStringTree then begin
      VT := TLazVirtualStringTree(Owner.Components[i]);
      // VT.Font needs no manual scaling anymore: the LCL keeps it correct via
      // the ParentFont chain (the .lfm files no longer set ParentFont=False),
      // and node text renders at the right PPI thanks to the VirtualTreeView
      // buffer font PPI fix in
      // extra/lazarus-patches/4.8/0011-virtualtreeview-buffer-font-ppi.patch,
      // which is equivalent to upstream fix 4ca245a455 for
      // https://gitlab.com/freepascal.org/lazarus/lazarus/-/work_items/42702
      // The header has its own font (ParentFont default False) which the LCL
      // does not scale either; apply the same fix.
      VT.Header.ParentFont := False;
      VT.Header.Font.PixelsPerInch := NewDPI;
      VT.Header.Font.Height := VT.Font.Height;
      // The header height is recalculated by TVTHeader.FontChanged
      // automatically after the header font assignment above, and scaled by
      // TVTHeader.ChangeScale (toAutoChangeScale) on DPI changes.
      // VT does not scale node heights on a DPI change, so scale them manually.
      LineHeight := GetTextHeight(VT.Font) + VT.TextMargin;
      VT.DefaultNodeHeight := LineHeight;
      VT.BeginUpdate;
      try
        Node := VT.GetFirstInitialized;
        while Assigned(Node) do begin
          VT.NodeHeight[Node] := VT.DefaultNodeHeight;
          Node := VT.GetNextInitialized(Node);
        end;
      finally
        VT.EndUpdate;
      end;
    end;
    FixTreeFontsOnDPIChange(Owner.Components[i], NewDPI);
  end;
end;

procedure TExtForm.DoMonitorDpiChanged(OldDPI, NewDPI: Integer);
begin
  if Assigned(FOnMonitorDpiChanged) then
    FOnMonitorDpiChanged(Self, OldDPI, NewDPI);
end;


class procedure TExtForm.InheritFont(AFont: TFont);
var
  GUIFontName: String;
begin
  // Set custom font if set, or default system font.
  // The font *size* is deliberately not touched here: it is scaled by the LCL
  // according to the user's DPI (form scaling), and setting it again would
  // result in double enlargement. See issue #3204.
  // Exception: unofficial setting GUIFontSize2, only in registry/portable
  // settings, not in the preferences dialog.
  GUIFontName := AppSettings.ReadString(asGUIFontName);
  if not GUIFontName.IsEmpty then begin
    // Apply user specified font
    AFont.Name := GUIFontName;
    if AppSettings.ValueExists(asGUIFontSize2) then
      AFont.Size := AppSettings.ReadInt(asGUIFontSize2);
  end else begin
    // Apply system font. See issue #3204.
    AFont.Orientation := Screen.SystemFont.Orientation;
    AFont.CharSet := Screen.SystemFont.CharSet;
    AFont.Name := Screen.SystemFont.Name;
    AFont.Pitch := Screen.SystemFont.Pitch;
  end;
end;

procedure TExtForm.WMDeferredFree(var Message: TLMessage);
begin
  TObject(Message.WParam).Free;
end;

procedure TExtForm.DeferFreeControl(AControl: TControl);
begin
  // Free AControl after the current message chain has finished. Needed when
  // the control's own message handling is on the call stack, e.g. when an
  // editor control's OnKeyDown event ends a grid edit which destroys the
  // editor link. Also keeps the old editor focused until the new editor link
  // takes over the focus, avoiding the LCL's focus fallback to the next
  // control in tab order.
  PostMessage(Handle, WM_HEIDISQL_DEFERREDFREE, WParam(AControl), 0);
end;


{**
  Save setup of a VirtualStringTree to registry
}
class procedure TExtForm.SaveListSetup( List: TLazVirtualStringTree);
var
  i: Integer;
  ColWidth: Int64;
  ColWidths, ColsVisible, ColPos, Regname: String;
  OwnerForm: TWinControl;
begin
  // Prevent sporadic crash on startup
  if List = nil then
    Exit;
  OwnerForm := GetParentFormOrFrame(List);
  // On a windows shutdown, GetParentForm() seems sporadically unable to find the owner form
  // In that case we would cause an exception when accessing it. Emergency break in that case.
  // See issue #1462
  // TODO: Test this, probably fixed by implementing GetParentFormOrFrame, and then again, probably not.
  if not Assigned(OwnerForm) then
    Exit;

  ColWidths := '';
  ColsVisible := '';
  ColPos := '';

  for i := 0 to List.Header.Columns.Count - 1 do
  begin
    // Column widths
    if ColWidths <> '' then
      ColWidths := ColWidths + ',';
    ColWidth := OwnerForm.ScaleFormToDesign(List.Header.Columns[i].Width); // RoundCommercial(List.Header.Columns[i].Width / OwnerForm.ScaleFactor);
    ColWidths := ColWidths + IntToStr(ColWidth);

    // Column visibility
    if coVisible in List.Header.Columns[i].Options then
    begin
      if ColsVisible <> '' then
        ColsVisible := ColsVisible + ',';
      ColsVisible := ColsVisible + IntToStr(i);
    end;

    // Column position
    if ColPos <> '' then
      ColPos := ColPos + ',';
    ColPos := ColPos + IntToStr(List.Header.Columns[i].Position);

  end;

  // Lists can have the same name over different forms or frames. Find parent form or frame,
  // so we can prepend its name into the registry value name.
  Regname := OwnerForm.Name + '.' + List.Name;
  AppSettings.ResetPath;
  AppSettings.WriteString(asListColWidths, ColWidths, Regname);
  AppSettings.WriteString(asListColsVisible, ColsVisible, Regname);
  AppSettings.WriteString(asListColPositions, ColPos, Regname);
  AppSettings.WriteString(asListColSort, IntToStr(List.Header.SortColumn) + ',' + IntToStr(Integer(List.Header.SortDirection)), RegName);
end;


{**
  Restore setup of VirtualStringTree from registry
}
class procedure TExtForm.RestoreListSetup( List: TLazVirtualStringTree );
var
  i : Byte;
  colpos : Integer;
  ColWidth: Int64;
  Value : String;
  ValueList : TStringList;
  Regname: String;
  OwnerForm: TWinControl;
begin
  // Column widths
  OwnerForm := GetParentFormOrFrame(List);
  Regname := OwnerForm.Name + '.' + List.Name;
  Value := AppSettings.ReadString(asListColWidths, Regname);
  if Value <> '' then begin
    ValueList := Explode( ',', Value );
    for i := 0 to ValueList.Count - 1 do
    begin
      ColWidth := MakeInt(ValueList[i]);
      ColWidth := OwnerForm.ScaleDesignToForm(ColWidth);
      // Check if column number exists and width is at least 1 pixel
      if (List.Header.Columns.Count > i) and (ColWidth > 0) and (ColWidth < 1000) then
        List.Header.Columns[i].Width := ColWidth;
    end;
    ValueList.Free;
  end;

  // Column visibility
  Value := AppSettings.ReadString(asListColsVisible, Regname);
  if Value <> '' then begin
    ValueList := Explode( ',', Value );
    for i:=0 to List.Header.Columns.Count-1 do begin
      if ValueList.IndexOf( IntToStr(i) ) > -1 then
        List.Header.Columns[i].Options := List.Header.Columns[i].Options + [coVisible]
      else
        List.Header.Columns[i].Options := List.Header.Columns[i].Options - [coVisible];
    end;
    ValueList.Free;
  end;

  // Column position
  Value := AppSettings.ReadString(asListColPositions, Regname);
  if Value <> '' then begin
    ValueList := Explode( ',', Value );
    for i := 0 to ValueList.Count - 1 do
    begin
      colpos := MakeInt(ValueList[i]);
      // Check if column number exists
      if List.Header.Columns.Count > i then
        List.Header.Columns[i].Position := colpos;
    end;
    ValueList.Free;
  end;

  // Sort column and direction
  Value := AppSettings.ReadString(asListColSort, Regname);
  if Value <> '' then begin
    ValueList := Explode(',', Value);
    if ValueList.Count = 2 then begin
      List.Header.SortColumn := MakeInt(ValueList[0]);
      if MakeInt(ValueList[1]) = 0 then
        List.Header.SortDirection := sdAscending
      else
        List.Header.SortDirection := sdDescending;
    end;
    ValueList.Free;
  end;

end;


procedure TExtForm.FilterNodesByEdit(Edit: TEditButton; Tree: TLazVirtualStringTree);
var
  rx: TRegExprUmlauts;
  Node: PVirtualNode;
  i, ColumnCount: Integer;
  match: Boolean;
  CellText: String;
begin
  // Loop through all tree nodes and hide non matching
  Node := Tree.GetFirst;
  rx := TRegExprUmlauts.Create;
  rx.ModifierI := True;
  rx.Expression := Edit.Text;
  try
    rx.Exec('abc');
  except
    on E:ERegExpr do begin
      if rx.Expression <> '' then begin
        //LogSQL('Filter text is not a valid regular expression: "'+rx.Expression+'"', lcError);
        rx.Expression := '';
      end;
    end;
  end;

  Tree.BeginUpdate;
  while Assigned(Node) do begin
    if not Tree.HasChildren[Node] then begin
      // Don't filter anything if the filter text is empty
      match := rx.Expression = '';
      // Suport trees with 0 defined columns, like the shortcut tree in preferences
      ColumnCount := Max(Tree.Header.Columns.Count, 1);
      // Search for given text in node's captions
      if not match then for i:=0 to ColumnCount - 1 do begin
        CellText := Tree.Text[Node, i];
        match := rx.Exec(CellText);
        if match then
          break;
      end;
      Tree.IsVisible[Node] := match;
      if match and (Edit.Text <> '') then
        Tree.VisiblePath[Node] := True;
    end;
    Node := Tree.GetNext(Node);
  end;
  Tree.EndUpdate;
  Tree.Invalidate;
  rx.Free;

  // Hiding the button is not really supported by TEditButton, works dodgy
  //Edit.Button.Visible := Edit.Text <> '';
end;


class function TExtForm.GetCurrentPPI(Control: TControl): Integer;
var
  P: TPoint;
  Mon: TMonitor;
begin
  P := Control.ClientToScreen(Point(0, 0));
  Mon := Screen.MonitorFromPoint(P, mdNearest);
  Result := Mon.PixelsPerInch;
end;


function TExtForm.ScaleFromDesign(x: Extended): Integer;
begin
  // Shorthand for DPI upscaling hardcoded width/height values of controls
  Result := ScaleFromDesign(x, Self);
end;

class function TExtForm.ScaleFromDesign(x: Extended; Control: TControl): Integer;
begin
  // Same as above for callers without a form
  Result := Control.Scale96ToForm(Round(x));
end;

function TExtForm.Space(Multiply: Integer=1): Integer;
var
  CurPpi: Integer;
begin
  Result := Canvas.TextWidth(' ') * Multiply;
  CurPpi := GetCurrentPPI(Self);
  if CurPpi <> Canvas.Font.PixelsPerInch then
    Result := MulDiv(Result, CurPpi, Canvas.Font.PixelsPerInch);
end;


procedure TExtForm.MoveIntoVisibleArea;
var
  TitleBarRect, VisibleRect, WorkArea: TRect;
  WinMonitor: TMonitor;
  i: Integer;
begin
  // Require a reasonable part of the title bar to be on some monitor, so the user can grab it
  TitleBarRect := Rect(Left, Top, Left + Width, Top + Scale96ToForm(30));
  VisibleRect := Default(TRect);
  for i:=0 to Screen.MonitorCount-1 do begin
    if IntersectRect(VisibleRect, TitleBarRect, Screen.Monitors[i].WorkareaRect)
      and (VisibleRect.Width >= Scale96ToForm(100)) then
      Exit;
  end;
  WinMonitor := Screen.MonitorFromRect(BoundsRect, mdNearest);
  if not Assigned(WinMonitor) then
    Exit;
  WorkArea := WinMonitor.WorkareaRect;
  Left := Max(WorkArea.Left, Min(Left, WorkArea.Right - Width));
  Top := Max(WorkArea.Top, Min(Top, WorkArea.Bottom - Height));
end;


class procedure TExtForm.PageControlTabHighlight(PageControl: TPageControl);
var
  i, CurrentImage, CountOriginals: Integer;
  Images: TCustomImageList;
  GrayscaleMode: Integer;
  IsQueryTab: Boolean;
begin
  // Set grayscale icon on inactive tabs
  if not (PageControl.Images is TImageList) then
    Exit;
  GrayscaleMode := AppSettings.ReadInt(asTabIconsGrayscaleMode);

  Images := PageControl.Images;
  CountOriginals := Images.Count div 2;

  for i:=0 to PageControl.PageCount-1 do begin
    CurrentImage := PageControl.Pages[i].ImageIndex;
    if PageControl.ActivePageIndex = i then begin
      if CurrentImage >= CountOriginals then begin
        // Grayscaled => Color
        PageControl.Pages[i].ImageIndex := CurrentImage - CountOriginals;
      end;
    end
    else begin
      if CurrentImage < CountOriginals then begin
        // Color => Grayscaled
        IsQueryTab := (PageControl.Owner.Name = 'MainForm') and ExecRegExpr('^tabQuery\d*$', PageControl.Pages[i].Name);
        if ((GrayscaleMode = 1) and IsQueryTab) or (GrayscaleMode = 2) then
          PageControl.Pages[i].ImageIndex := CurrentImage + CountOriginals;
      end;
    end;
  end;
end;

class procedure TExtForm.ShowPopup(ClickedControl: TControl; PopupMenu: TPopupMenu);
begin
  PopupMenu.Popup(ClickedControl.ClientOrigin.X, ClickedControl.ClientOrigin.Y + ClickedControl.Height);
end;



{ TExtComboBox }

procedure TExtComboBox.Change;
var
  P: TPoint;
  HintRect: TRect;
  HintText: String;
  HintWidth, Padding: Integer;
begin
  inherited;
  P := Point(0,0);
  if Assigned(FHintWindow) and (ItemIndex > -1) and DroppedDown and GetCursorPos(P) then begin
    HintText := Items[ItemIndex];
    HintWidth := Canvas.TextWidth(HintText);
    if HintWidth > Width then begin
      Padding := TExtForm.ScaleFromDesign(10, Self);
      HintRect := Rect(
        P.X + Padding,
        P.Y + Padding * 2,
        P.X + HintWidth + Padding * 3,
        P.Y + Padding * 4
        );
      FHintWindow.ActivateHint(HintRect, HintText);
    end;
  end;
end;

procedure TExtComboBox.CloseUp;
begin
  inherited;
  // Qt delivers CloseUp also without a preceding DropDown, and also while the
  // combo box and its hint window are being destroyed, e.g. when a grid cell
  // editor is released. See issue #2663.
  if Assigned(FHintWindow) and not (csDestroying in ComponentState) then
    FHintWindow.Hide;
  ControlStyle := ControlStyle - [csActionClient];
end;

procedure TExtComboBox.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FHintWindow) then
    FHintWindow := nil;
end;

procedure TExtComboBox.DropDown;
begin
  inherited;
  if not Assigned(FHintWindow) then
    FHintWindow := THintWindow.Create(Self);
  FcbHintIndex := -1;
  ControlStyle := ControlStyle + [csActionClient];
end;

procedure TExtComboBox.InitiateAction;
var
  Idx: Integer;
begin
  inherited;
  Idx := ItemIndex;
  if Idx <> FcbHintIndex then
  begin
    FcbHintIndex := ItemIndex;
    Change;
  end;
end;



{ TTabStripButton }

constructor TTabStripButton.Create(AOwner: TComponent; APageControl: TPageControl);
begin
  inherited Create(AOwner);
  // Clicks are handled in MouseUp, see DoButtonClick
  ControlStyle := ControlStyle + [csCaptureMouse, csOpaque] - [csSetCaption, csClickEvents];
  Visible := False;
  ShowHint := True;
  FPageControl := APageControl;
  FPageControl.FreeNotification(Self);
  Parent := FPageControl.Parent;
  FTimer := TTimer.Create(Self);
  FTimer.Interval := 100;
  FTimer.OnTimer := TimerTimer;
end;


procedure TTabStripButton.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FPageControl) then begin
    FPageControl := nil;
    FTimer.Enabled := False;
  end;
end;


procedure TTabStripButton.TimerTimer(Sender: TObject);
begin
  UpdatePosition;
end;


function TTabStripButton.PageControlShowing: Boolean;
var
  Form: TCustomForm;
begin
  Result := False;
  if not Assigned(FPageControl) then
    Exit;
  Form := GetParentForm(FPageControl);
  Result := Assigned(Form)
    and Form.Visible
    and (Form.WindowState <> wsMinimized)
    and FPageControl.HandleAllocated
    and FPageControl.IsVisible;
end;


function TTabStripButton.GetTabRectInParent(Sheet: TTabSheet): TRect;
var
  ParentPos: TPoint;
begin
  // Tab rectangle in our parent's client coordinates, empty if the tab has none
  // Cocoa's GetTabRect expects the page index, Win32 and others the visible tab index
  {$IFDEF LCLCocoa}
  Result := FPageControl.TabRect(Sheet.PageIndex);
  {$ELSE}
  Result := FPageControl.TabRect(FPageControl.PageToTabIndex(Sheet.PageIndex));
  {$ENDIF}
  if Result.IsEmpty then
    Exit;
  ParentPos := Parent.ScreenToClient(FPageControl.ClientToScreen(Result.TopLeft));
  Types.OffsetRect(Result, ParentPos.X - Result.Left, ParentPos.Y - Result.Top);
end;


procedure TTabStripButton.PaintHotState;
var
  Details: TThemedElementDetails;
begin
  // Hovered and pressed state like a flat TToolButton. Nothing in normal state, so the
  // background painted by the descendant shines through.
  if FPressed then
    Details := ThemeServices.GetElementDetails(ttbButtonPressed)
  else if FHot then
    Details := ThemeServices.GetElementDetails(ttbButtonHot)
  else
    Exit;
  ThemeServices.DrawElement(Canvas.Handle, Details, ClientRect);
end;


function TTabStripButton.GlyphThickness: Integer;
begin
  // Line thickness of the painted "x" and "+". Even, so lines are centered on even glyph sizes.
  Result := Max(2, Scale96ToForm(2)) and not 1;
end;


procedure TTabStripButton.HideButton;
begin
  // MouseLeave is not fired when hiding while hovered
  FHot := False;
  FPressed := False;
  Visible := False;
end;


procedure TTabStripButton.MouseEnter;
begin
  inherited;
  FHot := True;
  Invalidate;
end;


procedure TTabStripButton.MouseLeave;
begin
  inherited;
  FHot := False;
  FPressed := False;
  Invalidate;
end;


procedure TTabStripButton.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  inherited;
  if Button = mbLeft then begin
    FPressed := True;
    Invalidate;
  end;
end;


procedure TTabStripButton.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  WasPressed: Boolean;
begin
  inherited;
  if Button <> mbLeft then
    Exit;
  WasPressed := FPressed;
  FPressed := False;
  Invalidate;
  if WasPressed and PtInRect(ClientRect, Point(X, Y)) then
    DoButtonClick;
end;



{ TTabCloseButton }

destructor TTabCloseButton.Destroy;
begin
  Application.RemoveAsyncCalls(Self);
  inherited;
end;


procedure TTabCloseButton.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then begin
    if AComponent = FTabSheet then
      FTabSheet := nil;
    if AComponent = FCloseRequested then
      FCloseRequested := nil;
  end;
end;


procedure TTabCloseButton.SetTabSheet(Value: TTabSheet);
begin
  if Value = FTabSheet then
    Exit;
  if Assigned(FTabSheet) and (FTabSheet <> FCloseRequested) then
    FTabSheet.RemoveFreeNotification(Self);
  FTabSheet := Value;
  if Assigned(FTabSheet) then
    FTabSheet.FreeNotification(Self);
end;


procedure TTabCloseButton.UpdatePosition;
var
  CursorPos, ClientPos: TPoint;
  PageIndex, Size, Margin, MarginRight: Integer;
  TabR, BtnR, BtnScreenR: TRect;
  HoverSheet: TTabSheet;
begin
  // Show the button on the closable tab below the mouse cursor, hide it otherwise
  HoverSheet := nil;
  TabR := Rect(0, 0, 0, 0);
  if PageControlShowing and (Screen.ActiveForm = GetParentForm(FPageControl)) then begin
    CursorPos := Mouse.CursorPos;
    BtnScreenR := Rect(0, 0, 0, 0);
    if Visible then begin
      BtnScreenR.TopLeft := ClientToScreen(Point(0, 0));
      BtnScreenR.BottomRight := ClientToScreen(Point(Width, Height));
    end;
    if PtInRect(BtnScreenR, CursorPos) then begin
      // Mouse is over the button itself: keep the tab it belongs to
      HoverSheet := FTabSheet;
    end else begin
      ClientPos := FPageControl.ScreenToClient(CursorPos);
      PageIndex := FPageControl.IndexOfPageAt(ClientPos);
      // Qt's tab bar may still report a tab index of a just closed page
      if (PageIndex > -1) and (PageIndex < FPageControl.PageCount) then begin
        HoverSheet := FPageControl.Pages[PageIndex];
        if (not Assigned(FOnIsClosable)) or (not FOnIsClosable(Self, HoverSheet)) then
          HoverSheet := nil;
      end;
    end;

    if Assigned(HoverSheet) and HoverSheet.TabVisible then begin
      TabR := GetTabRectInParent(HoverSheet);
      if TabR.IsEmpty then
        HoverSheet := nil;
    end else
      HoverSheet := nil;
  end;

  if not Assigned(HoverSheet) then begin
    if Visible then
      HideButton;
    Exit;
  end;

  Margin := Scale96ToForm(3);
  // Cocoa tabs end with a wider gap after the padded caption, so the button moves a bit inwards.
  // Gtk2's GetTabRect returns the allocation of the tab label only, without the tab's own padding,
  // so the button moves outwards into that padding, otherwise it overlaps the caption.
  // Qt tabs have a wider gap after the padded caption, the button would stick to the right edge.
  MarginRight := {$IF DEFINED(LCLCocoa)}Scale96ToForm(8)
    {$ELSEIF DEFINED(LCLGtk2)}-Scale96ToForm(4)
    {$ELSEIF DEFINED(LCLQt5) or DEFINED(LCLQt6)}Scale96ToForm(6)
    {$ELSE}Margin{$ENDIF};
  // Even size, for a centered "x"
  Size := Min(TabR.Height - 2*Margin, Scale96ToForm(14)) and not 1;
  BtnR.Left := TabR.Right - Size - MarginRight;
  BtnR.Top := TabR.Top + (TabR.Height - Size) div 2;
  BtnR.Right := BtnR.Left + Size;
  BtnR.Bottom := BtnR.Top + Size;
  BoundsRect := BtnR;
  // Tab bounds in our own client coordinates, for painting the tab background
  Types.OffsetRect(TabR, -BtnR.Left, -BtnR.Top);
  if (HoverSheet <> FTabSheet)
    or (not EqualRect(TabR, FTabRect))
    or ((HoverSheet = FPageControl.ActivePage) <> FTabSelected) then begin
    SetTabSheet(HoverSheet);
    FTabRect := TabR;
    FTabSelected := HoverSheet = FPageControl.ActivePage;
    Invalidate;
  end;
  if not Visible then begin
    Visible := True;
    BringToFront;
  end;
end;


procedure TTabCloseButton.AsyncCloseTab(Data: PtrInt);
var
  Sheet: TTabSheet;
begin
  Sheet := FCloseRequested;
  FCloseRequested := nil;
  if Assigned(Sheet) and (Sheet <> FTabSheet) then
    Sheet.RemoveFreeNotification(Self);
  if Assigned(Sheet) and Assigned(FOnCloseTab) then
    FOnCloseTab(Self, Sheet);
end;


procedure TTabCloseButton.Paint;
var
  R: TRect;
  CrossSize, Thickness, L, T, i: Integer;
  {$IFDEF WINDOWS}
  Details: TThemedElementDetails;
  {$ENDIF}
begin
  R := ClientRect;
  // Background: paint the part of the tab we are covering, so the button blends in
  {$IFDEF WINDOWS}
  if ThemeServices.ThemesEnabled then begin
    if FTabSelected then
      Details := ThemeServices.GetElementDetails(ttTabItemSelected)
    else
      Details := ThemeServices.GetElementDetails(ttTabItemHot);
    ThemeServices.DrawElement(Canvas.Handle, Details, FTabRect, @R);
  end else
  {$ENDIF}
  begin
    Canvas.Brush.Color := clBtnFace;
    Canvas.FillRect(R);
  end;

  PaintHotState;

  // The "x", painted pixel by pixel instead of using LineTo, which places thicker
  // pens asymmetrically. Button size and cross size are both even, so the margins
  // between cross and button edges are equal on all sides.
  CrossSize := Max(4, (Min(Width, Height) * 3 div 5) and not 1);
  Thickness := GlyphThickness;
  L := (Width - CrossSize) div 2;
  T := (Height - CrossSize) div 2;
  Canvas.Brush.Color := clBtnText;
  for i:=0 to CrossSize - Thickness do begin
    // Top left to bottom right
    Canvas.FillRect(Rect(L+i, T+i, L+i+Thickness, T+i+Thickness));
    // Top right to bottom left
    Canvas.FillRect(Rect(L+CrossSize-Thickness-i, T+i, L+CrossSize-i, T+i+Thickness));
  end;
end;


procedure TTabCloseButton.DoButtonClick;
begin
  if not Assigned(FTabSheet) then
    Exit;
  // Close the tab asynchronously, as the button itself gets hidden.
  // Also prevents EAccessViolation in TControl.GetClientWidth, see issue #1640
  FCloseRequested := FTabSheet;
  FCloseRequested.FreeNotification(Self);
  HideButton;
  Application.QueueAsyncCall(AsyncCloseTab, 0);
end;



{ TTabAddButton }

procedure TTabAddButton.UpdatePosition;
var
  i, Size, Margin: Integer;
  TabR, BtnR: TRect;
begin
  // Place the button right after the last visible tab
  TabR := Rect(0, 0, 0, 0);
  if PageControlShowing then begin
    for i:=FPageControl.PageCount-1 downto 0 do begin
      if FPageControl.Pages[i].TabVisible then begin
        TabR := GetTabRectInParent(FPageControl.Pages[i]);
        Break;
      end;
    end;
  end;
  Margin := Scale96ToForm(3);
  // Even size, for a centered "+". Smaller vertical margin than the close button, which sits
  // inside a tab, while this one sits next to the tabs.
  Size := Min(TabR.Height - 2*Scale96ToForm(2), Scale96ToForm(20)) and not 1;
  BtnR.Left := TabR.Right + Margin;
  BtnR.Top := TabR.Top + (TabR.Height - Size) div 2;
  BtnR.Right := BtnR.Left + Size;
  BtnR.Bottom := BtnR.Top + Size;
  // No tab, or no room left in the tab strip, e.g. with scroll arrows on a single tab row
  if TabR.IsEmpty or (Size <= 0) or (BtnR.Right > FPageControl.BoundsRect.Right - Margin) then begin
    if Visible then
      HideButton;
    Exit;
  end;
  if not EqualRect(BoundsRect, BtnR) then
    BoundsRect := BtnR;
  if not Visible then begin
    Visible := True;
    BringToFront;
  end;
end;


procedure TTabAddButton.Paint;
var
  PlusSize, Thickness, L, T: Integer;
begin
  // Background of the empty tab strip area
  Canvas.Brush.Color := clBtnFace;
  Canvas.FillRect(ClientRect);
  PaintHotState;

  // The "+", same size logic as the "x" of TTabCloseButton. Button size and plus size
  // are both even, as is GlyphThickness, so the bars are centered.
  PlusSize := Max(4, (Min(Width, Height) * 3 div 5) and not 1);
  Thickness := GlyphThickness;
  L := (Width - PlusSize) div 2;
  T := (Height - PlusSize) div 2;
  Canvas.Brush.Color := clBtnText;
  // Horizontal bar
  Canvas.FillRect(Rect(L, T + (PlusSize - Thickness) div 2, L + PlusSize, T + (PlusSize + Thickness) div 2));
  // Vertical bar
  Canvas.FillRect(Rect(L + (PlusSize - Thickness) div 2, T, L + (PlusSize + Thickness) div 2, T + PlusSize));
end;


procedure TTabAddButton.DoButtonClick;
begin
  if Assigned(OnClick) then
    OnClick(Self);
end;

end.
