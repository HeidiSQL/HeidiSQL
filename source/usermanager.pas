unit usermanager;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Graphics, Controls, Forms, Dialogs, ComCtrls, StdCtrls,
  EditBtn, Buttons, ExtCtrls, ClipBrd, Generics.Collections, Generics.Defaults,
  RegExpr, extra_controls, dbconnection, dbstructures, dbstructures.mysql,
  apphelpers, laz.VirtualTrees, Menus, ValEdit, SpinEx, StrUtils;

{$I const.inc}


type
  TPrivObj = class(TObject)
    GrantCode: String;
    DBObj: TDBObject;
    OrgPrivs, AddedPrivs, DeletedPrivs: TStringList;
    AllPrivileges: TStringList;
    Added: Boolean;
    public
      constructor Create;
      destructor Destroy; override;
  end;
  TPrivObjList = TObjectList<TPrivObj>;
  TPrivComparer = class(TComparer<TPrivObj>)
    function Compare({$IF FPC_FULLVERSION<30203}constref{$ELSE}const{$ENDIF} Left, Right: TPrivObj): Integer; override;
  end;

  TUserProblem = (upNone, upEmptyPassword, upInvalidPasswordLen, upSkipNameResolve, upUnknown);

  TUser = class(TObject)
    Username, Host, Password, Cipher, Issuer, Subject, DefaultRole, Plugin: String;
    MaxQueries, MaxUpdates, MaxConnections, MaxUserConnections, SSL: Integer;
    Problem: TUserProblem;
    IsRole: Boolean;
    Roles: TStringList;
    public
      class var RoleNo: String;
      class var RoleYes: String;
      class var RoleYesAdmin: String;
      constructor Create;
      destructor Destroy; override;
      function HostRequiresNameResolve: Boolean;
      procedure ParseSettings(GrantOrCreate: String; Priv: TPrivObj);
      function IsUser: Boolean;
      function AssignedRolesCount: Integer;
  end;
  PUser = ^TUser;
  TUserList = class(TObjectList<TUser>)
    public
      function GetRoleNames: TStringList; overload;
      procedure GetRoleNames(Strings: TStrings); overload;
      function GetDefaultRoles(ExcludeRole: TUser): TStringList;
  end;

  EInputError = class(Exception);

  { TUserManagerForm }

  TUserManagerForm = class(TExtForm)
    btnCancel: TBitBtn;
    btnSave: TBitBtn;
    comboPlugins: TComboBox;
    lblPasswordHint: TLabel;
    lblPlugin: TLabel;
    pnlBottom: TPanel;
    pnlLeft: TPanel;
    listUsers: TLazVirtualStringTree;
    Splitter1: TSplitter;
    pnlRight: TPanel;
    btnDiscard: TBitBtn;
    lblUsers: TLabel;
    ToolBar1: TToolBar;
    btnAddUser: TToolButton;
    btnDeleteUser: TToolButton;
    btnCloneUser: TToolButton;
    lblWarning: TLabel;
    menuHost: TPopupMenu;
    menuHost1: TMenuItem;
    menuHostLocal4: TMenuItem;
    menuHost2: TMenuItem;
    menuHost3: TMenuItem;
    N1: TMenuItem;
    menuPassword: TPopupMenu;
    menuPassword1: TMenuItem;
    menuPassword2: TMenuItem;
    menuPassword3: TMenuItem;
    menuPassword4: TMenuItem;
    menuPassword5: TMenuItem;
    menuDummy1: TMenuItem;
    menuDummy2: TMenuItem;
    menuDummy3: TMenuItem;
    menuDummy4: TMenuItem;
    menuDummy5: TMenuItem;
    PageControlSettings: TPageControl;
    tabCredentials: TTabSheet;
    tabLimitations: TTabSheet;
    lblUsername: TLabel;
    lblFromHost: TLabel;
    lblPassword: TLabel;
    lblRepeatPassword: TLabel;
    editRepeatPassword: TEdit;
    editPassword: TEditButton;
    editFromHost: TEditButton;
    editUsername: TEdit;
    lblMaxQueries: TLabel;
    lblMaxUpdates: TLabel;
    lblMaxConnections: TLabel;
    lblMaxUserConnections: TLabel;
    spinMaxQueries: TSpinEditEx;
    spinMaxUpdates: TSpinEditEx;
    spinMaxConnections: TSpinEditEx;
    spinMaxUserConnections: TSpinEditEx;
    tabSSL: TTabSheet;
    lblCipher: TLabel;
    editCipher: TEdit;
    lblIssuer: TLabel;
    lblSubject: TLabel;
    editIssuer: TEdit;
    editSubject: TEdit;
    comboSSL: TComboBox;
    lblSSL: TLabel;
    editFilterUsers: TEditButton;
    menuAdd: TPopupMenu;
    menuItemUser: TMenuItem;
    menuItemRole: TMenuItem;
    PageControlAccess: TPageControl;
    tabPrivileges: TTabSheet;
    tabRoles: TTabSheet;
    treePrivs: TLazVirtualStringTree;
    tlbObjects: TToolBar;
    btnAddObject: TToolButton;
    ValueListEditorRoles: TValueListEditor;
    lblDefaultRole: TLabel;
    comboDefaultRole: TComboBox;
    procedure btnCancelClick(Sender: TObject);
    procedure comboPluginsChange(Sender: TObject);
    procedure editFromHostButtonClick(Sender: TObject);
    procedure editPasswordButtonClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure menuItemUserClick(Sender: TObject);
    procedure btnDeleteUserClick(Sender: TObject);
    procedure listUsersFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure listUsersBeforePaint(Sender: TBaseVirtualTree; TargetCanvas: TCanvas);
    procedure listUsersGetNodeDataSize(Sender: TBaseVirtualTree; var NodeDataSize: Integer);
    procedure listUsersInitNode(Sender: TBaseVirtualTree; ParentNode, Node: PVirtualNode;
      var InitialStates: TVirtualNodeInitStates);
    procedure listUsersGetText(Sender: TBaseVirtualTree; Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType; var CellText: string);
    procedure listUsersGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
    procedure listUsersFocusChanging(Sender: TBaseVirtualTree; OldNode, NewNode: PVirtualNode;
      OldColumn, NewColumn: TColumnIndex; var Allowed: Boolean);
    procedure btnSaveClick(Sender: TObject);
    procedure Modification(Sender: TObject);
    procedure treePrivsGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
    procedure treePrivsInitNode(Sender: TBaseVirtualTree; ParentNode, Node: PVirtualNode;
      var InitialStates: TVirtualNodeInitStates);
    procedure treePrivsGetText(Sender: TBaseVirtualTree; Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType; var CellText: string);
    procedure treePrivsInitChildren(Sender: TBaseVirtualTree; Node: PVirtualNode;
      var ChildCount: Cardinal);
    procedure treePrivsChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure btnDiscardClick(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure btnAddObjectClick(Sender: TObject);
    procedure treePrivsExpanded(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure treePrivsPaintText(Sender: TBaseVirtualTree; const TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType);
    procedure listUsersHeaderClick(Sender: TVTHeader; HitInfo: TVTHeaderHitInfo);
    procedure listUsersCompareNodes(Sender: TBaseVirtualTree; Node1, Node2: PVirtualNode; Column: TColumnIndex; var Result: Integer);
    procedure listUsersAfterPaint(Sender: TBaseVirtualTree; TargetCanvas: TCanvas);
    procedure menuHostClick(Sender: TObject);
    procedure menuHostPopup(Sender: TObject);
    procedure menuPasswordClick(Sender: TObject);
    procedure menuPasswordInsert(Sender: TObject);
    procedure editPasswordChange(Sender: TObject);
    procedure listUsersHotChange(Sender: TBaseVirtualTree; OldNode, NewNode: PVirtualNode);
    procedure udMaxQueriesClick(Sender: TObject; Button: TUDBtnType);
    procedure comboSSLChange(Sender: TObject);
    procedure editFilterUsersButtonClick(Sender: TObject);
    procedure editFilterUsersChange(Sender: TObject);
    procedure menuItemRoleClick(Sender: TObject);
    procedure menuAddPopup(Sender: TObject);
    procedure ValueListEditorRolesGetPickList(Sender: TObject;
      const KeyName: string; Values: TStrings);
    procedure ValueListEditorRolesSetEditText(Sender: TObject; ACol,
      ARow: Integer; const Value: string);
    procedure ValueListEditorRolesSelectCell(Sender: TObject; aCol,
      aRow: Integer; var CanSelect: Boolean);
  private
    { Private declarations }
    FUsers: TUserList;
    FModified, FAdded, FPluginModified: Boolean;
    FHasIsRole, FHasDefaultRole: Boolean;
    FHasPlugin: Boolean;
    FPlugins: TStringList;
    FCloneGrants: TStringList;
    FPrivObjects: TPrivObjList;
    FPrivsGlobal, FPrivsDb, FPrivsTable, FPrivsRoutine, FPrivsColumn: TStringList;
    FConnection: TDBConnection;
    FColorReadPriv, FColorWritePriv, FColorAdminPriv: TColor;
    FSQLPluginPrefix, FSQLPluginPassPrefix: String;
    procedure SetModified(Value: Boolean);
    procedure SetPluginModified(Value: Boolean);
    property Modified: Boolean read FModified write SetModified;
    property PluginModified: Boolean read FPluginModified write SetPluginModified;
    function GetPrivByNode(Node: PVirtualNode): TPrivObj;
    function SelectUserNode(User: TUser): Boolean;
    procedure RefreshListUsers;
  public
    { Public declarations }
  end;

  function ComparePrivs(List: TStringList; Index1, Index2: Integer): Integer;

implementation

uses
  main, selectdbobject;
var
  PrivsRead, PrivsWrite, PrivsAdmin: TStringList;

{$R *.lfm}

function ComparePrivs(List: TStringList; Index1, Index2: Integer): Integer;
var
  s1, s2: String;
  s1val, s2val: Integer;
begin
  s1 := List[Index1];
  s2 := List[Index2];
  s1val := 0;
  s2val := 0;
  if PrivsRead.IndexOf(s1) > -1 then s1val := 1
  else if PrivsWrite.IndexOf(s1) > -1 then s1val := 2
  else if PrivsAdmin.IndexOf(s1) > -1 then s1val := 3;
  if PrivsRead.IndexOf(s2) > -1 then s2val := 1
  else if PrivsWrite.IndexOf(s2) > -1 then s2val := 2
  else if PrivsAdmin.IndexOf(s2) > -1 then s2val := 3;
  if s1val > s2val then
    Result := 1
  else if s1val = s2val then
    Result := CompareText(s1, s2)
  else
    Result := -1;
end;


procedure TUserManagerForm.FormCreate(Sender: TObject);
begin
  // Restore GUI setup
  Width := AppSettings.ReadInt(asUsermanagerWindowWidth);
  Height := AppSettings.ReadInt(asUsermanagerWindowHeight);
  pnlLeft.Width := AppSettings.ReadInt(asUsermanagerListWidth);
  lblWarning.Font.Color := clRed;
  PrivsRead := Explode(',', 'SELECT,SHOW VIEW,SHOW DATABASES,PROCESS,EXECUTE,SHOW_ROUTINE,SHOW CREATE ROUTINE');
  PrivsWrite := Explode(',', 'ALTER,CREATE,DROP,DELETE,UPDATE,INSERT,ALTER ROUTINE,CREATE ROUTINE,CREATE TEMPORARY TABLES,'+
    'CREATE VIEW,INDEX,TRIGGER,EVENT,REFERENCES,CREATE TABLESPACE,DELETE HISTORY');
  PrivsAdmin := Explode(',', 'RELOAD,SHUTDOWN,REPLICATION CLIENT,REPLICATION SLAVE,SUPER,LOCK TABLES,GRANT,FILE,CREATE USER,'+
    'BINLOG ADMIN,BINLOG MONITOR,BINLOG REPLAY,CONNECTION ADMIN,FEDERATED ADMIN,READ_ONLY ADMIN,REPLICATION MASTER ADMIN,'+
    'REPLICATION SLAVE ADMIN,SET USER,SLAVE MONITOR,CREATE ROLE,DROP ROLE');
  FixVT(listUsers);
  FixVT(treePrivs);
  FHasIsRole := False;
  FHasDefaultRole := False;
  menuItemUser.ImageIndex := ICONINDEX_USER;
  menuItemRole.ImageIndex := ICONINDEX_ROLE;
end;

procedure TUserManagerForm.FormDestroy(Sender: TObject);
begin
  // Save GUI setup
  AppSettings.WriteInt(asUsermanagerWindowWidth, ScaleFormToDesign(Width));
  AppSettings.WriteInt(asUsermanagerWindowHeight, ScaleFormToDesign(Height));
  AppSettings.WriteInt(asUsermanagerListWidth, ScaleFormToDesign(pnlLeft.Width));
  SaveListSetup(listUsers);
end;

procedure TUserManagerForm.btnCancelClick(Sender: TObject);
begin
  ModalResult := mrCancel;
end;

procedure TUserManagerForm.comboPluginsChange(Sender: TObject);
begin
  PluginModified := True;
  Modification(Sender);
end;

procedure TUserManagerForm.editFromHostButtonClick(Sender: TObject);
begin
  ShowPopup(editFromHost.Button, menuHost);
end;

procedure TUserManagerForm.editPasswordButtonClick(Sender: TObject);
begin
  ShowPopup(editPassword.Button, menuPassword);
end;


procedure TUserManagerForm.FormShow(Sender: TObject);
var
  Version, i: Integer;
  Users: TDBQuery;
  U: TUser;
  tmp, PasswordExpr, IsRoleExpr, DefaultRoleExpr, PluginExpr, PrivName, PrivContext: String;
  ServerPrivs: TDBQuery;
  SkipNameResolve,
  HasPassword, HasAuthString: Boolean;
  PasswordLengthMatters, PasswordLengthValid: Boolean;
  UserTableColumns: TStringList;

  function InitPrivList(Values: String): TStringList;
  begin
    Result := Explode(',', Values);
    Result.Sorted := True; // ensures dupIgnore works
    Result.Duplicates := dupIgnore;
  end;

begin
  RestoreListSetup(listUsers);
  FColorReadPriv := clGreen;
  FColorWritePriv := clMaroon;
  FColorAdminPriv := clNavy;
  if ThemeIsDark then begin
    FColorReadPriv := ColorAdjustBrightness(FColorReadPriv, 128);
    FColorWritePriv := ColorAdjustBrightness(FColorWritePriv, 128);
    FColorAdminPriv := ColorAdjustBrightness(FColorAdminPriv, 128);
  end;

  FConnection := Mainform.ActiveConnection;
  Version := FConnection.ServerVersionInt;
  FPrivsGlobal := InitPrivList('FILE,PROCESS,RELOAD,SHUTDOWN');
  FPrivsDb := InitPrivList('');
  FPrivsTable := InitPrivList('ALTER,CREATE,DELETE,DROP,GRANT,INDEX');
  FPrivsRoutine := InitPrivList('GRANT');
  FPrivsColumn := InitPrivList('INSERT,SELECT,UPDATE,REFERENCES');
  FSQLPluginPrefix := IfThen(FConnection.Parameters.IsMariaDB, 'VIA', 'WITH');
  FSQLPluginPassPrefix := IfThen(FConnection.Parameters.IsMariaDB, 'USING', 'BY');

  if Version >= 40002 then begin
    FPrivsGlobal.Add('REPLICATION CLIENT');
    FPrivsGlobal.Add('REPLICATION SLAVE');
    FPrivsGlobal.Add('SHOW DATABASES');
    FPrivsGlobal.Add('SUPER');
    FPrivsDb.Add('CREATE TEMPORARY TABLES');
    FPrivsDb.Add('LOCK TABLES');
    FPrivsRoutine.Add('EXECUTE');
  end;
  if Version >= 50001 then begin
    FPrivsTable.Add('CREATE VIEW');
    FPrivsTable.Add('SHOW VIEW');
  end;
  if Version >= 50003 then begin
    FPrivsGlobal.Add('CREATE USER');
    FPrivsDb.Add('CREATE ROUTINE');
    FPrivsRoutine.Add('ALTER ROUTINE');
  end;
  if Version >= 50106 then begin
    FPrivsDb.Add('TRIGGER');
    FPrivsDb.Add('EVENT');
  end;
  if Version >= 50404 then begin
    FPrivsGlobal.Add('CREATE TABLESPACE');
  end;
  { TODO: PROXY priv must be applied with another GRANT syntax:
  GRANT PROXY ON 'employee'@'localhost' TO 'external_auth'@'localhost';
  if Version >= 50507 then begin
    PrivsDb.Add('PROXY');
  end;
  }
  // See https://mariadb.com/kb/en/changes-improvements-in-mariadb-105/#privileges-made-more-granular
  if FConnection.Parameters.IsMariaDB then begin
    if Version > 100502 then begin
      i := FPrivsGlobal.IndexOf('REPLICATION CLIENT');
      if i > -1 then
        FPrivsGlobal.Delete(i);
      FPrivsGlobal.Add('BINLOG ADMIN');
      FPrivsGlobal.Add('BINLOG MONITOR'); // replaces REPLICATION CLIENT
      FPrivsGlobal.Add('BINLOG REPLAY');
      FPrivsGlobal.Add('CONNECTION ADMIN');
      FPrivsGlobal.Add('FEDERATED ADMIN');
      FPrivsGlobal.Add('READ_ONLY ADMIN');
      FPrivsGlobal.Add('REPLICATION MASTER ADMIN');
      FPrivsGlobal.Add('REPLICATION SLAVE ADMIN');
      FPrivsGlobal.Add('SET USER');
    end;
    if Version >= 100509 then begin
      FPrivsGlobal.Add('SLAVE MONITOR');
    end;
    if Version >= 100304 then begin
      FPrivsTable.Add('DELETE HISTORY');
    end;
  end;

  // Add privileges not known above, e.g. dynamic privileges in MySQL 8+ like SHOW_ROUTINE,
  // or SHOW CREATE ROUTINE in MariaDB 11.3+
  if Version >= 40100 then try
    ServerPrivs := FConnection.GetResults('SHOW PRIVILEGES');
    while not ServerPrivs.Eof do begin
      PrivName := UpperCase(Trim(ServerPrivs.Col('Privilege')));
      PrivContext := ServerPrivs.Col('Context');
      if (PrivName <> '')
        and (PrivName <> 'USAGE')
        and (PrivName <> 'PROXY') // See TODO above
        and (PrivName <> 'GRANT OPTION') // Handled as "GRANT"
        and (FPrivsGlobal.IndexOf(PrivName) = -1)
        and (FPrivsDb.IndexOf(PrivName) = -1)
        and (FPrivsTable.IndexOf(PrivName) = -1)
        and (FPrivsRoutine.IndexOf(PrivName) = -1)
        and (FPrivsColumn.IndexOf(PrivName) = -1)
        then begin
        if ContainsText(PrivContext, 'Functions') or ContainsText(PrivContext, 'Procedures') then
          FPrivsRoutine.Add(PrivName)
        else if ContainsText(PrivContext, 'Tables') then
          FPrivsTable.Add(PrivName)
        else if ContainsText(PrivContext, 'Databases') then
          FPrivsDb.Add(PrivName)
        else begin
          FPrivsGlobal.Add(PrivName);
          if (PrivsRead.IndexOf(PrivName) = -1) and (PrivsWrite.IndexOf(PrivName) = -1) and (PrivsAdmin.IndexOf(PrivName) = -1) then
            PrivsAdmin.Add(PrivName);
        end;
      end;
      ServerPrivs.Next;
    end;
    ServerPrivs.Free;
  except
    on E:EDbError do;
  end;

  FPrivsTable.AddStrings(FPrivsColumn);
  FPrivsDb.AddStrings(FPrivsTable);
  FPrivsDb.AddStrings(FPrivsRoutine);
  FPrivsGlobal.AddStrings(FPrivsDb);

  FPrivsGlobal.Sorted := False;
  FPrivsGlobal.CustomSort(ComparePrivs);
  FPrivsDb.Sorted := False;
  FPrivsDb.CustomSort(ComparePrivs);
  FPrivsTable.Sorted := False;
  FPrivsTable.CustomSort(ComparePrivs);
  FPrivsRoutine.Sorted := False;
  FPrivsRoutine.CustomSort(ComparePrivs);
  FPrivsColumn.Sorted := False;
  FPrivsColumn.CustomSort(ComparePrivs);


  // Load user@host list
  try

    tmp := FConnection.GetSessionVariable('skip_name_resolve');
    SkipNameResolve := LowerCase(tmp) = 'on';

    // Peek into user table structure, and find out where the password hash is stored
    UserTableColumns := FConnection.GetCol('SHOW COLUMNS FROM '+FConnection.QuoteIdent('mysql')+'.'+FConnection.QuoteIdent('user'));
    HasPassword := UserTableColumns.IndexOf('password') > -1;
    HasAuthString := UserTableColumns.IndexOf('authentication_string') > -1;
    FHasIsRole := UserTableColumns.IndexOf('is_role') > -1;
    FHasDefaultRole := UserTableColumns.IndexOf('default_role') > -1;
    FHasPlugin := UserTableColumns.IndexOf('plugin') > -1;
    if HasPassword and (not HasAuthString) then
      PasswordExpr := 'password'
    else if (not HasPassword) and HasAuthString then
      PasswordExpr := 'authentication_string'
    else if HasPassword and HasAuthString then
      PasswordExpr := 'IF(LENGTH(password)>0, password, authentication_string)'
    else
      Raise Exception.Create(_('No password hash column available'));
    PasswordExpr := PasswordExpr + ' AS ' + FConnection.QuoteIdent('password');
    IsRoleExpr := IfThen(FHasIsRole, 'is_role', FConnection.EscapeString('N')+' AS is_role');
    DefaultRoleExpr := IfThen(FHasDefaultRole, 'default_role', FConnection.EscapeString('')+' AS default_role');
    PluginExpr := IfThen(FHasPlugin, 'plugin', FConnection.EscapeString('')+' AS plugin');
    if FConnection.SqlProvider.Has(qGetAuthPlugins) then
      FPlugins := FConnection.GetCol(FConnection.SqlProvider.GetSql(qGetAuthPlugins))
    else
      FPlugins := TStringList.Create;

    Users := FConnection.GetResults(
      'SELECT '+
      FConnection.QuoteIdent('user') + ', ' +
      FConnection.QuoteIdent('host') + ', ' +
      PasswordExpr + ', ' +
      IsRoleExpr + ', ' +
      DefaultRoleExpr + ', ' +
      PluginExpr + ' ' +
      'FROM '+FConnection.QuoteIdent('mysql')+'.'+FConnection.QuoteIdent('user')
      );
    FUsers := TUserList.Create(True);
    ValueListEditorRoles.Strings.Clear;
    while not Users.Eof do begin
      U := TUser.Create;
      U.Username := Users.Col('user');
      U.Host := Users.Col('host');
      U.Password := Users.Col('password');
      U.IsRole := UpperCase(Users.Col('is_role')) = 'Y';
      U.DefaultRole := Users.Col('default_role');
      U.Plugin := Users.Col('plugin');
      U.Problem := upNone;
      if U.IsUser then begin
        if Length(U.Password) = 0 then
          U.Problem := upEmptyPassword;
        PasswordLengthMatters := ExecRegExpr('(mysql_native_password|mysql_old_password)', U.Plugin) or (not FHasPlugin);
        PasswordLengthValid := Byte(Length(U.Password)) in [0, 16, 41];
        if PasswordLengthMatters and (not PasswordLengthValid) then
          U.Problem := upInvalidPasswordLen
        else if SkipNameResolve and U.HostRequiresNameResolve then
          U.Problem := upSkipNameResolve;
      end;
      FUsers.Add(U);
      Users.Next;
    end;

    RefreshListUsers;
    FPrivObjects := TPrivObjList.Create(TPrivComparer.Create, True);
    Modified := False;
    PluginModified := False;
    FAdded := False;
    tabRoles.TabVisible := FHasIsRole;
    listUsers.OnFocusChanged(listUsers, listUsers.FocusedNode, listUsers.FocusedColumn);
  except
    on E:EDbError do begin
      ErrorDialog(E.Message);
      // Closing form in OnShow does not work. Instead, do that in listUsers.OnBeforePaint.
    end;
  end;
end;


procedure TUserManagerForm.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  // Try to unfocus user item. If not done, user clicked "Cancel"
  listUsers.FocusedNode := nil;
  CanClose := not Assigned(listUsers.FocusedNode);
end;


procedure TUserManagerForm.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  // Free user list and list of available priv names
  FreeAndNil(FUsers);
  FreeAndNil(FPrivObjects);
  FreeAndNil(FPrivsGlobal);
  FreeAndNil(FPrivsDb);
  FreeAndNil(FPrivsTable);
  FreeAndNil(FPrivsRoutine);
  FreeAndNil(FPrivsColumn);
end;


procedure TUserManagerForm.SetModified(Value: Boolean);
begin
  FModified := Value;
  btnSave.Enabled := FModified;
  btnDiscard.Enabled := FModified and (not FAdded);
  btnDiscard.Cancel := False;
  btnCancel.Cancel := False;
  btnDiscard.Cancel := btnDiscard.Enabled;
  btnCancel.Cancel := not btnDiscard.Enabled;
  listUsers.Invalidate;
end;

procedure TUserManagerForm.SetPluginModified(Value: Boolean);
var
  User: PUser;
begin
  if not Assigned(listUsers.FocusedNode) then
    Exit;
  FPluginModified := Value;
  if not FAdded then begin
    lblPasswordHint.Visible := FPluginModified;
    if Value then begin
      User := listUsers.GetNodeData(listUsers.FocusedNode);
      User.Password := '';
      editPassword.TextHint := '';
    end;
  end;
end;


procedure TUserManagerForm.Modification(Sender: TObject);
var
  User: PUser;
begin
  if not Assigned(listUsers.FocusedNode) then
    Exit;
  if TWinControl(Sender).Parent = tabLimitations then begin
    // Any TUpDown triggers a OnChange event on its TEdit when the UpDown gets painted
    User := listUsers.GetNodeData(listUsers.FocusedNode);
    Modified := Modified
      or (spinMaxQueries.Value <> User.MaxQueries)
      or (spinMaxUpdates.Value <> User.MaxUpdates)
      or (spinMaxConnections.Value <> User.MaxConnections)
      or (spinMaxUserConnections.Value <> User.MaxUserConnections);
  end else begin
    Modified := True;
  end;
end;


procedure TUserManagerForm.udMaxQueriesClick(Sender: TObject; Button: TUDBtnType);
begin
  Modification(Sender);
end;


procedure TUserManagerForm.ValueListEditorRolesGetPickList(Sender: TObject;
  const KeyName: string; Values: TStrings);
begin
  Values.Add(TUser.RoleNo);
  Values.Add(TUser.RoleYes);
  Values.Add(TUser.RoleYesAdmin);
end;

procedure TUserManagerForm.ValueListEditorRolesSelectCell(Sender: TObject;
  aCol, aRow: Integer; var CanSelect: Boolean);
begin
  // Disallow assigning a role to itself
  if (aRow <= 0) or (aRow > ValueListEditorRoles.Strings.Count) then
    Exit;
  ValueListEditorRoles.ItemProps[aRow-1].EditStyle := esPickList;
end;

procedure TUserManagerForm.ValueListEditorRolesSetEditText(Sender: TObject;
  ACol, ARow: Integer; const Value: string);
var
  User: PUser;
begin
  User := listUsers.GetNodeData(listUsers.FocusedNode);
  if Assigned(User) and (User.Roles.CommaText <> ValueListEditorRoles.Strings.CommaText) then
    Modification(Sender);
end;

procedure TUserManagerForm.listUsersAfterPaint(Sender: TBaseVirtualTree; TargetCanvas: TCanvas);
begin
  // Background painting for sorted column
  MainForm.AnyGridAfterPaint(Sender, TargetCanvas);
end;


procedure TUserManagerForm.listUsersBeforePaint(Sender: TBaseVirtualTree; TargetCanvas: TCanvas);
var
  VT: TLazVirtualStringTree;
begin
  // If Form.OnShow failed to get the list of users, close form from here.
  if not Assigned(FUsers) then
    Close
end;


procedure TUserManagerForm.RefreshListUsers;
begin
  // Users may have got new or removed ones - reinit nodes.
  listUsers.Clear;
  listUsers.RootNodeCount := FUsers.Count;
  listUsers.FocusedNode := nil;
  listUsers.ClearSelection;
end;


procedure TUserManagerForm.listUsersFocusChanging(Sender: TBaseVirtualTree; OldNode,
  NewNode: PVirtualNode; OldColumn, NewColumn: TColumnIndex; var Allowed: Boolean);
begin
  // Allow selecting a user? Also, set allowed to false if new node is the same as
  // the old one, otherwise OnFocusChanged will be triggered.
  Allowed := (NewNode <> OldNode) and (not Assigned(NewNode) or (not (vsDisabled in NewNode.States)));
  if Allowed and FModified then begin
    case MessageDialog(_('Save modified user?'), mtConfirmation, [mbYes, mbNo, mbCancel]) of
      mrYes: begin
        btnSave.Click;
        Allowed := not FModified;
      end;
      mrNo: begin
        Allowed := True;
        Modified := False;
        PluginModified := False;
        if FAdded then
          btnDeleteUser.Click;
      end;
      mrCancel: Allowed := False;
    end;
  end;
end;


procedure TUserManagerForm.listUsersFocusChanged(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex);
var
  P, Ptmp, PCol: TPrivObj;
  User: PUser;
  UserHost, UserHostRx, Msg, CreateUser, RxQuotes: String;
  Grants, AllPNames, Cols, RoleNames, DefaultRoles: TStringList;
  rxTemp, rxGrant: TRegExpr;
  i, j: Integer;
  UserSelected: Boolean;
  Obj: TDBObject;
begin
  // Parse and display privileges of focused user
  listUsers.TrySetFocus; // Steal focus from roles, prevents empty cell bug
  UserSelected := Assigned(Node);
  User := nil;
  FPrivObjects.Clear;
  Caption := MainForm.actUserManager.Caption;
  // Credentials tab
  editUsername.Clear;
  editFromHost.Clear;
  editPassword.Clear;
  editPassword.TextHint := '';
  editRepeatPassword.Clear;
  comboPlugins.Items.Clear;
  comboPlugins.Items.Add(_('None'));
  comboPlugins.Items.AddStrings(FPlugins);
  comboPlugins.ItemIndex := 0;
  comboDefaultRole.Items.Clear;
  comboDefaultRole.Items.Add(_('None'));
  FUsers.GetRoleNames(comboDefaultRole.Items);
  comboDefaultRole.ItemIndex := 0;
  // Limitations tab
  spinMaxQueries.Value := 0;
  spinMaxUpdates.Value := 0;
  spinMaxConnections.Value := 0;
  spinMaxUserConnections.Value := 0;
  // SSL tab
  comboSSL.ItemIndex := 0;
  comboSSL.OnChange(Sender);
  editCipher.Clear;
  editIssuer.Clear;
  editSubject.Clear;
  // Page control
  tabPrivileges.Caption := _('Privileges');
  tabRoles.Caption := _('Roles');

  // All possible quote chars, escaped for RegExpr. Todo: use in all relevant expressions.
  RxQuotes := '['+QuoteRegExprMetaChars(FConnection.QuoteChars + FConnection.StringQuoteChar)+']';

  if UserSelected then begin
    User := Sender.GetNodeData(Node);
    UserHost := FConnection.EscapeString(User.Username);
    UserHostRx := RxQuotes + '?' + QuoteRegExprMetaChars(User.Username) + RxQuotes + '?';
    if User.IsUser then begin
      UserHost := UserHost + '@' + FConnection.EscapeString(User.Host);
      UserHostRx := UserHostRx + '@' + RxQuotes + '?' + QuoteRegExprMetaChars(User.Host) + RxQuotes + '?';
    end;
    editUsername.Text := User.Username;
    editFromHost.Text := User.Host;
    i := comboPlugins.Items.IndexOf(User.Plugin);
    if i > -1 then
      comboPlugins.ItemIndex := i;
    i := comboDefaultRole.Items.IndexOf(User.DefaultRole);
    if i > -1 then
      comboDefaultRole.ItemIndex := i;

    Caption := Caption + ' - ' + User.Username;

    AllPNames := TStringList.Create;
    AllPNames.AddStrings(FPrivsGlobal);
    AllPNames.AddStrings(FPrivsDb);
    AllPNames.AddStrings(FPrivsTable);
    AllPNames.AddStrings(FPrivsRoutine);
    AllPNames.AddStrings(FPrivsColumn);

    // New or existing user mode
    if FAdded then begin
      if Assigned(FCloneGrants) then begin
        Grants := TStringList.Create;
        Grants.AddStrings(FCloneGrants);
      end else begin
        Grants := TStringList.Create;
        Grants.Add('GRANT USAGE ON *.* TO '+UserHost);
      end;
    end else try
      Grants := FConnection.GetCol('SHOW GRANTS FOR '+UserHost);
    except
      on E:EDbError do begin
        Msg := E.Message;
        if FConnection.LastErrorCode = ER_NONEXISTING_GRANT then begin
          // Disable this user node lately, for old server which do not show skip-name-resolve variable
          Msg := Msg + CRLF + CRLF + f_('Starting the server without %s may solve this issue.', ['--skip-name-resolve']);
          User.Problem := upUnknown;
          Node.States := Node.States + [vsDisabled];
        end;
        MessageDialog(Msg, mtError, [mbOK]);
        FModified := False;
        FPluginModified := False;
        SelectNode(listUsers, nil);
        Exit;
      end;
    end;

    { GRANT USAGE ON *.* TO 'newbie'@'%' IDENTIFIED BY PASSWORD '*99D8973ECC09819DF81624F051BFF4FC6695140B' REQUIRE (NONE | ssl_option [[AND] ssl_option] ...) WITH GRANT OPTION
    GRANT SELECT ON `avtoserver`.* TO 'newbie'@'%'
    GRANT SELECT, SELECT (Enter (column) name), INSERT, INSERT (Enter (column) name), UPDATE, UPDATE (Enter (column) name), DELETE, CREATE ON `avtoserver`.`avtomodel` TO 'newbie'@'%'
    GRANT EXECUTE, ALTER ROUTINE ON PROCEDURE `pulle`.`f_procedure` TO 'newbie'@'%' }
    rxTemp := TRegExpr.Create;
    rxTemp.ModifierI := True;
    rxGrant := TRegExpr.Create;
    rxGrant.ModifierI := True;
    rxGrant.Expression := '^GRANT\s+(.+)\s+ON\s+((TABLE|FUNCTION|PROCEDURE)\s+)?(\*|[`"]([^`"]+)[`"])\.(\*|[`"]([^`"]+)[`"])\s+TO\s+\S+(\s+IDENTIFIED\s+BY\s+(PASSWORD)?\s+''?([^'']+)''?)?(\s+.+)?$';

    for i:=0 to Grants.Count-1 do begin
      // Find selected priv objects via regular expression
      if rxGrant.Exec(Grants[i]) then begin
        P := TPrivObj.Create;
        P.GrantCode := Grants[i];
        P.Added := FAdded;
        FPrivObjects.Add(P);

        if (rxGrant.Match[4] = '*') and (rxGrant.Match[6] = '*') then begin
          P.DBObj.NodeType := lntNone;
          P.AllPrivileges := FPrivsGlobal;
          // http://dev.mysql.com/doc/refman/5.7/en/show-grants.html
          // As of MySQL 5.7.6, SHOW GRANTS output does not include IDENTIFIED BY PASSWORD clauses.
          // Use the SHOW CREATE USER statement instead. See Section 14.7.5.12, "SHOW CREATE USER Syntax".
          if (FConnection.Parameters.IsMySQL(False) and (FConnection.ServerVersionInt < 50706))
            or (not FConnection.Parameters.IsMySQL(False)) then begin
            if not FAdded then begin
              editPassword.TextHint := FConnection.UnescapeString(rxGrant.Match[10]);
              // Set password for changed user, to silence the error message about invalid length
              User.Password := editPassword.TextHint;
            end else begin
              // Set password for cloned user
              User.Password := FConnection.UnescapeString(rxGrant.Match[10]);
              editPassword.Text := User.Password;
              editRepeatPassword.Text := User.Password;
              editPassword.Modified := True;
            end;
          end;
        end else if (rxGrant.Match[6] = '*') then begin
          P.DBObj.NodeType := lntDb;
          P.DBObj.Database := rxGrant.Match[5];
          P.AllPrivileges := FPrivsDb;
        end else begin
          P.DBObj.Database := rxGrant.Match[5];
          P.DBObj.Name := rxGrant.Match[7];
          if UpperCase(rxGrant.Match[3]) = 'FUNCTION' then begin
            P.DBObj.NodeType := lntFunction;
            P.AllPrivileges := FPrivsRoutine;
          end else if (UpperCase(rxGrant.Match[3]) = 'PROCEDURE') then begin
            P.DBObj.NodeType := lntProcedure;
            P.AllPrivileges := FPrivsRoutine;
          end else begin
            Obj := P.DBObj.Connection.FindObject(P.DBObj.Database, P.DBObj.Name);
            if (Obj <> nil) and (Obj.NodeType = lntView) then
              P.DBObj.NodeType := lntView
            else
              P.DBObj.NodeType := lntTable;
            P.AllPrivileges := FPrivsTable;
          end;
        end;

        // MySQL 8+ returns dynamic privileges in a separate GRANT line for the same object.
        // Merge these into the already existing object.
        for Ptmp in FPrivObjects do begin
          if (Ptmp <> P)
            and (Ptmp.DBObj.NodeType = P.DBObj.NodeType)
            and (Ptmp.DBObj.Database = P.DBObj.Database)
            and (Ptmp.DBObj.Name = P.DBObj.Name) then begin
            Ptmp.GrantCode := Ptmp.GrantCode + sLineBreak + P.GrantCode;
            // Delete by reference: Remove() would find and free Ptmp, as the comparer matches by db object
            for j:=FPrivObjects.Count-1 downto 0 do begin
              if FPrivObjects[j] = P then begin
                FPrivObjects.Delete(j);
                Break;
              end;
            end;
            P := Ptmp;
            Break;
          end;
        end;

        // Find selected privileges
        { USAGE
          SELECT, SELECT (id, colname), INSERT, INSERT (id, colname), UPDATE, UPDATE (colname), DELETE, CREATE
          EXECUTE, ALTER ROUTINE }
        if rxGrant.Match[1] = 'ALL PRIVILEGES' then begin
          P.OrgPrivs.AddStrings(P.AllPrivileges);
          P.OrgPrivs.Delete(P.OrgPrivs.IndexOf('GRANT'));
        end else begin
          rxTemp.Expression := '\b('+Implode('|', AllPnames)+')(\s+\(([^\)]+)\))?,';
          if rxTemp.Exec(rxGrant.Match[1]+',') then while True do begin
            if rxTemp.Match[3] = '' then
              P.OrgPrivs.Add(rxTemp.Match[1])
            else begin
              // Find previously created column priv or create new one
              Cols := Explode(',', rxTemp.Match[3]);
              for j:=0 to Cols.Count-1 do begin
                PCol := nil;
                for Ptmp in FPrivObjects do begin
                  if (Ptmp.DBObj.NodeType=lntColumn)
                    and (Ptmp.DBObj.Database=P.DBObj.Database)
                    and (Ptmp.DBObj.Name=P.DBObj.Name)
                    and (Ptmp.DBObj.Column=Trim(Cols[j])) then begin
                    PCol := Ptmp;
                    break;
                  end;
                end;
                if PCol = nil then begin
                  PCol := TPrivObj.Create;
                  PCol.DBObj.NodeType := lntColumn;
                  PCol.DBObj.Database := P.DBObj.Database;
                  PCol.DBObj.Name := P.DBObj.Name;
                  PCol.DBObj.Column := FConnection.DeQuoteIdent(Trim(Cols[j]));
                  PCol.AllPrivileges := FPrivsColumn;
                  FPrivObjects.Add(PCol);
                end;
                PCol.OrgPrivs.Add(rxTemp.Match[1]);
                PCol.GrantCode := PCol.GrantCode + rxTemp.Match[1] + ' ('+Trim(Cols[j])+')' + ', ';
              end;
              Cols.Free;

            end;
            if not rxTemp.ExecNext then
              break;
          end;

        end;

        User.ParseSettings(rxGrant.Match[11], P);

        if (P.OrgPrivs.Count = 0) and (P.DBObj.NodeType = lntTable) then
          FPrivObjects.Remove(P);
      end;
    end;

    // Find roles assigned to user or role:
    // GRANT role_admin TO 'root'@'127.0.0.1';
    // GRANT 'role space' TO 'root'@'127.0.0.1';
    // GRANT role_space to 'role_admin' WITH ADMIN OPTION;
    DefaultRoles := FUsers.GetDefaultRoles(User^);
    User.Roles.Assign(DefaultRoles);
    RoleNames := FUsers.GetRoleNames;
    for i:=0 to RoleNames.Count-1 do begin
      RoleNames[i] := QuoteRegExprMetaChars(RoleNames[i]);
    end;
    rxGrant.Expression := '^GRANT\s+'+RxQuotes+'?('+Implode('|', RoleNames)+')'+RxQuotes+'?\s+'+
      'TO\s+'+UserHostRx+'(\s+WITH ADMIN OPTION)?$';
    for i:=0 to Grants.Count-1 do begin
      // Find selected priv objects via regular expression
      if not rxGrant.Exec(Grants[i]) then begin
        Continue;
      end;
      j := User.Roles.IndexOfName(rxGrant.Match[1]);
      if j > -1 then begin
        if rxGrant.MatchLen[2] > 0 then
          User.Roles.ValueFromIndex[j] := User.RoleYesAdmin
        else
          User.Roles.ValueFromIndex[j] := User.RoleYes;
      end;
    end;
    ValueListEditorRoles.BeginUpdate;
    ValueListEditorRoles.Strings.Assign(User.Roles);
    ValueListEditorRoles.EndUpdate;
    DefaultRoles.Free;

    // Parse general user options
    CreateUser := '';
    if User.IsUser then try
      CreateUser := FConnection.GetVar('SHOW CREATE USER '+UserHost);
      User.ParseSettings(CreateUser, nil);
    except
      on E:EDbError do;
    end;

    spinMaxQueries.Value := User.MaxQueries;
    spinMaxUpdates.Value := User.MaxUpdates;
    spinMaxConnections.Value := User.MaxConnections;
    spinMaxUserConnections.Value := User.MaxUserConnections;
    comboSSL.ItemIndex := User.SSL;
    comboSSL.OnChange(comboSSL);
    editCipher.Text := User.Cipher;
    editIssuer.Text := User.Issuer;
    editSubject.Text := User.Subject;
    tabPrivileges.Caption := _('Privileges') + ' (' + FPrivObjects.Count.ToString + ')';
    tabRoles.Caption := _('Roles') + ' (' + User.AssignedRolesCount.ToString + ')';


    // Generate grant code for column privs by hand
    for Ptmp in FPrivObjects do begin
      if Ptmp.DBObj.NodeType = lntColumn then begin
        Ptmp.GrantCode := 'GRANT ' + Copy(Ptmp.GrantCode, 1, Length(Ptmp.GrantCode)-2) + ' ON ' +
          Ptmp.DBObj.QuotedDatabase + '.' +
          Ptmp.DBObj.QuotedName +
          ' TO ' + UserHost;
      end;
      // Flag all privs as added, so "Save" action applies them
      if Assigned(FCloneGrants) then
        Ptmp.AddedPrivs.AddStrings(Ptmp.OrgPrivs);
    end;

    FPrivObjects.Sort;
    rxGrant.Free;
    rxTemp.Free;
    FreeAndNil(Grants);
    FreeAndNil(FCloneGrants);
    FreeAndNil(AllPnames);
  end;

  // Populate privilege tree
  Modified := False;
  PluginModified := False;
  treePrivs.FocusedNode := nil;
  treePrivs.Clear;
  treePrivs.RootNodeCount := FPrivObjects.Count;
  treePrivs.InvalidateChildren(nil, True);
  treePrivs.Invalidate;

  // Enable input boxes
  lblUsername.Enabled := UserSelected and User.IsUser;
  editUsername.Enabled := UserSelected and User.IsUser;
  lblFromHost.Enabled := UserSelected and User.IsUser;
  editFromHost.Enabled := UserSelected and User.IsUser;
  lblPassword.Enabled := UserSelected and User.IsUser;
  editPassword.Enabled := UserSelected and User.IsUser;
  lblRepeatPassword.Enabled := UserSelected and User.IsUser;
  editRepeatPassword.Enabled := UserSelected and User.IsUser;
  comboPlugins.Enabled := UserSelected and User.IsUser and FHasPlugin;
  lblPlugin.Enabled := comboPlugins.Enabled;
  comboDefaultRole.Enabled := UserSelected and User.IsUser and FHasDefaultRole;
  lblDefaultRole.Enabled := comboDefaultRole.Enabled;
  tabCredentials.Enabled := UserSelected;
  lblMaxQueries.Enabled := UserSelected and User.IsUser and (FConnection.ServerVersionInt >= 40002);

  tabLimitations.Enabled := UserSelected and User.IsUser;
  spinMaxQueries.Enabled := lblMaxQueries.Enabled;
  lblMaxUpdates.Enabled := lblMaxQueries.Enabled;
  spinMaxUpdates.Enabled := lblMaxQueries.Enabled;
  lblMaxConnections.Enabled := lblMaxQueries.Enabled;
  spinMaxConnections.Enabled := lblMaxQueries.Enabled;
  lblMaxUserConnections.Enabled := UserSelected and User.IsUser and (FConnection.ServerVersionInt >= 50003);
  spinMaxUserConnections.Enabled := lblMaxUserConnections.Enabled;

  tabSSL.Enabled := UserSelected and User.IsUser;
  comboSSL.Enabled := UserSelected and User.IsUser;

  btnAddObject.Enabled := UserSelected;
  btnDeleteUser.Enabled := UserSelected;
  btnCloneUser.Enabled := UserSelected and (not FAdded) and User.IsUser;

  // Ensure the warning hint is displayed or cleared. This is not done when the dialog shows up.
  listUsers.OnHotChange(Sender, nil, Node);
end;


procedure TUserManagerForm.listUsersGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
var
  User: PUser;
begin
  if Column <> 0 then
    Exit;
  User := Sender.GetNodeData(Node);
  case Kind of
    ikNormal, ikSelected: begin
      if User.IsUser then
        ImageIndex := ICONINDEX_USER
      else
        ImageIndex := ICONINDEX_ROLE;
    end;
    ikOverlay: begin
      if User.Password = '' then
        ImageIndex := 161;
      if FModified and (Node = Sender.FocusedNode) then
        ImageIndex := 162;
    end;
  end;
end;


procedure TUserManagerForm.listUsersGetNodeDataSize(Sender: TBaseVirtualTree;
  var NodeDataSize: Integer);
begin
  NodeDataSize := SizeOf(TUser);
end;


procedure TUserManagerForm.listUsersGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; TextType: TVSTTextType; var CellText: string);
var
  User: PUser;
begin
  if not Assigned(FUsers) then
    Exit;
  User := Sender.GetNodeData(Node);
  case Column of
    0: CellText := User.Username;
    1: CellText := User.Host;
    2: CellText := User.Plugin;
  end;
end;


procedure TUserManagerForm.listUsersHeaderClick(Sender: TVTHeader; HitInfo: TVTHeaderHitInfo);
begin
  Mainform.AnyGridHeaderClick(Sender, HitInfo);
end;


procedure TUserManagerForm.listUsersHotChange(Sender: TBaseVirtualTree; OldNode,
  NewNode: PVirtualNode);
var
  Node: PVirtualNode;
  User: PUser;
  Msg: String;
begin
  // Display warning hint for problematic stuff in the lower left corner.
  Node := NewNode;
  if not Assigned(Node) then
    Node := Sender.FocusedNode;
  Msg := '';
  if Assigned(Node) then begin
    User := Sender.GetNodeData(Node);
    Msg := '';
    case User.Problem of
      upEmptyPassword:
        Msg := _('This user has an empty password.');
      upInvalidPasswordLen:
        Msg := f_('This user is inactive due to an invalid length of its encrypted password. Please fix that in the %s table.', ['mysql.user']);
      upSkipNameResolve:
        Msg := f_('This user is inactive due to having a host name, while the server runs with %s.', ['--skip-name-resolve']);
      upUnknown:
        Msg := _('This user is inactive due to some unknown reason.');
    end;
  end;
  lblWarning.Caption := Msg;
end;


procedure TUserManagerForm.listUsersCompareNodes(Sender: TBaseVirtualTree;
  Node1, Node2: PVirtualNode; Column: TColumnIndex; var Result: Integer);
begin
  Mainform.AnyGridCompareNodes(Sender, Node1, Node2, Column, Result);
end;


procedure TUserManagerForm.listUsersInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
var
  User: PUser;
begin
  User := Sender.GetNodeData(Node);
  User^ := FUsers[Node.Index];
  if not (User.Problem in [upNone, upEmptyPassword]) then
    Include(InitialStates, ivsDisabled);
end;


function TUserManagerForm.GetPrivByNode(Node: PVirtualNode): TPrivObj;
begin
  // Return priv object by node
  if treePrivs.GetNodeLevel(Node) = 0 then
    Result := FPrivObjects[Node.Index]
  else
    Result := FPrivObjects[Node.Parent.Index];
end;


procedure TUserManagerForm.treePrivsChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  P: TPrivObj;
  idxO, idxA, idxD: Integer;
  PrivName: String;
begin
  // Checked some privilege check box
  case Sender.GetNodeLevel(Node) of
    0: begin
      Sender.Expanded[Node] := True;
      Sender.Invalidate;
    end;
    1: begin
      Modification(Sender);
      P := GetPrivByNode(Node);
      PrivName := P.AllPrivileges[Node.Index];
      idxO := P.OrgPrivs.IndexOf(PrivName);
      idxA := P.AddedPrivs.IndexOf(PrivName);
      idxD := P.DeletedPrivs.IndexOf(PrivName);
      if idxA > -1 then
        P.AddedPrivs.Delete(idxA);
      if idxD > -1 then
        P.DeletedPrivs.Delete(idxD);
      if (Node.CheckState in CheckedStates) and (idxO = -1) then
        P.AddedPrivs.Add(PrivName);
      if (not (Node.CheckState in CheckedStates)) and (idxO > -1) then
        P.DeletedPrivs.Add(PrivName);
    end;
  end;
end;


procedure TUserManagerForm.treePrivsExpanded(Sender: TBaseVirtualTree; Node: PVirtualNode);
var
  n: PVirtualNode;
begin
  // Collapse all uninvolved tree nodes, keeping the tree usable
  n := Sender.GetFirstChild(Node.Parent);
  while Assigned(n) do begin
    Sender.Expanded[n] := n = Node;
    n := Sender.GetNextSibling(n);
  end;
  // Init out-of-view children of expanded node, to keep checked state in sync.
  // Note that ReinitChildren is limited to visible nodes only, which we don't want here.
  Sender.ReinitChildren(Node, True);
end;


procedure TUserManagerForm.treePrivsGetImageIndex(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Kind: TVTImageKind; Column: TColumnIndex; var Ghosted: Boolean; var ImageIndex: Integer);
begin
  // Icon for privilege
  if Sender.GetNodeLevel(Node) <> 0 then
    Exit;
  case Kind of
    ikNormal, ikSelected:
      ImageIndex := FPrivObjects[Node.Index].DBObj.ImageIndex;
    ikOverlay: begin
      if FPrivObjects[Node.Index].Added then
        ImageIndex := 163;
    end;
  end;
end;


procedure TUserManagerForm.treePrivsGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
  Column: TColumnIndex; TextType: TVSTTextType; var CellText: string);
var
  p: TPrivObj;
begin
  // Display priv object text
  p := GetPrivByNode(Node);
  case Sender.GetNodeLevel(Node) of
    0: begin
      case p.DBObj.NodeType of
        lntNone:
          CellText := _('Global privileges');
        lntDb:
          CellText := _('Database')+': '+p.DBObj.Database;
        lntTable, lntView, lntProcedure, lntFunction:
          CellText := p.DBObj.ObjType+': '+p.DBObj.Database+'.'+p.DBObj.Name;
        lntColumn:
          CellText := p.DBObj.ObjType+': '+p.DBObj.Database+'.'+p.DBObj.Name+'.'+p.DBObj.Column;
      end;
    end;
    1: CellText := p.AllPrivileges[Node.Index];
  end;
end;


procedure TUserManagerForm.treePrivsInitChildren(Sender: TBaseVirtualTree; Node: PVirtualNode;
  var ChildCount: Cardinal);
begin
  if Sender.GetNodeLevel(Node) = 0 then
    ChildCount := FPrivObjects[Node.Index].AllPrivileges.Count;
end;


procedure TUserManagerForm.treePrivsInitNode(Sender: TBaseVirtualTree; ParentNode,
  Node: PVirtualNode; var InitialStates: TVirtualNodeInitStates);
var
  p: TPrivObj;
begin
  Node.CheckType := ctTriStateCheckBox;
  p := GetPrivByNode(Node);
  case Sender.GetNodeLevel(Node) of
    0: begin
      // Display plus/minus button
      Include(InitialStates, ivsHasChildren);
      // AutoOptions.toAutoTristateTracking does a good job but it does not auto-check parent nodes when initializing
      if p.OrgPrivs.Count = 0 then
        Node.CheckState := csUncheckedNormal
      else if p.OrgPrivs.Count < p.AllPrivileges.Count then
        Node.CheckState := csMixedNormal
      else
        Node.CheckState := csCheckedNormal;
    end;
    1: begin
      // Added objects have some basic added privs, others only have original privs.
      Node.CheckState := csUncheckedNormal;
      if (p.OrgPrivs.IndexOf(p.AllPrivileges[Node.Index]) > -1)
        or (p.AddedPrivs.IndexOf(p.AllPrivileges[Node.Index]) > -1) then
        Node.CheckState := csCheckedNormal;
    end;
  end;
end;


procedure TUserManagerForm.treePrivsPaintText(Sender: TBaseVirtualTree; const TargetCanvas: TCanvas;
  Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType);
var
  PrivName: String;
begin
  // Colors for privilege names
  if (Sender.GetNodeLevel(Node) = 1) and (not (vsSelected in Node.States)) then begin
    PrivName := FPrivObjects[Node.Parent.Index].AllPrivileges[Node.Index];
    if PrivsRead.IndexOf(PrivName) > -1 then
      TargetCanvas.Font.Color := FColorReadPriv
    else if PrivsWrite.IndexOf(PrivName) > -1 then
      TargetCanvas.Font.Color := FColorWritePriv
    else if PrivsAdmin.IndexOf(PrivName) > -1 then
      TargetCanvas.Font.Color := FColorAdminPriv;
  end;
end;


procedure TUserManagerForm.menuItemUserClick(Sender: TObject);
var
  P: TPrivObj;
  User: TUser;
  OldUser: PUser;
  NewHost, NewPassword, NewUsername: String;
begin
  // Create new or clone existing user
  if Sender = btnCloneUser then begin
    FCloneGrants := TStringList.Create;
    for P in FPrivObjects do
      FCloneGrants.AddText(P.GrantCode); // May contain multiple lines, see merged MySQL 8 grants
    OldUser := listUsers.GetNodeData(listUsers.FocusedNode);
    NewHost := OldUser.Host;
    NewUsername := OldUser.Username;
    NewPassword := OldUser.Password;
  end else begin
    NewHost := 'localhost';
    NewUsername := _('Unnamed');
    NewPassword := '';
  end;
  // Try to unfocus current user which triggers saving modifications.
  listUsers.FocusedNode := nil;
  if Assigned(listUsers.FocusedNode) then
    Exit;
  User := TUser.Create;
  User.Username := NewUsername;
  User.Host := NewHost;
  User.Password := NewPassword;
  FUsers.Add(User);
  FAdded := True;
  RefreshListUsers;
  SelectUserNode(User);
  Modified := True;
  // Focus the user name entry box.
  PageControlSettings.ActivePage := tabCredentials;
  editUserName.TrySetFocus;
end;


procedure TUserManagerForm.menuItemRoleClick(Sender: TObject);
var
  RoleName, CreateRole: String;
  User: TUser;
begin
  // Try to unfocus current user which triggers saving modifications.
  listUsers.FocusedNode := nil;
  if Assigned(listUsers.FocusedNode) then
    Exit;

  // Add role
  RoleName := '';
  if not InputQuery(_('Create role'), _('Role name'), RoleName) then
    Exit;

  try
    CreateRole := FConnection.SqlProvider.GetSql(qCreateRole, [FConnection.EscapeString(RoleName)]);
    FConnection.Query(CreateRole);
    User := TUser.Create;
    User.Username := RoleName;
    User.IsRole := True;
    FUsers.Add(User);
    RefreshListUsers;
    SelectUserNode(User);
    Modified := True;
  except
    on E:Exception do
      ErrorDialog(E.Message);
  end;
end;


function TUserManagerForm.SelectUserNode(User: TUser): Boolean;
var
  NodeUser: PUser;
  Node: PVirtualNode;
begin
  // Select a user node in the listing
  Result := False;
  Node := listUsers.GetFirst;
  while Assigned(Node) do begin
    NodeUser := listUsers.GetNodeData(Node);
    if User = NodeUser^ then begin
      SelectNode(listUsers, Node);
      Result := True;
      break;
    end;
    Node := listUsers.GetNextSibling(Node);
  end;
end;


procedure TUserManagerForm.btnAddObjectClick(Sender: TObject);
var
  DBObjects: TDBObjectList;
  DBObject: TDBObject;
  Priv: TPrivObj;
  Node, Child: PVirtualNode;
  ObjectExists: Boolean;
begin
  // Add new privilege object(s)
  DBObjects := SelectDBObjects;
  if (not Assigned(DBObjects)) or (DBObjects.Count = 0) then
    Exit;
  for DBObject in DBObjects do begin

    // Check for unsupported object type, selectable in tree
    if not (DBObject.NodeType in [lntDb, lntTable, lntView, lntFunction, lntProcedure, lntColumn]) then begin
      ErrorDialog(f_('Objects of type %s cannot be part of privileges.', [_(DBObject.ObjType)]));
      Continue;
    end;
    // Check if this would be a duplicate object
    ObjectExists := False;
    for Priv in FPrivObjects do begin
      if Priv.DBObj.IsSameAs(DBObject) then
        ObjectExists := True;
    end;
    if ObjectExists then begin
      ErrorDialog(_('Selected object is already accessible.'));
      Continue;
    end;

    Priv := TPrivObj.Create;
    Priv.DBObj := DBObject;
    case Priv.DBObj.NodeType of
      lntNone: Priv.AllPrivileges := FPrivsGlobal;
      lntDb: Priv.AllPrivileges := FPrivsDb;
      lntTable, lntView: Priv.AllPrivileges := FPrivsTable;
      lntFunction, lntProcedure: Priv.AllPrivileges := FPrivsRoutine;
      lntColumn: Priv.AllPrivileges := FPrivsColumn;
    end;
    // Assign minimum privileges
    case Priv.DBObj.NodeType of
      lntFunction, lntProcedure: Priv.AddedPrivs.Add('EXECUTE');
      else Priv.AddedPrivs.Add('SELECT');
    end;
    Priv.Added := True;
    FPrivObjects.Add(Priv);
    Node := treePrivs.AddChild(nil);
    Child := treePrivs.GetFirstChild(Node);
    while Assigned(Child) do
      Child := treePrivs.GetNextSibling(Child);
    treePrivs.Expanded[Node] := True;
    treePrivs.TrySetFocus;
    SelectNode(treePrivs, Node);
    Modified := True;
  end;
end;


procedure TUserManagerForm.btnSaveClick(Sender: TObject);
var
  UserHost, OrgUserHost, Create, Table, Revoke, Grant, OnObj, RequireClause: String;
  User: TUser;
  FocusedUser: PUser;
  Tables, WithClauses: TStringList;
  P: TPrivObj;
  i, j: Integer;
  PasswordSet, WithGrant: Boolean;
  RoleName, RoleAssigned: String;

  function GetObjectType(ObjType: String): String;
  begin
    // Decide if object type can be part of a GRANT or REVOKE query
    Result := '';
    if FConnection.ServerVersionInt >= 50006 then
      Result := UpperCase(ObjType) + ' ';
  end;

begin
  // Save changes
  FocusedUser := listUsers.GetNodeData(listUsers.FocusedNode);
  FocusedUser.Problem := upNone;
  if FAdded then begin
    FocusedUser.Username := editUsername.Text;
    FocusedUser.Host := editFromHost.Text;
    if IsEmpty(editPassword.Text) and FocusedUser.IsUser then
      FocusedUser.Problem := upEmptyPassword;
  end else begin
    if (FocusedUser.Problem=upNone)
      and editPassword.Modified
      and IsEmpty(editPassword.Text)
      then
      FocusedUser.Problem := upEmptyPassword
  end;

  if FocusedUser.IsUser then begin
    OrgUserHost := FConnection.EscapeString(FocusedUser.Username)+'@'+FConnection.EscapeString(FocusedUser.Host);
    UserHost := FConnection.EscapeString(editUsername.Text)+'@'+FConnection.EscapeString(editFromHost.Text);
  end
  else begin
    OrgUserHost := FConnection.EscapeString(FocusedUser.Username);
    UserHost := FConnection.EscapeString(editUsername.Text);
  end;

  try
    // Ensure we have a unique user@host combination
    for User in FUsers do begin
      if User = FocusedUser^ then
        Continue;
      if (User.Username = editUsername.Text) and (User.Host = editFromHost.Text) then
        raise EInputError.Create(f_('User or role <%s@%s> already exists.', [editUsername.Text, editFromHost.Text]));
    end;

    // Check input: Ensure we have a unique user@host combination
    if editPassword.Text <> editRepeatPassword.Text then
      raise EInputError.Create(_('Repeated password does not match first one.'));

    // Create added user
    PasswordSet := False;
    if FAdded and (FConnection.ServerVersionInt >= 50002) then begin
      Create := 'CREATE USER '+UserHost+' ';
      if editPassword.Modified then begin
        // Insert authentication plugin with minor MariaDB/MySQL difference
        if comboPlugins.ItemIndex > 0 then
          Create := Create + 'IDENTIFIED ' + FSQLPluginPrefix + ' ' + comboPlugins.Text+' ' + FSQLPluginPassPrefix + ' '
        else
          Create := Create + 'IDENTIFIED BY ';
        // Add "PASSWORD" clause when it's a hash already
        if (Copy(editPassword.Text, 1, 1) = '*') and (Length(editPassword.Text) = 41) then
          Create := Create + 'PASSWORD '+FConnection.EscapeString(editPassword.Text)
        else
          Create := Create + FConnection.EscapeString(editPassword.Text);
      end;
      FConnection.Query(Create);
      FConnection.ShowWarnings;
      PasswordSet := True;
    end;

    // Grant added privileges and revoke deleted ones
    for P in FPrivObjects do begin

      case P.DBObj.NodeType of
        lntNone:
          OnObj := '*.*';
        lntDb:
          OnObj := P.DBObj.QuotedDatabase + '.*';
        lntTable, lntFunction, lntProcedure:
          OnObj := GetObjectType(P.DBObj.ObjType) + P.DBObj.QuotedDbAndTableName;
        lntView:
          OnObj := GetObjectType('TABLE') + P.DBObj.QuotedDbAndTableName;
        lntColumn:
          OnObj := GetObjectType('TABLE') + P.DBObj.QuotedDbAndTableName;
        else
          raise Exception.CreateFmt(_('Unhandled privilege object: %s'), [_(P.DBObj.ObjType)]);
      end;

      // Revoke privileges
      if (not P.Added) and (P.DeletedPrivs.Count > 0) then begin
        Revoke := '';
        for i:=0 to P.DeletedPrivs.Count-1 do begin
          Revoke := Revoke + P.DeletedPrivs[i];
          if P.DeletedPrivs[i] = 'GRANT' then
            Revoke := Revoke + ' OPTION';
          if P.DBObj.NodeType = lntColumn then
            Revoke := Revoke + '('+P.DBObj.QuotedColumn+')';
          Revoke := Revoke + ', ';
        end;
        Delete(Revoke, Length(Revoke)-1, 1);
        Revoke := 'REVOKE ' + Revoke + ' ON ' + OnObj + ' FROM ' + OrgUserHost;
        FConnection.Query(Revoke);
        FConnection.ShowWarnings;
      end;

      // Grant privileges. Must be applied with USAGE for added users without specific privs.
      Grant := '';
      for i:=0 to P.AddedPrivs.Count-1 do begin
        if P.AddedPrivs[i] = 'GRANT' then
          Continue;
        Grant := Grant + P.AddedPrivs[i];
        if P.DBObj.NodeType = lntColumn then
          Grant := Grant + '('+P.DBObj.QuotedColumn+')';
        Grant := Grant + ', ';
      end;
      Delete(Grant, Length(Grant)-1, 1);
      if Grant = '' then
        Grant := 'USAGE';
      Grant := 'GRANT ' + Grant + ' ON ' + OnObj + ' TO ' + OrgUserHost;

      WithGrant := P.AddedPrivs.IndexOf('GRANT') > -1;
      if WithGrant then
        Grant := Grant + ' WITH GRANT OPTION';

      if P.Added or (P.AddedPrivs.Count > 0) or WithGrant then begin
        FConnection.Query(Grant);
        FConnection.ShowWarnings;
      end;

      // General user options
      if (P.DBObj.NodeType = lntNone) and FocusedUser.IsUser then begin
        // Plugin
        if FPluginModified and (comboPlugins.ItemIndex > 0) then begin
          FConnection.Query('ALTER USER ' + OrgUserHost + ' IDENTIFIED ' + FSQLPluginPrefix + ' ' + comboPlugins.Text);
          FConnection.ShowWarnings;
        end;

        // SSL
        case comboSSL.ItemIndex of
          1: RequireClause := 'SSL';
          2: RequireClause := 'X509';
          3: RequireClause := 'CIPHER '+FConnection.EscapeString(editCipher.Text)+' AND ISSUER '+FConnection.EscapeString(editIssuer.Text)+' AND SUBJECT '+FConnection.EscapeString(editSubject.Text);
          else RequireClause := 'NONE';
        end;
        FConnection.Query('ALTER USER ' + OrgUserHost + ' REQUIRE ' + RequireClause);
        FConnection.ShowWarnings;

        // Resource limits, with 0 by default
        WithClauses := TStringList.Create;
        WithClauses.Add('MAX_QUERIES_PER_HOUR '+spinMaxQueries.Value.ToString);
        WithClauses.Add('MAX_UPDATES_PER_HOUR '+spinMaxUpdates.Value.ToString);
        WithClauses.Add('MAX_CONNECTIONS_PER_HOUR '+spinMaxConnections.Value.ToString);
        WithClauses.Add('MAX_USER_CONNECTIONS '+spinMaxUserConnections.Value.ToString);
        FConnection.Query('ALTER USER ' + OrgUserHost + ' WITH ' + Implode(' ', WithClauses));
        FConnection.ShowWarnings;
        WithClauses.Free;
      end;

    end;

    // Set password
    if editPassword.Modified and (not PasswordSet) then begin
      if (not FConnection.Parameters.IsMariaDB) and (FConnection.ServerVersionInt >= 50706) then
        FConnection.Query('SET PASSWORD FOR ' + OrgUserHost + ' = '+FConnection.EscapeString(editPassword.Text))
      else
        FConnection.Query('SET PASSWORD FOR ' + OrgUserHost + ' = PASSWORD('+FConnection.EscapeString(editPassword.Text)+')');
      FConnection.ShowWarnings;
    end;

    // Add or remove roles
    for i:=0 to ValueListEditorRoles.Strings.Count-1 do begin
      j := FocusedUser.Roles.IndexOf(ValueListEditorRoles.Strings[i]);
      if j = -1 then begin
        RoleName := ValueListEditorRoles.Strings.Names[i];
        RoleAssigned := ValueListEditorRoles.Strings.ValueFromIndex[i];
        if RoleAssigned = TUser.RoleNo then
          FConnection.Query(qRevokeRole, [FConnection.EscapeString(RoleName), OrgUserHost])
        else if RoleAssigned = TUser.RoleYes then
          FConnection.Query(qGrantRole, [FConnection.EscapeString(RoleName), OrgUserHost, ''])
        else if RoleAssigned = TUser.RoleYesAdmin then
          FConnection.Query(qGrantRole, [FConnection.EscapeString(RoleName), OrgUserHost, ' WITH ADMIN OPTION']);
        FConnection.ShowWarnings;
      end;
    end;

    // Set default role
    if comboDefaultRole.Enabled and (comboDefaultRole.ItemIndex > -1) then begin
      if comboDefaultRole.ItemIndex = 0 then begin
        FConnection.Query(qSetDefaultRole, ['NONE', OrgUserHost]);
      end
      else try
        RoleName := comboDefaultRole.Text;
        RoleAssigned := ValueListEditorRoles.Strings.Values[RoleName];
        if (RoleAssigned = TUser.RoleYes) or (RoleAssigned = TUser.RoleYesAdmin) then
          FConnection.Query(qSetDefaultRole, [FConnection.EscapeString(RoleName), OrgUserHost]);
      except
        on E:EDbError do; // Happens when this role was not granted before
      end;
      FConnection.ShowWarnings;
    end;


    // Rename user
    if (FocusedUser.Username <> editUsername.Text) or (FocusedUser.Host <> editFromHost.Text) then begin

      if FocusedUser.IsUser then begin
        if FConnection.ServerVersionInt >= 50002 then
          FConnection.Query('RENAME USER '+OrgUserHost+' TO '+UserHost)
        else begin
          Tables := Explode(',', 'user,db,tables_priv,columns_priv');
          for Table in Tables do begin
            FConnection.Query('UPDATE '+FConnection.QuoteIdent('mysql')+'.'+FConnection.QuoteIdent(Table)+
              ' SET User='+FConnection.EscapeString(editUsername.Text)+', Host='+FConnection.EscapeString(editFromHost.Text)+
              ' WHERE User='+FConnection.EscapeString(FocusedUser.Username)+' AND Host='+FConnection.EscapeString(FocusedUser.Host)
              );
          end;
          FreeAndNil(Tables);
        end;
      end

      else begin
        // todo: Rename role
      end;

      FConnection.ShowWarnings;
    end;

    FConnection.Query(qReloadPrivileges);
    Modified := False;
    PluginModified := False;
    FAdded := False;
    FocusedUser.Username := editUsername.Text;
    FocusedUser.Host := editFromHost.Text;
    if editPassword.Modified then
      FocusedUser.Password := editPassword.Text;
    FocusedUser.Plugin := IfThen(comboPlugins.ItemIndex=0, '', comboPlugins.Text);
    FocusedUser.DefaultRole := IfThen(comboDefaultRole.ItemIndex=0, '', comboDefaultRole.Text);
    FocusedUser.SSL := comboSSL.ItemIndex;
    FocusedUser.Cipher := editCipher.Text;
    FocusedUser.Issuer := editIssuer.Text;
    FocusedUser.Subject := editSubject.Text;
    FocusedUser.Roles.Assign(ValueListEditorRoles.Strings);
    listUsers.OnFocusChanged(listUsers, listUsers.FocusedNode, listUsers.FocusedColumn);
  except
    on E:EDbError do
      ErrorDialog(E.Message);
    on E:EInputError do
      ErrorDialog(E.Message);
  end;

end;


procedure TUserManagerForm.comboSSLChange(Sender: TObject);
begin
  // Enable custom SSL settings
  lblCipher.Enabled := (comboSSL.ItemIndex = 3) and Assigned(listUsers.FocusedNode);
  editCipher.Enabled := lblCipher.Enabled;
  lblIssuer.Enabled := lblCipher.Enabled;
  editIssuer.Enabled := lblCipher.Enabled;
  lblSubject.Enabled := lblCipher.Enabled;
  editSubject.Enabled := lblCipher.Enabled;
  Modification(Sender);
end;


procedure TUserManagerForm.btnDeleteUserClick(Sender: TObject);
var
  UserHost: String;
  User: PUser;
begin
  // Delete user
  User := listUsers.GetNodeData(listUsers.FocusedNode);
  if FAdded then begin
    FUsers.Remove(User^);
    listUsers.DeleteNode(listUsers.FocusedNode);
    FAdded := False;
  end else begin
    UserHost := IfThen(
      User.IsUser,
      FConnection.EscapeString(User.Username)+'@'+FConnection.EscapeString(User.Host),
      FConnection.EscapeString(User.Username)
      );
    if MessageDialog(f_('Delete user or role %s?', [UserHost]), mtConfirmation, [mbYes, mbCancel]) = mrYes then begin
      try
        // Revoke privs explicitly, required on old servers.
        // Newer servers only require one DROP USER query
        if FConnection.ServerVersionInt < 50002 then begin
          FConnection.Query('REVOKE ALL PRIVILEGES ON *.* FROM '+UserHost);
          FConnection.Query('REVOKE GRANT OPTION ON *.* FROM '+UserHost);
        end;

        // Actual deletion
        if User.IsUser then begin
          FConnection.Query(qDropUser, [
            FConnection.EscapeString(User.Username),
            FConnection.EscapeString(User.Host)
            ]);
        end
        else begin
          FConnection.Query(qDropRole, [
            FConnection.EscapeString(User.Username)
            ]);
        end;
        FConnection.Query(qReloadPrivileges);

        FUsers.Remove(User^);
        listUsers.DeleteNode(listUsers.FocusedNode);
      except on E:EDbError do
        ErrorDialog(E.Message);
      end;
    end;
  end;
end;


procedure TUserManagerForm.btnDiscardClick(Sender: TObject);
begin
  // Reset modifications
  Modified := False;
  PluginModified := False;
  listUsers.OnFocusChanged(listUsers, listUsers.FocusedNode, listUsers.FocusedColumn);
end;


procedure TUserManagerForm.menuAddPopup(Sender: TObject);
begin
  menuItemRole.Enabled := FHasIsRole;
end;

procedure TUserManagerForm.menuHostClick(Sender: TObject);
begin
  // Insert predefined host
  editFromHost.Text := (Sender as TMenuItem).Hint;
end;


procedure TUserManagerForm.menuHostPopup(Sender: TObject);
var
  Item: TMenuItem;
  i: Integer;
  User: TUser;
  ItemExists: Boolean;
begin
  // Delete custom items and readd unique ones
  for i:=menuHost.Items.Count-1 downto 0 do begin
    if menuHost.Items[i].Caption = '-' then
      break;
    menuHost.Items.Delete(i);
  end;
  for User in FUsers do begin
    if User.Host = '' then
      Continue;
    ItemExists := False;
    for Item in menuHost.Items do begin
      if Item.Hint = User.Host then begin
        ItemExists := True;
        Break;
      end;
    end;
    if not ItemExists then begin
      Item := TMenuItem.Create(menuHost);
      Item.Caption := User.Host;
      Item.Hint := User.Host;
      Item.OnClick := menuHostClick;
      menuHost.Items.Add(Item);
    end;
  end;
  // Auto check current host if any matches
  for Item in menuHost.Items do
    Item.Checked := Item.Hint = editFromHost.Text;
end;


procedure TUserManagerForm.editFilterUsersChange(Sender: TObject);
begin
  // Filter nodes in query helpers
  FilterNodesByEdit(Sender as TEditButton, listUsers);
end;

procedure TUserManagerForm.editFilterUsersButtonClick(Sender: TObject);
begin
  MainForm.buttonedEditClear(Sender);
end;

procedure TUserManagerForm.editPasswordChange(Sender: TObject);
begin
  // Password manually edited
  editRepeatPassword.Enabled := True;
  editPassword.PasswordChar := '*';
  editRepeatPassword.PasswordChar := editPassword.PasswordChar;
  Modification(Sender);
end;


procedure TUserManagerForm.menuPasswordInsert(Sender: TObject);
var
  Item: TMenuItem;
begin
  // Insert password from menu item
  Item := Sender as TMenuItem;
  editPassword.Text := Item.Caption;
  editPassword.Modified := True;
  editPassword.PasswordChar := #0;
  editRepeatPassword.Text := editPassword.Text;
  editRepeatPassword.PasswordChar := editPassword.PasswordChar;
  editRepeatPassword.Enabled := False;
end;


procedure TUserManagerForm.menuPasswordClick(Sender: TObject);
var
  Parent, Item: TMenuItem;
  PasswordLen, i: Integer;
begin
  // Create menu items with random passwords
  Parent := Sender as TMenuItem;
  PasswordLen := MakeInt(Parent.Caption);
  for i:=0 to 19 do begin
    if Parent.Count > i then
      Item := Parent[i]
    else begin
      Item := TMenuItem.Create(Parent);
      Parent.Add(Item);
    end;
    Item.OnClick := menuPasswordInsert;
    Item.Caption := GeneratePassword(PasswordLen);
  end;
end;


{ TUser }

constructor TUser.Create;
begin
  Username := '';
  Host := '';
  Password := '';
  DefaultRole := '';
  Cipher := '';
  Issuer := '';
  Subject := '';
  MaxQueries := 0;
  MaxUpdates := 0;
  MaxConnections := 0;
  MaxUserConnections := 0;
  SSL := 0;
  Problem := upNone;
  IsRole := False;
  Roles := TStringList.Create;
end;

destructor TUser.Destroy;
begin
  Roles.Free;
  inherited;
end;

function TUser.HostRequiresNameResolve: Boolean;
var
  rx: TRegExpr;
begin
  Result := False;
  if IsRole then
    Exit;
  rx := TRegExpr.Create;
  // Valid ips or wildcards which do not need name resolving:
  rx.Expression := '^(localhost|[\d\.\/\:_]+|.*%.*|[\w\d_]{4}\:.*)$';
  Result := not rx.Exec(Host);
  rx.Free;
end;

procedure TUser.ParseSettings(GrantOrCreate: String; Priv: TPrivObj);
var
  rx: TRegExpr;
  RequireClause, WithClause: String;
begin
  // CREATE USER ...
  // mysql: IDENTIFIED WITH 'mysql_native_password' AS '*23AE809DDACAF96AF0FD78ED04B6A265E05AA257' REQUIRE SSL X509 ISSUER '456' SUBJECT '789' CIPHER '123' NONE
  // mariadb: IDENTIFIED BY PASSWORD '23AE809DDACAF96A';
  rx := TRegExpr.Create;
  rx.ModifierI := True;
  rx.Expression := '\sREQUIRE\s+(.+)';
  if rx.Exec(GrantOrCreate) then begin
    RequireClause := rx.Match[1];
    SSL := 0;
    Cipher := '';
    Issuer := '';
    Subject := '';
    rx.Expression := '\bSSL\b';
    if rx.Exec(RequireClause) then
      SSL := 1;
    rx.Expression := '\bX509\b';
    if rx.Exec(RequireClause) then
      SSL := 2;
    rx.Expression := '\bCIPHER\s+''([^'']+)';
    if rx.Exec(RequireClause) then
      Cipher := rx.Match[1];
    rx.Expression := '\bISSUER\s+''([^'']+)';
    if rx.Exec(RequireClause) then
      Issuer := rx.Match[1];
    rx.Expression := '\bSUBJECT\s+''([^'']+)';
    if rx.Exec(RequireClause) then
      Subject := rx.Match[1];
    if IsNotEmpty(Cipher) or IsNotEmpty(Issuer) or IsNotEmpty(Subject) then
      SSL := 3;
  end;
  // WITH .. GRANT OPTION
  // MAX_QUERIES_PER_HOUR 20 MAX_UPDATES_PER_HOUR 10 MAX_CONNECTIONS_PER_HOUR 5 MAX_USER_CONNECTIONS 2
  rx.Expression := '\sWITH\s+(.+)';
  if rx.Exec(GrantOrCreate) then begin
    WithClause := rx.Match[1];
    if ExecRegExpr('\bGRANT\s+OPTION\b', WithClause) and Assigned(Priv) then
      Priv.OrgPrivs.Add('GRANT');
    rx.Expression := '\bMAX_QUERIES_PER_HOUR\s+(\d+)\b';
    if rx.Exec(WithClause) then
      MaxQueries := MakeInt(rx.Match[1]);
    rx.Expression := '\bMAX_UPDATES_PER_HOUR\s+(\d+)\b';
    if rx.Exec(WithClause) then
      MaxUpdates := MakeInt(rx.Match[1]);
    rx.Expression := '\bMAX_CONNECTIONS_PER_HOUR\s+(\d+)\b';
    if rx.Exec(WithClause) then
      MaxConnections := MakeInt(rx.Match[1]);
    rx.Expression := '\bMAX_USER_CONNECTIONS\s+(\d+)\b';
    if rx.Exec(WithClause) then
      MaxUserConnections := MakeInt(rx.Match[1]);
  end;
end;


function TUser.IsUser: Boolean;
begin
  Result := not IsRole;
end;


function TUser.AssignedRolesCount: Integer;
var
  i: Integer;
  Val: String;
begin
  Result := 0;
  for i:=0 to Roles.Count-1 do begin
    Val := Roles.ValueFromIndex[i];
    if (Val = RoleYes) or (Val = RoleYesAdmin) then
      Inc(Result);
  end;
end;


{ TUserList }

function TUserList.GetRoleNames: TStringList;
var
  u: TUser;
begin
  Result := TStringList.Create;
  for u in Self do begin
    if u.IsRole then
      Result.Add(u.Username);
  end;
end;

procedure TUserList.GetRoleNames(Strings: TStrings);
var
  RoleNames: TStringList;
begin
  RoleNames := GetRoleNames;
  Strings.AddStrings(RoleNames);
  RoleNames.Free;
end;

function TUserList.GetDefaultRoles(ExcludeRole: TUser): TStringList;
var
  RoleNames: TStringList;
  i: Integer;
begin
  // Default role assignments with "no" value for all roles
  Result := TStringList.Create;
  RoleNames := GetRoleNames;
  for i:=0 to RoleNames.Count-1 do begin
    if ExcludeRole.IsRole and SameText(RoleNames[i], ExcludeRole.Username) then
      Continue;
    Result.AddPair(RoleNames[i], TUser.RoleNo);
  end;
  RoleNames.Free;
end;


{ TPrivObj }

constructor TPrivObj.Create;
begin
  OrgPrivs := TStringList.Create;
  AddedPrivs := TStringList.Create;
  AddedPrivs.Duplicates := dupIgnore;
  DeletedPrivs := TStringList.Create;
  DeletedPrivs.Duplicates := dupIgnore;
  Added := False;
  DBObj := TDBObject.Create(MainForm.ActiveConnection);
end;


destructor TPrivObj.Destroy;
begin
  FreeAndNil(DBObj);
  FreeAndNil(OrgPrivs);
  FreeAndNil(AddedPrivs);
  FreeAndNil(DeletedPrivs);
end;


{ TPrivComparer }

function TPrivComparer.Compare({$IF FPC_FULLVERSION<30203}constref{$ELSE}const{$ENDIF} Left, Right: TPrivObj): Integer;
begin
  // Prio for global > db > table > view > function > proc > event > column
  if (Left.DBObj.NodeType < Right.DBObj.NodeType) then
    Result := -1
  else if (Left.DBObj.NodeType > Right.DBObj.NodeType) then
    Result := 1
  else begin
    Result := CompareText(
      Left.DBObj.Database+Left.DBObj.Name+Left.DBObj.Column,
      Right.DBObj.Database+Right.DBObj.Name+Right.DBObj.Column
      );
  end;
end;


initialization

TUser.RoleNo := _('No');
TUser.RoleYes := _('Yes');
TUser.RoleYesAdmin := _('Yes, with admin option');

end.
