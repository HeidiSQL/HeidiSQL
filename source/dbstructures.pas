unit dbstructures;

// Column structures, dll loading
// For server constants, variables and data types see dbstructures.XXX.pas

interface

uses
  gnugettext, Vcl.Graphics, Winapi.Windows, System.SysUtils, System.Classes, System.IOUtils,
  System.Generics.Collections, StrUtils;


type

  TNetType = (
    ntMySQL_TCPIP,
    ntMySQL_NamedPipe,
    ntMySQL_SSHtunnel,
    ntMSSQL_NamedPipe,
    ntMSSQL_TCPIP,
    ntMSSQL_SPX,
    ntMSSQL_VINES,
    ntMSSQL_RPC,
    ntPgSQL_TCPIP,
    ntPgSQL_SSHtunnel,
    ntSQLite,
    ntMySQL_ProxySQLAdmin,
    ntInterbase_TCPIP,
    ntInterbase_Local,
    ntFirebird_TCPIP,
    ntFirebird_Local,
    ntMySQL_RDS,
    ntSQLiteEncrypted,
    ntMySQL_ClickHouse
    );
  TNetTypeGroup = (ngMySQL, ngMSSQL, ngPgSQL, ngSQLite, ngInterbase);
  TNetTypeLibs = TDictionary<TNetType, TStringList>;

  // SQL query ids and provider
  TStringMap = TDictionary<string,string>;
  TQueryId = (qDatabaseTable, qDatabaseTableId, qDatabaseDrop,
    qDbObjectsTable, qDbObjectsCreateCol, qDbObjectsUpdateCol, qDbObjectsTypeCol,
    qEmptyTable, qRenameTable, qRenameView, qCurrentUserHost, qLikeCompare,
    qAddColumn, qChangeColumn, qRenameColumn, qSetColumnComment, qSetTableComment, qForeignKeyEventAction,
    qGlobalStatus, qCommandsCounters, qSessionVariables, qGlobalVariables,
    qSetSessionVariable, qSetGlobalVariable, qApplyGlobalVariables,
    qProcessList, qProcessListProgram,
    qISSchemaCol,
    qUSEQuery, qKillQuery, qKillProcess,
    qFuncLength, qFuncCeil, qFuncLeft, qFuncNow, qFuncLastAutoIncNumber,
    qLockedTables, qDisableForeignKeyChecks, qEnableForeignKeyChecks,
    qOrderAsc, qOrderDesc, qGetRowCountExact, qGetRowCountApprox,
    qForeignKeyDrop, qGetTableColumns, qGetCollations, qGetCollationsExtended, qGetCharsets,
    qGetReverseForeignKeys, qExplain, qSetTimezone,
    qShowFunctionStatus, qShowProcedureStatus, qShowTriggers, qShowEvents, qShowCreateTrigger,
    qShowCreateDatabase, qHelpKeyword, qShowWarnings, qGetEnumTypes,
    qDropUser, qCreateRole, qDropRole, qReloadPrivileges, qGrantRole, qRevokeRole, qSetDefaultRole,
    qAutoInc, qIndexVisible, qIndexInvisible, qGetAuthPlugins, qCastAsText, qIndexSize,
    qPgRoleAttributes, qPgRoleMemberships, qPgRoleCreate, qPgRoleAlter, qPgRoleRename,
    qPgRoleDrop, qPgRoleMembershipGrant, qPgRoleMembershipRevoke,
    qMssqlLoginAttributes, qMssqlServerRoles, qMssqlLoginMemberships, qMssqlDatabases,
    qMssqlLoginCreate, qMssqlLoginAlter, qMssqlLoginRename, qMssqlLoginDrop,
    qMssqlRoleMembershipGrant, qMssqlRoleMembershipRevoke,
    qDefaultExpression, qColumnSrid, qColumnInvisible, qColumnCompressed, qCreateView);
  TSqlProvider = class
    strict protected
      FNetType: TNetType;
      FServerVersion: Integer;
      FServerIsMariaDB: Boolean;
      FServerIsMySQL: Boolean;
    public
      constructor Create(ANetType: TNetType);
      function Has(AId: TQueryId): Boolean;
      // Base version, just returns the original SQL string
      function GetSql(AId: TQueryId): string; overload; virtual;
      // Version for simple strings passed to Format()
      function GetSql(AId: TQueryId; const Args: array of const): string; overload;
      // Version for named parameters
      function GetSql(AId: TQueryId; NamedParameters: TStringMap): string; overload;
      property ServerVersion: Integer read FServerVersion write FServerVersion;
      // Server flavor as detected from the version string, see TConnectionParameters.IsMariaDB/IsMySQL(True)
      property ServerIsMariaDB: Boolean read FServerIsMariaDB write FServerIsMariaDB;
      property ServerIsMySQL: Boolean read FServerIsMySQL write FServerIsMySQL;
  end;

  // Column types
  TDBDatatypeIndex = (dbdtTinyint, dbdtSmallint, dbdtMediumint, dbdtInt, dbdtUint, dbdtBigint, dbdtSerial, dbdtBigSerial,
    dbdtFloat, dbdtDouble, dbdtDecimal, dbdtNumeric, dbdtReal, dbdtDoublePrecision, dbdtMoney, dbdtSmallmoney,
    dbdtDate, dbdtTime, dbdtYear, dbdtDatetime, dbdtDatetime2, dbdtDatetimeOffset, dbdtSmalldatetime, dbdtTimestamp, dbdtInterval,
    dbdtChar, dbdtNchar, dbdtVarchar, dbdtNvarchar, dbdtTinytext, dbdtText, dbdtCiText, dbdtNtext, dbdtMediumtext, dbdtLongtext,
    dbdtJson, dbdtJsonB, dbdtCidr, dbdtInet, dbdtMacaddr,
    dbdtBinary, dbdtVarbinary, dbdtTinyblob, dbdtBlob, dbdtMediumblob, dbdtLongblob, dbdtVector, dbdtImage,
    dbdtEnum, dbdtSet, dbdtBit, dbdtVarBit, dbdtBool, dbdtRegClass, dbdtRegProc, dbdtUnknown,
    dbdtCursor, dbdtSqlvariant, dbdtTable, dbdtUniqueidentifier, dbdtInet4, dbdtInet6, dbdtHierarchyid, dbdtXML,
    dbdtPoint, dbdtLinestring, dbdtLineSegment, dbdtPolygon, dbdtGeometry, dbdtBox, dbdtPath, dbdtCircle, dbdtMultipoint, dbdtMultilinestring, dbdtMultipolygon, dbdtGeometrycollection,
    dbdtDecfloat, dbdtInt128
    );

  // Column type categorization
  TDBDatatypeCategoryIndex = (dtcInteger, dtcReal, dtcText, dtcBinary, dtcTemporal, dtcSpatial, dtcOther);

  // Column type structure
  TDBDatatype = record
    Index:           TDBDatatypeIndex;
    NativeType:      Integer; // MySQL column type constant (e.g. 1 = TINYINT). See include/mysql.h.pp.
    NativeTypes:     String;  // Same as above, but for multiple ids (e.g. PostgreSQL oids). Prefer over NativeType. See GetDatatypeByNativeType.
    Name:            String;
    Names:           String;
    Description:     String;
    HasLength:       Boolean; // Can have Length- or Set-attribute?
    RequiresLength:  Boolean; // Must have a Length- or Set-attribute?
    MaxSize:         Int64;
    DefaultSize:     Int64;   // TEXT and BLOB allow custom length, but we want to leave the default max length away from ALTER TABLE's
    HasBinary:       Boolean; // Can be binary?
    HasDefault:      Boolean; // Can have a default value?
    LoadPart:        Boolean; // Select per SUBSTR() or LEFT()
    DefLengthSet:    String;  // Should be set for types which require a length/set
    Format:          String;  // Used for date/time values when displaying and generating queries
    ValueMustMatch:  String;
    Category:        TDBDatatypeCategoryIndex;
    MinVersion:      Integer;
  end;
  TDBDataTypeArray = Array of TDBDataType;

  // Column type category structure
  TDBDatatypeCategory = record
    Index:           TDBDatatypeCategoryIndex;
    Name:            String;
    Color:           TColor;
    NullColor:       TColor;
  end;

  // Custom exception class for any connection or database related error
  EDbError = class(Exception)
    private
      FErrorCode: Cardinal;
      FHint: String;
    public
      property ErrorCode: Cardinal read FErrorCode;
      property Hint: String read FHint;
      constructor Create(const Msg: string; const ErrorCode_: Cardinal=0; const Hint_: String='');
  end;

  // DLL loading
  TDbLib = class(TObject)
    const
      LIB_PROC_ERROR: Cardinal = 1000;
    private
      FHandle: HMODULE;
    protected
      FDllFile: String;
      procedure AssignProc(var Proc: FARPROC; Name: PAnsiChar; Mandantory: Boolean=True);
      procedure AssignProcedures; virtual; abstract;
    public
      property Handle: HMODULE read FHandle;
      property DllFile: String read FDllFile;
      constructor Create(UsedDllFile, HintDefaultDll: String); virtual;
      destructor Destroy; override;
  end;


var

  // Column type categories
  DatatypeCategories: array[TDBDatatypeCategoryIndex] of TDBDatatypeCategory = (
    (
      Index:           dtcInteger;
      Name:            'Integer'
    ),
    (
      Index:           dtcReal;
      Name:            'Real'
    ),
    (
      Index:           dtcText;
      Name:            'Text'
    ),
    (
      Index:           dtcBinary;
      Name:            'Binary'
    ),
    (
      Index:           dtcTemporal;
      Name:            'Temporal (time)'
    ),
    (
      Index:           dtcSpatial;
      Name:            'Spatial (geometry)'
    ),
    (
      Index:           dtcOther;
      Name:            'Other'
    )
  );

  function CopyDatatypes(const Source: array of TDBDatatype): TDBDataTypeArray;



implementation

uses apphelpers;


function CopyDatatypes(const Source: array of TDBDatatype): TDBDataTypeArray;
var
  i: Integer;
begin
  // Delphi cannot initialize a dynamic array of records, so the data type lists
  // are static arrays, which need to be copied into a dynamic one.
  SetLength(Result, Length(Source));
  for i:=0 to High(Source) do
    Result[i] := Source[i];
end;


{ TSqlProvider }

constructor TSqlProvider.Create(ANetType: TNetType);
begin
  FNetType := ANetType;
  FServerVersion := 0;
  FServerIsMariaDB := False;
  FServerIsMySQL := False;
end;

function TSqlProvider.Has(AId: TQueryId): Boolean;
begin
  Result := not GetSql(AId).IsEmpty;
end;

function TSqlProvider.GetSql(AId: TQueryId): string;
begin
  // Basic default SQL snippets compatible to all or most servers
  case AId of
    qEmptyTable: Result := 'DELETE FROM %s';
    qForeignKeyEventAction: Result := 'RESTRICT,CASCADE,SET NULL,NO ACTION';
    qOrderAsc: Result := 'ASC';
    qOrderDesc: Result := 'DESC';
    qGetRowCountExact: Result := 'SELECT COUNT(*) FROM :QuotedDbAndTableName';
    qAutoInc: Result := 'AUTO_INCREMENT';
    qDefaultExpression: Result := 'DEFAULT %s';
    else Result := '';
  end;
end;

function TSqlProvider.GetSql(AId: TQueryId; const Args: array of const): string;
begin
  Result := GetSql(AId);
  if Result.IsEmpty then
    Exit;
  Result := Format(Result, Args);
end;

function TSqlProvider.GetSql(AId: TQueryId; NamedParameters: TStringMap): string;
var
  Key: String;
begin
  Result := GetSql(AId);
  if Result.IsEmpty then
    Exit;
  for Key in NamedParameters.Keys do begin
    Result := StringReplace(Result, ':'+Key, NamedParameters[Key], [rfReplaceAll]);
  end;
end;



{ EDbError }

constructor EDbError.Create(const Msg: string; const ErrorCode_: Cardinal=0; const Hint_: String='');
begin
  FErrorCode := ErrorCode_;
  FHint := Hint_;
  inherited Create(Msg);
end;



{ TDbLib }

constructor TDbLib.Create(UsedDllFile, HintDefaultDll: String);
var
  msg, ErrorHint: String;
begin
  // Load DLL as is (with or without path)
  inherited Create;
  FDllFile := UsedDllFile;
  // On Windows, we have the full path to the dll file here, so even if the file portion is empty, FDllFile contains a path / non-empty string
  if not FileExists(FDllFile) then begin
    Raise EdbError.Create(_('No library selected. Please select one of the provided libraries in the drop-down.'));
  end;

  FHandle := LoadLibrary(PWideChar(FDllFile));
  if FHandle = 0 then begin
    msg := f_('Library %s could not be loaded. Please select a different one.',
      [ExtractFileName(FDllFile)]
      );
    if GetLastError <> 0 then begin
      msg := msg + sLineBreak + sLineBreak + f_('Internal error %d: %s', [GetLastError, SysErrorMessage(GetLastError)]);
    end;
    if (HintDefaultDll <> '') and (ExtractFileName(FDllFile) <> HintDefaultDll) then begin
      ErrorHint := f_('You could try the default library %s in your session settings. (Current: %s)',
        [HintDefaultDll, ExtractFileName(FDllFile)]
        );
    end else begin
      ErrorHint := '';
    end;
    Raise EDbError.Create(msg, GetLastError, ErrorHint);
  end;

  // Dll was loaded, now initialize required procedures
  AssignProcedures;
end;


destructor TDbLib.Destroy;
begin
  if FHandle <> 0 then begin
    FreeLibrary(FHandle);
    FHandle := 0;
  end;
  inherited;
end;


procedure TDbLib.AssignProc(var Proc: FARPROC; Name: PAnsiChar; Mandantory: Boolean=True);
var
  msg: String;
begin
  // Map library procedure to internal procedure
  Proc := GetProcAddress(FHandle, Name);
  if Proc = nil then begin
    if Mandantory then begin
      msg := f_('Library error in %s: Could not find procedure address for "%s"',
        [ExtractFileName(FDllFile), Name]
        );
      if GetLastError <> 0 then
        msg := msg + sLineBreak + sLineBreak + f_('Internal error %d: %s', [GetLastError, SysErrorMessage(GetLastError)]);
      Raise EDbError.Create(msg, LIB_PROC_ERROR);
    end;
  end;
end;


end.
