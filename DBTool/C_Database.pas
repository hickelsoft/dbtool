unit C_Database;

{$INCLUDE 'Globals.inc'}

interface

uses
  Windows, Classes, Forms, DB, {$IFNDEF WIN64}DBTables, bdeconst, {$ENDIF} IBDatabase, IBTable, IBQuery, ADODB, Registry,
  OleCtrls, Variants, ComObj, dialogs, ib, adoconst,
  FireDAC.Stan.Intf,
  FireDAC.Stan.Option,
  FireDAC.Stan.Error,
  FireDAC.UI.Intf,
  FireDAC.Phys.Intf,
  FireDAC.Stan.Def,
  FireDAC.Stan.Pool,
  FireDAC.Stan.Async,
  FireDAC.Phys,
  FireDAC.Phys.FB,
  FireDAC.Phys.FBDef,
  FireDAC.VCLUI.Wait,
  FireDAC.Comp.Client,
  FireDAC.Phys.IBBase,
  FireDAC.DApt,
  System.RegularExpressions;

type
  TDatabaseType = (
{$IFNDEF WIN64}
    dtLocal,
{$ENDIF}
    dtInterbase, dtFirebird, dtAccess, dtSqlServer, dtMySql);

type
  TKnownProductDbType = (ptOther, ptCORAplus, ptHsInfo2, ptCmDb2, ptOIDplus2);

const // Bitfields
  DATASET_TAG_IS_VIEW = 1;

type
  THsFieldDocumentation = record
    DatabaseFile: string;
    DatabaseTypeOid: string;
    FieldDescKey: string;
    FieldDesc: string;
    TableDescKey: string;
    TableDesc: string;
  end;
  TDbToolDatabase = class(TObject)
  private
    FDatabaseType: TDatabaseType;
{$IFNDEF WIN64}
    DB_BDE: TDatabase;
{$ENDIF}
    DB_IB: TIBDatabase;
    DB_IB_Trans: TIBTransaction;
    DB_FB: TFDConnection;
    DB_FB_Trans: TFDTransaction;
    DB_ADO: TADOConnection;
    FDatabaseName: string;
    FConnWasOk: boolean;
    function GetSupportsCommit: boolean;
    function GetSqlFieldType(FieldType: TFieldType; Precision, FieldSize: integer): string;
    // function UmlauteRaus(Sql: String): string;
    procedure BeforeDelete(DataSet: TDataSet);
    function IsLastStatementReturningRows(const S: string): Boolean;
  protected
    FFieldAndTableDescription_Praefix: string;
    FFieldAndTableDescription_File: string;

    function SQL_CreateTable_Head(sMyTable: String): String;
  public
    constructor Create(DatabaseName: string);
    destructor Destroy; override;

    class procedure CreateDataBase(dt: TDatabaseType; const sName, sServer: string);

    function GetTable(Tablename: string): TDataSet;
    function Query(Sql: string): TDataSet; overload;
    function Query(Sql: string; out RowsAffected: integer): TDataSet; overload;

    function GetViewDefinition_Implemented: boolean;
    function GetViewDefinition(viewName: string): string; // requires GetViewDefinition_Implemented=true

    function ViewDetectionImplemented: boolean;
    function IsView(viewName: string): boolean; // requires ViewDetectionImplemented=true
    procedure GetAllViews(sl: TStringList); // requires ViewDetectionImplemented=true

    function GetAllStoredProcedures_Implemented: boolean;
    procedure GetAllStoredProcedures(sl: TStringList); // requires GetAllStoredProcedures_Implemented=true
    function IsStoredProcedure(procedureName: string): boolean; // requires GetAllStoredProcedures_Implemented=true

    function GetStoredProcedureDefinition_Implemented: boolean;
    function GetStoredProcedureDefinition(procedureName: string): string; // requires GetStoredProcedureDefinition_Implemented=true

    procedure GetAllTablesWithTriggers(sl: TStringList);
    function GetTriggers_Implemented: boolean;
    function HasTriggers(Tablename: string): boolean; // requires GetTriggers_Implemented=true
    procedure GetTriggers(Tablename: string; sl: TStringList); // requires GetTriggers_Implemented=true

    function DataBasePropertyImplemented: boolean;
    function DataBasePropertyExists(const aPropertyName: string): boolean;
    function GetDataBaseProperty(const aPropertyName: string): string;
    procedure SetDataBaseProperty(const aPropertyName, aValue: string);

    function ExecSql(Sql: String): integer;
    procedure CommitRetaining;
    procedure RefreshTable(aTable: TDataSet);
    procedure ImportFromDatabase(dbSource: TDbToolDatabase; sTable: String);
    procedure RenameTable(oldName, newName: String);
    procedure RenameStoredProcedure(oldName, newName: string);
    procedure DropTable(Tablename: String);
    procedure DropStoredProcedure(storedProcedure: String);
    function GetFieldDefs(aTable: TDataSet): TFieldDefs;
    function GetIndexDefs(aTableName: string): TIndexDefs; overload;
    function GetIndexDefs(aTable: TDataSet): TIndexDefs; overload;
    procedure GetTableNames(Dest: TStringList); // Table names AND Views
    procedure GetPrimaryKeys(slPrimaryKeys: TStringList; Tablename: String);
    procedure GetForeignKeys(slForeignKeys: TStringList; Tablename: String);
    procedure SetTableFilter(aTable: TDataSet; sFilter: String);
    function GetTableFilter(aTable: TDataSet): String;
    procedure SetTableIndex(aTable: TDataSet; sIndex: String);
    property SupportsCommit: boolean read GetSupportsCommit;
    property DatabaseType: TDatabaseType read FDatabaseType;
    property DatabaseName: string read FDatabaseName;
    function SQL_Escape_DatabaseName(sDatabaseName: string): string;
    function SQL_Escape_FieldName(sFieldName: String): String;
    function SQL_Escape_TableName(sTableName: String): String;
    function SQL_Escape_String(sString: String): String;
    function Clone: TDbToolDatabase;
    function CheckDatabaseSecurityPassword: boolean;
    function KnownProductDb: TKnownProductDbType;
    function GetDbToolFieldAndTableDescription(const ATableName, AFieldName: string): THsFieldDocumentation;
    procedure SetDbToolFieldDescription(const ATableName, AFieldName, aDescription: string);
    procedure SetDbToolTableDescription(const ATableName, aDescription: string);
  end;

resourcestring
  SExecuteStoredProcedureWith_ = 'Ausführen der Stored Procedure mittels';
  STriggerActived = 'Trigger ist aktiviert';
  STriggerDeactived = 'Trigger ist DEAKTIVIERT!';
  SEnterFieldDescription = 'Bitte eine Beschreibung für das Feld eingeben';
  SEnterTableDescription = 'Bitte eine Beschreibung für die Tabelle eingeben';

implementation

uses
  ComCtrls, Globals, IbDatabaseName, SysUtils, Controls, ProgrDlg,
  hl_SqlServerProvider, ShlObj, IniFiles, hl.Utils,
  hl.Datenbank, StrUtils, HS_Auth, System.Hash;

resourcestring
  SInternalError = 'Interner Fehler';

const
  SET_QUOTED_IDENTIFIER_ON = 'SET QUOTED_IDENTIFIER ON;' + #13#10;
  SET_QUOTED_IDENTIFIER_OFF = 'SET QUOTED_IDENTIFIER OFF;' + #13#10;
  SET_ANSI_NULLS_ON = 'SET ANSI_NULLS ON;' + #13#10;
  SET_ANSI_NULLS_OFF = 'SET ANSI_NULLS OFF;' + #13#10;

type
  TFirebirdODSVersion = record
    Major: Word;
    Minor: Word;
  end;

function GetFirebirdODSVersion(const AFileName: string): TFirebirdODSVersion;
var
  FS: TFileStream;
  Buf: array[0..1] of Byte;
begin
  // https://www.firebirdsql.org/file/documentation/html/en/firebirddocs/firebirdinternals/firebird-internals.html
  Result.Major := 0;
  Result.Minor := 0;

  if not FileExists(AFileName) then
    Exit;

  FS := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone);
  try
    FS.Position := $12;
    FS.ReadBuffer(Buf, 2);
    Result.Major := (Buf[0] + Buf[1] * 256) - $8000;

    FS.Position := $40;
    FS.ReadBuffer(Buf, 2);
    Result.Minor := Buf[0] + Buf[1] * 256;
  finally
    FreeAndNil(FS);
  end;
end;

constructor TDbToolDatabase.Create(DatabaseName: string);

  function BDE_GetPrivateDir: string;
  var
    Path: array[0..MAX_PATH] of Char;
  begin
    SHGetFolderPath(0, CSIDL_LOCAL_APPDATA, 0, 0, Path);
    Result := IncludeTrailingPathDelimiter(Path) + 'HickelSOFT\DBTool\BDE_Private';
  end;

  function BDE_GetPublicDir: string;
  var
    Path: array[0..MAX_PATH] of Char;
  begin
    SHGetFolderPath(0, CSIDL_COMMON_DOCUMENTS, 0, 0, Path);
    Result := IncludeTrailingPathDelimiter(Path) + 'BDE_Share';
  end;

  function IsNetworkPath(const Path: string): Boolean;
  var
    P: string;
    Drive: Char;
  begin
    Result := False;
    if Path = '' then Exit;

    P := Path;

    // --- Case 1: Extended UNC  \\?\UNC\server\share\...
    if UpperCase(P).StartsWith('\\?\UNC\', True) then
      Exit(True);

    // --- Case 2: Extended Drive \\?\X:\...
    if P.StartsWith('\\?\', True) then
      Delete(P, 1, 4); // -> X:\... oder C:\...

    // --- Case 3: Klassischer UNC \\server\share\...
    if P.StartsWith('\\') then
      Exit(True);

    // --- Case 4: Drive letter (local or mapped network share?)
    if (Length(P) >= 3) and (P[2] = ':') and (P[3] = '\') then
    begin
      Drive := UpCase(P[1]);
      Result := GetDriveType(PChar(Drive + ':\')) = DRIVE_REMOTE;
    end;
  end;

var
  sExt: string;
  accDbSuccessful: boolean;
  accDbLastError: string;

  aDlg: TDLG_IbDatabaseName;
  bFehler: boolean;
  aReg: TRegIniFile;
  reg: TRegistry;
  ProvName: string;
  i: integer;
  connStrPrefix: string;
  GivenProvider: string;
  sTmp: string;
  FDPhysFBDriverLink1: TFDPhysFBDriverLink;
  FbClientPath: string;
  FbVersion: TFirebirdODSVersion;
resourcestring
  SAccessProviderLoadError =
    'Access DB Provider konnte nicht geladen werden: %s';
  SUnknownDatabaseType = 'Unbekannter Datenbanktyp: %s';
  SDatabaseCouldNotBeOpened = 'Die Datenbank konnte nicht geöffnet werden: %s';
  SNoAceOleDbProviderRegistered = 'Kein ACE OLEDB Provider registriert!';
  SIbError = 'InterBase-Fehler';
  SFbError = 'Firebird-Fehler';
{$IFDEF WIN64}
  SBdeNotSupportedOnX64 = 'Lokale BDE-Datenbanken können nur mit der 32-Bit Version von DBTool geöffnet werden.';
{$ENDIF}
begin
  inherited Create;

  sExt := AnsiUpperCase(ExtractFileExt(DatabaseName));

  FDatabaseName := DatabaseName;

{$IFNDEF WIN64}
  DB_BDE := nil;
{$ENDIF}
  DB_IB := nil;
  DB_IB_Trans := nil;
  DB_FB := nil;
  DB_FB_Trans := nil;
  DB_ADO := nil;

  if Copy(DatabaseName, 1, 7) = '_MYSQL:' then // do not localize
  begin
    {$REGION 'MySQL via MSDASQL'}
    Screen.Cursor := crHourGlass;
    try
      FDatabaseType := dtMySql;
      DB_ADO := TADOConnection.Create(nil);
      DB_ADO.ConnectionTimeout := 6;
      DB_ADO.ConnectionString :=
        'Provider=MSDASQL.1;Persist Security Info=False;Extended Properties="driver={mysql};'
        + Copy(DatabaseName, 8) + '"'; // do not localize
      DB_ADO.LoginPrompt := false;
      DB_ADO.Connected := true;
    finally
      Screen.Cursor := crDefault;
    end;
    {$ENDREGION}
  end
  else if Copy(DatabaseName, 1, 8) = '_SQLSRV:' then // do not localize
  begin
    {$REGION 'SQL Server via ADO / OLE DB'}
    Screen.Cursor := crHourGlass;
    try
      FDatabaseType := dtSqlServer;
      DB_ADO := TADOConnection.Create(nil);
      DB_ADO.LoginPrompt := false;
      DB_ADO.ConnectionTimeout := 6;

      GivenProvider := ConnStrReadAttr('Provider', Copy(DatabaseName, Length('_SQLSRV:') + 1)); // do not localize
      if GivenProvider = '' then GivenProvider := SqlServerProvider;

      connStrPrefix := 'Provider=' + GivenProvider + ';'; // do not localize

      if (ConnStrReadAttr('Integrated Security', Copy(DatabaseName, Length('_SQLSRV:') + 1)) = '') and // do not localize
        (ConnStrReadAttr('User ID', Copy(DatabaseName, Length('_SQLSRV:') + 1)) = '') then // do not localize
      begin
        connStrPrefix := connStrPrefix + 'Integrated Security=SSPI;'; // do not localize
      end;

      if (GivenProvider = 'MSOLEDBSQL19') and
        (ConnStrReadAttr('Use Encryption for Data', Copy(DatabaseName, Length('_SQLSRV:') + 1)) = '') then // do not localize
      begin
        // Important for MSOLEDBSQL19 (Generation 3, Version 19+) provider
        connStrPrefix := connStrPrefix + 'Use Encryption for Data=False;'; // do not localize
      end;

      if (SqlServerProvider <> 'SQLOLEDB') and
        (ConnStrReadAttr('DataTypeCompatibility', Copy(DatabaseName, Length('_SQLSRV:') + 1)) = '') then // do not localize
      begin
        // Ansonsten funktionieren "time" Datentypen nicht! (sind im Fields[] und FieldDefs[] nicht da und dbGrid kackt ab)
        // Leider wird der Typ dann als "WideString" ausgegeben, aber ist halt so...
        connStrPrefix := connStrPrefix + 'DataTypeCompatibility=80;';
      end;

      if Modus_CORA_Verzeichnis then
      begin
        try
          // Benutzer-Auth probieren
          sTmp := connStrPrefix + Copy(DatabaseName, Length('_SQLSRV:') + 1) + ';Application Name=' + ExtractFileName(ParamStr(0)); // do not localize
          try
            HS_SA_DB_OLD := false; // User "cora-admin"
            DB_ADO.ConnectionString := StringReplace(sTmp, 'Integrated Security=SSPI;', 'User ID=' + HS_SA_DB_USER + ';Password=' + HS_SA_DB_PASSWORD + ';', []); // do not localize
            DB_ADO.Connected := true;
          except
            on E: EAbort do
            begin
              Abort;
            end;
            on E: Exception do
            begin
              HS_SA_DB_OLD := true; // User "sa"
              DB_ADO.ConnectionString := StringReplace(sTmp, 'Integrated Security=SSPI;', 'User ID=' + HS_SA_DB_USER + ';Password=' + HS_SA_DB_PASSWORD + ';', []); // do not localize
              DB_ADO.Connected := true;
            end;
          end;
        except
          on E: EAbort do
          begin
            Abort;
          end;
          on E: Exception do
          begin
            // NT Auth probieren
            DB_ADO.ConnectionString := connStrPrefix + Copy(DatabaseName, Length('_SQLSRV:') + 1) + ';Application Name=' + ExtractFileName(ParamStr(0)); // do not localize
            {$REGION 'Workaround SQL Fehler "Die zu überprüfende Nachricht ist nicht in Folge"'}
            (*
            SQL Server Meldung "SQL Server Network Interfaces: Die zu überprüfende Nachricht ist nicht in Folge"
            kommt, wenn man NT-Authentifizierung auf "127.0.0.1,49010" bei MSOLEDBSQL und MSOLEDBSQL19 macht.
            SQLOLEDB hingegen würde unendlich lange warten.
            Lösung:
            - SQL-User-Authentifizierung anstelle NT-Authentifizierung verwenden
            oder:
            - "Localhost,49010" oder "::1,49010" oder "NameDesComputers,49010" verwenden
            *)
            DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1,', 'Data Source=localhost,', [rfIgnoreCase]);
            DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1\', 'Data Source=localhost\', [rfIgnoreCase]);
            DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1;', 'Data Source=localhost;', [rfIgnoreCase]);
            if EndsText('Data Source=127.0.0.1', DB_ADO.ConnectionString) then
              DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1', 'Data Source=localhost', [rfIgnoreCase]);
            {$ENDREGION}
            DB_ADO.Connected := true;
          end;
        end;
      end
      else
      begin
        DB_ADO.ConnectionString := connStrPrefix + Copy(DatabaseName, Length('_SQLSRV:') + 1) + ';Application Name=' + ExtractFileName(ParamStr(0)); // do not localize
        if ContainsText(DB_ADO.ConnectionString, 'Integrated Security=SSPI') or
           ContainsText(DB_ADO.ConnectionString, 'Integrated Security=Yes') or
           ContainsText(DB_ADO.ConnectionString, 'Integrated Security=True') then
        begin
          {$REGION 'Workaround SQL Fehler "Die zu überprüfende Nachricht ist nicht in Folge"'}
          (*
          SQL Server Meldung "SQL Server Network Interfaces: Die zu überprüfende Nachricht ist nicht in Folge"
          kommt, wenn man NT-Authentifizierung auf "127.0.0.1,49010" bei MSOLEDBSQL und MSOLEDBSQL19 macht.
          SQLOLEDB hingegen würde unendlich lange warten.
          Lösung:
          - SQL-User-Authentifizierung anstelle NT-Authentifizierung verwenden
          oder:
          - "Localhost,49010" oder "::1,49010" oder "NameDesComputers,49010" verwenden
          *)
          DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1,', 'Data Source=localhost,', [rfIgnoreCase]);
          DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1\', 'Data Source=localhost\', [rfIgnoreCase]);
          DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1;', 'Data Source=localhost;', [rfIgnoreCase]);
          if EndsText('Data Source=127.0.0.1', DB_ADO.ConnectionString) then
            DB_ADO.ConnectionString := StringReplace(DB_ADO.ConnectionString, 'Data Source=127.0.0.1', 'Data Source=localhost', [rfIgnoreCase]);
          {$ENDREGION}
        end;
        DB_ADO.Connected := true;
      end;
    finally
      Screen.Cursor := crDefault;
    end;
    {$ENDREGION}
  end
  else if sExt = '' then // Lokale Datenbank (BDE)
  begin
{$IFNDEF WIN64}
    {$REGION 'Local Database (BDE)'}
    Screen.Cursor := crHourGlass;
    try
      FDatabaseType := dtLocal;
      DB_BDE := TDatabase.Create(nil);

      DB_BDE.Session.SQLHourGlass := true;

      // Paradox Master Passwords
      DB_BDE.Session.AddPassword('jIGGAe');
      DB_BDE.Session.AddPassword('cupcdvum');
      DB_BDE.Session.AddPassword('nx66ppx');

      // Private (per user)
      sTmp := BDE_GetPrivateDir;
      ForceDirectories(sTmp);
      DB_BDE.Session.PrivateDir := sTmp;

      // Public / NetFileDir (shared)
      // Choose our own public dir, because C:\PDOXUSERS.NET requires admin priviles
      sTmp := IncludeTrailingPathDelimiter(DatabaseName) + 'BDE_Share';
      if IsNetworkPath(DatabaseName) then
      begin
        // It is still risky because foreign apps might have a different share file,
        // hence corrupting the tables, but this is the best we can do, if we want
        // a generic tool for opening any databases...
        ForceDirectories(sTmp);
      end;
      if not DirectoryExists(sTmp) then
      begin
        // If BDE_Share does not exist, we either have a local file (that was never remote before)
        // or we couldn't generate the shared directory
        sTmp := BDE_GetPublicDir; // take a share for all users on the local machine
        ForceDirectories(sTmp);
      end;
      DB_BDE.Session.NetFileDir := sTmp;

      DB_BDE.DatabaseName := DatabaseName;
      DB_BDE.LoginPrompt := false;
      DB_BDE.Connected := true;
    finally
      Screen.Cursor := crDefault;
    end
    {$ENDREGION}
{$ELSE}
    raise Exception.Create(SBdeNotSupportedOnX64);
{$ENDIF}
  end
  else if (sExt = '.GDB') or (sExt = '.IB') then // Interbase-Datenbank // do not localize
  begin
    {$REGION 'Interbase'}
    Screen.Cursor := crHourGlass;
    try
      FDatabaseType := dtInterbase;
      DB_IB := TIBDatabase.Create(nil);
      DB_IB.DatabaseName := DatabaseName;
      DB_IB.LoginPrompt := false;
      DB_IB.SQLDialect := 3;
      DB_IB.Params.Add('user_name=SYSDBA'); // do not localize
      DB_IB.Params.Add('password=masterkey'); // do not localize

      DB_IB_Trans := TIBTransaction.Create(nil);
      DB_IB_Trans.DefaultDatabase := DB_IB;
      DB_IB.DefaultTransaction := DB_IB_Trans;

      try
        DB_IB.Connected := true;
        DB_IB_Trans.Active := true;
      except
        on E: EAbort do
        begin
          Abort;
        end;
        on E: Exception do
        begin
          bFehler := true;

          while bFehler do
          begin
            aDlg := TDLG_IbDatabaseName.Create(nil);
            try
              aDlg.Caption := SIbError;
              // Combobox füllen...
              aReg := TRegIniFile.Create(ConfigRegKey);
              try
                aDlg.Edit1.Items.CommaText :=
                  aReg.ReadString('MRU', 'InterBase', ''); // do not localize
              finally
                FreeAndNil(aReg);
              end;

              if aDlg.ShowModal = mrOk then
              begin
                // ggf. Datenbank-MRU speichern...
                if aDlg.Edit1.Items.IndexOf(aDlg.Edit1.Text) = -1 then
                begin
                  aDlg.Edit1.Items.Add(aDlg.Edit1.Text);
                  aReg := TRegIniFile.Create(ConfigRegKey);
                  try
                    aReg.WriteString('MRU', 'InterBase', aDlg.Edit1.Items.CommaText); // do not localize
                  finally
                    FreeAndNil(aReg);
                  end;
                end;

                DatabaseName := aDlg.Edit1.Text;
                DB_IB.DatabaseName := DatabaseName;

                try
                  DB_IB.Connected := true;
                  DB_IB_Trans.Active := true;
                  bFehler := false;
                except
                  on E2: EAbort do
                  begin
                    Abort;
                  end;
                  on E2: Exception do
                  begin
                    raise Exception.CreateFmt(SDatabaseCouldNotBeOpened, [E2.Message]);
                  end;
                end;
              end
              else
              begin
                raise Exception.CreateFmt(SDatabaseCouldNotBeOpened, [E.Message]);
              end;
            finally
              FreeAndNil(aDlg);
            end;
          end;
        end;
      end;
    finally
      Screen.Cursor := crDefault;
    end;
    {$ENDREGION}
  end
  else if sExt = '.FDB' then // Firebird-Datenbank // do not localize
  begin
    {$REGION 'Firebird'}
    Screen.Cursor := crHourGlass;
    try
      FDatabaseType := dtFirebird;
      DB_FB := TFDConnection.Create(nil);

      {$REGION 'Try to load built-in FB Client'}
      if FileExists(DatabaseName) then
      begin
        // https://ib-aid.com/en/articles/all-firebird-and-interbase-on-disk-structure-ods-versions/
        FbClientPath := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)))+'FB';
        FbVersion := GetFirebirdODSVersion(DatabaseName);
        if      (FbVersion.Major = 12) and (FbVersion.Minor = 0) then FbClientPath := FbClientPath + '30'
        else if (FbVersion.Major = 13) and (FbVersion.Minor = 0) then FbClientPath := FbClientPath + '40'
        else if (FbVersion.Major = 13) and (FbVersion.Minor = 1) then FbClientPath := FbClientPath + '50'
        else FbClientPath := IntToStr(FbVersion.Major) + '_' + IntToStr(FbVersion.Minor); // not supplied by our setup, but user can supply it
        {$IFDEF WIN64}
        FbClientPath := FbClientPath + '_64';
        {$ELSE}
        FbClientPath := FbClientPath + '_32';
        {$ENDIF}
        if DirectoryExists(FbClientPath) then
        begin
          FDPhysFBDriverLink1 := TFDPhysFBDriverLink.Create(nil);
          FDPhysFBDriverLink1.VendorHome := FbClientPath;
          FDPhysFBDriverLink1.VendorLib := 'fbclient.dll';
          FDPhysFBDriverLink1.Embedded := True;
        end;
      end;
      {$ENDREGION}

      DB_FB.DriverName := 'FB'; // do not localize

      DB_FB.Params.Values['Server'] := '';
      DB_FB.Params.Values['Protocol'] := 'Local'; // do not localize

      DB_FB.Params.Values['Database'] := DatabaseName;
      DB_FB.Params.Values['User_Name'] := 'SYSDBA'; // do not localize
      DB_FB.Params.Values['Password'] := 'masterkey'; // do not localize
      DB_FB.Params.Values['CharacterSet'] := 'UTF8'; // TODO: configurable?

      DB_FB_Trans := TFDTransaction.Create(nil);
      DB_FB_Trans.Connection := DB_FB;
      DB_FB.Transaction := DB_FB_Trans;

      try
        DB_FB.Open;
        //DB_FB_Trans.Active := true;
      except
        on E: EAbort do
        begin
          Abort;
        end;
        on E: Exception do
        begin
          bFehler := true;

          while bFehler do
          begin
            aDlg := TDLG_IbDatabaseName.Create(nil);
            try
              aDlg.Caption := SFbError;
              // Combobox füllen...
              aReg := TRegIniFile.Create(ConfigRegKey);
              try
                aDlg.Edit1.Items.CommaText :=
                  aReg.ReadString('MRU', 'Firebird', ''); // do not localize
              finally
                FreeAndNil(aReg);
              end;

              if aDlg.ShowModal = mrOk then
              begin
                // ggf. Datenbank-MRU speichern...
                if aDlg.Edit1.Items.IndexOf(aDlg.Edit1.Text) = -1 then
                begin
                  aDlg.Edit1.Items.Add(aDlg.Edit1.Text);
                  aReg := TRegIniFile.Create(ConfigRegKey);
                  try
                    aReg.WriteString('MRU', 'Firebird', aDlg.Edit1.Items.CommaText); // do not localize
                  finally
                    FreeAndNil(aReg);
                  end;
                end;

                DatabaseName := aDlg.Edit1.Text;
                DB_FB.Params.Values['Database'] := DatabaseName;

                try
                  DB_FB.Connected := true;
                  //DB_FB_Trans.Active := true;
                  bFehler := false;
                except
                  on E2: EAbort do
                  begin
                    Abort;
                  end;
                  on E2: Exception do
                  begin
                    raise Exception.CreateFmt(SDatabaseCouldNotBeOpened, [E2.Message]);
                  end;
                end;
              end
              else
              begin
                raise Exception.CreateFmt(SDatabaseCouldNotBeOpened, [E.Message]);
              end;
            finally
              FreeAndNil(aDlg);
            end;
          end;
        end;
      end;
    finally
      Screen.Cursor := crDefault;
    end;
    {$ENDREGION}
  end
  else if sExt = '.MDB' then // Access 97 Datenbank // do not localize
  begin
    {$REGION 'Access 97 via ADO / JET OLE DB'}
    Screen.Cursor := crHourGlass;
    try
      FDatabaseType := dtAccess;
      DB_ADO := TADOConnection.Create(nil);
      DB_ADO.ConnectionString := 'Provider=Microsoft.Jet.OLEDB.4.0;Data Source=' + DatabaseName; // do not localize
      DB_ADO.LoginPrompt := false;
      DB_ADO.Connected := true;
    finally
      Screen.Cursor := crDefault;
    end;
    {$ENDREGION}
  end
  else if sExt = '.ACCDB' then // Moderne Access Datenbank // do not localize
  begin
    {$REGION 'Access Datenbank via ADO / ACE OLE DB'}
    // Versuche einen geeigneten Provider zu finden. Bevorzuge den mit der höchsten Version
    accDbSuccessful := false;
    accDbLastError := SNoAceOleDbProviderRegistered;
    reg := TRegistry.Create;
    try
      reg.RootKey := HKEY_CLASSES_ROOT;
      for i := 99 downto 12 do
      begin
        ProvName := 'Microsoft.ACE.OLEDB.' + IntToStr(i) + '.0'; // do not localize
        if reg.KeyExists(ProvName) then
        begin
          try
            Screen.Cursor := crHourGlass;
            try
              FDatabaseType := dtAccess;
              DB_ADO := TADOConnection.Create(nil);
              DB_ADO.ConnectionString := 'Provider=' + ProvName + ';User ID=Admin;Data Source=' + DatabaseName + ';'; // do not localize
              DB_ADO.LoginPrompt := false;
              DB_ADO.Connected := true;
            finally
              Screen.Cursor := crDefault;
            end;
            accDbSuccessful := true;
            break;
          except
            on E: EAbort do
            begin
              Abort;
            end;
            on E: Exception do
            begin
              // Es kann sein dass z.B. Provider 16 nicht funktioniert, aber Provider 12 funktioniert
              accDbLastError := E.Message + ' (' + ProvName + ')';
            end;
          end;
        end;
      end;
    finally
      FreeAndNil(reg);
    end;
    if not accDbSuccessful then
    begin
      raise Exception.CreateFmt(SAccessProviderLoadError, [accDbLastError]);
    end;
    {$ENDREGION}
  end
  // TODO: Repro. Die Meldung kam plötzlich, nachdem man erfolgreich eine CSV exportiert hat... Können wir nicht mehr nachstellen.
  else
    raise Exception.CreateFmt('(TDbToolDatabase.Create) ' +
      SUnknownDatabaseType, [DatabaseName]);

  FConnWasOk := true;
end;

class procedure TDbToolDatabase.CreateDataBase(dt: TDatabaseType;
  const sName, sServer: string);
var
  DB: TDbToolDatabase;
  catalog: Variant;
resourcestring
  SLocalCreateDatabaseNotPossible =
    'Local File Create Database nicht unterstützt';
  SInterbaseNotPossible =
    'InterBase-Datenbanken können aufgrund von Einschränkungen der InterBase-API (noch) nicht erstellt werden.';
  SFirebirdNotPossible = 'Firebird-Datenbanken können derzeit nicht erstellt werden';
  SJetServerNameNotAllowed = 'Servername in JET CreateDatabase nicht erlaubt';
  SInterbaseServerNameNotAllowed =
    'Servername in Interbase CreateDatabase nicht erlaubt';
begin
{$IFNDEF WIN64}
  if dt = dtLocal then
  begin
    raise Exception.Create(SLocalCreateDatabaseNotPossible);
  end;
{$ENDIF}
  if dt = dtInterbase then
  begin
    raise Exception.Create(SInterbaseNotPossible);
    {
      if sServer <> '' then raise Exception.Create(SInterbaseServerNameNotAllowed); // should not happen
      //VORSICHT: Dann läuft's nicht mehr ohne die GDS-Datei, oder?
      long __stdcall isc_dsql_execute_immediate (long*, void**, void**, unsigned short, char*, unsigned short, void*);
      long __stdcall isc_commit_transaction(long*, void**);
      long __stdcall isc_detach_database(long*, void**);

      void* newdb = NULL;
      void* trans = NULL;
      long status[20];
      sCreate = "CREATE DATABASE \'" + sName + "\'";
      isc_dsql_execute_immediate(status, &newdb, &trans, 0, sCreate, 1, NULL);
      isc_commit_transaction(status, &trans);
      isc_detach_database(status, &newdb);
    }
  end;
  if dt = dtFirebird then
  begin
    raise Exception.Create(SFirebirdNotPossible);
  end;
  if dt = dtAccess then
  begin
    if sServer <> '' then
      raise Exception.Create(SJetServerNameNotAllowed); // should not happen
    catalog := CreateOleObject('ADOX.Catalog'); // do not localize
    catalog.Create('Provider=Microsoft.Jet.OLEDB.4.0;Data Source=' + sName +
      ';Jet OLEDB:Engine Type=5'); // do not localize
    catalog := Unassigned;
  end;
  if dt = dtSqlServer then
  begin
    DB := TDbToolDatabase.Create('_SQLSRV:Initial Catalog=master;Data Source=' +
      sServer + ';'); // do not localize
    DB.ExecSql('CREATE DATABASE ' + sName + ';'); // do not localize
    FreeAndNil(DB);
  end;
  if dt = dtMySql then
  begin
    DB := TDbToolDatabase.Create('_MYSQL:database=mysql;server=' + sServer +
      ';'); // do not localize
    DB.ExecSql('CREATE DATABASE ' + sName + ';'); // do not localize
    FreeAndNil(DB);
  end;
end;

destructor TDbToolDatabase.Destroy;
begin
  // Beim Freigeben der Datenbanken werden die erstellten Tabellen automatisch freigegeben
{$IFNDEF WIN64}
  if Assigned(DB_BDE) then
    FreeAndNil(DB_BDE);
{$ENDIF}
  if Assigned(DB_IB) then
    FreeAndNil(DB_IB);
  if Assigned(DB_IB_Trans) then
    FreeAndNil(DB_IB_Trans);
  if Assigned(DB_FB) then
    FreeAndNil(DB_FB);
  if Assigned(DB_FB_Trans) then
    FreeAndNil(DB_FB_Trans);
  if Assigned(DB_ADO) then
  begin
    try
      // Workaround for Problem:  Open DB, Close DB, sp_who2 entry stays and DB cannot be deleted. KeepConnection=False does not help.
      // "select 1" ist dafür da, damit man den Fehler "Erhält keine Ereignismenge" bekommt und das den Debugger stört
      if FConnWasOk then
        Query('use master; select 1').Free; // do not localize
    except
      on E: EAbort do
      begin
        Abort;
      end;
      on E: Exception do
      begin
        // ignore
      end;
    end;
    DB_ADO.Close;
    FreeAndNil(DB_ADO);
  end;

  inherited Destroy;
end;

function TDbToolDatabase.GetTable(Tablename: String): TDataSet;
var
{$IFNDEF WIN64}
  bdeReturn: TTable;
{$ENDIF}
  adoReturn: TADOTable;
  ibReturn: TIBTable;
  fbReturn: TFDTable;
begin
  case FDatabaseType of
{$IFNDEF WIN64}
    dtLocal:
      begin
        Screen.Cursor := crHourGlass;
        try
          bdeReturn := TTable.Create(DB_BDE);
          bdeReturn.DatabaseName := DB_BDE.DatabaseName;
          bdeReturn.Tablename := SQL_Escape_TableName(Tablename);
          bdeReturn.BeforeDelete := BeforeDelete;
          bdeReturn.Open;
          result := bdeReturn;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;
{$ENDIF}
    dtInterbase:
      begin
        Screen.Cursor := crHourGlass;
        try
          ibReturn := TIBTable.Create(DB_IB);
          ibReturn.Database := DB_IB;
          ibReturn.Tablename := SQL_Escape_TableName(Tablename);
          ibReturn.BeforeDelete := BeforeDelete;
          ibReturn.Open;
          result := ibReturn;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;

    dtFirebird:
      begin
        Screen.Cursor := crHourGlass;
        try
          fbReturn := TFDTable.Create(DB_FB);
          fbReturn.Connection := DB_FB;
          fbReturn.Tablename := SQL_Escape_TableName(Tablename);
          fbReturn.BeforeDelete := BeforeDelete;
          fbReturn.Open;
          result := fbReturn;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;

    dtAccess, dtSqlServer, dtMySql:
      begin
        Screen.Cursor := crHourGlass;
        try
          adoReturn := TADOTable.Create(DB_ADO);
          adoReturn.Connection := DB_ADO;
          adoReturn.Tablename := SQL_Escape_TableName(Tablename);
          adoReturn.BeforeDelete := BeforeDelete;
          adoReturn.Open;
          result := adoReturn;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;

  else
    raise Exception.Create('(TDbToolDatabase.GetTable) ' + SInternalError);
  end;
end;

function TDbToolDatabase.ExecSql(Sql: string): Integer;
var
  IBQuery: TIBQuery;
  FBQuery: TFDQuery;
{$IFNDEF WIN64}
  BDEQuery: TQuery;
{$ENDIF}
  ADOQuery: TADOQuery;

  function NormalizeRowsAffected(Value: Integer): Integer;
  begin
    // Manche Treiber liefern negative Werte wenn unbekannt
    if Value < 0 then
      Result := -1
    else
      Result := Value;
  end;

begin
  Result := -1;

  if Trim(Sql) = '' then
    Exit;

  // letztes ; entfernen
  if Sql[Length(Sql)] = ';' then
    Delete(Sql, Length(Sql), 1);

  Screen.Cursor := crHourGlass;

  try
    case FDatabaseType of

{$IFNDEF WIN64}
      dtLocal:
      begin
        BDEQuery := TQuery.Create(nil);
        try
          BDEQuery.DatabaseName := DB_BDE.DatabaseName;
          BDEQuery.SQL.Text := Sql;

          BDEQuery.ExecSQL;

          try
            Result := NormalizeRowsAffected(BDEQuery.RowsAffected);
          except
            Result := -1;
          end;

        finally
          BDEQuery.Free;
        end;
      end;
{$ENDIF}

      dtInterbase:
      begin
        IBQuery := TIBQuery.Create(nil);
        try
          IBQuery.Database := DB_IB;
          IBQuery.Transaction := DB_IB_Trans;
          IBQuery.SQL.Text := Sql;

          IBQuery.ExecSQL;

          try
            Result := NormalizeRowsAffected(IBQuery.RowsAffected);
          except
            Result := -1;
          end;

        finally
          IBQuery.Free;
        end;
      end;

      dtFirebird:
      begin
        FBQuery := TFDQuery.Create(nil);
        try
          FBQuery.Connection := DB_FB;
          FBQuery.Transaction := DB_FB_Trans;
          FBQuery.SQL.Text := Sql;

          FBQuery.ExecSQL;

          try
            Result := NormalizeRowsAffected(FBQuery.RowsAffected);
          except
            Result := -1;
          end;

        finally
          FBQuery.Free;
        end;
      end;

      dtAccess,
      dtSqlServer,
      dtMySql:
      begin
        ADOQuery := TADOQuery.Create(nil);
        try
          ADOQuery.Connection := DB_ADO;
          ADOQuery.CommandTimeout := 86400;
          ADOQuery.ParamCheck := False;
          ADOQuery.SQL.Text := Sql;

          ADOQuery.ExecSQL;

          try
            Result := NormalizeRowsAffected(ADOQuery.RowsAffected);

            // ADO liefert manchmal 0 oder -1 obwohl erfolgreich
            // => unbekannt
            if Result < 0 then
              Result := -1;

          except
            Result := -1;
          end;

        finally
          ADOQuery.Free;
        end;
      end;

    else
      raise Exception.Create(
        '(TDbToolDatabase.ExecSql) ' + SInternalError);
    end;

  finally
    Screen.Cursor := crDefault;
  end;
end;

procedure TDbToolDatabase.GetAllViews(sl: TStringList);
var
  q: TDataSet;
begin
  if not ViewDetectionImplemented then
    exit;

  if DatabaseType = dtSqlServer then
  begin
    q := Query('SELECT v.name FROM sys.views v'); // do not localize
    try
      while not q.Eof do
      begin
        sl.Add(q.Fields[0].AsWideString);
        q.Next;
      end;
    finally
      FreeAndNil(q);
    end;
  end;

  if DatabaseType in [dtInterbase, dtFirebird] then
  begin
    q := Query('SELECT rdb$relation_name FROM rdb$relations WHERE rdb$relation_type = 1'); // do not localize
    try
      while not q.Eof do
      begin
        sl.Add(q.Fields[0].AsWideString);
        q.Next;
      end;
    finally
      FreeAndNil(q);
    end;
  end;
end;

procedure TDbToolDatabase.GetAllStoredProcedures(sl: TStringList);
var
  q: TDataSet;
begin
  if not GetAllStoredProcedures_Implemented then
    exit;

  if DatabaseType = dtSqlServer then
  begin
    q := Query('select name ' + // do not localize
               'from dbo.sysobjects ' + // do not localize
               'where xtype = ''P'' and name not like ''dt_%'';'); // do not localize
    try
      while not q.Eof do
      begin
        sl.Add(q.Fields[0].AsWideString);
        q.Next;
      end;
    finally
      FreeAndNil(q);
    end;
  end;

  if DatabaseType in [dtInterbase, dtFirebird] then
  begin
    q := Query('select RDB$PROCEDURE_NAME from RDB$PROCEDURES'); // do not localize
    try
      while not q.Eof do
      begin
        sl.Add(q.Fields[0].AsWideString);
        q.Next;
      end;
    finally
      FreeAndNil(q);
    end;
  end;
end;

function TDbToolDatabase.IsStoredProcedure(procedureName: string): boolean;
var
  sl: TStringList;
begin
  sl := TStringList.Create;
  try
    GetAllStoredProcedures(sl);
    result := sl.IndexOf(procedureName) >= 0;
  finally
    FreeAndNil(sl);
  end;
end;

function TDbToolDatabase.GetStoredProcedureDefinition(procedureName: string): string;

  function _ExtractParams(const SQL: string): string;
  var
    Matches: TMatchCollection;
    M: TMatch;
  begin
    // Sucht nach Parametern wie: @von int
    Matches := TRegEx.Matches(SQL, '@(\w+)\s+\w+');

    result := '';
    for M in Matches do
    begin
      if result <> '' then
        result := result + ', ';
      // Group[1] enthält den Parameternamen ohne @
      result := result + Format('@%s=xxx', [M.Groups[1].Value]);
    end;
  end;

var
  q: TDataSet;
  M: TMatch;
  p: integer;
  tmp: string;
begin
  result := '';
  if not GetStoredProcedureDefinition_Implemented then
    exit;

  if DatabaseType = dtSqlServer then
  begin
    q := Query('SELECT OBJECT_DEFINITION (OBJECT_ID(N''' + procedureName + '''))'); // do not localize
    try
      if q.RecordCount = 0 then
        exit;
      if Trim(q.Fields[0].AsWideString) = '' then
        exit;

      M := TRegEx.Match(
        LowerCase(q.Fields[0].AsWideString),
        '\bas\b' // do not localize
      );

      tmp := '';
      if M.Success then
      begin
        p := M.Index;
        tmp := ' ' + _ExtractParams(Copy(q.Fields[0].AsWideString, 1, p));
      end;

      result := '-- ' + SExecuteStoredProcedureWith_ + #13#10;
      if KnownProductDb <> ptOther then
         result := result + '-- exec ' + // do not localize
          Trim(SQL_Escape_String(procedureName) + tmp) + #13#10 +
          Trim(q.Fields[0].AsWideString)
      else
        result := result + '-- EXEC ' + // do not localize
          Trim(SQL_Escape_String(procedureName) + tmp) + #13#10 +
          Trim(q.Fields[0].AsWideString);
      result := result + #13#10;
    finally
      FreeAndNil(q);
    end;
  end;
end;

function TDbToolDatabase.IsView(viewName: string): boolean;
var
  q: TDataSet;
begin
  result := false;
  if not ViewDetectionImplemented then
    exit;

  if DatabaseType = dtSqlServer then
  begin
    q := Query('SELECT top 1 v.name ' + // do not localize
               'FROM sys.views v ' + // do not localize
               'WHERE v.name = ''' + SQL_Escape_String(viewName) + ''''); // do not localize
    try
      result := q.RecordCount > 0;
    finally
      FreeAndNil(q);
    end;
  end;

  if DatabaseType in [dtInterbase, dtFirebird] then
  begin
    q := Query('SELECT * FROM rdb$relations ' + // do not localize
               'WHERE rdb$relation_type = 1 AND ' + // do not localize
               '      rdb$relation_name = ''' + SQL_Escape_String(viewName) + ''''); // do not localize
    try
      result := q.RecordCount > 0;
    finally
      FreeAndNil(q);
    end;
  end;
end;

function TDbToolDatabase.GetViewDefinition_Implemented: boolean;
begin
  result := DatabaseType in [dtSqlServer, dtInterbase, dtFirebird];
  // TODO: Also implement other DBMS in the future
end;

function TDbToolDatabase.GetViewDefinition(viewName: string): string;
var
  q: TDataSet;
  p: integer;
  M: TMatch;
begin
  result := '';
  if not GetViewDefinition_Implemented then
    exit;

  if DatabaseType = dtSqlServer then
  begin
    q := Query('SELECT m.definition, m.uses_ansi_nulls, m.uses_quoted_identifier ' + // do not localize
               'FROM sys.views v ' + // do not localize
               'INNER JOIN sys.sql_modules m ON m.object_id = v.object_id ' + // do not localize
               'WHERE v.name = ''' + SQL_Escape_String(viewName) + ''''); // do not localize
    try
      if q.RecordCount = 0 then
        exit;
      result := q.Fields[0].AsWideString;
      if Trim(result) = '' then
        exit;

      M := TRegEx.Match(
        LowerCase(Result),
        '\bas\b' // do not localize
      );

      if M.Success then
        p := M.Index
      else
      begin
        p := 0;
        Assert(false);
      end;

      if p > 0 then
        result := Copy(result, p + 3, Length(result) - (p + 3) + 1);
      result := Trim(result);
      if result = '' then
        exit;
      result := '-- ALTER VIEW ' + SQL_Escape_TableName(viewName) + ' AS' + #13#10 + result; // do not localize

      if q.Fields[2].AsBoolean then
        result := SET_QUOTED_IDENTIFIER_ON + result
      else
        result := SET_QUOTED_IDENTIFIER_OFF + result;

      if q.Fields[1].AsBoolean then
        result := SET_ANSI_NULLS_ON + result
      else
        result := SET_ANSI_NULLS_OFF + result;
    finally
      FreeAndNil(q);
    end;
  end;

  if DatabaseType in [dtInterbase, dtFirebird] then
  begin
    q := Query('SELECT rdb$view_source ' + // do not localize
               'FROM rdb$relations ' + // do not localize
               'WHERE rdb$relation_type = 1 and rdb$relation_name = ''' + SQL_Escape_String(viewName) + ''''); // do not localize
    try
      if q.RecordCount = 0 then
        exit;
      result := q.Fields[0].AsWideString;

      result := StringReplace(result, #13#10, #10, [rfReplaceall]);
      result := StringReplace(result, #10, #13#10, [rfReplaceall]);

      result := '-- ALTER VIEW ' + SQL_Escape_TableName(viewName) + ' AS' + #13#10
        + result; // do not localize
    finally
      FreeAndNil(q);
    end;
  end;
end;

function TDbToolDatabase.Query(Sql: String): TDataSet;
var
  dummy: integer;
begin
  result := Query(Sql, dummy);
end;

function TDbToolDatabase.IsLastStatementReturningRows(const S: string): Boolean;
type
  TSQLTokenKind = (stkWord, stkQuotedIdentifier, stkSymbol);

  TSQLToken = record
    Kind: TSQLTokenKind;
    Value: string;
  end;

  TSQLTokenArray = array of TSQLToken;

var
  Tokens: TSQLTokenArray;
  SQL: string;
  I, LastStart, LastEnd, NextStatement, MainIndex: Integer;


  // ---------------------------------------------------------
  // SET xxx ON / SET xxx OFF entfernen
  // Andere SET-Anweisungen bleiben erhalten
  // ---------------------------------------------------------
  function RemoveSetCommands(const AValue: string): string;
  begin
    Result := TRegEx.Replace(
      AValue,
      '(?im)^[ \t]*SET[ \t]+[A-Z_][A-Z0-9_]*[ \t]+(?:ON|OFF)[ \t]*;?[ \t]*(?:\r?\n|$)',
      ''
    ).TrimLeft;
  end;


  // ---------------------------------------------------------
  // SQL-Zeichen erkennen
  // ---------------------------------------------------------
  function IsSQLWordChar(C: Char): Boolean;
  begin
    Result :=
      ((C >= 'A') and (C <= 'Z')) or
      ((C >= 'a') and (C <= 'z')) or
      ((C >= '0') and (C <= '9')) or
      (C in ['_', '@', '#', '$']) or
      (Ord(C) > 127);
  end;


  // ---------------------------------------------------------
  // Token hinzufügen
  // ---------------------------------------------------------
  procedure AddToken(
    const Value: string;
    Kind: TSQLTokenKind);
  var
    N: Integer;
  begin
    N := Length(Tokens);
    SetLength(Tokens, N + 1);

    Tokens[N].Value := Value;
    Tokens[N].Kind := Kind;
  end;


  // ---------------------------------------------------------
  // Prüfen, ob ein Token ein bestimmtes Keyword ist
  // ---------------------------------------------------------
  function TokenIs(
    Index: Integer;
    const Value: string): Boolean;
  begin
    Result :=
      (Index >= 0) and
      (Index <= High(Tokens)) and
      (Tokens[Index].Kind = stkWord) and
      SameText(Tokens[Index].Value, Value);
  end;


  // ---------------------------------------------------------
  // Zeilenumbruch erkennen
  // ---------------------------------------------------------
  function IsLineBreak(Index: Integer): Boolean;
  begin
    Result :=
      (Index >= 0) and
      (Index <= High(Tokens)) and
      (Tokens[Index].Kind = stkSymbol) and
      (Tokens[Index].Value = #10);
  end;


  // ---------------------------------------------------------
  // Nächstes Token ohne Zeilenumbrüche
  // ---------------------------------------------------------
  function NextCodeToken(Index: Integer): Integer;
  begin
    Result := Index;

    while (Result <= High(Tokens)) and
          IsLineBreak(Result) do
      Inc(Result);
  end;


  // ---------------------------------------------------------
  // Prüfen, ob WITH tatsächlich eine CTE einleitet
  // ---------------------------------------------------------
  function LooksLikeCTEStart(Index: Integer): Boolean;
  var
    P, Depth: Integer;
  begin
    Result := False;

    P := NextCodeToken(Index + 1);

    // CTE-Name
    if P > High(Tokens) then
      Exit;

    if not (Tokens[P].Kind in [stkWord, stkQuotedIdentifier]) then
      Exit;

    P := NextCodeToken(P + 1);

    // Optionale Spaltenliste: WITH CTE (ID, NAME) AS ...
    if (P <= High(Tokens)) and
       (Tokens[P].Kind = stkSymbol) and
       (Tokens[P].Value = '(') then
    begin
      Depth := 1;
      Inc(P);

      while (P <= High(Tokens)) and (Depth > 0) do
      begin
        if Tokens[P].Kind = stkSymbol then
        begin
          if Tokens[P].Value = '(' then
            Inc(Depth)
          else
          if Tokens[P].Value = ')' then
            Dec(Depth);
        end;

        Inc(P);
      end;

      P := NextCodeToken(P);
    end;

    // AS
    if not TokenIs(P, 'AS') then
      Exit;

    P := NextCodeToken(P + 1);

    // Danach muss die CTE-Definition beginnen
    Result :=
      (P <= High(Tokens)) and
      (Tokens[P].Kind = stkSymbol) and
      (Tokens[P].Value = '(');
  end;


  // ---------------------------------------------------------
  // Möglichen Beginn einer neuen SQL-Anweisung erkennen
  // ---------------------------------------------------------
  function IsStatementStart(Index: Integer): Boolean;
  begin
    Result :=
      TokenIs(Index, 'SELECT') or
      TokenIs(Index, 'INSERT') or
      TokenIs(Index, 'UPDATE') or
      TokenIs(Index, 'DELETE') or
      TokenIs(Index, 'MERGE') or
      TokenIs(Index, 'EXEC') or
      TokenIs(Index, 'EXECUTE') or
      TokenIs(Index, 'DECLARE') or
      TokenIs(Index, 'SHOW') or
      TokenIs(Index, 'EXPLAIN') or
      TokenIs(Index, 'DESCRIBE') or
      TokenIs(Index, 'DESC') or
      TokenIs(Index, 'CALL') or
      TokenIs(Index, 'PRAGMA');

    if not Result and TokenIs(Index, 'WITH') then
      Result := LooksLikeCTEStart(Index);
  end;


  // ---------------------------------------------------------
  // SELECT nach UNION / EXCEPT / INTERSECT gehört zur Abfrage
  // und ist kein neuer Befehl
  // ---------------------------------------------------------
  function IsAfterSetOperator(Index: Integer): Boolean;
  var
    P: Integer;
  begin
    Result := False;

    P := Index - 1;

    while (P >= 0) and IsLineBreak(P) do
      Dec(P);

    if TokenIs(P, 'ALL') then
    begin
      Dec(P);

      while (P >= 0) and IsLineBreak(P) do
        Dec(P);
    end;

    Result :=
      TokenIs(P, 'UNION') or
      TokenIs(P, 'EXCEPT') or
      TokenIs(P, 'INTERSECT');
  end;


  // ---------------------------------------------------------
  // SQL-String tokenisieren
  // Zeilenumbrüche bleiben ausdrücklich erhalten!
  // ---------------------------------------------------------
  procedure TokenizeSQL(const AValue: string);
  var
    P, Len, StartPos: Integer;
    CommentDepth: Integer;
  begin
    Tokens := nil;

    P := 1;
    Len := Length(AValue);

    while P <= Len do
    begin

      // Zeilenumbrüche erhalten
      if AValue[P] in [#10, #13] then
      begin
        if (AValue[P] = #13) and
           (P < Len) and
           (AValue[P + 1] = #10) then
          Inc(P);

        AddToken(#10, stkSymbol);
        Inc(P);
        Continue;
      end;


      // Leerzeichen und Tabs
      if AValue[P] <= ' ' then
      begin
        Inc(P);
        Continue;
      end;


      // Einzeiliger Kommentar
      if (AValue[P] = '-') and
         (P < Len) and
         (AValue[P + 1] = '-') then
      begin
        while (P <= Len) and
              not (AValue[P] in [#10, #13]) do
          Inc(P);

        Continue;
      end;


      // Mehrzeiliger Kommentar
      if (AValue[P] = '/') and
         (P < Len) and
         (AValue[P + 1] = '*') then
      begin
        Inc(P, 2);
        CommentDepth := 1;

        while (P <= Len) and (CommentDepth > 0) do
        begin
          if (P < Len) and
             (AValue[P] = '/') and
             (AValue[P + 1] = '*') then
          begin
            Inc(CommentDepth);
            Inc(P, 2);
          end
          else
          if (P < Len) and
             (AValue[P] = '*') and
             (AValue[P + 1] = '/') then
          begin
            Dec(CommentDepth);
            Inc(P, 2);
          end
          else
          begin
            // Zeilenumbrüche innerhalb von Kommentaren erhalten
            if AValue[P] in [#10, #13] then
            begin
              if (AValue[P] = #13) and
                 (P < Len) and
                 (AValue[P + 1] = #10) then
                Inc(P);

              AddToken(#10, stkSymbol);
            end;

            Inc(P);
          end;
        end;

        Continue;
      end;


      // String-Literale ignorieren
      if AValue[P] = '''' then
      begin
        Inc(P);

        while P <= Len do
        begin
          if AValue[P] = '''' then
          begin
            if (P < Len) and (AValue[P + 1] = '''') then
              Inc(P, 2)
            else
            begin
              Inc(P);
              Break;
            end;
          end
          else
            Inc(P);
        end;

        Continue;
      end;


      // Geklammerte Bezeichner
      if AValue[P] = '[' then
      begin
        Inc(P);

        while P <= Len do
        begin
          if AValue[P] = ']' then
          begin
            if (P < Len) and (AValue[P + 1] = ']') then
              Inc(P, 2)
            else
            begin
              Inc(P);
              Break;
            end;
          end
          else
            Inc(P);
        end;

        AddToken('', stkQuotedIdentifier);
        Continue;
      end;


      // Doppelt quotierte Bezeichner
      if AValue[P] = '"' then
      begin
        Inc(P);

        while P <= Len do
        begin
          if AValue[P] = '"' then
          begin
            if (P < Len) and (AValue[P + 1] = '"') then
              Inc(P, 2)
            else
            begin
              Inc(P);
              Break;
            end;
          end
          else
            Inc(P);
        end;

        AddToken('', stkQuotedIdentifier);
        Continue;
      end;


      // SQL-Wörter und Bezeichner
      if IsSQLWordChar(AValue[P]) then
      begin
        StartPos := P;

        while (P <= Len) and IsSQLWordChar(AValue[P]) do
          Inc(P);

        AddToken(
          Copy(AValue, StartPos, P - StartPos),
          stkWord
        );

        Continue;
      end;


      // Relevante SQL-Symbole
      if AValue[P] in ['(', ')', ',', ';'] then
      begin
        AddToken(AValue[P], stkSymbol);
        Inc(P);
        Continue;
      end;


      Inc(P);
    end;
  end;


  // ---------------------------------------------------------
  // Hauptanweisung einer CTE finden
  // ---------------------------------------------------------
  function FindMainStatementIndex(
    StartIndex, EndIndex: Integer): Integer;
  var
    P, Depth: Integer;
  begin
    Result := -1;
    Depth := 0;

    for P := StartIndex + 1 to EndIndex do
    begin
      if Tokens[P].Kind = stkSymbol then
      begin
        if Tokens[P].Value = '(' then
          Inc(Depth)
        else
        if Tokens[P].Value = ')' then
        begin
          if Depth > 0 then
            Dec(Depth);
        end
        else
        if (Tokens[P].Value = ';') and (Depth = 0) then
          Exit;
      end;

      if (Depth = 0) and (Tokens[P].Kind = stkWord) then
      begin
        if TokenIs(P, 'SELECT') or
           TokenIs(P, 'INSERT') or
           TokenIs(P, 'UPDATE') or
           TokenIs(P, 'DELETE') or
           TokenIs(P, 'MERGE') then
        begin
          Result := P;
          Exit;
        end;
      end;
    end;
  end;


  // ---------------------------------------------------------
  // Ende einer SQL-Anweisung finden
  // Semikolon ODER neuer Befehl in neuer Zeile
  // ---------------------------------------------------------
  function FindStatementEnd(StartIndex: Integer): Integer;
  var
    P, Depth, Main: Integer;
    NextToken: Integer;
  begin
    Result := High(Tokens) + 1;
    Depth := 0;

    Main := StartIndex;

    if TokenIs(StartIndex, 'WITH') then
      Main := FindMainStatementIndex(
        StartIndex,
        High(Tokens)
      );

    for P := StartIndex to High(Tokens) do
    begin
      if Tokens[P].Kind = stkSymbol then
      begin
        if Tokens[P].Value = '(' then
          Inc(Depth)
        else
        if Tokens[P].Value = ')' then
        begin
          if Depth > 0 then
            Dec(Depth);
        end
        else
        if (Tokens[P].Value = ';') and (Depth = 0) then
        begin
          Result := P;
          Exit;
        end
        else
        if (Tokens[P].Value = #10) and (Depth = 0) then
        begin
          // Vor der eigentlichen CTE-Hauptanweisung
          // darf nicht getrennt werden.
          if P <= Main then
            Continue;

          NextToken := NextCodeToken(P + 1);

          if (NextToken <= High(Tokens)) and
             IsStatementStart(NextToken) then
          begin
            // SELECT nach UNION etc. gehört weiterhin zur Abfrage
            if TokenIs(NextToken, 'SELECT') and
               IsAfterSetOperator(NextToken) then
              Continue;

            // SELECT als Datenquelle eines INSERT
            if TokenIs(Main, 'INSERT') and
               TokenIs(NextToken, 'SELECT') then
              Continue;

            // MERGE enthält UPDATE / INSERT als Bestandteile
            // seiner eigenen Syntax. MERGE wird durch Semikolon
            // abgegrenzt.
            if TokenIs(Main, 'MERGE') then
              Continue;

            Result := P;
            Exit;
          end;
        end;
      end;
    end;
  end;


  // ---------------------------------------------------------
  // SQL-Keyword auf oberster Klammer-Ebene suchen
  // ---------------------------------------------------------
  function FindTopLevelWord(
    StartIndex, EndIndex: Integer;
    const SearchWord: string): Integer;
  var
    P, Depth: Integer;
  begin
    Result := -1;
    Depth := 0;

    for P := StartIndex to EndIndex do
    begin
      if Tokens[P].Kind = stkSymbol then
      begin
        if Tokens[P].Value = '(' then
          Inc(Depth)
        else
        if Tokens[P].Value = ')' then
        begin
          if Depth > 0 then
            Dec(Depth);
        end;
      end;

      if (Depth = 0) and TokenIs(P, SearchWord) then
      begin
        Result := P;
        Exit;
      end;
    end;
  end;


begin
  Result := False;

  // SET xxx ON / OFF entfernen
  SQL := RemoveSetCommands(S);

  // SQL tokenisieren
  TokenizeSQL(SQL);

  if Length(Tokens) = 0 then
    Exit;


  // ---------------------------------------------------------
  // Alle Anweisungen durchlaufen
  // Start und Ende der letzten Anweisung merken
  // ---------------------------------------------------------
  LastStart := -1;
  LastEnd := -1;

  I := 0;

  while I <= High(Tokens) do
  begin
    // Semikolons und Zeilenumbrüche überspringen
    while (I <= High(Tokens)) and
          (
            IsLineBreak(I) or
            ((Tokens[I].Kind = stkSymbol) and
             (Tokens[I].Value = ';'))
          ) do
      Inc(I);

    if I > High(Tokens) then
      Break;

    LastStart := I;

    NextStatement := FindStatementEnd(I);

    LastEnd := NextStatement - 1;

    I := NextStatement + 1;
  end;


  if LastStart < 0 then
    Exit;


  // ---------------------------------------------------------
  // Letzte Anweisung bestimmen
  // ---------------------------------------------------------
  MainIndex := LastStart;

  if TokenIs(LastStart, 'WITH') then
    MainIndex := FindMainStatementIndex(
      LastStart,
      LastEnd
    );

  if (MainIndex < 0) or (MainIndex > LastEnd) then
    Exit;


  // ---------------------------------------------------------
  // Ist die letzte Anweisung ein SELECT?
  // ---------------------------------------------------------
  if TokenIs(MainIndex, 'SELECT') then
  begin
    // SELECT INTO erzeugt eine Tabelle
    Result :=
      FindTopLevelWord(
        MainIndex + 1,
        LastEnd,
        'INTO'
      ) < 0;

    Exit;
  end;

  // Befehle, die Ergebnismengen zurückgeben können
  if TokenIs(MainIndex, 'SHOW') or
     TokenIs(MainIndex, 'EXPLAIN') or
     TokenIs(MainIndex, 'DESCRIBE') or
     TokenIs(MainIndex, 'DESC') then
  begin
    Result := True;
    Exit;
  end;

  // Stored Procedures können Resultsets liefern
  if TokenIs(MainIndex, 'CALL') then
  begin
    Result := True;
    Exit;
  end;
end;

function TDbToolDatabase.Query(
  Sql: String;
  out RowsAffected: Integer
): TDataSet;
// Achtung: Ergebnis muss mit Free() freigegeben werden
var
  IBQuery: TIBQuery;
  FBQuery: TFDQuery;
{$IFNDEF WIN64}
  BDEQuery: TQuery;
{$ENDIF}
  ADOQuery: TADOQuery;

  function NormalizeRowsAffected(Value: Integer): Integer;
  begin
    if Value < 0 then
      Result := -1
    else
      Result := Value;
  end;

begin
  Result := nil;
  RowsAffected := -1;

  Sql := Trim(Sql);

  if Sql = '' then
    Exit;

  if Sql[Length(Sql)] = ';' then
    Delete(Sql, Length(Sql), 1);

  Screen.Cursor := crHourGlass;

  try
    case FDatabaseType of

{$IFNDEF WIN64}
      dtLocal:
      begin
        BDEQuery := TQuery.Create(nil);

        try
          BDEQuery.DatabaseName := DB_BDE.DatabaseName;
          BDEQuery.BeforeDelete := BeforeDelete;
          BDEQuery.SQL.Text := Sql;

          if IsLastStatementReturningRows(Sql) then
          begin
            BDEQuery.Open;

            Result := BDEQuery;

            try
              RowsAffected :=
                NormalizeRowsAffected(BDEQuery.RowsAffected);
            except
              RowsAffected := -1;
            end;
          end
          else
          begin
            BDEQuery.ExecSQL;

            try
              RowsAffected :=
                NormalizeRowsAffected(BDEQuery.RowsAffected);
            except
              RowsAffected := -1;
            end;

            BDEQuery.Free;
          end;

        except
          BDEQuery.Free;
          raise;
        end;
      end;
{$ENDIF}

      dtInterbase:
      begin
        if IsLastStatementReturningRows(Sql) then
        begin
          IBQuery := TIBQuery.Create(nil);

          try
            IBQuery.Database := DB_IB;
            IBQuery.Transaction := DB_IB_Trans;
            IBQuery.BeforeDelete := BeforeDelete;
            IBQuery.SQL.Text := Sql;

            IBQuery.Open;

            Result := IBQuery;

            try
              RowsAffected :=
                NormalizeRowsAffected(IBQuery.RowsAffected);
            except
              RowsAffected := -1;
            end;

          except
            IBQuery.Free;
            raise;
          end;
        end
        else
        begin
          DB_IB.ExecuteImmediate(Sql, DB_IB_Trans);

          // IBX liefert hier oft nichts brauchbares
          RowsAffected := -1;
        end;
      end;

      dtFirebird:
      begin
        if IsLastStatementReturningRows(Sql) then
        begin
          FBQuery := TFDQuery.Create(nil);

          try
            FBQuery.Connection := DB_FB;
            FBQuery.Transaction := DB_FB_Trans;
            FBQuery.BeforeDelete := BeforeDelete;
            FBQuery.SQL.Text := Sql;

            FBQuery.Open;

            Result := FBQuery;

            try
              RowsAffected :=
                NormalizeRowsAffected(FBQuery.RowsAffected);
            except
              RowsAffected := -1;
            end;

          except
            FBQuery.Free;
            raise;
          end;
        end
        else
        begin
          try
            RowsAffected := DB_FB.ExecSQL(Sql);

            RowsAffected :=
              NormalizeRowsAffected(RowsAffected);

          except
            RowsAffected := -1;
            raise;
          end;
        end;
      end;

      dtAccess,
      dtSqlServer,
      dtMySql:
      begin
        ADOQuery := TADOQuery.Create(nil);

        try
          ADOQuery.Connection := DB_ADO;
          ADOQuery.CommandTimeout := 3600; // 1h
          ADOQuery.ParamCheck := False;
          ADOQuery.BeforeDelete := BeforeDelete;
          ADOQuery.SQL.Text := Sql;

          if IsLastStatementReturningRows(Sql) then
          begin
            ADOQuery.Open;

            Result := ADOQuery;

            try
              RowsAffected :=
                NormalizeRowsAffected(ADOQuery.RowsAffected);
            except
              RowsAffected := -1;
            end;
          end
          else
          begin
            ADOQuery.ExecSQL;

            try
              RowsAffected :=
                NormalizeRowsAffected(ADOQuery.RowsAffected);
            except
              RowsAffected := -1;
            end;

            ADOQuery.Free;
          end;

        except
          ADOQuery.Free;
          raise;
        end;
      end;

    else
      raise Exception.Create(
        '(TDbToolDatabase.Query) ' + SInternalError);
    end;

  finally
    Screen.Cursor := crDefault;
  end;
end;

procedure TDbToolDatabase.GetPrimaryKeys(slPrimaryKeys: TStringList;
  Tablename: String);
var
  tmpTbl: TDataSet;
begin
  if FDatabaseType = dtSqlServer then
  begin
    tmpTbl := TADOQuery.Create(nil);
    try
      TADOQuery(tmpTbl).Connection := DB_ADO;
      TADOQuery(tmpTbl).Sql.Text :=
        'SELECT COLUMN_NAME FROM INFORMATION_SCHEMA.KEY_COLUMN_USAGE WHERE OBJECTPROPERTY(OBJECT_ID(CONSTRAINT_SCHEMA+''.''+CONSTRAINT_NAME), ''IsPrimaryKey'') = 1 AND TABLE_NAME = '''
        + Tablename + ''''; // do not localize
      tmpTbl.Active := true;
      while not tmpTbl.Eof do
      begin
        slPrimaryKeys.Add(tmpTbl.FieldByName('COLUMN_NAME').AsWideString);
        // do not localize
        tmpTbl.Next;
      end;
    finally
      FreeAndNil(tmpTbl);
    end;
  end
  else if FDatabaseType = dtAccess then
  // Geht auch mit dtSqlServer, aber dort ist OpenSchema so lahm
  begin
    tmpTbl := TADODataSet.Create(nil);
    try
      // TODO: Warum ist das so langsam???
      DB_ADO.OpenSchema(siPrimaryKeys, EmptyParam, EmptyParam,
        TADODataSet(tmpTbl));
      while not tmpTbl.Eof do
      begin
        if SQL_Escape_TableName(tmpTbl.FieldByName('TABLE_NAME').AsWideString) = Tablename
        then // do not localize
        begin
          slPrimaryKeys.Add(tmpTbl.FieldByName('COLUMN_NAME').AsWideString);
          // do not localize
        end;
        tmpTbl.Next;
      end;
    finally
      FreeAndNil(tmpTbl);
    end;
  end
  else
  begin
    // TODO: implement
  end;
end;

procedure TDbToolDatabase.GetForeignKeys(slForeignKeys: TStringList;
  Tablename: string);
var
  tmpTbl: TDataSet;
begin
  if FDatabaseType = dtSqlServer then
  begin
    tmpTbl := TADOQuery.Create(nil);
    try
      TADOQuery(tmpTbl).Connection := DB_ADO;
      TADOQuery(tmpTbl).Sql.Text :=
        'SELECT COLUMN_NAME FROM INFORMATION_SCHEMA.KEY_COLUMN_USAGE WHERE OBJECTPROPERTY(OBJECT_ID(CONSTRAINT_SCHEMA+''.''+CONSTRAINT_NAME), ''IsForeignKey'') = 1 AND TABLE_NAME = '''
        + Tablename + ''''; // do not localize
      tmpTbl.Active := true;
      while not tmpTbl.Eof do
      begin
        slForeignKeys.Add(tmpTbl.FieldByName('COLUMN_NAME').AsWideString);
        // do not localize
        tmpTbl.Next;
      end;
    finally
      FreeAndNil(tmpTbl);
    end;
  end
  else if FDatabaseType = dtAccess then
  // Geht auch mit dtSqlServer, aber dort ist OpenSchema so lahm
  begin
    tmpTbl := TADODataSet.Create(nil);
    try
      // TODO: Warum ist das so langsam???
      DB_ADO.OpenSchema(siForeignKeys, EmptyParam, EmptyParam,
        TADODataSet(tmpTbl));
      while not tmpTbl.Eof do
      begin
        if SQL_Escape_TableName(tmpTbl.FieldByName('FK_TABLE_NAME').AsWideString) = Tablename
        then // do not localize
        begin
          slForeignKeys.Add(tmpTbl.FieldByName('FK_COLUMN_NAME').AsWideString);
          // do not localize
        end;
        tmpTbl.Next;
      end;
    finally
      FreeAndNil(tmpTbl);
    end;
  end
  else
  begin
    // TODO: implement
  end;
end;

type
  TADOConnectionEx = class helper for TADOConnection
  public
    procedure GetTableNames_WithSchemaName(List: TStrings;
      SystemTables: boolean = false);
  end;

procedure TADOConnectionEx.GetTableNames_WithSchemaName(List: TStrings;
  SystemTables: boolean);
var
  TypeField, NameField, SchemaField: TField;
  TableType: string;
  DataSet: TADODataSet;
begin
  CheckActive;
  DataSet := TADODataSet.Create(nil);
  try
    OpenSchema(siTables, EmptyParam, EmptyParam, DataSet);
    TypeField := DataSet.FieldByName('TABLE_TYPE'); { do not localize }
    NameField := DataSet.FieldByName('TABLE_NAME'); { do not localize }
    SchemaField := DataSet.FieldByName('TABLE_SCHEMA'); { do not localize }
    List.BeginUpdate;
    try
      List.Clear;
      while not DataSet.Eof do
      begin
        TableType := TypeField.AsWideString;
        if (TableType = 'TABLE') or (TableType = 'VIEW') or { do not localize }
          (SystemTables and (TableType = 'SYSTEM TABLE'))
        then { do not localize }
        begin
          if Assigned(SchemaField) and (SchemaField.AsWideString <> '') and
            (SchemaField.AsWideString <> 'dbo') then { do not localize }
            List.Add(SchemaField.AsWideString + '.' + NameField.AsWideString)
          else
            List.Add(NameField.AsWideString);
        end;
        DataSet.Next;
      end;
    finally
      List.EndUpdate;
    end;
  finally
    FreeAndNil(DataSet);
  end;
end;

procedure TDbToolDatabase.GetTableNames(Dest: TStringList);
{$IFNDEF WIN64}
var
  FindRec: TSearchRec;
{$ENDIF}
begin

  if not Assigned(Dest) then
    raise Exception.Create
      ('(TDbToolDatabase.GetTableNames) NULL-Zeiger als Parameter');

  case FDatabaseType of
{$IFNDEF WIN64}
    dtLocal:
      begin
        Dest.Clear;

        if findfirst(IncludeTrailingPathDelimiter(DB_BDE.DatabaseName) + '*.db',
          faAnyFile, FindRec) = 0 then // do not localize
        begin
          repeat
            Dest.Add(FindRec.Name);
          until findnext(FindRec) <> 0;
        end;
        findclose(FindRec);

        if findfirst(IncludeTrailingPathDelimiter(DB_BDE.DatabaseName) +
          '*.dbf', faAnyFile, FindRec) = 0 then // do not localize
        begin
          repeat
            Dest.Add(FindRec.Name);
          until findnext(FindRec) <> 0;
        end;
        findclose(FindRec);
      end;
{$ENDIF}
    dtInterbase:
      begin
        DB_IB.GetTableNames(Dest);
      end;

    dtFirebird:
      begin
        DB_FB.GetTableNames('', 'DBO', '%', Dest, [osMy, osSystem, osOther], [tkTable, tkView]);
      end;

    dtAccess, dtSqlServer, dtMySql:
      begin
        DB_ADO.GetTableNames_WithSchemaName(Dest);
      end;

  else
    raise Exception.Create('(TDbToolDatabase.GetTableNames) ' + SInternalError);
  end;
  Dest.Sort;
end;

function TDbToolDatabase.GetFieldDefs(aTable: TDataSet): TFieldDefs;
begin
  result := aTable.FieldDefs;
end;

function TDbToolDatabase.GetIndexDefs(aTableName: string): TIndexDefs;

  function FindIndexDef(IndexDefs: TIndexDefs; const Name: string): TIndexDef;
  var
    I: Integer;
  begin
    for I := 0 to IndexDefs.Count - 1 do
      if SameText(IndexDefs[I].Name, Name) then
        Exit(IndexDefs[I]);
    Result := nil;
  end;

var
{$IFNDEF WIN64}
  bdeReturn: TTable;
{$ENDIF}
  adoReturn: TADOTable;
  ibReturn: TIBTable;
  fbReturn: TFDTable;
  rsSchema: TAdoDataset;
  idxName: string;
  colName: string;
  isUnique: boolean;
  isPrimary: boolean;
  idx: TIndexDef;
begin
  case FDatabaseType of
{$IFNDEF WIN64}
    dtLocal:
      begin
        Screen.Cursor := crHourGlass;
        try
          bdeReturn := TTable.Create(DB_BDE);
          bdeReturn.DatabaseName := DB_BDE.DatabaseName;
          bdeReturn.Tablename := SQL_Escape_TableName(aTableName);
          bdeReturn.DisableControls; // Performance?
          bdeReturn.IndexDefs.Update; // neu hinzugemacht, geht nicht
          //bdeReturn.Open;
          result := TTable(bdeReturn).IndexDefs;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;
{$ENDIF}
    dtInterbase:
      begin
        Screen.Cursor := crHourGlass;
        try
          ibReturn := TIBTable.Create(DB_IB);
          ibReturn.Database := DB_IB;
          ibReturn.Tablename := SQL_Escape_TableName(aTableName);
          ibReturn.DisableControls; // Performance?
          ibReturn.IndexDefs.Update; // neu hinzugemacht, geht nicht
          //ibReturn.Open;
          result := TIBTable(ibReturn).IndexDefs;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;

    dtFirebird:
      begin
        Screen.Cursor := crHourGlass;
        try
          fbReturn := TFDTable.Create(DB_FB);
          fbReturn.Connection := DB_FB;
          fbReturn.Tablename := SQL_Escape_TableName(aTableName);
          fbReturn.DisableControls; // Performance?
          fbReturn.IndexDefs.Update; // neu hinzugemacht, geht nicht
          //fbReturn.Open;
          result := TFDTable(fbReturn).IndexDefs;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;

    dtAccess, dtSqlServer, dtMySql:
    begin
      Screen.Cursor := crHourGlass;
      try
        adoReturn := TADOTable.Create(DB_ADO);
        adoReturn.Connection := DB_ADO;
        adoReturn.TableName := SQL_Escape_TableName(aTableName);
        //adoReturn.Open;

        // IndexDefs manuell aus Schema befüllen
        adoReturn.IndexDefs.Clear;
        rsSchema := TADODataSet.Create(nil);
        try
          DB_ADO.OpenSchema(siIndexes,
            VarArrayOf([Unassigned, Unassigned, Unassigned,
                         Unassigned, aTableName]),
            EmptyParam, rsSchema);
          while not rsSchema.Eof do
          begin
            idxName := rsSchema.FieldByName('INDEX_NAME').AsWideString;
            colName := rsSchema.FieldByName('COLUMN_NAME').AsWideString;
            isUnique := not rsSchema.FieldByName('UNIQUE').AsBoolean;
            isPrimary := rsSchema.FieldByName('PRIMARY_KEY').AsBoolean;

            // Existiert der Index schon? (Multi-Column-Index)
            idx := FindIndexDef(adoReturn.IndexDefs, idxName);
            if idx <> nil then
              idx.Fields := idx.Fields + ';' + colName
            else
            begin
              idx := adoReturn.IndexDefs.AddIndexDef;
              idx.Name := idxName;
              idx.Fields := colName;
              if isPrimary then
                idx.Options := [ixPrimary, ixUnique]
              else if isUnique then
                idx.Options := [ixUnique];
            end;
            rsSchema.Next;
          end;
        finally
          FreeAndNil(rsSchema);
        end;
        result := adoReturn.IndexDefs;
        exit;
      finally
        Screen.Cursor := crDefault;
      end;
    end;

    (*
    dtAccess, dtSqlServer, dtMySql:
      begin
        Screen.Cursor := crHourGlass;
        try
          adoReturn := TADOTable.Create(DB_ADO);
          adoReturn.Connection := DB_ADO;
          adoReturn.Tablename := SQL_Escape_TableName(aTableName);
          adoReturn.DisableControls; // Performance?
          adoReturn.IndexDefs.Update; // neu hinzugemacht, geht nicht
          //adoReturn.Open;
          result := TADOTable(adoReturn).IndexDefs;
          exit;
        finally
          Screen.Cursor := crDefault;
        end;
      end;
    *)

  else
    raise Exception.Create('(TDbToolDatabase.GetIndexDefs) ' + SInternalError);
  end;
end;

function TDbToolDatabase.GetIndexDefs(aTable: TDataSet): TIndexDefs;
begin
{$IFNDEF WIN64}
  if aTable.ClassNameIs('TTable') then // do not localize
    result := TTable(aTable).IndexDefs
  else
{$ENDIF}
    if aTable.ClassNameIs('TIBTable') then // do not localize
      result := TIBTable(aTable).IndexDefs
    else if aTable.ClassNameIs('TFDTable') then // do not localize
      result := TFDTable(aTable).IndexDefs
    else if aTable.ClassNameIs('TADOTable') then // do not localize
      result := TADOTable(aTable).IndexDefs
    else
      raise Exception.Create('(TDbToolDatabase.GetIndexDefs) ' +
        SInternalError);
end;

procedure TDbToolDatabase.RefreshTable(aTable: TDataSet);
begin
{$IFNDEF WIN64}
  if aTable.ClassNameIs('TTable') then // do not localize
  begin
    TTable(aTable).Refresh;
  end
  else if aTable.ClassNameIs('TQuery') then // do not localize
  begin
    TQuery(aTable).Active := false;
    TQuery(aTable).Active := true;
  end
  else
{$ENDIF}
    if aTable.ClassNameIs('TIBTable') then // do not localize
    begin
      TIBTable(aTable).Refresh;
    end
    else if aTable.ClassNameIs('TIBQuery') then // do not localize
    begin
      TIBQuery(aTable).Active := false;
      TIBQuery(aTable).Active := true;
    end
    else if aTable.ClassNameIs('TFDTable') then // do not localize
    begin
      TFDTable(aTable).Refresh;
    end
    else if aTable.ClassNameIs('TFDQuery') then // do not localize
    begin
      TFDQuery(aTable).Active := false;
      TFDQuery(aTable).Active := true;
    end
    else if aTable.ClassNameIs('TADOTable') then // do not localize
    begin
      //TADOTable(aTable).Requery;
      TADOTable(aTable).Active := false;
      TADOTable(aTable).Active := true;
    end
    else if aTable.ClassNameIs('TAdoQuery') then // do not localize
    begin
      TADOQuery(aTable).Active := false;
      TADOQuery(aTable).Active := true;
    end
    else
      raise Exception.Create('(TDbToolDatabase.RefreshTable) ' +
        SInternalError);
end;

procedure TDbToolDatabase.SetTableFilter(aTable: TDataSet; sFilter: string);
var
  sTmp, sOrder: string;
  p: integer;
begin
  if not Assigned(aTable) then
    exit;
{$IFNDEF WIN64}
  if (aTable.ClassNameIs('TTable')) then // do not localize
  begin
    TTable(aTable).Filter := sFilter;
    TTable(aTable).Filtered := sFilter <> '';
  end
  else if (aTable.ClassNameIs('TQuery')) then // do not localize
  begin
    sTmp := TQuery(aTable).Sql.Text;
    p := Pos(' order by ', LowerCase(sTmp)); // do not localize
    if p > 0 then
    begin
      sOrder := ' order by ' + Copy(sTmp, p + Length(' order by '));
      // do not localize
      sTmp := Copy(sTmp, 1, p - 1);
    end
    else
    begin
      sOrder := '';
    end;
    p := Pos(' where ', LowerCase(sTmp)); // do not localize
    if p > 0 then
    begin
      sTmp := Copy(sTmp, 1, p - 1);
    end;
    TQuery(aTable).Active := false;
    if Trim(sFilter) <> '' then
      sFilter := ' where ' + sFilter + sOrder; // do not localize
    TQuery(aTable).Sql.Text := sTmp + sFilter;
    TQuery(aTable).Active := true;
  end
  else
{$ENDIF}
    if (aTable.ClassNameIs('TIBTable')) then // do not localize
    begin
      TIBTable(aTable).Filter := sFilter;
      TIBTable(aTable).Filtered := sFilter <> '';
    end
    else if (aTable.ClassNameIs('TIBQuery')) then // do not localize
    begin
      sTmp := TIBQuery(aTable).Sql.Text;
      p := Pos(' order by ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sOrder := ' order by ' + Copy(sTmp, p + Length(' order by '));
        // do not localize
        sTmp := Copy(sTmp, 1, p - 1);
      end
      else
      begin
        sOrder := '';
      end;
      p := Pos(' where ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sTmp := Copy(sTmp, 1, p - 1);
      end;
      TIBQuery(aTable).Active := false;
      if Trim(sFilter) <> '' then
        sFilter := ' where ' + sFilter + sOrder; // do not localize
      TIBQuery(aTable).Sql.Text := sTmp + sFilter;
      TIBQuery(aTable).Active := true;
    end
    else if (aTable.ClassNameIs('TFDTable')) then // do not localize
    begin
      TFDTable(aTable).Filter := sFilter;
      TFDTable(aTable).Filtered := sFilter <> '';
    end
    else if (aTable.ClassNameIs('TFDQuery')) then // do not localize
    begin
      sTmp := TFDQuery(aTable).Sql.Text;
      p := Pos(' order by ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sOrder := ' order by ' + Copy(sTmp, p + Length(' order by '));
        // do not localize
        sTmp := Copy(sTmp, 1, p - 1);
      end
      else
      begin
        sOrder := '';
      end;
      p := Pos(' where ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sTmp := Copy(sTmp, 1, p - 1);
      end;
      TFDQuery(aTable).Active := false;
      if Trim(sFilter) <> '' then
        sFilter := ' where ' + sFilter + sOrder; // do not localize
      TFDQuery(aTable).Sql.Text := sTmp + sFilter;
      TFDQuery(aTable).Active := true;
    end
    else if (aTable.ClassNameIs('TADOTable')) then // do not localize
    begin
      TADOTable(aTable).Filter := sFilter;
      TADOTable(aTable).Filtered := sFilter <> '';
    end
    else if aTable.ClassNameIs('TADOQuery') then // do not localize
    begin
      sTmp := TADOQuery(aTable).Sql.Text;
      p := Pos(' order by ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sOrder := ' order by ' + Copy(sTmp, p + Length(' order by '));
        // do not localize
        sTmp := Copy(sTmp, 1, p - 1);
      end
      else
      begin
        sOrder := '';
      end;
      p := Pos(' where ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sTmp := Copy(sTmp, 1, p - 1);
      end;
      TADOQuery(aTable).Active := false;
      if Trim(sFilter) <> '' then
        sFilter := ' where ' + sFilter; // do not localize
      TADOQuery(aTable).Sql.Text := sTmp + sFilter + sOrder;
      TADOQuery(aTable).Active := true;
    end
    else
      raise Exception.Create('(TDbToolDatabase.SetTableFilter) ' +
        SInternalError);
end;

function TDbToolDatabase.GetTableFilter(aTable: TDataSet): string;
var
  sTmp: string;
  p: integer;
begin
{$IFNDEF WIN64}
  if aTable.ClassNameIs('TTable') then // do not localize
  begin
    result := TTable(aTable).Filter;
  end
  else if aTable.ClassNameIs('TQuery') then // do not localize
  begin
    sTmp := TQuery(aTable).Sql.Text;
    p := Pos(' order by ', LowerCase(sTmp)); // do not localize
    if p > 0 then
    begin
      sTmp := Copy(sTmp, 1, p - 1);
    end;
    p := Pos(' where ', LowerCase(sTmp)); // do not localize
    if p = 0 then
    begin
      result := '';
    end
    else
    begin
      p := p + Length(' where '); // do not localize
      result := Copy(sTmp, p);
    end;
  end
  else
{$ENDIF}
    if aTable.ClassNameIs('TIBTable') then // do not localize
    begin
      result := TIBTable(aTable).Filter;
    end
    else if aTable.ClassNameIs('TIBQuery') then // do not localize
    begin
      sTmp := TIBQuery(aTable).Sql.Text;
      p := Pos(' order by ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sTmp := Copy(sTmp, 1, p - 1);
      end;
      p := Pos(' where ', LowerCase(sTmp)); // do not localize
      if p = 0 then
      begin
        result := '';
      end
      else
      begin
        p := p + Length(' where '); // do not localize
        result := Copy(sTmp, p);
      end;
    end
    else if aTable.ClassNameIs('TFDTable') then // do not localize
    begin
      result := TFDTable(aTable).Filter;
    end
    else if aTable.ClassNameIs('TFDQuery') then // do not localize
    begin
      sTmp := TFDQuery(aTable).Sql.Text;
      p := Pos(' order by ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sTmp := Copy(sTmp, 1, p - 1);
      end;
      p := Pos(' where ', LowerCase(sTmp)); // do not localize
      if p = 0 then
      begin
        result := '';
      end
      else
      begin
        p := p + Length(' where '); // do not localize
        result := Copy(sTmp, p);
      end;
    end
    else if aTable.ClassNameIs('TADOTable') then // do not localize
    begin
      result := TADOTable(aTable).Filter;
    end
    else if aTable.ClassNameIs('TADOQuery') then // do not localize
    begin
      sTmp := TADOQuery(aTable).Sql.Text;
      p := Pos(' order by ', LowerCase(sTmp)); // do not localize
      if p > 0 then
      begin
        sTmp := Copy(sTmp, 1, p - 1);
      end;
      p := Pos(' where ', LowerCase(sTmp)); // do not localize
      if p = 0 then
      begin
        result := '';
      end
      else
      begin
        p := p + Length(' where '); // do not localize
        result := Copy(sTmp, p);
      end;
    end
    else
      raise Exception.Create('(TDbToolDatabase.GetTableFilter) ' +
        SInternalError);
end;

procedure TDbToolDatabase.SetTableIndex(aTable: TDataSet; sIndex: string);
begin
{$IFNDEF WIN64}
  if aTable.ClassNameIs('TTable') then
    TTable(aTable).IndexFieldNames := sIndex
  else
{$ENDIF}
    if aTable.ClassNameIs('TIBTable') then // do not localize
      TIBTable(aTable).IndexFieldNames := sIndex
    else if aTable.ClassNameIs('TFDTable') then // do not localize
      TFDTable(aTable).IndexFieldNames := sIndex
    else if aTable.ClassNameIs('TADOTable') then // do not localize
      TADOTable(aTable).IndexFieldNames := sIndex
    else
      raise Exception.Create('(TDbToolDatabase.SetTableIndex) ' +
        SInternalError);
end;

procedure TDbToolDatabase.BeforeDelete(DataSet: TDataSet);
resourcestring
  SViewDeleteWarningCora =
    'STOPP! Eine View kann eine JOIN-Abfrage beinhalten. Ein Löschen ist deswegen zu gefährlich und wird daher verboten.';
  SJoinDeleteWarningGeneral =
    'STOPP! Ein Löschen aus einer JOIN-Abfrage löscht die Vorkommen auf ALLEN verbundenen Tabellen. Dieser Vorgang ist zu gefährlich und wird daher verboten.';


  procedure _CheckSql(Sql: string);
  begin
    if (Dataset.Tag and DATASET_TAG_IS_VIEW) <> 0 then
      raise Exception.Create(SViewDeleteWarningCora);
    Sql := StringReplace(Sql, #13, ' ', [rfReplaceAll]);
    Sql := StringReplace(Sql, #10, ' ', [rfReplaceAll]);
    Sql := StringReplace(Sql, #9, ' ', [rfReplaceAll]);
    if KnownProductDb <> ptOther then
    begin
      if ContainsStr(Sql, ' vw_') or // do not localize
         ContainsStr(Sql, ' X_vw_') then // do not localize
      begin
        raise Exception.Create(SViewDeleteWarningCora);
      end;
    end;
    Sql := StringReplace(Sql, ' ', '', [rfReplaceAll]);
    if (ContainsText(Sql, 'INNERJOIN') or // do not localize
      ContainsText(Sql, 'LEFTJOIN') or // do not localize
      ContainsText(Sql, 'LEFTOUTERJOIN') or // do not localize
      ContainsText(Sql, 'RIGHTJOIN') or // do not localize
      ContainsText(Sql, 'RIGHTOUTERJOIN') or // do not localize
      ContainsText(Sql, 'FULLJOIN') or // do not localize
      ContainsText(Sql, 'FULLOUTERJOIN') or // do not localize
      ContainsText(Sql, 'CROSSJOIN')) then // do not localize
    begin
      raise Exception.Create(SJoinDeleteWarningGeneral);
    end;
  end;

begin
  if DataSet is TAdoTable then
  begin
    if IsView(TAdoTable(DataSet).TableName) then
    begin
      raise Exception.Create(SViewDeleteWarningCora);
    end;
  end
  else if DataSet is TFDTable then
  begin
    if IsView(TFDTable(DataSet).TableName) then
    begin
      raise Exception.Create(SViewDeleteWarningCora);
    end;
  end
  else if DataSet is TIBTable then
  begin
    if IsView(TIBTable(DataSet).TableName) then
    begin
      raise Exception.Create(SViewDeleteWarningCora);
    end;
  end
  {$IFNDEF WIN64}
  else if DataSet is TTable then
  begin
    if IsView(TTable(DataSet).TableName) then
    begin
      raise Exception.Create(SViewDeleteWarningCora);
    end;
  end
  {$ENDIF}
  else if DataSet is TAdoQuery then
  begin
    _CheckSql(TADOQuery(DataSet).Sql.Text);
  end
  else if DataSet is TFdQuery then
  begin
    _CheckSql(TFdQuery(DataSet).Sql.Text);
  end
  else if DataSet is TIbQuery then
  begin
    _CheckSql(TIbQuery(DataSet).Sql.Text);
  {$IFNDEF WIN64}
  end
  else if DataSet is TQuery then
  begin
    _CheckSql(TQuery(DataSet).Sql.Text);
  {$ENDIF}
  end;
end;

function TDbToolDatabase.Clone: TDbToolDatabase;
begin
  result := TDbToolDatabase.Create(DatabaseName);
end;

procedure TDbToolDatabase.CommitRetaining;
begin
  case FDatabaseType of
{$IFNDEF WIN64}
    dtLocal:
      begin
        // Nichts tun
      end;
{$ENDIF}
    dtInterbase:
      if DB_IB_Trans.InTransaction then
        DB_IB_Trans.CommitRetaining;

    dtFirebird:
      //if DB_FB_Trans.InTransaction then
        DB_FB_Trans.CommitRetaining;

    dtAccess, dtSqlServer, dtMySql:
      if DB_ADO.InTransaction then
        DB_ADO.CommitTrans;

  else
    raise Exception.Create('(TDbToolDatabase.CommitRetaining) ' +
      SInternalError);
  end;
end;

function TDbToolDatabase.GetSupportsCommit: boolean;
begin
{$IFNDEF WIN64}
  result := FDatabaseType <> dtLocal;
{$ELSE}
  result := true;
{$ENDIF}
end;

function TDbToolDatabase.GetSqlFieldType(FieldType: TFieldType;
  Precision, FieldSize: integer): string;
var
  sFieldType: string;
resourcestring
  SFieldTypeNotSupportedCopy =
    'Feldtyp "%s" ist nicht implementiert und wird beim Kopieren von Tabellen nicht unterstützt!';
begin
  // TODO: Diese Liste ist ggf. unvollständig und für Nicht-SQL-Server ggf. auch falsch!!

  case FieldType of

    ftAutoInc, ftInteger:
      sFieldType := 'int'; // do not localize

    ftLargeint:
      if FDatabaseType in [dtMySql, dtSqlServer] then
        sFieldType := 'bigint' // do not localize
      else
        sFieldType := 'largeint'; // do not localize

    ftBCD, ftFMTBcd:
      if FDatabaseType = dtSqlServer then
        sFieldType := 'decimal(' + IntToStr(Precision) + ',' +
          IntToStr(FieldSize) + ')' // do not localize
      else
        sFieldType := 'numeric'; // do not localize

    ftBoolean:
      begin
        if FDatabaseType in [dtInterbase, dtFirebird] then
          sFieldType := 'smallint' // do not localize
        else if FDatabaseType = dtMySql then
          sFieldType := 'tinyint(1)' // do not localize
        else
          sFieldType := 'bit'; // do not localize
      end;

    ftCurrency, ftFloat:
      sFieldType := 'float'; // do not localize

    ftDate, ftTime, ftDateTime:
      begin
        if FDatabaseType in [dtInterbase, dtFirebird] then
          sFieldType := 'timestamp' // do not localize
        else
          sFieldType := 'datetime'; // do not localize
      end;

    ftFixedChar:
      sFieldType := 'char(' + IntToStr(FieldSize) + ')'; // do not localize

    ftMemo:
      begin
        if FDatabaseType in [dtInterbase, dtFirebird] then
          sFieldType := 'blob sub_type text' // do not localize
        else
          sFieldType := 'text'; // do not localize
      end;

    ftWideMemo:
      begin
        if FDatabaseType in [dtInterbase, dtFirebird] then
          sFieldType := 'blob sub_type text' // do not localize
        else if FDatabaseType = dtSqlServer then
          sFieldType := 'ntext' // do not localize
        else
          sFieldType := 'text'; // do not localize
      end;

    ftSmallint, ftWord:
      sFieldType := 'smallint'; // do not localize

    ftString:
      begin
        if not (FDatabaseType in [dtInterbase, dtFirebird]) and (FieldSize > 255) then
          sFieldType := 'text' // do not localize
        else
          sFieldType := 'varchar(' + IntToStr(FieldSize) + ')';
        // do not localize
      end;

    ftWideString:
      begin
        if not (FDatabaseType in [dtInterbase, dtFirebird]) and (FieldSize > 255) then
          sFieldType := 'text' // do not localize
        else if FDatabaseType = dtSqlServer then
          sFieldType := 'nvarchar(' + IntToStr(FieldSize) + ')'
          // do not localize
        else
          sFieldType := 'varchar(' + IntToStr(FieldSize) + ')';
        // do not localize
      end;

    ftGuid:
      begin
        if FDatabaseType = dtSqlServer then
          sFieldType := 'uniqueidentifier' // do not localize
        else
          sFieldType := 'varchar(38)'; // do not localize
      end;

    ftBlob, ftVarBytes:
      begin
        if FDatabaseType = dtSqlServer then
          sFieldType := 'varbinary(max)' // do not localize
        else
          sFieldType := 'blob'; // do not localize
      end;
  else
    raise Exception.CreateFmt(SFieldTypeNotSupportedCopy,
      [FieldTypeNames[FieldType]]);
  end;

  result := sFieldType;
end;

function TDbToolDatabase.GetAllStoredProcedures_Implemented: boolean;
begin
  result := DatabaseType in [dtSqlServer, dtInterbase, dtFirebird];
  // TODO: Also implement other DBMS in the future
end;

function TDbToolDatabase.GetStoredProcedureDefinition_Implemented: boolean;
begin
  result := DatabaseType in [dtSqlServer];
  // TODO: Also implement other DBMS in the future
end;

(*
  function TDbToolDatabase.UmlauteRaus(Sql: String): String;
  begin
  Sql := StringReplace(Sql, 'ä', 'ae', [rfReplaceAll]);
  Sql := StringReplace(Sql, 'Ä', 'AE', [rfReplaceAll]);
  Sql := StringReplace(Sql, 'ö', 'oe', [rfReplaceAll]);
  Sql := StringReplace(Sql, 'Ö', 'OE', [rfReplaceAll]);
  Sql := StringReplace(Sql, 'ü', 'ue', [rfReplaceAll]);
  Sql := StringReplace(Sql, 'Ü', 'UE', [rfReplaceAll]);
  Sql := StringReplace(Sql, 'ß', 'ss', [rfReplaceAll]);
  result := Sql;
  end;
*)

procedure TDbToolDatabase.RenameTable(oldName, newName: string);
var
  sqlViewDef: string;
resourcestring
  SNoRenamingInDbMs =
    'Tabellen können mit diesem Datenbanksystem per SQL-Befehl nicht umbenannt werden.';
begin
  // TODO: Für alle unterstützten DBMS implementieren
  // Beispiele gibt es in C:\Program Files (x86)\Common Files\CodeGear Shared\Data
  case FDatabaseType of
    dtAccess:
      raise Exception.Create(SNoRenamingInDbMs);

    dtSqlServer:
      begin
        ExecSql('sp_rename ' + SQL_Escape_TableName(oldName) + ', ' +
          SQL_Escape_TableName(newName) + ';'); // do not localize

        // If the object is renamed, the view definition still contains the old name in their definition
        if IsView(newName) then
        begin
          sqlViewDef := GetViewDefinition(newName);
          if Pos(SET_QUOTED_IDENTIFIER_ON, sqlViewDef) > 0 then
          begin
            sqlViewDef := StringReplace(sqlViewDef, SET_QUOTED_IDENTIFIER_ON, '', []);
            ExecSql(SET_QUOTED_IDENTIFIER_ON);
          end;
          if Pos(SET_QUOTED_IDENTIFIER_OFF, sqlViewDef) > 0 then
          begin
            sqlViewDef := StringReplace(sqlViewDef, SET_QUOTED_IDENTIFIER_OFF, '', []);
            ExecSql(SET_QUOTED_IDENTIFIER_OFF);
          end;
          if Pos(SET_ANSI_NULLS_ON, sqlViewDef) > 0 then
          begin
            sqlViewDef := StringReplace(sqlViewDef, SET_ANSI_NULLS_ON, '', []);
            ExecSql(SET_ANSI_NULLS_ON);
          end;
          if Pos(SET_ANSI_NULLS_OFF, sqlViewDef) > 0 then
          begin
            sqlViewDef := StringReplace(sqlViewDef, SET_ANSI_NULLS_OFF, '', []);
            ExecSql(SET_ANSI_NULLS_OFF);
          end;
          sqlViewDef := StringReplace(sqlViewDef, '-- ALTER VIEW', 'ALTER VIEW', []);
          ExecSql(sqlViewDef);
        end;

      end;

    dtInterbase,
    dtFirebird:
      raise Exception.Create(SNoRenamingInDbMs);
      (*
      ExecSql('ALTER TABLE ' + SQL_Escape_TableName(oldName) + ' RENAME TO ' +
        SQL_Escape_TableName(newName) + ';'); // do not localize
      *)

    {$IFNDEF WIN64}
    dtLocal, // Nicht getestet
{$ENDIF}
    dtMySql:
      ExecSql('RENAME TABLE ' + SQL_Escape_TableName(oldName) + ' TO ' +
        SQL_Escape_TableName(newName) + ';'); // do not localize
  else
    raise Exception.Create('(TDbToolDatabase.RenameTable) ' + SInternalError);
  end;
end;

procedure TDbToolDatabase.RenameStoredProcedure(oldName, newName: string);
resourcestring
  SNotImplementedForThisDBMS = 'Nicht für dieses DBMS implementiert';
begin
  case FDatabaseType of
    dtSqlServer:
      begin
        ExecSql('sp_rename ''' + SQL_Escape_String(oldName) + ''', ''' + SQL_Escape_String(newName) + ''';'); // do not localize
      end;
  else
    raise Exception.Create(SNotImplementedForThisDBMS);
  end;
end;

procedure TDbToolDatabase.DropStoredProcedure(storedProcedure: String);
begin
  ExecSql('DROP PROCEDURE ' + SQL_Escape_TableName(storedProcedure) + ';');
  // do not localize
end;

procedure TDbToolDatabase.DropTable(Tablename: String);
var
  errorCount: integer;

  procedure _TryDeleteView;
  begin
    try
      ExecSql('DROP VIEW ' + SQL_Escape_TableName(Tablename) + ';');
      // do not localize
      errorCount := 0;
    except
      on E: EAbort do
      begin
        Abort;
      end;
      on E: EOleException do
      begin
        // ShowMessage(E.Message);
        Inc(errorCount);
      end;
      on E: Exception do
      begin
        raise;
      end;
    end;
  end;

  procedure _TryDeleteTable;
  begin
    try
      ExecSql('DROP TABLE ' + SQL_Escape_TableName(Tablename) + ';');
      // do not localize
      errorCount := 0;
    except
      on E: EAbort do
      begin
        Abort;
      end;
      on E: EOleException do
      begin
        // ShowMessage(E.Message);
        Inc(errorCount);
      end;
      on E: Exception do
      begin
        raise;
      end;
    end;
  end;

resourcestring
  SCloudNotDeleteS = 'Konnte %s nicht löschen';
begin
  // TODO: Für alle unterstützten DBMS implementieren
  // Beispiele gibt es in C:\Program Files (x86)\Common Files\CodeGear Shared\Data
  errorCount := 0;
  if ViewDetectionImplemented then
  begin
    if IsView(Tablename) then
      _TryDeleteView
    else
      _TryDeleteTable;
  end
  else
  begin
    _TryDeleteView;
    if (errorCount > 0) then
      _TryDeleteTable;
  end;
  if (errorCount > 0) then
  begin
    // TODO: It would be good to show the actual error message!!!
    raise Exception.CreateFmt(SCloudNotDeleteS, [Tablename]);
  end;
end;

function TDbToolDatabase.SQL_CreateTable_Head(sMyTable: string): String;
begin
  result := 'CREATE TABLE ' + SQL_Escape_TableName(sMyTable); // do not localize
end;

function TDbToolDatabase.SQL_Escape_DatabaseName(sDatabaseName: string): string;
begin
  case FDatabaseType of
    dtSqlServer,
    dtAccess:
      result := '[' + sDatabaseName + ']'; // TODO: Escape?

{$IFNDEF WIN64}
    dtLocal:
      result := sDatabaseName;
{$ENDIF}

    dtInterbase,
    dtFirebird:
      result := '"' + sDatabaseName + '"'; // TODO: Escape?

    dtMySql:
      result := '`' + sDatabaseName + '`'; // TODO: Escape?

  else
    raise Exception.Create('(TDbToolDatabase.SQL_Escape_DatabaseName) ' +
      SInternalError);
  end;
end;

function TDbToolDatabase.SQL_Escape_FieldName(sFieldName: string): string;
begin
  case FDatabaseType of
    dtSqlServer,
    dtAccess:
      result := '[' + sFieldName + ']'; // TODO: Escape?

{$IFNDEF WIN64}
    dtLocal:
      result := sFieldName;
{$ENDIF}

    dtInterbase,
    dtFirebird:
      result := '"' + sFieldName + '"'; // TODO: Escape?

    dtMySql:
      result := '`' + sFieldName + '`'; // TODO: Escape?

  else
    raise Exception.Create('(TDbToolDatabase.SQL_Escape_FieldName) ' +
      SInternalError);
  end;
end;

function TDbToolDatabase.SQL_Escape_TableName(sTableName: String): string;
var
  ary: TArray<string>;
  i: integer;
begin
  case FDatabaseType of
    dtSqlServer:
      begin
        // SQL Server uses [name] quoting; escape ] by doubling it
        result := '';
        ary := SplitString(sTableName, '.');
        for i := 0 to Length(ary) - 1 do
        begin
          if i <> 0 then
            result := result + '.';
          ary[i] := StringReplace(ary[i], ']', ']]', [rfReplaceAll]);
          result := result + '[' + ary[i] + ']';
        end;
      end;

    dtMySql:
      begin
        // MySQL uses backtick quoting; escape backticks by doubling them
        result := '`' + StringReplace(sTableName, '`', '``', [rfReplaceAll]) + '`';
      end;

{$IFNDEF WIN64}
    dtLocal:
      begin
        result := sTableName;
      end;
{$ENDIF}
    dtInterbase,
    dtFirebird:
      begin
        // InterBase/Firebird use SQL-standard double-quote identifier quoting
        result := '"' + StringReplace(sTableName, '"', '""', [rfReplaceAll]) + '"';
      end;

    dtAccess:
      begin
        // Access uses square bracket quoting; escape ] by doubling it
        result := '[' + StringReplace(sTableName, ']', ']]', [rfReplaceAll]) + ']';
      end;

  else
    raise Exception.Create('(TDbToolDatabase.SQL_Escape_TableName) ' +
      SInternalError);
  end;
end;

function TDbToolDatabase.ViewDetectionImplemented: boolean;
begin
  result := DatabaseType in [dtSqlServer, dtInterbase, dtFirebird];
  // TODO: Also implement other DBMS in the future
end;

function TDbToolDatabase.SQL_Escape_String(sString: String): String;
begin
  result := sString;

  case FDatabaseType of
    dtSqlServer:
      begin
        // Escape SQL-Argument
        (*
          result := StringReplace(result, '\', '\\', [rfReplaceAll]);
          result := StringReplace(result, '_', '\_', [rfReplaceAll]);
          result := StringReplace(result, '%', '\%', [rfReplaceAll]);
          result := StringReplace(result, '[', '\[', [rfReplaceAll]);
          result := StringReplace(result, '''', '\''', [rfReplaceAll]);
        *)

        // DM 29.02.2016 Irgendwie versteh ich das nicht...
        // 'xxx\'xxx' ist erlaubt, aber 'xxx\'xxx\'xxx' nicht
        // aber 'xxx''xxx''xxx' geht.
        result := StringReplace(result, '''', '''''', [rfReplaceAll]);
      end;

    dtMySql:
      begin
        // Important: escape backslashes first, then quotes,
        // otherwise the backslash from \' gets double-escaped to \\'
        result := StringReplace(result, '\', '\\', [rfReplaceAll]);
        result := StringReplace(result, '''', '\''', [rfReplaceAll]);
      end;

{$IFNDEF WIN64}
    dtLocal, // BDE/Paradox/dBase: use double-quote escaping like SQL standard
{$ENDIF}
    dtInterbase,
    dtFirebird,
    dtAccess:
      begin
        // InterBase, Firebird and Access use SQL-standard '' escaping, not backslash
        result := StringReplace(result, '''', '''''', [rfReplaceAll]);
      end;
  else
    raise Exception.Create('(TDbToolDatabase.SQL_Escape_String) ' +
      SInternalError);
  end;
end;

function TDbToolDatabase.GetTriggers_Implemented: boolean;
begin
  result := FDatabaseType in [dtSqlServer];
end;

function TDbToolDatabase.HasTriggers(Tablename: string): boolean;
var
  slDummy: TStringList;
begin
  slDummy := TStringList.Create;
  try
    GetTriggers(Tablename, slDummy);
    result := slDummy.Count > 0;
  finally
    FreeAndNil(slDummy);
  end;
end;

procedure TDbToolDatabase.GetAllTablesWithTriggers(sl: TStringList);
var
  ds: TDataSet;
begin
  case FDatabaseType of
    dtSqlServer:
      begin
        ds := Query('select distinct obj.name ' + // do not localize
                    'from sys.triggers trg ' + // do not localize
                    'inner join sys.objects obj on obj.object_id = trg.parent_id'); // do not localize
        while not ds.Eof do
        begin
          sl.Add(ds.Fields[0].AsWideString); // do not localize
          ds.Next;
        end;
      end;

    dtFirebird, // getestet
    dtInterbase: // nicht getestet
      begin
        ds := Query('SELECT distinct RDB$RELATION_NAME FROM RDB$TRIGGERS'); // do not localize
        while not ds.Eof do
        begin
          sl.Add(ds.Fields[0].AsWideString); // do not localize
          ds.Next;
        end;
      end;

    // TODO: Andere DBMS auch implementieren
  end;
end;

procedure TDbToolDatabase.GetTriggers(Tablename: string; sl: TStringList);

  function CountOccurences(const SubText: string; const Text: string): integer;
  begin
    // https://stackoverflow.com/questions/5265317/delphi-count-number-of-times-a-string-occurs-in-another-string
    if (SubText = '') OR (Text = '') OR (Pos(SubText, Text) = 0) then
      result := 0
    else
      result := (Length(Text) - Length(StringReplace(Text, SubText, '',
        [rfReplaceAll]))) div Length(SubText);
  end;

var
  ds: TDataSet;
  i, j: integer;
begin
  if not GetTriggers_Implemented then
    exit;

  case FDatabaseType of
    dtSqlServer:
      begin
        ds := Query
          ('select trg.name, cmt.text as definition, trg.is_disabled from sys.triggers trg ' +
          // do not localize
          'inner join sys.objects obj on obj.object_id = trg.parent_id ' +
          // do not localize
          'inner join syscomments cmt on cmt.id = trg.object_id ' +
          // do not localize
          'where obj.name = ''' + SQL_Escape_String(Tablename) + ''' ' +
          // do not localize
          'order by colid;'); // do not localize
        while not ds.Eof do
        begin
          if sl.Values[ds.FieldByName('name').AsWideString] = '' then
          // do not localize
          begin
            if ds.FieldByName('is_disabled').AsBoolean then // do not localize
              sl.Values[ds.FieldByName('name').AsWideString] :=
                '-- ' + STriggerDeactived + #13#10 // do not localize
            else
              sl.Values[ds.FieldByName('name').AsWideString] :=
                '-- ' + STriggerActived + #13#10; // do not localize
          end;
          sl.Values[ds.FieldByName('name').AsWideString] := // do not localize
            sl.Values[ds.FieldByName('name').AsWideString] +
            ds.FieldByName('definition').AsWideString; // do not localize
          ds.Next;
        end;

        if KnownProductDb <> ptOther then
        begin
          // Hack für alte CORAplus Trigger, bei denen kein CRLF vorhanden ist
          for i := 0 to sl.Count - 1 do
          begin
            if CountOccurences(#13#10, sl.Values[sl.KeyNames[i]]) <= 1 then
            begin
              sl.Values[sl.KeyNames[i]] :=
                StringReplace(sl.Values[sl.KeyNames[i]], #9,
                StringOfChar(' ', 4), [rfReplaceAll]);
              for j := 100 downto 3 do
              begin
                sl.Values[sl.KeyNames[i]] :=
                  StringReplace(sl.Values[sl.KeyNames[i]], StringOfChar(' ', j),
                  #27 + '[' + IntToStr(j) + ']', [rfReplaceAll]);
                // do not localize
              end;
              for j := 100 downto 3 do
              begin
                sl.Values[sl.KeyNames[i]] :=
                  StringReplace(sl.Values[sl.KeyNames[i]],
                  #27 + '[' + IntToStr(j) + ']', #13#10 + StringOfChar(' ', j),
                  [rfReplaceAll]); // do not localize
              end;
            end;
          end;
        end;
      end;

    // TODO: Andere DBMS auch implementieren
  end;
end;

procedure TDbToolDatabase.ImportFromDatabase(dbSource: TDbToolDatabase;
  sTable: String);
var
  dsSource: TDataSet;
  dsDest: TDataSet;
  bSchonVorhanden: boolean;
  bOK: boolean;
  sMyTable: String;
  slMyTables: TStringList;
  aIndexDefs: TIndexDefs;
  sCreate: string;
  sFieldName: string;
  sFields: string;
  aiFeldIndizes: array of integer;
  iFieldCount: integer;
  i, j: integer;
  sUnique, sTmp: string;
  pd1: TProgressDlg;
  viewDef: string;
  slTrigger: TStringList;
resourcestring
  SCopyTableS = 'Kopiere Tabelle %s...';
  SStoredProcedureCreateError =
    'Stored Procedure %s konnte nicht erzeugt werden: %s';
  SViewCouldNotBeCreated =
    'View %s konnte nicht erzeugt werden. Stattdessen die Inhalte als Tabelle kopieren?';
  STriggerCouldNotBeCreated = 'Trigger %s konnte nicht erzeugt werden: %s';
  SCouldNotCopyTable = 'Tabelle %s wird nicht kopiert.';
begin
  bOK := true;

  // TODO: Soltle man UmlauteRaus verwenden, wenn die Zieldatenbank keine Umlaute kann? z.B. SQL Server nach Paradox o.ä.?
  sMyTable := { UmlauteRaus } (StringReplace(StringReplace(sTable, '.dbf', '',
    [rfReplaceAll, rfIgnoreCase]), '.db', '', [rfReplaceAll, rfIgnoreCase]));
  // do not localize

  if dbSource.GetStoredProcedureDefinition_Implemented then
  begin
    viewDef := dbSource.GetStoredProcedureDefinition(sTable);
    if viewDef <> '' then
    begin
      try
        if IsStoredProcedure(sTable) then
          ExecSql(StringReplace(viewDef, 'CREATE PROCEDURE', 'ALTER PROCEDURE',
            [rfIgnoreCase])) // do not localize
        else
          ExecSql(viewDef);
        exit;
      except
        on E: EAbort do
        begin
          Abort;
        end;
        on E: Exception do
        begin
          Application.MessageBox(PChar(Format(SStoredProcedureCreateError,
            [sTable, E.Message])), PChar(Application.Title),
            MB_ICONEXCLAMATION + MB_OK);
        end;
      end;
    end;
  end;

  if dbSource.ViewDetectionImplemented then
  begin
    viewDef := dbSource.GetViewDefinition(sTable);
    if viewDef <> '' then
    begin
      try
        if IsView(sTable) then
          ExecSql('Alter View ' + SQL_Escape_TableName(sTable) + ' as ' +
            viewDef) // do not localize
        else
          ExecSql('Create View ' + SQL_Escape_TableName(sTable) + ' as ' +
            viewDef); // do not localize
        exit;
      except
        on E: EAbort do
        begin
          Abort;
        end;
        on E: Exception do
        begin
          case Application.MessageBox(PChar(Format(SViewCouldNotBeCreated,
            [sTable]) + #13#10#13#10 + E.Message), PChar(Application.Title),
            MB_ICONEXCLAMATION + MB_YESNOCANCEL) of
            ID_YES:
              begin
              end;

            ID_NO:
              begin
                exit;
              end;

            ID_CANCEL:
              begin
                Abort;
              end;
          end;
        end;
      end;
    end;
  end;

  // "Bitte Warten"-Meldung anzeigen
  pd1 := TProgressDlg.Create(nil);
  try
    pd1.Text := Format(SCopyTableS, [sTable]);
    pd1.Open;

    try
      // Prüfen: Ist die Tabelle in der Zieldatenbank schon vorhanden?
      slMyTables := TStringList.Create;
      try
        GetTableNames(slMyTables);
        slMyTables.CaseSensitive := false;
        bSchonVorhanden := (slMyTables.IndexOf(sMyTable) <> -1);
      finally
        FreeAndNil(slMyTables);
      end;

      if not bSchonVorhanden then
      begin
        // Tabelle ist noch nicht vorhanden: Neu erstellen!
        dsSource := dbSource.GetTable(sTable);
        try
          sCreate := SQL_CreateTable_Head(sMyTable) + ' (';

          for i := 0 to dsSource.FieldCount - 1 do
          begin
            sFieldName := SQL_Escape_FieldName
              (dsSource.FieldDefs.Items[i].Name);
            try
              sCreate := sCreate + sFieldName + ' ' +
                GetSqlFieldType(dsSource.FieldDefs.Items[i].DataType,
                dsSource.FieldDefs.Items[i].Precision,
                dsSource.FieldDefs.Items[i].Size);

              if dsSource.FieldDefs.Items[i].Required then
              begin
                sCreate := sCreate + ' NOT NULL'; // do not localize
              end;

              if i < dsSource.FieldCount - 1 then
              begin
                sCreate := sCreate + ', ';
              end;
            except
              on E: EAbort do
              begin
                Abort;
              end;
              on E: Exception do
              begin
                Application.MessageBox(PChar(E.Message),
                  PChar(Application.Title), MB_ICONEXCLAMATION + MB_OK);
                bOK := false;
                break;
              end;
            end;
          end;

          if bOK then
          begin
            aIndexDefs := dbSource.GetIndexDefs(dsSource);

            // Primärindex...
            if Assigned(aIndexDefs) and (aIndexDefs.Count > 0) then
            begin
              for i := 0 to aIndexDefs.Count - 1 do
              begin
                if ixPrimary in aIndexDefs.Items[i].Options then
                begin
                  sCreate := sCreate + ', primary key(' +
                    StringReplace(aIndexDefs.Items[i].Fields, ';', ',',
                    [rfReplaceAll]) + ')'; // do not localize
                  break;
                end;
              end;
            end;

            sCreate := sCreate + ');';
            ExecSql( { UmlauteRaus } (sCreate));

            // Sekundärindizes...
            if Assigned(aIndexDefs) then
            begin
              for i := 1 to aIndexDefs.Count - 1 do
              begin
                if not(ixPrimary in aIndexDefs.Items[i].Options) then
                begin
                  sTmp := StringReplace(aIndexDefs.Items[i].Fields, ';', ',',
                    [rfReplaceAll]);
                  for j := 1 to Length(sTmp) do
                  begin
                    {$IFDEF UNICODE}
                    if CharInset(sTmp[j], ['a' .. 'z', 'A' .. 'Z', '_']) then
                    {$ELSE}
                    if sTmp[j] in ['a' .. 'z', 'A' .. 'Z', '_'] then
                    {$ENDIF}
                      sFields := sFields + sTmp[j];
                  end;

                  if (ixUnique in aIndexDefs.Items[i].Options) then
                    sUnique := 'UNIQUE ' // do not localize
                  else
                    sUnique := '';

                  // SQL Server: Indexname max. Länge 128 (wird geknackt bei BELEGEWABASIS...).
                  // TODO: Warum nicht den gleichen Index-Namen verwenden wie in der Quelldatenbank?
                  sCreate := 'CREATE ' + sUnique + 'INDEX I' +
                    UpperCase(Copy(sFields, 1, 127)) + ' ON ' +
                    SQL_Escape_TableName(sMyTable) + '(' +
                    StringReplace(aIndexDefs.Items[i].Fields, ';', ',',
                    [rfReplaceAll]) + ');'; // do not localize
                  ExecSql( { UmlauteRaus } (sCreate));
                end;
              end;
            end;

          end;
        finally
          FreeAndNil(dsSource);
        end;
      end;

      if (bOK) then
      begin
        // So, die Zieltabelle ist angelegt. Jetzt rein mit den Datensätzen!
        dsSource := dbSource.Query('SELECT * FROM ' +
          SQL_Escape_TableName(sTable) + ';');
        // nicht freigeben! // do not localize
        pd1.MaxValue := dsSource.RecordCount + 1;
        pd1.ShowExactPosition := true;
        pd1.ShowStopButton := true;
        dsDest := GetTable(sMyTable);
        try
          // Feldindizes in Array schreiben für mehr Geschwindigkeit
          iFieldCount := 0;

          SetLength(aiFeldIndizes, dsSource.Fields.Count);
          for i := 0 to dsSource.Fields.Count - 1 do
          begin
            try
              aiFeldIndizes[iFieldCount] :=
                dsDest.FieldByName
                ( { UmlauteRaus } (dsSource.Fields.Fields[i].FieldName)).Index;
              Inc(iFieldCount);
            except
              on E: EAbort do
              begin
                Abort;
              end;
              on E: Exception do
              begin
                // ignore
              end;
            end;
          end;

          while not dsSource.Eof do
          begin
            dsDest.Append;

            try
              for i := 0 to iFieldCount - 1 do
              begin
                if dsSource.Fields.Fields[aiFeldIndizes[i]].IsNull then
                  dsDest.Fields.Fields[i].Clear
                else if dsDest.Fields.Fields[aiFeldIndizes[i]].DataType = ftBoolean
                then
                  dsDest.Fields.Fields[aiFeldIndizes[i]].AsBoolean :=
                    dsSource.Fields.Fields[i].AsBoolean
                else if dsDest.Fields.Fields[aiFeldIndizes[i]].DataType
                  in [ftDate, ftTime, ftDateTime] then
                  dsDest.Fields.Fields[aiFeldIndizes[i]].AsDateTime :=
                    dsSource.Fields.Fields[i].AsDateTime
                else if dsDest.Fields.Fields[aiFeldIndizes[i]].DataType
                  in [ftFloat, ftBCD, ftFMTBcd, ftSingle, ftExtended] then
                  dsDest.Fields.Fields[aiFeldIndizes[i]].AsFloat :=
                    dsSource.Fields.Fields[i].AsFloat
                else if dsDest.Fields.Fields[aiFeldIndizes[i]].DataType
                  in [ftInteger, ftSmallint] then
                  dsDest.Fields.Fields[aiFeldIndizes[i]].AsInteger :=
                    dsSource.Fields.Fields[i].AsInteger
                else if dsDest.Fields.Fields[aiFeldIndizes[i]].DataType <> ftAutoInc
                then
                  dsDest.Fields.Fields[aiFeldIndizes[i]].AsWideString :=
                    dsSource.Fields.Fields[i].AsWideString;
                // this is also good for most of other types (even integer types)
              end;
              dsDest.Post;
            except
              on E: EAbort do
              begin
                dsDest.Cancel;
                Abort;
              end;
              on E: Exception do
              begin
                Application.MessageBox
                  (PChar('(TDbToolDatabase.ImportFromDatabase) ' + E.Message),
                  PChar(Application.Title), MB_ICONEXCLAMATION + MB_OK);
                // do not localize
                dsDest.Cancel;
                Abort;
              end;
            end;

            pd1.IncPos;
            if pd1.StopButtonSignal then
              Abort;
            Application.ProcessMessages;
            dsSource.Next;
          end;
        finally
          FreeAndNil(dsDest);
          FreeAndNil(dsSource);
        end;
      end;

      if bOK then
      begin
        if (dbSource.DatabaseType = DatabaseType) and dbSource.GetTriggers_Implemented
        then
        begin
          slTrigger := TStringList.Create;
          try
            dbSource.GetTriggers(sTable, slTrigger);
            for i := 0 to slTrigger.Count - 1 do
            begin
              try
                ExecSql(slTrigger.ValueFromIndex[i]);
              except
                on E: EAbort do
                begin
                  Abort;
                end;
                on E: Exception do
                begin
                  Application.MessageBox(PChar(Format(STriggerCouldNotBeCreated,
                    [slTrigger.Names[i], E.Message])), PChar(Application.Title),
                    MB_ICONEXCLAMATION + MB_OK);
                end;
              end;
            end;
          finally
            FreeAndNil(slTrigger);
          end;
        end;
      end;

      if not bOK then
      begin
        // TODO: Eventuell fragen, ob man mergen möchte
        Application.MessageBox(PChar(Format(SCouldNotCopyTable, [sTable])),
          PChar(Application.Title), MB_ICONEXCLAMATION + MB_OK);
      end;
    except
      on E: EAbort do
      begin
        Abort;
      end;
      on E: Exception do
      begin
        Application.MessageBox(PChar('(TDbToolDatabase.ImportFromDatabase) ' +
          E.Message), PChar(Application.Title), MB_ICONEXCLAMATION + MB_OK);
        // do not localize
      end;
    end;
    pd1.Close;
  finally
    FreeAndNil(pd1);
  end;
end;

function Ist_HsInfo2_Datenbank(slTables: TStrings): boolean;
begin
  result := (slTables.IndexOf('SERVICE') >= 0) and // do not localize
    (slTables.IndexOf('ZUGANGSDATEN') >= 0) and // do not localize
    (slTables.IndexOf('SIGNAL') >= 0) and // do not localize
    (slTables.IndexOf('ANRUF_HISTORIE') >= 0); // do not localize
end;

function Ist_CmDb2_Datenbank(slTables: TStrings): boolean;
begin
  result := (slTables.IndexOf('COMMISSION') >= 0) and // do not localize
    (slTables.IndexOf('ARTIST') >= 0) and // do not localize
    (slTables.IndexOf('CONFIG') >= 0) and // do not localize
    (slTables.IndexOf('MANDATOR') >= 0); // do not localize
end;

function Ist_OIDplus2_Datenbank(slTables: TStrings): boolean;
var
  i, j: integer;
begin
  j := 0;
  for I := 0 to slTables.Count - 1 do
  begin
    if ContainsText(slTables.Strings[i], 'objects') or // do not localize
       ContainsText(slTables.Strings[i], 'iri') or // do not localize
       ContainsText(slTables.Strings[i], 'asn1id') or // do not localize
       ContainsText(slTables.Strings[i], 'log') or // do not localize
       ContainsText(slTables.Strings[i], 'config') then // do not localize
    begin
      Inc(j);
    end;
  end;
  result := j = 5;
end;

function Ist_CORA_Datenbank(slTables: TStrings): boolean;
var
  istSystemDb: boolean;
  istMandantenDb: boolean;
begin
  istSystemDb := (slTables.IndexOf('CORASYS') >= 0) and // do not localize
    (slTables.IndexOf('MANDANTEN') >= 0) and // do not localize
    (slTables.IndexOf('BEDIENER') >= 0); // do not localize
  istMandantenDb := (slTables.IndexOf('BELEGEWABASIS') >= 0) and
  // do not localize
    (slTables.IndexOf('ARTIKEL') >= 0) and // do not localize
    (slTables.IndexOf('GEBINDE') >= 0); // do not localize
  result := istSystemDb or istMandantenDb;
end;

var
  GHickelSOFTEinmaligBestaetigt: boolean = false;

function TDbToolDatabase.CheckDatabaseSecurityPassword: boolean;

resourcestring
  SDbPasswordQueryCaption = 'Passwortabfrage';
  SDbPasswordQueryText = 'Für diese Datenbank ist ein Passwort erforderlich';

type
  TAcceptDbPasswords = set of (apHickelEmployee, apHickelPC, apCmDbAdmin);

  function VerifyCmDb2Password(s: string): boolean;
  var
    hashedPassword, salt: string;
    q: TDataSet;
  begin
    q := Query('select VALUE from CONFIG where NAME = ''PASSWORD_HASHED'';');
    // do not localize
    try
      hashedPassword := q.Fields[0].AsWideString;
    finally
      FreeAndNil(q);
    end;
    if (hashedPassword = '') and (s = '') then
    begin
      result := true;
    end
    else
    begin
      q := Query('select VALUE from CONFIG where NAME = ''INSTALL_ID'';');
      // do not localize
      try
        salt := q.Fields[0].AsWideString;
      finally
        FreeAndNil(q);
      end;
      result := SameText(THashSHA2.GetHashString(salt + s), hashedPassword);
    end;
  end;

  function VerifyHickelSOFTPassword(s: string): boolean;
  begin
    // Defined in HS_Auth.pas (confidential / redacted in OpenSource release)
    result := PruefeHickelSoftPassword(s);
  end;

  function RequireDatabasePassword(accepted: TAcceptDbPasswords): boolean;
  var
    s: string;
  begin
    if ((apHickelEmployee in accepted) and GHickelSOFTEinmaligBestaetigt) or
       ((apHickelPC in accepted) and IstHickelSoftTestPC) or
       ((apCmDbAdmin in accepted) and VerifyCmDb2Password(''{Not protected})) then
    begin
      result := true;
      exit;
    end;

    while true do
    begin
      // Das "#0" sorgt dafür, dass es ein Passwort-Eingabefeld ist!
      s := '';
      if not InputQuery(SDbPasswordQueryCaption, #0 + SDbPasswordQueryText, s) then
      begin
        result := false;
        exit;
      end;
      if apHickelEmployee in accepted then
      begin
        result := VerifyHickelSOFTPassword(s);
        if result then
        begin
          GHickelSOFTEinmaligBestaetigt := true;
          exit;
        end;
      end;
      if apCmDbAdmin in accepted then
      begin
        result := VerifyCmDb2Password(s);
        if result then
        begin
          exit;
        end;
      end;
    end;
  end;

begin
  result := true;
  case KnownProductDb of
    ptCORAplus, ptHsInfo2:
    begin
      if not RequireDatabasePassword([apHickelEmployee, apHickelPC]) then exit(false);
    end;
    ptCmDb2{, ptOIDplus2}:
    begin
      if not RequireDatabasePassword([apCmDbAdmin]) then exit(false);
    end;
  end;
end;

var
  GKnownProductDb_Cache: TKnownProductDbType;
  GKnownProductDb_CheckedOnce: boolean = false;

function TDbToolDatabase.KnownProductDb: TKnownProductDbType;
var
  slTables: TStringList;
begin
  if not GKnownProductDb_CheckedOnce then
  begin
    slTables := TStringList.Create;
    try
      GetTableNames(slTables);
      if Ist_CORA_Datenbank(slTables) then
        GKnownProductDb_Cache := ptCORAplus
      else if Ist_HsInfo2_Datenbank(slTables) then
        GKnownProductDb_Cache := ptHsInfo2
      else if Ist_CmDb2_Datenbank(slTables) then
        GKnownProductDb_Cache := ptCmDb2
      else if Ist_OIDplus2_Datenbank(slTables) then
        GKnownProductDb_Cache := ptOIDplus2
      else
        GKnownProductDb_Cache := ptOther;
    finally
      FreeAndNil(slTables);
    end;
  end;
  result := GKnownProductDb_Cache;
end;

function TDbToolDatabase.DataBasePropertyImplemented: boolean;
begin
  result := DatabaseType in [dtSqlServer];
end;

function TDbToolDatabase.DataBasePropertyExists(const aPropertyName: string): boolean;
var
  q: TDataSet;
begin
  if not DataBasePropertyImplemented then
    exit(false);
  if DatabaseType = dtSqlServer then
  begin
    q := Query('SELECT 1 ' +
               'FROM sys.extended_properties ' +
               'WHERE name = N''' + SQL_Escape_String(aPropertyName) + ''' ' +
               '  AND class = 0'); // class 0 = database
    try
      result := q.RecordCount > 0;
    finally
      FreeAndNil(q);
    end;
  end
  else
  begin
    result := false; // not implemented
  end;
end;

function TDbToolDatabase.GetDataBaseProperty(const aPropertyName: string): string;
var
  q: TDataSet;
begin
  if not DataBasePropertyImplemented then
    exit;
  if DatabaseType = dtSqlServer then
  begin
    q := Query('SELECT value ' +
               'FROM sys.extended_properties ' +
               'WHERE name = N''' + SQL_Escape_String(aPropertyName) + ''' ' +
               '  AND class = 0'); // class 0 = database
    try
      result := q.Fields[0].AsWideString;
    finally
      FreeAndNil(q);
    end;
  end
  else
  begin
    result := ''; // not implemented
  end;
end;

procedure TDbToolDatabase.SetDataBaseProperty(const aPropertyName, aValue: string);
begin
  if not DataBasePropertyImplemented then
    exit;
  if DatabaseType = dtSqlServer then
  begin
    if DataBasePropertyExists(aPropertyName) then
    begin
      ExecSql('EXEC sys.sp_updateextendedproperty ' +
              '     @name = N''' + SQL_Escape_String(aPropertyName) + ''', ' +
              '     @value = N''' + SQL_Escape_String(aValue) + '''' );
    end
    else
    begin
      ExecSql('EXEC sys.sp_addextendedproperty ' +
              '     @name = N''' + SQL_Escape_String(aPropertyName) + ''', ' +
              '     @value = N''' + SQL_Escape_String(aValue) + '''' );
    end;
  end;
end;

function TDbToolDatabase.GetDbToolFieldAndTableDescription(const ATableName, AFieldName: string): THsFieldDocumentation;

  function DBToolRoamingAppData: string;
  var
    Path: array[0..MAX_PATH] of Char;
  begin
    SHGetFolderPath(0, CSIDL_APPDATA, 0, 0, Path);
    Result := IncludeTrailingPathDelimiter(Path) + 'HickelSOFT\DBTool\';
  end;

var
  tmp: string;
  ini: TMemIniFile;
const
  DBPROP_FIELDESC = 'DBTOOL-FieldDesc-Praefix';
  DBPROP_FILE     = 'DBTOOL-FieldDesc-File'; // undocumented (must be set manually)
begin
  // TODO: Wouldn't it be better if we save the information directly in the database as property? Or at least the path to the INI file? (INI files have the advantage that it can be diffed, saved in GIT, etc.)

  {$REGION 'Define FFieldAndTableDescription_File'}
  if FFieldAndTableDescription_File = '' then
  begin
    FFieldAndTableDescription_File := GetDataBaseProperty(DBPROP_FILE);
    if FFieldAndTableDescription_File = '' then
    begin
      if (KnownProductDb = ptCORAplus) and (AnsiUpperCase(ThlUtils.GetDomainName) = 'HICKELSOFT') then
      begin
        FFieldAndTableDescription_File := '\\SHS\Hotline\DBTool\FieldDescriptions_CORAplus.ini';
      end
      else if (KnownProductDb = ptHsInfo2) and (AnsiUpperCase(ThlUtils.GetDomainName) = 'HICKELSOFT') then
      begin
        FFieldAndTableDescription_File := '\\SHS\Hotline\DBTool\FieldDescriptions_HsInfo2.ini';
      end
      else if (KnownProductDb = ptCmDb2) and (AnsiUpperCase(ThlUtils.GetDomainName) = 'HICKELSOFT') then
      begin
        FFieldAndTableDescription_File := '\\SHS\Hotline\DBTool\FieldDescriptions_CmDb2.ini';
      end
      else if (KnownProductDb = ptOIDplus2) and (AnsiUpperCase(ThlUtils.GetDomainName) = 'HICKELSOFT') then
      begin
        FFieldAndTableDescription_File := '\\SHS\Hotline\DBTool\FieldDescriptions_OIDplus2.ini';
      end
      else
      begin
        FFieldAndTableDescription_File := DBToolRoamingAppData + 'FieldDescriptions.ini';
      end;
    end;
  end;
  {$ENDREGION}
  result.DatabaseFile := FFieldAndTableDescription_File;

  {$REGION 'Define FFieldAndTableDescription_Praefix'}
  if FFieldAndTableDescription_Praefix = '' then
  begin
    if KnownProductDb = ptCORAplus then
    begin
      FFieldAndTableDescription_Praefix := 'HICKELSOFT_CORAPLUS';
    end
    else if KnownProductDb = ptHsInfo2 then
    begin
      FFieldAndTableDescription_Praefix := 'HICKELSOFT_HSINFO2';
    end
    else if KnownProductDb = ptCmDb2 then
    begin
      FFieldAndTableDescription_Praefix := 'VIATHINKSOFT_CMDB2';
    end
    else if KnownProductDb = ptOIDplus2 then
    begin
      // TODO: At AFieldName, remove table prefix (e.g. 'production_')
      FFieldAndTableDescription_Praefix := 'VIATHINKSOFT_OIDPLUS2';
    end
    else
    begin
      FFieldAndTableDescription_Praefix := GetDataBaseProperty(DBPROP_FIELDESC);
      if FFieldAndTableDescription_Praefix = '' then
      begin
        SetDataBaseProperty(DBPROP_FIELDESC, THash.GetRandomString(10));
        FFieldAndTableDescription_Praefix := GetDataBaseProperty(DBPROP_FIELDESC);
      end;
      if FFieldAndTableDescription_Praefix = '' then
      begin
        FFieldAndTableDescription_Praefix := DatabaseName; // <-- TODO: das ist nicht sprachneutral!
        FFieldAndTableDescription_Praefix := StringReplace(FFieldAndTableDescription_Praefix, ' auf ', '::', []);
        FFieldAndTableDescription_Praefix := StringReplace(FFieldAndTableDescription_Praefix, ' on ', '::', []);
      end;
    end;
  end;
  {$ENDREGION}
  tmp := FFieldAndTableDescription_Praefix;

  ini := TMemIniFile.Create(result.DatabaseFile);
  try
    result.DatabaseTypeOid := '1.3.6.1.4.1.56776.3.1.1'; // { iso(1) identified-organization(3) dod(6) internet(1) private(4) enterprise(1) 56776 dbtool(3) field-description-database(1) v1(1) }
    if (ATableName = '') or (AFieldName = '') then
    begin
      result.FieldDescKey := '';
      result.FieldDesc := '';
    end
    else
    begin
      result.FieldDescKey := tmp + '::' + ATableName + '::' + AFieldName + '::FieldDesc';
      result.FieldDesc := StringReplace(ini.ReadString(result.DatabaseTypeOid, result.FieldDescKey, ''), '|||', #13#10, [rfReplaceAll]);
    end;
    if ATableName = '' then
    begin
      result.TableDescKey := '';
      result.TableDesc := '';
    end
    else
    begin
      result.TableDescKey := tmp + '::' + ATableName + '::TableDesc';
      result.TableDesc := StringReplace(ini.ReadString(result.DatabaseTypeOid, result.TableDescKey, ''), '|||', #13#10, [rfReplaceAll]);
    end;
  finally
    FreeAndNil(ini);
  end;
end;

procedure TDbToolDatabase.SetDbToolFieldDescription(const ATableName, AFieldName, aDescription: string);
var
  d: THsFieldDocumentation;
  ini: TMemIniFile;
  tmp: string;
begin
  d := GetDbToolFieldAndTableDescription(ATableName, AFieldName);
  ini := TMemIniFile.Create(d.DatabaseFile);
  try
    tmp := aDescription;
    tmp := StringReplace(tmp, #13#10, '|||', [rfReplaceAll]);
    tmp := StringReplace(tmp, #13, '|||', [rfReplaceAll]);
    tmp := StringReplace(tmp, #10, '|||', [rfReplaceAll]);
    if d.FieldDescKey <> '' then
    begin
      ini.WriteString(d.DatabaseTypeOid, d.FieldDescKey, tmp);
      ini.Updatefile;
    end;
  finally
    FreeAndNil(ini);
  end;
end;

procedure TDbToolDatabase.SetDbToolTableDescription(const ATableName, aDescription: string);
var
  d: THsFieldDocumentation;
  ini: TMemIniFile;
  tmp: string;
begin
  d := GetDbToolFieldAndTableDescription(ATableName, ''{FieldName does not matter});
  ini := TMemIniFile.Create(d.DatabaseFile);
  try
    tmp := aDescription;
    tmp := StringReplace(tmp, #13#10, '|||', [rfReplaceAll]);
    tmp := StringReplace(tmp, #13, '|||', [rfReplaceAll]);
    tmp := StringReplace(tmp, #10, '|||', [rfReplaceAll]);
    if d.TableDescKey <> '' then
    begin
      ini.WriteString(d.DatabaseTypeOid, d.TableDescKey, tmp);
      ini.Updatefile;
    end;
  finally
    FreeAndNil(ini);
  end;
end;

end.
