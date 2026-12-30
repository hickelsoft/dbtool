unit HS_Fernwartung;

interface

// HickelSOFT customized RustDesk Download+Launch (without portable EXE)
procedure HS_FernwartungStarten;

implementation

uses
  Windows, SysUtils, ProgrDlg, hl.Utils, hl.Utils.Web, Classes, MessaBox,
  ShellAPI, StrUtils, HS_Auth, Registry, DateUtils, HS_Fernwartung_Server,
  hl.Utils.RustDeskDownloader,
  System.JSON, Controls,
  System.IniFiles,
  System.Generics.Collections,
  System.NetEncoding,
  System.Net.HttpClientComponent,
  System.Net.HttpClient,
  System.Net.URLClient;

type
  TAdminMode = (amNormal, amTryAdmin, amAdmin);
  TRustDeskVersionInfo = record
    Version: string;
    MetadataUrl: string;
    MetadataSigUrl: string;
  end;

resourcestring
  SFernwartung = 'Fernwartung';
  SFrageAktualisieren = 'Die installierte HickelSOFT-Fernwartungssoftware ist veraltet und muss aktualisiert werden. Jetzt aktualisieren?';
  SDownloading = 'Herunterladen...';
  SCannotGetVersionInfo = 'GitHub Versionsinfo kann nicht heruntergeladen werden';
  SCannotCreateDir = 'Verzeichnis "%s" kann nicht angelegt werden';
  SAufrufFehlgeschlagen = 'Aufruf fehlgeschlagen (Code %d)';
  SSignatureFailed = 'Signaturprüfung fehlgeschlagen';
  SHttpError = 'HTTP Fehler: %s';

procedure _Aufrufen(const exeName: string; adminMode: TAdminMode; const ParamStrs: string);
var
  ec: UInt64;
begin
  if AdminMode = amNormal then
  begin
    // AdminMode 0 = Run normally without UAC
    ec := ShellExecute64(0, 'open', PChar(exeName), PChar(Trim(ParamStrs)), '', SW_NORMAL); // do not localize
    if ec <= 32 then
      raise Exception.CreateFmt(SAufrufFehlgeschlagen, [ec]);
  end
  else
  begin
    // AdminMode 1 = Try to run as admin, otherwise run normally if UAC is denied
    // AdminMode 2 = Require admin UAC (fail if UAC is denied)
    // Hinweis: ShellExecute64 ruft ShellExecute auf und gibt SE_ERR_ACCESSDENIED zurück, wenn GetLastError=ERROR_CANCELLED
    ec := ShellExecute64(0, 'runas', PChar(exeName), PChar(Trim(ParamStrs)), '', SW_NORMAL); // do not localize
    if (ec <= 32) then
    begin
      if (ec = SE_ERR_ACCESSDENIED) and (AdminMode = amTryAdmin) then
      begin
        ec := ShellExecute64(0, 'open', PChar(exeName), PChar(Trim(ParamStrs)), '', SW_NORMAL); // do not localize
      end;
      if ec <= 32 then
        raise Exception.CreateFmt(SAufrufFehlgeschlagen, [ec]);
    end;
  end;
end;

function _RustDeskInstalledExeName: string;
var
  Reg: TRegistry;
  P: Integer;
begin
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CLASSES_ROOT;
    if Reg.OpenKeyReadOnly('\rustdesk\shell\open\command') then // do not localize
    begin
      Result := Reg.ReadString('');
      if (Result <> '') and (Result[1] = '"') then
      begin
        Delete(Result, 1, 1);
        P := Pos('"', Result);
        if P > 0 then
          Result := Copy(Result, 1, P - 1);
      end;
    end;
  finally
    FreeAndNil(Reg);
  end;

  if not FileExists(Result) then
    Result := 'C:\Program Files\RustDesk\RustDesk.exe'; // do not localize

  if not FileExists(Result) then
    Result := '';
end;

function _IsFileOlderThan12Hours(const FileName: string): Boolean;
var
  FileDate: TDateTime;
begin
  Result := True;

  if not FileAge(FileName, FileDate) then
    Exit;

  // Zeitstempel aus der Zukunft ebenfalls als ungültig behandeln
  if FileDate > Now then
    Exit;

  Result := (Now - FileDate) > (12 / 24);
end;

function _RustDeskArchitecture: string;
begin
  if WindowsBits = 32 then
    Result := 'x86' // do not localize
  else
    Result := 'x64'; // do not localize
end;

function _GetDownloadedRustDesk(forceFreshDownload: boolean): string;

  function GetRustDeskLatestVersionInfo: TRustDeskVersionInfo;
  var
    Http: TNetHTTPClient;
    Response: IHTTPResponse;
    Json: TJSONObject;
    Version: string;
    Assets: TJSONArray;
    Asset: TJSONObject;
    I: Integer;
    DownloadURL: string;
  begin
    Http := TNetHTTPClient.Create(nil);
    try
      Http.UserAgent := 'hs-rustdesk-updater/1.0'; // do not localize

      Response := Http.Get(
        'https://api.github.com/repos/rustdesk/rustdesk/releases/latest' // do not localize
      );

      if Response.StatusCode <> 200 then
        raise Exception.CreateFmt(SHttpError, [Response.StatusCode.ToString]);

      Json := TJSONObject.ParseJSONValue(
        Response.ContentAsString(TEncoding.UTF8)
      ) as TJSONObject;

      try
        Version := Json.GetValue<string>('tag_name'); // do not localize

        Assets := Json.GetValue<TJSONArray>('assets'); // do not localize

        DownloadURL := '';

        for I := 0 to Assets.Count - 1 do
        begin
          Asset := Assets.Items[I] as TJSONObject;

          if Asset.GetValue<string>('name').Equals('rustdesk-update.json') then // do not localize
          begin
            DownloadURL := Asset.GetValue<string>(
              'browser_download_url' // do not localize
            );
            Break;
          end;
        end;

        result.Version := Version;
        result.MetadataUrl := DownloadURL;
        result.MetadataSigUrl := DownloadURL + '.sig';

        if (result.Version = '') or (result.MetadataUrl = '') or (result.MetadataSigUrl = '') then
          raise Exception.Create(SCannotGetVersionInfo);
      finally
        FreeAndNil(Json);
      end;
    finally
      FreeAndNil(Http);
    end;
  end;

  function ReadIniVersionInfo(const IniFileName: string): TRustDeskVersionInfo;
  var
    ini: TMemIniFile;
  begin
    ini := TMemIniFile.Create(IniFileName);
    try
      result.Version := ini.ReadString('CachedRustDeskVersionInfo', 'Version', result.Version); // do not localize
      result.MetadataUrl := ini.ReadString('CachedRustDeskVersionInfo', 'MetadataUrl', result.MetadataUrl); // do not localize
      result.MetadataSigUrl := ini.ReadString('CachedRustDeskVersionInfo', 'MetadataSigUrl', result.MetadataSigUrl); // do not localize
      if (result.Version = '') or (result.MetadataUrl = '') or (result.MetadataSigUrl = '') then
        raise Exception.Create(SCannotGetVersionInfo);
    finally
      FreeAndNil(ini);
    end;
  end;

  procedure WriteIniVersionInfo(const IniFileName: string; vi: TRustDeskVersionInfo);
  var
    ini: TMemIniFile;
  begin
    ini := TMemIniFile.Create(IniFileName);
    try
      ini.WriteString('CachedRustDeskVersionInfo', 'Version', vi.Version); // do not localize
      ini.WriteString('CachedRustDeskVersionInfo', 'MetadataUrl', vi.MetadataUrl); // do not localize
      ini.WriteString('CachedRustDeskVersionInfo', 'MetadataSigUrl', vi.MetadataSigUrl); // do not localize
      ini.UpdateFile;
    finally
      FreeAndNil(ini);
    end;
  end;

var
  dir, tempFile, targetFile: string;
  pgd: TProgressDlg;
  vi: TRustDeskVersionInfo;
  verCacheFile: string;
  srv: TRustdeskServer;
begin
  {$REGION 'Verzeichnis bestimmen'}
  dir := '';
  {$REGION 'Versuch: C:\CORAplus (falls vorhanden)'}
  if dir = '' then
  begin
    dir := 'C:\CORAplus';
    if not DirectoryExists(dir) then
      dir := '';
  end;
  {$ENDREGION}
  {$REGION 'Versuch: C:\CORA2012 (falls vorhanden)'}
  if dir = '' then
  begin
    dir := 'C:\CORA2012';
    if not DirectoryExists(dir) then
      dir := '';
  end;
  {$ENDREGION}
  {$REGION 'Versuch: C:\rustdesk.tmp (erstellen)'}
  if dir = '' then
  begin
    try
      dir := 'C:\rustdesk.tmp';
      if not DirectoryExists(dir) and not CreateDir(dir) then
        dir := '';
    except
      dir := '';
    end;
  end;
  {$ENDREGION}
  {$REGION 'Versuch: %LocalAppData%\HickelSOFT\Fernwartung (erstellen)'}
  if dir = '' then
  begin
    try
      dir := SysUtils.GetEnvironmentVariable('LOCALAPPDATA') + '\HickelSOFT\Fernwartung\'; // do not localize
      if not ForceDirectories(dir) then
        raise Exception.CreateFmt(SCannotCreateDir, [dir]);
    except
      dir := '';
    end;
  end;
  {$ENDREGION}
  {$ENDREGION}

  {$REGION 'Versionsinfo runterladen oder aus Cache holen'}
  verCacheFile := IncludeTrailingPathDelimiter(dir) + 'rustdesk-' + _RustDeskArchitecture + '.ver'; // do not localize
  if not forceFreshDownload and FileExists(verCacheFile) and not _IsFileOlderThan12Hours(verCacheFile) then
  begin
    // Cache verwenden, ggf. runterladen
    try
      vi := ReadIniVersionInfo(verCacheFile);
    except
      vi := GetRustDeskLatestVersionInfo;
      WriteIniVersionInfo(verCacheFile, vi);
    end;
  end
  else
  begin
    // Neu runterladen, ggf. Cache verwenden
    try
      vi := GetRustDeskLatestVersionInfo;
      WriteIniVersionInfo(verCacheFile, vi);
    except
      vi := ReadIniVersionInfo(verCacheFile)
    end;
  end;
  {$ENDREGION}

  srv := HS_GetRustDeskServerInfo;

  tempFile := IncludeTrailingPathDelimiter(dir) + 'rustdesk-' + _RustDeskArchitecture + '-download-' + GUIDToString(TGUID.NewGuid) + '.exe'; // do not localize

  {$REGION 'targetFile (Dateiname mit Serverinfos) bestimmen'}

  targetFile := '';

  srv.Signal := StringReplace(srv.Signal, ':21116', '', []);
  srv.Relay  := StringReplace(srv.Relay,  ':21117', '', []);
  srv.Api    := StringReplace(srv.Api,    ':443',   '', []);

  if (srv.Signal <> '') and (srv.Relay <> '') and (srv.Api <> '') and (srv.PublicKey <> '') then
  begin
    targetFile := IncludeTrailingPathDelimiter(dir) + 'rustdesk-' + _RustDeskArchitecture + '-' + vi.Version; // do not localize
    targetFile := targetFile + '--' +
      StringReplace(
        StringReplace(
          StringReplace(
            ReverseString(
              TNetEncoding.Base64.Encode(
                '{' +
                '"host":"' + srv.Signal + '",' + // do not localize
                '"relay":"' + srv.Relay + '",' + // do not localize
                '"api":"' + srv.Api + '",' +// do not localize
                '"key":"' + srv.PublicKey + '"}' // do not localize
              )
            ),
            #13, '', [rfReplaceAll]
          ),
          #10, '', [rfReplaceAll]
        ),
        '=', '', [rfReplaceAll]
      ) + '--'; // do not localize
    targetFile := targetFile + '.exe'; // do not localize
  end;

  if (targetFile = '') or (Length(targetFile) > MAX_PATH - 1{MAX_PATH includes NULL terminator}) then
  begin
    // Falls nicht genügend platz da ist, andere Struktur verwenden.
    // Die kann aber keinen HTTPS API Server (weil wir keinen Doppelpunkt kodieren können!)
    targetFile := IncludeTrailingPathDelimiter(dir) + 'rustdesk-' + _RustDeskArchitecture + '-' + vi.Version; // do not localize
    if (srv.Signal <> '') and not ContainsStr(srv.Signal,':') then
      targetFile := targetFile + '-host=' + srv.Signal + ','; // do not localize
    if (srv.Relay <> '') and not ContainsStr(srv.Relay,':') then
      targetFile := targetFile + '-relay=' + srv.Relay + ','; // do not localize
    if (srv.Api <> '') and not ContainsStr(srv.Api,':') then
      targetFile := targetFile + '-api=' + srv.Api + ','; // do not localize
    if srv.PublicKey <> '' then
      targetFile := targetFile + '-key=' + srv.PublicKey + ','; // do not localize
    targetFile := targetFile + '.exe'; // do not localize
  end;
  {$ENDREGION}

  {$REGION 'Ggf. runterladen'}
  if forceFreshDownload or
     not FileExists(ChangeFileExt(targetFile,'.dat')) or // do not localize
     not FileExists(ChangeFileExt(targetFile,'.sig')) or // do not localize
     not FileExists(ChangeFileExt(targetFile,'.exe')) or // do not localize
     not Verify_RustDeskDownload(
           ChangeFileExt(targetFile,'.dat'), // do not localize
           ChangeFileExt(targetFile,'.sig'), // do not localize
           ChangeFileExt(targetFile,'.exe')  // do not localize
         ) then
  begin
    pgd := TProgressDlg.Create(nil);
    try
      pgd.Text := SDownloading;
      pgd.Open;

      DownloadFile(vi.MetadataUrl,    tempFile + '.tm1'); // do not localize
      DownloadFile(vi.MetadataSigUrl, tempFile + '.tm2'); // do not localize
      Safe_RustDeskDownload(
        tempFile + '.tm1', // do not localize
        tempFile + '.tm2', // do not localize
        tempFile + '.tm3', // do not localize
        pgd
      );

      if not MoveFileEx(PChar(tempFile + '.tm1'), PChar(ChangeFileExt(targetFile,'.dat')), MOVEFILE_COPY_ALLOWED or MOVEFILE_REPLACE_EXISTING) then // do not localize
        RaiseLastOSError;
      if not MoveFileEx(PChar(tempFile + '.tm2'), PChar(ChangeFileExt(targetFile,'.sig')), MOVEFILE_COPY_ALLOWED or MOVEFILE_REPLACE_EXISTING) then // do not localize
        RaiseLastOSError;
      if not MoveFileEx(PChar(tempFile + '.tm3'), PChar(ChangeFileExt(targetFile,'.exe')), MOVEFILE_COPY_ALLOWED or MOVEFILE_REPLACE_EXISTING) then // do not localize
        RaiseLastOSError;

      if not Verify_RustDeskDownload(
        ChangeFileExt(targetFile,'.dat'), // do not localize
        ChangeFileExt(targetFile,'.sig'), // do not localize
        ChangeFileExt(targetFile,'.exe')  // do not localize
      ) then raise Exception.Create(SSignatureFailed); // should not happen
    finally
      FreeAndNil(pgd);
      DeleteFile(PChar(tempFile + '.tm1')); // do not localize
      DeleteFile(PChar(tempFile + '.tm2')); // do not localize
      DeleteFile(PChar(tempFile + '.tm3')); // do not localize
    end;
  end;
  {$ENDREGION}

  result := targetFile;
end;

function _ParamLegacyCoraSetup: boolean;
var
  i: integer;
begin
  result := false;
  for i := 1 to ParamCount do
  begin
    if SameText(ParamStr(i), '/setup') then // do not localize
    begin
      result := true;
      break;
    end;
  end;
end;

function _ParamLegacyRustDeskUpdate: boolean;
var
  i: integer;
begin
  result := false;
  for i := 1 to ParamCount do
  begin
    if SameText(ParamStr(i), '--update') then // do not localize
    begin
      result := true;
      break;
    end;
  end;
end;

function _FileContainsAnsiString(const FileName: string; const SearchText: AnsiString): Boolean;
var
  FS: TFileStream;
  Buffer: TBytes;
  SearchBytes: TBytes;
  I, J: Integer;
  Found: Boolean;
begin
  Result := False;

  if SearchText = '' then
    Exit;

  FS := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Buffer, FS.Size);
    if FS.Size > 0 then
      FS.ReadBuffer(Buffer[0], Length(Buffer));

    SearchBytes := TEncoding.ANSI.GetBytes(string(SearchText));

    for I := 0 to Length(Buffer) - Length(SearchBytes) do
    begin
      Found := True;

      for J := 0 to Length(SearchBytes) - 1 do
      begin
        if Buffer[I + J] <> SearchBytes[J] then
        begin
          Found := False;
          Break;
        end;
      end;

      if Found then
        Exit(True);
    end;
  finally
    FreeAndNil(FS);
  end;
end;

procedure HS_FernwartungStarten;
var
  localExe, libRustDesk: string;
  mode: TAdminMode;
begin

  // Dieser Code ist zum Testen da, wenn man trotz installiertem Rustdesk wissen möchte,
  // ob GitHub Download / Ed25519 Verifikation funktioniert.
  (*
  _Aufrufen(_GetDownloadedRustDesk(false), amNormal, '');
  exit;
  *)

  if _ParamLegacyCoraSetup then
  begin
    // Abwärtskompatibilität für sehr alte CORA-Versionen.
    // Da hat nämlich CORA_Verwaltung.exe die "Fernwartung.exe /Setup"
    // aufrufen, um die TeamViewer-Desktop-Verknüpfungen zu reparieren.
    // Späteren wurden die durch hcl_Core.pas direkt korrigiert.
    exit;
  end
  else if _ParamLegacyRustDeskUpdate then
  begin
    // Aufgerufen von RustDesk "HickelSOFT Edition" (obsolet) beim Auto-Update-Button-Klick.
    // Oder durch das Auto-Update im System-Service, dann sind die Pfade wie folgt:
    // C:\WINDOWS\SystemTemp\rustdesk-1.4.3-x86_64.exe --update
    // C:\Windows\System32\config\systemprofile\AppData\Local\HickelSOFT\Fernwartung\Update-2025-10-22-21-29-01\rustdesk-hickelsoft-win64.zip.tmp
    _Aufrufen(_GetDownloadedRustDesk(true), amAdmin, '--update'); // do not localize
  end
  else
  begin
    localExe := _RustDeskInstalledExeName;
    if (localExe <> '') and FileExists(localExe) then
    begin
      libRustDesk := IncludeTrailingPathDelimiter(ExtractFilePath(localExe)) + 'librustdesk.dll'; // do not localize
      if (
           // Legacy HickelSOFT Edition ersetzen ...
           _FileContainsAnsiString(localExe, 'HickelSOFT') // do not localize
           or
           // ... sowie uralte RustDesk Versionen ohne Autoupdater aktualisieren
           (FileExists(libRustDesk) and not _FileContainsAnsiString(libRustDesk, 'https://api.rustdesk.com/version/latest')) // do not localize
         )
         and
         (HsShowMessage(SFrageAktualisieren, SFernwartung, mbsQuestion, mbbYesNo) = mrYes) then
      begin
        try
          _Aufrufen(_GetDownloadedRustDesk(true), amAdmin, '--update'); // do not localize
          Sleep(15000); // Warten, da nach "Update successful" kein Fenster aufgeht...
        except
          on E: EAbort do Abort;
          on E: Exception do;
        end;
      end;

      // Dieser Schritt ist notwendig, da ab RustDesk 1.4.7 nur der IPC nur noch
      // möglich ist, wenn beide EXE Dateien der selbe Pfad sind.
      // https://github.com/rustdesk/rustdesk/issues/15398
      // Aus diesem Grund müssen wir die installierte EXE und nicht mehr die
      // portable EXE aufrufen. Die portable EXE wird nur noch runtergeladen,
      // wenn der Update-Befehl über den RustDesk-Updater angesteuert wird
      // oder kein RustDesk installiert ist.
      _Aufrufen(localExe, amNormal, '');
    end
    else
    begin
      // Wenn RustDesk nicht installiert ist, herunterladen versuchen
      // und mit dem HS-Server per geheimen Dateinamen verbinden.
      // Admin-Mode anfordern, wenn es sich um einen CORAplus-Supportfall handelt,
      // aber Interessenten dürfen den UAC Bildschirm nicht bekommen!
      if FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'CORA_Verwaltung.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'CORA_Verwaltung64.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'DbTool.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'DbTool32.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'DbTool64.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'HSInfo2.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'HSInfo32.exe') or // do not localize
         FileExists(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'HSInfo64.exe') // do not localize
      then
        mode := amTryAdmin
      else
        mode := amNormal;
      _Aufrufen(_GetDownloadedRustDesk(false), mode, '');
    end;
  end;
end;

end.
