unit hl.Utils.RustDeskMetadataVerifier;

interface

uses
  System.SysUtils, System.Generics.Collections, System.DateUtils;

type
  TRustDeskArtifact = record
    Arch: string;
    FileName: string;
    FormatName: string;
    PlatformName: string;
    SHA256: string;
    Size: Int64;
    URL: string;
  end;

  TRustDeskArtifactArray = array of TRustDeskArtifact;

  TRustDeskMetadata = record
    App: string;
    Artifacts: TRustDeskArtifactArray;
    PackageID: string;
    PublishedAtUTC: TDateTime;
    ReleaseID: string;
    SchemaVersion: integer;
    SignatureKeyID: string;
    Version: string;
  end;

function VerifyRustDeskMetadataFiles(const MetadataFile, SignatureFile: string;
  out OutManifest: TRustDeskMetadata; out ErrorText: string): Boolean;

implementation

uses
  System.Classes,
  System.IOUtils,
  System.JSON,
  System.NetEncoding,
  hl.Utils.RustDeskEd25519;

const
  SIGNATURE_CONTEXT: AnsiString = 'RustDesk update metadata v1'#10;
  TRUSTED_KEY_ID = '2026-ed25519-main';
  TRUSTED_PUBLIC_KEY: TEd25519Bytes32 = (
    52, 214, 32, 65, 191, 134, 137, 75,
    157, 74, 67, 221, 150, 161, 118, 215,
    218, 35, 236, 156, 127, 120, 133, 156,
    197, 141, 37, 22, 47, 106, 181, 177
  );

function RequiredString(const Obj: TJSONObject; const Name: string): string;
var
  V: TJSONValue;
begin
  V := Obj.GetValue(Name);
  if not (V is TJSONString) then
    raise Exception.CreateFmt('Feld "%s" fehlt oder ist kein String.', [Name]);
  Result := V.Value;
end;

function RequiredInteger(const Obj: TJSONObject; const Name: string): Integer;
var
  V: TJSONValue;
begin
  V := Obj.GetValue(Name);
  if not (V is TJSONNumber) then
    raise Exception.CreateFmt('Feld "%s" fehlt oder ist keine Zahl.', [Name]);
  Result := TJSONNumber(V).AsInt;
end;

function IsHexString(const S: string): Boolean;
var
  C: Char;
begin
  Result := Length(S) = 64;
  if not Result then Exit;
  for C in S do
    if not CharInSet(C, ['0'..'9', 'a'..'f', 'A'..'F']) then
      Exit(False);
end;

function VerifyRustDeskMetadataFiles(const MetadataFile, SignatureFile: string;
  out OutManifest: TRustDeskMetadata; out ErrorText: string): Boolean;
var
  MetadataBytes, SignatureJSONBytes, SignatureBytes, SignedBytes: TBytes;
  SignatureJSON, MetadataJSON: string;
  SignatureRoot, MetadataRoot: TJSONValue;
  AlgorithmName, KeyID, EncodedSignature: string;
  SignatureSchema: Integer;
  Sig: TEd25519Bytes64;
  ContextBytes: TBytes;
  Root: TJSONObject;
  Artifacts: TJSONValue;
  ItemValue: TJSONValue;
  Item: TJSONObject;
  I: Integer;
  FileName, URL, SHA256, PlatformName, Arch, FormatName: string;
  SizeValue: TJSONValue;
  Version: string;
  ArtifactCount: integer;
  Size: Int64;
begin
  Result := False;
  ErrorText := '';
  SetLength(OutManifest.Artifacts, 0);
  SignatureRoot := nil;
  MetadataRoot := nil;
  try
    MetadataBytes := TFile.ReadAllBytes(MetadataFile);
    SignatureJSONBytes := TFile.ReadAllBytes(SignatureFile);

    // Parse only the detached-signature envelope before verification.
    SignatureJSON := TEncoding.UTF8.GetString(SignatureJSONBytes);
    SignatureRoot := TJSONObject.ParseJSONValue(SignatureJSON);
    if not (SignatureRoot is TJSONObject) then
      raise Exception.Create('Signaturdatei enthält kein JSON-Objekt.');

    AlgorithmName := RequiredString(TJSONObject(SignatureRoot), 'algorithm');
    KeyID := RequiredString(TJSONObject(SignatureRoot), 'key_id');
    SignatureSchema := RequiredInteger(TJSONObject(SignatureRoot), 'schema_version');
    EncodedSignature := RequiredString(TJSONObject(SignatureRoot), 'signature');
    if AlgorithmName <> 'ed25519' then
      raise Exception.Create('Nicht unterstützter Signaturalgorithmus.');
    if KeyID <> TRUSTED_KEY_ID then
      raise Exception.Create('Unbekannte Signatur-Key-ID.');
    if SignatureSchema <> 1 then
      raise Exception.Create('Unbekannte Signatur-Schema-Version.');

    SignatureBytes := TNetEncoding.Base64.DecodeStringToBytes(EncodedSignature);
    if Length(SignatureBytes) <> SizeOf(Sig) then
      raise Exception.Create('Die Ed25519-Signatur muss exakt 64 Bytes lang sein.');
    // Reject non-canonical Base64 encodings.
    if StringReplace(TNetEncoding.Base64.EncodeBytesToString(SignatureBytes),#13#10,'',[rfReplaceAll]) <> EncodedSignature then
      raise Exception.Create('Ungültige oder nicht-kanonische Base64-Signatur.');
    Move(SignatureBytes[0], Sig[0], SizeOf(Sig));

    ContextBytes := TEncoding.ASCII.GetBytes(string(SIGNATURE_CONTEXT));
    SetLength(SignedBytes, Length(ContextBytes) + Length(MetadataBytes));
    if Length(ContextBytes) > 0 then
      Move(ContextBytes[0], SignedBytes[0], Length(ContextBytes));
    if Length(MetadataBytes) > 0 then
      Move(MetadataBytes[0], SignedBytes[Length(ContextBytes)], Length(MetadataBytes));

    if not Ed25519Verify(TRUSTED_PUBLIC_KEY, Sig, SignedBytes) then
      raise Exception.Create('ED25519-SIGNATUR UNGÜLTIG. Metadaten werden nicht vertraut.');

    // Only now parse and trust the metadata document.
    MetadataJSON := TEncoding.UTF8.GetString(MetadataBytes);
    MetadataRoot := TJSONObject.ParseJSONValue(MetadataJSON);
    if not (MetadataRoot is TJSONObject) then
      raise Exception.Create('Metadatendatei enthält kein JSON-Objekt.');

    Root := TJSONObject(MetadataRoot);

    if RequiredInteger(Root, 'schema_version') <> 1 then
      raise Exception.Create('Unbekannte Metadaten-Schema-Version.');
    if RequiredString(Root, 'app') <> 'rustdesk' then
      raise Exception.Create('Metadaten gehören nicht zu RustDesk.');
    if RequiredString(Root, 'package_id') <> 'rustdesk' then
      raise Exception.Create('Unerwartete Package-ID.');
    if RequiredString(Root, 'signature_key_id') <> TRUSTED_KEY_ID then
      raise Exception.Create('Key-ID in den Metadaten stimmt nicht.');

    Version := RequiredString(Root, 'version');
    if Version = '' then
      raise Exception.Create('Versionsnummer ist leer.');
    if RequiredString(Root, 'release_id') = '' then
      raise Exception.Create('Release-ID ist leer.');
    if RequiredString(Root, 'published_at') = '' then
      raise Exception.Create('published_at ist leer.');

    Artifacts := Root.GetValue('artifacts');
    if not (Artifacts is TJSONArray) then
      raise Exception.Create('artifacts fehlt oder ist kein Array.');
    ArtifactCount := TJSONArray(Artifacts).Count;
    if ArtifactCount = 0 then
      raise Exception.Create('Keine Update-Artefakte vorhanden.');

    for I := 0 to ArtifactCount - 1 do
    begin
      ItemValue := TJSONArray(Artifacts).Items[I];
      if not (ItemValue is TJSONObject) then
        raise Exception.CreateFmt('Artefakt %d ist kein JSON-Objekt.', [I]);
      Item := TJSONObject(ItemValue);
      PlatformName := RequiredString(Item, 'platform');
      Arch := RequiredString(Item, 'arch');
      FormatName := RequiredString(Item, 'format');
      FileName := RequiredString(Item, 'file_name');
      URL := RequiredString(Item, 'url');
      SHA256 := RequiredString(Item, 'sha256');
      SizeValue := Item.GetValue('size');
      if not (SizeValue is TJSONNumber) or (TJSONNumber(SizeValue).AsInt64 <= 0) then
        raise Exception.CreateFmt('Ungültige Dateigröße bei Artefakt %d.', [I]);
      Size := TJSONNumber(SizeValue).AsInt64;
      if not IsHexString(SHA256) then
        raise Exception.CreateFmt('Ungültiger SHA-256-Hash bei Artefakt %d.', [I]);
      if (FileName = '') or (FileName.Contains('..')) or
         FileName.Contains('/') or FileName.Contains('\') then
        raise Exception.CreateFmt('Unsicherer Dateiname bei Artefakt %d.', [I]);
      if not URL.StartsWith('https://github.com/rustdesk/rustdesk/releases/download/', True) then
        raise Exception.CreateFmt('Nicht erlaubte Download-URL bei Artefakt %d.', [I]);
      if not URL.EndsWith('/' + FileName, True) then
        raise Exception.CreateFmt('URL und Dateiname passen bei Artefakt %d nicht zusammen.', [I]);
      if not ((PlatformName = 'windows') or (PlatformName = 'macos') or (PlatformName = 'linux')) then
        raise Exception.CreateFmt('Unbekannte Plattform bei Artefakt %d.', [I]);
      if (Arch = '') or (FormatName = '') then
        raise Exception.CreateFmt('Architektur oder Format fehlt bei Artefakt %d.', [I]);

      SetLength(OutManifest.Artifacts, Length(OutManifest.Artifacts)+1);
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].Arch := Arch;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].FileName := FileName;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].FormatName := FormatName;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].PlatformName := PlatformName;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].SHA256 := SHA256;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].Size := Size;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].URL := URL;
    end;

    OutManifest.App := RequiredString(Root, 'app');
    OutManifest.PackageID := RequiredString(Root, 'package_id');
    OutManifest.PublishedAtUTC := ISO8601ToDate(RequiredString(Root, 'published_at'), True);
    OutManifest.ReleaseID := RequiredString(Root, 'release_id') ;
    OutManifest.SchemaVersion := RequiredInteger(Root, 'schema_version');
    OutManifest.SignatureKeyID := RequiredString(Root, 'signature_key_id');
    OutManifest.Version := RequiredString(Root, 'version');

    Result := True;
  except
    on E: Exception do
      ErrorText := E.Message;
  end;
  MetadataRoot.Free;
  SignatureRoot.Free;
end;

end.
