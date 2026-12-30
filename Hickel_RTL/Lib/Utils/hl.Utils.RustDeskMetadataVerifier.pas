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

resourcestring
  SArchitekturOderFormatFehltBeiArt = 'Architektur oder Format fehlt bei Artefakt %d.';
  SUnbekanntePlattformBeiArtefakt = 'Unbekannte Plattform bei Artefakt %d.';
  SURLUndDateinamePassenBeiArtefakt = 'URL und Dateiname passen bei Artefakt %d nicht zusammen.';
  SNichtErlaubteDownloadURLBeiArtef = 'Nicht erlaubte Download-URL bei Artefakt %d.';
  SUnsichererDateinameBeiArtefakt = 'Unsicherer Dateiname bei Artefakt %d.';
  SUngueltigerSHA256HashBeiArtefakt = 'Ungültiger SHA-256-Hash bei Artefakt %d.';
  SUngueltigeDateigroesseBeiArtefak = 'Ungültige Dateigröße bei Artefakt %d.';
  SArtefaktIstKeinJSONObjekt = 'Artefakt %d ist kein JSON-Objekt.';
  SKeineUpdateArtefakteVorhanden = 'Keine Update-Artefakte vorhanden.';
  SArtifactsFehltOderIstKeinArray = 'artifacts fehlt oder ist kein Array.';
  SPublished_atIstLeer = 'published_at ist leer.';
  SReleaseIDIstLeer = 'Release-ID ist leer.';
  SVersionsnummerIstLeer = 'Versionsnummer ist leer.';
  SKeyIDInDenMetadatenStimmtNicht = 'Key-ID in den Metadaten stimmt nicht.';
  SUnerwartetePackageID = 'Unerwartete Package-ID.';
  SMetadatenGehoerenNichtZuRustDesk = 'Metadaten gehören nicht zu RustDesk.';
  SUnbekannteMetadatenSchemaVersion = 'Unbekannte Metadaten-Schema-Version.';
  SMetadatendateiEnthaeltKeinJSONOb = 'Metadatendatei enthält kein JSON-Objekt.';
  SED25519SIGNATURUNGUELTIGMetadate = 'ED25519-SIGNATUR UNGÜLTIG. Metadaten werden nicht vertraut.';
  SUngueltigeOderNichtKanonischeBas = 'Ungültige oder nicht-kanonische Base64-Signatur.';
  SDieEd25519SignaturMussExakt64Byt = 'Die Ed25519-Signatur muss exakt 64 Bytes lang sein.';
  SUnbekannteSignaturSchemaVersion = 'Unbekannte Signatur-Schema-Version.';
  SUnbekannteSignaturKeyID = 'Unbekannte Signatur-Key-ID.';
  SNichtUnterstuetzterSignaturalgor = 'Nicht unterstützter Signaturalgorithmus.';
  SFeldFehltOderIstKeineZahl = 'Feld "%s" fehlt oder ist keine Zahl.';
  SFeldFehltOderIstKeinString = 'Feld "%s" fehlt oder ist kein String.';
  SSignaturdateiEnthaeltKeinJSONObj = 'Signaturdatei enthält kein JSON-Objekt.';

const
  SIGNATURE_CONTEXT: AnsiString = 'RustDesk update metadata v1'#10; // do not localize
  TRUSTED_KEY_ID = '2026-ed25519-main'; // do not localize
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
    raise Exception.CreateFmt(SFeldFehltOderIstKeinString, [Name]);
  Result := V.Value;
end;

function RequiredInteger(const Obj: TJSONObject; const Name: string): Integer;
var
  V: TJSONValue;
begin
  V := Obj.GetValue(Name);
  if not (V is TJSONNumber) then
    raise Exception.CreateFmt(SFeldFehltOderIstKeineZahl, [Name]);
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
      raise Exception.Create(SSignaturdateiEnthaeltKeinJSONObj);

    AlgorithmName := RequiredString(TJSONObject(SignatureRoot), 'algorithm'); // do not localize
    KeyID := RequiredString(TJSONObject(SignatureRoot), 'key_id'); // do not localize
    SignatureSchema := RequiredInteger(TJSONObject(SignatureRoot), 'schema_version'); // do not localize
    EncodedSignature := RequiredString(TJSONObject(SignatureRoot), 'signature'); // do not localize
    if AlgorithmName <> 'ed25519' then // do not localize
      raise Exception.Create(SNichtUnterstuetzterSignaturalgor);
    if KeyID <> TRUSTED_KEY_ID then
      raise Exception.Create(SUnbekannteSignaturKeyID);
    if SignatureSchema <> 1 then
      raise Exception.Create(SUnbekannteSignaturSchemaVersion);

    SignatureBytes := TNetEncoding.Base64.DecodeStringToBytes(EncodedSignature);
    if Length(SignatureBytes) <> SizeOf(Sig) then
      raise Exception.Create(SDieEd25519SignaturMussExakt64Byt);
    // Reject non-canonical Base64 encodings.
    if StringReplace(TNetEncoding.Base64.EncodeBytesToString(SignatureBytes),#13#10,'',[rfReplaceAll]) <> EncodedSignature then
      raise Exception.Create(SUngueltigeOderNichtKanonischeBas);
    Move(SignatureBytes[0], Sig[0], SizeOf(Sig));

    ContextBytes := TEncoding.ASCII.GetBytes(string(SIGNATURE_CONTEXT));
    SetLength(SignedBytes, Length(ContextBytes) + Length(MetadataBytes));
    if Length(ContextBytes) > 0 then
      Move(ContextBytes[0], SignedBytes[0], Length(ContextBytes));
    if Length(MetadataBytes) > 0 then
      Move(MetadataBytes[0], SignedBytes[Length(ContextBytes)], Length(MetadataBytes));

    if not Ed25519Verify(TRUSTED_PUBLIC_KEY, Sig, SignedBytes) then
      raise Exception.Create(SED25519SIGNATURUNGUELTIGMetadate);

    // Only now parse and trust the metadata document.
    MetadataJSON := TEncoding.UTF8.GetString(MetadataBytes);
    MetadataRoot := TJSONObject.ParseJSONValue(MetadataJSON);
    if not (MetadataRoot is TJSONObject) then
      raise Exception.Create(SMetadatendateiEnthaeltKeinJSONOb);

    Root := TJSONObject(MetadataRoot);

    if RequiredInteger(Root, 'schema_version') <> 1 then // do not localize
      raise Exception.Create(SUnbekannteMetadatenSchemaVersion);
    if RequiredString(Root, 'app') <> 'rustdesk' then // do not localize
      raise Exception.Create(SMetadatenGehoerenNichtZuRustDesk);
    if RequiredString(Root, 'package_id') <> 'rustdesk' then // do not localize
      raise Exception.Create(SUnerwartetePackageID);
    if RequiredString(Root, 'signature_key_id') <> TRUSTED_KEY_ID then // do not localize
      raise Exception.Create(SKeyIDInDenMetadatenStimmtNicht);

    Version := RequiredString(Root, 'version'); // do not localize
    if Version = '' then
      raise Exception.Create(SVersionsnummerIstLeer);
    if RequiredString(Root, 'release_id') = '' then // do not localize
      raise Exception.Create(SReleaseIDIstLeer);
    if RequiredString(Root, 'published_at') = '' then // do not localize
      raise Exception.Create(SPublished_atIstLeer);

    Artifacts := Root.GetValue('artifacts'); // do not localize
    if not (Artifacts is TJSONArray) then
      raise Exception.Create(SArtifactsFehltOderIstKeinArray);
    ArtifactCount := TJSONArray(Artifacts).Count;
    if ArtifactCount = 0 then
      raise Exception.Create(SKeineUpdateArtefakteVorhanden);

    for I := 0 to ArtifactCount - 1 do
    begin
      ItemValue := TJSONArray(Artifacts).Items[I];
      if not (ItemValue is TJSONObject) then
        raise Exception.CreateFmt(SArtefaktIstKeinJSONObjekt, [I]);
      Item := TJSONObject(ItemValue);
      PlatformName := RequiredString(Item, 'platform'); // do not localize
      Arch := RequiredString(Item, 'arch'); // do not localize
      FormatName := RequiredString(Item, 'format'); // do not localize
      FileName := RequiredString(Item, 'file_name'); // do not localize
      URL := RequiredString(Item, 'url'); // do not localize
      SHA256 := RequiredString(Item, 'sha256'); // do not localize
      SizeValue := Item.GetValue('size'); // do not localize
      if not (SizeValue is TJSONNumber) or (TJSONNumber(SizeValue).AsInt64 <= 0) then
        raise Exception.CreateFmt(SUngueltigeDateigroesseBeiArtefak, [I]);
      Size := TJSONNumber(SizeValue).AsInt64;
      if not IsHexString(SHA256) then
        raise Exception.CreateFmt(SUngueltigerSHA256HashBeiArtefakt, [I]);
      if (FileName = '') or (FileName.Contains('..')) or
         FileName.Contains('/') or FileName.Contains('\') then
        raise Exception.CreateFmt(SUnsichererDateinameBeiArtefakt, [I]);
      if not URL.StartsWith('https://github.com/rustdesk/rustdesk/releases/download/', True) then // do not localize
        raise Exception.CreateFmt(SNichtErlaubteDownloadURLBeiArtef, [I]);
      if not URL.EndsWith('/' + FileName, True) then
        raise Exception.CreateFmt(SURLUndDateinamePassenBeiArtefakt, [I]);
      if not ((PlatformName = 'windows') or (PlatformName = 'macos') or (PlatformName = 'linux')) then // do not localize
        raise Exception.CreateFmt(SUnbekanntePlattformBeiArtefakt, [I]);
      if (Arch = '') or (FormatName = '') then
        raise Exception.CreateFmt(SArchitekturOderFormatFehltBeiArt, [I]);

      SetLength(OutManifest.Artifacts, Length(OutManifest.Artifacts)+1);
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].Arch := Arch;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].FileName := FileName;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].FormatName := FormatName;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].PlatformName := PlatformName;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].SHA256 := SHA256;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].Size := Size;
      OutManifest.Artifacts[Length(OutManifest.Artifacts)-1].URL := URL;
    end;

    OutManifest.App := RequiredString(Root, 'app'); // do not localize
    OutManifest.PackageID := RequiredString(Root, 'package_id'); // do not localize
    OutManifest.PublishedAtUTC := ISO8601ToDate(RequiredString(Root, 'published_at'), True); // do not localize
    OutManifest.ReleaseID := RequiredString(Root, 'release_id') ; // do not localize
    OutManifest.SchemaVersion := RequiredInteger(Root, 'schema_version'); // do not localize
    OutManifest.SignatureKeyID := RequiredString(Root, 'signature_key_id'); // do not localize
    OutManifest.Version := RequiredString(Root, 'version'); // do not localize

    Result := True;
  except
    on E: Exception do
      ErrorText := E.Message;
  end;
  MetadataRoot.Free;
  SignatureRoot.Free;
end;

end.
