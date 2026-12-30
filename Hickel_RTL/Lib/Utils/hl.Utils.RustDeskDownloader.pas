unit hl.Utils.RustDeskDownloader;

interface

uses
  ProgrDlg,
  hl.Utils,
  hl.Utils.Web,
  WinApi.Windows,
  System.IOUtils,
  System.SysUtils,
  hl.Utils.RustDeskMetadataVerifier;

function Verify_RustDeskDownload(const MetadataFile, SignatureFile, TargetFile: string): boolean;
procedure Safe_RustDeskDownload(const MetadataFile, SignatureFile, TargetFile: string; pgd: TProgressDlg=nil);

implementation

resourcestring
  SNoFittingPlatformFormatForWinFou = 'Kein passendes RustDesk Artefakt für %d-Bit Windows in Metadaten-Datei gefunden';
  SSHA256Mismatch = 'Heruntergeladene SHA256-Prüfsumme passt nicht zu Metadaten Datei';
  SFilesizeMismatch = 'Heruntergeladene RustDesk-Dateigröße passt nicht zu Metadaten Datei';
  SSignatureMetadataError = 'RustDesk Signatur/Metadaten Fehler: %s';

function Verify_RustDeskDownload(const MetadataFile, SignatureFile, TargetFile: string): boolean;
var
  Manifest: TRustDeskMetadata;
  ErrorText: string;
  i: integer;
  sha256target: string;
  sizetarget: Int64;
begin
  result := false;

  if not VerifyRustDeskMetadataFiles(MetadataFile, SignatureFile, Manifest, ErrorText) then
  begin
    exit(false);
  end;

  sizetarget := TFile.GetSize(TargetFile);
  sha256target := GetFileSHA256(TargetFile);

  for i := 0 to Length(Manifest.Artifacts)-1 do
  begin
    if (sizetarget   = Manifest.Artifacts[i].Size) and
       (sha256target = Manifest.Artifacts[i].SHA256) then
    begin
      exit(true);
    end;
  end;
end;

procedure Safe_RustDeskDownload(const MetadataFile, SignatureFile, TargetFile: string; pgd: TProgressDlg=nil);
var
  ErrorText: string;
  Manifest: TRustDeskMetadata;
  i: integer;
  wantBits: integer;
begin
  if not VerifyRustDeskMetadataFiles(MetadataFile, SignatureFile, Manifest, ErrorText) then
    raise Exception.CreateFmt(SSignatureMetadataError, [ErrorText]);

  wantBits := WindowsBits;

  for i := 0 to Length(Manifest.Artifacts)-1 do
  begin
    if (
         (wantBits = 32) and
         (Manifest.Artifacts[i].PlatformName = 'windows') and // do not localize
         (Manifest.Artifacts[i].FormatName = 'exe') and // do not localize
         (Manifest.Artifacts[i].Arch = 'x86') // do not localize
       ) or (
         (wantBits = 64) and
         (Manifest.Artifacts[i].PlatformName = 'windows') and // do not localize
         (Manifest.Artifacts[i].FormatName = 'exe') and // do not localize
         (Manifest.Artifacts[i].Arch = 'x86_64') // do not localize
       ) then
    begin
      DownloadFile(Manifest.Artifacts[i].URL, TargetFile, pgd);

      if TFile.GetSize(TargetFile) <> Manifest.Artifacts[i].Size then
      begin
        DeleteFile(PChar(TargetFile));
        raise Exception.Create(SFilesizeMismatch);
      end;
      if GetFileSHA256(TargetFile) <> Manifest.Artifacts[i].SHA256 then
      begin
        DeleteFile(PChar(TargetFile));
        raise Exception.Create(SSHA256Mismatch);
      end;

      Exit;
    end;
  end;

  raise Exception.CreateFmt(SNoFittingPlatformFormatForWinFou, [wantBits]);
end;

end.
