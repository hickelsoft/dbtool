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
begin
  if not VerifyRustDeskMetadataFiles(MetadataFile, SignatureFile, Manifest, ErrorText) then
    raise Exception.CreateFmt('Signature/Metadata Error: %s', [ErrorText]);

  for i := 0 to Length(Manifest.Artifacts)-1 do
  begin
    if (
         (WindowsBits = 32) and
         (Manifest.Artifacts[i].PlatformName = 'windows') and
         (Manifest.Artifacts[i].FormatName = 'exe') and
         (Manifest.Artifacts[i].Arch = 'x86')
       ) or (
         (WindowsBits = 64) and
         (Manifest.Artifacts[i].PlatformName = 'windows') and
         (Manifest.Artifacts[i].FormatName = 'exe') and
         (Manifest.Artifacts[i].Arch = 'x86_64')
       ) then
    begin
      DownloadFile(Manifest.Artifacts[i].URL, TargetFile, pgd);

      if TFile.GetSize(TargetFile) <> Manifest.Artifacts[i].Size then
        raise Exception.Create('Filesize mismatch');
      if GetFileSHA256(TargetFile) <> Manifest.Artifacts[i].SHA256 then
        raise Exception.Create('SHA256 mismatch');
    end;
  end;
end;

end.
