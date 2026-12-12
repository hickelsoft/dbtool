unit HS_Fernwartung_Server;

// REDACTED IN OPEN SOURCE RELEASE
// (REPLACED BY DUMMY IMPLEMENTATION)

interface

type
  TRustdeskServer = record
    CustomServer: string;
    PublicKey: string;
  end;

function HS_GetRustDeskServerInfo: TRustdeskServer;

implementation

function HS_GetRustDeskServerInfo: TRustdeskServer;
begin
  // Use public RustDesk servers for OSS release
  result.CustomServer := '';
  result.PublicKey := '';
end;

end.
