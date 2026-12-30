unit hl.Datenbank.Utils;

interface

uses
  SysUtils, Classes, Variants, ADODB, DB;

type
  ThlDatenbankUtils = class(TObject)
  public
    class procedure GetPrimaryKeyNames(con: TADOConnection; TableName: string;
      outsl: TStrings);
    class function RemoveSQLComments(const ASQL: string): string;
  end;

  TFieldByNameCacher = class(TObject)
  private
    query: tadoquery;
    MyFieldByNameIndexes: TStringList;
    MyFieldByNameFields: array of TField;
  public
    function MyFieldByName(fieldname: string): TField;
    destructor Destroy; override;
    constructor Create(aquery: tadoquery);
  end;

implementation

{ ThlDatenbankUtils }

class procedure ThlDatenbankUtils.GetPrimaryKeyNames(con: TADOConnection;
  TableName: string; outsl: TStrings);
var
  ds: TADODataSet;
begin
  ds := TADODataSet.Create(nil);
  try
    con.OpenSchema(siPrimaryKeys, Unassigned, EmptyParam, ds);
    while not ds.Eof do
    begin
      if ds.FieldByName('TABLE_NAME').AsWideString = TableName then
      begin
        outsl.Add(ds.FieldByName('COLUMN_NAME').AsWideString);
      end;
      ds.Next;
    end;
    ds.Close;
  finally
    FreeAndNil(ds);
  end;
end;

class function ThlDatenbankUtils.RemoveSQLComments(const ASQL: string): string;
var
  i: Integer;
  State: (stNormal, stString, stLineComment, stBlockComment);
  sCheck: string;
  bDefinition: Boolean;
begin
  Result := '';
  i := 1;
  State := stNormal;
  sCheck := '';
  bDefinition := False;

  while i <= Length(ASQL) do
  begin
    // Once a definition starts, preserve everything
    if bDefinition then
    begin
      Result := Result + Copy(ASQL, i, MaxInt);
      Break;
    end;

    case State of

      stNormal:
        begin
          // SQL-String begins
          if ASQL[i] = '''' then
          begin
            State := stString;
            Result := Result + ASQL[i];
            Inc(i);
          end

          // Line comment: --
          else if (ASQL[i] = '-') and
                  (i < Length(ASQL)) and
                  (ASQL[i + 1] = '-') then
          begin
            State := stLineComment;
            Inc(i, 2);
          end

          // Block comment: /*
          else if (ASQL[i] = '/') and
                  (i < Length(ASQL)) and
                  (ASQL[i + 1] = '*') then
          begin
            State := stBlockComment;
            Inc(i, 2);
          end
          else
          begin
            Result := Result + ASQL[i];

            // Detect definition keywords
            sCheck := sCheck + UpCase(ASQL[i]);

            if (Pos('CREATE PROCEDURE', sCheck) > 0) or
               (Pos('ALTER PROCEDURE', sCheck) > 0) or
               (Pos('CREATE OR ALTER PROCEDURE', sCheck) > 0) or
               (Pos('CREATE TRIGGER', sCheck) > 0) or
               (Pos('ALTER TRIGGER', sCheck) > 0) or
               (Pos('CREATE OR ALTER TRIGGER', sCheck) > 0) or
               (Pos('CREATE VIEW', sCheck) > 0) or
               (Pos('ALTER VIEW', sCheck) > 0) or
               (Pos('CREATE OR ALTER VIEW', sCheck) > 0) then
              bDefinition := True;

            // Keep only the last 30 characters
            if Length(sCheck) > 30 then
              Delete(sCheck, 1, Length(sCheck) - 30);

            Inc(i);
          end;
        end;

      stString:
        begin
          Result := Result + ASQL[i];

          if ASQL[i] = '''' then
          begin
            // Escaped Apostroph: ''
            if (i < Length(ASQL)) and
               (ASQL[i + 1] = '''') then
            begin
              Result := Result + ASQL[i + 1];
              Inc(i, 2);
              Continue;
            end;

            State := stNormal;
          end;

          Inc(i);
        end;

      stLineComment:
        begin
          // Skip comment till line end
          if (ASQL[i] = #10) or (ASQL[i] = #13) then
          begin
            Result := Result + ASQL[i];
            State := stNormal;
          end;

          Inc(i);
        end;

      stBlockComment:
        begin
          // Block comment ends with */
          if (ASQL[i] = '*') and
             (i < Length(ASQL)) and
             (ASQL[i + 1] = '/') then
          begin
            State := stNormal;
            Inc(i, 2);
          end
          else
            Inc(i);
        end;

    end;
  end;
end;

{ TFieldByNameCacher }

constructor TFieldByNameCacher.Create(aquery: tadoquery);
begin
  inherited Create;
  MyFieldByNameIndexes := TStringList.Create;
  query := aquery;
end;

destructor TFieldByNameCacher.Destroy;
begin
  FreeAndNil(MyFieldByNameIndexes);
  inherited;
end;

function TFieldByNameCacher.MyFieldByName(fieldname: string): TField;
var
  io, len: integer;
begin
  io := MyFieldByNameIndexes.IndexOf(fieldname);
  if io = -1 then
  begin
    result := query.FieldByName(fieldname);

    len := Length(MyFieldByNameFields);
    SetLength(MyFieldByNameFields, len + 1);
    MyFieldByNameFields[len] := result;

    MyFieldByNameIndexes.Add(fieldname);
  end
  else
  begin
    result := MyFieldByNameFields[io];
  end;
end;

end.
