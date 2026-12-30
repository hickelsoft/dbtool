unit hl.Utils.SteuerNr;

interface

type
  TSteuernummern = record
    SteuerNr: string;
    UstIdNr: string;
  end;

function IsValidUstId(const UstIdNr: string): Boolean;
function DetectUstId_Deutschland(s: string): string;

function DetectSteuerNr_Deutschland(s: string): string;

function ErkenneSteuerNrUndUstId(SteuerNr, UStId: string): TSteuernummern;

implementation

uses
  SysUtils;

function IsValidUstIdPrefix(const UstIdNr: string): Boolean;
const
  // https://docs.peppol.eu/poacc/billing/3.0/rules/ubl-tc434/BR-CO-09/
  ValidPrefixes =
    '1A AD AE AF AG AI AL AM AO AQ AR AS AT AU AW AX AZ BA BB BD BE BG ' +
    'BH BI BJ BL BM BN BO BQ BR BS BT BV BW BY BZ CA CC CD CF CG CH CI ' +
    'CK CL CM CN CO CR CU CV CW CX CY CZ DE DJ DK DM DO DZ EC EE EG EH ' +
    'EL ER ES ET FI FJ FK FM FO FR GA GB GD GE GF GG GH GI GL GM GN GP ' +
    'GQ GR GS GT GU GW GY HK HM HN HR HT HU ID IE IL IM IN IO IQ IR IS ' +
    'IT JE JM JO JP KE KG KH KI KM KN KP KR KW KY KZ LA LB LC LI LK LR ' +
    'LS LT LU LV LY MA MC MD ME MF MG MH MK ML MM MN MO MP MQ MR MS MT ' +
    'MU MV MW MX MY MZ NA NC NE NF NG NI NL NO NP NR NU NZ OM PA PE PF ' +
    'PG PH PK PL PM PN PR PS PT PW PY QA RE RO RS RU RW SA SB SC SD SE ' +
    'SG SH SI SJ SK SL SM SN SO SR SS ST SV SX SY SZ TC TD TF TG TH TJ ' +
    'TK TL TM TN TO TR TT TV TW TZ UA UG UM US UY UZ VA VC VE VG VI VN ' +
    'VU WF WS XI YE YT ZA ZM ZW';

var
  Prefix: string;
begin
  Result := False;

  if Length(UstIdNr) < 2 then
    Exit;

  Prefix := Copy(UstIdNr, 1, 2);

  Result := Pos(' ' + Prefix + ' ', ' ' + ValidPrefixes + ' ') > 0;
end;

function IsValidUstId(const UstIdNr: string): Boolean;
begin
  result := false;

  if not IsValidUstIdPrefix(UstIdNr) then exit;

  if (UpperCase(Copy(UstIdNr,1,2)) = 'DE') and
     (DetectUstId_Deutschland(UstIdNr) = '') then exit;

  result := true;
end;

function DetectUstId_Deutschland(s: string): string;
var
  i: Integer;
  stmp: string;
  pUstId: Integer;
  pUstId2: Integer;
begin
  s := StringReplace(s, 'de', 'DE', [rfIgnoreCase, rfReplaceAll]);
  s := StringReplace(s, ' ', '', [rfIgnoreCase, rfReplaceAll]);

{$REGION 'Sonderzeichen wegfiltern'}
  for i := 1 to Length(s) do
  begin
    {$IFDEF UNICODE}
    if not CharInSet(s[i], ['0' .. '9', 'A' .. 'Z', 'a' .. 'z', 'Ä', 'ä', 'Ö', 'ö', 'Ü',
      'ü', 'ß']) then
    {$ELSE}
    if not (s[i] in ['0' .. '9', 'A' .. 'Z', 'a' .. 'z', 'Ä', 'ä', 'Ö', 'ö', 'Ü',
      'ü', 'ß']) then
    {$ENDIF}
      s[i] := '~';
  end;
  s := StringReplace(s, '~', '', [rfReplaceAll]);
{$ENDREGION}
{$REGION 'Zahlen erkennen'}
  stmp := StringReplace(s, '@', '|', [rfReplaceAll]);
  for i := 1 to Length(stmp) do
  begin
    {$IFDEF UNICODE}
    if CharInSet(stmp[i], ['0' .. '9']) then
    {$ELSE}
    if stmp[i] in ['0' .. '9'] then
    {$ENDIF}
      stmp[i] := '@';
  end;
{$ENDREGION}
  pUstId := Pos('DE@@@@@@@@@', stmp); // genau richtig (9 Zeichen)
  pUstId2 := Pos('DE@@@@@@@@@@', stmp); // zu lang (10 Zeichen)

  if (pUstId > 0) and (pUstId2 = 0) then
  begin
    result := Copy(s, pUstId);
  end
  else
  begin
    // Nicht erkannt
    result := '';
  end;
end;

function DetectSteuerNr_Deutschland(s: string): string;
var
  i: Integer;
  stmp: string;
  pStNr: Integer;
  pStNr2: Integer;
begin
{$REGION 'Sonderzeichen wegfiltern'}
  for i := 1 to Length(s) do
  begin
    {$IFDEF UNICODE}
    if not CharInSet(s[i], ['0' .. '9', 'A' .. 'Z', 'a' .. 'z', 'Ä', 'ä', 'Ö', 'ö', 'Ü',
      'ü', 'ß']) then
    {$ELSE}
    if not (s[i] in ['0' .. '9', 'A' .. 'Z', 'a' .. 'z', 'Ä', 'ä', 'Ö', 'ö', 'Ü',
      'ü', 'ß']) then
    {$ENDIF}
      s[i] := '~';
  end;
  s := StringReplace(s, '~', '', [rfReplaceAll]);
{$ENDREGION}
{$REGION 'Zahlen erkennen'}
  stmp := StringReplace(s, '@', '|', [rfReplaceAll]);
  for i := 1 to Length(stmp) do
  begin
    {$IFDEF UNICODE}
    if CharInSet(stmp[i], ['0' .. '9']) then
    {$ELSE}
    if stmp[i] in ['0' .. '9'] then
    {$ENDIF}
      stmp[i] := '@';
  end;
{$ENDREGION}
  (*
    gem. https://de.wikipedia.org/wiki/Steuernummer
    Standardschema der Länder immer 10-11 Zahlen lang
    Vereinheitlichtes Bundesschema (12-stellige Steuernummer)
    Vereinheitlichtes Bundesschema zur elektronischen Übermittlung (13-stellige Steuernummer)
  *)
  pStNr := Pos('@@@@@@@@@@', stmp); // richtig (mind. 10 Zeichen)
  pStNr2 := Pos('@@@@@@@@@@@@@@', stmp); // zu lang (14 Zeichen)

  if (pStNr > 0) and (pStNr2 = 0) then
  begin
    result := Copy(s, pStNr);
  end
  else
  begin
    // Nicht erkannt
    result := '';
  end;
end;

function ErkenneSteuerNrUndUstId(SteuerNr, UStId: string): TSteuernummern;
var
  sTmpUstIdInUstId: string;
  sTmpUstIdInStNr: string;
begin
  // Manche Kunden tragen in STEUERNR alles mögliche ein, z.B. "SteuerNr xxx" weil
  // die Formulare keinen Vortext hatten, und sich die Kunden selbst behelfen mussten!!!
  // Wir versuchen das Zeug so gut wie möglich zu filtern!

  sTmpUstIdInUstId := DetectUstId_Deutschland(UStId);
  sTmpUstIdInStNr := DetectUstId_Deutschland(SteuerNr);

{$REGION 'UStId Nummer erkennen'}
  if sTmpUstIdInUstId <> '' then
  begin
    result.UstIdNr := sTmpUstIdInUstId;
  end
  else if sTmpUstIdInStNr <> '' then
  begin
    result.UstIdNr := sTmpUstIdInStNr;
    SteuerNr := '';
    // nicht mehr als SteuerNr verwenden, wenn bereits als UstId verwendet wurde
  end
  else
  begin
    result.UstIdNr := '';
  end;
{$ENDREGION}
  result.SteuerNr := DetectSteuerNr_Deutschland(SteuerNr);
end;

end.
