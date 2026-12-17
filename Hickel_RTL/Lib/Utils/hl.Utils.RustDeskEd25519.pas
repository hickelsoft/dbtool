unit hl.Utils.RustDeskEd25519;

// Compact Ed25519 verifier adapted from the public-domain TweetNaCl
// implementation (Bernstein et al.). SHA-512 is provided by Windows CNG.
// This unit is for signature verification only; it contains no signing code.

interface

uses
  System.SysUtils;

type
  TEd25519Bytes32 = array[0..31] of Byte;
  TEd25519Bytes64 = array[0..63] of Byte;

function Ed25519Verify(const PublicKey: TEd25519Bytes32;
  const Signature: TEd25519Bytes64; const Message: TBytes): Boolean;

implementation

uses
  Winapi.Windows;

type
  TGF = array[0..15] of Int64;
  TPoint = array[0..3] of TGF;
  TScalar32 = array[0..31] of Byte;
  TScalar64 = array[0..63] of Int64;

const
  GF0: TGF = (0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);
  GF1: TGF = (1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);
  D: TGF = ($78a3,$1359,$4dca,$75eb,$d8ab,$4141,$0a4d,$0070,
           $e898,$7779,$4079,$8cc7,$fe73,$2b6f,$6cee,$5203);
  D2: TGF = ($f159,$26b2,$9b94,$ebd6,$b156,$8283,$149a,$00e0,
            $d130,$eef3,$80f2,$198e,$fce7,$56df,$d9dc,$2406);
  X: TGF = ($d51a,$8f25,$2d60,$c956,$a7b2,$9525,$c760,$692c,
            $dc5c,$fdd6,$e231,$c0a4,$53fe,$cd6e,$36d3,$2169);
  Y: TGF = ($6658,$6666,$6666,$6666,$6666,$6666,$6666,$6666,
            $6666,$6666,$6666,$6666,$6666,$6666,$6666,$6666);
  I: TGF = ($a0b0,$4a0e,$1b27,$c4ee,$e478,$ad2f,$1806,$2f43,
            $d7a7,$3dfb,$0099,$2b4d,$df0b,$4fc1,$2480,$2b83);
  L: TScalar32 = ($ed,$d3,$f5,$5c,$1a,$63,$12,$58,$d6,$9c,$f7,$a2,
                  $de,$f9,$de,$14,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,$10);

const
  STATUS_SUCCESS = 0;
  BCRYPT_OBJECT_LENGTH = 'ObjectLength';
  BCRYPT_SHA512_ALGORITHM = 'SHA512';

type
  BCRYPT_HANDLE = Pointer;

function BCryptOpenAlgorithmProvider(out phAlgorithm: BCRYPT_HANDLE;
  pszAlgId, pszImplementation: PWideChar; dwFlags: ULONG): LongInt; stdcall;
  external 'bcrypt.dll';
function BCryptGetProperty(hObject: BCRYPT_HANDLE; pszProperty: PWideChar;
  pbOutput: PByte; cbOutput: ULONG; out pcbResult: ULONG;
  dwFlags: ULONG): LongInt; stdcall; external 'bcrypt.dll';
function BCryptCreateHash(hAlgorithm: BCRYPT_HANDLE; out phHash: BCRYPT_HANDLE;
  pbHashObject: PByte; cbHashObject: ULONG; pbSecret: PByte;
  cbSecret, dwFlags: ULONG): LongInt; stdcall; external 'bcrypt.dll';
function BCryptHashData(hHash: BCRYPT_HANDLE; pbInput: PByte;
  cbInput, dwFlags: ULONG): LongInt; stdcall; external 'bcrypt.dll';
function BCryptFinishHash(hHash: BCRYPT_HANDLE; pbOutput: PByte;
  cbOutput, dwFlags: ULONG): LongInt; stdcall; external 'bcrypt.dll';
function BCryptDestroyHash(hHash: BCRYPT_HANDLE): LongInt; stdcall;
  external 'bcrypt.dll';
function BCryptCloseAlgorithmProvider(hAlgorithm: BCRYPT_HANDLE;
  dwFlags: ULONG): LongInt; stdcall; external 'bcrypt.dll';

function ASR64(const V: Int64; const Bits: Integer): Int64; inline;
var
  Divisor: Int64;
begin
  Divisor := Int64(1) shl Bits;
  if V >= 0 then
    Result := V div Divisor
  else
    Result := - ((-V + Divisor - 1) div Divisor);
end;

procedure SetGF(var R: TGF; const A: TGF); inline;
begin
  R := A;
end;

procedure Car25519(var O: TGF);
var
  I: Integer;
  C: Int64;
begin
  for I := 0 to 15 do
  begin
    O[I] := O[I] + (Int64(1) shl 16);
    C := ASR64(O[I], 16);
    if I < 15 then
      O[I + 1] := O[I + 1] + C - 1
    else
      O[0] := O[0] + C - 1 + 37 * (C - 1);
    O[I] := O[I] - (C shl 16);
  end;
end;

procedure Select25519(var P, Q: TGF; B: Integer);
var
  I: Integer;
  T, Mask: Int64;
begin
  Mask := -Int64(B and 1);
  for I := 0 to 15 do
  begin
    T := Mask and (P[I] xor Q[I]);
    P[I] := P[I] xor T;
    Q[I] := Q[I] xor T;
  end;
end;

procedure Pack25519(out O: TEd25519Bytes32; const N: TGF);
var
  I, J, B: Integer;
  M, T: TGF;
begin
  T := N;
  Car25519(T);
  Car25519(T);
  Car25519(T);
  for J := 0 to 1 do
  begin
    M[0] := T[0] - $ffed;
    for I := 1 to 14 do
    begin
      M[I] := T[I] - $ffff - (ASR64(M[I - 1], 16) and 1);
      M[I - 1] := M[I - 1] and $ffff;
    end;
    M[15] := T[15] - $7fff - (ASR64(M[14], 16) and 1);
    B := Integer(ASR64(M[15], 16) and 1);
    M[14] := M[14] and $ffff;
    Select25519(T, M, 1 - B);
  end;
  for I := 0 to 15 do
  begin
    O[2 * I] := Byte(T[I] and $ff);
    O[2 * I + 1] := Byte((T[I] shr 8) and $ff);
  end;
end;

function Bytes32Equal(const A, B: TEd25519Bytes32): Boolean;
var
  I: Integer;
  Diff: Byte;
begin
  Diff := 0;
  for I := 0 to 31 do
    Diff := Diff or (A[I] xor B[I]);
  Result := Diff = 0;
end;

function FieldEqual(const A, B: TGF): Boolean;
var
  PA, PB: TEd25519Bytes32;
begin
  Pack25519(PA, A);
  Pack25519(PB, B);
  Result := Bytes32Equal(PA, PB);
end;

procedure Unpack25519(var O: TGF; const N: TEd25519Bytes32);
var
  I: Integer;
begin
  for I := 0 to 15 do
    O[I] := N[2 * I] + (Int64(N[2 * I + 1]) shl 8);
  O[15] := O[15] and $7fff;
end;

procedure A25519(var O: TGF; const A, B: TGF); inline;
var I: Integer;
begin
  for I := 0 to 15 do O[I] := A[I] + B[I];
end;

procedure Z25519(var O: TGF; const A, B: TGF); inline;
var I: Integer;
begin
  for I := 0 to 15 do O[I] := A[I] - B[I];
end;

procedure M25519(var O: TGF; const A, B: TGF);
var
  I, J: Integer;
  T: array[0..30] of Int64;
begin
  FillChar(T, SizeOf(T), 0);
  for I := 0 to 15 do
    for J := 0 to 15 do
      T[I + J] := T[I + J] + A[I] * B[J];
  for I := 0 to 14 do
    T[I] := T[I] + 38 * T[I + 16];
  for I := 0 to 15 do O[I] := T[I];
  Car25519(O);
  Car25519(O);
end;

procedure S25519(var O: TGF; const A: TGF); inline;
begin
  M25519(O, A, A);
end;

procedure Inv25519(var O: TGF; const A: TGF);
var
  C: TGF;
  N: Integer;
begin
  C := A;
  for N := 253 downto 0 do
  begin
    S25519(C, C);
    if (N <> 2) and (N <> 4) then M25519(C, C, A);
  end;
  O := C;
end;

procedure Pow2523(var O: TGF; const A: TGF);
var
  C: TGF;
  N: Integer;
begin
  C := A;
  for N := 250 downto 0 do
  begin
    S25519(C, C);
    if N <> 1 then M25519(C, C, A);
  end;
  O := C;
end;

function Par25519(const A: TGF): Byte;
var B: TEd25519Bytes32;
begin
  Pack25519(B, A);
  Result := B[0] and 1;
end;

procedure PointAdd(var P: TPoint; const Q: TPoint);
var
  A, B, C, Dd, E, F, G, H, T: TGF;
begin
  Z25519(A, P[1], P[0]);
  Z25519(T, Q[1], Q[0]);
  M25519(A, A, T);
  A25519(B, P[0], P[1]);
  A25519(T, Q[0], Q[1]);
  M25519(B, B, T);
  M25519(C, P[3], Q[3]);
  M25519(C, C, D2);
  M25519(Dd, P[2], Q[2]);
  A25519(Dd, Dd, Dd);
  Z25519(E, B, A);
  Z25519(F, Dd, C);
  A25519(G, Dd, C);
  A25519(H, B, A);
  M25519(P[0], E, F);
  M25519(P[1], H, G);
  M25519(P[2], G, F);
  M25519(P[3], E, H);
end;

procedure PointSwap(var P, Q: TPoint; B: Integer);
var I: Integer;
begin
  for I := 0 to 3 do Select25519(P[I], Q[I], B);
end;

procedure PointPack(out R: TEd25519Bytes32; const P: TPoint);
var
  TX, TY, ZI: TGF;
begin
  Inv25519(ZI, P[2]);
  M25519(TX, P[0], ZI);
  M25519(TY, P[1], ZI);
  Pack25519(R, TY);
  R[31] := R[31] xor (Par25519(TX) shl 7);
end;

procedure PointScalarMult(var P, Q: TPoint; const S: TScalar32);
var
  I, B: Integer;
begin
  SetGF(P[0], GF0);
  SetGF(P[1], GF1);
  SetGF(P[2], GF1);
  SetGF(P[3], GF0);
  for I := 255 downto 0 do
  begin
    B := (S[I shr 3] shr (I and 7)) and 1;
    PointSwap(P, Q, B);
    PointAdd(Q, P);
    PointAdd(P, P);
    PointSwap(P, Q, B);
  end;
end;

procedure PointScalarBase(var P: TPoint; const S: TScalar32);
var
  Q: TPoint;
begin
  SetGF(Q[0], X);
  SetGF(Q[1], Y);
  SetGF(Q[2], GF1);
  M25519(Q[3], X, Y);
  PointScalarMult(P, Q, S);
end;

function UnpackNeg(var R: TPoint; const Enc: TEd25519Bytes32): Boolean;
var
  T, Chk, Num, Den, Den2, Den4, Den6: TGF;
begin
  SetGF(R[2], GF1);
  Unpack25519(R[1], Enc);
  S25519(Num, R[1]);
  M25519(Den, Num, D);
  Z25519(Num, Num, R[2]);
  A25519(Den, R[2], Den);
  S25519(Den2, Den);
  S25519(Den4, Den2);
  M25519(Den6, Den4, Den2);
  M25519(T, Den6, Num);
  M25519(T, T, Den);
  Pow2523(T, T);
  M25519(T, T, Num);
  M25519(T, T, Den);
  M25519(T, T, Den);
  M25519(R[0], T, Den);
  S25519(Chk, R[0]);
  M25519(Chk, Chk, Den);
  if not FieldEqual(Chk, Num) then M25519(R[0], R[0], I);
  S25519(Chk, R[0]);
  M25519(Chk, Chk, Den);
  if not FieldEqual(Chk, Num) then Exit(False);
  if Par25519(R[0]) = (Enc[31] shr 7) then Z25519(R[0], GF0, R[0]);
  M25519(R[3], R[0], R[1]);
  Result := True;
end;

function IsValidPrimeOrderPoint(const Enc: TEd25519Bytes32): Boolean;
var
  YField: TGF;
  CanonicalY: TEd25519Bytes32;
  Q, P: TPoint;
  Identity: TEd25519Bytes32;
begin
  Result := False;
  // The y-coordinate must be the canonical encoding in [0, 2^255-20].
  CanonicalY := Enc;
  CanonicalY[31] := CanonicalY[31] and $7f;
  Unpack25519(YField, CanonicalY);
  Pack25519(Identity, YField);
  if not Bytes32Equal(Identity, CanonicalY) then Exit;
  if not UnpackNeg(Q, Enc) then Exit;
  // Reject the identity point and all points outside the prime-order subgroup.
  FillChar(Identity, SizeOf(Identity), 0);
  Identity[0] := 1;
  if Bytes32Equal(Enc, Identity) then Exit;
  if ((Enc[31] and $80) <> 0) and FieldEqual(Q[0], GF0) then Exit;
  P := Q;
  PointScalarMult(P, Q, L);
  PointPack(CanonicalY, P);
  if not Bytes32Equal(CanonicalY, Identity) then Exit;
  Result := True;
end;

function IsCanonicalScalar(const S: TScalar32): Boolean;
var
  I: Integer;
begin
  for I := 31 downto 0 do
  begin
    if S[I] < L[I] then Exit(True);
    if S[I] > L[I] then Exit(False);
  end;
  Result := False; // S must be strictly less than L
end;

function Sha512CNG(const Data: TBytes; out Digest: TEd25519Bytes64): Boolean;
var
  Alg, Hash: BCRYPT_HANDLE;
  ObjectLength, Returned: ULONG;
  HashObject: TBytes;
  Status: LongInt;
begin
  Result := False;
  Alg := nil;
  Hash := nil;
  HashObject := nil;
  FillChar(Digest, SizeOf(Digest), 0);
  Status := BCryptOpenAlgorithmProvider(Alg, PWideChar(BCRYPT_SHA512_ALGORITHM), nil, 0);
  if Status < 0 then Exit;
  try
    ObjectLength := 0;
    Returned := 0;
    Status := BCryptGetProperty(Alg, PWideChar(BCRYPT_OBJECT_LENGTH),
      @ObjectLength, SizeOf(ObjectLength), Returned, 0);
    if Status < 0 then Exit;
    SetLength(HashObject, ObjectLength);
    Status := BCryptCreateHash(Alg, Hash, @HashObject[0], ObjectLength, nil, 0, 0);
    if Status < 0 then Exit;
    try
      if Length(Data) > 0 then
      begin
        Status := BCryptHashData(Hash, @Data[0], ULONG(Length(Data)), 0);
        if Status < 0 then Exit;
      end;
      Status := BCryptFinishHash(Hash, @Digest[0], SizeOf(Digest), 0);
      Result := Status >= 0;
    finally
      BCryptDestroyHash(Hash);
    end;
  finally
    BCryptCloseAlgorithmProvider(Alg, 0);
  end;
end;

procedure ModL(out R: TScalar32; var XValue: TScalar64);
var
  Carry, I, J: Int64;
begin
  for I := 63 downto 32 do
  begin
    Carry := 0;
    J := I - 32;
    while J < I - 12 do
    begin
      XValue[J] := XValue[J] + Carry - 16 * XValue[I] * L[J - (I - 32)];
      Carry := ASR64(XValue[J] + 128, 8);
      XValue[J] := XValue[J] - (Carry shl 8);
      Inc(J);
    end;
    XValue[J] := XValue[J] + Carry;
    XValue[I] := 0;
  end;
  Carry := 0;
  for J := 0 to 31 do
  begin
    XValue[J] := XValue[J] + Carry - ASR64(XValue[31], 4) * L[J];
    Carry := ASR64(XValue[J], 8);
    XValue[J] := XValue[J] and 255;
  end;
  for J := 0 to 31 do
    XValue[J] := XValue[J] - Carry * L[J];
  for I := 0 to 31 do
  begin
    XValue[I + 1] := XValue[I + 1] + ASR64(XValue[I], 8);
    R[I] := Byte(XValue[I] and 255);
  end;
end;

procedure ReduceHash(const H: TEd25519Bytes64; out Reduced: TScalar32);
var
  XV: TScalar64;
  I: Integer;
begin
  for I := 0 to 63 do XV[I] := H[I];
  ModL(Reduced, XV);
end;

function Ed25519Verify(const PublicKey: TEd25519Bytes32;
  const Signature: TEd25519Bytes64; const Message: TBytes): Boolean;
var
  REncoded: TEd25519Bytes32;
  SScalar: TScalar32;
  HashInput: TBytes;
  Digest: TEd25519Bytes64;
  HScalar: TScalar32;
  P, Q: TPoint;
  ComputedR: TEd25519Bytes32;
begin
  Result := False;
  Move(Signature[0], REncoded[0], 32);
  Move(Signature[32], SScalar[0], 32);
  if not IsCanonicalScalar(SScalar) then Exit;
  if not IsValidPrimeOrderPoint(PublicKey) then Exit;
  if not IsValidPrimeOrderPoint(REncoded) then Exit;
  if not UnpackNeg(Q, PublicKey) then Exit;

  // RFC 8032: H(R || A || M), reduced modulo L.
  SetLength(HashInput, 64 + Length(Message));
  Move(REncoded[0], HashInput[0], 32);
  Move(PublicKey[0], HashInput[32], 32);
  if Length(Message) > 0 then
    Move(Message[0], HashInput[64], Length(Message));
  if not Sha512CNG(HashInput, Digest) then Exit;
  ReduceHash(Digest, HScalar);

  // Check [S]B - [H(R||A||M)]A == R.
  PointScalarMult(P, Q, HScalar);
  PointScalarBase(Q, SScalar);
  PointAdd(P, Q);
  PointPack(ComputedR, P);
  Result := Bytes32Equal(ComputedR, REncoded);
end;

end.
