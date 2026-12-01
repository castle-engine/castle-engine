{
  Copyright 2026-2026 Michalis Kamburelis.

  This file is part of "Castle Game Engine".

  "Castle Game Engine" is free software; see the file COPYING.md,
  included in this distribution, for details about the copyright.

  "Castle Game Engine" is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  ----------------------------------------------------------------------------
}

{ Test CastleInternalZStream unit. }
unit TestCastleInternalZStream;

{$I ../../../src/common_includes/castleconf.inc}

interface

uses
  Classes, SysUtils, CastleTester;

type
  TTestCastleInternalZStream = class(TCastleTestCase)
  published
    { Read gzip-compressed data. }
    procedure TestReadGzip;
    { Read data that is not compressed, it should be just passed through. }
    procedure TestReadUncompressed;
    { Write gzip-compressed data, and read it back. }
    procedure TestWriteGzip;
  end;

implementation

uses CastleInternalZStream, CastleClassUtils, CastleDownload, CastleFilesUtils;

const
  { Gzip header (magic number) at the beginning of gzip-compressed data,
    see https://datatracker.ietf.org/doc/html/rfc1952 . }
  GzipMagic: array [0..1] of Byte = ($1F, $8B);

type
  { Stream that only allows to read forward (and passes-through ASource data).

    It doesn't allow any real seeking (it only allows to query the current
    position, and "seek" to the current position, which is a no-op).
    This simulates a stream from the network or Android assets,
    which are limited in this way.

    Owns the wrapped stream if AOwnsSource. }
  TForwardOnlyStream = class(TStream)
  strict private
    FSource: TStream;
    FOwnsSource: Boolean;
    FPosition: Int64;
  public
    constructor Create(const ASource: TStream; const AOwnsSource: Boolean);
    destructor Destroy; override;
    function Read(var Buffer; Count: Longint): Longint; override;
    function Write(const Buffer; Count: Longint): Longint; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

constructor TForwardOnlyStream.Create(const ASource: TStream; const AOwnsSource: Boolean);
begin
  inherited Create;
  FSource := ASource;
  FOwnsSource := AOwnsSource;
end;

destructor TForwardOnlyStream.Destroy;
begin
  if FOwnsSource then
    FreeAndNil(FSource);
  inherited;
end;

function TForwardOnlyStream.Read(var Buffer; Count: Longint): Longint;
begin
  Result := FSource.Read(Buffer, Count);
  Inc(FPosition, Result);
end;

function TForwardOnlyStream.Write(const Buffer; Count: Longint): Longint;
begin
  raise EStreamError.Create('TForwardOnlyStream is read-only');
  Result := 0; // just to get rid of warning
end;

function TForwardOnlyStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  if ( (Origin = soCurrent) and (Offset = 0) ) or
     ( (Origin = soBeginning) and (Offset = FPosition) ) then
    Result := FPosition
  else
    raise EStreamError.Create('TForwardOnlyStream does not support seeking');
end;

{ Helper globals ------------------------------------------------------------- }

{ Read the whole Source through TGZipStreamDecompress, return the contents.
  Frees the Source if OwnsSource. }
function ReadDecompressed(const Source: TStream; const OwnsSource: Boolean): Utf8String;
var
  Gz: TGZipStreamDecompress;
begin
  Gz := TGZipStreamDecompress.Create(Source, OwnsSource);
  try
    Result := ReadGrowingStreamToString(Gz);
  finally FreeAndNil(Gz) end;
end;

{ Read file using soGzip (decompression should then be done inside Download). }
function FileToStringGunzip(const Url: String): Utf8String;
var
  Stream: TStream;
begin
  Stream := Download(Url, [soGzip]);
  try
    Result := ReadGrowingStreamToString(Stream);
  finally FreeAndNil(Stream) end;
end;

{ TTestCastleInternalZStream ------------------------------------------------- }

procedure TTestCastleInternalZStream.TestReadGzip;
const
  CompressedUrl = 'castle-data:/gzipped_x3d/sphere.x3dv.gz';
var
  Expected: Utf8String;
begin
  Expected := FileToString('castle-data:/gzipped_x3d/sphere.x3dv');
  AssertTrue(Copy(Expected, 1, 4) = '#X3D');

  // make sure we test something meaningful: input is really compressed
  AssertTrue(FileToString(CompressedUrl) <> Expected);

  AssertEquals(Expected, ReadDecompressed(Download(CompressedUrl), true));

  { Make sure decompression works even with TForwardOnlyStream }
  AssertEquals(Expected, ReadDecompressed(
    TForwardOnlyStream.Create(Download(CompressedUrl), true), true));

  { Test Download flag }
  AssertEquals(Expected, FileToStringGunzip(CompressedUrl));
end;

procedure TTestCastleInternalZStream.TestReadUncompressed;

  { Pass the Data through TGZipStreamDecompress, return the result. }
  function PassThrough(const Data: Utf8String; const ForwardOnly: Boolean): Utf8String;
  var
    Source: TStream;
  begin
    Source := MemoryStreamLoadFromString(Data);
    if ForwardOnly then
      Source := TForwardOnlyStream.Create(Source, true);
    Result := ReadDecompressed(Source, true);
  end;

const
  PlainUrl = 'castle-data:/gzipped_x3d/sphere.x3dv';
var
  Expected, FirstMagicByte: Utf8String;
  ForwardOnly: Boolean;
begin
  FirstMagicByte := Utf8String(Chr(GzipMagic[0]));

  Expected := FileToString(PlainUrl);
  AssertTrue(Copy(Expected, 1, 4) = '#X3D');

  { Similar calls as TTestCastleInternalZStream.TestReadGzip,
    but now to make sure they do pass-through. }
  AssertEquals(Expected, ReadDecompressed(Download(PlainUrl), true));
  AssertEquals(Expected, ReadDecompressed(
    TForwardOnlyStream.Create(Download(PlainUrl), true), true));
  AssertEquals(Expected, FileToStringGunzip(PlainUrl));

  { Test also very short data (shorter than, or equal to, the gzip magic number)
    and data that starts with the 1st byte of gzip magic number. }
  for ForwardOnly := false to true do
  begin
    AssertEquals('', PassThrough('', ForwardOnly));
    AssertEquals('a', PassThrough('a', ForwardOnly));
    AssertEquals('ab', PassThrough('ab', ForwardOnly));
    AssertEquals('abc', PassThrough('abc', ForwardOnly));
    AssertEquals(FirstMagicByte, PassThrough(FirstMagicByte, ForwardOnly));
    AssertEquals(FirstMagicByte + 'abc', PassThrough(FirstMagicByte + 'abc', ForwardOnly));
  end;
end;

procedure TTestCastleInternalZStream.TestWriteGzip;

  function MakeTestData: Utf8String;
  var
    I: Integer;
  begin
    Result := '';
    for I := 1 to 1000 do
      Result := Result + 'Line ' + Utf8String(IntToStr(I)) + ': Some text that compresses well.' + #10;
  end;

var
  Original: Utf8String;
  Compressed: TMemoryStream;
  Gz: TGZipStreamCompress;
  Header: array [0..1] of Byte;
begin
  Original := MakeTestData;

  Compressed := TMemoryStream.Create;
  try
    // not owning the Compressed stream, so it stays valid after Gz is freed
    Gz := TGZipStreamCompress.Create(Compressed, false);
    try
      Gz.WriteBuffer(Original[1], Length(Original));
    finally FreeAndNil(Gz) end;

    // compressed data should be smaller, and start with gzip magic number
    AssertTrue(Compressed.Size > 0);
    AssertTrue(Compressed.Size < Length(Original));
    Compressed.Position := 0;
    Compressed.ReadBuffer(Header, SizeOf(Header));
    AssertEquals(GzipMagic[0], Header[0]);
    AssertEquals(GzipMagic[1], Header[1]);

    // read it back
    Compressed.Position := 0;
    AssertEquals(Original, ReadDecompressed(Compressed, false));

    // read it back through a forward-only stream
    Compressed.Position := 0;
    AssertEquals(Original, ReadDecompressed(
      TForwardOnlyStream.Create(Compressed, false), true));
  finally FreeAndNil(Compressed) end;
end;

initialization
  RegisterTest(TTestCastleInternalZStream);
end.
