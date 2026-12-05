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

{ Compress / decompress gzip data from arbitrary TStream.

  This defines, for all compilers, 2 classes:

  - TGZipStreamDecompress
  - TGZipStreamCompress

  that can be called with a constructor taking a TStream,
  and will read / write from the given TStream adding gzip compression /
  decompression respectively.
  They both can "take over" the ownership of the given TStream, so they can free
  it when they are destroyed.

  With FPC, we rely on ZStream (plus CastleInternalCompatZStream
  for FPC 3.2.0 and 3.2.2; FPC >= 3.2.4 have already ZStream with all we need).
  This gives us TGZipDecompressionStream / TGZipCompressionStream.

  With Delphi, we rely on Zlib unit.
  It has TCompressionStream and TDecompressionStream for handling gzip
  compression and decompression (they just need magic numbers to be
  passed to the constructor to activate gzip mode). }
unit CastleInternalZStream;

{$I castleconf.inc}

interface

uses Sysutils, Classes,
  {$ifdef FPC} ZStream, CastleInternalCompatZStream {$else} Zlib {$endif};

type
  EZlibError =
    {$ifdef FPC}
    ZStream.EZlibError
    {$else}
    Zlib.EZlibError
    {$endif};

  { Read gzip-compressed data from a TStream.
    Optionally (depending on AOwnsSource constructor parameter)
    takes ownership of the stream.
    Tolerates streams that do not have gzip header: it will just pass
    the data through. }
  TGZipStreamDecompress = class(TStream)
  strict private
    FGzipped: Boolean;
    FSourceWrapper: TStream;
    FDecompressStream: TStream;
    FSource: TStream;
    FOwnsSource: Boolean;
    FSomethingRead: Boolean;
  public
    constructor Create(const AStream: TStream; const AOwnsSource: Boolean);
    destructor Destroy; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

  { Write gzip-compressed data to a TStream.
    Optionally (depending on AOwnsSource constructor parameter)
    takes ownership of the stream. }
  TGZipStreamCompress = class(
    {$ifdef FPC} TGZipCompressionStream {$else} TCompressionStream {$endif})
  strict private
    FStream: TStream;
    FOwnsStream: Boolean;
  public
    constructor Create(const AStream: TStream; const AOwnsStream: Boolean);
    destructor Destroy; override;
  end;

implementation

uses Math,
  CastleClassUtils;

{ TStreamWithPrefix ---------------------------------------------------------- }

type
  { Read content from a TStream, with a twist:
    we assume some content from TStream was already read into a prefix array,
    and we want to return that prefix first before reading the rest of the stream. }
  TStreamWithPrefix = class(TStream)
  strict private
    FSource: TStream;
    FPrefix: array [0..1] of Byte;
    FPrefixSize: Cardinal;
    FPrefixPos: Cardinal;
  public
    constructor Create(const ASource: TStream; const APrefix: array of Byte; const APrefixSize: Cardinal);
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
    function Read(var Buffer; Count: Longint): Longint; override;
  end;

constructor TStreamWithPrefix.Create(const ASource: TStream;
  const APrefix: array of Byte; const APrefixSize: Cardinal);
begin
  inherited Create;
  FSource := ASource;
  FPrefixSize := APrefixSize;
  FPrefixPos := 0;
  Move(APrefix[0], FPrefix[0], APrefixSize);
end;

function TStreamWithPrefix.Read(var Buffer; Count: Longint): Longint;
begin
  if FPrefixPos < FPrefixSize then
  begin
    { We didn't yet read entire prefix, return it first. }
    Result := Min(Cardinal(Count), FPrefixSize - FPrefixPos);
    Move(FPrefix[FPrefixPos], Buffer, Result);
    Inc(FPrefixPos, Result);
  end else
    { Prefix was already read, so we just read from the underlying stream. }
    Result := FSource.Read(Buffer, Count);
end;

function TStreamWithPrefix.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
var
  CurrentPos: Int64;
begin
  if FPrefixPos < FPrefixSize then
  begin
    { We didn't yet read entire prefix.
      Special subset of seeking is available,
      when we don't really need to do anything. }

    { Calculate current position, when we're within the prefix.
      Note: "CurrentPos := FPrefixPos" would be simpler, but would break
      if TGZipStreamDecompress received FSource that was already halfway read,
      and then our "prefix" is actually not at the beginning of FSource. }

    CurrentPos := FSource.Position - (FPrefixSize - FPrefixPos);
    if ( (Origin = soCurrent) and (Offset = 0) ) or
       ( (Origin = soBeginning) and (Offset = CurrentPos) ) then
      Exit(CurrentPos);

    raise EStreamNotImplementedSeek.Create('TStreamWithPrefix.Seek not supported for these arguments (only seeking to current or beginning position within the prefix is allowed)');
  end else
    { When we have already read the entire prefix, we just delegate seeking to
      the underlying stream.
      Even trying to move to stream beginning (within the prefix) can be OK
      (if FSource tolerates it): we don't care, our Read and Seek implementations
      just delegate to FSource. }
    Result := FSource.Seek(Offset, Origin);
end;

{ TGZipStreamDecompress ------------------------------------------------------ }

constructor TGZipStreamDecompress.Create(const AStream: TStream; const AOwnsSource: boolean);
var
  Header: array [0..1] of Byte;
  HeaderKnown: Cardinal;

  { Fill Header with HeaderKnown bytes, calculate FGzipped. }
  procedure ReadHeaderDetectGzip;
  const
    { Gzip header (magic number) at the beginning of gzip-compressed data,
      see https://datatracker.ietf.org/doc/html/rfc1952 . }
    GzipMagic: array [0..1] of Byte = ($1F, $8B);
  var
    ReadCount: Integer;
  begin
    { Read first 2 bytes from FSource (unless it ends sooner). }
    repeat
      ReadCount := FSource.Read(Header[HeaderKnown],  SizeOf(Header) - HeaderKnown);
      Inc(HeaderKnown, ReadCount);
    until (HeaderKnown = SizeOf(Header)) or (ReadCount = 0);

    FGzipped :=
      (HeaderKnown = SizeOf(Header)) and
      CompareMem(@Header, @GzipMagic, SizeOf(Header));
  end;

  { Create stream to gzip-decompress the given source. }
  function CreateDecompressionStream(const ASourceToDecompress: TStream): TStream;
  begin
    Result :=
      {$ifdef FPC} TGZipDecompressionStream
      {$else} TDecompressionStream
      {$endif}.Create(ASourceToDecompress
        {$ifndef FPC}
        ,
        { Simple way to read gzip-compressed data with Delphi,
          see https://stackoverflow.com/questions/31221429/delphi-xe-8-how-to-decompress-a-gzip-file .
          31 bit wide window means that we require GZIP header (and not just Zlib header).
        }
        15 + 16
        {$endif});
  end;

begin
  inherited Create;
  FSource := AStream;
  FOwnsSource := AOwnsSource;
  HeaderKnown := 0;

  ReadHeaderDetectGzip;

  FSourceWrapper := TStreamWithPrefix.Create(FSource, Header, HeaderKnown);
  if FGzipped then
    FDecompressStream := CreateDecompressionStream(FSourceWrapper);
end;

destructor TGZipStreamDecompress.Destroy;
begin
  FreeAndNil(FDecompressStream);
  FreeAndNil(FSourceWrapper); // after freeing FDecompressStream
  if FOwnsSource then
    FreeAndNil(FSource);
  inherited;
end;

function TGZipStreamDecompress.Read(var Buffer; Count: Longint): Longint;
begin
  FSomethingRead := true;
  if FGzipped then
    Result := FDecompressStream.Read(Buffer, Count)
  else
    Result := FSourceWrapper.Read(Buffer, Count);
end;

function TGZipStreamDecompress.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  if FGzipped then
  begin
    { Do not use FDecompressStream.Seek as TGZipDecompressionStream.Seek
      (from FPC ZStream implementation) has a bug: it calls
      "inherited Seek" for cases it cannot handle correctly,
      but this calls TStream.Seek(Int64), which then calls TStream.Seek(LongInt),
      which will again call TGZipDecompressionStream.Seek,
      causing infinite recursion.

      TODO: Submit FPC bug.

      In general: Seek implementations in TStream descendants should never
      call "inherited Seek". You either not override Seek(Int64)
      (so Seek(LongInt) will raise exception),
      or you override Seek(Int64) without ever calling inherited.
      (Assuming here that we never want to touch Seek(LongInt), I consider it
      deprecated.) }
    //Result := FDecompressStream.Seek(Offset, Origin);

    { Accept trivial Seek calls.
      Seek(soCurrent, 0) is used by TStream.GetSize.
      (Though TStream.GetSize also uses Seek(0, soEnd) so it will just
      raise exception for this.)
      Seek(0, soBeginning) is used by TStream.CopyFrom.
    }
    if ( (Origin = soCurrent) and (Offset = 0) ) or
       ( (Origin = soBeginning) and (Offset = 0) and (not FSomethingRead) ) then
      Exit(0);

    raise EStreamNotImplementedSeek.Create('TGZipStreamDecompress.Seek not supported');
  end else
    Result := FSourceWrapper.Seek(Offset, Origin);
end;

{ TGZipStreamCompress -------------------------------------------------------- }

constructor TGZipStreamCompress.Create(const AStream: TStream; const AOwnsStream: Boolean);
begin
  FStream := AStream;
  FOwnsStream := AOwnsStream;
  inherited Create(AStream {$ifndef FPC}, zcDefault, 15 + 16 {$endif});
end;

destructor TGZipStreamCompress.Destroy;
begin
  inherited; // first let ancestor destructor to work, in case it is accessing FStream
  if FOwnsStream then
    FreeAndNil(FStream);
end;

end.
