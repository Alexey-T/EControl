{ *************************************************************************** }
{                                                                             }
{ EControl Common Library                                                     }
{                                                                             }
{ Copyright (c) 2004 - 2015 EControl Ltd., Zaharov Michael                    }
{     www.econtrol.ru                                                         }
{     support@econtrol.ru                                                     }
{                                                                             }
{ Changes in Lazarus port: by Alexey Torgashin (CudaText)                     }
{                                                                             }
{ *************************************************************************** }

{$mode delphi}

unit ec_Lists;

interface

uses
  SysUtils,
  Classes,
  ATSynEdit_FGL;

type
  TSortedItem = class
  protected
    function GetKey: integer; virtual; abstract;
  end;

  { TSortedList }

  TSortedList = class
  private
    FList: TFPList;
    FOwnsObjects: boolean;
    function CompProc(ItemIndex, Key: integer): integer;
    function GetCount: integer;
    function GetItem(Index: integer): TSortedItem;
    function QuickSearch(Key: integer; out Index: integer): Boolean;
  public
    constructor Create(AOwnObjects: Boolean);
    destructor Destroy; override;

    function Add(Item: TSortedItem): integer;
    procedure Delete(Index: integer);
    procedure Clear;
    function FindPriorAt(Pos: integer): integer;

    property Items[Index: integer]: TSortedItem read GetItem; default;
    property Count: integer read GetCount;
  end;

  { TRange }

  PRange = ^TRange;
  TRange = packed record
    StartPos, EndPos: integer;
    PointStart, PointEnd: TPoint;
    constructor Create(AStartPos, AEndPos: integer);
    constructor Create(AStartPos, AEndPos: integer; const APointStart, APointEnd: TPoint);
    function Length: integer;
    class operator=(const a, b: TRange): boolean;
  end;

  { GRangeList }

  // Array of sorted ranges
  GRangeList<GRange> = class (TFPGList<GRange>)
  private
    type PGRange = ^GRange;
  protected
    function CompProc(AValuePtr: PRange; AKey: integer): integer;
    // CompProcSofter returns 0 also when APos is at the range end
    function CompProcSofter(AValuePtr: PRange; AKey: integer): integer;
    // CompProcAtPoint gives the same 3-way result as CompProc, but for a
    // (column, line) point, and reads PointStart/PointEnd only: never
    // StartPos/EndPos, which are not adjusted after a fast-parse splice
    function CompProcAtPoint(AValuePtr: PRange; AX, AY: integer): integer;
    function CompProcForLine(AValuePtr: PRange; ALine: integer): integer;
    function CompLines(AItemIndex, ALine: integer): integer;
  public
    constructor Create(UnionSiblings: Boolean = True);
    //destructor Destroy; override;
    function IsIndexValid(AIndex: integer): boolean;
    //property Sorted: boolean read FSorted write FSorted;
    function Add(const Range: GRange): integer; virtual;
    procedure ClearFromIndex(AIndex: integer);
    procedure ClearFromLine(ALine: integer);
    function InternalGet(AIndex: integer): PGRange; inline;
    // At position or next
    function FindNextAt(APos: integer): integer;
    // At position or prior
    function FindPriorAt(APos: integer): integer;
    function PriorAtLine(ALine: integer): integer;
    // At position exactly, -1 if pos between tokens
    function FindAt(APos: integer): integer;
    // FindSofter also allows APos to be exactly at the range end
    function FindSofter(APos: integer): integer;
    // First which has Y>=ALine
    function FindFirstAtOrAfterLine(ALine: integer): integer;
    function FindFirstContainingLine(ALine: integer): integer;
    // Point-based twins of FindNextAt/FindPriorAt/FindAt: binary search
    // by PointStart/PointEnd (column, line); the order of the list by
    // PointStart is the same as by StartPos, so the same bsearch runs.
    // Unlike the offset-based searches they never read StartPos/EndPos
    // At point or next
    function FindNextAtPoint(AX, AY: integer): integer;
    // At point or prior
    function FindPriorAtPoint(AX, AY: integer): integer;
    // At point exactly, -1 if the point is between tokens
    function FindAtPoint(AX, AY: integer): integer;
  end;

  TecRangeList = GRangeList<TRange>;

  { TecStateChange }

  PecStateChange = ^TecStateChange;
  TecStateChange = record
    TokenCount: integer;
    State: integer;
    class operator=(const a, b: TecStateChange): boolean;
  end;

  TecStateChanges = TFPGList<TecStateChange>;

// Binary search of a raw UTF-16 buffer in a sorted TStringList (P2b):
// the list must be sorted with UseLocale=False (plain byte-wise order,
// like TecSingleTagCondition.FTagList), then the item order is identical
// to the code-unit order of the equivalent UnicodeString, so the buffer
// can be compared against the items directly, byte to code unit.
// No string allocation and no UTF8Encode conversion is done for the
// searched token. Items are ASCII in practice (lexer keyword lists);
// a byte >= $80 is compared as its raw value, so '#NNNN' 128..255
// escapes in .lcf keep their char value. Case folding (for a
// case-insensitive list) is ASCII-only, exactly like FPC's TStringList
// comparison with UseLocale=False.
// Returns True when found; AIndex gets the found position, or the
// insertion position otherwise (like TStringList.Find; with duplicate
// items any matching position can be returned - callers use only the
// boolean result).
function StringList_FindUnicodeBuffer(AList: TStringList; ABuf: PWideChar;
  ALen: integer; out AIndex: integer): Boolean;

implementation

{ TecStateChange }

class operator TecStateChange.=(const a, b: TecStateChange): boolean;
begin
  Result := False;
end;

{ TRange }

constructor TRange.Create(AStartPos, AEndPos: integer; const APointStart, APointEnd: TPoint);
begin
  StartPos := AStartPos;
  EndPos := AEndPos;
  PointStart := APointStart;
  PointEnd := APointEnd;
end;

constructor TRange.Create(AStartPos, AEndPos: integer);
begin
  StartPos := AStartPos;
  EndPos := AEndPos;
  PointStart.X := -1;
  PointStart.Y := -1;
  PointEnd.X := -1;
  PointEnd.Y := -1;
end;

function TRange.Length: integer;
begin
  Result := EndPos - StartPos;
end;

class operator TRange.=(const a,b: TRange):boolean;
// Not used in real work
begin
  Result:=
    (a.StartPos=b.StartPos) and
    (a.EndPos=b.EndPos);
end;

{ TecRangeList }

constructor GRangeList<GRange>.Create(UnionSiblings: Boolean);
begin
  inherited Create;
  //FUnionSiblings := UnionSiblings;
  //FSorted := false;
  Capacity := 512; // Usually editor has many tokens
end;

function GRangeList<GRange>.IsIndexValid(AIndex: integer): boolean; inline;
begin
  Result := (AIndex >= 0) and (AIndex < Count);
end;

function GRangeList<GRange>.Add(const Range: GRange): integer;
begin
  Result := Count;
  inherited Add(Range);
end;

(*
function GRangeList<GRange>.Add2(const Range: GRange): integer;
var
  _Range: TRange absolute Range;
begin
  if not FSorted or (Count=0) then
  begin
    Result := Count;
    inherited Add(Range);
  end
  else
  begin
    Result := FindPriorAt(_Range.StartPos);
    Inc(Result);
    if Result = Count then
      inherited Add(Range)
    else
      inherited Insert(Result, Range);
  end;
end;
*)

function GRangeList<GRange>.FindNextAt(APos: integer): integer;
begin
  Result := FindPriorAt(APos);
  if Result = -1 then
   begin
     if Count > 0 then Result := 0
   end else
   if PRange(InternalItems[Result])^.EndPos <= APos then
    if Result < Count - 1 then Inc(Result)
     else Result := -1;
end;

function GRangeList<GRange>.CompProc(AValuePtr: PRange; AKey: integer): integer;
begin
  if AValuePtr^.StartPos > AKey then
    Result := 1
  else
  if AValuePtr^.EndPos > AKey then
    Result := 0
  else
    Result := -1;
end;

function GRangeList<GRange>.CompProcSofter(AValuePtr: PRange; AKey: integer): integer;
begin
  if AValuePtr^.StartPos > AKey then
    Result := 1
  else
  if AValuePtr^.EndPos >= AKey then
    Result := 0
  else
    Result := -1;
end;

function GRangeList<GRange>.CompProcAtPoint(AValuePtr: PRange; AX, AY: integer): integer;
begin
  // the same 3-way result as CompProc, by the range points only:
  // 1 = range starts after the point, -1 = range ends at or before
  // the point (the end is exclusive, like EndPos in CompProc), 0 = the
  // point is inside the range; multi-line ranges are supported, the
  // column is compared only when the line is the range's start/end line
  if (AValuePtr^.PointStart.Y > AY) or
     ((AValuePtr^.PointStart.Y = AY) and (AValuePtr^.PointStart.X > AX)) then
    Result := 1
  else
  if (AValuePtr^.PointEnd.Y < AY) or
     ((AValuePtr^.PointEnd.Y = AY) and (AValuePtr^.PointEnd.X <= AX)) then
    Result := -1
  else
    Result := 0;
end;

function GRangeList<GRange>.CompProcForLine(AValuePtr: PRange; ALine: integer): integer;
begin
  if AValuePtr^.PointStart.Y > ALine then
    Result := 1
  else
  if AValuePtr^.PointEnd.Y >= ALine then
    Result := 0
  else
    Result := -1;
end;


function GRangeList<GRange>.CompLines(AItemIndex, ALine: integer): integer;
var
  Ptr: PRange;
  Y1, Y2: integer;
begin
  Ptr := PRange(InternalItems[AItemIndex]);
  // support multi-line comments
  Y1 := Ptr^.PointStart.Y;
  Y2 := Ptr^.PointEnd.Y;
  if Y1 = Y2 then
    Result := Y1 - ALine
  else
  if (Y1 <= ALine) and (Y2 >= ALine) then
    Result := 0
  else
    Result := Y1 - ALine
end;


function GRangeList<GRange>.FindPriorAt(APos: integer): integer;
var
  H, I, Diff, NCount: Integer;
begin
  NCount := Count;
  if NCount = 0 then
    Exit(-1);

  Result := 0;
  H := NCount - 1;
  while Result <= H do
  begin
    I := (Result + H) shr 1;
    Diff := CompProc(InternalItems[i], APos);
    if Diff < 0 then
      Result := I + 1
    else
    begin
      if Diff = 0 then
        Exit(I);
      H := I - 1;
    end;
  end;

  if Result >= NCount then
    Result := NCount - 1
  else
  if Result > 0 then
    if CompProc(InternalItems[i], APos) > 0 then
      Dec(Result);
end;

function GRangeList<GRange>.PriorAtLine(ALine: integer): integer;
var
  H, I, Diff, NCount: Integer;
begin
  NCount := Count;
  if NCount = 0 then
    Exit(-1);

  Result := 0;
  H := NCount - 1;
  while Result <= H do
  begin
    I := (Result + H) shr 1;
    Diff := CompLines(I, ALine);
    if Diff < 0 then
      Result := I + 1
    else
    begin
      if Diff = 0 then
      begin
        // found some token with needed line, let's move up
        while (I > 0) and (CompLines(I - 1, ALine) = 0) do
          Dec(I);
        Exit(I);
      end;
      H := I - 1;
    end;
  end;

  if Result >= NCount then
    Result := NCount - 1
  else
  if Result > 0 then
    if CompLines(I, ALine) > 0 then
      Dec(Result);
end;

function GRangeList<GRange>.FindAt(APos: integer): integer;
var
  L, H, I, Diff, NCount: Integer;
begin
  Result := -1;
  NCount := Count;
  if NCount = 0 then
    Exit;

  L := 0;
  H := NCount - 1;
  while L <= H do
  begin
    I := (L + H) shr 1;
    Diff := CompProc(InternalItems[I], APos);
    if Diff < 0 then
      L := I + 1
    else
    if Diff = 0 then
      Exit(I)
    else
      H := I - 1;
  end;
end;

function GRangeList<GRange>.FindSofter(APos: integer): integer;
var
  L, H, I, Diff, NCount: Integer;
begin
  Result := -1;
  NCount := Count;
  if NCount = 0 then
    Exit;

  L := 0;
  H := NCount - 1;
  while L <= H do
  begin
    I := (L + H) shr 1;
    Diff := CompProcSofter(InternalItems[I], APos);
    if Diff < 0 then
      L := I + 1
    else
    if Diff = 0 then
      Exit(I)
    else
      H := I - 1;
  end;
end;

function GRangeList<GRange>.FindNextAtPoint(AX, AY: integer): integer;
begin
  Result := FindPriorAtPoint(AX, AY);
  if Result = -1 then
   begin
     if Count > 0 then Result := 0
   end else
   if CompProcAtPoint(InternalItems[Result], AX, AY) < 0 then
    if Result < Count - 1 then Inc(Result)
     else Result := -1;
end;

function GRangeList<GRange>.FindPriorAtPoint(AX, AY: integer): integer;
var
  H, I, Diff, NCount: Integer;
begin
  NCount := Count;
  if NCount = 0 then
    Exit(-1);

  Result := 0;
  H := NCount - 1;
  while Result <= H do
  begin
    I := (Result + H) shr 1;
    Diff := CompProcAtPoint(InternalItems[i], AX, AY);
    if Diff < 0 then
      Result := I + 1
    else
    begin
      if Diff = 0 then
        Exit(I);
      H := I - 1;
    end;
  end;

  if Result >= NCount then
    Result := NCount - 1
  else
  if Result > 0 then
    if CompProcAtPoint(InternalItems[i], AX, AY) > 0 then
      Dec(Result);
end;

function GRangeList<GRange>.FindAtPoint(AX, AY: integer): integer;
var
  L, H, I, Diff, NCount: Integer;
begin
  Result := -1;
  NCount := Count;
  if NCount = 0 then
    Exit;

  L := 0;
  H := NCount - 1;
  while L <= H do
  begin
    I := (L + H) shr 1;
    Diff := CompProcAtPoint(InternalItems[I], AX, AY);
    if Diff < 0 then
      L := I + 1
    else
    if Diff = 0 then
      Exit(I)
    else
      H := I - 1;
  end;
end;

function GRangeList<GRange>.FindFirstAtOrAfterLine(ALine: integer): integer;
var
  L, H, I, Diff, NCount: Integer;
begin
  Result := -1;
  NCount := Count;
  if NCount = 0 then
    Exit;

  L := 0;
  H := NCount - 1;
  while L <= H do
  begin
    I := (L + H) shr 1;
    Diff := PRange(InternalItems[I])^.PointStart.Y - ALine;
    if Diff < 0 then
      L := I + 1
    else
    if Diff = 0 then
    begin
      //must find the _first_ item
      while (I > 0) and (PRange(InternalItems[I - 1])^.PointStart.Y = ALine) do
        Dec(I);
      Exit(I);
    end
    else
    begin
      Result := I;
      H := I - 1;
    end;
  end;
end;

function GRangeList<GRange>.FindFirstContainingLine(ALine: integer): integer;
var
  L, H, I, Diff, NCount: Integer;
begin
  Result := -1;
  NCount := Count;
  if NCount = 0 then
    Exit;

  L := 0;
  H := NCount - 1;
  while L <= H do
  begin
    I := (L + H) shr 1;
    Diff := CompProcForLine(InternalItems[I], ALine);
    if Diff < 0 then
      L := I + 1
    else
    if Diff = 0 then
    begin
      while (I > 0) and (CompProcForLine(InternalItems[I - 1], ALine) = 0) do
        Dec(I);
      Exit(I);
    end
    else
      H := I - 1;
  end;
end;

procedure GRangeList<GRange>.ClearFromIndex(AIndex: integer); inline;
begin
  if IsIndexValid(AIndex) then
    DeleteRange(AIndex, Count-1);
end;


procedure GRangeList<GRange>.ClearFromLine(ALine: integer);
var
  idx: integer;
begin
  if ALine <= 0 then
    Clear
  else
  begin
    idx := PriorAtLine(ALine);
    if idx <= 0 then
      Clear
    else
      ClearFromIndex(idx);
  end;
end;

function GRangeList<GRange>.InternalGet(AIndex: integer): PGRange;
begin
  Result := inherited;
end;

{ StringList_FindUnicodeBuffer }

function SL_CompareItemBuffer(const S: string; ABuf: PWideChar; ALen: integer;
  ACaseSensitive: boolean): integer; inline;
// Sign is 'item vs buffer', like TStringList.DoCompareText(item, buffer):
// negative when the item sorts before the buffer, 0 when equal.
// Items are ASCII: one item byte is compared to one buffer code unit.
var
  i, n, LenS: integer;
  b, c: integer;
begin
  i := 1;
  n := 0;
  LenS := Length(S);
  while (i <= LenS) and (n < ALen) do
  begin
    b := byte(S[i]);
    Inc(i);
    c := word(ABuf[n]);
    Inc(n);
    if b = c then
      Continue;
    if not ACaseSensitive then
    begin
      // ASCII-only folding, like FPC TStringList with UseLocale=False
      if (b >= Ord('a')) and (b <= Ord('z')) then
        Dec(b, 32);
      if (c >= Ord('a')) and (c <= Ord('z')) then
        Dec(c, 32);
      if b = c then
        Continue;
    end;
    if b < c then
      Exit(-1)
    else
      Exit(1);
  end;
  // one compared string is a prefix of the other: the longer is greater
  if (i > LenS) and (n < ALen) then
    Result := -1
  else
  if (i <= LenS) and (n >= ALen) then
    Result := 1
  else
    Result := 0;
end;

function StringList_FindUnicodeBuffer(AList: TStringList; ABuf: PWideChar;
  ALen: integer; out AIndex: integer): Boolean;
var
  L, R, M, C: integer;
  CaseSens: boolean;
begin
  if (ABuf = nil) and (ALen > 0) then
  begin
    Result := False;
    AIndex := 0;
    Exit;
  end;
  CaseSens := AList.CaseSensitive;
  L := 0;
  R := AList.Count - 1;
  while L <= R do
  begin
    M := (L + R) shr 1;
    //note: the item is fetched straight into the const parameter, no
    //local copy with an extra refcount is made
    C := SL_CompareItemBuffer(AList[M], ABuf, ALen, CaseSens);
    if C < 0 then
      L := M + 1
    else
    if C > 0 then
      R := M - 1
    else
    begin
      //found: exit at once, no extra loop steps to the leftmost
      //duplicate (callers use only the boolean result)
      AIndex := M;
      Exit(True);
    end;
  end;
  Result := False;
  AIndex := L;
end;

{ TSortedList }

function TSortedList.Add(Item: TSortedItem): integer;
begin
  if (Count = 0) or (Items[Count - 1].GetKey <= Item.GetKey) then
  begin
    Result := Count;
    FList.Add(Item);
  end else
  begin
    Result := FindPriorAt(Item.GetKey);
    Inc(Result);
    if Result = Count then
      FList.Add(Item)
    else
      FList.Insert(Result, Item);
  end;
end;

procedure TSortedList.Clear;
var
  i: integer;
begin
  if FOwnsObjects then
    for i := Count-1 downto 0 do
      TObject(FList[i]).Free;
  FList.Clear;
end;

constructor TSortedList.Create(AOwnObjects: Boolean);
{ old EControl did this:
  if AOwnObjects then
    FList := TObjectList.Create
  else
    FList := TList.Create;
}
begin
  inherited Create;
  FOwnsObjects := AOwnObjects;
  FList := TFPList.Create;
end;

procedure TSortedList.Delete(Index: integer);
begin
  if FOwnsObjects then
    TObject(FList[Index]).Free;
  FList.Delete(Index);
end;

destructor TSortedList.Destroy;
begin
  Clear;
  FreeAndNil(FList);
  inherited;
end;

function TSortedList.GetCount: integer;
begin
  Result := FList.Count;
end;

function TSortedList.GetItem(Index: integer): TSortedItem;
begin
  Result := TSortedItem(FList[Index]);
end;

function TSortedList.CompProc(ItemIndex, Key: integer): integer; inline;
begin
  Result := TSortedItem(FList[ItemIndex]).GetKey - Key;
end;

function TSortedList.QuickSearch(Key: integer; out Index: integer): Boolean;
var
  L, H, I, C, NCount: Integer;
begin
  Result := False;
  NCount := FList.Count;
  if NCount = 0 then
  begin
    Index := -1;
    Exit;
  end;

  L := 0;
  H := NCount - 1;
  while L <= H do
  begin
    I := (L + H) shr 1;
    C := CompProc(I, Key);
    if C < 0 then L := I + 1 else
    begin
      if C = 0 then
      begin
        Result := True;
        Index := I;
        Exit;
      end;
      H := I - 1;
    end;
  end;
  Index := L;
  if Index >= NCount then
    Index := NCount - 1;
  if Index >= 0 then
    if CompProc(Index, Key) > 0 then
      Dec(Index);
end;

function TSortedList.FindPriorAt(Pos: integer): integer;
begin
  QuickSearch(Pos, Result);
end;

end.
