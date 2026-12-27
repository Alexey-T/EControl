{ *************************************************************************** }
{                                                                             }
{ EControl Syntax Editor SDK                                                  }
{                                                                             }
{ Copyright (c) 2004 - 2015 EControl Ltd., Zaharov Michael                    }
{     www.econtrol.ru                                                         }
{     support@econtrol.ru                                                     }
{                                                                             }
{ Changes in Lazarus port: by Alexey Torgashin (CudaText)                     }
{                                                                             }
{ *************************************************************************** }

{$mode delphi}
{$MinEnumSize 1}
{.$define debug_ExtractTag_time}

unit ec_SyntAnal;

interface

uses
  SysUtils, Classes, Graphics, Controls,
  Contnrs, syncobjs,
  ec_RegExpr,
  ec_StrUtils,
  ec_Lists,
  ec_gramma,
  ec_syntax_collection,
  ec_syntax_format,
  ec_syntax_rule,
  ATStringProc_TextBuffer,
  ec_proc_StreamComponent;

{
Alexey T: the entire logic of thread
====================================

//main thread, OnChange
//---------------------
FlagStop:=True
EventParseIdle.WaitFor(inf)
Buffer_Setup
Parser_Setup(Buffer)
EventParseNeeded.SetEvent

//main thread, renderer
//---------------------
CriticalSection.Enter
Render(PublicData)
CriticalSection.Leave

//parser thread
//-------------
repeat
  EventParseNeeded.WaitFor(inf)
  EventParseIdle.ResetEvent
  FlagStop:=False
  try
    //this 'repeat' block is ParseInThread()
    repeat
      if ExtractTag() then //True if text ended
      begin
        Finished
        Break
      end
      else
        Show_some_progress

      if FlagStop then
        Break
    until False

    FlushData(PublicData)
    CriticalSection.Enter
    CopyDataTo(PublicData)
    CriticalSection.Leave
  finally
    EventParseIdle.SetEvent
  end
until False
}

{ first-char dispatch of token rules (see TecTokenDispatch).
  Char #N (N = 0..127) maps to bucket N; first chars >= #128 and end of
  text map to the wide bucket cTokWide. }
const
  cTokWide = 128;

  { dispatch regions of block rules (see TecBlockDispatch):
    region r spans Flat[Offs[r]..Offs[r+1]-1] }
  cBlkAll = 0;             // all rules, original order (fallback for exotic token types)
  cBlkAllNoFold = 1;       // all rules minus btRangeStart/btRangeEnd
  cBlkFoldBucket0 = 2;     // + token type 0..31, folding enabled
  cBlkNoFoldBucket0 = 34;  // + token type 0..31, folding disabled
  cBlkDetAll = 66;         // all detecters, original order
  cBlkDetBucket0 = 67;     // + token type 0..31, detecters
  cBlkOffsCount = 99;      // 99 regions -> 100 offsets (0..99)

type
  TecLineBreakPos = (lbTop, lbBottom);
  TecLineBreakBound = set of TecLineBreakPos;
  TecRangeLineRelation = (rlrBeforeLine, rlrTouchesLine, rlrAfterLine);

  TecSyntAnalyzer       = class;
  TecParserResults      = class;
  TecClientSyntAnalyzer = class;
  TecTagBlockCondition  = class;
  TecSyntaxManager      = class;
  TecSubAnalyzerRule    = class;
  TecTextRange          = class;

  TecMatchTokenEvent = procedure(Sender: TObject; AClient: TecParserResults;
    const AText: ecString; APos: integer; var AMatchLen: integer) of object;
  TecBlockCheckEvent = procedure(Sender: TObject; AClient: TecClientSyntAnalyzer;
    const AText: ecString; var ARefIndex: integer; var Accept: Boolean) of object;
  TecBoundDefEvent = procedure(Sender: TecClientSyntAnalyzer; ARange: TecTextRange;
    var AIndexStart, AIndexEnd: integer) of object;
  TecBlockReopenEvent = procedure(Sender: TObject; ABlockPos: TPoint) of object;
  TecParseDoneEvent = procedure(Sender: TObject; ATime: integer) of object;

  TecParseInThreadResult = (
    eprNormal,
    eprAppTerminated,
    eprBufferInvalidated
    );

  TRuleCollectionItem = class(TSyntCollectionItem)
  private
    FStyleName: string;
    FBlockName: string;
    FFormat: TecSyntaxFormat;
    FBlock: TecTagBlockCondition;
    FStrictParent: Boolean;
    FNotParent: Boolean;
    FAlwaysEnabled: Boolean;
    FStatesAbsent: integer;
    FStatesAdd: integer;
    FStatesRemove: integer;
    FStatesPresent: integer;
    function GetStyleName: string;
    procedure SetStyleName(const Value: string);
    function GetBlockName: string;
    procedure SetBlockName(const Value: string);
    procedure SetNotParent(const Value: Boolean);
    procedure SetStrictParent(const Value: Boolean);
    procedure SetAlwaysEnabled(const Value: Boolean);
    function GetSyntOwner: TecSyntAnalyzer;
    procedure SetStatesAdd(const Value: integer);
    procedure SetStatesAbsent(const Value: integer);
    procedure SetStatesRemove(const Value: integer);
    procedure SetStatesPresent(const Value: integer);
  protected
    function ValidStyleName(const AStyleName: string; AStyle: TecSyntaxFormat): string;
    function ValidSetStyle(const AStyleName: string; var AStyleField: string; var AStyle: TecSyntaxFormat): string;
    procedure AssignTo(Dest: TPersistent); override;
  public
    property Style: TecSyntaxFormat read FFormat write FFormat;
    property Block: TecTagBlockCondition read FBlock write FBlock;
    property SyntOwner: TecSyntAnalyzer read GetSyntOwner;
    procedure Loaded; override;
  published
    property StyleName: string read GetStyleName write SetStyleName;
    property BlockName: string read GetBlockName write SetBlockName;
    property StrictParent: Boolean read FStrictParent write SetStrictParent default False;
    property NotParent: Boolean read FNotParent write SetNotParent default False;
    property AlwaysEnabled: Boolean read FAlwaysEnabled write SetAlwaysEnabled default False;
    property StatesAdd: integer read FStatesAdd write SetStatesAdd default 0;
    property StatesRemove: integer read FStatesRemove write SetStatesRemove default 0;
    property StatesPresent: integer read FStatesPresent write SetStatesPresent default 0;
    property StatesAbsent: integer read FStatesAbsent write SetStatesAbsent default 0;
  end;

  { TecSyntToken }

  PecSyntToken = ^TecSyntToken;
  TecSyntToken = record
  private
  public
    Range: TRange;
    TokenType: integer;
    Rule: TRuleCollectionItem;
    constructor Create(ARule: TRuleCollectionItem;
      AStartPos, AEndPos: integer;
      const APointStart, APointEnd: TPoint);
    function Style: TecSyntaxFormat;
    class operator =(const A, B: TecSyntToken): boolean;
  end;

  { TecTextRange }

  TecTextRange = class(TSortedItem)
  private
    FCondIndex: integer;
    FEndCondIndex: integer;
    function GetLevel: integer;
    function GetIsClosed: Boolean;
  protected
    function GetKey: integer; override;
  public
    StartPos: integer;
    StartIdx, EndIdx: integer;
    IdentIdx: integer;
    Rule: TecTagBlockCondition;
    Parent: TecTextRange;
    Index: integer;

    constructor Create(AStartIdx, AStartPos: integer);
    property Level: integer read GetLevel;
    property IsClosed: Boolean read GetIsClosed;
    procedure Assign(R: TecTextRange);
  end;

  { TecSubLexerRange }

  PecSubLexerRange = ^TecSubLexerRange;
  TecSubLexerRange = record
  public
    Range: TRange;
    Rule: TecSubAnalyzerRule;   // Rule reference
    CondEndPos: integer;      // Start pos of the start condition
    CondStartPos: integer;    // End pos of the end condition
    FinalSubAnalyzer: TecSyntAnalyzer;
    class operator =(const a, b: TecSubLexerRange): boolean;
    function RelationToLine(ALine: integer): TecRangeLineRelation;
    procedure Reopen;
  end;

// *******************************************************************
//                Rules for syntax interpretation
// *******************************************************************

  TecTagConditionType = (tcEqual, tcNotEqual, tcMask, tcSkip, tcStrictMask);

  //maps a (column, line) point of a token to its 0-based offset in the
  //source text the caller checks the words against; used to address the
  //token words without the token's StartPos/EndPos: after a fast-parse
  //splice (SpliceLineFragment) they are stale in the tokens after the
  //edited line, while PointStart/PointEnd stay valid always
  TecPointToOffset = function(const APnt: TPoint): integer of object;

  { TecSingleTagCondition }

  TecSingleTagCondition = class(TCollectionItem)
  private
    FTagList: TStrings;
    FCondType: TecTagConditionType;
    FTokenTypes: DWORD;
    FRegexes: TFPObjectList;
    procedure SetTagList(const Value: TStrings);
    procedure SetIgnoreCase(const Value: Boolean);
    procedure SetTokenTypes(const Value: DWORD);
    procedure SetCondType(const Value: TecTagConditionType);
    procedure TagListChanged(Sender: TObject);
    function GetIgnoreCase: Boolean;
    procedure UpdateRegexes;
  protected
    procedure AssignTo(Dest: TPersistent); override;
    //the core of the word check: the word is Source[ASt..ASt+ALen-1],
    //with the leading spaces trimmed (like GetStr(.., True) did)
    function CheckTokenByRange(const Source: ecString; ATokenType, ASt, ALen: integer): Boolean;
  public
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;
    function CheckToken(const Source: ecString; const AToken: PecSyntToken): Boolean;
    //the same check, but the token's word is addressed over AMap by the
    //token's PointStart/PointEnd, never by StartPos/EndPos (stale after
    //a fast-parse splice); AMap=nil reads like CheckToken
    function CheckTokenAtPoints(const Source: ecString; const AToken: PecSyntToken;
      AMap: TecPointToOffset): Boolean;
  published
    property TagList: TStrings read FTagList write SetTagList;
    property CondType: TecTagConditionType read FCondType write SetCondType default tcEqual;
    property TokenTypes: DWORD read FTokenTypes write SetTokenTypes default 0;
    property IgnoreCase: Boolean read GetIgnoreCase write SetIgnoreCase default False;
  end;

  TecConditionCollection = class(TCollection)
  private
    FOwner: TecTagBlockCondition;
    FOnChange: TNotifyEvent;
    function GetItem(AIndex: integer): TecSingleTagCondition;
  protected
    procedure Update(AItem: TCollectionItem); override;
    function  GetOwner: TPersistent; override;
  public
    constructor Create(AOwner: TecTagBlockCondition);
    function Add: TecSingleTagCondition;
    property Items[Index: integer]: TecSingleTagCondition read GetItem; default;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

  TecTagBlockType = (btTagDetect, btLineBreak, btRangeStart, btRangeEnd);
  TecHighlightPos = (cpAny, cpBound, cpBoundTag, cpRange, cpBoundTagBegin, cpOutOfRange);
  TecDynamicHighlight = (dhNone, dhBound, dhRangeNoBound, dhRange);
  TecAutoCloseMode = (acmDisabled, acmCloseNearest, acmCloseOpened);

  TecTagBlockCondition = class(TRuleCollectionItem)
  private
    FCriSec: TCriticalSection;
    FUsesRegexes: Boolean; // Alexey: True when Check() must use FCriSec (some condition uses regex matching)
    FConditions: TecConditionCollection;
    FIdentIndex: integer;
    FLinePos: TecLineBreakPos;
    FBlockOffset: integer;
    FBlockEndCond: TecTagBlockCondition;
    FBlockType: TecTagBlockType;
    FBlockEndName: string;
    FEndOfTextClose: Boolean;
    FNotCollapsed: Boolean;
    FSameIdent: Boolean;
    FInvertColors: Boolean;
    FHighlight: Boolean;
    FDisplayInTree: Boolean;
    FNameFmt: ecString;
    FGroupFmt: ecString;
    FRefToCondEnd: Boolean;
    FDynHighlight: TecDynamicHighlight;
    FHighlightPos: TecHighlightPos;
    FDynSelectMin: Boolean;
    FCancelNextRules: Boolean;
    FOnBlockCheck: TecBlockCheckEvent;
    FFirstCondMask: DWORD; // TokenTypes of Conditions[0] when it can pre-filter rules by the last token's type; 0 = no pre-filter
    FDrawStaple: Boolean;
    FGroupIndex: integer;
    FCollapseFmt: ecString;
    FSelfClose: Boolean;
    FNoEndRule: Boolean;
    FGrammaRuleName: string;
    FGrammaRule: TParserRule;
    FTokenType: integer;
    FTreeItemStyle: string;
    FTreeItemStyleObj: TecSyntaxFormat;
    FTreeGroupStyle: string;
    FTreeGroupStyleObj: TecSyntaxFormat;
    FTreeGroupImage: integer;
    FTreeItemImage: integer;
    FUseCustomPen: Boolean;
    FPen: TPen;
    FIgnoreAsParent: Boolean;
    FAutoCloseText: ecString;
    FAutoCloseMode: TecAutoCloseMode;
    procedure ConditionsChanged(Sender: TObject);
    procedure PrewarmRegexes;
    procedure UpdateFirstCondMask;
    procedure SetOnBlockCheck(const Value: TecBlockCheckEvent); // fires Changed so dispatch caches stay correct
    function GetBlockEndName: string;
    procedure SetBlockEndName(const Value: string);
    procedure SetBlockType(const Value: TecTagBlockType);
    procedure SetConditions(const Value: TecConditionCollection);
    procedure SetBlockEndCond(const Value: TecTagBlockCondition);
    procedure SetLinePos(const Value: TecLineBreakPos);
    procedure SetIdentIndex(const Value: integer);
    procedure SetBlockOffset(const Value: integer);
    procedure SetEndOfTextClose(const Value: Boolean);
    procedure SetNotCollapsed(const Value: Boolean);
    procedure SetSameIdent(const Value: Boolean);
    procedure SetHighlight(const Value: Boolean);
    procedure SetInvertColors(const Value: Boolean);
    procedure SetDisplayInTree(const Value: Boolean);
    procedure SetCancelNextRules(const Value: Boolean);
    procedure SetDynHighlight(const Value: TecDynamicHighlight);
    procedure SetDynSelectMin(const Value: Boolean);
    procedure SetGroupFmt(const Value: ecString);
    procedure SetHighlightPos(const Value: TecHighlightPos);
    procedure SetNameFmt(const Value: ecString);
    procedure SetRefToCondEnd(const Value: Boolean);
    procedure SetDrawStaple(const Value: Boolean);
    procedure SetCollapseFmt(const Value: ecString);
    procedure SetSelfClose(const Value: Boolean);
    procedure SetNoEndRule(const Value: Boolean);
    procedure SetGrammaRuleName(const Value: string);
    procedure SetTokenType(const Value: integer);
    function GetTreeItemStyle: string;
    procedure SetTreeItemStyle(const Value: string);
    function GetTreeGroupStyle: string;
    procedure SetTreeGroupStyle(const Value: string);
    procedure SetTreeGroupImage(const Value: integer);
    procedure SetTreeItemImage(const Value: integer);
    procedure SetPen(const Value: TPen);
    procedure SetUseCustomPen(const Value: Boolean);
    procedure SetIgnoreAsParent(const Value: Boolean);
    procedure SetAutoCloseText(Value: ecString);
    procedure SetAutoCloseMode(const Value: TecAutoCloseMode);
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetItemBaseName: string; override;
    function CheckOffset: integer;
  public
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;
    function Check(const Source: ecString; ATags: TecClientSyntAnalyzer;
                   ATagIndex: integer; var ARefIndex: integer): Boolean;
    //the same check, but the token words are addressed over AMap by the
    //token points, never by StartPos/EndPos (stale after a fast-parse
    //splice); AMap=nil reads like Check
    function CheckAtPoints(const Source: ecString; ATags: TecClientSyntAnalyzer;
                   ATagIndex: integer; var ARefIndex: integer;
                   AMap: TecPointToOffset): Boolean;
    property BlockEndCond: TecTagBlockCondition read FBlockEndCond write SetBlockEndCond;
    property TreeItemStyleObj: TecSyntaxFormat read FTreeItemStyleObj;
    property TreeGroupStyleObj: TecSyntaxFormat read FTreeGroupStyleObj;
    procedure Loaded; override;
    property OnBlockCheck: TecBlockCheckEvent read FOnBlockCheck write SetOnBlockCheck;
  published
    property BlockType: TecTagBlockType read FBlockType write SetBlockType default btRangeStart;
    property ConditionList: TecConditionCollection read FConditions write SetConditions;
    property IdentIndex: integer read FIdentIndex write SetIdentIndex default 0;
    property LinePos: TecLineBreakPos read FLinePos write SetLinePos default lbTop;
    property BlockOffset: integer read FBlockOffset write SetBlockOffset default 0;
    property BlockEnd: string read GetBlockEndName write SetBlockEndName;
    property EndOfTextClose: Boolean read FEndOfTextClose write SetEndOfTextClose default False;
    property NotCollapsed: Boolean read FNotCollapsed write SetNotCollapsed default False;
    property SameIdent: Boolean read FSameIdent write SetSameIdent default False;
    property Highlight: Boolean read FHighlight write SetHighlight default False;
    property InvertColors: Boolean read FInvertColors write SetInvertColors default False;
    property DisplayInTree: Boolean read FDisplayInTree write SetDisplayInTree default True;
    property NameFmt: ecString read FNameFmt write SetNameFmt;
    property GroupFmt: ecString read FGroupFmt write SetGroupFmt;
    property RefToCondEnd: Boolean read FRefToCondEnd write SetRefToCondEnd default False;
    property DynHighlight: TecDynamicHighlight read FDynHighlight write SetDynHighlight default dhNone;
    property HighlightPos: TecHighlightPos read FHighlightPos write SetHighlightPos;
    property DynSelectMin: Boolean read FDynSelectMin write SetDynSelectMin default False;
    property CancelNextRules: Boolean read FCancelNextRules write SetCancelNextRules default False;
    property DrawStaple: Boolean read FDrawStaple write SetDrawStaple default False;
    property GroupIndex: integer read FGroupIndex write FGroupIndex default 0;
    property CollapseFmt: ecString read FCollapseFmt write SetCollapseFmt;
    property SelfClose: Boolean read FSelfClose write SetSelfClose default False;
    // New in v2.20
    property NoEndRule: Boolean read FNoEndRule write SetNoEndRule default False;
    property GrammaRuleName: string read FGrammaRuleName write SetGrammaRuleName;
    property TokenType: integer read FTokenType write SetTokenType default -1;
    property TreeItemStyle: string read GetTreeItemStyle write SetTreeItemStyle;
    property TreeGroupStyle: string read GetTreeGroupStyle write SetTreeGroupStyle;
    property TreeItemImage: integer read FTreeItemImage write SetTreeItemImage default -1;
    property TreeGroupImage: integer read FTreeGroupImage write SetTreeGroupImage default -1;
    // New in 2.40
    property Pen: TPen read FPen write SetPen;
    property UseCustomPen: Boolean read FUseCustomPen write SetUseCustomPen default False;
    property IgnoreAsParent: Boolean read FIgnoreAsParent write SetIgnoreAsParent;
    // New in 2.50
    property AutoCloseMode: TecAutoCloseMode read FAutoCloseMode write SetAutoCloseMode default acmDisabled;
    property AutoCloseText: ecString read FAutoCloseText write SetAutoCloseText;
  end;

  TecBlockRuleCollection = class(TSyntCollection)
  private
    function GetItem(AIndex: integer): TecTagBlockCondition;
  public
    constructor Create;
    function Add: TecTagBlockCondition;
    property Items[Index: integer]: TecTagBlockCondition read GetItem; default;
  end;

  // Token identification rule
  TecTokenRule = class(TRuleCollectionItem)
  private
    FRegExpr: TecRegExpr;
    FTokenType: integer;
    FOnMatchToken: TecMatchTokenEvent;
    FColumnTo: integer;
    FColumnFrom: integer;
    FFirstChars: TecReFirstCharSet; // possible first chars, for dispatch without calling Match()
    function GetExpression: ecString;
    procedure SetExpression(const Value: ecString);
    procedure SetTokenType(const Value: integer);
    procedure SetColumnFrom(const Value: integer);
    procedure SetColumnTo(const Value: integer);
    procedure SetOnMatchToken(const Value: TecMatchTokenEvent); // fires Changed so dispatch caches stay correct
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetItemBaseName: string; override;
    function GetIsInvalid: Boolean; override;
  public
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;
    // compiles the rule's regex now, so Match() never compiles lazily from
    // several parser threads at once (Match() is lock-free)
    procedure PrewarmRegex;
    // recompute the possible-first-chars set of the expression
    procedure UpdateFirstChars;
    function Match(const Source: ecString; Pos: integer): integer;
    property OnMatchToken: TecMatchTokenEvent read FOnMatchToken write SetOnMatchToken;
  published
    property TokenType: integer read FTokenType write SetTokenType default 0;
    property Expression: ecString read GetExpression write SetExpression;
    property ColumnFrom: integer read FColumnFrom write SetColumnFrom;
    property ColumnTo: integer read FColumnTo write SetColumnTo;
  end;

  TecTokenRuleCollection = class(TSyntCollection)
  private
    function GetItem(AIndex: integer): TecTokenRule;
  public
    constructor Create;
    function Add: TecTokenRule;
    property Items[Index: integer]: TecTokenRule read GetItem; default;
  end;

  TecSubAnalyzerRule = class(TRuleCollectionItem)
  private
    FStartRegExpr: TecRegExpr;
    FEndRegExpr: TecRegExpr;
    FSyntAnalyzer: TecSyntAnalyzer;
    FFromTextBegin: Boolean;
    FToTextEnd: Boolean;
    FIncludeBounds: Boolean;
    function GetEndExpression: ecString;
    function GetStartExpression: ecString;
    procedure SetEndExpression(const Value: ecString);
    procedure SetStartExpression(const Value: ecString);
    procedure SetSyntAnalyzer(const Value: TecSyntAnalyzer);
    procedure SetFromTextBegin(const Value: Boolean);
    procedure SetToTextEnd(const Value: Boolean);
    procedure SetIncludeBounds(const Value: Boolean);
  protected
    procedure AssignTo(Dest: TPersistent); override;
    function GetItemBaseName: string; override;
  public
    constructor Create(Collection: TCollection); override;
    destructor Destroy; override;
    function MatchStart(const Source: ecString; Pos: integer): integer;
    function MatchEnd(const Source: ecString; Pos: integer): integer;
    // compile start/end regexes now, so Match*() never compiles lazily
    procedure PrewarmRegexes;
  published
    property StartExpression: ecString read GetStartExpression write SetStartExpression;
    property EndExpression: ecString read GetEndExpression write SetEndExpression;
    property SyntAnalyzer: TecSyntAnalyzer read FSyntAnalyzer write SetSyntAnalyzer;
    property FromTextBegin: Boolean read FFromTextBegin write SetFromTextBegin default False;
    property ToTextEnd: Boolean read FToTextEnd write SetToTextEnd default False;
    property IncludeBounds: Boolean read FIncludeBounds write SetIncludeBounds default False;
  end;

  TecSubAnalyzerRules = class(TSyntCollection)
  private
    function GetItem(AIndex: integer): TecSubAnalyzerRule;
  public
    constructor Create;
    function Add: TecSubAnalyzerRule;
    property Items[Index: integer]: TecSubAnalyzerRule read GetItem; default;
  end;

// *******************************************************************
//  Parser classes
//
// *******************************************************************


// *******************************************************************
//  Syntax analizer for single client
//            container of description objects
// *******************************************************************

  TecTokenList = GRangeList<TecSyntToken>;
  TecSubLexerRanges = GRangeList<TecSubLexerRange>;

  TecOnAddRangeSimple = procedure(AStartIdx, AEndIdx: integer) of object;

  { TecPublicDataFoldRange }

  // Snapshot item of TecPublicData.FoldRanges (analysis doc, P5.3,
  // "array of record" continuation): plain record with the fields of the
  // old TecTextRange object copy. Filled by CopyRangesFold() with a single
  // array allocation, no per-item objects are created/freed.
  // No TecTextRange references are kept: those objects live in the
  // analyzer's FRanges and are freed by any next re-parse (e.g. by
  // UpdateFoldRangesOnChange deleting changed ranges), so object
  // references in a published snapshot dangle very easily, and readers
  // of an older snapshot crashed on them. Rule is the only reference
  // kept: rule objects live with the lexer itself, not with the parse.
  // Parent is the index of the parent item in the same FoldRanges array
  // (-1 for top-level items), so the snapshot is fully self-contained:
  // readers can walk the parent chain at any snapshot age.
  TecPublicDataFoldRange = record
    StartPos: integer;
    StartIdx: integer;
    EndIdx: integer;
    IdentIdx: integer;
    Rule: TecTagBlockCondition;
    Parent: integer; //index of the parent item in the FoldRanges array, -1 = top level
    Index: integer; //creation index, like TecTextRange.Index
    function IsClosed: boolean; //EndIdx <> -1
  end;

  PecPublicDataFoldRange = ^TecPublicDataFoldRange;

  // Published fold-range snapshot: flat array of records instead of a
  // TSortedList of TecTextRange copies (P5.3b).
  TecPublicDataFoldRanges = array of TecPublicDataFoldRange;

  { TecPublicData }

  TecPublicData = class
  public
    Tokens: TecTokenList;
    FoldRanges: TecPublicDataFoldRanges;
    SublexRanges: TecSubLexerRanges;
    TokenIndexer: array of integer;
    LineTo: integer; //index of last parsed line (calculated from Tokens)
    Finished: boolean; //parsing is done until document end
    FinishedPartially: boolean; //parsing is done until (at least) editor's bottom line
    constructor Create;
    destructor Destroy; override;
    procedure Clear;
  end;

  { TecParserResults }

  TecParserResults = class(TTokenHolder)
  private
    FBuffer: TATStringBuffer;
    FOwner: TecSyntAnalyzer;
    FFinished: Boolean;
    FChangeAtLine: integer; //first changed line in editor; -1: not inited yet
    FChangeOccured: boolean;
    FSubLexerBlocks: TecSubLexerRanges;
    FTagList: TecTokenList;
    FCurState: integer;
    FStateChanges: TecStateChanges;
    FLastAnalPos: integer;
    FOnAddRangeSimple: TecOnAddRangeSimple; //Alexey

    function GetLastPos: integer;
    function ExtractTag(var APos: integer; ADisableFolding: Boolean): Boolean;
    function GetTags(AIndex: integer): PecSyntToken;
    function GetSubLexerRangeCount: integer;

    function CheckBracketsClosed(ATokenIndexFrom, ATokenIndexTo, AFinalLevel: integer): boolean; //Alexey
    function CheckBracketsClosed_Curly(ATokenIndexFrom, ATokenIndexTo, AFinalLevel: integer): boolean; //Alexey
    function CheckBracketsClosed_Angle(ATokenIndexFrom, ATokenIndexTo, AFinalLevel: integer): boolean; //Alexey

    //moved to 'private' by Alexey, not needed in CudaText
    property TagCount: integer read GetTokenCount;
    property Tags[Index: integer]: PecSyntToken read GetTags; default;
    property TagStr[Index: integer]: ecString read GetTokenStr;
    property SubLexerRangeCount: integer read GetSubLexerRangeCount;

  protected
    function GetTokenCount: integer; override;
    function GetTokenStr(AIndex: integer): ecString; override;
    function GetTokenStrEx(AIndex: integer; ATags: TecTokenList): ecString;
    //0-based offset of APnt in the own buffer, by CaretToStr (O(1) by
    //the line table); reads the point only: token StartPos/EndPos are
    //stale after a fast-parse splice, points never are
    function OffsetOfPointInBuffer(const APnt: TPoint): integer;
    function GetTokenType(AIndex: integer): integer; override;
    function CloseAtEnd(AStartTagIdx: integer): Boolean; virtual; abstract;
  protected
    function Finished: Boolean; virtual;
    function IsEnabled(ARule: TRuleCollectionItem; AOnlyGlobal: Boolean): Boolean; virtual;
    procedure ApplyStates(ARule: TRuleCollectionItem);
    procedure SaveState;
    procedure RestoreState;
    procedure ClearTokenIndexer; //Alexey
    procedure UpdateTokenIndexer(constref AToken: TecSyntToken); //Alexey
    procedure FindAutoFoldRange(constref AToken: TecSyntToken; ATokenKind: TecTokenKind); //Alexey
    procedure DebugTokenIndexer; //Alexey
    procedure DebugKindIndexer; //Alexey
  public
    //holds indexes of first token overlapping that i-th line ("overlapping" is for multi-line tokens)
    TokenIndexer: array of integer; //Alexey

    //holds enums: first token-kind of i-th line
    KindIndexer: packed array of TecTokenKind; //Alexey

    constructor Create(AOwner: TecSyntAnalyzer; ABuffer: TATStringBuffer);
    destructor Destroy; override;

    procedure Clear; virtual;
    function AnalyzerAtPos(AX, AY: integer; ABlocks: TecSubLexerRanges): TecSyntAnalyzer;
    function ParserStateAtPos(ATokenIndex: integer): integer;

    property Owner: TecSyntAnalyzer read FOwner;
    property Buffer: TATStringBuffer read FBuffer;
    property IsFinished: Boolean read FFinished;
    function TokenIndent(AToken: PecSyntToken): integer; // Alexey
    function TagsSame(AIndex1, AIndex2: integer): boolean; // Alexey
    function TagSameAs(AIndex: integer; const AStr: ecString): boolean; // Alexey
    property ParserState: integer read FCurState write FCurState;
    property OnAddRangeSimple: TecOnAddRangeSimple read FOnAddRangeSimple write FOnAddRangeSimple; // Alexey
  end;

  { TecParserThread }

  TecParserThread = class(TThread)
  private
    FTickParseBegin: QWord;
    FTickParseEnd: QWord;
    procedure ThreadUpdateBuffer;
  public
    An: TecClientSyntAnalyzer;
    procedure ThreadParseDone;
    procedure ThreadProgressFirst;
    procedure ThreadProgressSecond;
    procedure ThreadProgressBoth;
    procedure Execute; override;
    procedure ShowDebugMsg;
    procedure DummyProc;
  end;

  { TecClientSyntAnalyzer }

  TecClientSyntAnalyzer = class(TecParserResults)
  private
    FRanges: TSortedList;
    FOpenedBlocks: TSortedList; // Opened ranges (without end)

    FStartSepRangeAnal: integer;
    FRepeateAnalysis: Boolean;
    //set by Stop(): parsing is cancelled (current pass and pending re-parse),
    //cleared by TextChangedOnLine(); needed to close editor tabs fast,
    //while they are still parsing huge files
    FStopped: Boolean;
    FDataComplete: Boolean;
    FOnParseDone: TecParseDoneEvent;
    FOnProgressFirst: TNotifyEvent;
    FOnProgressSecond: TNotifyEvent;
    FOnProgressBoth: TNotifyEvent;
    FOnUpdateBuffer: TNotifyEvent;
    FOnBlockReopen: TecBlockReopenEvent;
    //scratch of SpliceLineFragment (see SplicedOffsetOfPoint): the edited
    //line and its length delta, for the point-to-offset map of the NEW text
    FSplicePointMapLine: integer;
    FSplicePointMapDelta: integer;

    procedure UpdateFirstLineOfChange(var ALine: integer);
    procedure ClearDataOnChange;
    procedure ClearSublexerRangesFromLine(ALine: integer);
    function GetDisabledFolding: boolean; //Alexey
    function GetRangeCount: integer;
    function GetRanges(AIndex: integer): TecTextRange;
    function GetOpened(AIndex: integer): TecTextRange;
    function GetOpenedCount: integer;
    procedure ClearPublicData;
    procedure UpdatePublicDataCore;
    procedure UpdatePublicDataOnTextChange;
  protected
    procedure AddRange(ARange: TecTextRange);
    procedure AddRangeSimple(AStartIdx, AEndIdx: integer); //Alexey
    function HasOpened(ARule: TRuleCollectionItem; AParent: TecTagBlockCondition; AStrict: Boolean): Boolean;
    function IsEnabled(ARule: TRuleCollectionItem; AOnlyGlobal: Boolean): Boolean; override;
    function Finished: Boolean; override;
    function CloseAtEnd(AStartTagIdx: integer): Boolean; override;
  public
    PublicDataNeedTo: integer; //line index on editor bottom, parser checks that it reached this index
    PublicDataNeedTo2: integer; //the same, but for the paired (splitted) editor
    // Double-buffer scheme (analysis doc, P5.3 "Double-buffer swap"):
    // both buffers are allocated once, in constructor; PublicData is just a
    // reference to one of them, flipped by UpdatePublicDataCore() on every
    // publish. Nothing is created/freed in the publish path: the idle buffer
    // is cleared and refilled, which also keeps the lists' capacity warm,
    // so Assign() does no memory (re)allocation on repeated publishes.
    PublicData: TecPublicData; //points to one of PublicData_A/PublicData_B
    PublicData_A: TecPublicData; //first publish buffer, allocated once
    PublicData_B: TecPublicData; //second publish buffer, allocated once

    FileName: string;
    ParserThread: TecParserThread;
    EventParseNeeded: TEvent;
    EventParseIdle: TEvent;
    CriSecForData: TCriticalSection;
    CriSecForParse: TCriticalSection;

    //True after the whole text was parsed (by the thread or by
    //ParseFragment); False after Stop/Clear/text change
    property DataComplete: Boolean read FDataComplete;

    constructor Create(AOwner: TecSyntAnalyzer; ABuffer: TATStringBuffer;
      AWithThread: Boolean = True);
    destructor Destroy; override;
    procedure Clear; override;
    //synchronous parsing of a short text, in the current thread; only for
    //instances made with AWithThread=False; the parsed data is in the
    //internal structures; call UpdatePublicData(True) after it to get the
    //result in own PublicData (SpliceLineFragment reads the internal
    //data of the fragment directly, without a publish)
    function ParseFragment(const AText: UnicodeString): Boolean;
    //publish the parsed data into PublicData; the parse thread calls it
    //itself at the parse end, only thread-less instances (e.g. tests,
    //which use ParseFragment) need to call it directly
    procedure UpdatePublicData(AParseFinished: boolean);
    //re-parse of one edited line without the thread: replaces tokens of
    //ALine with the result of AFragment (made by ParseFragment);
    //False = not applicable, nothing is changed
    function SpliceLineFragment(AFragment: TecClientSyntAnalyzer; ALine: integer;
      const ANewLineText: UnicodeString; out AReason: string): Boolean;
    //0-based offset of APnt in the NEW text of the last splice: the lines
    //after the edited one (FSplicePointMapLine) shift by
    //FSplicePointMapDelta. Valid only inside SpliceLineFragment (after
    //the checks passed), it is the AMap of TecTagBlockCondition.CheckAtPoints
    //for the block-rule chains below the edited line: their tokens are
    //the tail, whose StartPos/EndPos the splice does not adjust
    function SplicedOffsetOfPoint(const APnt: TPoint): integer;
    function PriorTokenAt(APos: integer): integer;
    function FindTokenAt(APos: integer): integer;

    property OnParseDone: TecParseDoneEvent read FOnParseDone write FOnParseDone;
    property OnProgressFirst: TNotifyEvent read FOnProgressFirst write FOnProgressFirst;
    property OnProgressSecond: TNotifyEvent read FOnProgressSecond write FOnProgressSecond;
    property OnProgressBoth: TNotifyEvent read FOnProgressBoth write FOnProgressBoth;
    property OnUpdateBuffer: TNotifyEvent read FOnUpdateBuffer write FOnUpdateBuffer;
    property OnBlockReopen: TecBlockReopenEvent read FOnBlockReopen write FOnBlockReopen;

    procedure DoParseDone(ATime: integer);
    procedure DoProgressFirst;
    procedure DoProgressSecond;
    procedure DoProgressBoth;

    //below APIs work on PublicData.FoldRanges items by index (ARangeIndex:
    //index in PublicData.FoldRanges): the ranges array and the token list
    //are read from the analyzer's own PublicData field, so callers don't
    //pass them. Callers must hold CriSecForData, like for all PublicData
    //reads (PublicData is swapped only under that lock). Parent-chain walks
    //never touch the analyzer's live TecTextRange objects
    function RangeFormat(const AFmtStr: ecString; ARangeIndex: integer): ecString;
    function GetRangeName(ARangeIndex: integer): ecString;
    function GetRangeGroup(ARangeIndex: integer): ecString;
    function GetCollapsedText(ARangeIndex: integer): ecString;
    procedure Stop;

    procedure TextChangedOnLine(ALine: integer);
    procedure ParseAll(AResetContent: Boolean);
    procedure ParseToPos(APos: integer);
    function ParseInThread: TecParseInThreadResult;
    //procedure CompleteAnalysis;

    function CloseRange(ACond: TecTagBlockCondition; ARefTag: integer): Boolean;
    function DetectTag(ARule: TecTagBlockCondition; ARefTag: integer): Boolean;

    //property OpenCount: integer read GetOpenedCount;
    //property Opened[Index: integer]: TecTextRange read GetOpened;

    property RangeCount: integer read GetRangeCount;
    property Ranges[Index: integer]: TecTextRange read GetRanges;

    procedure CopyRangesFold(var ADest: TecPublicDataFoldRanges);
  end;

  { TLoadableComponent }

  TLoadableComponent = class(TComponent)
  private
    FSkipNewName: Boolean;
    FFileName: string;
    FIgnoreReadErrors: Boolean;
    FSaving: Boolean;
    FCheckExistingName: Boolean;
  protected
    procedure OnReadError(Reader: TReader; const Message: string; var Handled: Boolean); virtual;
  public
    procedure SaveToFile(const AFileName: string); virtual;
    procedure SaveToStream(AStream: TStream); virtual;
    procedure LoadFromFile(const AFileName: string); virtual;
    procedure LoadFromStream(const AStream: TStream); virtual;
  protected
    procedure SetName(const NewName: TComponentName); override;
    property FileName: string read FFileName;
  end;

  TecParseTokenEvent = procedure(AClient: TecParserResults; const AText: ecString; APos: integer;
    var ATokenLength: integer; var ARule: TecTokenRule) of object;

  TecParseProgressEvent = procedure(Sender: TObject; AProgress: integer) of object;

  TecResolveAlias = function(const AAlias: string): TecSyntAnalyzer of object;

  TecLexerApplyThemeEvent = function(
    An: TecSyntAnalyzer;
    out AnNotCorrect: TecSyntAnalyzer): boolean;

  TecSeparateBlocksMode = (sbmUnknown, sbmEnabled, sbmDisabled);

  TecTripleState = (etsStateNone, etsStateFalse, etsStateTrue);

  { dispatch cache for token rules, built once at lexer load / rule
    change time. Parser threads only READ the object pointer (consistent
    snapshot), so parsing stays lock-free. Rebuilds swap in a new object and
    retire the old one (freed when the analyzer dies).
    RuleSets[c] is a bit set (64-bit QWord) of indexes in the TokenRules
    list: bit i is set when rule TokenRules[i] can match when the next
    char is c (c = 0..127), or when c = cTokWide (first char >= #128 or
    end of text). Rules with an unknown first-char set are in every
    bucket. Set bits are iterated in rising order, which preserves the
    original rule order, so first-match-wins semantics are identical.
    QWord holds 64 rules: the most complex public lexer (Markdown) has 48
    token rules; a lexer with >64 rules gets no dispatch (FTokenDisp=nil)
    and GetToken() uses the plain loop. }
  TecTokenDispatch = class
  public
    RuleSets: array[0..cTokWide] of QWord;
  end;

  { dispatch cache for block rules, built once at lexer load / rule
    change time. Parser threads only READ the object pointer (consistent
    snapshot: the flat array and its offsets always match), so parsing
    stays lock-free. Rebuilds swap in a new object and retire the old one
    (freed when the analyzer dies).
    Flat is the concatenation of regions; region r spans
    Flat[Offs[r]..Offs[r+1]-1], region constants are cBlk* above:
    - all rules / all rules minus folding rules
    - per token type 0..31: folding rules / no-folding rules / detecters
    - all detecters (original order)
    Detecters keeps the legacy flat list for FBlockRules_Detecters.
    A rule lands in bucket t when its first condition accepts token type t
    (FFirstCondMask); rules without a mask land in all buckets. Order inside
    every region preserves the original rule order, which keeps
    first-match-wins and CancelNextRules semantics identical. }
  TecBlockDispatch = class
  public
    Flat: array of TecTagBlockCondition;
    Offs: array[0..cBlkOffsCount] of integer;
    Detecters: array of TecTagBlockCondition; // legacy flat list of detecters
  end;

  { TecSyntAnalyzer }

  TecSyntAnalyzer = class(TLoadableComponent)
  private type
    TThemeMappingItem = record
      StrFrom, StrTo: string;
    end;
  private
    FDeleted: Boolean; //Alexey
    FClientList: TFPList;
    FMasters: TFPList; // master lexers, i.e. lexers that use it
    FOnChange: TNotifyEvent;
    FSampleText: TStrings;
    FFormats: TecStylesCollection;
    FTokenRules: TecTokenRuleCollection;
    FBlockRules: TecBlockRuleCollection;
    FBlockRules_Detecters: array of TecTagBlockCondition; //Alexey
    FBlockDisp: TecBlockDispatch;   // nil = not built (hot loops fall back to plain iteration)
    FTokenDisp: TecTokenDispatch;   // nil = not built (GetToken falls back to plain iteration)
    FRetiredDisp: TFPObjectList;    // replaced dispatch objects, freed on Destroy
    FExtentions: string;
    FLexerName: string;
    FCoping: Boolean;
    FSkipSpaces: Boolean;
    FSubAnalyzers: TecSubAnalyzerRules;
    FTokenTypeNames: TStrings;
    FFullRefreshSize: integer;

    FDummyString: string;
    FNotes: TStrings;
    FInternal: boolean;
    FRestartFromLineStart: Boolean;
    FParseEndOfLine: Boolean;
    FGrammaParser: TGrammaAnalyzer;
    FLineComment: ecString;
    FCharset: TFontCharSet;
    FSeparateBlocks: TecSeparateBlocksMode;
    FAlwaysSyncBlockAnal: Boolean;   // Indicates that blocks analysis may after tokens
    FOnGetCollapseRange: TecBoundDefEvent;
    FOnCloseTextRange: TecBoundDefEvent;
    FOnParseToken: TecParseTokenEvent;

    ThemeMappingCount: integer;
    ThemeMappingArray: array[0..40] of TThemeMappingItem;
    SubLexerNames: array[0..12] of string;

    FSupportsDynamicHighlightInited: boolean;
    FSupportsDynamicHighlight: boolean;
    FCurlyBrackets: TecTripleState;

    procedure ReadCodeTemplates(Reader: TReader);
    procedure LoadExtraData(const AFileName: string);
    procedure InitCommentRules;
    procedure SetSampleText(const AValue: TStrings);
    procedure FormatsChanged(Sender: TCollection; Item: TSyntCollectionItem);
    procedure TokenRuleChanged(Sender: TCollection; Item: TSyntCollectionItem);
    procedure BlocksChanged(Sender: TCollection; Item: TSyntCollectionItem);
    procedure SubLexRuleChanged(Sender: TCollection; Item: TSyntCollectionItem);
    // dispatch cache builders (token-type buckets for block rules,
    // first-char buckets for token rules)
    procedure RebuildBlockCaches;
    procedure BuildTokenBuckets;
    procedure SwapBlockDispatch(ADisp: TecBlockDispatch);
    procedure SwapTokenDispatch(ADisp: TecTokenDispatch);
    procedure SetBlockRules(const Value: TecBlockRuleCollection);
    procedure SetTokenRules(const Value: TecTokenRuleCollection);
    procedure SetFormats(const Value: TecStylesCollection);
    function GetUniqueName(const Base: string): string;
    procedure SetSkipSpaces(const Value: Boolean);
    procedure SetSubAnalyzers(const Value: TecSubAnalyzerRules);
    procedure SetTokenTypeNames(const Value: TStrings);
    function GetStyleName(const AName: string; const AStyle: TecSyntaxFormat): string;
    procedure SetNotes(const Value: TStrings);
    procedure SetParseEndOfLine(const Value: Boolean);
    procedure TokenNamesChanged(Sender: TObject);
    procedure CompileGramma;
    procedure SetGrammar(const Value: TGrammaAnalyzer);
    procedure GrammaChanged(Sender: TObject);
    procedure DetectBlockSeparate;
    procedure SetAlwaysSyncBlockAnal(const Value: Boolean);
    function GetSeparateBlocks: Boolean;
    procedure UpdateSpecialKinds; //Alexey
  protected
    function GetToken(AClient: TecParserResults; const Source: ecString;
                       APos: integer; AOnlyGlobal: Boolean): TecSyntToken; virtual;
    procedure HighlightKeywords(AClient: TecParserResults; const Source: ecString;
                       AOnlyGlobal: Boolean); virtual;
    procedure SelectTokenFormat(AClient: TecParserResults; const Source: ecString;
                       ADisableFolding, AOnlyGlobal: Boolean; ATokenIndex: integer = -1); virtual;
    procedure Loaded; override;
    procedure Notification(AComponent: TComponent; AOperation: TOperation); override;
    procedure Change; dynamic;
    property SeparateBlockAnalysis: Boolean read GetSeparateBlocks;
    procedure DefineProperties(Filer: TFiler); override;
  public
    SpecialKinds: array of boolean; //Alexey: holds True for each TokenKind for indent-based folding
    IndentBasedFolding: boolean; //Alexey
    AppliedSyntaxTheme: string; //Alexey, for CudaText; name of applied syntax-theme, e.g. 'Sub'
    AppliedStylesMap: boolean; //Alexey, for CudaLister
    AskedToApplyLexerMap: boolean; //Alexey, for CudaText
    DisableAutoFold: boolean; //Alexey, disables AutoFolding for comments/strings
    FoldingExcludeLastLine: boolean; //auto-exclude last line from folding-range, when more tokens exist on that line

    CommentRangeBegin: string;
    CommentRangeEnd: string;
    CommentFullLinesBegin: string;
    CommentFullLinesEnd: string;
    StylesOfComments: string;
    StylesOfStrings: string;

    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure LoadFromFile(const AFileName: string); override;
    procedure Assign(Source: TPersistent); override;
    //function AddClient(const Client: IecSyntClient; ABuffer: TATStringBuffer): TecClientSyntAnalyzer;
    procedure ClearClientContents;
    procedure UpdateClients;
    function SubLexerName(AIndex: integer): string;
    function ThemeMappingOfStyle(const AName: string): string;

    procedure AddMasterLexer(ASyntAnal: TecSyntAnalyzer);
    procedure RemoveMasterLexer(ASyntAnal: TecSyntAnalyzer);

    property Deleted: Boolean read FDeleted; //Alexey: used by TecLexerList and CudaText
    procedure MarkAsDeleted; //Alexey: used by TecLexerList
    function SupportsDynamicHighlight: boolean;
    function SupportsCurlyBrackets: boolean; //Alexey: for CudaText

    property OnChange: TNotifyEvent read FOnChange write FOnChange;
    property OnGetCollapseRange: TecBoundDefEvent read FOnGetCollapseRange write FOnGetCollapseRange;
    property OnCloseTextRange: TecBoundDefEvent read FOnCloseTextRange write FOnCloseTextRange;
    property OnParseToken: TecParseTokenEvent read FOnParseToken write FOnParseToken;

  published
    property Formats: TecStylesCollection read FFormats write SetFormats;
    property TokenRules: TecTokenRuleCollection read FTokenRules write SetTokenRules;
    property BlockRules: TecBlockRuleCollection read FBlockRules write SetBlockRules;
    property SubAnalyzers: TecSubAnalyzerRules read FSubAnalyzers write SetSubAnalyzers;
    property SampleText: TStrings read FSampleText write SetSampleText;

    property TokenTypeNames: TStrings read FTokenTypeNames write SetTokenTypeNames;
    property Gramma: TGrammaAnalyzer read FGrammaParser write SetGrammar;

    property MarkedBlockStyle: string read FDummyString write FDummyString;
    property SearchMatchStyle: string read FDummyString write FDummyString;
    property CurrentLineStyle: string read FDummyString write FDummyString;
    property DefaultStyleName: string read FDummyString write FDummyString;
    property CollapseStyleName: string read FDummyString write FDummyString;

    property Extentions: string read FExtentions write FExtentions;
    property LexerName: string read FLexerName write FLexerName;

    property SkipSpaces: Boolean read FSkipSpaces write SetSkipSpaces default True;
    property FullRefreshSize: integer read FFullRefreshSize write FFullRefreshSize default 0;
    property Notes: TStrings read FNotes write SetNotes;
    property Internal: boolean read FInternal write FInternal default False;
    property RestartFromLineStart: Boolean read FRestartFromLineStart write FRestartFromLineStart default False;
    property ParseEndOfLine: Boolean read FParseEndOfLine write SetParseEndOfLine default False;
    property LineComment: ecString read FLineComment write FLineComment;
    property Charset: TFontCharSet read FCharset write FCharset; // Alexey
    property AlwaysSyncBlockAnal: Boolean read FAlwaysSyncBlockAnal write SetAlwaysSyncBlockAnal default False;
  end;

  { TLibSyntAnalyzer }

  TLibSyntAnalyzer = class(TecSyntAnalyzer)
  protected
    FParent: TecSyntaxManager;
//    function GetChildParent: TComponent; override;
//    procedure SetName(const NewName: TComponentName); override;
    procedure SetParentComponent(Value: TComponent); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure LoadFromStream(const Stream: TStream); override;
    function GetParentComponent: TComponent; override;
    function HasParent: Boolean; override;
  end;

  TecSyntaxManager = class(TLoadableComponent)
  private
    FList: TFPList;
    FModified: Boolean;
    function GeItem(Index: integer): TecSyntAnalyzer;
    function GetCount: integer;
  protected
    procedure GetChildren(Proc: TGetChildProc; Root: TComponent); override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure OnReadError(Reader: TReader; const Message: string;
                          var Handled: Boolean); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure LoadFromFile(const FileName: string); override;
    procedure SaveToFile(const FileName: string); override;
    function FindAnalyzer(const LexerName: string): TecSyntAnalyzer;
    function AddAnalyzer: TecSyntAnalyzer;
    procedure Clear;
    property AnalyzerCount: integer read GetCount;
    property Analyzers[Index: integer]: TecSyntAnalyzer read GeItem;
    property FileName;
    property Modified: Boolean read FModified write FModified;
  end;

  (*
  TecSyntStyles = class(TLoadableComponent)
  private
    FStyles: TecStylesCollection;
    procedure SetStyles(const Value: TecStylesCollection);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  published
    property Styles: TecStylesCollection read FStyles write SetStyles;
  end;
  *)

var
  EControlOptions: record
    OnLexerParseProgress: TecParseProgressEvent;
    OnLexerResolveAlias: TecResolveAlias;
    OnLexerApplyTheme: TecLexerApplyThemeEvent;

    MaxLinesWhenParserEnablesFolding: integer;
    //how much chars can take %sz0 format
    MaxLengthForSZFormat: integer;

    //if N>1, N (or more) consecutive 'comment' lines make folding-range
    //(works for single-line and multi-line comments)
    AutoFoldComments: integer;

    //if True, several comments separated with an empty line, make several fold-ranges
    AutoFoldComments_BreakOnEmptyLine: boolean;

    IndentFolding_CheckBracketsAreClosed: boolean;

    //fast-path of parsing when changed only 1 line:
    //if the line part before the first touched token is longer, the fragment
    //starts at that token, otherwise at the line begin, so the lexer gets
    //the whole left context of the line
    FastParseMaxLenBeforeToken: integer;
  end;

procedure AppLogException(E: Exception; const AText: string);

// Level of ARanges[APos]: the same value which TecTextRange.Level gave
// for the old object copies. Walks the Parent indexes of the snapshot,
// no live analyzer objects are involved, so it is safe to call for a
// snapshot of any age (even after the analyzer was re-parsed/cleared).
function FoldRangeLevel(const ARanges: TecPublicDataFoldRanges; APos: integer): integer;

var
  EControlErrorLogDir: string = '';
  EControlErrorLogFilename: string = 'econtrol_error.log';


implementation

uses
  Forms, Dialogs, Math,
  ATStringProc;

const
  //all lexers which need indent-based folding, must have this value
  //in range-rules 'Group index' field
  cIndentBasedGroup = 20;
  cIndentBasedGroup2 = 21; //for this id, check "brackets ()[]{} are closed" will not be used

{
const
  SecDefaultTokenTypeNames = 'Unknown' + #10 +
                             'Comment' + #10 +
                             'Id'      + #10 +
                             'Symbol'  + #10 +
                             'String'  + #10 +
                             'Number';
}

procedure _GetIniValue(const SItem: string; out SKey, SValue: string); inline;
var
  N: integer;
begin
  N := Pos('=', SItem);
  if N=0 then
  begin
    SKey := '';
    SValue := '';
  end
  else
  begin
    SKey := Copy(SItem, 1, N-1);
    SValue := Copy(SItem, N+1, MaxInt);
  end;
end;

function _IndentOfBuffer(S: PWideChar; Len: integer): Integer; inline; // Alexey
var
  i: integer;
begin
  Result := 0;
  for i := 0 to Len-1 do
  begin
    case S^ of
      ' ':
        Inc(Result);
      #9:
        Inc(Result, 4);
      else
        Break;
    end;
    Inc(S);
  end;
end;

procedure SetDefaultModifiers(RE: TecRegExpr);
begin
  RE.ModifierI := True;
  RE.ModifierG := True;
  RE.ModifierS := False;
  RE.ModifierM := True;
  RE.ModifierX := True;
  RE.ModifierR := False;
end;

function IsCharSurrogateHigh(ch: WideChar): boolean; inline;
begin
  Result := (Ord(ch) >= $D800) and (Ord(ch) <= $DBFF);
end;

function _IsCharSpaceOrEol(ch: WideChar): boolean; inline;
begin
  case ch of
    ' ', #10:
      Result := True;
    else
      Result := False;
  end;
end;

{ TecParserThread }

procedure TecParserThread.ThreadParseDone;
begin
  An.DoParseDone(FTickParseEnd-FTickParseBegin);
end;

procedure TecParserThread.ThreadProgressFirst;
begin
  An.DoProgressFirst;
end;

procedure TecParserThread.ThreadProgressSecond;
begin
  An.DoProgressSecond;
end;

procedure TecParserThread.ThreadProgressBoth;
begin
  An.DoProgressBoth;
end;

procedure TecParserThread.ThreadUpdateBuffer;
begin
  if Assigned(An.OnUpdateBuffer) then
    An.OnUpdateBuffer(nil);
end;

procedure AppLogException(E: Exception; const AText: string);
var
  f: System.Text;
  SFileName: string;
begin
  if EControlErrorLogDir='' then
  begin
    EControlErrorLogDir := {$ifdef windows} ExtractFileDir(ParamStr(0)) {$else} GetEnvironmentVariable('HOME') {$endif};
    if EControlErrorLogDir='' then Exit;
  end;
  SFileName := EControlErrorLogDir+DirectorySeparator+EControlErrorLogFilename;

  AssignFile(f, SFileName);
  {$Push}
  {$I-}
  Append(f);
  if IOResult<>0 then
    Rewrite(f);
  Writeln(f, '---');
  Writeln(f, 'Date: '+DateTimeToStr(Now));
  if AText<>'' then
    Writeln(f, 'Text: '+AText);
  Writeln(f, 'Exception: '+E.ClassName+', message: '+E.Message);
  DumpExceptionBacktrace(f);
  CloseFile(f);
  {$Pop}
end;

procedure TecParserThread.Execute;
var
  Res: TecParseInThreadResult;
begin
  repeat
    if Terminated then Exit;
    if Application.Terminated then Exit;

    // set PublicData.Finished*, even if we didn't actually finished parsing,
    // to avoid ATSynEdit.Invalidate being blocked
    An.PublicData.Finished := True;
    An.PublicData.FinishedPartially := True;

    //constant in WaitFor() affects how fast 'Close all tabs' will run
    if An.EventParseNeeded.WaitFor(100)<>wrSignaled then
      Continue;

    An.CriSecForParse.Enter;
    try
      An.EventParseIdle.ResetEvent;
      //Synchronize(DummyProc); //otherwise editor is not highlighted
      FTickParseBegin:= GetTickCount64;

      repeat
        if Terminated then Exit;
        if Application.Terminated then Exit;

        try
          An.FChangeOccured := False;
          Synchronize(ThreadUpdateBuffer);
          Res := An.ParseInThread;
          EditorParserExceptionMessage:= '';
        except
          on E: Exception do
          begin
            EditorParserExceptionMessage:= 'Exception: '+E.ClassName+', message: '+E.Message;
            AppLogException(E, 'An.ParseInThread in TecParserThread.Execute');
            Res := eprAppTerminated;
          end;
        end;

        case Res of
          eprNormal:
            begin
              if An.FChangeOccured then
                Continue
              else
                Break;
            end;
          eprAppTerminated:
            Break;
          eprBufferInvalidated:
            Continue;
        end;
      until False;

      FTickParseEnd:= GetTickCount64;
      if not Terminated and not Application.Terminated then
        Synchronize(ThreadParseDone);

      An.EventParseIdle.SetEvent;
    finally
      An.CriSecForParse.Leave;
    end;
  until False;
end;

procedure TecParserThread.ShowDebugMsg;
begin
  Application.MainForm.Caption := Format('file "%s",  %d tokens, %d ranges', [
    An.FileName,
    An.PublicData.Tokens.Count,
    Length(An.PublicData.FoldRanges)
    ]);
end;

procedure TecParserThread.DummyProc;
begin
  //empty
end;

{ TecSubLexerRange }

class operator TecSubLexerRange.=(const a, b: TecSubLexerRange): boolean;
begin
  Result := False;
end;

function TecSubLexerRange.RelationToLine(ALine: integer): TecRangeLineRelation;
begin
  if Range.PointStart.Y > ALine then
    Result := rlrAfterLine
  else
  if Range.PointEnd.Y < ALine then
    Result := rlrBeforeLine
  else
    Result := rlrTouchesLine;
end;

procedure TecSubLexerRange.Reopen;
begin
  Range.EndPos := -1;
  Range.PointEnd.X := -1;
  Range.PointEnd.Y := -1;
  CondEndPos := -1;
end;


{ TecSyntToken }

constructor TecSyntToken.Create(ARule: TRuleCollectionItem;
  AStartPos, AEndPos: integer;
  const APointStart, APointEnd: TPoint);
begin
  Range.StartPos := AStartPos;
  Range.EndPos := AEndPos;
  Range.PointStart := APointStart;
  Range.PointEnd := APointEnd;
  Rule := ARule;
  if Assigned(ARule) then
    TokenType := TecTokenRule(ARule).TokenType
  else
    TokenType := 0;
end;

class operator TecSyntToken.=(const A, B: TecSyntToken): boolean;
begin
  Result := False;
end;

function TecSyntToken.Style: TecSyntaxFormat;
begin
  if Rule = nil then
    Result := nil
  else
    Result := Rule.Style;
end;

{ TecTextRange }

constructor TecTextRange.Create(AStartIdx, AStartPos: integer);
begin
  inherited Create;
  StartPos := AStartPos;
  StartIdx := AStartIdx;
  EndIdx := -1;
  IdentIdx := -1;
  FEndCondIndex := -1;
  Index := -1;
  Rule := nil;
  Parent := nil;
end;

procedure TecTextRange.Assign(R: TecTextRange);
begin
  StartPos := R.StartPos;
  StartIdx := R.StartIdx;
  EndIdx := R.EndIdx;
  IdentIdx := R.IdentIdx;
  Rule := R.Rule;
  Parent := R.Parent;
  Index := R.Index;
  FCondIndex := R.FCondIndex;
  FEndCondIndex := R.FEndCondIndex;
end;

function TecTextRange.GetIsClosed: Boolean;
begin
  Result := EndIdx <> -1;
end;

function TecTextRange.GetKey: integer;
begin
  Result := StartPos;
end;

function TecTextRange.GetLevel: integer;
var prn: TecTextRange;
begin
  prn := Parent;
  Result := 0;
  while prn <> nil do
   begin
     inc(Result);
     prn := prn.Parent;
   end;
end;

{ TecSingleTagCondition }

procedure TecSingleTagCondition.AssignTo(Dest: TPersistent);
var dst: TecSingleTagCondition;
begin
  if Dest is TecSingleTagCondition then
   begin
     dst := Dest as TecSingleTagCondition;
     dst.CondType := CondType;
     dst.TokenTypes := TokenTypes;
     dst.FTagList.Assign(FTagList);
     dst.IgnoreCase := IgnoreCase;
   end;
end;

function TecSingleTagCondition.CheckToken(const Source: ecString; const AToken: PecSyntToken): Boolean;
begin
  Result := CheckTokenAtPoints(Source, AToken, nil);
end;

function TecSingleTagCondition.CheckTokenAtPoints(const Source: ecString;
  const AToken: PecSyntToken; AMap: TecPointToOffset): Boolean;
var
  St, En: integer;
begin
  if not Assigned(AMap) then
    Result := CheckTokenByRange(Source, AToken.TokenType,
      AToken.Range.StartPos + 1, AToken.Range.EndPos - AToken.Range.StartPos)
  else
  begin
    St := AMap(AToken.Range.PointStart);
    En := AMap(AToken.Range.PointEnd);
    Result := CheckTokenByRange(Source, AToken.TokenType, St + 1, En - St);
  end;
end;

function TecSingleTagCondition.CheckTokenByRange(const Source: ecString;
  ATokenType, ASt, ALen: integer): Boolean;
var
  ReObj: TecRegExpr;
  SToken: ecString;
  N, NLineLen, i: integer;
begin
  Result := False;
  if FTokenTypes <> 0 then
  begin
    Result := ((1 shl ATokenType) and FTokenTypes) <> 0;
    if FCondType = tcSkip then Exit;
    if not Result then
    case FCondType of
      tcStrictMask, tcMask, tcEqual:
        Exit;
      tcNotEqual:
        Exit(True);
    end;
  end;

  if FTagList.Count > 0 then
  begin
    if FCondType in [tcMask, tcStrictMask] then
     begin
       UpdateRegexes;

       // trim leading spaces, for lexers which find tokens in indent-based folding
       // TODO: check that such lexers exist
       NLineLen := Length(Source);
       while (ALen > 0) and (ASt <= NLineLen) and IsSpaceChar(Source[ASt]) do
       begin
         Inc(ASt);
         Dec(ALen);
       end;
       SToken := Copy(Source, ASt, ALen);

       for i := 0 to FTagList.Count - 1 do
        begin
          ReObj := TecRegExpr(FRegexes[i]);
          if FCondType = tcMask then
            Result := ReObj.MatchLength(SToken, 1) > 0
          else
            begin
              N := 1;
              Result := ReObj.Match(SToken, N);
              if Result then
                Result := N > Length(SToken);
            end;

          if Result then break;
        end;
     end
     else
     begin
       // Search the sorted TStringList directly by the token's PWideChar
       // buffer: no SToken allocation, no UTF8Encode conversion
       // (P2b: plain TStringList again, items are ASCII in practice;
       // StringList_FindUnicodeBuffer is in ec_Lists)
       if ALen > 0 then
         Result := StringList_FindUnicodeBuffer(TStringList(FTagList), @Source[ASt], ALen, N)
       else
         Result := False;
       if FCondType = tcNotEqual then
         Result := not Result;
     end;
  end
  else
    Result := FCondType <> tcNotEqual;
end;

constructor TecSingleTagCondition.Create(Collection: TCollection);
begin
  inherited;
  FCondType := tcEqual;
  // Plain TStringList (P2b): tag lists hold ASCII keyword strings in
  // practice, so UnicodeString storage is not needed. CheckToken() searches
  // it with StringList_FindUnicodeBuffer() by the token's PWideChar buffer,
  // so no per-call allocation/conversion happens either.
  // TStrings descendant: .lcf streaming (TagList.Strings) is unchanged.
  FTagList := TStringList.Create;
  with FTagList as TStringList do
  begin
    UseLocale := False; //Alexey, makes Find() faster by 30%
    Sorted := True;
    Duplicates := dupIgnore;
    CaseSensitive := True;
    Delimiter := ' ';
    QuoteChar := ' ';
    OnChange := TagListChanged;
  end;
end;

destructor TecSingleTagCondition.Destroy;
begin
  if Assigned(FRegexes) then
    FreeAndNil(FRegexes);
  FreeAndNil(FTagList);
  inherited;
end;

procedure TecSingleTagCondition.SetIgnoreCase(const Value: Boolean);
begin
  (FTagList as TStringList).CaseSensitive := not Value;
end;

function TecSingleTagCondition.GetIgnoreCase: Boolean;
begin
  Result := not (FTagList as TStringList).CaseSensitive;
end;

procedure TecSingleTagCondition.UpdateRegexes;
var
  ReObj: TecRegExpr;
  i: integer;
begin
  if FRegexes = nil then
  begin
    FRegexes := TFPObjectList.Create(True);
    for i := 0 to FTagList.Count - 1 do
    begin
      ReObj := TecRegExpr.Create;
      ReObj.Expression := FTagList[i];
      SetDefaultModifiers(ReObj);
      ReObj.Compile;
      FRegexes.Add(ReObj);
    end;
  end;
end;

procedure TecSingleTagCondition.SetTagList(const Value: TStrings);
begin
  FTagList.DelimitedText := Value.Text; // Delimiter/QuoteChar are set in Create
  Changed(False);
end;

procedure TecSingleTagCondition.SetTokenTypes(const Value: DWORD);
begin
  if FTokenTypes = Value then Exit;
  FTokenTypes := Value;
  Changed(False);
end;

procedure TecSingleTagCondition.SetCondType(const Value: TecTagConditionType);
begin
  if FCondType = Value then Exit;
  FCondType := Value;
  Changed(False);
end;

procedure TecSingleTagCondition.TagListChanged(Sender: TObject);
begin
  Changed(False);
end;

{ TecConditionCollection }

function TecConditionCollection.Add: TecSingleTagCondition;
begin
  Result := (inherited Add) as TecSingleTagCondition;
end;

constructor TecConditionCollection.Create(AOwner: TecTagBlockCondition);
begin
  inherited Create(TecSingleTagCondition);
  FOwner := AOwner;
  PropName := 'Conditions';
end;

function TecConditionCollection.GetItem(AIndex: integer): TecSingleTagCondition;
begin
  Result := TecSingleTagCondition(inherited Items[AIndex]);
end;

function TecConditionCollection.GetOwner: TPersistent;
begin
  Result := FOwner;
end;

procedure TecConditionCollection.Update(AItem: TCollectionItem);
begin
  inherited;
  if Assigned(FOnChange) then FOnChange(Self);
end;

{ TecTagBlockCondition }

constructor TecTagBlockCondition.Create(Collection: TCollection);
begin
  inherited;
  FUsesRegexes := True; // safe default: lock until PrewarmRegexes() proves it is not needed
  FConditions := TecConditionCollection.Create(Self);
  FConditions.OnChange := ConditionsChanged;
  FBlockType := btRangeStart;
  FLinePos := lbTop;
  FDisplayInTree := True;
//  FHighlightPos := cpBound;
  FTokenType := -1;
  FTreeItemImage := -1;
  FTreeGroupImage := -1;
  FPen := TPen.Create;
  FPen.OnChange := ConditionsChanged;
  FCriSec := TCriticalSection.Create;
end;

procedure TecTagBlockCondition.AssignTo(Dest: TPersistent);
var dst: TecTagBlockCondition;
begin
  inherited;
  if Dest is TecTagBlockCondition then
   begin
     dst := Dest as TecTagBlockCondition;
     dst.ConditionList := ConditionList;
     dst.FIdentIndex := IdentIndex;
     dst.FLinePos := LinePos;
     dst.FBlockOffset := BlockOffset;
     dst.FBlockType := BlockType;
     dst.BlockEnd := BlockEnd;
     dst.FEndOfTextClose := FEndOfTextClose;
     dst.FNotCollapsed := FNotCollapsed;
     dst.FSameIdent := FSameIdent;
     dst.Highlight := Highlight;
     dst.InvertColors := InvertColors;
     dst.DisplayInTree := DisplayInTree;
     dst.NameFmt := NameFmt;
     dst.GroupFmt := GroupFmt;
     dst.RefToCondEnd := RefToCondEnd;
     dst.DynHighlight := DynHighlight;
     dst.HighlightPos := HighlightPos;
     dst.DynSelectMin := DynSelectMin;
     dst.CancelNextRules := CancelNextRules;
     dst.DrawStaple := DrawStaple;
     dst.GroupIndex := GroupIndex;
     dst.OnBlockCheck := OnBlockCheck;
     dst.CollapseFmt := CollapseFmt;
     dst.FSelfClose := SelfClose;
     dst.FNoEndRule := NoEndRule;
     dst.GrammaRuleName := GrammaRuleName;
     dst.TokenType := TokenType;
     dst.TreeItemStyle := TreeItemStyle;
     dst.TreeGroupStyle := TreeGroupStyle;
     dst.TreeItemImage := TreeItemImage;
     dst.TreeGroupImage := TreeGroupImage;
     dst.Pen := Pen;
     dst.UseCustomPen := UseCustomPen;
     dst.IgnoreAsParent := IgnoreAsParent;
     dst.AutoCloseText := AutoCloseText;
     dst.AutoCloseMode := AutoCloseMode;
   end;
end;

function TecTagBlockCondition.Check(const Source: ecString;
  ATags: TecClientSyntAnalyzer; ATagIndex: integer; var ARefIndex: integer): Boolean;
begin
  Result := CheckAtPoints(Source, ATags, ATagIndex, ARefIndex, nil);
end;

function TecTagBlockCondition.CheckAtPoints(const Source: ecString;
  ATags: TecClientSyntAnalyzer; ATagIndex: integer; var ARefIndex: integer;
  AMap: TecPointToOffset): Boolean;
var i, offs, idx, skipped, skip_cond, NConditions: integer;
    Cond: TecSingleTagCondition;

  //the condition over the token idx: over AMap when it is set (the token
  //words by the token points), by the token offsets otherwise
  function MatchToken(ACond: TecSingleTagCondition): Boolean;
  begin
    if not Assigned(AMap) then
      Result := ACond.CheckToken(Source, ATags[idx])
    else
      Result := ACond.CheckTokenAtPoints(Source, ATags[idx], AMap);
  end;

begin
  Result := False;
  offs := CheckOffset;
  // the token-type pre-filter for Conditions[0] moved to the callers
  // (TecSyntAnalyzer.RebuildBlockCaches precomputes FFirstCondMask), so the
  // per-rule call overhead is skipped together with the whole Check() call
  if FUsesRegexes then
    FCriSec.Enter;
  try
    skipped := 0;
    skip_cond := 0;
    i := 0;
    NConditions := ConditionList.Count;
    while i < NConditions do
    begin
      idx := ATagIndex - 1 - i - offs - skipped + skip_cond;
      Cond := ConditionList[i];
      if (Cond.CondType = tcSkip) and (i < NConditions - 1)
         and (ConditionList[i+1].CondType <> tcSkip) then
        begin
          inc(i);
          inc(skip_cond);
          Cond := ConditionList[i];
          while (idx >= 0) and not MatchToken(Cond) do
          begin
            if not MatchToken(ConditionList[i - 1]) then
              Exit;
            dec(idx);
            inc(skipped);
          end;
          if idx < 0 then Exit;
        end;
      if (idx < 0) or not MatchToken(Cond) then Exit;
      inc(i);
    end;

    Result := NConditions > 0;
    //if FRefToCondEnd then
    ARefIndex := ATagIndex - NConditions - offs - skipped + skip_cond;
    //else
    //  ARefIndex := ATagIndex - 1 - offs;
  finally
    if FUsesRegexes then
      FCriSec.Leave;
  end;
end;

destructor TecTagBlockCondition.Destroy;
begin
  FreeAndNil(FCriSec);
  FreeAndNil(FConditions);
  FreeAndNil(FPen);
  inherited;
end;

function TecTagBlockCondition.GetItemBaseName: string;
begin
  Result := 'Tag block rule';
end;

function TecTagBlockCondition.GetBlockEndName: string;
var FSynt: TecSyntAnalyzer;
begin
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;

  if csLoading in FSynt.ComponentState then
    Result := FBlockEndName
  else
   if Assigned(FBlockEndCond) then
    Result := FBlockEndCond.DisplayName
   else
    Result := '';
end;

procedure TecTagBlockCondition.SetBlockEndName(const Value: string);
var FSynt: TecSyntAnalyzer;
begin
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;
  if csLoading in FSynt.ComponentState then
    FBlockEndName := Value
  else
    FBlockEndCond := TecTagBlockCondition(TecBlockRuleCollection(Collection).ItemByName(Value));
  Changed(False);
end;

procedure TecTagBlockCondition.Loaded;
var FSynt: TecSyntAnalyzer;
begin
  inherited;
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;
  if FBlockEndName <> '' then
    FBlockEndCond := TecTagBlockCondition(FSynt.FBlockRules.ItemByName(FBlockEndName));
  if FTreeItemStyle <> '' then
    FTreeItemStyleObj := TecSyntaxFormat(FSynt.Formats.ItemByName(FTreeItemStyle));
  if FTreeGroupStyle <> '' then
    FTreeGroupStyleObj := TecSyntaxFormat(FSynt.Formats.ItemByName(FTreeGroupStyle));
  PrewarmRegexes;
end;

function TecTagBlockCondition.CheckOffset: integer;
begin
  Result := 0;
  if FRefToCondEnd then Exit;
  if FIdentIndex < 0 then Result := -FIdentIndex;
  if (FBlockOffset < 0) and (FBlockOffset < FIdentIndex) then
    Result := -FBlockOffset;
end;

procedure TecTagBlockCondition.SetBlockType(const Value: TecTagBlockType);
begin
  if FBlockType = Value then Exit;
  FBlockType := Value;
  if FBlockType in [btTagDetect, btLineBreak] then
   begin
     FBlockOffset := 0;
     FBlockEndCond := nil;
   end;
  Changed(False);
end;

procedure TecTagBlockCondition.SetConditions(
  const Value: TecConditionCollection);
begin
  FConditions.Assign(Value);
end;

procedure TecTagBlockCondition.ConditionsChanged(Sender: TObject);
begin
  PrewarmRegexes;
  UpdateFirstCondMask;
  Changed(False);
end;

procedure TecTagBlockCondition.UpdateFirstCondMask;
// precompute the TokenTypes mask of Conditions[0], so callers can skip
// the rule (without calling Check) when the current token's type cannot
// satisfy the first condition. 0 = pre-filter not possible.
var
  Cond: TecSingleTagCondition;
begin
  FFirstCondMask := 0;
  // rules with the OnBlockCheck event must not be skipped: the event fires
  // for every checked rule, keep the original behavior for them
  if (FConditions.Count > 0) and not Assigned(FOnBlockCheck) and
     (FGrammaRule = nil) and (CheckOffset = 0) then
  begin
    Cond := FConditions[0];
    if (Cond.FTokenTypes <> 0) and
       (Cond.FCondType in [tcStrictMask, tcMask, tcEqual]) then
      FFirstCondMask := Cond.FTokenTypes;
  end;
end;

procedure TecTagBlockCondition.SetOnBlockCheck(const Value: TecBlockCheckEvent);
// fires Changed so the dispatch caches are rebuilt (masked rules with
// events must stay unfiltered)
begin
  if @FOnBlockCheck = @Value then Exit;
  FOnBlockCheck := Value;
  Changed(False);
end;

procedure TecTagBlockCondition.PrewarmRegexes;
var
  i: integer;
  Cond: TecSingleTagCondition;
begin
  FUsesRegexes := False;
  for i := 0 to FConditions.Count - 1 do
  begin
    Cond := FConditions[i];
    if (Cond.CondType in [tcMask, tcStrictMask]) and
       (Cond.TagList.Count > 0) then
    begin
      FUsesRegexes := True;
      Cond.UpdateRegexes; // compile regexes now, at load time; Check() must not compile them lazily
    end;
  end;
end;

procedure TecTagBlockCondition.SetBlockEndCond(
  const Value: TecTagBlockCondition);
begin
  if FBlockEndCond <> Value then
    begin
      FBlockEndCond := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetLinePos(const Value: TecLineBreakPos);
begin
  if FLinePos <> Value then
    begin
      FLinePos := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetIdentIndex(const Value: integer);
begin
  if FIdentIndex <> Value then
    begin
      FIdentIndex := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetBlockOffset(const Value: integer);
begin
  if FBlockOffset <> Value then
    begin
      FBlockOffset := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetEndOfTextClose(const Value: Boolean);
begin
  if FEndOfTextClose <> Value then
    begin
      FEndOfTextClose := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetNotCollapsed(const Value: Boolean);
begin
  if FNotCollapsed <> Value then
    begin
      FNotCollapsed := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetSameIdent(const Value: Boolean);
begin
  if FSameIdent <> Value then
    begin
      FSameIdent := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetHighlight(const Value: Boolean);
begin
  if FHighlight <> Value then
    begin
      FHighlight := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetInvertColors(const Value: Boolean);
begin
  if FInvertColors <> Value then
    begin
      FInvertColors := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetDisplayInTree(const Value: Boolean);
begin
  if FDisplayInTree <> Value then
    begin
      FDisplayInTree := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetCancelNextRules(const Value: Boolean);
begin
  if FCancelNextRules <> Value then
    begin
      FCancelNextRules := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetDynHighlight(
  const Value: TecDynamicHighlight);
begin
  if FDynHighlight <> Value then
    begin
      FDynHighlight := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetDynSelectMin(const Value: Boolean);
begin
  if FDynSelectMin <> Value then
    begin
      FDynSelectMin := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetGroupFmt(const Value: ecString);
begin
  if FGroupFmt <> Value then
    begin
      FGroupFmt := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetHighlightPos(const Value: TecHighlightPos);
begin
  if FHighlightPos <> Value then
    begin
      FHighlightPos := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetNameFmt(const Value: ecString);
begin
  if FNameFmt <> Value then
    begin
      FNameFmt := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetRefToCondEnd(const Value: Boolean);
begin
  if FRefToCondEnd <> Value then
    begin
      FRefToCondEnd := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetDrawStaple(const Value: Boolean);
begin
  if FDrawStaple <> Value then
    begin
      FDrawStaple := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetCollapseFmt(const Value: ecString);
begin
  if FCollapseFmt <> Value then
    begin
      FCollapseFmt := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetSelfClose(const Value: Boolean);
begin
  if FSelfClose <> Value then
    begin
      FSelfClose := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetNoEndRule(const Value: Boolean);
begin
  if FNoEndRule <> Value then
    begin
      FNoEndRule := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetGrammaRuleName(const Value: string);
begin
  if FGrammaRuleName <> Value then
   begin
    FGrammaRuleName := Value;
    FGrammaRule :=
      (TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer).Gramma.ParserRuleByName(Value);
   end;
end;

procedure TecTagBlockCondition.SetTokenType(const Value: integer);
begin
  if FTokenType <> Value then
    begin
      FTokenType := Value;
      Changed(False);
    end;
end;

function TecTagBlockCondition.GetTreeItemStyle: string;
begin
  Result := ValidStyleName(FTreeItemStyle, FTreeItemStyleObj);
end;

procedure TecTagBlockCondition.SetTreeItemStyle(const Value: string);
begin
  ValidSetStyle(Value, FTreeItemStyle, FTreeItemStyleObj);
end;

function TecTagBlockCondition.GetTreeGroupStyle: string;
begin
  Result := ValidStyleName(FTreeGroupStyle, FTreeGroupStyleObj);
end;

procedure TecTagBlockCondition.SetTreeGroupStyle(const Value: string);
begin
  ValidSetStyle(Value, FTreeGroupStyle, FTreeGroupStyleObj);
end;

procedure TecTagBlockCondition.SetTreeGroupImage(const Value: integer);
begin
  if FTreeGroupImage <> Value then
    begin
      FTreeGroupImage := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetTreeItemImage(const Value: integer);
begin
  if FTreeItemImage <> Value then
    begin
      FTreeItemImage := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetPen(const Value: TPen);
begin
  FPen.Assign(Value);
end;

procedure TecTagBlockCondition.SetUseCustomPen(const Value: Boolean);
begin
  if FUseCustomPen <> Value then
    begin
      FUseCustomPen := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetIgnoreAsParent(const Value: Boolean);
begin
  if FIgnoreAsParent <> Value then
    begin
      FIgnoreAsParent := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetAutoCloseText(Value: ecString);
begin
  if Value = sLineBreak then
    Value := '';
  if FAutoCloseText <> Value then
    begin
      FAutoCloseText := Value;
      Changed(False);
    end;
end;

procedure TecTagBlockCondition.SetAutoCloseMode(const Value: TecAutoCloseMode);
begin
  if FAutoCloseMode <> Value then
    begin
      FAutoCloseMode := Value;
      Changed(False);
    end;
end;

{ TecBlockRuleCollection }

function TecBlockRuleCollection.Add: TecTagBlockCondition;
begin
  Result := inherited Add as TecTagBlockCondition;
end;

constructor TecBlockRuleCollection.Create;
begin
  inherited Create(TecTagBlockCondition);
end;

function TecBlockRuleCollection.GetItem(AIndex: integer): TecTagBlockCondition;
begin
  Result := TecTagBlockCondition(inherited Items[AIndex]);
end;

{ TecTokenRule }

procedure TecTokenRule.AssignTo(Dest: TPersistent);
var dst: TecTokenRule;
begin
  inherited;
  if Dest is TecTokenRule then
   begin
    dst := Dest as TecTokenRule;
    dst.FTokenType := FTokenType;
    dst.FRegExpr.Expression := Expression;
    dst.OnMatchToken := OnMatchToken;
    dst.ColumnFrom := ColumnFrom;
    dst.ColumnTo := ColumnTo;
   end;
end;

constructor TecTokenRule.Create(Collection: TCollection);
begin
  inherited;
  FBlock := nil;
  FFormat := nil;
  FRegExpr := TecRegExpr.Create;
  SetDefaultModifiers(FRegExpr);
  // conservative default until the first analysis (rule stays eligible)
  FFirstChars.Any := True;
  FFirstChars.NonAscii := True;
end;

destructor TecTokenRule.Destroy;
begin
  FreeAndNil(FRegExpr);
  inherited;
end;

function TecTokenRule.GetExpression: ecString;
begin
  Result := FRegExpr.Expression;
end;

function TecTokenRule.GetIsInvalid: Boolean;
begin
  Result := FRegExpr.IsInvalid;
end;

function TecTokenRule.GetItemBaseName: string;
begin
  Result := 'Token rule';
end;

function TecTokenRule.Match(const Source: ecString; Pos: integer): integer;
// Lock-free: regex matching does not mutate the compiled regex anymore
// (match state is thread-local in ec_regexpr), and lexer regexes are
// pre-warmed (TecSyntAnalyzer.Loaded / PrewarmRegex), so several parser
// threads can call Match() on the same rule at the same time. Solves
// CudaText issue #3352 without a critical section.
begin
  Result := FRegExpr.MatchLength(Source, Pos);
end;

procedure TecTokenRule.PrewarmRegex;
begin
  FRegExpr.Compile;
  UpdateFirstChars;
end;

procedure TecTokenRule.UpdateFirstChars;
// recompute the possible-first-chars set used by GetToken dispatch.
// Must be called after the expression / modifiers changed (PrewarmRegex
// does it) or at analyzer load time (BuildTokenBuckets does it for all rules).
begin
  // rules with the OnMatchToken event must not be pre-filtered: the event
  // fires for every enabled rule, keep the original behavior for them
  if Assigned(FOnMatchToken) then
  begin
    FFirstChars.Ascii := [];
    FFirstChars.NonAscii := True;
    FFirstChars.Any := True;
    Exit;
  end;
  FRegExpr.CalcFirstChars(FFirstChars);
end;

procedure TecTokenRule.SetOnMatchToken(const Value: TecMatchTokenEvent);
// fires Changed so the dispatch caches are rebuilt (filtered rules with
// events must stay unfiltered)
begin
  if @FOnMatchToken = @Value then Exit;
  FOnMatchToken := Value;
  Changed(False);
end;

procedure TecTokenRule.SetColumnFrom(const Value: integer);
begin
  if FColumnFrom <> Value then
    begin
      FColumnFrom := Value;
      Changed(False);
    end;
end;

procedure TecTokenRule.SetColumnTo(const Value: integer);
begin
  if FColumnTo <> Value then
    begin
      FColumnTo := Value;
      Changed(False);
    end;
end;

procedure TecTokenRule.SetExpression(const Value: ecString);
begin
  try
    FRegExpr.Expression := Value;
  except
    Application.HandleException(Self);
  end;
  Changed(False);
end;

procedure TecTokenRule.SetTokenType(const Value: integer);
begin
  if FTokenType <> Value then
    begin
      FTokenType := Value;
      Changed(False);
    end;
end;

{ TRuleCollectionItem }

function TRuleCollectionItem.ValidStyleName(const AStyleName: string;
  AStyle: TecSyntaxFormat): string;
var FSynt: TecSyntAnalyzer;
begin
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  Result := '';
  if not Assigned(FSynt) then Exit;

  if csLoading in FSynt.ComponentState then
    Result := AStyleName
  else
   if Assigned(AStyle) then
    Result := AStyle.DisplayName;
end;

function TRuleCollectionItem.ValidSetStyle(const AStyleName: string;
  var AStyleField: string; var AStyle: TecSyntaxFormat): string;
var FSynt: TecSyntAnalyzer;
begin
  Result := '';
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;
  if csLoading in FSynt.ComponentState then
    AStyleField := AStyleName
  else
    AStyle := TecSyntaxFormat(FSynt.FFormats.ItemByName(AStyleName));
  Changed(False);
end;

function TRuleCollectionItem.GetStyleName: string;
begin
  Result := ValidStyleName(FStyleName, FFormat);
end;

procedure TRuleCollectionItem.SetStyleName(const Value: string);
begin
  ValidSetStyle(Value, FStyleName, FFormat);
end;

procedure TRuleCollectionItem.Loaded;
var FSynt: TecSyntAnalyzer;
begin
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;
  if FStyleName <> '' then
    FFormat := TecSyntaxFormat(FSynt.FFormats.ItemByName(FStyleName));
  if FBlockName <> '' then
    FBlock := TecTagBlockCondition(FSynt.BlockRules.ItemByName(FBlockName));
end;

function TRuleCollectionItem.GetBlockName: string;
var FSynt: TecSyntAnalyzer;
begin
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;

  if csLoading in FSynt.ComponentState then
    Result := FBlockName
  else
   if Assigned(FBlock) then
    Result := FBlock.DisplayName
   else
    Result := '';
end;

procedure TRuleCollectionItem.SetBlockName(const Value: string);
var FSynt: TecSyntAnalyzer;
begin
  FSynt := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
  if not Assigned(FSynt) then Exit;
  if csLoading in FSynt.ComponentState then
    FBlockName := Value
  else
   begin
//    FBlock := TecTagBlockCondition(FSynt.BlockRules.ItemByName(Value));
    FBlock := TecTagBlockCondition(FSynt.BlockRules.ItemByName(Value));
    Changed(False);
   end;
end;

procedure TRuleCollectionItem.AssignTo(Dest: TPersistent);
var dst: TRuleCollectionItem;
begin
  inherited;
  if Dest is TRuleCollectionItem then
    begin
      dst := Dest as TRuleCollectionItem;
      dst.StyleName := StyleName;
      dst.BlockName := BlockName;
      dst.StrictParent := StrictParent;
      dst.NotParent := NotParent;
      dst.AlwaysEnabled := AlwaysEnabled;
      dst.StatesAbsent := StatesAbsent;
      dst.StatesAdd := StatesAdd;
      dst.StatesRemove := StatesRemove;
      dst.StatesPresent := StatesPresent;
    end;
end;

procedure TRuleCollectionItem.SetNotParent(const Value: Boolean);
begin
  if FNotParent <> Value then
    begin
      FNotParent := Value;
      Changed(False);
    end;
end;

procedure TRuleCollectionItem.SetStrictParent(const Value: Boolean);
begin
  if FStrictParent <> Value then
    begin
      FStrictParent := Value;
      Changed(False);
    end;
end;

procedure TRuleCollectionItem.SetAlwaysEnabled(const Value: Boolean);
begin
  if FAlwaysEnabled <> Value then
    begin
      FAlwaysEnabled := Value;
      Changed(False);
    end;
end;

function TRuleCollectionItem.GetSyntOwner: TecSyntAnalyzer;
begin
  Result := TSyntCollection(Collection).SyntOwner as TecSyntAnalyzer;
end;

procedure TRuleCollectionItem.SetStatesAdd(const Value: integer);
begin
  if FStatesAdd <> Value then
    begin
      FStatesAdd := Value;
      Changed(False);
    end;
end;

procedure TRuleCollectionItem.SetStatesAbsent(const Value: integer);
begin
  if FStatesAbsent <> Value then
    begin
      FStatesAbsent := Value;
      Changed(False);
    end;
end;

procedure TRuleCollectionItem.SetStatesRemove(const Value: integer);
begin
  if FStatesRemove <> Value then
    begin
      FStatesRemove := Value;
      Changed(False);
    end;
end;

procedure TRuleCollectionItem.SetStatesPresent(const Value: integer);
begin
  if FStatesPresent <> Value then
    begin
      FStatesPresent := Value;
      Changed(False);
    end;
end;

{ TecTokenRuleCollection }

function TecTokenRuleCollection.Add: TecTokenRule;
begin
  Result := inherited Add as TecTokenRule;
end;

constructor TecTokenRuleCollection.Create;
begin
  inherited Create(TecTokenRule);
end;

function TecTokenRuleCollection.GetItem(AIndex: integer): TecTokenRule;
begin
  Result := TecTokenRule(inherited Items[AIndex]);
end;

{ TecParserResults }

constructor TecParserResults.Create(AOwner: TecSyntAnalyzer; ABuffer: TATStringBuffer);
begin
  inherited Create;
  if ABuffer = nil then
    raise Exception.Create('TextBuffer not passed to parser');
  FOwner := AOwner;
  FBuffer := ABuffer;
  FTagList := TecTokenList.Create;
  FSubLexerBlocks := TecSubLexerRanges.Create;
  FOwner.FClientList.Add(Self);
  FCurState := 0;
  FStateChanges := TecStateChanges.Create;
  FChangeAtLine := -1;
end;

destructor TecParserResults.Destroy;
begin
  FOwner.FClientList.Remove(Self);
  FreeAndNil(FTagList);
  FreeAndNil(FSubLexerBlocks);
  FreeAndNil(FStateChanges);
  inherited;
end;

procedure TecParserResults.Clear;
begin
  FTagList.Clear;
  FSubLexerBlocks.Clear;
  FStateChanges.Clear;
  FCurState := 0;
  TokenIndexer := nil;
  KindIndexer := nil;
  FChangeAtLine := -1;
end;

function TecParserResults.Finished: Boolean;
begin
  Result := True;
  FFinished := True;
  FChangeAtLine := -1; //fix CudaText issue #4068, reset FChangeAtLine on parsing ending

  // Performs Gramma parsing
  //AnalyzeGramma;
  //FTagList.UpdateIndexer; // Alexey
end;

function TecParserResults.IsEnabled(ARule: TRuleCollectionItem;
  AOnlyGlobal: Boolean): Boolean;
begin
  Result := ARule.Enabled and (not AOnlyGlobal or ARule.AlwaysEnabled) and
            ((ARule.StatesPresent = 0) or ((FCurState and ARule.StatesPresent) = ARule.StatesPresent)) and
            ((ARule.StatesAbsent = 0) or ((FCurState and ARule.StatesAbsent) = 0));
end;

function TecParserResults.GetTokenCount: integer;
begin
  Result := FTagList.Count;
end;

function TecParserResults.GetTags(AIndex: integer): PecSyntToken;
begin
  Result := FTagList.InternalGet(AIndex);
end;

function TecParserResults.GetTokenStrEx(AIndex: integer; ATags: TecTokenList): ecString;
var
  TokenPtr: PecSyntToken;
  NStart, NEnd: integer;
begin
  if AIndex >= 0 then
  begin
    TokenPtr := ATags._GetItemPtr(AIndex);
    //by the token points: token StartPos/EndPos are not adjusted after a
    //fast-parse splice (the tail after the edited line), the points are
    //always valid, and CaretToStr is O(1) by the line table
    NStart := FBuffer.CaretToStr(TokenPtr^.Range.PointStart);
    NEnd := FBuffer.CaretToStr(TokenPtr^.Range.PointEnd);
    Result := FBuffer.SubString(NStart + 1, NEnd - NStart);
  end
  else
    Result := '';
end;

function TecParserResults.OffsetOfPointInBuffer(const APnt: TPoint): integer;
begin
  Result := Buffer.CaretToStr(APnt);
end;

function TecParserResults.GetTokenStr(AIndex: integer): ecString;
begin
  Result := GetTokenStrEx(AIndex, FTagList);
end;

function TecParserResults.TokenIndent(AToken: PecSyntToken): integer; //Alexey
var
  N: integer;
  ch: WideChar;
begin
  Result := 0;
  N := AToken.Range.StartPos+1;
  while N>1 do
  begin
    Dec(N);
    if N > Length(FBuffer.FText) then Exit(0);
    ch := FBuffer.FText[N];
    case ch of
      ' ':
        Inc(Result);
      #9:
        Inc(Result, 4);
      #10,
      #13:
        Break;
      else
        Exit(80);
        {
        if AToken begins not after spaces, return some big value;
        big value is needed for multiline tokens in Python:
        def f():
           s = '''ddd
           dddd
           dddd'''
        }
    end;
  end;
end;

function TecParserResults.TagsSame(AIndex1, AIndex2: integer): boolean; // Alexey
  //
  procedure SkipQuotes(var P: PWideChar; var Len: integer); inline;
  var
    ch: WideChar;
  begin
    ch := P^;
    if (ch='"') or (ch='''') then
      if Len>2 then
      begin
        if ch=P[Len-1] then
        begin
          Inc(P);
          Dec(Len, 2);
        end;
      end;
  end;
  //
var
  T1, T2: PecSyntToken;
  Len1, Len2: integer;
  St1, St2: integer;
  Ptr1, Ptr2: PWideChar;
begin
  T1 := Tags[AIndex1];
  T2 := Tags[AIndex2];
  St1 := T1.Range.StartPos;
  St2 := T2.Range.StartPos;
  Len1 := T1.Range.EndPos - St1;
  Len2 := T2.Range.EndPos - St2;

  Ptr1 := @FBuffer.FText[St1+1];
  Ptr2 := @FBuffer.FText[St2+1];

  // allow to compare "Id" with Id, and 'Id' with Id
  // ie skip quotes; needed for Bash lexer HereDoc
  SkipQuotes(Ptr1, Len1);
  SkipQuotes(Ptr2, Len2);

  if Len1 <> Len2 then
    Exit(False);

  // case-insensitive, like in original EControl compare
  // (used for HTML/XML lexer mostly)
  Result := strlicomp(Ptr1, Ptr2, Len1) = 0;
end;

function TecParserResults.TagSameAs(AIndex: integer; const AStr: ecString): boolean; // Alexey
var
  T: PecSyntToken;
  Len: integer;
  St: integer;
begin
  T := Tags[AIndex];
  St := T.Range.StartPos;
  Len := T.Range.EndPos - St;
  if Len <> Length(AStr) then
    Exit(False);
  // case-sensitive
  Result := strlcomp(
    PWideChar(AStr),
    PWideChar(@FBuffer.FText[St+1]),
    Len) = 0;
end;

function TecParserResults.GetLastPos: integer;
begin
  if FTagList.Count = 0 then
    Result := 1
  else
    Result := FTagList.Last.Range.EndPos + 1;
  if FLastAnalPos > Result then
    Result := FLastAnalPos;
end;

procedure TecParserResults.ClearTokenIndexer;
var
  NCnt, NLastLine, i: integer;
  Token: PecSyntToken;
begin
  NCnt := FTagList.Count;
  if NCnt = 0 then
    NLastLine := -1
  else
  begin
    Token := FTagList.InternalGet(NCnt-1);
    NLastLine := Token.Range.PointEnd.Y;
  end;

  for i := NLastLine + 1 to High(TokenIndexer) do
  begin
    TokenIndexer[i] := -1;
    KindIndexer[i] := etkOther;
  end;
end;

procedure TecParserResults.UpdateTokenIndexer(constref AToken: TecSyntToken);
var
  NNewLen, NPrevLen, NTokenIndex, NLine, NLine2: integer;
  NKind: TecTokenKind;
  i: integer;
  bMultiLineToken, bCheckAutoFold: boolean;
begin
  NNewLen := FBuffer.Count;
  NPrevLen := Length(TokenIndexer);
  if NPrevLen <> NNewLen then
  begin
    SetLength(TokenIndexer, NNewLen);
    SetLength(KindIndexer, NNewLen);
    for i := NPrevLen to NNewLen - 1 do
    begin
      TokenIndexer[i] := -1;
      KindIndexer[i] := etkOther;
    end;
  end;

  NLine := AToken.Range.PointStart.Y;
  NLine2 := AToken.Range.PointEnd.Y;
  if NLine >= NNewLen then Exit;
  bMultiLineToken := NLine2 > NLine;
  bCheckAutoFold := False;

  if Assigned(AToken.Style) then
    NKind := AToken.Style.TokenKind
  else
    NKind := etkOther;

  NTokenIndex := FTagList.Count-1;
  //AToken is first on the line?
  if (TokenIndexer[NLine] < 0) or (NTokenIndex < TokenIndexer[NLine]) then
  begin
    //for all lines of multi-line AToken
    for i := NLine to NLine2 do
    begin
      TokenIndexer[i] := NTokenIndex;
      KindIndexer[i] := NKind;
    end;

    bCheckAutoFold := True;
  end
  else
  begin
    //for next lines of multi-line AToken
    for i := NLine + 1 to NLine2 do
    begin
      TokenIndexer[i] := NTokenIndex;
      KindIndexer[i] := NKind;
    end;

    bCheckAutoFold :=
      bMultiLineToken and
      (NLine2 - NLine + 1 >= EControlOptions.AutoFoldComments);
  end;

  if bCheckAutoFold then
    if (NKind <> etkOther) then
      if (EControlOptions.AutoFoldComments > 1) and Assigned(FOnAddRangeSimple) then
        if not Owner.DisableAutoFold then
          FindAutoFoldRange(AToken, NKind);
end;

procedure TecParserResults.FindAutoFoldRange(constref AToken: TecSyntToken; ATokenKind: TecTokenKind);
  //
  //returns False for good line and for empty line
  function IsBadLine(N: integer): boolean; inline;
  begin
    Result := (TokenIndexer[N]>=0) and ((KindIndexer[N]<>ATokenKind) or (KindIndexer[N]=etkOther));
  end;
  //
  //returns True only for good (non empty) line
  function IsGoodLine(N: integer): boolean; inline;
  begin
    Result := (TokenIndexer[N]>=0) and (KindIndexer[N]=ATokenKind);
  end;
  //
var
  NLineFrom, NLineOld: integer;
  NTokenIndex1, NTokenIndex2: integer;
  LastFrom, LastTo: integer;
  PrevFrom, PrevTo: integer;
begin
  LastFrom := -1;
  LastTo := AToken.Range.PointEnd.Y;

  if {EControlOptions.AutoFoldComments_BreakOnEmptyLine or} (ATokenKind=etkOther) then
    Dec(LastTo);

  //skip empty lines
  while (LastTo>0) and (TokenIndexer[LastTo]<0) do
    Dec(LastTo);

  if LastTo < EControlOptions.AutoFoldComments-1 then exit;

  if IsBadLine(LastTo) then exit;

  NLineFrom := LastTo+1;
  NLineOld := NLineFrom+1;

  repeat
    Dec(NLineFrom);
    Dec(NLineOld);

    if NLineFrom<0 then
    begin
      Inc(NLineFrom);
      Break;
    end;

    //found empty line (without tokens)
    if TokenIndexer[NLineFrom]<0 then
    begin
      if EControlOptions.AutoFoldComments_BreakOnEmptyLine then
      begin
        Inc(NLineFrom);
        Break;
      end
      else
        Continue;
    end;

    if IsBadLine(NLineFrom) then
    begin
      Inc(NLineFrom);
      Break;
    end;

    if NLineFrom=0 then Break;

    NTokenIndex1 := TokenIndexer[NLineFrom];
    NTokenIndex2 := TokenIndexer[NLineOld];
    //allow max 1 AToken per line! 0 is for multi-line comments
    if (NTokenIndex1>=0) and (NTokenIndex2>=0) then
      if NTokenIndex2-NTokenIndex1 > 1 then
      begin
        Inc(NLineFrom);
        Break;
      end;
  until False;

  //move down to 1st non-empty
  while (TokenIndexer[NLineFrom]<0) and (NLineFrom<LastTo) do
    Inc(NLineFrom);

  if IsGoodLine(LastTo) then
  begin
    //find begin/end of previous AutoFold range;
    //we need to find it additionally, for pressing Enter in the middle of big range;
    //and even if LastFrom...LastTo is too small to make a range
    if NLineFrom>0 then
    begin
      PrevFrom := NLineFrom-1;
      //scan up only if line before AToken is empty (do not scan up often)
      if TokenIndexer[PrevFrom]<0 then
      begin
        while (PrevFrom>0) and (TokenIndexer[PrevFrom]<0) do
          Dec(PrevFrom);
        if IsGoodLine(PrevFrom) then
        begin
          PrevTo := PrevFrom;
          while (PrevFrom>0) and IsGoodLine(PrevFrom-1) do
            Dec(PrevFrom);
          if PrevTo-PrevFrom+1 >= EControlOptions.AutoFoldComments then
            FOnAddRangeSimple(TokenIndexer[PrevFrom], TokenIndexer[PrevTo]);
        end;
      end;
    end;

    LastFrom := NLineFrom;
    if LastTo-LastFrom+1 >= EControlOptions.AutoFoldComments then
      FOnAddRangeSimple(TokenIndexer[LastFrom], TokenIndexer[LastTo]);
    //ShowMessage(Format('rng %d..%d', [LastFrom+1, LastTo+1]));
  end;
end;

procedure TecParserResults.DebugTokenIndexer;
var
  S: string;
  i: integer;
begin
  S := '';
  for i := 0 to High(TokenIndexer) do
    S += IntToStr(i) + ':' + IntToStr(TokenIndexer[i])+' ';
  Application.MainForm.Caption := S;
end;

procedure TecParserResults.DebugKindIndexer;
const
  cKind: array[TecTokenKind] of char = ('?', 'C', 'S');
var
  S: string;
  i: integer;
begin
  S := '';
  for i := 0 to High(KindIndexer) do
    S += IntToStr(i) + ':' + cKind[KindIndexer[i]]+' ';
  Application.MainForm.Caption := S;
end;

procedure TecParserResults.SaveState;
var b: Boolean;
    Item: TecStateChange;
    NStateCount: integer;
begin
 NStateCount := FStateChanges.Count;
 if NStateCount = 0 then
   b := FCurState <> 0
 else
   b := FCurState <> FStateChanges._GetItemPtr(NStateCount-1)^.State;
 if b then
 begin
   Item.TokenCount := FTagList.Count;
   Item.State := FCurState;
   FStateChanges.Add(Item);
 end;
end;


function IsFencedChar(ch: WideChar): boolean; inline;
begin
  Result := (ch = '`') or (ch = '~');
end;

function FindFencedBlockAlias(const Src: UnicodeString; APos: integer): string; // Alexey
const
  cFencedNameChars = ['a'..'z', 'A'..'Z', '0'..'9', '_', '.', '-', '+', '#'];
  cFencedNameLen = 20;
var
  SrcLen: integer;
  //
  procedure SkipSpaces;
  begin
    while (APos < SrcLen) and (Src[APos] = ' ') do
      Inc(APos);
  end;
  //
  procedure SkipWordChars;
  begin
    while (APos < SrcLen) and IsWordChar(Src[APos]) do
      Inc(APos);
  end;
  //
var
  chW: WideChar;
  chA: char;
  MarkLen, PosEnd: integer;
  ResultBuf: array[0..cFencedNameLen-1] of char;
begin
  Result := '';
  SrcLen := Length(Src);
  MarkLen := 0;
  while (APos <= SrcLen) and IsFencedChar(Src[APos]) do
  begin
    Inc(MarkLen);
    Inc(APos);
  end;

  // need 3+ backtick/tilde chars
  if MarkLen < 3 then Exit;

  SkipSpaces;

  (*
  // this is not needed yet, Markdown lexer also don't support this. 2021/12.
  // marker can be:
  //   ```lang
  //   ``` lang
  //   ``` { .lang .foo }
  //   ``` { #id .lang .foo }
  if (APos <= SrcLen) and (Src[APos] = '{') then
  begin
    Inc(APos);
    SkipSpaces;
    if (APos <= SrcLen) and (Src[APos] = '#') then
    begin
      Inc(APos);
      SkipWordChars;
      SkipSpaces;
    end;
    if (APos <= SrcLen) and (Src[APos] = '.') then
      Inc(APos);
  end;
  *)

  PosEnd := APos;
  while PosEnd <= SrcLen do
  begin
    chW := Src[PosEnd];
    if Ord(chW) > 127 then Break;
    chA := char(Ord(chW));
    if not (chA in cFencedNameChars) then Break;
    if PosEnd-APos >= cFencedNameLen then Break;
    ResultBuf[PosEnd-APos] := chA;
    Inc(PosEnd);
  end;

  SetString(Result, ResultBuf, PosEnd-APos);
end;

function TecParserResults.ExtractTag(var APos: integer; ADisableFolding: Boolean): Boolean;
// Function returns True if end of the text is reached
var
  Source: ecString;
  //set to True in GetOwnerLexer when it closes a sub-lexer block; the main
  //body re-runs GetOwnerLexer only when the walk result could change
  bSublexerClosed: boolean;

   procedure GetOwnerLexer(out ACurLexer: TecSyntAnalyzer; var ATokenExtracted: Boolean);
   var
       iSubLexer, NMatchLen: integer;
       Sub: PecSubLexerRange;
       AnFinal: TecSyntAnalyzer;
       MarkerPos: integer;
       MarkerChar: WideChar;
       MarkerStr: string;
   begin
    ACurLexer := FOwner;
    for iSubLexer := FSubLexerBlocks.Count - 1 downto 0 do
     begin
       Sub := FSubLexerBlocks.InternalGet(iSubLexer);
       if APos > Sub.Range.StartPos then
        if Sub.Range.EndPos = -1 then
          begin
            // try close sub lexer

            // Alexey: detect fenced code-block
            if Sub.FinalSubAnalyzer <> nil then
              AnFinal := Sub.FinalSubAnalyzer
            else
            begin
              AnFinal := Sub.Rule.SyntAnalyzer;
              MarkerPos := Sub.CondStartPos + 1;
              MarkerChar := Source[MarkerPos];
              if IsFencedChar(MarkerChar) then
              begin
                MarkerStr := FindFencedBlockAlias(Source, MarkerPos);
                if (MarkerStr <> '') and Assigned(EControlOptions.OnLexerResolveAlias) then
                  AnFinal := EControlOptions.OnLexerResolveAlias(MarkerStr);
              end;
              Sub.FinalSubAnalyzer := AnFinal;
            end;

            // Alexey: this is for lexer MDX which has sub-lexer rule from '\{' to '\}'
            // and we need to be sure {} brackets are paired
            if (Sub.Rule.StartExpression = '\{') and
              (Sub.Rule.EndExpression = '\}') then
            begin
              if (Buffer.FText[APos] = '}') and CheckBracketsClosed_Curly(
                 FTagList.FindPriorAt(Sub.Range.StartPos),
                 FTagList.Count - 1,
                 1 {AFinalLevel}) then
                NMatchLen := 2
              else
                NMatchLen := 0;
            end
            else
            if (Sub.Rule.StartExpression = '<') and
              (Sub.Rule.EndExpression = '>') then
            begin
              if (Buffer.FText[APos] = '>') and CheckBracketsClosed_Angle(
                 FTagList.FindPriorAt(Sub.Range.StartPos),
                 FTagList.Count - 1,
                 1 {AFinalLevel}) then
                begin
                  {
                  dirty hack to make MDX lexer highlighting better with <...> JSX blocks:
print(1);
# head
<div className="note"><div className="note">
<div className="note">
<div className="note">
<div className="note">

                  NMatchLen:=1 must be enough, but due to some EControl parser
                  bug it's not enough, so we assign 2 in some cases.
                  EControl bug is: for closing token '>' of sublexer range, parser
                  parses this token '>' using MDX main lexer instead of sublexer.
                  it's visible on the above snippet.
                  }
                  if Buffer.FText[APos+1] = #10 then
                    NMatchLen := 1
                  else
                    NMatchLen := 2;
                end
              else
                NMatchLen := 0;
            end
            else
              NMatchLen := Sub.Rule.MatchEnd(Source, APos);

            if NMatchLen > 0 then
             begin
               //sub-lexer block is closed here: 2nd GetOwnerLexer call must
               //re-run the walk, it can stop at another block
               bSublexerClosed := True;
               if Sub.Rule.IncludeBounds then
                 begin
                   Sub.Range.EndPos := APos - 1 + NMatchLen;
                   Sub.Range.PointEnd := FBuffer.StrToCaret(Sub.Range.EndPos);
                   Sub.CondEndPos := Sub.Range.EndPos;
                   ACurLexer := Sub.FinalSubAnalyzer;
                   if ACurLexer = nil then
                   begin
                     ACurLexer := Sub.Rule.SyntAnalyzer;
                     if ACurLexer = nil then
                       ACurLexer := FOwner;
                   end;
                 end else
                 begin
                   Sub.Range.EndPos := APos - 1;
                   Sub.Range.PointEnd := FBuffer.StrToCaret(Sub.Range.EndPos);
                   Sub.CondEndPos := Sub.Range.EndPos + NMatchLen;

                   // The following block is needed for lexer JavaScript, for sub-lexer rules:
                   //   html`text`
                   //   css`text
                   //   json`text`
                   // Test condition length = 1, otherwise it will be regression: badly parsed Markdown text
                   if (NMatchLen = 1) and (Buffer.FText[APos] = '`') then
                   begin
                     // Advance position past the EndExpression
                     Inc(APos, NMatchLen);
                     FLastAnalPos := APos;

                     // Signal that we extracted a token and should return
                     ATokenExtracted := True;
                     Exit;
                   end;
                 end;
               // Close ranges which belongs to this sub-lexer range
               CloseAtEnd(FTagList.FindPriorAt(Sub.Range.StartPos));
             end else
             begin
               ACurLexer := Sub.FinalSubAnalyzer;
               if ACurLexer = nil then
               begin
                 ACurLexer := Sub.Rule.SyntAnalyzer;
                 if ACurLexer = nil then
                   ACurLexer := FOwner;
               end;
               Exit;
             end;
          end else
       if APos < Sub.Range.EndPos then
         begin
           ACurLexer := Sub.FinalSubAnalyzer;
           if ACurLexer = nil then
           begin
             ACurLexer := Sub.Rule.SyntAnalyzer;
             if ACurLexer = nil then
               ACurLexer := FOwner;
           end;
           Exit;
         end;
    end;
   end;

   procedure CheckIntersect(var CurToken: TecSyntToken);
   var i: integer;
       Sub: PecSubLexerRange;
   begin
    for i := FSubLexerBlocks.Count - 1 downto 0 do
    begin
      Sub := FSubLexerBlocks.InternalGet(i);
      if (CurToken.Range.EndPos > Sub.Range.StartPos) and (CurToken.Range.StartPos < Sub.Range.StartPos) then
       begin
        CurToken.Range.EndPos := Sub.Range.StartPos;
        CurToken.Range.PointEnd := FBuffer.StrToCaret(CurToken.Range.EndPos);
        Exit;
       end;
    end;
   end;

   function CanOpen(ARule: TecSubAnalyzerRule): Boolean;
   var N, NCnt: integer;
       Sub: TecSubLexerRange;
       SubPtr: PecSubLexerRange;
   begin
     Result := IsEnabled(ARule, False) and (ARule.SyntAnalyzer <> nil);
     if not Result then Exit;
     Result := ARule.FromTextBegin and (APos = 1);
     if Result then N := 0 else
                    N := ARule.MatchStart(Source, APos);
     Result := Result or (N > 0);
     if not Result then Exit;
     // To prevent repeated opening
     NCnt := FSubLexerBlocks.Count;
     if NCnt > 0 then
     begin
       SubPtr := FSubLexerBlocks.InternalGet(NCnt - 1);
       if (SubPtr.Range.EndPos = APos - 1) and
          (SubPtr.Rule = ARule) then Exit;
     end;

     ApplyStates(ARule);

     FillChar(sub, SizeOf(sub), 0);
     sub.Rule := ARule;
     sub.CondStartPos := APos - 1;
     if ARule.IncludeBounds then
       sub.Range.StartPos := APos - 1
     else
       sub.Range.StartPos := APos + N - 1;
     sub.Range.PointStart := FBuffer.StrToCaret(sub.Range.StartPos);
     sub.Reopen;
     FSubLexerBlocks.Add(sub);
   end;

   function TryOpenSubLexer(ACurLexer: TecSyntAnalyzer): boolean;
   var i: integer;
       Rule: TecSubAnalyzerRule;
   begin
     Result := False;
     for i := 0 to ACurLexer.SubAnalyzers.Count - 1 do
     begin
       Rule := ACurLexer.SubAnalyzers[i];
       if CanOpen(Rule) then Exit(True);
     end;
     if ACurLexer <> FOwner then
       for i := 0 to FOwner.SubAnalyzers.Count - 1 do
       begin
         Rule := FOwner.SubAnalyzers[i];
         if Rule.AlwaysEnabled and CanOpen(Rule) then Exit(True);
       end;
   end;

var
  CurLexer: TecSyntAnalyzer;
  CurToken: TecSyntToken;
  bTokenExtracted: boolean;
  bEnded: boolean;
  bSublexerOpened: boolean;
  NNextPos: integer;
  NPosBeforeSpaces: integer;
begin
  bTokenExtracted := False;
  bSublexerClosed := False;
  Source := FBuffer.FText;
  GetOwnerLexer(CurLexer, bTokenExtracted);
  if bTokenExtracted then Exit(False);
  if CurLexer=nil then
    raise EParserError.Create('GetOwnerLexer=nil');

  // we had 2 calls of TryOpenSublexer, but this first one is not needed
  //TryOpenSubLexer;

  NPosBeforeSpaces := APos;
  if CurLexer.SkipSpaces then
  begin
    if CurLexer.ParseEndOfLine then
      bEnded := SkipSpacesNoLineBreak(Source, APos)
    else
      bEnded := SkipSpacesAndBreaks(Source, APos);
  end
  else
    bEnded := APos > Length(Source);

  Result := bEnded;
  if Result then Exit;

  bSublexerOpened := TryOpenSubLexer(CurLexer);
  //2nd GetOwnerLexer call is needed only when something changed after the
  //1st call: a sub-lexer block was opened; or a block was closed by the
  //1st call (walk can stop at another block now); or spaces were skipped,
  //so a block's end expression can match at the new position
  if bSublexerOpened or bSublexerClosed or (APos <> NPosBeforeSpaces) then
    GetOwnerLexer(CurLexer, bTokenExtracted);

  if bTokenExtracted then Exit(False);

  if CurLexer=nil then
    raise EParserError.Create('GetOwnerLexer=nil');

  CurToken := FOwner.GetToken(Self, Source, APos, CurLexer <> FOwner);
  if not Buffer.Valid then Exit;

  if (CurLexer <> FOwner) and (CurToken.Range.StartPos < 0) then
  begin
    CurToken := CurLexer.GetToken(Self, Source, APos, False);
    if not Buffer.Valid then Exit;
  end;

  if CurToken.Range.StartPos < 0 then  // no token
   begin
     NNextPos := APos;
     SkipSpacesNoLineBreak(Source, NNextPos); // Alexey: needed for huge space-only lines, where Inc(APos) is very slow
     if NNextPos > APos then
       APos := NNextPos
     else
       Inc(APos);
   end else
   begin
    CheckIntersect(CurToken);
    SaveState;

    // Alexey: Pascal lexer finds surrogate pairs and makes too short tokens (1 wordchar) from them
    if (CurToken.Range.EndPos - CurToken.Range.StartPos = 1) and IsCharSurrogateHigh(Source[APos]) then
    begin
      Inc(CurToken.Range.EndPos);
      Inc(CurToken.Range.PointEnd.X);
    end;

    FTagList.Add(CurToken);
    UpdateTokenIndexer(CurToken);

    if not FOwner.SeparateBlockAnalysis then
     begin
      FOwner.SelectTokenFormat(Self, Source, ADisableFolding, CurLexer <> FOwner);
      if CurLexer <> FOwner then
        CurLexer.SelectTokenFormat(Self, Source, ADisableFolding, False);
     end else
     begin  // Only for first iteration of analysis
      FOwner.HighlightKeywords(Self, Source, CurLexer <> FOwner);
      if CurLexer <> FOwner then
        CurLexer.HighlightKeywords(Self, Source, False);
     end;
    APos := CurToken.Range.EndPos + 1;
   end;
   FLastAnalPos := APos;
end;

function TecParserResults.AnalyzerAtPos(AX, AY: integer; ABlocks: TecSubLexerRanges): TecSyntAnalyzer;
var
  Sub: PecSubLexerRange;
  N: integer;
begin
  Result := FOwner;
  //validate the point like TATStringBuffer.CaretToStr did for the old APos param
  if (AY < 0) or (AY >= FBuffer.Count) or (AX < 0) then Exit;
  //caret after eol: clamp the column like CaretToStr did
  if AX > FBuffer.LineLength(AY) then
    AX := FBuffer.LineLength(AY);
  N := ABlocks.FindPriorAtPoint(AX, AY);
  if N < 0 then Exit;
  Sub := ABlocks.InternalGet(N);
  //the point must be inside the Sub range: PointStart <= point <= PointEnd;
  //'<=' for the end is the point version of 'APos <= EndPos' which fixed CudaText #3933;
  //PointEnd.Y<0 means the Sub is not closed, it holds any point after PointStart
  if ((Sub.Range.PointStart.Y < AY) or
     ((Sub.Range.PointStart.Y = AY) and (Sub.Range.PointStart.X <= AX))) and
     ((Sub.Range.PointEnd.Y < 0) or
     (Sub.Range.PointEnd.Y > AY) or
     ((Sub.Range.PointEnd.Y = AY) and (Sub.Range.PointEnd.X >= AX))) then
  begin
    Result := Sub.FinalSubAnalyzer;
    if Result = nil then
      Result := Sub.Rule.SyntAnalyzer;
  end;
end;

function TecParserResults.GetSubLexerRangeCount: integer;
begin
  Result := FSubLexerBlocks.Count;
end;

function TecParserResults.GetTokenType(AIndex: integer): integer;
begin
  Result := Tags[AIndex].TokenType;
end;

procedure TecParserResults.ApplyStates(ARule: TRuleCollectionItem);
begin
  if ARule.StatesRemove <> 0 then
    FCurState := FCurState and not ARule.StatesRemove;
  if ARule.StatesAdd <> 0 then
    FCurState := FCurState or ARule.StatesAdd;
end;

procedure TecParserResults.RestoreState;
var
  NCount, NTagCount, i: integer;
  StatePtr: PecStateChange;
begin
  NCount := 0;
  NTagCount := TagCount;

  for i := FStateChanges.Count - 1 downto 0 do
  begin
    StatePtr := FStateChanges._GetItemPtr(i);
    if StatePtr^.TokenCount >= NTagCount then
      Inc(NCount)
    else
      Break;
  end;

  if NCount > 0 then
    FStateChanges.DeleteRange(FStateChanges.Count-NCount, FStateChanges.Count-1);

  if FStateChanges.Count > 0 then
    FCurState := FStateChanges.Last.State
  else
    FCurState := 0;
end;

function TecParserResults.ParserStateAtPos(ATokenIndex: integer): integer;
var i: integer;
    Item: TecStateChange;
begin
   for i := FStateChanges.Count - 1 downto 0 do
   begin
     Item := FStateChanges[i];
     if Item.TokenCount <= ATokenIndex then
     begin
       Result := Item.State;
       Exit;
     end;
   end;
   Result := 0;
end;

{ TecClientSyntAnalyzer }

constructor TecClientSyntAnalyzer.Create(AOwner: TecSyntAnalyzer; ABuffer: TATStringBuffer;
  AWithThread: Boolean = True);
begin
  inherited Create(AOwner, ABuffer);

  FRanges := TSortedList.Create(True);
  FOpenedBlocks := TSortedList.Create(False);

  inherited OnAddRangeSimple := AddRangeSimple;

  PublicData_A := TecPublicData.Create;
  PublicData_B := TecPublicData.Create;
  PublicData := PublicData_A;

  CriSecForData := TCriticalSection.Create;
  CriSecForParse := TCriticalSection.Create;

  if AWithThread then
  begin
    //events of the parser thread: an instance without the thread has none
    EventParseNeeded := TEvent.Create(nil, False, False, '');
    EventParseIdle := TEvent.Create(nil, True{ManualReset}, True{Signaled}, '');
    try
      ParserThread := TecParserThread.Create(True);
      ParserThread.An := Self;
      ParserThread.Start;
    except
      //if lot of ui-tabs opened with threads (350+), Win10 x32 memory is ending
      ParserThread := nil;
      raise;
    end;
  end;
end;

destructor TecClientSyntAnalyzer.Destroy;
begin
  FBuffer.Valid := False;

  if Assigned(ParserThread) then
  begin
    ParserThread.Terminate;
    ParserThread.WaitFor;
    FreeAndNil(ParserThread);
  end;

  FreeAndNil(EventParseIdle);
  FreeAndNil(EventParseNeeded);
  FreeAndNil(CriSecForParse);
  FreeAndNil(CriSecForData);

  //buffers are freed with the analyzer; PublicData just points to one of them
  FreeAndNil(PublicData_A);
  FreeAndNil(PublicData_B);
  PublicData := nil;

  FreeAndNil(FRanges);
  FreeAndNil(FOpenedBlocks);
  inherited;
end;

procedure TecClientSyntAnalyzer.Stop;
begin
  //latch the cancellation, so that the parser thread not only aborts the
  //current ParseInThread() pass, but also drops any pending re-parse request
  //(FChangeOccured/EventParseNeeded), which was set by a text change;
  //parsing is re-enabled only by TextChangedOnLine()
  FStopped := True;
  FDataComplete := False;
  FChangeOccured := False;
  if EventParseNeeded <> nil then
    EventParseNeeded.ResetEvent;

  if not IsFinished then
  begin
    FBuffer.Valid := False;
    Sleep(15);
  end;
  FFinished := True;
  //FChangeAtLine := -1; //this causes CudaText issue #3410
end;

procedure TecClientSyntAnalyzer.Clear;
begin
  inherited;
  Stop;

  FRepeateAnalysis := False;
  FTagList.Clear;
  FRanges.Clear;
  FOpenedBlocks.Clear;
  TokenIndexer := nil;
  KindIndexer := nil;

  FFinished := False;
  FStopped := False;
  FDataComplete := False;
  FLastAnalPos := 0;
  FStartSepRangeAnal := 0;

  ClearPublicData;
end;

procedure TecClientSyntAnalyzer.AddRange(ARange: TecTextRange);
begin
  ARange.Index := FRanges.Count;
  FRanges.Add(ARange);
  if FOpenedBlocks.Count > 0 then
    ARange.Parent := TecTextRange(FOpenedBlocks[FOpenedBlocks.Count - 1]);
  if ARange.EndIdx = -1 then
    FOpenedBlocks.Add(ARange);
end;

procedure TecClientSyntAnalyzer.AddRangeSimple(AStartIdx, AEndIdx: integer); //Alexey
var
  Range: TecTextRange;
  TokenPtr: PecSyntToken;
  NCount, NStartPos: integer;
begin
  //must avoid many ranges starting at the same comment beginning: line 5..9, 5..10, 5..11 etc
  NCount := FRanges.Count;
  if NCount>0 then
  begin
    Range := TecTextRange(FRanges[NCount-1]);
    if Range.StartIdx = AStartIdx then
    begin
      Range.EndIdx := AEndIdx;
      exit;
    end;
  end;

  TokenPtr := FTagList.InternalGet(AStartIdx);
  if TokenPtr=nil then exit;
  NStartPos := TokenPtr^.Range.StartPos;

  Range := TecTextRange.Create(AStartIdx, NStartPos);
  Range.EndIdx := AEndIdx;
  AddRange(Range);
end;


function TecClientSyntAnalyzer.CloseRange(ACond: TecTagBlockCondition; ARefTag: integer): Boolean;
var
  Range: TecTextRange;
  iBlock: integer;
  b: boolean;
begin
  for iBlock := FOpenedBlocks.Count - 1 downto 0 do
  begin
   Range := TecTextRange(FOpenedBlocks[iBlock]);
   if Assigned(Range.Rule) then
     begin
       if ACond.BlockType = btRangeStart then
         b := ACond.SelfClose and (Range.Rule = ACond)
       else
         b := (Range.Rule.FBlockEndCond = ACond) or (Range.Rule = ACond.FBlockEndCond);
       if b then
       begin
         if ACond.SameIdent and not TagsSame(ARefTag - ACond.IdentIndex, Range.IdentIdx) then Continue;
         Range.EndIdx := ARefTag - ACond.BlockOffset;
         if (Range.Rule = ACond) and (Range.EndIdx > 0) then Dec(Range.EndIdx); // for self closing
         Range.FEndCondIndex := ARefTag;
         if Assigned(Owner.OnCloseTextRange) then
           Owner.OnCloseTextRange(Self, Range, Range.StartIdx, Range.EndIdx);
         FOpenedBlocks.Delete(iBlock);
         Exit(True);
       end;
     end;
  end;
  Result := False;
end;

function TecClientSyntAnalyzer.HasOpened(ARule: TRuleCollectionItem; AParent: TecTagBlockCondition; AStrict: Boolean): Boolean;
var i: integer;
    prn: TecTagBlockCondition;
begin
  if AStrict then
    begin
      if FOpenedBlocks.Count > 0 then
        begin
          i := FOpenedBlocks.Count - 1;
          prn := TecTextRange(FOpenedBlocks[i]).Rule;
          if (ARule is TecTagBlockCondition) and TecTagBlockCondition(ARule).SelfClose and (prn = ARule) then
            Dec(i);
          repeat
            if i < 0 then
              Exit(False);
            prn := TecTextRange(FOpenedBlocks[i]).Rule;
            Dec(i);
          until (prn = nil) or not prn.IgnoreAsParent;
          Result := prn = AParent;
        end else Result := AParent = nil;
    end
  else
    begin
      Result := True;
      if AParent = nil then Exit;
      for i := FOpenedBlocks.Count - 1 downto 0 do
        if TecTextRange(FOpenedBlocks[i]).Rule = AParent then
          Exit;
      Result := False;
    end;
end;

function TecClientSyntAnalyzer.Finished: Boolean;
var
  Sub: PecSubLexerRange;
  i: integer;
begin
  ////Debugging only!
  //TecParserThread.Synchronize(ParserThread, DebugTokenIndexer);
  //TecParserThread.Synchronize(ParserThread, DebugKindIndexer);

  Result := True;
  if FFinished then Exit;
  inherited Finished;

  // Close SubLexers at the End of Text
  for i := FSubLexerBlocks.Count - 1 downto 0 do
  begin
    Sub := FSubLexerBlocks.InternalGet(i);
    if (Sub.Range.EndPos = -1) and Sub.Rule.ToTextEnd then
     begin
       Sub.Range.EndPos := FBuffer.TextLength{ - 1};
       Sub.Range.PointEnd := Point(
                      FBuffer.LineLength(FBuffer.Count-1),
                      FBuffer.Count-1); //at end
       Sub.CondEndPos := Sub.Range.EndPos;
       //FSubLexerBlocks[i] := Sub; //makes sense if we get record, not pointer to record
     end;
  end;

  if not FBuffer.Valid then
  begin
    FOpenedBlocks.Clear;
    Exit(False);
  end;

  // Close blocks at the end of text
  if not CloseAtEnd(0) then
    Exit(False);

  FOpenedBlocks.Clear; //Alexey

  FRepeateAnalysis := True;
end;

procedure TecClientSyntAnalyzer.ClearPublicData;
var
  OldData, NewData: TecPublicData;
begin
  //double-buffer swap: publish the idle buffer, cleared;
  //no TecPublicData is allocated/freed here
  OldData := PublicData;
  if OldData = PublicData_A then
    NewData := PublicData_B
  else
    NewData := PublicData_A;

  NewData.Clear;

  CriSecForData.Enter;
  try
    PublicData := NewData;
  finally
    CriSecForData.Leave;
  end;
end;

procedure TecClientSyntAnalyzer.UpdatePublicDataCore;
//updating of data for 400Kb file 'torrent.cpp' takes 3-4ms on Alexey's PC,
//so nothing to optimize here,
//CriticalSection is not bad
//
//Double-buffer swap (analysis doc, P5.3): the analyzer owns two buffers,
// PublicData_A/PublicData_B, allocated once. On each publish the idle buffer
// is cleared and filled (before the CriticalSection), then PublicData is
// flipped to it (inside the CriticalSection). The previously published
// buffer becomes the idle one: it is NOT freed, it will be refilled by the
// next call. This removes all allocations/frees of TecPublicData (and its
// inner lists) from the publish path and keeps list capacities warm, so
// Tokens.Assign() etc move data without memory (re)allocation.
var
  TagPtr: PecSyntToken;
  NCount, NLastParsedLine: integer;
  OldData, NewData: TecPublicData;
  //tick: QWord;
begin
  NCount := FTagList.Count;
  if NCount=0 then
  begin
    ClearPublicData;
    Exit;
  end;

  //tick:= GetTickCount64;

  TagPtr := FTagList._GetItemPtr(NCount-1);
  NLastParsedLine := TagPtr^.Range.PointStart.Y;

  //OldData/NewData point to the two buffers, in alternating order
  //on each call
  OldData := PublicData;
  if OldData = PublicData_A then
    NewData := PublicData_B
  else
    NewData := PublicData_A;

  //no NewData.Clear() here: Tokens and SublexRanges are emptied by their
  //Assign(), FoldRanges by CopyRangesFold(), and the rest of the fields is
  //overwritten right below - only the flags need an explicit reset
  NewData.Finished := False;
  NewData.FinishedPartially := False;
  NewData.Tokens.Assign(FTagList);
  CopyRangesFold(NewData.FoldRanges);
  NewData.SublexRanges.Assign(FSubLexerBlocks);
  NewData.TokenIndexer := TokenIndexer;
  NewData.LineTo := NLastParsedLine;

  //code in CriticalSection is minimal, it only changes pointer;
  //the filling (of NewData) is done before
  CriSecForData.Enter;
  try
    PublicData := NewData;
  finally
    CriSecForData.Leave;
  end;

  //OldData is not freed: it stays alive as the fill buffer for the next
  //call (which is also safer for readers that took it under the CriSec)

  //tick:= GetTickCount64-tick;
  //Writeln('UpData: ', IntToStr(tick));
end;

procedure TecClientSyntAnalyzer.UpdatePublicDataOnTextChange;
begin
  UpdatePublicDataCore;
  PublicData.Finished := False;
  PublicData.FinishedPartially := False;
end;

procedure TecClientSyntAnalyzer.UpdatePublicData(AParseFinished: boolean);
var
  bNeedUpdate, bNeedUpdate2: boolean;
  TagPtr: PecSyntToken;
  NCount, NLastParsedLine: integer;
begin
  ////now we don't check .Finished coz it's already set to True before ParseInThread call
  //if PublicData.Finished then Exit;

  NCount := FTagList.Count;
  if NCount=0 then
  begin
    ClearPublicData;
    PublicData.FinishedPartially := True; //fix unpainted editor, when no tokens are placed
    Exit;
  end;

  bNeedUpdate := True;
  bNeedUpdate2 := PublicDataNeedTo2>0;

  if AParseFinished then
  begin
    PublicData.Finished := True;
    PublicData.FinishedPartially := True;
    TagPtr := nil;
    NLastParsedLine := 0;
  end
  else
  begin
    if PublicData.LineTo >= PublicDataNeedTo then
      bNeedUpdate := False;

    if PublicDataNeedTo2 > 0 then
    begin
      if PublicData.LineTo >= PublicDataNeedTo2 then
        bNeedUpdate2 := False;
    end;

    TagPtr := FTagList._GetItemPtr(NCount-1);
    NLastParsedLine := TagPtr^.Range.PointStart.Y;
    if bNeedUpdate then
      bNeedUpdate := (NLastParsedLine >= PublicDataNeedTo);
    if bNeedUpdate2 then
      bNeedUpdate2 := (PublicDataNeedTo2 > 0) and
                      (NLastParsedLine >= PublicDataNeedTo2);
  end;

  if bNeedUpdate or bNeedUpdate2 then
  begin
    UpdatePublicDataCore;
    PublicData.FinishedPartially := True;
  end;

  if Assigned(ParserThread) and not ParserThread.Terminated then
  begin
    if bNeedUpdate and bNeedUpdate2 then
      TThread.Queue(ParserThread, ParserThread.ThreadProgressBoth)
    else
    if bNeedUpdate then
      TThread.Queue(ParserThread, ParserThread.ThreadProgressFirst)
    else
    if bNeedUpdate2 then
      TThread.Queue(ParserThread, ParserThread.ThreadProgressSecond);
  end;
end;

function TecClientSyntAnalyzer.GetDisabledFolding: boolean; //Alexey
begin
  Result := FBuffer.Count > EControlOptions.MaxLinesWhenParserEnablesFolding;
end;

function TecClientSyntAnalyzer.ParseInThread: TecParseInThreadResult; //Alexey
var
  own: TecSyntAnalyzer;
  TempRule: TRuleCollectionItem;
  bSeparateBlocks: boolean;
  bDisableFolding: boolean;
  bEnded: boolean;
  NPos, NTemp, NTagCount, iToken: integer;
  {$ifdef debug_ExtractTag_time}
  tick: QWord;
  {$endif}
begin
  //parsing was cancelled by Stop(): don't reset the stop-flags below,
  //report 'normal finish' so the thread gets idle without re-parsing
  if FStopped then
    Exit(eprNormal);

  Result := eprNormal;
  FBuffer.Valid := True;
  FFinished := False;
  ClearDataOnChange;

  NPos := 0;
  bSeparateBlocks := FOwner.SeparateBlockAnalysis;

  bDisableFolding := GetDisabledFolding;
  if bDisableFolding then
  begin
    FRanges.Clear;
    FOpenedBlocks.Clear;
  end;

  repeat
    if FFinished or FStopped then
      Exit(eprNormal);

    if Application.Terminated then
      Exit(eprAppTerminated);

    if FBuffer = nil then
      Exit(eprBufferInvalidated);

    if not FBuffer.Valid then
      Exit(eprBufferInvalidated);

    NTemp := GetLastPos;
    if NTemp > NPos then
      NPos := NTemp;

    {$ifdef debug_ExtractTag_time}
    tick := GetTickCount64;
    {$endif}

    bEnded := ExtractTag(NPos, bDisableFolding);

    {$ifdef debug_ExtractTag_time}
    tick := GetTickCount64-tick;
    if tick>500 then
    begin
      Writeln('Long getting: '+IntToStr(tick)+' msec for token:');
      Writeln('  str: '+TagStr[TagCount-1]);
      if Assigned(Tags[TagCount-1].Rule) then
        Writeln('  style name: '+Tags[TagCount-1].Rule.StyleName);
    end;
    {$endif}

    if bEnded then
    begin
      //all tokens found, now find blocks (if bSeparateBlocks)
      if bSeparateBlocks then
      begin
        NTagCount := TagCount;

        for iToken := FStartSepRangeAnal + 1 to NTagCount do
        begin
          TempRule := Tags[iToken - 1].Rule;
          if TempRule = nil then Continue;
          own := TempRule.SyntOwner;
          FOwner.SelectTokenFormat(Self, FBuffer.FText, bDisableFolding, own <> FOwner, iToken);
          if own <> FOwner then
            own.SelectTokenFormat(Self, FBuffer.FText, bDisableFolding, False, iToken);

          if Application.Terminated then
            Exit(eprAppTerminated);

          if FStopped then
            Exit(eprNormal);

          if not FBuffer.Valid then
            Exit(eprBufferInvalidated);
        end;
      end;

      if not Finished then
        Exit(eprBufferInvalidated);
      FDataComplete := True;
      UpdatePublicData(True); //after Finished, coz Finished must close Python ranges
    end
    else
    begin
      if not FBuffer.Valid then
        Exit(eprBufferInvalidated);

      //this works when parsing has reached the ed's LineBottom,
      //it updates not-complete PublicData
      UpdatePublicData(False);
    end;
  until False;
end;

procedure TecClientSyntAnalyzer.ParseToPos(APos: integer);
var
  FTempPos: integer;
  bDisableFolding: boolean;
begin
  if FBuffer.TextLength = 0 then Exit;
  if FFinished then Exit;
  FTempPos := GetLastPos;
  bDisableFolding := GetDisabledFolding;

  while FTempPos - 1 <= APos + 1 do
   begin
     if ExtractTag(FTempPos, bDisableFolding) then
     begin
       if not FOwner.SeparateBlockAnalysis then
         Finished;
       Break;
     end;
   end;
end;

procedure TecClientSyntAnalyzer.ClearSublexerRangesFromLine(ALine: integer);
var
  Sub: PecSubLexerRange;
  NIndex: integer;
begin
  if ALine = 0 then
  begin
    FSubLexerBlocks.Clear;
    Exit
  end;

  NIndex := FSubLexerBlocks.FindFirstAtOrAfterLine(ALine);
  if NIndex >= 0 then
    FSubLexerBlocks.ClearFromIndex(NIndex);

  for NIndex := FSubLexerBlocks.Count - 1 downto 0 do
  begin
    Sub := FSubLexerBlocks.InternalGet(NIndex);
    if Sub^.RelationToLine(ALine)=rlrTouchesLine then
      Sub^.Reopen;
  end;
end;

procedure TecClientSyntAnalyzer.UpdateFirstLineOfChange(var ALine: integer);
var
  Sub, Sub2: PecSubLexerRange;
  //Token: PecSyntToken;
  N, NTempIndex: integer;
begin
  if ALine = 0 then Exit;

  //change in sublexer range? get position of that range start. CudaText issue #3882.
  //to support command 'duplicate line' at the end of sublexer range, e.g. in Markdown lexer with fenced blocks.
  if FSubLexerBlocks.Count > 0 then
  begin
    N := FSubLexerBlocks.FindFirstContainingLine(ALine);
    if N >= 0 then
    begin
      Sub := FSubLexerBlocks.InternalGet(N);
      Sub^.Reopen;

      // in PHP blocks / in Markdown fenced blocks, sublexer ranges are duplicated after editing
      // so we must delete 'duplicates'
      if N+1 < FSubLexerBlocks.Count then
      begin
        Sub2 := FSubLexerBlocks.InternalGet(N+1);
        if Sub2.Range.PointStart = Sub.Range.PointStart then
          FSubLexerBlocks.Delete(N+1);
      end;

      // open sub-lexer ranges nested into N-th range and also containing ALine
      // CudaText issue #3973
      for NTempIndex := N+1 to FSubLexerBlocks.Count-1 do
      begin
        Sub := FSubLexerBlocks.InternalGet(NTempIndex);
        case Sub^.RelationToLine(ALine) of
          rlrAfterLine:
            Break;
          rlrTouchesLine:
            Sub^.Reopen;
        end;
      end;
    end;
  end;
end;

procedure TecClientSyntAnalyzer.ClearDataOnChange;
 //
 procedure CleanRangeList(List: TSortedList; IsClosed: Boolean; ATagCount: integer);
 var
   R: TecTextRange;
   i: integer;
 begin
   for i := List.Count - 1 downto 0 do
   begin
     R := TecTextRange(List[i]);
     if (R.FCondIndex >= ATagCount) or (R.StartIdx >= ATagCount) or R.IsClosed and
        ((R.FEndCondIndex >= ATagCount) or (R.EndIdx >= ATagCount)) then
       List.Delete(i);
   end;
 end;
 //
 procedure UpdateFoldRangesOnChange(ATagCount: integer);
 var
   R: TecTextRange;
   NDelta, NTagCountMinusDelta: integer;
   iRange: integer;
 begin
   //delta>0 was added for Python: editing below the block end must enlarge that block to include the new text.
   //but delta>0 breaks HTML lexer: on editing in any place,
   //            text in '<p>texttext</p>' changes style to "misspelled tag property".
   if Owner.IndentBasedFolding then
     NDelta := 1
   else
     NDelta := 0;

   for iRange := FRanges.Count - 1 downto 0 do
   begin
     R := TecTextRange(FRanges[iRange]);

     if (R.FCondIndex >= ATagCount) or
        (R.StartIdx >= ATagCount) then
     begin
       FRanges.Delete(iRange);
     end
     else
     begin
       //even if lexer has indent-based folding, some ranges may be not indent-based,
       //e.g. ranges made by AutoFoldComments
       NTagCountMinusDelta := ATagCount;
       if Assigned(R.Rule) then
         case R.Rule.GroupIndex of
           cIndentBasedGroup,
           cIndentBasedGroup2:
             begin
               NTagCountMinusDelta := Max(0, ATagCount - NDelta);
             end;
         end;

       (*
       how to test for regressions: make Python code:
           if a:
               x
       add 'x' below the 1st 'x'-> lexer must auto-adjust the folding to include all 'x's.
       do the same with C lexer:
           {
             x
           }
       *)
       //1st condition is commented to fix issue in Markdown: editing of 2nd header unfolds previous folded block.
       if //(R.FEndCondIndex >= NTagCountMinusDelta) or
          (R.EndIdx >= NTagCountMinusDelta) then
       begin
         //reopen range: set ending to -1, add to FOpenedBlocks
         R.EndIdx := -1;
         R.FEndCondIndex := -1;
         FOpenedBlocks.Add(R);
         if Assigned(FOnBlockReopen) then
           FOnBlockReopen(Self, FBuffer.StrToCaret(R.StartPos));
       end;
     end;
   end;
 end;
 //
var
  NLine, NTokenIndex, NTagCount: integer;
begin
  if FChangeAtLine < 0 then Exit;
  NLine := FChangeAtLine;
  NTokenIndex := -1;

  if NLine > 0 then
  begin
    UpdateFirstLineOfChange(NLine);

    NTokenIndex := FTagList.PriorAtLine(NLine);
    if NTokenIndex <= 0 then
      NLine := 0;
  end;

  if NLine = 0 then
  begin
    //total clear
    FSubLexerBlocks.Clear;
    FTagList.Clear;
    ClearTokenIndexer;
    FOpenedBlocks.Clear;
    FRanges.Clear;
    FLastAnalPos := 0;
    FStartSepRangeAnal := 0;

    FStateChanges.Clear; //faster than RestoreState
    FCurState := 0;

    UpdatePublicDataOnTextChange;
    Exit
  end;

  ClearSublexerRangesFromLine(NLine);
  FTagList.ClearFromIndex(NTokenIndex);
  ClearTokenIndexer;

  FLastAnalPos := 0;   // Reset current position
  NTagCount := FTagList.Count;
  FStartSepRangeAnal := NTagCount;

  // Remove text ranges from service containers
  CleanRangeList(FOpenedBlocks, False, NTagCount);

  //Alexey: prevent almost hang when user fastly pastes blocks in big file,
  //which gives e.g. 400..800..3000 opened blocks
  if FOpenedBlocks.Count>50 then
    FOpenedBlocks.Clear;

  // Remove text ranges from main storage
  UpdateFoldRangesOnChange(NTagCount);

  // Restore parser state
  RestoreState;

  UpdatePublicDataOnTextChange;
end;

function TecClientSyntAnalyzer.PriorTokenAt(APos: integer): integer;
begin
  Result := FTagList.FindPriorAt(APos);
end;

function TecClientSyntAnalyzer.FindTokenAt(APos: integer): integer;
begin
  Result := FTagList.FindAt(APos);
end;

procedure TecClientSyntAnalyzer.DoParseDone(ATime: integer);
begin
  if Assigned(FOnParseDone) then
    FOnParseDone(Self, ATime);
end;

procedure TecClientSyntAnalyzer.DoProgressFirst;
begin
  if Assigned(FOnProgressFirst) then
    FOnProgressFirst(Self);
end;

procedure TecClientSyntAnalyzer.DoProgressSecond;
begin
  if Assigned(FOnProgressSecond) then
    FOnProgressSecond(Self);
end;

procedure TecClientSyntAnalyzer.DoProgressBoth;
begin
  if Assigned(FOnProgressBoth) then
    FOnProgressBoth(Self);
end;

function TecClientSyntAnalyzer.GetRangeCount: integer;
begin
  Result := FRanges.Count;
end;

function TecClientSyntAnalyzer.GetRanges(AIndex: integer): TecTextRange;
begin
  Result := TecTextRange(FRanges[AIndex]);
end;

function TecClientSyntAnalyzer.ParseFragment(const AText: UnicodeString): Boolean;
var
  NPos, NTagCount, iToken: integer;
  bDisableFolding: boolean;
  TempRule: TRuleCollectionItem;
  own: TecSyntAnalyzer;
begin
  Result := False;
  if ParserThread <> nil then Exit;

  FFinished := True; //so Clear/Stop don't wait
  Clear;
  Buffer.SetupSlow(AText);
  Buffer.Valid := True;
  FFinished := False;
  FStopped := False;
  FChangeAtLine := -1;

  NPos := 0;
  bDisableFolding := GetDisabledFolding;
  while not ExtractTag(NPos, bDisableFolding) do
    if not Buffer.Valid then Exit;

  if FOwner.SeparateBlockAnalysis then
  begin
    NTagCount := TagCount;
    for iToken := FStartSepRangeAnal + 1 to NTagCount do
    begin
      TempRule := Tags[iToken - 1].Rule;
      if TempRule = nil then Continue;
      own := TempRule.SyntOwner;
      FOwner.SelectTokenFormat(Self, FBuffer.FText, bDisableFolding, own <> FOwner, iToken);
      if own <> FOwner then
        own.SelectTokenFormat(Self, FBuffer.FText, bDisableFolding, False, iToken);
    end;
  end;

  if not Finished then Exit;
  FDataComplete := True;
  //no publish here: the fragment is shown nowhere, the caller reads its
  //token data directly (FTagList, CopyRangesFold), a publish would copy
  //all fragment tokens for nothing
  Result := True;
end;

function TecClientSyntAnalyzer.SplicedOffsetOfPoint(const APnt: TPoint): integer;
begin
  Result := Buffer.CaretToStr(APnt);
  if APnt.Y > FSplicePointMapLine then
    Inc(Result, FSplicePointMapDelta);
end;

function TecClientSyntAnalyzer.SpliceLineFragment(AFragment: TecClientSyntAnalyzer;
  ALine: integer; const ANewLineText: UnicodeString; out AReason: string): Boolean;
var
  //data of the nested functions below (the rest of the vars is declared
  //below them, as close to the main body as the compiler allows)
  lMap: array of integer;
  lRelaxWordConds: array of TecSingleTagCondition;
  NTokIndexFirst, NTokIndexLast, NTokIndexDelta: integer;

  //fragment token A vs old token B, AColDelta = column of the fragment
  //begin in the coordinates of the old line. Compared by the line
  //points: the old tokens' StartPos/EndPos can be stale (a previous
  //splice on an earlier line did not adjust them), while PointStart/
  //PointEnd are valid always. All fragment tokens lie on the fragment's
  //edited line (checked below: 'mul_line_token_3'/'4'), all old window
  //tokens lie on ALine ('mul_line_token_1'/'2'), so the columns compare
  function SameTok(constref A: TecSyntToken; AColDelta: integer;
    constref B: TecSyntToken): Boolean;
  begin
    Result := (A.Range.PointStart.X + AColDelta = B.Range.PointStart.X) and
      (A.Range.PointEnd.X + AColDelta = B.Range.PointEnd.X) and
      (A.Rule = B.Rule) and (A.TokenType = B.TokenType);
  end;

  //old token index -> new token index; False if the token is not found
  function MapIdx(AOld: integer; out ANew: integer): Boolean;
  begin
    Result := True;
    ANew := AOld;
    if AOld < 0 then Exit;
    if AOld >= NTokIndexLast then
      ANew := AOld + NTokIndexDelta
    else
    if AOld >= NTokIndexFirst then
    begin
      ANew := lMap[AOld - NTokIndexFirst];
      Result := ANew >= 0;
    end;
  end;

  //count of leading spaces/tabs; ABlank = the line has nothing else
  function LineIndent(const S: UnicodeString; out ABlank: boolean): integer;
  var
    NLen: integer;
  begin
    Result := 0;
    NLen := Length(S);
    while (Result < NLen) and ((S[Result + 1] = ' ') or (S[Result + 1] = #9)) do
      Inc(Result);
    ABlank := Result = NLen;
  end;

  //the token changed its type: is it safe for the block detection? Safe
  //when no condition of any block rule changes its match state over the
  //old and the new token (conditions with a word list, skip-conditions
  //too: their skipped word can change), so no rule chain can begin or
  //stop matching at it. E.g. an inserted letter breaks the word of a
  //keyword token with a special style, and the plain id token matches
  //no word condition. Conditions without a word list (they match by
  //token type only) are accepted on purpose: e.g. in the C++ lexer the
  //func rules check "name(...) {" with type-only Id conditions, and
  //without this exception a letter inserted into the "void" keyword
  //would always go the slow way. The tests (50 lexers, all token kinds,
  //insert/backspace/delete at start/middle/end) compare every fast way
  //result with a full re-parse, and pass for this relaxation
  function TypeChangeSafe(AOldClient: TecClientSyntAnalyzer; AOld: PecSyntToken;
    ANewClient: TecClientSyntAnalyzer; ANew: PecSyntToken): Boolean;
  var
    k: integer;
  begin
    Result := False;
    if (AOld^.TokenType < 0) or (AOld^.TokenType > 31) then Exit;
    if (ANew^.TokenType < 0) or (ANew^.TokenType > 31) then Exit;
    for k := 0 to High(lRelaxWordConds) do
      if lRelaxWordConds[k].CheckTokenAtPoints(AOldClient.Buffer.FText, AOld,
           AOldClient.OffsetOfPointInBuffer) <>
         lRelaxWordConds[k].CheckTokenAtPoints(ANewClient.Buffer.FText, ANew,
           ANewClient.OffsetOfPointInBuffer) then Exit;
    Result := True;
  end;

var
  lTokenList: TecTokenList;
  lRangeList: TecPublicDataFoldRanges;
  lFragUsed: array of boolean;
  lFragTokens: array of TecSyntToken;
  lStateChanges: array of TecStateChange;
  lToken: TecSyntToken;
  lStateChange: TecStateChange;
  lRange: TecTextRange;
  lSubRange: PecSubLexerRange;
  lBlockRule: TecTagBlockCondition;
  lCond: TecSingleTagCondition;
  lSavedTokens: array of TecSyntToken;
  lMapSelf, lMapFrag: TecPointToOffset;
  SOldBufferLine, SPartial, SNewFull: UnicodeString;
  NStartBufOffset, NLenOld, NLenNew, NCommonPrefix, NLenDelta: integer;
  NTokCount, NTokIndexKeep, NTokIndexBeforeEdited, NTokIndexAfterEdited: integer;
  NFragStart, NTokCountCreated, NTokCountInWindow, NPreNew, NSufFrag, NSufOld: integer;
  NColDeltaFrag: integer;
  NRefIdx, NLineY, NLineY2: integer;
  NIndentOld, NIndentNew: integer;
  bFound, bCntChanged: boolean;
  bSomeOld, bSomeNew, bAllOld, bAllNew: boolean;
  bIndentedFolding, bBlankOld, bBlankNew: boolean;
  bDisableFolding: boolean;
  bPrependBreak: boolean;
  i, j, k, idx: integer;

begin
  Result := False;
  AReason := '?';
  if (AFragment = nil) or (AFragment = Self) then
  begin
    AReason := 'nil_or_self';
    Exit;
  end;
  if AFragment.FOwner <> FOwner then
  begin
    AReason := 'bad_owner';
    Exit;
  end;
  if AFragment.ParserThread <> nil then
  begin
    AReason := 'thread_used';
    Exit;
  end;
  if not FFinished then
  begin
    AReason := 'not_finished';
    Exit;
  end;
  //a huge text has folding disabled (GetDisabledFolding:
  //MaxLinesWhenParserEnablesFolding): the main parse checks no folding
  //rules (SelectTokenFormat takes the no-fold region of its dispatch
  //cache, so only the tag-detect rules still fire), builds no fold
  //ranges and no opened blocks. The fold-range checks below are all
  //about data which does not exist then, so they must not reject the
  //splice; the condition-flip check keeps only the tag-detect rules,
  //whose chains still re-style a token below the line
  bDisableFolding := GetDisabledFolding;
  if (FOpenedBlocks.Count > 0) and not bDisableFolding then
  begin
    AReason := 'opened_blocks';
    Exit;
  end;
  if (ALine < 0) or (ALine >= Buffer.Count) then
  begin
    AReason := 'index_buffer';
    Exit;
  end;
  if ALine > High(TokenIndexer) then
  begin
    AReason := 'index_tok_indexer';
    Exit;
  end;
  if ALine > High(KindIndexer) then
  begin
    AReason := 'index_kind_indexer';
    Exit;
  end;

  NStartBufOffset := Buffer.OffsetOfLineIndex(ALine);
  NLenOld := Buffer.LineLength(ALine);
  NLenNew := Length(ANewLineText);
  SOldBufferLine := Buffer.SubString(NStartBufOffset + 1, NLenOld);
  if SOldBufferLine = ANewLineText then Exit(True);

  //line continuation char at the end: tokens of the next line can depend on it
  if (SOldBufferLine<>'') and (SOldBufferLine[Length(SOldBufferLine)]='\') then
  begin
    AReason := 'backslash_old';
    Exit;
  end;
  if (ANewLineText<>'') and (ANewLineText[Length(ANewLineText)]='\') then
  begin
    AReason := 'backslash_new';
    Exit;
  end;

  //indent-based folding (e.g. Python): ends of blocks depend on the
  //indentation of the following lines, which the fragment can't see.
  //The flag is the exact condition: the auto-close of indent-based
  //ranges runs only for a token of a special kind, and the flag is
  //computed from the special token kinds ('^'-prefixed token type
  //names, UpdateSpecialKinds). A lexer with indent-group rules but
  //without such kinds (e.g. Jinja2, Gherkin of the CudaText lexers)
  //has the auto-close inert, so its range ends don't depend on the
  //indentation or on the bracket balance
  bIndentedFolding := FOwner.IndentBasedFolding;
  if bIndentedFolding then
  begin
    NIndentOld := LineIndent(SOldBufferLine, bBlankOld);
    NIndentNew := LineIndent(ANewLineText, bBlankNew);
    if (bBlankOld <> bBlankNew) or
      (not bBlankOld and (NIndentOld <> NIndentNew)) then
    begin
      AReason:= 'indent_change';
      Exit;
    end;
  end;

  //tokens of the line; multi-line tokens are not supported
  NTokCount := FTagList.Count;
  NTokIndexFirst := TokenIndexer[ALine];
  if NTokIndexFirst >= 0 then
  begin
    if (NTokIndexFirst >= NTokCount) or (FTagList.InternalGet(NTokIndexFirst)^.Range.PointStart.Y <> ALine) then
    begin
      AReason := 'mul_line_token_1';
      Exit;
    end;
    NTokIndexLast := NTokIndexFirst;
    while (NTokIndexLast < NTokCount) and (FTagList.InternalGet(NTokIndexLast)^.Range.PointStart.Y <= ALine) do
      Inc(NTokIndexLast);
    if FTagList.InternalGet(NTokIndexLast - 1)^.Range.PointEnd.Y <> ALine then
    begin
      AReason := 'mul_line_token_2';
      Exit;
    end;
  end
  else
  begin
    //line without tokens
    NTokIndexFirst := NTokCount;
    for i := ALine + 1 to High(TokenIndexer) do
      if TokenIndexer[i] >= 0 then
      begin
        NTokIndexFirst := TokenIndexer[i];
        Break;
      end;
    NTokIndexLast := NTokIndexFirst;
  end;

  //common prefix/suffix of the old and new line text -> edited range
  NCommonPrefix := 0;
  while (NCommonPrefix < NLenOld) and (NCommonPrefix < NLenNew) and (SOldBufferLine[NCommonPrefix + 1] = ANewLineText[NCommonPrefix + 1]) do
    Inc(NCommonPrefix);
  {
  NCommonSuffix := 0;
  while (NCommonSuffix < NLenOld - NCommonPrefix) and (NCommonSuffix < NLenNew - NCommonPrefix) and
    (SOldBufferLine[NLenOld - NCommonSuffix] = ANewLineText[NLenNew - NCommonSuffix]) do
    Inc(NCommonSuffix);
  }

  //first token touching the edited range; the window tokens lie on ALine,
  //so their columns compare with NCommonPrefix (the offsets are not read:
  //they can be stale after a previous splice on an earlier line)
  NTokIndexKeep := NTokIndexFirst;
  while (NTokIndexKeep < NTokIndexLast) and (FTagList.InternalGet(NTokIndexKeep)^.Range.PointEnd.X <= NCommonPrefix) do
    Inc(NTokIndexKeep);
  NFragStart := NStartBufOffset;
  if (NTokIndexKeep < NTokIndexLast) and
    (FTagList.InternalGet(NTokIndexKeep)^.Range.PointStart.X > EControlOptions.FastParseMaxLenBeforeToken) then
    NFragStart := NStartBufOffset + FTagList.InternalGet(NTokIndexKeep)^.Range.PointStart.X
  else
    NTokIndexKeep := NTokIndexFirst;

  //SPartial: tail of the new line text + line-break. When the fragment
  //begins at the line begin, the break of the previous line is prepended:
  //token rules with a lookbehind (like "(?<=\s)") must see the same
  //character before the line's first char as they see in the full text,
  //else the fragment tokenizes the line begin differently (e.g. the YAML
  //lexer opens a string at a quote preceded by a line break, but the
  //fragment without the break sees a lone quote, which stays a symbol).
  //Not for the first line of the text (it has no preceding break in the
  //full text either) and not for fragments beginning mid-line (there the
  //preceding char is not a break). NFragStart is one less, so SameTok's
  //column delta below is correct
  bPrependBreak := (NFragStart = NStartBufOffset) and (ALine > 0);
  if bPrependBreak then
  begin
    Dec(NFragStart);
    SPartial := #10 + ANewLineText + #10;
  end
  else
    SPartial := Copy(ANewLineText, NFragStart - NStartBufOffset + 1, NLenNew - (NFragStart - NStartBufOffset)) + #10;
  //column of the fragment begin in the coordinates of the line, for
  //SameTok: with the prepended break the edited line is line 1 of the
  //fragment and its token columns are the line columns (delta 0),
  //without it the line is line 0 and its columns are relative to the
  //fragment begin
  NColDeltaFrag := NFragStart - NStartBufOffset + Ord(bPrependBreak);
  if not AFragment.ParseFragment(SPartial) then
  begin
    AReason := 'parse_error';
    Exit;
  end;
  //a huge text has folding disabled in the main parse
  //(GetDisabledFolding: MaxLinesWhenParserEnablesFolding), so the main
  //analyzer has no fold ranges at all. The fragment analyzer has a few
  //lines, its own GetDisabledFolding is False, so its parse creates
  //ranges - and below they have no main counterpart, which would reject
  //the splice ('frag_used'), while a full re-parse creates no ranges
  //either. Drop them like the main parse does
  if bDisableFolding then
  begin
    AFragment.FRanges.Clear;
    AFragment.FOpenedBlocks.Clear;
  end;
  //read the fragment data directly: no publish of the fragment (it is
  //shown nowhere), FTagList holds the parsed tokens already
  lTokenList := AFragment.FTagList;
  NTokCountCreated := lTokenList.Count;

  //a token captured the appended line-break: multi-line token. With the
  //prepended break the edited line is line 1 of the fragment, so a token
  //on line 0 (the prepended break itself, e.g. for a rule matching the
  //break char, or an "\A"-anchored rule) is rejected too
  for i := 0 to NTokCountCreated - 1 do
  begin
    lToken := lTokenList.InternalGet(i)^;
    if bPrependBreak then
    begin
      if (lToken.Range.PointStart.Y <> 1) or (lToken.Range.PointEnd.Y > 1) then
      begin
        AReason := 'mul_line_token_3';
        Exit;
      end;
    end
    else
      if (lToken.Range.PointStart.Y > 0) or (lToken.Range.PointEnd.Y > 0) then
      begin
        AReason := 'mul_line_token_4';
        Exit;
      end;
  end;

  //Sub-lexer blocks and lexer lStateChanges need the context of previous lines
  if AFragment.PublicData.SublexRanges.Count > 0 then
  begin
    AReason := 'sublexers_exist';
    Exit;
  end;

  //the state after the edited line must not change: the tail tokens are
  //kept as they are, and a changed state (e.g. a broken style-on marker
  //of a state-based lexer, like Markdown italic) would make them stale -
  //a full re-parse would tokenize them differently. The state before the
  //line must be 0 (the fragment parses the line from state 0), and the
  //fragment's final state must equal the state which the old parse
  //tokenized the tail with (the exact check; the old conservative
  //version rejected any non-zero final state)
  if ParserStateAtPos(NTokIndexFirst) <> 0 then
  begin
    AReason := 'state_bad_first';
    Exit;
  end;
  if AFragment.FCurState <> ParserStateAtPos(NTokIndexLast) then
  begin
    AReason := 'state_bad_last';
    Exit;
  end;

  for i := 0 to FSubLexerBlocks.Count - 1 do
  begin
    lSubRange := FSubLexerBlocks.InternalGet(i);
    if lSubRange^.Range.StartPos >= NStartBufOffset + NLenOld then Break;
    if (lSubRange^.Range.EndPos < 0) or (lSubRange^.Range.EndPos >= NStartBufOffset) then
    begin
      AReason := 'sublexers_range';
      Exit;
    end;
  end;

  //tokens from marker rules (multi-line strings, comments, styles,
  //sublexer markers: TecSubAnalyzerRule with a start and end expression)
  //can cross line boundaries: the fragment of one line cannot know
  //whether such a construct was open at the line begin, and whether it
  //really ends at the line end, so any edit on a line with such tokens
  //goes the old way. Both the tokens of the old line and the tokens of
  //the fragment are checked: an edit can break such a construct too,
  //e.g. deleting the "*/" of a comment lets it run to the next lines
  for i := NTokIndexFirst to NTokIndexLast - 1 do
    if FTagList.InternalGet(i)^.Rule is TecSubAnalyzerRule then
    begin
      AReason := 'sublexers_rule_old';
      Exit;
    end;

  for i := 0 to NTokCountCreated - 1 do
    if lTokenList.InternalGet(i)^.Rule is TecSubAnalyzerRule then
    begin
      AReason := 'sublexers_rule_new';
      Exit;
    end;

  //the line and the fragment must agree on having tokens at all. The
  //rule of the LAST token of the line must keep: it is the last chance
  //to catch a construct which continues past the line end in the full
  //text, but stops at the fragment end - a "styled" token of a
  //state-based lexer (Markdown: the edit breaks the style-on marker,
  //the fragment re-parses the line without the style state, its last
  //token becomes a plain one, while the tokens of the next lines keep
  //the stale style), or a $-anchored token rule (a typed quote opens a
  //string which runs to the next lines in the full text, but matches
  //up to the fragment end). For a fragment beginning mid-line (long
  //lines), the rule of its FIRST token must keep too: the text before
  //its begin is cut, so the fragment can tokenize that token
  //differently than the full text (the lookbehind of its rule sees no
  //char). A fragment beginning at the line begin has the full left
  //context (the prepended break, or the text begin for the first
  //line), so its first token may change only from the edit itself,
  //e.g. an edited keyword token loses its tag rule and becomes a
  //plain id ("return" of C++)
  if (NTokIndexLast > NTokIndexFirst) <> (NTokCountCreated > 0) then
  begin
    AReason := 'having_tokens_dif';
    Exit;
  end;

  if NTokCountCreated > 0 then
  begin
    //the rule of the FIRST token of the fragment must keep (only for a
    //fragment beginning mid-line: the text before its begin is cut, so
    //the fragment can tokenize that token differently than the full
    //text, the lookbehind of its rule sees no char). A fragment
    //beginning at the line begin has the full left context (the
    //prepended break, or the text begin for the first line), so its
    //first token may change only from the edit itself. The rule of the
    //LAST token of the line is verified at the end of the checks (the
    //extended-fragment verification below): a changed rule, or any
    //other not-reproduced last token, can be a construct which matched
    //up to the fragment end but continues on the next lines in the
    //full text - e.g. a typed '/' opens a Ruby regexp which runs to
    //the next '/' a dozen lines below, while the one-line fragment
    //tokenizes it as a plain Symbol
    if (NFragStart > NStartBufOffset) and
      (FTagList.InternalGet(NTokIndexKeep)^.Rule <> lTokenList.InternalGet(0)^.Rule) then
      begin
        AReason := 'token_rule_change';
        Exit;
      end;
  end;

  //data for TypeChangeSafe: all block-rule conditions with a word list,
  //skip-conditions too (a changed token can stop being the skipped word)
  SetLength(lRelaxWordConds, 0);
  for i := 0 to FOwner.BlockRules.Count - 1 do
  begin
    lBlockRule := FOwner.BlockRules[i];
    if lBlockRule.BlockType in [btTagDetect, btLineBreak] then Continue;
    for j := 0 to lBlockRule.ConditionList.Count - 1 do
    begin
      lCond := lBlockRule.ConditionList[j];
      if lCond.TagList.Count > 0 then
      begin
        SetLength(lRelaxWordConds, Length(lRelaxWordConds) + 1);
        lRelaxWordConds[High(lRelaxWordConds)] := lCond;
      end;
    end;
  end;

  //tokens before the edited range: the fragment must reproduce them
  //exactly, this proves that the lexer context is not lost. Like the
  //suffix below, the tokens are paired while they are the same: the
  //text boundary of the common prefix can cut a changed token (e.g. an
  //inserted letter merges into a keyword token: the whole text of
  //"const" is inside the common prefix of "consta", but the token
  //changed), so the text boundary is not used
  NTokIndexBeforeEdited := NTokIndexKeep;
  NPreNew := 0;
  while (NTokIndexBeforeEdited < NTokIndexLast) and (NPreNew < NTokCountCreated) and
    SameTok(lTokenList.InternalGet(NPreNew)^, NColDeltaFrag, FTagList.InternalGet(NTokIndexBeforeEdited)^) do
  begin
    Inc(NTokIndexBeforeEdited);
    Inc(NPreNew);
  end;

  NLenDelta := NLenNew - NLenOld;
  NTokIndexDelta := NTokCountCreated - (NTokIndexLast - NTokIndexKeep);
  SetLength(lMap, NTokIndexLast - NTokIndexFirst);
  for i := 0 to High(lMap) do
    lMap[i] := -1;
  for i := NTokIndexKeep to NTokIndexBeforeEdited - 1 do
    lMap[i - NTokIndexFirst] := i;

  //tokens after the edited range: the fragment must reproduce them too,
  //then ranges pointing to them keep valid token indexes. The suffix
  //tokens are paired backward from the line end while they are the same:
  //the text boundary of the common suffix can cut a changed token (e.g.
  //an inserted letter merges into a keyword token: the whole text of
  //"const" is inside the common suffix of "consta", but the token
  //changed), so the text boundary is not used
  NTokIndexAfterEdited := NTokIndexLast;
  NSufFrag := NTokCountCreated;
  while (NTokIndexAfterEdited > NTokIndexBeforeEdited) and (NSufFrag > NPreNew) and
    SameTok(lTokenList.InternalGet(NSufFrag - 1)^, NColDeltaFrag - NLenDelta,
      FTagList.InternalGet(NTokIndexAfterEdited - 1)^) do
  begin
    Dec(NTokIndexAfterEdited);
    Dec(NSufFrag);
  end;
  NSufOld := NTokIndexLast - NTokIndexAfterEdited;
  for i := 0 to NSufOld - 1 do
    lMap[NTokIndexAfterEdited + i - NTokIndexFirst] := NTokIndexKeep + NSufFrag + i;

  //the edited region must keep matching for block rules: their rules match
  //over token sequences, a rule can fire at a token of another line with
  //its condition chain crossing this line (chains match backward from the
  //token the rule fires at), so the chain must keep matching the same
  //tokens. With an equal token count the old and new tokens are compared
  //pairwise (TypeChangeSafe): a chain then keeps matching the same token
  //indexes, and a word condition can change its matching only when it
  //matches the word of the old or of the new token (e.g. a keyword token
  //with a special style becomes a plain id, when a letter is typed inside
  //"const" of C++). A changed token count has no pairwise comparison, so
  //the middle is verified as a whole:
  //- no range may begin on an edited token: its new token index is not
  //  comparable (the ranges beginning on the line are re-detected by the
  //  fragment below, and compared by their mapped start index);
  //- every block-rule condition must see the old and the new middle the
  //  same way: a condition matches some of the old tokens iff it matches
  //  some of the new ones, and a skip condition (it lets a chain skip
  //  over tokens backward) matches all of the old tokens iff it matches
  //  all of the new ones. Then a chain spanning over the edited region
  //  with skip conditions skips over both middles the same way, and an
  //  edit cannot introduce into the middle a new token which a condition
  //  of a chain ending below the line would match (e.g. a typed ':' would
  //  let a "case ... : ... {" chain of the C++ lexer fire over the line).
  //  The chain of every range which begins below the line is re-verified
  //  after the splice (before the function returns), so a chain which
  //  stopped matching makes the splice fail. Conditions without a word
  //  list match by token type only, like in the pairwise case
  //the point-to-offset maps of the word checks below: old tokens over
  //the own buffer (the old full text), fragment tokens over the fragment
  //buffer (its line table addresses its own text)
  lMapSelf := Self.OffsetOfPointInBuffer;
  lMapFrag := AFragment.OffsetOfPointInBuffer;
  bCntChanged := (NTokIndexAfterEdited - NTokIndexBeforeEdited) <> (NSufFrag - NPreNew);
  if not bCntChanged then
  begin
    for i := 0 to NTokIndexAfterEdited - NTokIndexBeforeEdited - 1 do
      if not TypeChangeSafe(Self, FTagList.InternalGet(NTokIndexBeforeEdited + i),
        AFragment, lTokenList.InternalGet(NPreNew + i)) then
        begin
          AReason := 'type_safe_change';
          Exit;
        end;
  end
  else
  begin
    //indent-based folding (Python): the end of an indent-based range is
    //computed over the whole range span - a line with unclosed brackets
    //()[]{} inside the block extends the block end (CheckBracketsClosed),
    //so a changed token count, which can change the bracket balance of
    //the edited line, can move the ends of the ranges below. No ranges
    //exist when the folding is disabled for the huge text
    if bIndentedFolding and not bDisableFolding then
    begin
      AReason := 'indent_based_unclosed';
      Exit;
    end;
    if not bDisableFolding then
    for i := 0 to FRanges.Count - 1 do
    begin
      lRange := TecTextRange(FRanges[i]);
      if (lRange.StartIdx >= NTokIndexBeforeEdited) and (lRange.StartIdx < NTokIndexAfterEdited) then
      begin
        AReason := 'range_bad';
        Exit;
      end;
    end;
    for i := 0 to FOwner.BlockRules.Count - 1 do
    begin
      lBlockRule := FOwner.BlockRules[i];
      if lBlockRule.BlockType = btLineBreak then Continue;
      //folding is disabled for the huge text: the main parse checks no
      //range rules, so their conditions cannot change anything - only
      //the tag-detect rules still fire and re-style tokens (the same
      //filter as SelectTokenFormat makes with ADisableFolding)
      if bDisableFolding and
         (lBlockRule.BlockType in [btRangeStart, btRangeEnd]) then Continue;
      for j := 0 to lBlockRule.ConditionList.Count - 1 do
      begin
        lCond := lBlockRule.ConditionList[j];
        bSomeOld := False;
        bAllOld := True;
        for k := NTokIndexBeforeEdited to NTokIndexAfterEdited - 1 do
          if lCond.CheckTokenAtPoints(Buffer.FText, FTagList.InternalGet(k), lMapSelf) then
            bSomeOld := True
          else
            bAllOld := False;
        bSomeNew := False;
        bAllNew := True;
        for k := NPreNew to NSufFrag - 1 do
          if lCond.CheckTokenAtPoints(AFragment.Buffer.FText, lTokenList.InternalGet(k), lMapFrag) then
            bSomeNew := True
          else
            bAllNew := False;
        if (bSomeOld <> bSomeNew) or
           ((lCond.CondType = tcSkip) and (bAllOld <> bAllNew)) then
           begin
             AReason := 'range_skip';
             Exit;
           end;
      end;
    end;
  end;

  //a range must not END on an edited token: such a block can begin on
  //another line, the fragment of one line cannot re-verify its end. A
  //block beginning on an edited token is ok: the fragment re-detects
  //it and the check of the fragment ranges below compares them.
  //No ranges exist when the folding is disabled for the huge text
  if not bDisableFolding then
  for i := 0 to FRanges.Count - 1 do
  begin
    lRange := TecTextRange(FRanges[i]);
    if (lRange.EndIdx >= NTokIndexBeforeEdited) and (lRange.EndIdx < NTokIndexAfterEdited) then
    begin
      AReason := 'range_1';
      Exit;
    end;
    if (lRange.IdentIdx >= NTokIndexBeforeEdited) and (lRange.IdentIdx < NTokIndexAfterEdited) then
    begin
      AReason := 'range_2';
      Exit;
    end;
    if (lRange.FCondIndex >= NTokIndexBeforeEdited) and (lRange.FCondIndex < NTokIndexAfterEdited) then
    begin
      AReason := 'range_3';
      Exit;
    end;
    if (lRange.FEndCondIndex >= NTokIndexBeforeEdited) and (lRange.FEndCondIndex < NTokIndexAfterEdited) then
    begin
      AReason := 'range_4';
      Exit;
    end;
  end;

  //window tokens lMap to the fragment tokens with the same index, so
  //ranges beginning on them keep valid token indexes. Only for an equal
  //token count: a changed count has no pairwise mapping, and no range
  //may have a landmark in the middle (checked above: no range begins on
  //an edited token, and the landmark checks rejected the other indexes)
  if not bCntChanged then
    for i := 0 to NTokIndexAfterEdited - NTokIndexBeforeEdited - 1 do
      lMap[NTokIndexBeforeEdited + i - NTokIndexFirst] := NTokIndexKeep + NPreNew + i;

  //all ranges must keep valid token indexes. No ranges exist when the
  //folding is disabled for the huge text
  if not bDisableFolding then
  for i := 0 to FRanges.Count - 1 do
  begin
    lRange := TecTextRange(FRanges[i]);
    if not MapIdx(lRange.StartIdx, idx) then
    begin
      AReason := 'map_index_start';
      Exit;
    end;
    if not MapIdx(lRange.EndIdx, idx) then
    begin
      AReason := 'map_index_end';
      Exit;
    end;
    if not MapIdx(lRange.IdentIdx, idx) then
    begin
      AReason := 'map_index_ident';
      Exit;
    end;
    if not MapIdx(lRange.FCondIndex, idx) then
    begin
      AReason := 'map_index_cond';
      Exit;
    end;
    if not MapIdx(lRange.FEndCondIndex, idx) then
    begin
      AReason := 'map_index_cond_end';
      Exit;
    end;
  end;

  //blocks beginning in the replaced part: the fragment must find the same ones.
  //No ranges exist when the folding is disabled for the huge text, the
  //fragment's ones are dropped above
  //read the fragment data directly: no publish of the fragment, the same
  //copy CopyRangesFold does for a publish, into a local array
  AFragment.CopyRangesFold(lRangeList);
  SetLength(lFragUsed, Length(lRangeList));
  if not bDisableFolding then
  begin
    for i := 0 to FRanges.Count - 1 do
    begin
      lRange := TecTextRange(FRanges[i]);
      if (lRange.StartIdx < NTokIndexKeep) or (lRange.StartIdx >= NTokIndexLast) then Continue;
      MapIdx(lRange.StartIdx, idx);
      bFound := False;
      for j := 0 to High(lRangeList) do
        if (not lFragUsed[j]) and (lRangeList[j].Rule = lRange.Rule) and (lRangeList[j].StartIdx = idx - NTokIndexKeep) then
        begin
          lFragUsed[j] := True;
          bFound := True;
          Break;
        end;
      if not bFound then
      begin
        //a block which begins on the line, but whose rule fires only on
        //a later line (FCondIndex-CheckOffset is the cond0 token, e.g.
        //the "{" of a C++ function signature): the one-line fragment
        //cannot re-detect it. Keep the old range when the edit is left
        //of the range start token: the rule chain of the block begins
        //at that token or right of it, so the edit cannot change the
        //detection. An edit on/right of the start token still goes the
        //old way (mostly already rejected by the range-end checks above)
        if (Assigned(lRange.Rule) and (lRange.FCondIndex - lRange.Rule.CheckOffset < NTokIndexLast)) or
           (NTokIndexAfterEdited > lRange.StartIdx) then
        begin
          AReason := 'range_not_found';
          Exit;
        end;
        Continue;
      end;
    end;

    for j := 0 to High(lFragUsed) do
      if not lFragUsed[j] then
      begin
        AReason := 'frag_used';
        Exit;
      end;
  end;

  //the last token of the line was not reproduced by the fragment (the
  //suffix match above paired no trailing token: the edit changed it, or
  //the count change moved it): verify it against a construct which
  //matched up to the fragment end, but continues on the next lines in
  //the full text - a lazy rule without an end-of-text alternative falls
  //back to another rule inside the one-line fragment, while in the full
  //text it matches: e.g. a typed '/' opens a Ruby regexp which runs to
  //the next '/' a dozen lines below, so the one-line fragment shows a
  //plain Symbol while the full parse shows a multi-line regexp token.
  //The fragment is parsed again with the next lines appended (up to 30),
  //and the tokens of the edited line must be the same as without them:
  //then no rule matched over the line end. The last line of the text
  //needs no verification: nothing follows it, so the one-line fragment
  //already sees the whole text after the line. The fragment must also
  //have reproduced the context of the line's begin: either the leading
  //tokens (the prefix match above), or at least the rule of the line's
  //first token - else the line's tokens come from a context the fragment
  //cannot reproduce (an HTML tag state of the PHP lexer tokenizes the
  //words as "tag text", while the state-0 fragment makes them plain
  //text), and the line's data is not comparable. After the comparison
  //the fragment is parsed back, so the splice below continues with the
  //original line data
  if (NTokCountCreated > 0) and (NSufOld = 0) then
  begin
    if ALine + 1 < Buffer.Count then
    begin
      if (NPreNew = 0) and
         (lTokenList.InternalGet(0)^.Rule <> FTagList.InternalGet(NTokIndexKeep)^.Rule) then
      begin
        AReason := 'frag_rule';
        Exit;
      end;
      SetLength(lSavedTokens, NTokCountCreated);
      for i := 0 to NTokCountCreated - 1 do
        lSavedTokens[i] := lTokenList.InternalGet(i)^;
      if bPrependBreak then
        NLineY := 1
      else
        NLineY := 0;
      //the next lines, with their line breaks, up to 30: a construct
      //which needs a closing delimiter resolves inside them
      k := ALine + 30;
      if k > Buffer.Count then
        k := Buffer.Count;
      NLineY2 := Buffer.OffsetOfLineIndex(k) - Buffer.OffsetOfLineIndex(ALine + 1);
      if not AFragment.ParseFragment(SPartial +
        Buffer.SubString(Buffer.OffsetOfLineIndex(ALine + 1) + 1, NLineY2)) then
        begin
          AReason := 'frag_parse_1';
          Exit;
        end;
      k := 0;
      for i := 0 to lTokenList.Count - 1 do
      begin
        lToken := lTokenList.InternalGet(i)^;
        if lToken.Range.PointStart.Y > NLineY then Break;
        if lToken.Range.PointStart.Y < NLineY then Continue;
        //a token of the line ending on a later line: the construct
        //crossed the line end
        if (k >= NTokCountCreated) or (lToken.Range.PointEnd.Y > NLineY) then
        begin
          AReason := 'frag_later_line';
          Exit;
        end;
        if (lToken.Range.StartPos <> lSavedTokens[k].Range.StartPos) or
           (lToken.Range.EndPos <> lSavedTokens[k].Range.EndPos) or
           (lToken.Rule <> lSavedTokens[k].Rule) or
           (lToken.TokenType <> lSavedTokens[k].TokenType) then
         begin
           AReason := 'frag_tok_type';
           Exit;
         end;
        Inc(k);
      end;
      if k <> NTokCountCreated then
      begin
        AReason := 'frag_count_bad';
        Exit;
      end;
      if not AFragment.ParseFragment(SPartial) then
      begin
        AReason := 'frag_parse_2';
        Exit;
      end;
    end;
  end;

  //the published data is fixed in place below, without the full re-copy
  //of UpdatePublicDataCore (it copies all tokens and ranges: 3-4ms on
  //the 400Kb torrent.cpp). This needs PublicData.Tokens to hold exactly
  //the items of FTagList as of the last publish (the parse thread
  //publishes at its end, and a fast-path edit does not call DoChange).
  //The count check is the cheap invariant test: any flow which changed
  //FTagList without a publish breaks it, and such a state goes the old
  //way, like any other doubt here
  if PublicData.Tokens.Count <> NTokCount then
  begin
    AReason := 'pubdata_tok_count';
    Exit;
  end;

  //all checks passed: put the fragment into the data of this analyzer.
  //The list structure is not rebuilt - the old way (ClearFromIndex + Add
  //of the fragment tokens + re-Add of all tail items) moved the whole
  //tail of a big file on every edit. Instead:
  //- the window [NTokIndexKeep..NTokIndexLast) is overwritten in place: fragment token
  //  i goes into slot NTokIndexKeep+i;
  //- Insert/Delete is done only for the difference of the token count.
  //  The equal-count case (the typical one: a letter typed inside a
  //  name or a string constant) needs neither. The count changes when
  //  the edit splits or merges tokens (e.g. a typed '/' splits an id
  //  into Id/Symbol/Id, a typed quote makes a string constant swallow
  //  the rest of the line); the checks above verified such middles as
  //  a whole;
  //- the tail items keep their slots, and PointStart/PointEnd (line,
  //  column) keep their values: the lines below the edited one don't
  //  move, so their points stay valid. Their absolute StartPos/EndPos
  //  are NOT shifted by the length delta of the line anymore: that
  //  shift of the whole tail was the O(token count) part of the splice
  //  (~32 ms per keystroke on the 9 MB typescript.js, ~1.35M tokens in
  //  both lists). Nothing inside econtrol reads the tail offsets
  //  before the next full re-parse rebuilds them: the fast path reads
  //  the token words by the points, and the consumers of the published
  //  data read PointStart/PointEnd only
  //The published token list gets the same operations: it holds the same
  //items as FTagList (checked above), so both lists stay equal, with
  //the same result as the full Tokens.Assign of UpdatePublicDataCore

  //the point-to-offset map of the NEW text (used below by the range
  //fixes and by the block-rule re-verification: their tail tokens have
  //no valid offsets)
  FSplicePointMapLine := ALine;
  FSplicePointMapDelta := NLenDelta;

  //the tail: nothing to do, see above

  //the window: the fragment tokens with adjusted positions
  SetLength(lFragTokens, NTokCountCreated);
  for i := 0 to NTokCountCreated - 1 do
  begin
    lToken := lTokenList.InternalGet(i)^;
    lToken.Range.StartPos := lToken.Range.StartPos + NFragStart;
    lToken.Range.EndPos := lToken.Range.EndPos + NFragStart;
    if bPrependBreak then
    begin
      //the edited line is line 1 of the fragment: the token columns
      //are the columns of the new line text as they are
      lToken.Range.PointStart := Point(lToken.Range.PointStart.X, ALine);
      lToken.Range.PointEnd := Point(lToken.Range.PointEnd.X, ALine);
    end
    else
    begin
      lToken.Range.PointStart := Point(lToken.Range.PointStart.X + NFragStart - NStartBufOffset, ALine);
      lToken.Range.PointEnd := Point(lToken.Range.PointEnd.X + NFragStart - NStartBufOffset, ALine);
    end;
    lFragTokens[i] := lToken;
  end;

  NTokCountInWindow := NTokIndexLast - NTokIndexKeep;
  for i := 0 to Min(NTokCountCreated, NTokCountInWindow) - 1 do
  begin
    FTagList.InternalGet(NTokIndexKeep + i)^ := lFragTokens[i];
    PublicData.Tokens.InternalGet(NTokIndexKeep + i)^ := lFragTokens[i];
  end;
  if NTokCountCreated > NTokCountInWindow then
  begin
    //the line got more tokens: make room for the new ones in one tail
    //shift (TFPSList.InsertRange of the ATSynEdit_FGL fork, the twin of
    //DeleteRange below), then fill the opened slots, instead of per-item
    //Insert (each Insert shifted the tail once per token)
    FTagList.InsertRange(NTokIndexKeep + NTokCountInWindow, NTokCountCreated - NTokCountInWindow);
    PublicData.Tokens.InsertRange(NTokIndexKeep + NTokCountInWindow, NTokCountCreated - NTokCountInWindow);
    for i := NTokCountInWindow to NTokCountCreated - 1 do
    begin
      FTagList.InternalGet(NTokIndexKeep + i)^ := lFragTokens[i];
      PublicData.Tokens.InternalGet(NTokIndexKeep + i)^ := lFragTokens[i];
    end;
  end
  else
  if NTokCountCreated < NTokCountInWindow then
  begin
    //the line got fewer tokens: delete only the excess
    FTagList.DeleteRange(NTokIndexKeep + NTokCountCreated, NTokIndexKeep + NTokCountInWindow - 1);
    PublicData.Tokens.DeleteRange(NTokIndexKeep + NTokCountCreated, NTokIndexKeep + NTokCountInWindow - 1);
  end;

  //Sub-lexer blocks after the edited line: shift their positions like
  //the tail tokens; blocks touching the line were rejected above, so
  //only the position shift is needed. The block detection depends only
  //on the tokens after the line, which are not changed by the splice
  for i := 0 to FSubLexerBlocks.Count - 1 do
  begin
    lSubRange := FSubLexerBlocks.InternalGet(i);
    if lSubRange^.Range.StartPos >= NStartBufOffset + NLenOld then
    begin
      Inc(lSubRange^.Range.StartPos, NLenDelta);
      if lSubRange^.Range.EndPos >= 0 then
        Inc(lSubRange^.Range.EndPos, NLenDelta);
      if lSubRange^.CondStartPos >= 0 then
        Inc(lSubRange^.CondStartPos, NLenDelta);
      if lSubRange^.CondEndPos >= 0 then
        Inc(lSubRange^.CondEndPos, NLenDelta);
      //PointStart/PointEnd: lines after the edited line don't move
    end;
  end;
  //published sub-lexer blocks: re-copy of the shifted set (cheap: the
  //count is small, and it is empty for most lexers)
  PublicData.SublexRanges.Assign(FSubLexerBlocks);

  for i := 0 to FRanges.Count - 1 do
  begin
    lRange := TecTextRange(FRanges[i]);
    MapIdx(lRange.StartIdx, idx);
    lRange.StartIdx := idx;
    MapIdx(lRange.EndIdx, idx);
    lRange.EndIdx := idx;
    MapIdx(lRange.IdentIdx, idx);
    lRange.IdentIdx := idx;
    MapIdx(lRange.FCondIndex, idx);
    lRange.FCondIndex := idx;
    MapIdx(lRange.FEndCondIndex, idx);
    lRange.FEndCondIndex := idx;
    if lRange.StartIdx >= NTokIndexKeep then
      //by the points: the tail token offsets are not shifted by the
      //splice, SplicedOffsetOfPoint maps into the NEW text
      lRange.StartPos := SplicedOffsetOfPoint(
        FTagList.InternalGet(lRange.StartIdx)^.Range.PointStart);
  end;
  //published fold ranges: re-copy from the remapped ranges (cheap: the
  //count is some hundreds at most, unlike all tokens)
  CopyRangesFold(PublicData.FoldRanges);

  //lexer lStateChanges: before the replaced part and after the line are kept,
  //inside it they are taken from the fragment
  SetLength(lStateChanges, FStateChanges.Count);
  for i := 0 to High(lStateChanges) do
    lStateChanges[i] := FStateChanges[i];
  FStateChanges.Clear;
  for i := 0 to High(lStateChanges) do
    if lStateChanges[i].TokenCount < NTokIndexKeep then
      FStateChanges.Add(lStateChanges[i]);
  for i := 0 to AFragment.FStateChanges.Count - 1 do
  begin
    lStateChange := AFragment.FStateChanges[i];
    Inc(lStateChange.TokenCount, NTokIndexKeep);
    FStateChanges.Add(lStateChange);
  end;
  for i := 0 to High(lStateChanges) do
    if lStateChanges[i].TokenCount >= NTokIndexLast then
    begin
      lStateChange := lStateChanges[i];
      Inc(lStateChange.TokenCount, NTokIndexDelta);
      FStateChanges.Add(lStateChange);
    end;

  if NTokCountCreated > 0 then
  begin
    TokenIndexer[ALine] := NTokIndexKeep;
    lToken := FTagList.InternalGet(NTokIndexKeep)^;
    if Assigned(lToken.Style) then
      KindIndexer[ALine] := lToken.Style.TokenKind
    else
      KindIndexer[ALine] := etkOther;
  end
  else
  begin
    TokenIndexer[ALine] := -1;
    KindIndexer[ALine] := etkOther;
  end;
  for i := ALine + 1 to High(TokenIndexer) do
    if TokenIndexer[i] >= NTokIndexLast then
      Inc(TokenIndexer[i], NTokIndexDelta);

  FLastAnalPos := 0;
  FStartSepRangeAnal := NTokIndexKeep;
  //the next run of the parser thread re-parses this line too
  if FChangeAtLine < 0 then
    FChangeAtLine := ALine
  else
    FChangeAtLine := Min(FChangeAtLine, ALine);

  //the rest of the published data. TokenIndexer needs nothing: the
  //published field aliases the analyzer's array (UpdatePublicDataCore
  //assigns it by reference, and nothing reallocates it between the
  //last publish and this splice), so the fixes above are already
  //visible in PublicData. In-place changes of the published buffer are
  //safe: the parse thread is idle (the caller checked it before, and
  //FFinished is checked above), so readers of PublicData run in this
  //thread only - the double-buffer flip of UpdatePublicDataCore exists
  //for the parse-thread publishes
  if FTagList.Count > 0 then
    PublicData.LineTo := FTagList.InternalGet(FTagList.Count - 1)^.Range.PointStart.Y
  else
    PublicData.LineTo := 0;
  PublicData.Finished := True;
  PublicData.FinishedPartially := True;

  //a changed token count: the chain of a block rule (it matches
  //backward from the token the rule fires at) could stop matching over
  //the edited tokens. Re-run the rule of every range with its chain-end
  //below the edited line on the spliced token list: the chain must
  //still fire at the same token, and for a rule which takes the range
  //start from the chain's ref token, the ref must point at the same
  //(remapped) token index. A failed chain makes the splice return False:
  //the data is already spliced, but the caller re-parses on False like
  //for any other rejected edit, and the parse from the changed line
  //(FChangeAtLine is set above) rebuilds it. Only ranges of btRangeStart
  //rules are checked: their chain-end is FCondIndex, the ranges of other
  //rule kinds either don't exist (btTagDetect re-styles a token only) or
  //have no multi-condition chains in practice (btRangeEnd of the C++
  //lexer is a lone '}'). No ranges exist when the folding is disabled
  //for the huge text
  if bCntChanged and not bDisableFolding then
  begin
    SNewFull := '';
    for i := 0 to FRanges.Count - 1 do
    begin
      lRange := TecTextRange(FRanges[i]);
      if not (lRange.Rule is TecTagBlockCondition) then Continue;
      lBlockRule := TecTagBlockCondition(lRange.Rule);
      if lBlockRule.BlockType <> btRangeStart then Continue;
      //FCondIndex is remapped already: the chain end must be below the
      //edited line (the new tail begins at NTokIndexLast + NTokIndexDelta)
      if lRange.FCondIndex < NTokIndexLast + NTokIndexDelta then Continue;
      if SNewFull = '' then
        SNewFull := Copy(Buffer.FText, 1, NStartBufOffset) + ANewLineText +
          Copy(Buffer.FText, NStartBufOffset + NLenOld + 1, MaxInt);
      //the words of the chain tokens by their points: the tail tokens
      //have no valid offsets after the splice
      if not lBlockRule.CheckAtPoints(SNewFull, Self, lRange.FCondIndex + 1, NRefIdx,
        Self.SplicedOffsetOfPoint) then
      begin
        AReason := 'count_change_cond_idx';
        Exit;
      end;
      if lBlockRule.FRefToCondEnd or lBlockRule.NoEndRule then
        if NRefIdx - lBlockRule.BlockOffset <> lRange.StartIdx then
        begin
          AReason := 'count_change_start_idx';
          Exit;
        end;
    end;
  end;

  Result := True;
end;

procedure TecClientSyntAnalyzer.ParseAll(AResetContent: Boolean);
var OldSep: TecSeparateBlocksMode;
begin
  if IsFinished then Exit;
  if AResetContent then
    begin
      OldSep := FOwner.FSeparateBlocks;
      FOwner.FSeparateBlocks := sbmDisabled;
      Clear;
      ParseToPos(FBuffer.TextLength);
      FOwner.FSeparateBlocks := OldSep;
    end else
    begin
      ParseToPos(FBuffer.TextLength);
    end;
end;

function RangeNumber(var APos: SizeInt; const AFmtStrNumber: ecString; var ANumValue: integer): boolean;
{ changes by Alexey:
optimized to avoid StrToIntDef call.
moved out of RangeFormat() scope.
}
var
  NLen, iChar: SizeInt;
  NDigits, NResult: integer;
  ch: ecChar;
  bPlus, bMinus: boolean;
begin
  Result := False;
  NLen := Length(AFmtStrNumber);
  NDigits := 0;
  NResult := 0;
  bPlus := False;
  bMinus := False;
  iChar := APos;
  if (iChar <= 0) or (iChar > NLen) then Exit;
  ch := AFmtStrNumber[iChar];
  bPlus := ch = '+';
  bMinus := ch = '-';
  if bPlus or bMinus then
    inc(iChar);

  while iChar <= NLen do begin
    ch := AFmtStrNumber[iChar];
    if IsDigitChar(ch) then begin
      NResult := NResult * 10 + (Ord(ch) - Ord('0'));
      inc(NDigits);
      inc(iChar);
    end
    else
      Break;
  end;

  if NDigits > 0 then begin
    if bMinus then
      NResult := -NResult;
    ANumValue := NResult;
    APos := iChar;
    Result := True;
  end;
end;

type
  TecParserLineMode = (
    plmNone,
    plmFromStart,
    plmToEnd,
    plmExplicitRange,
    plmFromLefterBracket // Alexey: added for CSS lexer to support FmtStr='%SK1',
                         // from the lefter nearest '}' or line-break to token_1
    );

function TecClientSyntAnalyzer.RangeFormat(const AFmtStr: ecString;
  ARangeIndex: integer): ecString;

{ HAW: hans@werschner.de [Oct'07] ......... additions to formatting token parts ......

     I have added syntax to each single ".... %xyz ...." clause processing

     a) %(S|E)P*(L|Z)?[0-9]+  may be expanded to

        %(S|E)P*([\[]<token>[\]]<offset>?)?

          where <token> is a specific token that is "searched from the specified
          starting point (S for first token in the range , or E for the last token)
          towards the respective range end (up- or downwards). The search-direction
          is kept in the variable "rngdir" which is set in the "S" , "E" decision.

          example:  line(s) is/are ".... for x = 1 to 12 do ...... end ;  ..."
                                         0   1 2 3 4  5  6  ...    27  28

          range-start = "for", range-end = "end"

          then "...%s[to] ..." will skip forward to the token "to" (with index 4).

          The token values are searched on a "asis" basis, there is no case-insensitivity
          option yet.

          A "numeric number following the token value will define an <offset> relative
          to the found token.

          For this clause, the variable "idx" is not set by taking the static
          numeric value as in "...%s2 ..." , instead the "found token index" is kept.

          For "%S..." the search starts at idx=0 up to max 28.     ---> rngdir = +1;
          For "%E..." the search starts at idx=28 downto min 0.    ---> rngdir = -1;

          The options L or Z introduced in V2.35 will not combine with the new (range)
          specifying options --> somebody else may find a use for such extended ranges.

          Notes:  Avoid to search for tokens that can occur at multiple places (for
                  example a ";" between statements).

                  The above syntax is simple as it allows to identify the

                    block-start-tokens      "for x = 1 to 12 do"

                    block-body                anything after block-start tokens up to

                    block-end-tokens        "end ;"

                  but many syntax formats do not trivially support this separation.

                  The current implementation does not provide the information where
                  "block-start", "block-body" and "block-end" are beginning/ending.
                  A "%B0..." for the "block-body" portion and a "ignore block-body
                  tokens" option may be nice !?

     b) any such clause (either absolute or given by token value) can "start a token
        range" by additionally specifying:

          %(S|E)...~(S|E)P*[0-9]+

        or

          %(S|E)...~(S|E)P*([\[]<token>[\]]<offset>?)?

        or

          %(S|E)...~[\[]<token>[\]]

        The first form uses the static index specification to define the end-range:

          "%s0~s3"        results in "for x = 1"            (tokens 0, 1, ... 3)

        The 2nd form uses the new syntax to "search for an end-token beginning at the
        starting range index (idx) up- or down-wards.

          "%s0~s[do]"     results in "for x = 1 to 12 do"   (tokens 0, 1, ... 6)

          if a search is not satisfied, the complete range up to "e0" is taken.

          Because of the same "S", the search starts with "TagStr[idx]" ...

          "s0~e[do]"      results in the same string, but starts at the final "end"
                          of the block and scanning downwards.

          Caution: This may produce WRONG results if nested loops are scanned !

                   I could not find a valid representation of "range-start" token-
                   streams, the range-body alone and/or the range-end token-stream.

                   Such information may be helpful to better display blocks and/or
                   collapse display of the "block-body" alone.

        The 3rd form is an abbreviation where the S/E indicators are taken to be
        identical as the starting point

          "S1~[do]1"      results in "x = 1 to 12"          (tokens 1, 2, ... 5)

                          The <offset> "1" will here skip back by 1 from the found
                          token "do".

        The range-end is kept in the variable "to_idx".

        The "token-value" to search for can not be whitespace #00..#20. Leading and
        trailing whitespace withing the "...[vvvvvvv] ..." enclosed by [ and ]
        characters sequence is removed before searching. the "vvvvvv" can contain
        escaped characters like "... [\]] ..." to allow "[" and/or "]" to be part
        of the value. The \r, \n, \f ...escapes are not supported here.

        The token accumulation simply (?) takes all tokens from "idx" ... "to_idx"
        and builds a string by appending all tokens with ONE " " (blank) as separating
        delimiter. There is no process to keep the original token positions within
        the source line(s) and any whitepace including cr/lf's there. This may be an
        addition but I currently do not see a need for it.

     c) "ranges as specified above may accumulate many tokens and it may be desirable
        to "limit" the result string.

        This can be done by using another operand syntax

          %(S|E)...~[0-9]+

        or

          %(S|E)...~(S|E)([\[]<token>[\]]<offset>?)?~[0-9]+

        or

          %(S|E)...~[\[]<token>[\]]~[0-9]+

        In all three forms the "~" is immediately followed by a numeric value which
        is interpreted as

          "maximum number of tokens in the substituted string", if the range takes
          MORE than this maximum

        The value is internally kept in the variable "rngmax" below.

        When the result string is accumulated (taking all tokens between "idx" up-
        resp. down-to "to_idx") the number of appended tokens can not go beyond "rngmax".

        If this happens the result will be created in the form "t-1 t-2 -- t-max ..." with
        the ellipsis string " ..."  appended.

     d) There is another addition to the token clause syntax which is NOT YET operational:

        I am not too happy that the collapsed string displayed is completely in "grey"
        colour. As I want to have some control over "highlighting" in this string also,
        I tried to add some style-reference information to the token clause.

        *** I currently do not yet understand HOW to activate such a style within
            the results of this formatting, but I will TRY !!

        OK, the added syntax for styles for future use ;-)

          .... %:<style>:(S|E) ....

        where the <style> is the alphanumeric name of a style as defined in the lexer
        definition and this style-name is "enclosed" with the ":" characters.

        The code keeps the found style-name in the variable "rngstyle" for any later
        use.

        This addition only assigns styles to the token substitution parts, but not to any
        text outside and/or the total "collapsed" text formatting. This may be some
        enhancement to define in the lexer GUI.

    Hans L. Werschner, Oct '07
}

  //0-based start/end offsets of a token, by its points: token
  //StartPos/EndPos are stale after a fast-parse splice (the splice does
  //not adjust them in the tail), the points are valid always
  function TokStart(AIdx: integer): integer;
  begin
    Result := FBuffer.CaretToStr(Tags[AIdx].Range.PointStart);
  end;

  function TokEnd(AIdx: integer): integer;
  begin
    Result := FBuffer.CaretToStr(Tags[AIdx].Range.PointEnd);
  end;

var
  N, i, j, to_idx: SizeInt;
  idx: integer;
  Ranges: TecPublicDataFoldRanges; //reference to PublicData.FoldRanges, no data is copied
  rng: PecPublicDataFoldRange;
  LineMode: TecParserLineMode;
  rngtoken, rngResult: ecString;
  swp_idx, rngdir, rngoffset, rngmax: integer;
  to_rng: PecPublicDataFoldRange;

begin
  idx := 0;
  Result := AFmtStr;
  Ranges := PublicData.FoldRanges;
  if (ARangeIndex < 0) or (ARangeIndex > High(Ranges)) then Exit;

   // HAW: obsolete -> to_idx := Length(Result);
   //      the variable "j" is now always pointing to the next character to process.
   //      Only during numeric sub-operand scan, the "N" will keep the found digits
   //      count. After such number, the var "j" is immediately adjusted again.

   for i := Length(Result) - 1 downto 1 do
    if Result[i] = '%' then
    begin
     j := i + 1;

     if  Result[j] = ':' then  begin  // HAW: begin of embedded style name
       inc( j );
       while  (j <= length( Result ))  and  (Result[j] <> ':') do begin
         inc( j );
       end;
       if  (j > length( Result ))  or  (Result[j] <> ':')  then
         continue;
       inc( j );
       // now we have a style name, and can resume after "%:ssssss:"
     end;

     rng    := @Ranges[ARangeIndex];
     rngdir := 1;                     // HAW: positive increment (for "%..e..")
                                      //      negative for "..e.." clauses
     rngmax := 1000000000;            // HAW: allow a great amount of tokens

     while Assigned(rng) and (UpCase(char(Ord(Result[j]))) = 'P') do
      begin
       if rng^.Parent >= 0 then
         rng := @Ranges[rng^.Parent]
       else
         rng := nil;
       if (rng = nil) or (j = Length(Result)) then Continue;
       inc(j);
      end;

     case UpCase(char(Ord(Result[j]))) of
       'S':
         begin
           if Assigned(rng^.Rule) then
             idx := rng^.StartIdx + rng^.Rule.BlockOffset
           else
             idx := 0;
         end;
       'E':
         begin
           rngdir := -1;      // HAW: mark downwards direction
           if (rng^.EndIdx <> -1) and Assigned(rng^.Rule) and Assigned(rng^.Rule.BlockEndCond) then
             idx := rng^.EndIdx + rng^.Rule.BlockEndCond.BlockOffset
           else
             idx := 1000000000;
         end;
       else
         Continue;
     end;
     inc(j);

     case UpCase(char(Ord(Result[j]))) of
       'L': LineMode := plmFromStart; // from start of line
       'Z': LineMode := plmToEnd; // to end of line
       'K': LineMode := plmFromLefterBracket; // Alexey
       else LineMode := plmNone;
     end;
     if LineMode <> plmNone then Inc(j);

     // HAW: check for "...s[token]..." instead of numeric index
     if  LineMode = plmNone  then
       if  (j < length( Result ))  and  (Result[j] = '[')  then  begin
         inc( j );  rngtoken := '';
         while  (j < length( Result ))  and  (Result[j] <> ']')  do  begin
           if  Result[j] = '\' then  inc( j );
           rngtoken := rngtoken + Result[j];  inc( j );
         end;
         if  j > length( Result ) then
           continue;
         rngtoken := Trim(rngtoken);
         if  rngtoken = ''  then
           continue;
         inc( j );
         if (rngdir > 0) and Assigned(rng^.Rule) and Assigned(rng^.Rule.BlockEndCond) then  begin  // upwards search
           while  idx <= (rng^.EndIdx + rng^.Rule.BlockEndCond.BlockOffset) do  begin
             if TagSameAs(idx, rngtoken) then  break;
             inc( idx );
           end;
         end  else
         if (rngdir < 0) and Assigned(rng^.Rule) then         // downwards search
           while  idx >= (rng^.StartIdx + rng^.Rule.BlockOffset) do  begin
             if TagSameAs(idx, rngtoken) then  break;
             dec( idx );
           end;
         rngdir := 0;    // allow for missing <offset>
       end;
     rngoffset := 0;
     if not RangeNumber(j, Result, rngoffset)  then  begin
       if  rngdir <> 0 then
         Continue;
     end  else
       idx := idx - rngoffset;

     to_idx := idx;
     to_rng := rng;

     // HAW: now allow an explicit "to_idx" range by using "%from-idx~to-idx"
     if  (j < length( Result ))  and  (Result[j] = '~')  then
       // a numeric value alone sets just the maximum tokens to use
       if IsDigitChar(Result[j+1]) then  begin  // only positive values !
         if Assigned(to_rng^.Rule) and Assigned(to_rng^.Rule.BlockEndCond) then
           to_idx := to_rng^.EndIdx + to_rng^.Rule.BlockEndCond.BlockOffset;
         LineMode := plmExplicitRange;
       end else
       begin
         if  LineMode <> plmNone  then  // not a good combination
           continue;
         // ... otherwise we have a real end-token clause
         inc( j );  // skip over the [

         rngdir := 1;
         if  Result[j] <> '['   then  begin
           // to_rng := rng;  // be sure that we start with the range itself
           while UpCase(char(Ord(Result[j]))) = 'P' do
            begin
             if rng^.Parent >= 0 then
               to_rng := @Ranges[rng^.Parent]
             else
               to_rng := nil;
             if (to_rng = nil) or (j = Length(Result)) then Continue;
             inc(j);
            end;

           if Assigned(to_rng^.Rule) then
           case UpCase(char(Ord(Result[j]))) of
             'S': to_idx := to_rng^.StartIdx + to_rng^.Rule.BlockOffset;
             'E': begin
                    rngdir := -1;       // HAW: mark downwards direction
                    if (to_rng^.EndIdx <> -1) and Assigned(to_rng^.Rule.BlockEndCond) then
                     to_idx := to_rng^.EndIdx + to_rng^.Rule.BlockEndCond.BlockOffset
                    else
                     to_idx := 1000000000;
                  end;
             else continue;
           end;
           inc(j);
         end;
         if  (j < length( Result ))  and  (Result[j] = '[')  then  begin
           inc( j );  rngtoken := '';
           while  (j < length( Result ))  and  (Result[j] <> ']')  do  begin
             if  Result[j] = '\' then  inc( j );
             rngtoken := rngtoken + Result[j];  inc( j );
           end;
           if  j > length( Result ) then
             continue;
           rngtoken := Trim(rngtoken);
           if  rngtoken = ''  then
             continue;
           inc( j );
           if (rngdir > 0) and Assigned(rng^.Rule) and Assigned(rng^.Rule.BlockEndCond) then begin  // upwards search
             while  to_idx <= (rng^.EndIdx + rng^.Rule.BlockEndCond.BlockOffset) do  begin
               if TagSameAs(to_idx, rngtoken) then  break;
               inc( to_idx );
             end;
           end  else
           if (rngdir < 0) and Assigned(rng^.Rule) then // downwards search
             while  to_idx >= (rng^.StartIdx + rng^.Rule.BlockOffset) do  begin
               if TagSameAs(to_idx, rngtoken) then  break;
               dec( to_idx );
             end;
           rngdir := 0;  // allow for missing <offset>
         end;
         if not RangeNumber(j, Result, rngoffset)  then  begin
           if  rngdir <> 0 then
             Continue;
         end  else
           to_idx := to_idx - rngoffset;

         LineMode := plmExplicitRange;  // enforce new mode as we have an explicit range
       end;

     if  (j < length( Result ))  and
         (Result[j] = '~')         and
         IsDigitChar(Result[j+1]) // only positive values !
     then  begin  // we hav a "maximum" range value attached
       inc( j );
       if not RangeNumber(j, Result, rngmax) then
         Continue;
     end;
     // HAW: ... end of added range checking ,
     //      variable "j" points to first character AFTER all clauses
     Delete(Result, i, j - i);

     if (idx >= 0) and (idx < FTagList.Count) then
       case LineMode of
         plmNone:
            Insert(TagStr[idx], Result, i);

         plmFromStart:
           begin
              N := FBuffer.OffsetToOffsetOfLineStart(TokStart(idx));
              to_idx := TokEnd(idx);
              Insert(FBuffer.SubString(N, Min(to_idx - N + 1, EControlOptions.MaxLengthForSZFormat)), Result, i);
            end;

         plmToEnd:
           begin
              to_idx := FBuffer.OffsetToOffsetOfLineEnd(TokEnd(idx));
              N := TokStart(idx);
              Insert(FBuffer.SubString(N+1, Min(to_idx - N + 1, EControlOptions.MaxLengthForSZFormat)), Result, i);
              // Alexey: fixed SubString offset/len (2 patches)
              // Alexey: limited SubString length, for CudaText issue #3796
            end;

         // HAW: new mode = 3 --- explicit range  idx...to_idx
         plmExplicitRange:
           if  (to_idx >= 0)  and  (to_idx < FTagList.Count)  then  begin
              if  to_idx < idx  then  begin
                swp_idx := idx;  idx := to_idx;  to_idx := swp_idx;
              end;
              rngResult := '';
              while  idx <= to_idx  do  begin
                if  rngmax <= 0   then  begin
                  rngResult := rngResult+' ...';
                  break;
                end;
                if  (rngResult <> '') and (idx > 0) and (TokEnd(idx-1) <> TokStart(idx)) then //MZ fix
                  rngResult := rngResult + ' ';
                rngResult := rngResult + TagStr[idx];
                inc( idx );  dec( rngmax );
              end;
              Insert(rngResult, Result, i);
            end;

         plmFromLefterBracket: // Alexey
           begin
             N := TokStart(idx);
             while N > 0 do
               begin
                 case FBuffer.FText[N] of
                   #10, '}':
                     Break;
                   '/': // stop on comment /*....*/
                     begin
                       if (N > 1) and (FBuffer.FText[N - 1] = '*') then
                         Break;
                     end;
                 end;
                 Dec(N);
               end;
             to_idx := TokEnd(idx);
             Insert(FBuffer.SubString(N + 1, Min(to_idx - N, EControlOptions.MaxLengthForSZFormat)), Result, i);
           end;
      end;
    end;
end;

function TecClientSyntAnalyzer.GetRangeName(ARangeIndex: integer): ecString;
var
  Ranges: TecPublicDataFoldRanges; //reference to PublicData.FoldRanges, no data is copied
begin
  Result := '';
  Ranges := PublicData.FoldRanges;
  if (ARangeIndex < 0) or (ARangeIndex > High(Ranges)) then Exit;
  if Assigned(Ranges[ARangeIndex].Rule) and (Ranges[ARangeIndex].Rule.NameFmt <> '') then
    Result := RangeFormat(Ranges[ARangeIndex].Rule.NameFmt, ARangeIndex);
  if Result = '' then
    Result := GetTokenStrEx(Ranges[ARangeIndex].IdentIdx, PublicData.Tokens);
end;

function TecClientSyntAnalyzer.GetRangeGroup(ARangeIndex: integer): ecString;
var
  Ranges: TecPublicDataFoldRanges; //reference to PublicData.FoldRanges, no data is copied
begin
  Ranges := PublicData.FoldRanges;
  if (ARangeIndex < 0) or (ARangeIndex > High(Ranges)) or not Assigned(Ranges[ARangeIndex].Rule) then
    Result := ''
  else
    Result := RangeFormat(Ranges[ARangeIndex].Rule.GroupFmt, ARangeIndex);
end;

function TecClientSyntAnalyzer.GetCollapsedText(ARangeIndex: integer): ecString;
var
  Ranges: TecPublicDataFoldRanges; //reference to PublicData.FoldRanges, no data is copied
begin
  Ranges := PublicData.FoldRanges;
  if (ARangeIndex < 0) or (ARangeIndex > High(Ranges)) or not Assigned(Ranges[ARangeIndex].Rule) then
    Result := ''
  else
    Result := RangeFormat(Ranges[ARangeIndex].Rule.CollapseFmt, ARangeIndex);
end;

function TecClientSyntAnalyzer.IsEnabled(ARule: TRuleCollectionItem; AOnlyGlobal: Boolean): Boolean;
begin
  Result := inherited IsEnabled(ARule, AOnlyGlobal);
  if Result and (ARule.NotParent or ARule.StrictParent or Assigned(ARule.Block)) then
    Result := HasOpened(ARule, ARule.Block, ARule.StrictParent) xor ARule.NotParent;
end;

procedure TecClientSyntAnalyzer.TextChangedOnLine(ALine: integer);
begin
  if ALine < 0 then
    ALine := 0;

  //re-enable parsing, which was cancelled by Stop()
  FStopped := False;
  FDataComplete := False;

  FChangeOccured := True;
  if FChangeAtLine < 0 then
    FChangeAtLine := ALine
  else
    FChangeAtLine := Min(FChangeAtLine, ALine);

  if FBuffer.TextLength <= Owner.FullRefreshSize then
    FChangeAtLine := 0;

  if EventParseNeeded <> nil then
    EventParseNeeded.SetEvent;

  //avoid too many repaints, CudaText issue #3461
  PublicData.FinishedPartially := False;
end;

function TecClientSyntAnalyzer.GetOpened(AIndex: integer): TecTextRange;
begin
  Result := TecTextRange(FOpenedBlocks[AIndex]);
end;

function TecClientSyntAnalyzer.GetOpenedCount: integer;
begin
  Result := FOpenedBlocks.Count;
end;

function TecClientSyntAnalyzer.DetectTag(ARule: TecTagBlockCondition;
  ARefTag: integer): Boolean;
var
  Tag: PecSyntToken;
begin
  Tag := Tags[ARefTag];
  Tag.Rule := ARule;
  if ARule.TokenType >= 0 then
    Tag.TokenType := ARule.TokenType;
  //Tags[ARefTag] := Tag; //Alexey: no need with pointer
  Result := True;
end;

function _PointerHash(APtr: Pointer; Mask: PtrUInt): PtrUInt; inline;
//Fibonacci hashing of the pointer; wrap-around is fine, so local
//checks-off, like FPC does for its own pointer hash tables;
//generated by Z.ai
begin
  {$push}{$Q-}{$R-}
  Result := ((PtrUInt(APtr) shr 4) * PtrUInt(2654435761)) and Mask;
  {$pop}
end;

procedure TecClientSyntAnalyzer.CopyRangesFold(var ADest: TecPublicDataFoldRanges);
var
  R: TecTextRange;
  Dst: PecPublicDataFoldRange;
  //temporary open-addressing hash map: TecTextRange object pointer ->
  //its position in FRanges (== position in ADest); built here once,
  //so each item's Parent object is resolved to an ADest index in O(1)
  Map: array of integer;
  NCount, iRange, NParentIdx, NCap: integer;
  Slot, Mask: PtrUInt;
begin
  //single array allocation (or none, when the idle buffer already
  //has this length), then a flat fill - no TecTextRange objects are
  //created/freed here anymore.
  //Parent is stored as an index in ADest itself (not as an object ref):
  //FRanges objects are freed by the next re-parse, and object refs in an
  //older snapshot dangled on that (crashes in readers).
  NCount := FRanges.Count;
  if Length(ADest) <> NCount then
    SetLength(ADest, NCount);

  if NCount = 0 then Exit;

  NCap := 16;
  while NCap < NCount * 2 do
    NCap := NCap shl 1;
  Mask := PtrUInt(NCap - 1);
  SetLength(Map, NCap);
  for iRange := 0 to NCap - 1 do
    Map[iRange] := -1;

  for iRange := 0 to NCount - 1 do
  begin
    Slot := _PointerHash(Pointer(FRanges[iRange]), Mask);
    while Map[Slot] >= 0 do
      Slot := (Slot + 1) and Mask;
    Map[Slot] := iRange;
  end;

  Dst := @ADest[0];
  for iRange := 0 to NCount - 1 do
  begin
    R := TecTextRange(FRanges[iRange]);
    Dst^.StartPos := R.StartPos;
    Dst^.StartIdx := R.StartIdx;
    Dst^.EndIdx := R.EndIdx;
    Dst^.IdentIdx := R.IdentIdx;
    Dst^.Rule := R.Rule;
    if R.Parent = nil then
      Dst^.Parent := -1
    else
    begin
      Slot := _PointerHash(R.Parent, Mask);
      //linear probe; a real parent is always present in the map, the
      //'not found' branch is pure paranoia for broken range data
      NParentIdx := -1;
      repeat
        NParentIdx := Map[Slot];
        if NParentIdx < 0 then Break;
        if Pointer(FRanges[NParentIdx]) = Pointer(R.Parent) then Break;
        Slot := (Slot + 1) and Mask;
      until False;
      Dst^.Parent := NParentIdx;
    end;
    Dst^.Index := R.Index;
    Inc(Dst);
  end;
end;

{ TecSyntAnalyzer }

procedure TecSyntAnalyzer.DefineProperties(Filer: TFiler);
begin
  inherited;
  // Register CodeTemplates as virtual property to support old CudaText lexers with "CodeTemplates = <>".
  // - ReadData  = ReadCodeTemplates (skips value on reading)
  // - WriteData = nil               (never write it)
  // - HasData   = False             (Filer won't write property to stream)
  Filer.DefineProperty('CodeTemplates', ReadCodeTemplates, nil, False);
end;

procedure TecSyntAnalyzer.ReadCodeTemplates(Reader: TReader);
begin
  // TReader.SkipValue correctly 'eats' value of any type, including vaCollection,
  // so both will be readable:
  //   CodeTemplates = <>
  //   CodeTemplates = < item ... end >
  Reader.Driver.SkipValue;
  // '.Driver' here is needed only for FPC 3.2.2 which did not have 'Reader.SkipValue', FPC 3.2.3-fixes has it
end;

procedure TecSyntAnalyzer.LoadExtraData(const AFileName: string);
const
  //Utf8Bom = #$EF#$BB#$BF;
  sign1 = #$EF;
  sign2 = #$BB;
  sign3 = #$BF;
var
  F: TextFile;
  SItem, SKey, SValue: string;
  Section: (secNone, secComments, secMap, secRef, secOptions);
  N: integer;
begin
  FoldingExcludeLastLine := True;

  {$Push}
  {$IOChecks off}
  AssignFile(F, AFileName);
  Reset(F);
  if IOResult<>0 then exit;
  {$Pop}
  Section := secNone;
  while not EOF(F) do
    begin
      Readln(F, SItem);
      if SItem='' then Continue;
      if SItem[1]=';' then Continue;

      //FreePascal writes BOM to ini files
      if (Length(SItem)>3) and
         (SItem[1]=sign1) and
         (SItem[2]=sign2) and
         (SItem[3]=sign3) then
        Delete(SItem, 1, 3);

      if SItem='[comments]' then
      begin
        Section := secComments;
        Continue;
      end;
      if SItem='[map]' then
      begin
        Section := secMap;
        Continue;
      end;
      if SItem='[ref]' then
      begin
        Section := secRef;
        Continue;
      end;
      if SItem='[op]' then
      begin
        Section := secOptions;
        Continue;
      end;
      if SItem[1]='[' then
      begin
        Section := secNone;
        Continue;
      end;

      _GetIniValue(SItem, SKey, SValue);
      case Section of
        secComments:
          begin
            if SKey='str1' then
              CommentRangeBegin := SValue
            else
            if SKey='str2' then
              CommentRangeEnd := SValue
            else
            if SKey='full1' then
              CommentFullLinesBegin := SValue
            else
            if SKey='full2' then
              CommentFullLinesEnd := SValue
            else
            if SKey='styles_cmt' then
              StylesOfComments := SValue
            else
            if SKey='styles_str' then
              StylesOfStrings := SValue;
          end;
        secMap:
          begin
            if ThemeMappingCount<High(ThemeMappingArray) then
            begin
              Inc(ThemeMappingCount);
              ThemeMappingArray[ThemeMappingCount-1].StrFrom := SKey;
              ThemeMappingArray[ThemeMappingCount-1].StrTo := SValue;
            end;
          end;
        secRef:
          begin
            N := StrToIntDef(SKey, -1);
            if (N>=0) and (N<=High(SubLexerNames)) then
             SubLexerNames[N] := SValue;
          end;
        secOptions:
          begin
            if SKey='auto_fold' then
              DisableAutoFold := (SValue<>'1');
            if SKey='fold_exclude_line' then
              FoldingExcludeLastLine := (SValue='1');
          end;
        secNone:
          begin
          end;
      end;
    end;
  CloseFile(F);
end;

function TecSyntAnalyzer.SubLexerName(AIndex: integer): string;
begin
  if (AIndex>=0) and (AIndex<=High(SubLexerNames)) then
    Result := SubLexerNames[AIndex]
  else
    Result := '';
end;

function TecSyntAnalyzer.ThemeMappingOfStyle(const AName: string): string;
var
  ItemPtr: ^TThemeMappingItem;
  i: integer;
begin
  for i := 0 to ThemeMappingCount-1 do
  begin
    ItemPtr := @ThemeMappingArray[i];
    if AName = ItemPtr^.StrFrom then
      Exit(ItemPtr^.StrTo);
  end;
  Result := '';
end;

procedure TecSyntAnalyzer.InitCommentRules;
begin
  //fixes AV in BlockRules.OnChange, on loading Python file, with thread-parser
  BlockRules.OnChange := nil;
end;

procedure TecSyntAnalyzer.UpdateSpecialKinds; //Alexey
const
  cSpecTokenStart = '^';
var
  S: string;
  i: integer;
  b: boolean;
begin
  IndentBasedFolding := False;
  if Length(SpecialKinds) = 0 then
  begin
    SetLength(SpecialKinds, TokenTypeNames.Count);
    for i := 0 to High(SpecialKinds) do
    begin
      S := TokenTypeNames[i];
      b := (S <> '') and (S[1] = cSpecTokenStart);
      SpecialKinds[i] := b;
      if b then
        IndentBasedFolding := True;
    end;
  end;
end;

procedure TecSyntAnalyzer.LoadFromFile(const AFileName: string); //Alexey
var
  Stream: TFileStream;
  Fmt: TecSyntaxFormat;
  i: integer;
begin
  FFileName := AFileName;
  Stream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    LoadFromStream(Stream);
    LoadExtraData(ChangeFileExt(AFileName, '.cuda-lexmap'));
  finally
    FreeAndNil(Stream);
  end;

  //prewarm regexes of all block rules, so Check() is lock-free
  //for rules without regex conditions
  for i := 0 to FBlockRules.Count - 1 do
    FBlockRules[i].PrewarmRegexes;

  {
  ShowMessage(ExtractFileName(AFileName)+#10+
    CommentRangeBegin+' '+CommentRangeEnd+#10+
    StylesOfComments+#10+
    StylesOfStrings
    );
  }

  for i := 0 to FFormats.Count-1 do
  begin
    Fmt := FFormats[i];
    if IsStringInCommaSeparatedList(Fmt.DisplayName, StylesOfComments) then
      Fmt.TokenKind := etkComment
    else
    if IsStringInCommaSeparatedList(Fmt.DisplayName, StylesOfStrings) then
      Fmt.TokenKind := etkString;
  end;
end;

function TecParserResults.CheckBracketsClosed(
  ATokenIndexFrom, ATokenIndexTo, AFinalLevel: integer): boolean; // Alexey
// the reason for this function: CudaText issue #2773
var
  Token: PecSyntToken;
  iToken: integer;
  LevelRound, LevelSquare, LevelCurly: integer;
  NPosStart, NLen: integer;
begin
  LevelRound := 0;
  LevelSquare := 0;
  LevelCurly := 0;
  NLen := Length(FBuffer.FText);

  for iToken := ATokenIndexFrom to Min(GetTokenCount-1, ATokenIndexTo) do
  begin
     if not FBuffer.Valid then
       Exit(True);

     Token := Tags[iToken];
     // count only tokens of length=1
     NPosStart := Token.Range.StartPos;
     if Token.Range.EndPos <> NPosStart+1 then
       Continue;
     if NPosStart >= NLen then
       Continue;

     case FBuffer.FText[NPosStart+1] of
       '(':
         Inc(LevelRound);
       ')':
         Dec(LevelRound);
       '[':
         Inc(LevelSquare);
       ']':
         Dec(LevelSquare);
       '{':
         Inc(LevelCurly);
       '}':
         Dec(LevelCurly);
     end;
  end;

  Result :=
    (LevelRound <= AFinalLevel) and
    (LevelSquare <= AFinalLevel) and
    (LevelCurly <= AFinalLevel);
end;

function TecParserResults.CheckBracketsClosed_Curly(
  ATokenIndexFrom, ATokenIndexTo, AFinalLevel: integer): boolean; // Alexey
var
  Token: PecSyntToken;
  iToken: integer;
  LevelCurly: integer;
  NPosStart, NLen: integer;
begin
  LevelCurly := 0;
  NLen := Length(FBuffer.FText);

  for iToken := ATokenIndexFrom to Min(GetTokenCount-1, ATokenIndexTo) do
  begin
     if not FBuffer.Valid then
       Exit(True);

     Token := Tags[iToken];
     // count only tokens of length=1
     NPosStart := Token.Range.StartPos;
     if Token.Range.EndPos <> NPosStart+1 then
       Continue;
     if NPosStart >= NLen then
       Continue;

     case FBuffer.FText[NPosStart+1] of
       '{':
         Inc(LevelCurly);
       '}':
         Dec(LevelCurly);
     end;
  end;

  Result :=
    (LevelCurly <= AFinalLevel);
end;

function TecParserResults.CheckBracketsClosed_Angle(
  ATokenIndexFrom, ATokenIndexTo, AFinalLevel: integer): boolean; // Alexey
var
  Token: PecSyntToken;
  iToken: integer;
  Level: integer;
  NPosStart, NLen: integer;
begin
  Level := 0;
  NLen := Length(FBuffer.FText);

  for iToken := ATokenIndexFrom to Min(GetTokenCount-1, ATokenIndexTo) do
  begin
     if not FBuffer.Valid then
       Exit(True);

     Token := Tags[iToken];
     // count only tokens of length=1
     NPosStart := Token.Range.StartPos;
     if Token.Range.EndPos <> NPosStart+1 then
       Continue;
     if NPosStart >= NLen then
       Continue;

     case FBuffer.FText[NPosStart+1] of
       '<':
         Inc(Level);
       '>':
         Dec(Level);
     end;
  end;

  Result :=
    (Level <= AFinalLevel);
end;

function TecClientSyntAnalyzer.CloseAtEnd(AStartTagIdx: integer): Boolean;
var
  NTagCount: integer;
  NIndentSize, NLine, NTokenIndex: integer;
  Range: TecTextRange;
  Token1, Token2: PecSyntToken;
  Style: TecSyntaxFormat;
  bIndentBased, bIndentBased2, bMovedFromEnd: boolean;
  i, iLine: integer;
begin
  Result := True;
  NTagCount := TagCount;

  for i := FOpenedBlocks.Count - 1 downto 0 do
  begin
    if not FBuffer.Valid then
    begin
      FOpenedBlocks.Clear;
      //FRanges.Clear;
      Exit(False);
    end;

    Range := TecTextRange(FOpenedBlocks[i]);
    if Assigned(Range.Rule) and Range.Rule.EndOfTextClose and
       ((AStartTagIdx = 0) or (Range.StartIdx >= AStartTagIdx)) then
     begin
       Range.EndIdx := NTagCount - 1;
       bIndentBased := Range.Rule.GroupIndex = cIndentBasedGroup;
       bIndentBased2 := Range.Rule.GroupIndex = cIndentBasedGroup2;

       // auto-close indentation-based ranges
       if bIndentBased or bIndentBased2 then
       if Range.Rule.SyntOwner = Owner then
       begin
         NTokenIndex := Range.StartIdx;
         if NTokenIndex >= NTagCount then Continue;
         Token1 := Tags[NTokenIndex];
         if Owner.SpecialKinds[Token1.TokenType] then
         begin
           NLine := Token1.Range.PointStart.Y;
           // check that Token1 is first in its line, using TokenIndexer
           if (NLine <= High(TokenIndexer)) and (TokenIndexer[NLine] = NTokenIndex) then
           begin
             NIndentSize := TokenIndent(Token1);
             for iLine := NLine+1 to High(TokenIndexer) do // not FBuffer.Count-1, it can be bigger
             begin
               if not FBuffer.Valid then
               begin
                 FOpenedBlocks.Clear;
                 //FRanges.Clear;
                 Exit(False);
               end;

               NTokenIndex := TokenIndexer[iLine];
               if (NTokenIndex >= 0) and (NTokenIndex < NTagCount) then
               begin
                 // if block ends at the very end on 'comment', move the ending upper
                 if NTokenIndex = NTagCount-1 then
                 begin
                   bMovedFromEnd := False;
                   while (NTokenIndex > 0) do
                   begin
                     Style := Tags[NTokenIndex].Style;
                     if Style=nil then Break;
                     if Style.TokenKind<>etkComment then Break;
                     if Tags[NTokenIndex].Range.PointStart.Y =
                        Tags[NTokenIndex-1].Range.PointEnd.Y then Break;
                        // fix bug similar to CudaText issue #5785, but at the end of file
                        // see also another place for #5785
                     Dec(NTokenIndex);
                     bMovedFromEnd := True;
                   end;
                   if bMovedFromEnd then
                   begin
                     Range.EndIdx := NTokenIndex;
                     Break;
                   end;
                 end;

                 Token2 := Tags[NTokenIndex];
                 if Token2.Rule = nil then
                   Continue;
                 if Token2.Rule.SyntOwner <> Owner then // check that Token2 is not from sublexer
                   Continue;
                 if Owner.SpecialKinds[Token2.TokenType] then
                   if TokenIndent(Token2) <= NIndentSize then
                     // also check that all brackets ()[]{} are closed at this pos,
                     // CudaText issue #2773
                     if bIndentBased2 or
                         (not EControlOptions.IndentFolding_CheckBracketsAreClosed) or
                         CheckBracketsClosed(Range.StartIdx, NTokenIndex-1, 0) then
                     begin
                       // close range at prev token
                       Dec(NTokenIndex);
                       // make it nice for Python lexer: skip ending "comment" tokens
                       repeat
                         if NTokenIndex <= 0 then Break;
                         Style := Tags[NTokenIndex].Style;
                         if Style=nil then Break;
                         if Style.TokenKind <> etkComment then Break;
                         // skip token only if it starts on separate line, CudaText issue #5785
                         // see also another place for #5785
                         if Tags[NTokenIndex].Range.PointStart.Y =
                            Tags[NTokenIndex-1].Range.PointEnd.Y then Break;
                         Dec(NTokenIndex)
                       until False;
                       Range.EndIdx := NTokenIndex;
                       Break
                     end;
               end;
             end;
           end;
         end;
       end;
       FOpenedBlocks.Delete(i);
     end;
  end;
end;

{ TecSyntAnalyzer }

constructor TecSyntAnalyzer.Create(AOwner: TComponent);
begin
  inherited;
  FClientList := TFPList.Create;
  FMasters := TFPList.Create;
  FSampleText := TStringList.Create;
  FTokenTypeNames := TStringList.Create;
  //FTokenTypeNames.Text := SecDefaultTokenTypeNames; //Alexey removed
  TStringList(FTokenTypeNames).OnChange := TokenNamesChanged;

  FFormats := TecStylesCollection.Create;
  FFormats.OnChange := FormatsChanged;
  FFormats.SyntOwner := Self;

  FTokenRules := TecTokenRuleCollection.Create;
  FTokenRules.OnChange := TokenRuleChanged;
  FTokenRules.SyntOwner := Self;

  FBlockRules := TecBlockRuleCollection.Create;
  FBlockRules.OnChange := BlocksChanged;
  FBlockRules.SyntOwner := Self;

  FSubAnalyzers := TecSubAnalyzerRules.Create;
  FSubAnalyzers.SyntOwner := Self;
  FSubAnalyzers.OnChange := SubLexRuleChanged;

  FSkipSpaces := True;

  FNotes := TStringList.Create;

  FGrammaParser := TGrammaAnalyzer.Create;
  FGrammaParser.OnChange := GrammaChanged;
end;

destructor TecSyntAnalyzer.Destroy;
begin
  FBlockRules.OnChange := nil;
  FTokenRules.OnChange := nil;
  FFormats.OnChange := nil;
  FSubAnalyzers.OnChange := nil;
  TStringList(FTokenTypeNames).OnChange := nil;
  FGrammaParser.OnChange := nil;

  FreeAndNil(FBlockDisp);
  FreeAndNil(FTokenDisp);
  FreeAndNil(FRetiredDisp);

  FreeAndNil(FFormats);
  FreeAndNil(FMasters);
  FreeAndNil(FSampleText);
  FreeAndNil(FBlockRules);
  FreeAndNil(FTokenRules);
  FreeAndNil(FTokenTypeNames);
  FreeAndNil(FSubAnalyzers);
  FreeAndNil(FNotes);
  FreeAndNil(FGrammaParser);
  inherited;
  FreeAndNil(FClientList);
end;

procedure TecSyntAnalyzer.SwapTokenDispatch(ADisp: TecTokenDispatch);
// single pointer store; readers keep a consistent snapshot. The old
// object is retired (not freed) because a parser thread may still read it.
begin
  if FTokenDisp <> nil then
  begin
    if FRetiredDisp = nil then
      FRetiredDisp := TFPObjectList.Create(False);
    FRetiredDisp.Add(FTokenDisp);
  end;
  FTokenDisp := ADisp;
end;

procedure TecSyntAnalyzer.SwapBlockDispatch(ADisp: TecBlockDispatch);
// single pointer store; readers keep a consistent snapshot. The old
// object is retired (not freed) because a parser thread may still read it.
begin
  if FBlockDisp <> nil then
  begin
    if FRetiredDisp = nil then
      FRetiredDisp := TFPObjectList.Create(False);
    FRetiredDisp.Add(FBlockDisp);
  end;
  FBlockDisp := ADisp;
end;

procedure TecSyntAnalyzer.RebuildBlockCaches;
// buckets of block rules by the token type of the last parsed token.
// A rule lands in bucket t when its first condition accepts token type t
// (FFirstCondMask); rules without a mask (or with events) land in all
// buckets. Order inside every region preserves the original rule order,
// which keeps first-match-wins and CancelNextRules semantics identical.
// Also rebuilds the legacy FBlockRules_Detecters list.
var
  Counts, Cur: array[0..cBlkOffsCount - 1] of integer;
  i, t, o, Total, NDet: integer;
  Rule: TecTagBlockCondition;
  bDet, bFold: Boolean;
  Disp: TecBlockDispatch;
begin
  for i := 0 to FBlockRules.Count - 1 do
    FBlockRules[i].UpdateFirstCondMask;

  FillChar(Counts, SizeOf(Counts), 0);
  for i := 0 to FBlockRules.Count - 1 do
  begin
    Rule := FBlockRules[i];
    bFold := not (Rule.FBlockType in [btRangeStart, btRangeEnd]);
    Inc(Counts[cBlkAll]);
    if bFold then
      Inc(Counts[cBlkAllNoFold]);
    bDet := Rule.Enabled and (Rule.FBlockType = btTagDetect) and
            (Rule.FBlock = nil) and (Rule.FGrammaRule = nil);
    if bDet then
      Inc(Counts[cBlkDetAll]);
    if Rule.FFirstCondMask = 0 then
    begin
      for t := 0 to 31 do
      begin
        Inc(Counts[cBlkFoldBucket0 + t]);
        if bFold then
          Inc(Counts[cBlkNoFoldBucket0 + t]);
        if bDet then
          Inc(Counts[cBlkDetBucket0 + t]);
      end;
    end
    else
      for t := 0 to 31 do
        if (Rule.FFirstCondMask and (DWORD(1) shl t)) <> 0 then
        begin
          Inc(Counts[cBlkFoldBucket0 + t]);
          if bFold then
            Inc(Counts[cBlkNoFoldBucket0 + t]);
          if bDet then
            Inc(Counts[cBlkDetBucket0 + t]);
        end;
  end;

  Disp := TecBlockDispatch.Create;
  Total := 0;
  for o := 0 to cBlkOffsCount - 1 do
  begin
    Disp.Offs[o] := Total;
    Cur[o] := Total;
    Inc(Total, Counts[o]);
  end;
  Disp.Offs[cBlkOffsCount] := Total;
  SetLength(Disp.Flat, Total);

  // legacy detecters list, same content as before
  SetLength(Disp.Detecters, Counts[cBlkDetAll]);
  NDet := 0;

  for i := 0 to FBlockRules.Count - 1 do
  begin
    Rule := FBlockRules[i];
    bFold := not (Rule.FBlockType in [btRangeStart, btRangeEnd]);
    bDet := Rule.Enabled and (Rule.FBlockType = btTagDetect) and
            (Rule.FBlock = nil) and (Rule.FGrammaRule = nil);

    Disp.Flat[Cur[cBlkAll]] := Rule;
    Inc(Cur[cBlkAll]);
    if bFold then
    begin
      Disp.Flat[Cur[cBlkAllNoFold]] := Rule;
      Inc(Cur[cBlkAllNoFold]);
    end;
    if bDet then
    begin
      Disp.Flat[Cur[cBlkDetAll]] := Rule;
      Inc(Cur[cBlkDetAll]);
      Disp.Detecters[NDet] := Rule;
      Inc(NDet);
    end;

    if Rule.FFirstCondMask = 0 then
    begin
      for t := 0 to 31 do
      begin
        Disp.Flat[Cur[cBlkFoldBucket0 + t]] := Rule;
        Inc(Cur[cBlkFoldBucket0 + t]);
        if bFold then
        begin
          Disp.Flat[Cur[cBlkNoFoldBucket0 + t]] := Rule;
          Inc(Cur[cBlkNoFoldBucket0 + t]);
        end;
        if bDet then
        begin
          Disp.Flat[Cur[cBlkDetBucket0 + t]] := Rule;
          Inc(Cur[cBlkDetBucket0 + t]);
        end;
      end;
    end
    else
      for t := 0 to 31 do
        if (Rule.FFirstCondMask and (DWORD(1) shl t)) <> 0 then
        begin
          Disp.Flat[Cur[cBlkFoldBucket0 + t]] := Rule;
          Inc(Cur[cBlkFoldBucket0 + t]);
          if bFold then
          begin
            Disp.Flat[Cur[cBlkNoFoldBucket0 + t]] := Rule;
            Inc(Cur[cBlkNoFoldBucket0 + t]);
          end;
          if bDet then
          begin
            Disp.Flat[Cur[cBlkDetBucket0 + t]] := Rule;
            Inc(Cur[cBlkDetBucket0 + t]);
          end;
        end;
  end;

  FBlockRules_Detecters := Disp.Detecters;
  SwapBlockDispatch(Disp);
end;

procedure TecSyntAnalyzer.BuildTokenBuckets;
// buckets of token rules by the first char of the token (the classic
// highlighter dispatch). A rule lands in bucket c when its expression can
// start with char c (FFirstChars); rules with an unknown first set (Any)
// land in all buckets. Set bits are iterated in rising order in GetToken,
// which preserves the original rule order, so first-match-wins semantics
// are identical. QWord holds 64 rule indexes: a lexer with more token
// rules gets no dispatch (nil), GetToken then uses the plain loop.
var
  i, c: integer;
  Rule: TecTokenRule;
  Bits: array[0..cTokWide] of QWord;
  BitOfRule: QWord;
  Disp: TecTokenDispatch;
begin
  for i := 0 to FTokenRules.Count - 1 do
    FTokenRules[i].UpdateFirstChars;

  if FTokenRules.Count > 64 then
  begin
    // QWord bits cannot hold >64 rule indexes: no dispatch, plain loop
    SwapTokenDispatch(nil);
    Exit;
  end;

  FillChar(Bits, SizeOf(Bits), 0);
  for i := 0 to FTokenRules.Count - 1 do
  begin
    Rule := FTokenRules[i];
    BitOfRule := QWord(1) shl i;
    if Rule.FFirstChars.Any then
    begin
      for c := 0 to cTokWide do
        Bits[c] := Bits[c] or BitOfRule;
    end
    else
    begin
      for c := 0 to 127 do
        if c in Rule.FFirstChars.Ascii then
          Bits[c] := Bits[c] or BitOfRule;
      if Rule.FFirstChars.NonAscii then
        Bits[cTokWide] := Bits[cTokWide] or BitOfRule;
    end;
  end;

  Disp := TecTokenDispatch.Create;
  Move(Bits[0], Disp.RuleSets[0], SizeOf(Bits));
  SwapTokenDispatch(Disp);
end;

procedure TecSyntAnalyzer.Assign(Source: TPersistent);
var Src: TecSyntAnalyzer;
    i: integer;
begin
  if not (Source is TecSyntAnalyzer) then Exit;
  Src := Source as TecSyntAnalyzer;
  FCoping := True;
  try
    FAlwaysSyncBlockAnal := Src.FAlwaysSyncBlockAnal;
    Extentions := Src.Extentions;
    LexerName := Src.LexerName;
    SkipSpaces := Src.SkipSpaces;
    SampleText := Src.SampleText;
    FullRefreshSize := Src.FullRefreshSize;
    Formats := Src.Formats;
    BlockRules := Src.BlockRules;
    TokenRules := Src.TokenRules;
    SubAnalyzers := Src.SubAnalyzers;
    TokenTypeNames := Src.TokenTypeNames;
    Notes := Src.Notes;
    Internal := Src.Internal;
    Gramma := Src.Gramma;
    RestartFromLineStart := Src.RestartFromLineStart;
    ParseEndOfLine := Src.ParseEndOfLine;
    LineComment := Src.LineComment;
    for i := 0 to BlockRules.Count - 1 do
     begin
       BlockRules[i].BlockEnd := Src.BlockRules[i].BlockEnd;
       BlockRules[i].BlockName := Src.BlockRules[i].BlockName;
     end;
  finally
    FCoping := False;
    ClearClientContents;
  end;
  UpdateClients;
end;

procedure TecSyntAnalyzer.HighlightKeywords(AClient: TecParserResults;
  const Source: ecString; AOnlyGlobal: Boolean);
var
  NTagIdx: integer;

  // check one detecter rule; True = stop scanning (buffer invalidated, or CancelNextRules)
  function CheckOneRule(ARule: TecTagBlockCondition): Boolean;
  var
    ki, RefIdx: integer;
    Accept: Boolean;
    Tag: PecSyntToken;
  begin
    Result := False;
    if not AClient.Buffer.Valid then Exit(True);

    if AOnlyGlobal and not ARule.AlwaysEnabled then Exit;
    RefIdx := 0;
    Accept := ARule.Check(Source, TecClientSyntAnalyzer(AClient), NTagIdx, RefIdx);
    if Assigned(ARule.OnBlockCheck) then
      ARule.OnBlockCheck(ARule, TecClientSyntAnalyzer(AClient), Source, RefIdx, Accept);
    if Accept then
     begin
       if ARule.FRefToCondEnd then
         ki := RefIdx - ARule.IdentIndex
       else
         ki := NTagIdx - 1 - ARule.CheckOffset - ARule.IdentIndex;

       Tag := TecClientSyntAnalyzer(AClient).Tags[ki];
       Tag.Rule := ARule;
       if ARule.TokenType >= 0 then
          Tag.TokenType := ARule.TokenType;

       if ARule.CancelNextRules then Result := True;
     end;
  end;

var
  Disp: TecBlockDispatch;
  Rule: TecTagBlockCondition;
  iRule, iTokenType: integer;
begin
  NTagIdx := AClient.TagCount;
  Disp := FBlockDisp;
  if Disp <> nil then
  begin
    // dispatch detecters by the last token's type: rules whose first
    // condition needs another token type are skipped without calling Check
    iTokenType := -1;
    if NTagIdx > 0 then
      iTokenType := TecClientSyntAnalyzer(AClient).Tags[NTagIdx - 1].TokenType;
    if (iTokenType >= 0) and (iTokenType <= 31) then
    begin
      for iRule := Disp.Offs[cBlkDetBucket0 + iTokenType] to Disp.Offs[cBlkDetBucket0 + iTokenType + 1] - 1 do
        if CheckOneRule(Disp.Flat[iRule]) then Exit;
    end
    else
    begin
      // exotic token type: all detecters in original order
      for iRule := Disp.Offs[cBlkDetAll] to Disp.Offs[cBlkDetAll + 1] - 1 do
        if CheckOneRule(Disp.Flat[iRule]) then Exit;
    end;
    Exit;
  end;

  // fallback (dispatch caches not built): plain iteration
  for iRule := 0 to FBlockRules.Count - 1 do
  begin
    Rule := FBlockRules[iRule];
    if not (Rule.Enabled and (Rule.FBlockType = btTagDetect) and
            (Rule.FBlock = nil) and (Rule.FGrammaRule = nil)) then
      Continue;
    if CheckOneRule(Rule) then Exit;
  end;
end;


procedure TecSyntAnalyzer.SelectTokenFormat(AClient: TecParserResults;
            const Source: ecString;
            ADisableFolding, AOnlyGlobal: Boolean; ATokenIndex: integer);
var
  RClient: TecClientSyntAnalyzer;

  function CheckIndex(AIdx: integer): Boolean; inline;
  begin
    Result := (AIdx >= 0) and (AIdx < ATokenIndex);
  end;

  // check one block rule; True = stop scanning (buffer invalidated, or CancelNextRules)
  function CheckOneRule(ARule: TecTagBlockCondition): Boolean;
  var
    Range: TecTextRange;
    li, ki, strt, RefIdx: integer;
    Accept: Boolean;
  begin
    Result := False;
    if not AClient.Buffer.Valid then Exit(True);
    if not SeparateBlockAnalysis or (ARule.BlockType <> btTagDetect) or
       (ARule.Block = nil) or (ARule.FGrammaRule = nil) then
     if AClient.IsEnabled(ARule, AOnlyGlobal) then
      begin
        RefIdx := 0;
        if ARule.FGrammaRule <> nil then
         begin
           RefIdx := FGrammaParser.TestRule(ATokenIndex - 1, ARule.FGrammaRule, AClient);
           Accept := RefIdx <> -1;
         end else
           Accept := ARule.Check(Source, RClient, ATokenIndex, RefIdx);

        if Assigned(ARule.OnBlockCheck) then
          ARule.OnBlockCheck(ARule, RClient, Source, RefIdx, Accept);

        if Accept then
         begin
           AClient.ApplyStates(ARule);
           if ARule.FRefToCondEnd then
             strt := RefIdx
           else
             strt := ATokenIndex - 1 - ARule.CheckOffset;
           ki := strt - ARule.IdentIndex;
           if CheckIndex(ki) then
            case ARule.BlockType of
               btTagDetect: // Tag detection
                 if not RClient.DetectTag(ARule, ki) then
                   Exit;
               btRangeStart: // Start of block
                begin
                  if ARule.SelfClose then
                    RClient.CloseRange(ARule, strt);
                  li := strt - ARule.BlockOffset;
                  if CheckIndex(li) then
                   begin
                    Range := TecTextRange.Create(li, RClient.Tags[li].Range.StartPos);
                    Range.IdentIdx := ki;
                    Range.Rule := ARule;
                    Range.FCondIndex := ATokenIndex - 1;
                    if ARule.NoEndRule then
                     begin
                      Range.EndIdx := ATokenIndex - 1 - ARule.CheckOffset;
                      Range.FEndCondIndex := ATokenIndex - 1;
                      Range.StartIdx := RefIdx - ARule.BlockOffset;
                     end;
                    RClient.AddRange(Range);
                   end;
                end;
               btRangeEnd:  // End of block
                 if not RClient.CloseRange(ARule, strt) then
                   Exit;
               btLineBreak:
                 begin
                   // Alexey: deleted support for line separators
                 end;
            end;
           if ARule.CancelNextRules then Result := True;
         end;
      end;
  end;

var
  Disp: TecBlockDispatch;
  Rule: TecTagBlockCondition;
  i, iTokenType, iRegion: integer;
begin
  if ATokenIndex = -1 then
    ATokenIndex := AClient.TagCount;
  if not (AClient is TecClientSyntAnalyzer)  then Exit;
  RClient := TecClientSyntAnalyzer(AClient);
  RClient.FStartSepRangeAnal := ATokenIndex + 1;

  Disp := FBlockDisp;
  if Disp <> nil then
  begin
    // dispatch block rules by the token type of Tags[ATokenIndex-1]:
    // rules whose first condition needs another token type are skipped
    // without calling Check. Folding rules are in a separate bucket set,
    // so the ADisableFolding filter is done by the region choice.
    iTokenType := -1;
    if ATokenIndex > 0 then
      iTokenType := RClient.Tags[ATokenIndex - 1].TokenType;
    if (iTokenType >= 0) and (iTokenType <= 31) then
    begin
      if ADisableFolding then
        iRegion := cBlkNoFoldBucket0 + iTokenType
      else
        iRegion := cBlkFoldBucket0 + iTokenType;
    end
    else
    begin
      if ADisableFolding then
        iRegion := cBlkAllNoFold
      else
        iRegion := cBlkAll;
    end;

    for i := Disp.Offs[iRegion] to Disp.Offs[iRegion + 1] - 1 do
      if CheckOneRule(Disp.Flat[i]) then Exit;
    Exit;
  end;

  // fallback (dispatch caches not built): plain iteration
  for i := 0 to FBlockRules.Count - 1 do
  begin
    Rule := FBlockRules[i];
    if ADisableFolding then
      if Rule.BlockType in [btRangeStart, btRangeEnd] then Continue;
    if CheckOneRule(Rule) then Exit;
  end;
end;

procedure TecSyntAnalyzer.SetSampleText(const AValue: TStrings);
begin
  FSampleText.Assign(AValue);
end;

function TecSyntAnalyzer.GetToken(AClient: TecParserResults; const Source: ecString;
                              APos: integer; AOnlyGlobal: Boolean): TecSyntToken;
var
  NPosInLine: integer;

  // check one token rule; True + Tok filled when rule fired, False = rule didn't fire
  function CheckOneRule(ARule: TecTokenRule; var AToken: TecSyntToken): Boolean;
  var
    PntStart, PntEnd: TPoint;
    NLen: integer;
  begin
    Result := False;
    if not AClient.IsEnabled(ARule, AOnlyGlobal) then Exit;
    if (ARule.ColumnFrom > 0) or (ARule.ColumnTo > 0) then
      begin
       if NPosInLine = 0 then
         NPosInLine := AClient.FBuffer.StrToCaret(APos - 1).X + 1;

       if (ARule.ColumnFrom > 0) and (NPosInLine < ARule.ColumnFrom) or
          (ARule.ColumnTo > 0) and (NPosInLine > ARule.ColumnTo) then
         Exit;
      end;
    NLen := ARule.Match(Source, APos);
    if Assigned(ARule.OnMatchToken) then
      ARule.OnMatchToken(ARule, AClient, Source, APos, NLen);
    if NLen > 0 then
      begin
        AClient.ApplyStates(ARule);

        PntStart := AClient.Buffer.StrToCaret(APos-1);

        //optimization: if token is short, get PntEnd simpler
        if PntStart.X + NLen >= AClient.Buffer.LineLength(PntStart.Y) then
          PntEnd := AClient.Buffer.StrToCaret(APos+NLen-1)
        else
        begin
          PntEnd.Y := PntStart.Y;
          PntEnd.X := PntStart.X + NLen;
        end;

        AToken := TecSyntToken.Create(ARule,
               APos - 1,
               APos + NLen - 1,
               PntStart,
               PntEnd
               );
        Result := True;
      end;
  end;

var
  Disp: TecTokenDispatch;
  RuleEvt: TecTokenRule;
  RuleSet: QWord;
  NRuleIndex, NChar, NLenEvt: integer;
begin
  if Assigned(FOnParseToken) then
    begin
      NLenEvt := 0;
      RuleEvt := nil;
      FOnParseToken(AClient, Source, APos, NLenEvt, RuleEvt);
      if Assigned(RuleEvt) then
        Result := TecSyntToken.Create(RuleEvt,
               APos - 1,
               APos + NLenEvt - 1,
               AClient.Buffer.StrToCaret(APos-1),
               AClient.Buffer.StrToCaret(APos+NLenEvt-1)
               )
      else
        Result := Default(TecSyntToken);
      Exit;
    end;

  NPosInLine := 0;
  Disp := FTokenDisp;
  if Disp <> nil then
  begin
    // first-char dispatch (the classic highlighter trick): only rules
    // whose expression can start with the current char are tried; rules
    // with an unknown first set (Any: event handlers, wide classes) are in
    // every bucket. No rule can fire at end-of-text (all matches are empty),
    // so the wide bucket serves that case too.
    NChar := APos;
    if NChar < 1 then
      NChar := 1; // Match() clamps the same way
    if (NChar <= Length(Source)) and (Ord(Source[NChar]) <= 127) then
      RuleSet := Disp.RuleSets[Ord(Source[NChar])]
    else
      RuleSet := Disp.RuleSets[cTokWide]; // non-ASCII first char, or end of text

    while RuleSet <> 0 do
    begin
      if not AClient.Buffer.Valid then
      begin
        Result := Default(TecSyntToken);
        Exit;
      end;

      NRuleIndex := BsfQWord(RuleSet);
      RuleSet := RuleSet and (RuleSet - 1); // drop the lowest set bit
      if CheckOneRule(FTokenRules[NRuleIndex], Result) then Exit;
    end;

    Result := TecSyntToken.Create(nil, -1, -1, Point(-1, -1), Point(-1, -1));
    Exit;
  end;

  // fallback (dispatch not built: programmatic analyzer, or lexer with
  // >64 token rules): plain iteration
  for NRuleIndex := 0 to FTokenRules.Count - 1 do
    begin
      if not AClient.Buffer.Valid then
      begin
        Result := Default(TecSyntToken);
        Exit;
      end;

      if CheckOneRule(FTokenRules[NRuleIndex], Result) then Exit;
    end;

  Result := TecSyntToken.Create(nil, -1, -1, Point(-1, -1), Point(-1, -1));
end;

procedure TecSyntAnalyzer.FormatsChanged(Sender: TCollection; Item: TSyntCollectionItem);
var
  Rule: TecTagBlockCondition;
  TokRule: TecTokenRule;
  AnRule: TecSubAnalyzerRule;
  i: integer;
begin
  ClearClientContents;
  if Item = nil then
   begin
    for i := 0 to FBlockRules.Count - 1 do
    begin
      Rule := FBlockRules[i];
      if not FFormats.ValidItem(Rule.Style) then Rule.Style := nil;
      if not FFormats.ValidItem(Rule.TreeItemStyleObj) then Rule.FTreeItemStyleObj := nil;
      if not FFormats.ValidItem(Rule.TreeGroupStyleObj) then Rule.FTreeGroupStyleObj := nil;
    end;

    for i := 0 to FTokenRules.Count - 1 do
    begin
      TokRule := FTokenRules[i];
      if not FFormats.ValidItem(TokRule.Style) then TokRule.Style := nil;
    end;

    for i := 0 to FSubAnalyzers.Count - 1 do
    begin
      AnRule := FSubAnalyzers[i];
      if not FFormats.ValidItem(AnRule.Style) then AnRule.Style := nil;
    end;
   end;
  //UpdateClients;
  Change;
end;

procedure TecSyntAnalyzer.BlocksChanged(Sender: TCollection;
  Item: TSyntCollectionItem);
var
  Rule: TecTagBlockCondition;
  TokRule: TecTokenRule;
  AnRule: TecSubAnalyzerRule;
  i: integer;
begin
  // refresh the dispatch caches before clients reparse (skipped while
  // streaming: Loaded builds them once when loading finishes)
  if not (csLoading in ComponentState) then
    RebuildBlockCaches;

  ClearClientContents;
  if Item = nil then
   begin
    for i := 0 to FBlockRules.Count - 1 do
    begin
      Rule := FBlockRules[i];
      if not FBlockRules.ValidItem(Rule.Block) then Rule.Block := nil;
      if not FBlockRules.ValidItem(Rule.BlockEndCond) then Rule.BlockEndCond := nil;
    end;

    for i := 0 to FTokenRules.Count - 1 do
    begin
      TokRule := FTokenRules[i];
      if not FBlockRules.ValidItem(TokRule.Block) then TokRule.Block := nil;
    end;

    for i := 0 to FSubAnalyzers.Count - 1 do
    begin
      AnRule := FSubAnalyzers[i];
      if not FSubAnalyzers.ValidItem(AnRule.Block) then AnRule.Block := nil;
    end;
   end;
  //UpdateClients;
  Change;
end;

procedure TecSyntAnalyzer.ClearClientContents;
var
  i: integer;
begin
  if FCoping then Exit;
  FCoping := True;
  try
    for i := 0 to FClientList.Count - 1 do
      TecClientSyntAnalyzer(FClientList[i]).Clear; //it starts parsing again
    for i := 0 to FMasters.Count - 1 do
      TecSyntAnalyzer(FMasters[i]).ClearClientContents;
  finally
    FCoping := False;
  end;
  UpdateClients;
end;

procedure TecSyntAnalyzer.UpdateClients;
var i:integer;
begin
  if FCoping then Exit;
  FCoping := True;
  try
    { //Alexey: removed
    for i := 0 to FClientList.Count - 1 do
     with TecClientSyntAnalyzer(FClientList[i]) do
       if FClient <> nil then
         FClient.FormatChanged;
    }
    for i := 0 to FMasters.Count - 1 do
      TecSyntAnalyzer(FMasters[i]).UpdateClients;
  finally
    FCoping := False;
  end;
end;

procedure TecSyntAnalyzer.Loaded;
var
  i: integer;
begin
  inherited;

  FFormats.Loaded;
  FBlockRules.Loaded;
  FTokenRules.Loaded;
  FSubAnalyzers.Loaded;

  //prewarm regexes of all token rules: after this, TecTokenRule.Match()
  //never compiles lazily, so it is lock-free and thread-safe
  for i := 0 to FTokenRules.Count - 1 do
    FTokenRules[i].PrewarmRegex;

  //same for sub-lexer start/end regexes
  for i := 0 to FSubAnalyzers.Count - 1 do
    FSubAnalyzers[i].PrewarmRegexes;

  CompileGramma;
  DetectBlockSeparate;
  for i := 0 to FMasters.Count - 1 do
    TecSyntAnalyzer(FMasters[i]).DetectBlockSeparate;

  //build the dispatch caches (token-type buckets for block rules,
  //first-char buckets for token rules); also rebuilds FBlockRules_Detecters
  RebuildBlockCaches;
  BuildTokenBuckets;

  UpdateSpecialKinds;

  if EControlOptions.AutoFoldComments > 1 then
    InitCommentRules;
end;

procedure TecSyntAnalyzer.SetBlockRules(const Value: TecBlockRuleCollection);
begin
  FBlockRules.Assign(Value);
  ClearClientContents;
end;

procedure TecSyntAnalyzer.SetTokenRules(const Value: TecTokenRuleCollection);
begin
  FTokenRules.Assign(Value);
  ClearClientContents;
end;

procedure TecSyntAnalyzer.SetFormats(const Value: TecStylesCollection);
begin
  FFormats.Assign(Value);
end;

function TecSyntAnalyzer.GetUniqueName(const Base: string): string;
var n: integer;
begin
  n := 1;
  if Owner = nil then Result := Base + '1' else
  repeat
   Result := Base + IntToStr(n);
   inc(n);
  until Owner.FindComponent(Result) = nil;
end;

procedure TecSyntAnalyzer.SetSkipSpaces(const Value: Boolean);
begin
  if FSkipSpaces <> Value then
   begin
     FSkipSpaces := Value;
     ClearClientContents;
   end;
end;

procedure TecSyntAnalyzer.SetSubAnalyzers(const Value: TecSubAnalyzerRules);
begin
  FSubAnalyzers.Assign(Value);
  ClearClientContents;
end;

procedure TecSyntAnalyzer.Notification(AComponent: TComponent; AOperation: TOperation);
var
  AnRule: TecSubAnalyzerRule;
  i: integer;
begin
  inherited;
  if (AOperation = opRemove) and (AComponent <> Self) and (aComponent is TecSyntAnalyzer) and
     Assigned(FSubAnalyzers) and Assigned(FMasters) then
   begin
     for i := 0 to FSubAnalyzers.Count - 1 do
     begin
       AnRule := FSubAnalyzers[i];
       if AnRule.FSyntAnalyzer = AComponent then
         AnRule.FSyntAnalyzer := nil;
     end;
     FMasters.Remove(AComponent);
   end;
end;

procedure TecSyntAnalyzer.SubLexRuleChanged(Sender: TCollection;
  Item: TSyntCollectionItem);
begin
  // keep the changed rule's start/end regexes pre-warmed
  if Item is TecSubAnalyzerRule then
    TecSubAnalyzerRule(Item).PrewarmRegexes;
  DetectBlockSeparate;
  ClearClientContents;
  Change;
end;

procedure TecSyntAnalyzer.AddMasterLexer(ASyntAnal: TecSyntAnalyzer);
begin
  if Assigned(ASyntAnal) and (ASyntAnal <> Self) and
     (FMasters.IndexOf(ASyntAnal) = -1) then
   begin
     FMasters.Add(ASyntAnal);
     ASyntAnal.FreeNotification(Self);
   end;
end;

procedure TecSyntAnalyzer.RemoveMasterLexer(ASyntAnal: TecSyntAnalyzer);
begin
  FMasters.Remove(ASyntAnal);
end;

procedure TecSyntAnalyzer.MarkAsDeleted; //Alexey
begin
  FDeleted := True;
  FInternal := True;
  FLexerName := '-'+FLexerName;
  FExtentions := '';
end;

function TecSyntAnalyzer.SupportsDynamicHighlight: boolean;
var
  Rule: TecTagBlockCondition;
  SubLexer: TecSyntAnalyzer;
  i: integer;
begin
  if FSupportsDynamicHighlightInited then
    Exit(FSupportsDynamicHighlight);

  Result := False;
  for i := 0 to BlockRules.Count-1 do
  begin
    Rule := BlockRules[i];
    if Assigned(Rule) and
      (Rule.HighlightPos in [cpBound, cpRange, cpOutOfRange]) and
      (Rule.DynHighlight in [dhRange, dhRangeNoBound, dhBound]) then
      begin
        Result := True;
        Break;
      end;
  end;

  FSupportsDynamicHighlight := Result;
  FSupportsDynamicHighlightInited := True;

  //Vue lexer must support 'dyn highlight' because its sublexer XML supports it
  if not Result then
    for i := 0 to SubAnalyzers.Count-1 do
    begin
      SubLexer := SubAnalyzers[i].SyntAnalyzer;
      if Assigned(SubLexer) and SubLexer.SupportsDynamicHighlight then
      begin
        Result := True;
        Break;
      end;
    end;

  FSupportsDynamicHighlight := Result;
end;

function TecSyntAnalyzer.SupportsCurlyBrackets: boolean;
var
  Rule: TecTagBlockCondition;
  i: Integer;
begin
  if FCurlyBrackets = etsStateNone then
  begin
    FCurlyBrackets := etsStateFalse;
    for i := 0 to BlockRules.Count - 1 do
    begin
      Rule := BlockRules[i];
      if (Rule.DisplayName = '{') and (Rule.BlockEnd = '}') then
      begin
        FCurlyBrackets := etsStateTrue;
        Break;
      end;
    end;
  end;

  Result := FCurlyBrackets = etsStateTrue;
end;

procedure TecSyntAnalyzer.TokenRuleChanged(Sender: TCollection;
  Item: TSyntCollectionItem);
var
  i: integer;
begin
  // rule expression could change: keep the rule's regex pre-warmed, so
  // TecTokenRule.Match() stays lock-free (no lazy compile from parser threads)
  if Item is TecTokenRule then
    TecTokenRule(Item).PrewarmRegex
  else
    if Item = nil then
      for i := 0 to FTokenRules.Count - 1 do
        FTokenRules[i].PrewarmRegex;
  // refresh the first-char dispatch (skipped while streaming: Loaded
  // builds it once when loading finishes)
  if not (csLoading in ComponentState) then
    BuildTokenBuckets;
  DetectBlockSeparate;
  ClearClientContents;
  Change;
end;

procedure TecSyntAnalyzer.SetTokenTypeNames(const Value: TStrings);
begin
  FTokenTypeNames.Assign(Value);
end;

procedure TecSyntAnalyzer.Change;
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

function TecSyntAnalyzer.GetStyleName(const AName: string; const AStyle: TecSyntaxFormat): string;
begin
  if csLoading in ComponentState then
    Result := AName
  else
   if Assigned(AStyle) then
    Result := AStyle.DisplayName
   else
    Result := '';
end;

procedure TecSyntAnalyzer.SetNotes(const Value: TStrings);
begin
  FNotes.Assign(Value);
end;

procedure TecSyntAnalyzer.SetParseEndOfLine(const Value: Boolean);
begin
  if FParseEndOfLine <> Value then
    begin
      FParseEndOfLine := Value;
      ClearClientContents;
    end;
end;

procedure TecSyntAnalyzer.CompileGramma;
var i: integer;
    Rule: TecTagBlockCondition;
begin
  FGrammaParser.CompileGramma(FTokenTypeNames);
  for i := 0 to FBlockRules.Count - 1 do
  begin
    Rule := FBlockRules[i];
    Rule.FGrammaRule :=
     FGrammaParser.ParserRuleByName(Rule.FGrammaRuleName);
  end;
end;

procedure TecSyntAnalyzer.TokenNamesChanged(Sender: TObject);
begin
  CompileGramma;
  Change;
end;

procedure TecSyntAnalyzer.SetGrammar(const Value: TGrammaAnalyzer);
begin
  FGrammaParser.Assign(Value);
  CompileGramma;
end;

procedure TecSyntAnalyzer.GrammaChanged(Sender: TObject);
begin
  CompileGramma;
end;

function TecSyntAnalyzer.GetSeparateBlocks: Boolean;

  function HasStateModif(AList: TCollection): Boolean;
  var
    ColItem: TRuleCollectionItem;
    i: integer;
  begin
    for i := 0 to AList.Count - 1 do
    begin
      ColItem := TRuleCollectionItem(AList.Items[i]);
      if (ColItem.StatesAdd <> 0) or (ColItem.StatesRemove <> 0) then
        Exit(True);
    end;
    Result := False;
  end;

var
  SyntAn: TecSyntAnalyzer;
  i: integer;
begin
  if FSeparateBlocks = sbmUnknown then
    begin
      Result := not FAlwaysSyncBlockAnal and
                not HasStateModif(FBlockRules) and
                not HasStateModif(FSubAnalyzers);
      if Result then
        for i := 0 to TokenRules.Count - 1 do
          if TokenRules[i].Block <> nil then
            begin
              Result := False;
              Break;
            end;
      if Result then
        for i := 0 to SubAnalyzers.Count - 1 do
        begin
          SyntAn := SubAnalyzers[i].SyntAnalyzer;
          if (SyntAn <> nil) and
             not SyntAn.SeparateBlockAnalysis then
            begin
              Result := False;
              Break;
            end;
        end;
      if Result then
        FSeparateBlocks := sbmEnabled
      else
        FSeparateBlocks := sbmDisabled;
    end
  else
    Result := FSeparateBlocks = sbmEnabled;
end;

procedure TecSyntAnalyzer.DetectBlockSeparate;
begin
  FSeparateBlocks := sbmUnknown;
end;

procedure TecSyntAnalyzer.SetAlwaysSyncBlockAnal(const Value: Boolean);
begin
  FAlwaysSyncBlockAnal := Value;
  if FAlwaysSyncBlockAnal and SeparateBlockAnalysis then
   begin
    DetectBlockSeparate;
    ClearClientContents;
   end;
end;

{ TecPublicDataFoldRange }

function TecPublicDataFoldRange.IsClosed: boolean;
begin
  Result := EndIdx <> -1;
end;

function FoldRangeLevel(const ARanges: TecPublicDataFoldRanges; APos: integer): integer;
//Same walk as the old TecTextRange.GetLevel: count the ancestors. Parent
//values are indexes in ARanges, so no live analyzer objects are touched;
//the extra bound is pure paranoia (a broken Parent cycle cannot hang here)
var
  p: integer;
begin
  Result := 0;
  if (APos < 0) or (APos > High(ARanges)) then Exit;
  p := ARanges[APos].Parent;
  while p >= 0 do
   begin
     inc(Result);
     if Result > Length(ARanges) then Break;
     if p > High(ARanges) then Break;
     p := ARanges[p].Parent;
   end;
end;

{ TecPublicData }

constructor TecPublicData.Create;
begin
  Tokens := TecTokenList.Create;
  SublexRanges := TecSubLexerRanges.Create;
end;

destructor TecPublicData.Destroy;
begin
  Clear;
  FreeAndNil(Tokens);
  FreeAndNil(SublexRanges);
  inherited Destroy;
end;

procedure TecPublicData.Clear;
begin
  Tokens.Clear;
  FoldRanges := nil;
  SublexRanges.Clear;
  TokenIndexer := nil;

  Finished := False;
  FinishedPartially := False;
  LineTo := 0;
end;

{ TecSyntaxManager }

function TecSyntaxManager.AddAnalyzer: TecSyntAnalyzer;
begin
  Result := TLibSyntAnalyzer.Create(Owner);
  Result.Name := Result.GetUniqueName('SyntAnal');
  Result.SetParentComponent(Self);
  FModified := True;
end;

procedure TecSyntaxManager.Clear;
begin
  while FList.Count > 0 do
  begin
    TObject(FList[0]).Free;
  end;

  FModified := True;
end;

constructor TecSyntaxManager.Create(AOwner: TComponent);
begin
  inherited;
  FList := TFPList.Create;
  FModified := False;
end;

destructor TecSyntaxManager.Destroy;
begin
  Clear;
  FreeAndNil(FList);
  inherited;
end;

function TecSyntaxManager.GeItem(Index: integer): TecSyntAnalyzer;
begin
  Result := TecSyntAnalyzer(FList[Index]);
end;

procedure TecSyntaxManager.GetChildren(Proc: TGetChildProc;
  Root: TComponent);
var i: integer;
begin
  if not (csDestroying in ComponentState) then
   for i := 0 to FList.Count - 1 do
    Proc(TComponent(FList[i]));
end;

function TecSyntaxManager.GetCount: integer;
begin
  Result := FList.Count;
end;

procedure TecSyntaxManager.LoadFromFile(const FileName: string);
begin
  Clear;
  inherited;
  FModified := False;
end;

procedure TecSyntaxManager.SaveToFile(const FileName: string);
begin
  inherited;
  FModified := False;
end;

procedure TecSyntaxManager.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited;
end;

{
procedure TecSyntaxManager.SetCurrentLexer(const Value: TecSyntAnalyzer);
begin
  if (FCurrentLexer <> Value) and ((Value = nil) or (FList.IndexOf(value) <> -1)) then
   begin
     FCurrentLexer := Value;
   end;
end;
}

function TecSyntaxManager.FindAnalyzer(const LexerName: string): TecSyntAnalyzer;
var i: integer;
    An: TecSyntAnalyzer;
begin
  for i := 0 to GetCount - 1 do
  begin
   An := Analyzers[i];
   if SameText(An.LexerName, LexerName) then
      Exit(An);
  end;
  Result := nil;
end;

procedure TecSyntaxManager.OnReadError(Reader: TReader;
  const Message: string; var Handled: Boolean);
var S: string;
begin
  if not FIgnoreReadErrors then
  begin
    if AnalyzerCount > 0 then
      S := 'Error in lexer: '+Analyzers[AnalyzerCount - 1].Name +'. '
    else
      S := '';
    S := S + Message;
    inherited OnReadError(Reader, S, Handled);
  end
  else
    inherited;
end;

{ TLibSyntAnalyzer }

constructor TLibSyntAnalyzer.Create(AOwner: TComponent);
begin
  if Assigned(AOwner) and (AOwner is TecSyntaxManager) then
   inherited Create((AOwner as TecSyntaxManager).Owner)
  else
   inherited Create(AOwner);
end;

destructor TLibSyntAnalyzer.Destroy;
begin
  if FParent <> nil then
   begin
     FParent.FList.Remove(Self);
     FParent := nil;
   end;
  inherited;
end;

function TLibSyntAnalyzer.GetParentComponent: TComponent;
begin
  Result := FParent;
end;

function TLibSyntAnalyzer.HasParent: Boolean;
begin
  Result := True;
end;

procedure TLibSyntAnalyzer.LoadFromStream(const Stream: TStream);
begin
  inherited LoadFromStream(Stream);
end;

procedure TLibSyntAnalyzer.SetParentComponent(Value: TComponent);
begin
  if FParent = Value then Exit;
  if FSkipNewName and (Value = nil) then Exit;
  if FParent <> nil then FParent.FList.Remove(Self);
  if (Value <> nil) and (Value is TecSyntaxManager) then
   begin
     FParent := TecSyntaxManager(Value);
     FParent.FList.Add(Self);
   end else FParent := nil;
end;

{ TLoadableComponent }

procedure TLoadableComponent.LoadFromFile(const AFileName: string);
var
  Stream: TFileStream;
begin
  FFileName := AFileName;
  Stream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    LoadFromStream(Stream);
  finally
    FreeAndNil(Stream);
  end;
end;

procedure TLoadableComponent.LoadFromStream(const AStream: TStream);
begin
  FSkipNewName := True;
  FCheckExistingName := True;
  try
    FIgnoreReadErrors := False;
    LoadComponentFromStream(Self, AStream, OnReadError);
  finally
    FSkipNewName := False;
    FCheckExistingName := False;
  end;
end;

procedure TLoadableComponent.OnReadError(Reader: TReader;
  const Message: string; var Handled: Boolean);
begin
  Handled := FIgnoreReadErrors;
  if not Handled then
   case MessageDlg(Message + sLineBreak + 'Ignore this error?', mtError, [mbYes, mbNo, mbAll], 0) of
     mrYes: Handled := True;
     mrAll: begin
              Handled := True;
              FIgnoreReadErrors := True;
            end;
   end;
end;

procedure TLoadableComponent.SaveToFile(const AFileName: string);
var
  Stream: TStream;
begin
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    SaveToStream(Stream);
  finally
    FreeAndNil(Stream);
  end;
  FFileName := AFileName;
end;

procedure TLoadableComponent.SaveToStream(AStream: TStream);
begin
  FSaving := True;
  try
    SaveComponentToStream(Self, AStream);
  finally
    FSaving := False;
  end;
end;

procedure TLoadableComponent.SetName(const NewName: TComponentName);
var
  Base: string;
  n: integer;
begin
  if not FSkipNewName then
   if FCheckExistingName and (Owner.FindComponent(NewName) <> nil) then
    begin
     Base := ClassName;
     Delete(Base, 1, 1);
     n := 1;
     while Owner.FindComponent(Base + IntToStr(n)) <> nil do
      Inc(n);
     inherited SetName(Base + IntToStr(n));
    end
   else inherited;
end;

{ TecSubAnalyzerRule }

constructor TecSubAnalyzerRule.Create(Collection: TCollection);
begin
  inherited;
  FStartRegExpr := TecRegExpr.Create;
  FEndRegExpr := TecRegExpr.Create;
  SetDefaultModifiers(FStartRegExpr);
  SetDefaultModifiers(FEndRegExpr);
end;

destructor TecSubAnalyzerRule.Destroy;
begin
  FreeAndNil(FStartRegExpr);
  FreeAndNil(FEndRegExpr);
  inherited;
end;

procedure TecSubAnalyzerRule.AssignTo(Dest: TPersistent);
var
  DestRule: TecSubAnalyzerRule;
begin
  inherited;
  if Dest is TecSubAnalyzerRule then
  begin
    DestRule := TecSubAnalyzerRule(Dest);
    DestRule.StartExpression := Self.StartExpression;
    DestRule.EndExpression := Self.EndExpression;
    DestRule.SyntAnalyzer := Self.SyntAnalyzer;
    DestRule.FromTextBegin := Self.FromTextBegin;
    DestRule.ToTextEnd := Self.ToTextEnd;
    DestRule.IncludeBounds := Self.IncludeBounds;
  end;
end;

function TecSubAnalyzerRule.GetEndExpression: ecString;
begin
  Result := FEndRegExpr.Expression;
end;

function TecSubAnalyzerRule.GetItemBaseName: string;
begin
  Result := 'Sub lexer rule';
end;

function TecSubAnalyzerRule.GetStartExpression: ecString;
begin
  Result := FStartRegExpr.Expression;
end;

function TecSubAnalyzerRule.MatchStart(const Source: ecString; Pos: integer): integer;
begin
  Result := FStartRegExpr.MatchLength(Source, Pos);
end;

function TecSubAnalyzerRule.MatchEnd(const Source: ecString; Pos: integer): integer;
begin
  Result := FEndRegExpr.MatchLength(Source, Pos);
end;

procedure TecSubAnalyzerRule.PrewarmRegexes;
// compile start/end regexes at load time, so MatchStart/MatchEnd never
// lazily compile from parser threads
begin
  FStartRegExpr.Compile;
  FEndRegExpr.Compile;
end;

procedure TecSubAnalyzerRule.SetEndExpression(const Value: ecString);
begin
  if FEndRegExpr.Expression = Value then Exit;
  FEndRegExpr.Expression := Value;
  Changed(False);
end;

procedure TecSubAnalyzerRule.SetStartExpression(const Value: ecString);
begin
  if FStartRegExpr.Expression = Value then Exit;
  FStartRegExpr.Expression := Value;
  Changed(False);
end;

procedure TecSubAnalyzerRule.SetSyntAnalyzer(const Value: TecSyntAnalyzer);
var
  own: TecSyntAnalyzer;

  function IsLinked(AAnalyzer: TecSyntAnalyzer): Boolean;
  var
    CollectItem: TCollectionItem;
    i: integer;
  begin
    for i := 0 to Collection.Count - 1 do
    begin
      CollectItem := Collection.Items[i];
      if (CollectItem <> Self) and ((CollectItem as TecSubAnalyzerRule).SyntAnalyzer = AAnalyzer) then
        Exit(True);
    end;
    Result := False;
  end;

begin
  if FSyntAnalyzer <> Value then
   begin
     own := (Collection as TSyntCollection).SyntOwner as TecSyntAnalyzer;
     if Assigned(FSyntAnalyzer) and (FSyntAnalyzer <> own) and not IsLinked(FSyntAnalyzer) then
       FSyntAnalyzer.RemoveMasterLexer(own);
     FSyntAnalyzer := Value;
     if Assigned(FSyntAnalyzer) and (FSyntAnalyzer <> own) and not IsLinked(FSyntAnalyzer) then
      FSyntAnalyzer.AddMasterLexer(own);
     Changed(False);
   end;
end;

procedure TecSubAnalyzerRule.SetFromTextBegin(const Value: Boolean);
begin
  if FFromTextBegin = Value then Exit;
  FFromTextBegin := Value;
  Changed(False);
end;

procedure TecSubAnalyzerRule.SetToTextEnd(const Value: Boolean);
begin
  if FToTextEnd = Value then Exit;
  FToTextEnd := Value;
  Changed(False);
end;

procedure TecSubAnalyzerRule.SetIncludeBounds(const Value: Boolean);
begin
  if FIncludeBounds = Value then Exit;
  FIncludeBounds := Value;
  Changed(False);
end;

{ TecSubAnalyzerRules }

function TecSubAnalyzerRules.Add: TecSubAnalyzerRule;
begin
  Result := TecSubAnalyzerRule(inherited Add);
end;

constructor TecSubAnalyzerRules.Create;
begin
  inherited Create(TecSubAnalyzerRule);
end;

function TecSubAnalyzerRules.GetItem(AIndex: integer): TecSubAnalyzerRule;
begin
  Result := TecSubAnalyzerRule(inherited Items[AIndex]);
end;


initialization
  Classes.RegisterClass(TLibSyntAnalyzer);

  FillChar(EControlOptions, SizeOf(EControlOptions), 0);
  EControlOptions.MaxLinesWhenParserEnablesFolding := 15*1000;
  EControlOptions.MaxLengthForSZFormat := 100;
  EControlOptions.AutoFoldComments := 0;
  EControlOptions.AutoFoldComments_BreakOnEmptyLine := True;
  EControlOptions.IndentFolding_CheckBracketsAreClosed := True;
  EControlOptions.FastParseMaxLenBeforeToken:= 400;

end.
