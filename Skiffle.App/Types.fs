module Skiffle.App.Types

open System
open System.Collections
open System.Collections.Generic
open System.Collections.ObjectModel
open System.Windows
open System.IO
open System.Threading
open Skiffle.Backend.Si4Reader
open Skiffle.Backend.Sn4Reader
open Skiffle.Backend.GameSession
open Skiffle.Backend.Sg4Reader
open Skiffle.Backend.ChessHelpers

[<Literal>]
let internal MaxOpenDatabases = 5

[<Literal>]
let internal TreeDebounceMs = 250

let internal defaultStockfishPath =
    @"D:\scid\stockfish-windows-x86-64-universal\stockfish\stockfish-windows-x86-64-universal.exe"

type FileHeaderState =
    | AllFileGames
    | FilteredFileGames of int array
    | MatchedFileGames of (int * int) array

type FileHeaderProjection =
    { VisibleHeaders: FileHeaderState
      Entries: Si4Entry array
      Namebase: Sn4Database }

type VisibleGameOrder =
    | SortedFileView of FileHeaderProjection
    | SortedClipbaseView of (int * int) array

type GameHeaderVm =
    { FilteredPos: int
      Index: int
      GameNumber: int
      MatchPly: int
      WhiteId: int
      BlackId: int
      White: string
      Black: string
      WhiteElo: int
      BlackElo: int
      Year: int
      Month: int
      Day: int
      Date: string
      Result: string
      ResultCode: int
      Length: int
      NumHalfMoves: int
      WhiteRatingType: int
      BlackRatingType: int
      EcoCode: int
      EventYear: int
      EventMonth: int
      EventDay: int
      Event: string
      Site: string
      Round: string }

let internal emptyGameHeader () =
    { FilteredPos = -1
      Index = -1
      GameNumber = 0
      MatchPly = 0
      WhiteId = -1
      BlackId = -1
      White = ""
      Black = ""
      WhiteElo = 0
      BlackElo = 0
      Year = 0
      Month = 0
      Day = 0
      Date = ""
      Result = ""
      ResultCode = 0
      Length = 0
      NumHalfMoves = 0
      WhiteRatingType = 0
      BlackRatingType = 0
      EcoCode = 0
      EventYear = 0
      EventMonth = 0
      EventDay = 0
      Event = ""
      Site = ""
      Round = "" }

let internal toGameHeaderVm (source: Si4GameHeader) : GameHeaderVm =
    { FilteredPos = source.FilteredPos
      Index = source.Index
      GameNumber = source.GameNumber
      MatchPly = source.MatchPly
      WhiteId = source.WhiteId
      BlackId = source.BlackId
      White = source.White
      Black = source.Black
      WhiteElo = source.WhiteElo
      BlackElo = source.BlackElo
      Year = source.Year
      Month = source.Month
      Day = source.Day
      Date = source.Date
      Result = source.Result
      ResultCode = source.ResultCode
      Length = source.Length
      NumHalfMoves = source.NumHalfMoves
      WhiteRatingType = 0
      BlackRatingType = 0
      EcoCode = 0
      EventYear = 0
      EventMonth = 0
      EventDay = 0
      Event = source.Event
      Site = source.Site
      Round = "" }

let internal toGameSortKey (header: GameHeaderVm) : GameSortKey =
    { GameIndex = header.Index
      MatchPly = header.MatchPly
      WhiteId = header.WhiteId
      BlackId = header.BlackId
      White = header.White
      WhiteElo = header.WhiteElo
      Black = header.Black
      BlackElo = header.BlackElo
      ResultCode = header.ResultCode
      Year = header.Year
      Month = header.Month
      Day = header.Day
      NumHalfMoves = header.NumHalfMoves
      Event = header.Event
      Site = header.Site }

type PositionStateVm =
    { Fen: string
      Ply: int
      TotalPlies: int
      LastMoveSan: string
      AtStart: bool
      AtEnd: bool
      PgnHighlightLoc: int }

let internal fromGamePositionState (source: GamePositionState) : PositionStateVm =
    { Fen = source.Fen
      Ply = source.Ply
      TotalPlies = source.TotalPlies
      LastMoveSan = source.LastMoveSan
      AtStart = source.AtStart
      AtEnd = source.AtEnd
      PgnHighlightLoc = source.PgnHighlightLoc }

type VirtualGameList(count: int, headerProvider: (int -> int -> GameHeaderVm array) option) =
    let pageSize = 128
    let maxCachedPages = 24
    let cache = Dictionary<int, GameHeaderVm array>()
    let order = Queue<int>()

    let getHeader (index: int) : GameHeaderVm =
        match headerProvider with
        | None -> emptyGameHeader ()
        | Some _ when index < 0 || index >= count -> emptyGameHeader ()
        | Some provider ->
            let pageIdx = index / pageSize
            let page =
                match cache.TryGetValue(pageIdx) with
                | true, arr -> arr
                | false, _ ->
                    let startIndex = pageIdx * pageSize
                    let pageCount = min pageSize (count - startIndex)
                    let arr = provider startIndex pageCount
                    cache[pageIdx] <- arr
                    order.Enqueue(pageIdx)
                    if order.Count > maxCachedPages then
                        let old = order.Dequeue()
                        cache.Remove(old) |> ignore
                    arr
            let offset = index % pageSize
            if offset < page.Length then page[offset] else emptyGameHeader ()

    member _.GetHeaderAt(index: int) = getHeader index

    interface IList with
        member _.IsFixedSize = true
        member _.IsReadOnly = true
        member _.Item
            with get (index: int) : obj = box (getHeader index)
            and set (_: int) (_: obj) = raise (NotSupportedException())
        member _.Add(_: obj) = raise (NotSupportedException())
        member _.Clear() = raise (NotSupportedException())
        member _.Contains(value: obj) =
            match value with
            | :? GameHeaderVm as gh -> gh.FilteredPos >= 0 && gh.FilteredPos < count
            | _ -> false
        member _.IndexOf(value: obj) =
            match value with
            | :? GameHeaderVm as gh when gh.FilteredPos >= 0 && gh.FilteredPos < count -> gh.FilteredPos
            | _ -> -1
        member _.Insert(_: int, _: obj) = raise (NotSupportedException())
        member _.Remove(_: obj) = raise (NotSupportedException())
        member _.RemoveAt(_: int) = raise (NotSupportedException())

    interface ICollection with
        member _.Count = count
        member _.IsSynchronized = false
        member _.SyncRoot = obj()
        member _.CopyTo(arr: Array, index: int) =
            for i = 0 to count - 1 do
                arr.SetValue(getHeader i, index + i)

    interface IEnumerable with
        member _.GetEnumerator() =
            (seq { for i in 0 .. count - 1 -> box (getHeader i) }).GetEnumerator()

type SquareVm =
    { Background: string
      PieceImage: System.Windows.Media.ImageSource }

type DbCardVm =
    { SlotId: int
      Name: string
      CountText: string
      CardBg: string
      CardBorder: string }

type TreeDbChoice =
    { Id: int option
      Label: string }

type EngineLineVm =
    { LineNum: int
      Depth: int
      Score: string
      Pv: string }

type TreeRowVm =
    { RankText: string
      Move: string
      Uci: string
      FreqText: string
      WhiteBar: GridLength
      DrawBar: GridLength
      BlackBar: GridLength
      ScoreText: string
      DrawText: string
      AvgEloText: string }

type TreeCacheEntry =
    { Moves: TreeRowVm array
      Total: TreeRowVm option
      MatchingGames: int
      MatchedPositions: (int * int) array option }

type OpenDbState =
    { Id: int
      Name: string
      Path: string
      ReadOnly: bool
      Total: int
      Filtered: int
      SortCol: string option
      SortDesc: bool
      PlayerNames: Lazy<Sn4Database> option
      IndexEntries: Lazy<Si4Entry array> option
      VisibleHeaders: FileHeaderState }

type PositionTreeSearchVm =
    { MatchingGames: int
      FilteredTotal: int
      TotalRow: PositionTreeRow option
      Moves: PositionTreeRow array }

let internal toTreeRowVm (r: PositionTreeRow) : TreeRowVm =
    let hasBar = (r.WhitePct + r.DrawPct + r.BlackPct) > 0.0
    let wBar = GridLength((if hasBar then max 0.0 r.WhitePct else 0.0), GridUnitType.Star)
    let dBar = GridLength((if hasBar then max 0.0 r.DrawPct else 1.0), GridUnitType.Star)
    let bBar = GridLength((if hasBar then max 0.0 r.BlackPct else 0.0), GridUnitType.Star)
    { RankText = if r.Rank > 0 then sprintf "%d:" r.Rank else "TOTAL:"
      Move = r.Move
      Uci = if isNull r.Uci then "" else r.Uci
      FreqText = sprintf "%5d: %5.1f%%" r.Games r.FreqPct
      WhiteBar = wBar
      DrawBar = dBar
      BlackBar = bBar
      ScoreText = sprintf "%5.1f%%" r.ScorePct
      DrawText = sprintf "%3.0f%%" r.DrawPct
      AvgEloText = if r.AvgElo > 0 then string r.AvgElo else "" }

let internal emptyTreeTotalRow : TreeRowVm =
    { RankText = ""
      Move = ""
      Uci = ""
      FreqText = ""
      WhiteBar = GridLength(0.0, GridUnitType.Star)
      DrawBar = GridLength(1.0, GridUnitType.Star)
      BlackBar = GridLength(0.0, GridUnitType.Star)
      ScoreText = ""
      DrawText = ""
      AvgEloText = "" }

let internal loadMeridaPieces () =
    let dict = Dictionary<char, System.Windows.Media.ImageSource>()
    let piecesDir = Path.Combine(AppContext.BaseDirectory, "Pieces")
    let settings = SharpVectors.Renderers.Wpf.WpfDrawingSettings()
    settings.IncludeRuntime <- false
    settings.TextAsGeometry <- true
    let reader = new SharpVectors.Converters.FileSvgReader(settings)

    let mappings =
        [ 'K', "wK.svg"; 'Q', "wQ.svg"; 'R', "wR.svg"; 'B', "wB.svg"; 'N', "wN.svg"; 'P', "wP.svg"
          'k', "bK.svg"; 'q', "bQ.svg"; 'r', "bR.svg"; 'b', "bB.svg"; 'n', "bN.svg"; 'p', "bP.svg" ]

    let mutable lastErr = ""
    for ch, fileName in mappings do
        let fullPath = Path.Combine(piecesDir, fileName)
        if File.Exists fullPath then
            try
                let dg = reader.Read(fullPath)
                if not (isNull dg) && not dg.Bounds.IsEmpty then
                    let img = System.Windows.Media.DrawingImage(dg)
                    img.Freeze()
                    dict[ch] <- img
                else
                    lastErr <- sprintf "%s produced an empty DrawingGroup" fileName
            with ex ->
                lastErr <- sprintf "%s: %s" fileName ex.Message
        else
            lastErr <- sprintf "Missing file: %s" fullPath

    if dict.Count = 0 && not (String.IsNullOrEmpty lastErr) then
        MessageBox.Show(lastErr, "Merida Pieces Load Error", MessageBoxButton.OK, MessageBoxImage.Warning)
        |> ignore

    dict

let internal pieceImages = lazy (loadMeridaPieces ())

let internal buildBoard (fen: string) (flipped: bool) : SquareVm array =
    let imgs = pieceImages.Value
    parseBoardSquares fen flipped
    |> Array.mapi (fun i piece ->
        let row, col = i / 8, i % 8
        let bg = if (row + col) % 2 = 0 then "#DEE3E6" else "#8CA2AD"
        match piece with
        | Some ch ->
            match imgs.TryGetValue(ch) with
            | true, img -> { Background = bg; PieceImage = img }
            | false, _  -> { Background = bg; PieceImage = null }
        | None ->
            { Background = bg; PieceImage = null })

let internal isBlackToMove (fen: string) =
    let parts = fen.Split(' ')
    parts.Length > 1 && parts[1] = "b"

let internal sideToMoveBrush (fen: string) =
    if isBlackToMove fen then "#181818" else "#FFFFFF"

let internal defaultPos () =
    { Fen = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
      Ply = 0
      TotalPlies = 0
      LastMoveSan = ""
      AtStart = true
      AtEnd = true
      PgnHighlightLoc = 0 }

type Model =
    { ClipbaseGameHeaders: GameHeaderVm array
      ClipbaseGameData: byte array array
      ClipbaseVisible: (int * int) array // (gameIndex, matchPly)
      ClipSortCol: string option
      ClipSortDesc: bool
      OpenDbs: OpenDbState list
      NextDbId: int
      ActiveDbId: int // 0 = Clipbase, > 0 = OpenDbState.Id
      TreeDbId: int option // None = follow ActiveDbId, Some id = pinned Tree DB
      TreeDbChoices: ObservableCollection<TreeDbChoice>
      TreeCache: Dictionary<int * string, TreeCacheEntry>
      Games: VirtualGameList
      SelectedIndex: int
      CurrentGameHeader: GameHeaderVm option
      CurrentPgn: string
      PosState: PositionStateVm
      FileGameSession: GameSession option
      BoardFlipped: bool
      PlayerFilter: string
      EventFilter: string
      MinEloFilter: string
      YearFilter: string
      FilterByPosition: bool
      AutoRefreshTree: bool
      SearchSeq: int
      PendingTreeSearch: bool
      IsOpening: bool
      IsFiltering: bool
      IsSearching: bool
      IsSorting: bool
      IsExporting: bool
      SortStatus: string
      TreeStatus: string
      TreeMoves: TreeRowVm array
      TreeTotal: TreeRowVm option
      SelectedToolTab: int
      EnginePath: string
      EngineRunning: bool
      MultiPv: int
      EngineSnapshot: Skiffle.Backend.UciEngine.EngineSnapshot
      EngineError: string
      CommentDraft: string }

type Msg =
    | NewClicked
    | OpenClicked
    | OpenDone of basePath: string * dbName: string * ro: bool * total: int * filtered: int * names: Sn4Database * entries: Si4Entry array
    | OpenFailed of exn
    | CloseDbClicked
    | ExitClicked
    | SwitchDb of int
    | SetTreeDbIndex of int
    | SelectGame of int
    | MoveStart
    | MoveBack
    | MoveForward
    | MoveEnd
    | MoveToPgnLocation of int
    | FlipBoard
    | SetPlayerFilter of string
    | SetEventFilter of string
    | SetMinEloFilter of string
    | SetYearFilter of string
    | ApplyFilter
    | ResetFilter
    | OpenPlayerSearch
    | FilterDone of dbId: int * statusMsg: string * copyToClip: bool * filteredCount: int * copiedGameData: byte array array option * copiedGameHeaders: GameHeaderVm array option * visibleGameIds: int array option * clipbaseVisible: (int * int) array option
    | FilterFailed of exn
    | ExportGamesClicked
    | ExportDone of count: int * path: string
    | ExportFailed of exn
    | InspectSi4Clicked
    | InspectDone of string
    | InspectFailed of exn
    | SortBy of column: string
    | SortDone of dbId: int * column: string * descending: bool * savedOnDisk: bool * visibleGameOrder: VisibleGameOrder option
    | SortFailed of exn
    | SetFilterByPosition of bool
    | SetAutoRefreshTree of bool
    | PlayTreeMove of string
    | RunPositionSearch
    | DebouncedTreeDue of seqNum: int
    | PositionSearchDone of seqNum: int * dbId: int * fenKey: string * PositionTreeSearchVm * fileMatches: FileHeaderProjection option * clipMatches: (int * int) array option * cacheMatches: (int * int) array option
    | PositionSearchFailed of exn
    | SetToolTab of int
    | SelectEngine
    | ToggleEngine
    | SetMultiPv of int
    | EngineUpdated of Skiffle.Backend.UciEngine.EngineSnapshot
    | EngineFailed of string
    | SaveComment
    | SetCommentDraft of string
    | ClearComment

let mutable internal dispatchRef : (Msg -> unit) option = None
let mutable internal debounceCts : CancellationTokenSource option = None
let mutable internal treeSearchCts : CancellationTokenSource option = None

