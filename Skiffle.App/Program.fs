module Skiffle.App.Program

open System
open System.Collections
open System.Collections.Generic
open System.Collections.ObjectModel
open System.IO
open System.Threading
open System.Windows
open Microsoft.Win32
open Elmish
open Elmish.WPF
open Skiffle.Views
open Skiffle.Backend.ChessHelpers
open Skiffle.Backend.DatabaseFiles
open Skiffle.Backend.Si4Reader
open Skiffle.Backend.Sn4Reader
open Skiffle.Backend.Sg4Reader
open Skiffle.Backend.GameSession
open Skiffle.Backend.UciEngine

[<Literal>]
let private MaxOpenDatabases = 5

[<Literal>]
let private TreeDebounceMs = 250

let private defaultStockfishPath =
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

let private emptyGameHeader () =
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

let private toGameHeaderVm (source: Si4GameHeader) : GameHeaderVm =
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

let private toGameSortKey (header: GameHeaderVm) : GameSortKey =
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

let private fromGamePositionState (source: GamePositionState) : PositionStateVm =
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

let private toTreeRowVm (r: PositionTreeRow) : TreeRowVm =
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

let private emptyTreeTotalRow : TreeRowVm =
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

let private loadMeridaPieces () =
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

let private pieceImages = lazy (loadMeridaPieces ())

let private buildBoard (fen: string) (flipped: bool) : SquareVm array =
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

let private isBlackToMove (fen: string) =
    let parts = fen.Split(' ')
    parts.Length > 1 && parts[1] = "b"

let private sideToMoveBrush (fen: string) =
    if isBlackToMove fen then "#181818" else "#FFFFFF"

let private defaultPos () =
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
      EngineSnapshot: EngineSnapshot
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
    | EngineUpdated of EngineSnapshot
    | EngineFailed of string
    | SaveComment
    | SetCommentDraft of string
    | ClearComment

let mutable private dispatchRef : (Msg -> unit) option = None
let mutable private debounceCts : CancellationTokenSource option = None
let mutable private treeSearchCts : CancellationTokenSource option = None

let private engineSession =
    new UciSession(
        (fun snap ->
            match Application.Current, dispatchRef with
            | null, _ | _, None -> ()
            | app, Some d ->
                app.Dispatcher.BeginInvoke(Action(fun () -> d (EngineUpdated snap))) |> ignore),
        (fun err ->
            match Application.Current, dispatchRef with
            | null, _ | _, None -> ()
            | app, Some d ->
                app.Dispatcher.BeginInvoke(Action(fun () -> d (EngineFailed err))) |> ignore))

let private registerDispatch dispatch =
    dispatchRef <- Some dispatch

let private cancelTreeDebounce () =
    debounceCts |> Option.iter (fun c ->
        try c.Cancel(); c.Dispose() with _ -> ())
    debounceCts <- None

let private cancelActiveTreeSearch () =
    treeSearchCts |> Option.iter (fun c ->
        try c.Cancel(); c.Dispose() with _ -> ())
    treeSearchCts <- None

let private scheduleTreeDebounce (seqNum: int) =
    cancelTreeDebounce ()
    let cts = new CancellationTokenSource()
    debounceCts <- Some cts
    let token = cts.Token
    Async.Start(
        async {
            do! Async.Sleep TreeDebounceMs
            if not token.IsCancellationRequested then
                match Application.Current, dispatchRef with
                | null, _ | _, None -> ()
                | app, Some d ->
                    app.Dispatcher.BeginInvoke(Action(fun () -> d (DebouncedTreeDue seqNum))) |> ignore
        },
        token)

let private isCancellationExn (ex: exn) =
    match ex with
    | :? OperationCanceledException -> true
    | :? AggregateException as agg ->
        agg.Flatten().InnerExceptions |> Seq.exists (fun e -> e :? OperationCanceledException)
    | _ -> false

let private isBusy (m: Model) =
    m.IsOpening || m.IsFiltering || m.IsSorting || m.IsExporting

let private shouldApplyPositionFilter (m: Model) =
    m.FilterByPosition
    && String.IsNullOrWhiteSpace m.PlayerFilter
    && String.IsNullOrWhiteSpace m.EventFilter
    && String.IsNullOrWhiteSpace m.MinEloFilter
    && String.IsNullOrWhiteSpace m.YearFilter

let private findOpenDb (id: int) (dbs: OpenDbState list) =
    dbs |> List.tryFind (fun d -> d.Id = id)

let private hasActiveDb (m: Model) =
    m.ActiveDbId = 0 || (findOpenDb m.ActiveDbId m.OpenDbs |> Option.isSome)

let private resolveTreeDbId (m: Model) : int option =
    let targetId = m.TreeDbId |> Option.defaultValue m.ActiveDbId
    if targetId = 0 || (findOpenDb targetId m.OpenDbs |> Option.isSome) then Some targetId
    else None

let private dbTotalById (id: int) (m: Model) =
    if id = 0 then m.ClipbaseGameHeaders.Length
    else
        match findOpenDb id m.OpenDbs with
        | Some d -> d.Total
        | None -> 0

let private activeName (m: Model) =
    if m.ActiveDbId = 0 then "clipbase"
    else
        match findOpenDb m.ActiveDbId m.OpenDbs with
        | Some d -> d.Name
        | None -> "clipbase"

let private activeTotal (m: Model) =
    dbTotalById m.ActiveDbId m

let private activeFiltered (m: Model) =
    if m.ActiveDbId = 0 then m.ClipbaseVisible.Length
    else
        match findOpenDb m.ActiveDbId m.OpenDbs with
        | Some d -> d.Filtered
        | None -> 0

let private activeSort (m: Model) =
    if m.ActiveDbId = 0 then m.ClipSortCol, m.ClipSortDesc
    else
        match findOpenDb m.ActiveDbId m.OpenDbs with
        | Some d -> d.SortCol, d.SortDesc
        | None -> None, false

let private formatSortStatus (colOpt: string option) (desc: bool) (ro: bool) =
    match colOpt with
    | None -> ""
    | Some col ->
        let arrow = if desc then "▼" else "▲"
        let mode = if ro || col = "Index" then "view only" else "saved to .si4"
        sprintf "Sorted: %s %s (%s)" col arrow mode

let private activeSortStatus (m: Model) =
    let col, desc = activeSort m
    let ro =
        if m.ActiveDbId = 0 then true
        else
            match findOpenDb m.ActiveDbId m.OpenDbs with
            | Some d -> d.ReadOnly
            | None -> true
    formatSortStatus col desc ro

let private withClipbaseAppend (gameData: byte array array) (gameHeaders: GameHeaderVm array) (m: Model) =
    if isNull gameData then nullArg "gameData"
    if isNull gameHeaders then nullArg "gameHeaders"
    if gameData.Length <> gameHeaders.Length then
        invalidOp "Clipbase game data and headers must be appended together."
    let oldLen = m.ClipbaseGameHeaders.Length
    let combinedData = Array.append m.ClipbaseGameData gameData
    let combinedHeaders = Array.append m.ClipbaseGameHeaders gameHeaders
    let allVisible = Array.init combinedHeaders.Length (fun i -> i, 0)
    for index = 0 to gameHeaders.Length - 1 do
        if gameHeaders[index].Index <> oldLen + index then
            invalidOp (sprintf "Clipbase header %d is out of append order." gameHeaders[index].Index)
    { m with
        ClipbaseGameData = combinedData
        ClipbaseGameHeaders = combinedHeaders
        ClipbaseVisible = allVisible }

let private withDbFiltered (dbId: int) (count: int) (m: Model) =
    if dbId = 0 then m
    else
        let updated =
            m.OpenDbs
            |> List.map (fun d -> if d.Id = dbId then { d with Filtered = count } else d)
        { m with OpenDbs = updated }

let private withDbVisibleHeaders (dbId: int) (gameIds: int array) (m: Model) =
    let updated =
        m.OpenDbs
        |> List.map (fun d ->
            if d.Id <> dbId then d
            elif gameIds.Length = d.Total && (gameIds |> Array.mapi (fun i id -> i = id) |> Array.forall id) then
                { d with VisibleHeaders = AllFileGames }
            else
                { d with VisibleHeaders = FilteredFileGames gameIds })
    { m with OpenDbs = updated }

let private withFileHeaderProjection (dbId: int) (projection: FileHeaderProjection) (m: Model) =
    let entries = lazy projection.Entries
    let names = lazy projection.Namebase
    entries.Value |> ignore
    names.Value |> ignore
    let updated =
        m.OpenDbs
        |> List.map (fun d ->
            if d.Id = dbId then
                { d with
                    IndexEntries = Some entries
                    PlayerNames = Some names
                    VisibleHeaders = projection.VisibleHeaders }
            else d)
    { m with OpenDbs = updated }

let private clipbaseHeaderProvider (headers: GameHeaderVm array) (visible: (int * int) array) : (int -> int -> GameHeaderVm array) option =
    if visible.Length = 0 then None
    else
        Some (fun start count ->
            Array.init count (fun offset ->
                let filteredPos = start + offset
                let gameId, matchPly = visible[filteredPos]
                { headers[gameId] with FilteredPos = filteredPos; MatchPly = matchPly }))

let private fileHeaderProvider (db: OpenDbState) =
    match db.VisibleHeaders, db.IndexEntries, db.PlayerNames with
    | AllFileGames, _, playerNames ->
        Some (fun start count ->
            let _, entries = readEntriesRange (db.Path + ".si4") start count
            let namebase =
                match playerNames with
                | Some names -> names.Value
                | None -> readNameBase (db.Path + ".sn4")
            entries
            |> Array.mapi (fun offset entry ->
                toSi4GameHeader (start + offset) entry namebase
                |> toGameHeaderVm))
    | FilteredFileGames gameIds, Some entries, Some names ->
        let index = entries.Value
        let namebase = names.Value
        Some (fun start count ->
            Array.init count (fun offset ->
                let filteredPos = start + offset
                toSi4GameHeader filteredPos index[gameIds[filteredPos]] namebase
                |> toGameHeaderVm))
    | MatchedFileGames matches, Some entries, Some names ->
        let index = entries.Value
        let namebase = names.Value
        Some (fun start count ->
            Array.init count (fun offset ->
                let filteredPos = start + offset
                let gameId, matchPly = matches[filteredPos]
                let header = toSi4GameHeader filteredPos index[gameId] namebase
                { header with MatchPly = matchPly } |> toGameHeaderVm))
    | _ -> None

let private activeHeaderProvider (dbId: int) (m: Model) =
    if dbId = 0 then clipbaseHeaderProvider m.ClipbaseGameHeaders m.ClipbaseVisible
    else findOpenDb dbId m.OpenDbs |> Option.bind fileHeaderProvider

let private withDbSort (dbId: int) (col: string option) (desc: bool) (m: Model) =
    if dbId = 0 then
        { m with ClipSortCol = col; ClipSortDesc = desc }
    else
        let updated =
            m.OpenDbs
            |> List.map (fun d ->
                if d.Id = dbId then { d with SortCol = col; SortDesc = desc }
                else d)
        { m with OpenDbs = updated }

let private invalidateIndexEntriesForDb (dbId: int) (m: Model) =
    let updated =
        m.OpenDbs
        |> List.map (fun d -> if d.Id = dbId then { d with IndexEntries = None } else d)
    { m with OpenDbs = updated }

let private invalidateTreeCacheForDb (dbId: int) (cache: Dictionary<int * string, TreeCacheEntry>) =
    let toRemove =
        cache.Keys
        |> Seq.filter (fun (id, _) -> id = dbId)
        |> Seq.toArray
    for k in toRemove do
        cache.Remove(k) |> ignore

let init () =
    let choices = ObservableCollection<TreeDbChoice>()
    choices.Add({ Id = None; Label = "(Active DB)" })
    choices.Add({ Id = Some 0; Label = "clipbase" })
    let path = if File.Exists defaultStockfishPath then defaultStockfishPath else ""
    { ClipbaseGameHeaders = [||]
      ClipbaseGameData = [||]
      ClipbaseVisible = [||]
      ClipSortCol = None
      ClipSortDesc = false
      OpenDbs = []
      NextDbId = 1
      ActiveDbId = 0
      TreeDbId = None
      TreeDbChoices = choices
      TreeCache = Dictionary<int * string, TreeCacheEntry>()
      Games = VirtualGameList(0, None)
      SelectedIndex = -1
      CurrentGameHeader = None
      CurrentPgn = ""
      PosState = defaultPos ()
      FileGameSession = None
      BoardFlipped = false
      PlayerFilter = ""
      EventFilter = ""
      MinEloFilter = ""
      YearFilter = ""
      FilterByPosition = true
      AutoRefreshTree = false
      SearchSeq = 0
      PendingTreeSearch = false
      IsOpening = false
      IsFiltering = false
      IsSearching = false
      IsSorting = false
      IsExporting = false
      SortStatus = ""
      TreeStatus = ""
      TreeMoves = [||]
      TreeTotal = None
      SelectedToolTab = 0
      EnginePath = path
      EngineRunning = false
      MultiPv = 2
      EngineSnapshot = { Lines = [||]; BestNps = 0L; MaxDepth = 0 }
      EngineError = ""
      CommentDraft = "" }, Cmd.ofSub registerDispatch

let private tryParseInt (s: string) =
    match Int32.TryParse(if isNull s then "" else s.Trim()) with
    | true, v when v > 0 -> v
    | _ -> 0

let private createClipbaseGameComponents (header: GameHeaderVm) (bytes: byte array) =
    if isNull bytes || bytes.Length = 0 then
        invalidOp (sprintf "Clipbase game %d has no SG4 data." header.Index)

    let names =
        { TimeStamp = 0u
          Players = { Names = [| header.White; header.Black |]; Frequencies = [| 1; 1 |] }
          Events = { Names = [| header.Event |]; Frequencies = [| 1 |] }
          Sites = { Names = [| header.Site |]; Frequencies = [| 1 |] }
          Rounds = { Names = [| header.Round |]; Frequencies = [| 1 |] } }
    let entry =
        { GameIndex = header.Index
          Offset = 0u
          Length = bytes.Length
          Flags = 0us
          WhiteId = 0
          BlackId = 1
          EventId = 0
          SiteId = 0
          RoundId = 0
          ResultCode = header.ResultCode
          EcoCode = uint16 header.EcoCode
          Year = header.Year
          Month = header.Month
          Day = header.Day
          WhiteElo = header.WhiteElo
          BlackElo = header.BlackElo
          WhiteRatingType = header.WhiteRatingType
          BlackRatingType = header.BlackRatingType
          EventYear = header.EventYear
          EventMonth = header.EventMonth
          EventDay = header.EventDay
          NumHalfMoves = header.NumHalfMoves
          StoredLineCode = 0uy }
    entry, names, decodeGameBytes bytes

let private createClipbaseGameSession (clipbaseGameHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (row: GameHeaderVm) =
    if row.Index < 0 || row.Index >= clipbaseGameHeaders.Length || row.Index >= clipbaseGameData.Length then
        invalidOp (sprintf "Clipbase game %d has no managed header or SG4 record." row.Index)
    let header = clipbaseGameHeaders[row.Index]
    if header.Index <> row.Index then
        invalidOp (sprintf "Clipbase header at index %d does not match game %d." row.Index header.Index)
    let gameData = clipbaseGameData[header.Index]
    if isNull gameData || gameData.Length = 0 then
        invalidOp (sprintf "Clipbase game %d has empty SG4 data." header.Index)

    let currentHeader = { header with FilteredPos = row.FilteredPos; MatchPly = row.MatchPly }
    let entry, names, game = createClipbaseGameComponents currentHeader gameData
    createGameSession entry names game currentHeader.MatchPly

let private loadRow (dbState: OpenDbState option) (games: VirtualGameList) (clipbaseGameHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (count: int) (idx: int) =
    if idx >= 0 && idx < count then
        let row = games.GetHeaderAt(idx)
        match dbState with
        | Some state ->
            let entries =
                match state.IndexEntries with
                | Some index -> index.Value
                | None -> readAllEntries (state.Path + ".si4") |> snd
            if row.Index < 0 || row.Index >= entries.Length then
                invalidOp (sprintf "Selected game index %d is outside the .si4 index." row.Index)
            let names =
                match state.PlayerNames with
                | Some namebase -> namebase.Value
                | None -> readNameBase (state.Path + ".sn4")
            let entry = entries[row.Index]
            let game = readAndDecodeGame (state.Path + ".sg4") entry.Offset entry.Length
            let session = createGameSession entry names game row.MatchPly
            Some row, session.Pgn, fromGamePositionState session.State, Some session
        | None ->
            let session = createClipbaseGameSession clipbaseGameHeaders clipbaseGameData row
            Some row, session.Pgn, fromGamePositionState session.State, Some session
    else
        None, "", defaultPos (), None

let private currentComment (session: GameSession option) =
    session |> Option.map (fun gameSession -> gameSession.CurrentComment) |> Option.defaultValue ""

let private makeGameList (dbState: OpenDbState option) (clipbaseGameHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (count: int) (headerProvider: (int -> int -> GameHeaderVm array) option) =
    let list = VirtualGameList(count, headerProvider)
    let selected = if count > 0 then 0 else -1
    let hdr, pgn, pos, session = loadRow dbState list clipbaseGameHeaders clipbaseGameData count selected
    count, list, selected, hdr, pgn, pos, session

let private openDbAsync (basePath: string) (dbName: string) () =
    async {
        let si4Path = basePath + ".si4"
        let sn4Path = basePath + ".sn4"
        let sg4Path = basePath + ".sg4"
        let header, entries = readAllEntries si4Path
        let names = readNameBase sn4Path
        if entries.Length <> header.NumGames then
            invalidOp (sprintf "The .si4 header declares %d games but contains %d entries." header.NumGames entries.Length)
        use sg4 = new FileStream(sg4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
        let readOnly =
            try
                use writeProbe = new FileStream(si4Path, FileMode.Open, FileAccess.Write, FileShare.ReadWrite)
                false
            with
            | :? UnauthorizedAccessException -> true
            | :? IOException -> true
            | :? System.Security.SecurityException -> true
        return basePath, dbName, readOnly, header.NumGames, header.NumGames, names, entries
    }

let private getFileEntries (state: OpenDbState) =
    match state.IndexEntries with
    | Some index -> index.Value
    | None -> readAllEntries (state.Path + ".si4") |> snd

let private getFileNamebase (state: OpenDbState) =
    match state.PlayerNames with
    | Some namebase -> namebase.Value
    | None -> readNameBase (state.Path + ".sn4")

let private copyGameIdsToClipbase (state: OpenDbState) (existingClipHeaders: GameHeaderVm array) (gameIds: int array) =
    if isNull gameIds then nullArg "gameIds"
    let entries = getFileEntries state
    let names = getFileNamebase state

    let playerIds = Dictionary<string, int>(StringComparer.Ordinal)
    let mutable nextPlayerId = 0
    for h in existingClipHeaders do
        if not (String.IsNullOrEmpty h.White) && not (playerIds.ContainsKey h.White) then
            let id = if h.WhiteId >= 0 && h.WhiteId >= nextPlayerId then h.WhiteId else nextPlayerId
            playerIds[h.White] <- id
            nextPlayerId <- max nextPlayerId (id + 1)
        if not (String.IsNullOrEmpty h.Black) && not (playerIds.ContainsKey h.Black) then
            let id = if h.BlackId >= 0 && h.BlackId >= nextPlayerId then h.BlackId else nextPlayerId
            playerIds[h.Black] <- id
            nextPlayerId <- max nextPlayerId (id + 1)

    let getOrAddPlayerId (name: string) =
        if String.IsNullOrEmpty name then -1
        else
            match playerIds.TryGetValue(name) with
            | true, id -> id
            | false, _ ->
                let id = nextPlayerId
                playerIds[name] <- id
                nextPlayerId <- nextPlayerId + 1
                id

    use sg4 = new FileStream(state.Path + ".sg4", FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
    let baseIndex = existingClipHeaders.Length
    let copiedData = Array.zeroCreate<byte array> gameIds.Length
    let copiedHeaders = Array.zeroCreate<GameHeaderVm> gameIds.Length

    for i = 0 to gameIds.Length - 1 do
        let gameId = gameIds[i]
        if gameId < 0 || gameId >= entries.Length then
            invalidArg "gameIds" (sprintf "Game ID %d is outside the .si4 index." gameId)
        let entry = entries[gameId]
        if entry.Length <= 0 then
            invalidOp (sprintf "SG4 record length invalid for source game %d." gameId)
        sg4.Seek(int64 entry.Offset, SeekOrigin.Begin) |> ignore
        let gameData = Array.zeroCreate<byte> entry.Length
        sg4.ReadExactly(gameData, 0, entry.Length)
        copiedData[i] <- gameData

        let newIdx = baseIndex + i
        let vm = toSi4GameHeader newIdx entry names |> toGameHeaderVm
        copiedHeaders[i] <-
            { vm with
                FilteredPos = newIdx
                Index = newIdx
                GameNumber = newIdx + 1
                MatchPly = 0
                WhiteId = getOrAddPlayerId vm.White
                BlackId = getOrAddPlayerId vm.Black
                WhiteRatingType = entry.WhiteRatingType
                BlackRatingType = entry.BlackRatingType
                EcoCode = int entry.EcoCode
                EventYear = entry.EventYear
                EventMonth = entry.EventMonth
                EventDay = entry.EventDay
                Round = getName names.Rounds entry.RoundId }

    gameIds.Length, copiedData, copiedHeaders

let private playerNameTableFromHeaders (headers: GameHeaderVm array) =
    let mutable maxId = -1
    for header in headers do
        if header.WhiteId >= 0 && not (String.IsNullOrEmpty header.White) then
            maxId <- max maxId header.WhiteId
        if header.BlackId >= 0 && not (String.IsNullOrEmpty header.Black) then
            maxId <- max maxId header.BlackId

    if maxId = Int32.MaxValue then invalidOp "Player IDs exceed the supported range."
    let names = Array.create (maxId + 1) ""
    let frequencies = Array.zeroCreate<int> names.Length
    let addPlayer id name =
        if id >= 0 && not (String.IsNullOrEmpty name) then
            names[id] <- name
            frequencies[id] <- frequencies[id] + 1
    for header in headers do
        addPlayer header.WhiteId header.White
        addPlayer header.BlackId header.Black
    { Names = names; Frequencies = frequencies }

let private filterHeaderAsync (dbState: OpenDbState option) (dbId: int) (clipbaseHeaders: GameHeaderVm array) (player: string) (ev: string) (minElo: int) (year: int) () =
    async {
        match dbState with
        | Some state ->
            let entries = getFileEntries state
            let names = getFileNamebase state
            let gameIds = filterByHeader entries names.Players.Names names.Events.Names player ev minElo year
            return dbId, "", false, gameIds.Length, None, None, Some gameIds, None
        | None ->
            let keys = clipbaseHeaders |> Array.map toGameSortKey
            let filtered = filterGameKeysByHeader keys player ev minElo year
            let visible = filtered |> Array.map (fun k -> k.GameIndex, k.MatchPly)
            return dbId, "", false, visible.Length, None, None, None, Some visible
    }

let private resetFilterAsync (dbState: OpenDbState option) (dbId: int) (clipbaseHeaders: GameHeaderVm array) () =
    async {
        match dbState with
        | Some state ->
            let ids = allGameIds (getFileEntries state)
            return dbId, "", false, ids.Length, None, None, Some ids, None
        | None ->
            let visible = Array.init clipbaseHeaders.Length (fun i -> i, 0)
            return dbId, "", false, visible.Length, None, None, None, Some visible
    }

let private filterPlayerAsync (dbState: OpenDbState option) (dbId: int) (clipbaseHeaders: GameHeaderVm array) (playerId: int) (colorMode: int) (copyToClipbase: bool) () =
    async {
        match dbState with
        | Some state ->
            let gameIds = filterByPlayer (getFileEntries state) playerId colorMode
            if copyToClipbase then
                let copied, copiedData, copiedHeaders = copyGameIdsToClipbase state clipbaseHeaders gameIds
                return dbId, sprintf "Copied %d games to Clipbase" copied, true, gameIds.Length, Some copiedData, Some copiedHeaders, Some gameIds, None
            else
                return dbId, "", false, gameIds.Length, None, None, Some gameIds, None
        | None ->
            let keys = clipbaseHeaders |> Array.map toGameSortKey
            let filtered = filterGameKeysByPlayer keys playerId colorMode
            let visible = filtered |> Array.map (fun k -> k.GameIndex, k.MatchPly)
            return dbId, "", false, visible.Length, None, None, None, Some visible
    }

let private inspectDbAsync (basePath: string) (selectedIndexOpt: int option) () =
    async {
        let si4Path = basePath + ".si4"
        let sn4Path = basePath + ".sn4"
        let sg4Path = basePath + ".sg4"
        let nb = readNameBase sn4Path
        let stats = verifyGames basePath 25000

        let entryText =
            match selectedIndexOpt with
            | Some gameIdx ->
                let e = readEntry si4Path gameIdx
                let wName = getName nb.Players e.WhiteId
                let bName = getName nb.Players e.BlackId
                let eName = getName nb.Events e.EventId
                let sName = getName nb.Sites e.SiteId
                let rName = getName nb.Rounds e.RoundId
                let dg = readAndDecodeGame sg4Path e.Offset e.Length
                let movesText = formatMovesText dg
                sprintf
                    "\n\nSelected Game #%d:\n%s (%d) -- %s (%d)\nEvent: %s (Round %s) | Site: %s\nDate: %04d.%02d.%02d | Moves: %d\nMoves: %s\nFinal FEN: %s"
                    (e.GameIndex + 1) wName e.WhiteElo bName e.BlackElo
                    eName rName sName
                    e.Year e.Month e.Day ((e.NumHalfMoves + 1) / 2)
                    movesText dg.FinalFen
            | None -> ""

        let errBlock =
            if stats.SampleErrors.IsEmpty then ""
            else "\n\nErrors:\n" + String.concat "\n" stats.SampleErrors

        let summary =
            sprintf
                "File: %s\nTotal Games: %s | Tested in pure F#: %s (%d ms)\nSucceeded: %s | Failed: %d | Ply Mismatches: %d\nFeatures seen -> Promotions: %d | Variations: %d | Comments: %d | NAGs: %d | Custom FENs: %d%s%s"
                si4Path
                (stats.TotalInDb.ToString("N0"))
                (stats.GamesTested.ToString("N0"))
                stats.ElapsedMs
                (stats.Succeeded.ToString("N0"))
                stats.Failed
                stats.HalfMoveMismatches
                stats.Promotions
                stats.Variations
                stats.Comments
                stats.Nags
                stats.NonStandardStarts
                errBlock
                entryText

        return summary
    }

let private searchClipbasePositionTree (clipbaseHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (fen: string) =
    let entries =
        clipbaseHeaders
        |> Array.mapi (fun i header ->
            { GameIndex = header.Index
              RowIndex = i
              ResultCode = header.ResultCode
              WhiteElo = header.WhiteElo
              BlackElo = header.BlackElo })

    let loadGame (entry: PositionTreeEntry) =
        let gameData = clipbaseGameData[entry.GameIndex]
        if isNull gameData || gameData.Length = 0 then
            invalidOp (sprintf "Clipbase game %d has empty SG4 data." entry.GameIndex)
        decodeGameBytes gameData

    let tree : PositionTreeResult = searchPositionTreeEntries entries fen loadGame
    { MatchingGames = tree.MatchingGames
      FilteredTotal = tree.MatchedPositions.Length
      TotalRow = tree.TotalRow
      Moves = tree.Moves },
    tree.MatchedPositions

let private searchTreeAsync (dbState: OpenDbState option) (clipbaseHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (fen: string) (fenKey: string) (updateFilter: bool) (seqNum: int) (dbId: int) (ct: CancellationToken) () =
    async {
        match dbState with
        | Some state ->
            let entries = getFileEntries state
            let namebase = getFileNamebase state
            let tree : PositionTreeResult= searchPositionTreeFileCancellable (state.Path + ".sg4") entries fen ct
            let filteredTotal =
                if updateFilter then tree.MatchedPositions.Length
                else state.Filtered
            let projection =
                if updateFilter then
                    Some
                        { VisibleHeaders = MatchedFileGames tree.MatchedPositions
                          Entries = entries
                          Namebase = namebase }
                else None
            let cacheMatches =
                if tree.MatchedPositions.Length <= 500000 then Some tree.MatchedPositions
                else None
            let vm =
                { MatchingGames = tree.MatchingGames
                  FilteredTotal = filteredTotal
                  TotalRow = tree.TotalRow
                  Moves = tree.Moves }
            return seqNum, dbId, fenKey, vm, projection, None, cacheMatches
        | None ->
            let vm, matches = searchClipbasePositionTree clipbaseHeaders clipbaseGameData fen
            let clipMatches = if updateFilter then Some matches else None
            let cacheMatches =
                if matches.Length <= 500000 then Some matches
                else None
            return seqNum, dbId, fenKey, vm, None, clipMatches, cacheMatches
    }

let private applyTreeCacheHit (treeDbId: int) (cached: TreeCacheEntry) (model: Model) =
    let applyFilter = shouldApplyPositionFilter model
    let m1 =
        { model with
            SearchSeq = model.SearchSeq + 1
            PendingTreeSearch = false
            IsSearching = false
            TreeMoves = cached.Moves
            TreeTotal = cached.Total
            TreeStatus = sprintf "%s games (cached)" (cached.MatchingGames.ToString("N0")) }
    if applyFilter then
        match cached.MatchedPositions with
        | Some pairs ->
            let m2 =
                if treeDbId = 0 then
                    { m1 with ClipbaseVisible = pairs }
                else
                    match findOpenDb treeDbId m1.OpenDbs with
                    | Some state ->
                        let proj =
                            { VisibleHeaders = MatchedFileGames pairs
                              Entries = getFileEntries state
                              Namebase = getFileNamebase state }
                        m1 |> withDbFiltered treeDbId pairs.Length |> withFileHeaderProjection treeDbId proj
                    | None -> m1
                |> withDbSort treeDbId None false
            if treeDbId = m2.ActiveDbId then
                let headerProvider = activeHeaderProvider treeDbId m2
                { m2 with
                    Games = VirtualGameList(pairs.Length, headerProvider)
                    SelectedIndex = -1
                    SortStatus = "" }, Cmd.none
            else
                m2, Cmd.none
        | None -> m1, Cmd.none
    else
        m1, Cmd.none

let private tryGetTreeCache (treeDbId: int) (fenKey: string) (model: Model) =
    match model.TreeCache.TryGetValue((treeDbId, fenKey)) with
    | true, cached ->
        if not (shouldApplyPositionFilter model) || cached.MatchedPositions.IsSome then Some cached
        else None
    | false, _ -> None

let private startTreeSearchNow (model: Model) =
    cancelTreeDebounce ()
    match resolveTreeDbId model with
    | Some treeDbId when dbTotalById treeDbId model > 0 ->
        let fenKey = normalizeFenKey model.PosState.Fen
        match tryGetTreeCache treeDbId fenKey model with
        | Some cached ->
            cancelActiveTreeSearch ()
            applyTreeCacheHit treeDbId cached model
        | None ->
            let nextSeq = model.SearchSeq + 1
            if model.IsSearching then
                cancelActiveTreeSearch ()
                { model with SearchSeq = nextSeq; PendingTreeSearch = true; TreeStatus = "Updating Tree..." }, Cmd.none
            else
                cancelActiveTreeSearch ()
                let cts = new CancellationTokenSource()
                treeSearchCts <- Some cts
                let applyFilter = shouldApplyPositionFilter model
                { model with
                    SearchSeq = nextSeq
                    IsSearching = true
                    PendingTreeSearch = false
                    TreeStatus = "Updating Tree..." },
                Cmd.OfAsync.either
                    (searchTreeAsync (findOpenDb treeDbId model.OpenDbs) model.ClipbaseGameHeaders model.ClipbaseGameData model.PosState.Fen fenKey applyFilter nextSeq treeDbId cts.Token)
                    ()
                    PositionSearchDone
                    PositionSearchFailed
    | _ ->
        { model with TreeMoves = [||]; TreeTotal = None; TreeStatus = "" }, Cmd.none

let private scheduleAutoTree (model: Model) =
    if not model.AutoRefreshTree then
        model, Cmd.none
    else
        match resolveTreeDbId model with
        | Some treeDbId when dbTotalById treeDbId model > 0 ->
            let fenKey = normalizeFenKey model.PosState.Fen
            match tryGetTreeCache treeDbId fenKey model with
            | Some cached ->
                cancelTreeDebounce ()
                cancelActiveTreeSearch ()
                applyTreeCacheHit treeDbId cached model
            | None ->
                if model.IsSearching then
                    cancelActiveTreeSearch ()
                let nextSeq = model.SearchSeq + 1
                scheduleTreeDebounce nextSeq
                { model with
                    SearchSeq = nextSeq
                    TreeStatus = if model.IsSearching then "Updating Tree..." else "Waiting..." }, Cmd.none
        | _ ->
            { model with TreeMoves = [||]; TreeTotal = None; TreeStatus = "" }, Cmd.none

let private exportClipbasePgn (clipbaseHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (clipbaseVisible: (int * int) array) (path: string) =
    if String.IsNullOrWhiteSpace path then invalidArg "path" "PGN path cannot be empty."

    use output = new StreamWriter(path, false, System.Text.UTF8Encoding(false))
    for gameId, _ in clipbaseVisible do
        if gameId < 0 || gameId >= clipbaseGameData.Length || gameId >= clipbaseHeaders.Length then
            invalidOp (sprintf "Clipbase game %d has no managed header or SG4 record." gameId)
        let header = clipbaseHeaders[gameId]
        let gameData = clipbaseGameData[gameId]
        if isNull gameData || gameData.Length = 0 then
            invalidOp (sprintf "Clipbase game %d has empty SG4 data." gameId)
        let entry, names, game = createClipbaseGameComponents header gameData
        let pgn = formatPgnGame entry names game
        output.Write(pgn)
        if not (pgn.EndsWith("\n", StringComparison.Ordinal)) then
            output.Write("\n\n")
        elif pgn.Length < 2 || pgn[pgn.Length - 2] <> '\n' then
            output.Write('\n')

    clipbaseVisible.Length

let private sortAsync (dbState: OpenDbState option) (dbId: int) (clipbaseHeaders: GameHeaderVm array) (clipbaseVisible: (int * int) array) (col: string) (desc: bool) () =
    async {
        match dbState with
        | Some state ->
            let entries = getFileEntries state
            let names = getFileNamebase state
            let visibleHeaders =
                match state.VisibleHeaders with
                | AllFileGames ->
                    let gameIds = allGameIds entries
                    FilteredFileGames (sortGameIds entries names gameIds col desc)
                | FilteredFileGames visibleIds ->
                    FilteredFileGames (sortGameIds entries names visibleIds col desc)
                | MatchedFileGames matches ->
                    MatchedFileGames (sortMatchedGamePositions entries names matches col desc)
            let projection = { VisibleHeaders = visibleHeaders; Entries = entries; Namebase = names }

            if not state.ReadOnly then
                let orderedGameIds = sortGameIds entries names (allGameIds entries) col desc
                let newEntries = writeSortedEntries (state.Path + ".si4") orderedGameIds
                let remappedHeaders =
                    match projection.VisibleHeaders with
                    | AllFileGames -> AllFileGames
                    | FilteredFileGames gameIds ->
                        FilteredFileGames (remapGameIdsByOffset entries newEntries gameIds)
                    | MatchedFileGames matches ->
                        MatchedFileGames (remapMatchedGamePositionsByOffset entries newEntries matches)
                let persisted = { projection with VisibleHeaders = remappedHeaders; Entries = newEntries }
                return dbId, col, desc, true, Some (SortedFileView persisted)
            else
                return dbId, col, desc, false, Some (SortedFileView projection)
        | None ->
            let keys =
                clipbaseVisible
                |> Array.map (fun (gameId, matchPly) ->
                    { toGameSortKey clipbaseHeaders[gameId] with MatchPly = matchPly })
            let sortedKeys = sortGameKeys keys col desc
            let sortedVisible = sortedKeys |> Array.map (fun k -> k.GameIndex, k.MatchPly)
            return dbId, col, desc, false, Some (SortedClipbaseView sortedVisible)
    }

let private exportPgnAsync (dbState: OpenDbState option) (clipbaseHeaders: GameHeaderVm array) (clipbaseGameData: byte array array) (clipbaseVisible: (int * int) array) (path: string) () =
    async {
        let count =
            match dbState with
            | Some state ->
                let entries = getFileEntries state
                let names = getFileNamebase state
                let gameIds =
                    match state.VisibleHeaders with
                    | AllFileGames -> allGameIds entries
                    | FilteredFileGames visibleIds -> visibleIds
                    | MatchedFileGames matches -> matches |> Array.map fst
                exportFilteredPgn (state.Path + ".sg4") entries names gameIds path
            | None ->
                exportClipbasePgn clipbaseHeaders clipbaseGameData clipbaseVisible path
        return count, path
    }

let private syncEngineIfRunning (model: Model) =
    if model.EngineRunning && not (String.IsNullOrWhiteSpace model.EnginePath) then
        engineSession.Analyze(model.EnginePath, model.MultiPv, model.PosState.Fen)

let private switchToDbState (targetId: int) (model: Model) =
    let next = { model with ActiveDbId = targetId }
    let keepTree = next.TreeDbId.IsSome
    if hasActiveDb next then
        let dbState = findOpenDb targetId next.OpenDbs
        let headerProvider = activeHeaderProvider targetId next
        let _, list, selected, hdr, pgn, pos, session =
            makeGameList dbState next.ClipbaseGameHeaders next.ClipbaseGameData (activeFiltered next) headerProvider
        let nextModel =
            { next with
                Games = list
                SelectedIndex = selected
                CurrentGameHeader = hdr
                CurrentPgn = pgn
                PosState = pos
                FileGameSession = session
                CommentDraft = currentComment session
                SortStatus = activeSortStatus next
                TreeMoves = if keepTree then next.TreeMoves else [||]
                TreeTotal = if keepTree then next.TreeTotal else None
                TreeStatus = if keepTree then next.TreeStatus else "" }
        syncEngineIfRunning nextModel
        scheduleAutoTree nextModel
    else
        model, Cmd.none

let update msg model =
    match msg with
    | NewClicked ->
        if isBusy model then
            model, Cmd.none
        elif model.OpenDbs.Length >= MaxOpenDatabases then
            MessageBox.Show(
                sprintf "Maximum of %d open databases reached. Close one first." MaxOpenDatabases,
                "New Database",
                MessageBoxButton.OK,
                MessageBoxImage.Information) |> ignore
            model, Cmd.none
        else
            let dlg =
                SaveFileDialog(
                    Title = "New Scid Database",
                    Filter = "Scid databases (*.si4)|*.si4",
                    DefaultExt = ".si4",
                    AddExtension = true,
                    OverwritePrompt = true)
            if dlg.ShowDialog() = Nullable true then
                let basePath = Path.ChangeExtension(dlg.FileName, null)
                let alreadyOpen =
                    model.OpenDbs
                    |> List.tryFind (fun d -> String.Equals(d.Path, basePath, StringComparison.OrdinalIgnoreCase))
                match alreadyOpen with
                | Some existing ->
                    MessageBox.Show(
                        sprintf "\"%s\" is currently open. Close it first before recreating it." existing.Name,
                        "New Database",
                        MessageBoxButton.OK,
                        MessageBoxImage.Warning) |> ignore
                    model, Cmd.none
                | None ->
                    let dbName = Path.GetFileName(basePath)
                    createEmptyDatabase basePath
                    let newId = model.NextDbId
                    let entry =
                        { Id = newId
                          Name = dbName
                          Path = basePath
                          ReadOnly = false
                          Total = 0
                          Filtered = 0
                          SortCol = None
                          SortDesc = false
                          PlayerNames = Some (lazy (readNameBase (basePath + ".sn4")))
                          IndexEntries = Some (lazy (readAllEntries (basePath + ".si4") |> snd))
                          VisibleHeaders = AllFileGames }
                    model.TreeDbChoices.Add({ Id = Some newId; Label = dbName })
                    let keepTree = model.TreeDbId.IsSome
                    let nextModel =
                        { model with
                            OpenDbs = model.OpenDbs @ [ entry ]
                            NextDbId = newId + 1
                            ActiveDbId = newId
                            Games = VirtualGameList(0, None)
                            SelectedIndex = -1
                            CurrentGameHeader = None
                            CurrentPgn = ""
                            PosState = defaultPos ()
                            FileGameSession = None
                            CommentDraft = ""
                            SortStatus = ""
                            TreeMoves = if keepTree then model.TreeMoves else [||]
                            TreeTotal = if keepTree then model.TreeTotal else None
                            TreeStatus = if keepTree then model.TreeStatus else "" }
                    syncEngineIfRunning nextModel
                    scheduleAutoTree nextModel
            else
                model, Cmd.none

    | OpenClicked ->
        if isBusy model then
            model, Cmd.none
        else
            let dlg = OpenFileDialog(Filter = "Scid databases (*.si4)|*.si4")
            if dlg.ShowDialog() = Nullable true then
                let basePath = Path.ChangeExtension(dlg.FileName, null)
                let alreadyOpen =
                    model.OpenDbs
                    |> List.tryFind (fun d -> String.Equals(d.Path, basePath, StringComparison.OrdinalIgnoreCase))
                match alreadyOpen with
                | Some existing ->
                    switchToDbState existing.Id model
                | None ->
                    if model.OpenDbs.Length >= MaxOpenDatabases then
                        MessageBox.Show(
                            sprintf "Maximum of %d open databases reached. Close one first." MaxOpenDatabases,
                            "Open Database",
                            MessageBoxButton.OK,
                            MessageBoxImage.Information) |> ignore
                        model, Cmd.none
                    else
                        let dbName = Path.GetFileName(basePath)
                        { model with
                            IsOpening = true
                            SortStatus = sprintf "Opening %s..." dbName },
                        Cmd.OfAsync.either (openDbAsync basePath dbName) () OpenDone OpenFailed
            else
                model, Cmd.none

    | OpenDone (basePath, dbName, ro, total, filtered, names, entries) ->
        let newId = model.NextDbId
        let entry =
            { Id = newId
              Name = dbName
              Path = basePath
              ReadOnly = ro
              Total = total
              Filtered = filtered
              SortCol = None
              SortDesc = false
              PlayerNames = Some (lazy names)
              IndexEntries = Some (lazy entries)
              VisibleHeaders = AllFileGames }
        let _, list, selected, hdr, pgn, pos, session =
            makeGameList (Some entry) model.ClipbaseGameHeaders model.ClipbaseGameData filtered (fileHeaderProvider entry)
        model.TreeDbChoices.Add({ Id = Some newId; Label = dbName })
        let keepTree = model.TreeDbId.IsSome
        let nextModel =
            { model with
                IsOpening = false
                OpenDbs = model.OpenDbs @ [ entry ]
                NextDbId = newId + 1
                ActiveDbId = newId
                Games = list
                SelectedIndex = selected
                CurrentGameHeader = hdr
                CurrentPgn = pgn
                PosState = pos
                FileGameSession = session
                CommentDraft = currentComment session
                SortStatus = ""
                TreeMoves = if keepTree then model.TreeMoves else [||]
                TreeTotal = if keepTree then model.TreeTotal else None
                TreeStatus = if keepTree then model.TreeStatus else "" }
        syncEngineIfRunning nextModel
        scheduleAutoTree nextModel

    | OpenFailed ex ->
        MessageBox.Show(
            sprintf "Failed to open database: %s" ex.Message,
            "Open Database",
            MessageBoxButton.OK,
            MessageBoxImage.Error) |> ignore
        { model with IsOpening = false; SortStatus = "Open failed" }, Cmd.none

    | CloseDbClicked ->
        if isBusy model || model.ActiveDbId = 0 then
            model, Cmd.none
        else
            let closingId = model.ActiveDbId
            match findOpenDb closingId model.OpenDbs with
            | None -> model, Cmd.none
            | Some _ ->
                if model.TreeDbId = Some closingId || (model.TreeDbId.IsNone && model.ActiveDbId = closingId) then
                    cancelActiveTreeSearch ()
                invalidateTreeCacheForDb closingId model.TreeCache
                let idxToRemove =
                    model.TreeDbChoices
                    |> Seq.tryFindIndex (fun c -> c.Id = Some closingId)
                idxToRemove |> Option.iter model.TreeDbChoices.RemoveAt

                let remaining = model.OpenDbs |> List.filter (fun d -> d.Id <> closingId)
                let fallbackId =
                    match List.tryLast remaining with
                    | Some d -> d.Id
                    | None -> 0
                let newTreeId =
                    if model.TreeDbId = Some closingId then None
                    else model.TreeDbId
                let updated = { model with OpenDbs = remaining; TreeDbId = newTreeId }
                switchToDbState fallbackId updated

    | ExitClicked ->
        cancelTreeDebounce ()
        cancelActiveTreeSearch ()
        engineSession.Shutdown()
        Application.Current.Shutdown()
        model, Cmd.none

    | SwitchDb targetId ->
        if isBusy model || targetId = model.ActiveDbId then
            model, Cmd.none
        elif targetId = 0 || (findOpenDb targetId model.OpenDbs).IsSome then
            switchToDbState targetId model
        else
            model, Cmd.none

    | SetTreeDbIndex idx ->
        if idx >= 0 && idx < model.TreeDbChoices.Count then
            let chosen = model.TreeDbChoices[idx].Id
            if chosen = model.TreeDbId then
                model, Cmd.none
            else
                let nextModel = { model with TreeDbId = chosen }
                if nextModel.AutoRefreshTree then startTreeSearchNow nextModel
                else nextModel, Cmd.none
        else
            model, Cmd.none

    | SelectGame idx ->
        let count = activeFiltered model
        if hasActiveDb model && idx >= 0 && idx < count then
            let dbState = findOpenDb model.ActiveDbId model.OpenDbs
            let hdr, pgn, pos, session = loadRow dbState model.Games model.ClipbaseGameHeaders model.ClipbaseGameData count idx
            let nextModel =
                { model with
                    SelectedIndex = idx
                    CurrentGameHeader = hdr
                    CurrentPgn = pgn
                    PosState = pos
                    FileGameSession = session
                    CommentDraft = currentComment session }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        else
            { model with SelectedIndex = idx }, Cmd.none

    | MoveStart ->
        match model.FileGameSession with
        | Some session ->
            let pos = session.MoveStart() |> fromGamePositionState
            let nextModel = { model with PosState = pos; CommentDraft = currentComment model.FileGameSession }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        | None -> model, Cmd.none

    | MoveBack ->
        match model.FileGameSession with
        | Some session ->
            let pos = session.MoveBack() |> fromGamePositionState
            let nextModel = { model with PosState = pos; CommentDraft = currentComment model.FileGameSession }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        | None -> model, Cmd.none

    | MoveForward ->
        match model.FileGameSession with
        | Some session ->
            let pos = session.MoveForward() |> fromGamePositionState
            let nextModel = { model with PosState = pos; CommentDraft = currentComment model.FileGameSession }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        | None -> model, Cmd.none

    | MoveEnd ->
        match model.FileGameSession with
        | Some session ->
            let pos = session.MoveEnd() |> fromGamePositionState
            let nextModel = { model with PosState = pos; CommentDraft = currentComment model.FileGameSession }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        | None -> model, Cmd.none

    | MoveToPgnLocation loc ->
        match model.FileGameSession with
        | Some session ->
            let pos = session.MoveToPgnLocation(loc) |> fromGamePositionState
            let nextModel = { model with PosState = pos; CommentDraft = currentComment model.FileGameSession }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        | None -> model, Cmd.none

    | FlipBoard ->
        { model with BoardFlipped = not model.BoardFlipped }, Cmd.none

    | SetPlayerFilter s -> { model with PlayerFilter = s }, Cmd.none
    | SetEventFilter s  -> { model with EventFilter = s }, Cmd.none
    | SetMinEloFilter s -> { model with MinEloFilter = s }, Cmd.none
    | SetYearFilter s   -> { model with YearFilter = s }, Cmd.none
    | SetFilterByPosition b -> { model with FilterByPosition = b }, Cmd.none

    | SetAutoRefreshTree enabled ->
        let nextModel = { model with AutoRefreshTree = enabled }
        if enabled then startTreeSearchNow nextModel
        else
            cancelTreeDebounce ()
            cancelActiveTreeSearch ()
            { nextModel with PendingTreeSearch = false }, Cmd.none

    | PlayTreeMove uci ->
        match model.FileGameSession with
        | Some session when not (String.IsNullOrWhiteSpace uci) ->
            let played, state = session.TryPlayUciMove(uci)
            if not played then model, Cmd.none
            else
                let nextModel =
                    { model with
                        CurrentPgn = session.Pgn
                        PosState = fromGamePositionState state
                        CommentDraft = currentComment model.FileGameSession }
                syncEngineIfRunning nextModel
                scheduleAutoTree nextModel
        | _ -> model, Cmd.none

    | ApplyFilter ->
        if hasActiveDb model && not (isBusy model) && not model.IsSearching then
            let selectedDb = findOpenDb model.ActiveDbId model.OpenDbs
            let minElo = tryParseInt model.MinEloFilter
            let year = tryParseInt model.YearFilter
            { model with IsFiltering = true; SortStatus = "Filtering..." },
            Cmd.OfAsync.either
                (filterHeaderAsync selectedDb model.ActiveDbId model.ClipbaseGameHeaders model.PlayerFilter model.EventFilter minElo year)
                ()
                FilterDone
                FilterFailed
        else model, Cmd.none

    | ResetFilter ->
        if hasActiveDb model && not (isBusy model) && not model.IsSearching then
            let selectedDb = findOpenDb model.ActiveDbId model.OpenDbs
            { model with
                IsFiltering = true
                PlayerFilter = ""
                EventFilter = ""
                MinEloFilter = ""
                YearFilter = ""
                SortStatus = "Resetting filter..." },
            Cmd.OfAsync.either (resetFilterAsync selectedDb model.ActiveDbId model.ClipbaseGameHeaders) () FilterDone FilterFailed
        else model, Cmd.none

    | OpenPlayerSearch ->
        if hasActiveDb model && not (isBusy model) && not model.IsSearching then
            let selectedDb = findOpenDb model.ActiveDbId model.OpenDbs
            let playerNames =
                match selectedDb with
                | Some state -> (getFileNamebase state).Players
                | None -> playerNameTableFromHeaders model.ClipbaseGameHeaders

            let searchFn (query: string) =
                let res = searchPlayers playerNames query 500
                let items =
                    res.Players
                    |> Array.map (fun p -> PlayerItem(Id = p.Id, Name = p.Name, Games = p.Games))
                PlayerSearchPage(TotalMatches = res.TotalMatches, Items = items)

            let canCopy = (model.ActiveDbId > 0)
            let dlg = PlayerSearchWindow(Func<string, PlayerSearchPage>(searchFn), canCopy)
            if not (isNull Application.Current) && not (isNull Application.Current.MainWindow) then
                dlg.Owner <- Application.Current.MainWindow

            if dlg.ShowDialog() = Nullable true then
                let doCopy = dlg.CopyToClipbase && canCopy
                { model with
                    IsFiltering = true
                    PlayerFilter = dlg.SelectedPlayerName
                    SortStatus =
                        if doCopy then "Filtering & copying to Clipbase..."
                        else "Filtering player..." },
                Cmd.OfAsync.either
                    (filterPlayerAsync selectedDb model.ActiveDbId model.ClipbaseGameHeaders dlg.SelectedPlayerId dlg.ColorMode doCopy)
                    ()
                    FilterDone
                    FilterFailed
            else
                model, Cmd.none
        else model, Cmd.none

    | FilterDone (dbId, statusMsg, copiedToClip, filteredCount, copiedGameData, copiedGameHeaders, visibleGameIds, clipbaseVisible) ->
        if copiedToClip then
            invalidateTreeCacheForDb 0 model.TreeCache
        let m1 =
            { model with IsFiltering = false }
            |> withDbFiltered dbId filteredCount
            |> (match visibleGameIds with Some ids -> withDbVisibleHeaders dbId ids | None -> id)
            |> (match clipbaseVisible with Some vis -> (fun m -> { m with ClipbaseVisible = vis }) | None -> id)
            |> (match copiedGameData, copiedGameHeaders with
                | Some gameData, Some gameHeaders -> withClipbaseAppend gameData gameHeaders
                | None, None -> id
                | _ -> invalidOp "Clipbase game data and headers must be returned together.")
            |> withDbSort dbId None false
        if dbId = m1.ActiveDbId then
            let dbState = findOpenDb dbId m1.OpenDbs
            let headerProvider = activeHeaderProvider dbId m1
            let _, list, selected, hdr, pgn, pos, session =
                makeGameList dbState m1.ClipbaseGameHeaders m1.ClipbaseGameData (activeFiltered m1) headerProvider
            let nextModel =
                { m1 with
                    Games = list
                    SelectedIndex = selected
                    CurrentGameHeader = hdr
                    CurrentPgn = pgn
                    PosState = pos
                    FileGameSession = session
                    CommentDraft = currentComment session
                    SortStatus = statusMsg }
            syncEngineIfRunning nextModel
            scheduleAutoTree nextModel
        else
            { m1 with SortStatus = statusMsg }, Cmd.none

    | FilterFailed ex ->
        { model with IsFiltering = false; SortStatus = sprintf "Filter error: %s" ex.Message }, Cmd.none

    | ExportGamesClicked ->
        let count = activeFiltered model
        let dbState = findOpenDb model.ActiveDbId model.OpenDbs
        if hasActiveDb model && count > 0 && not (isBusy model) then
            let defaultName = activeName model
            let dlg =
                SaveFileDialog(
                    Filter = "PGN files (*.pgn)|*.pgn|All files (*.*)|*.*",
                    DefaultExt = ".pgn",
                    AddExtension = true,
                    OverwritePrompt = true,
                    FileName = defaultName + ".pgn")
            if dlg.ShowDialog() = Nullable true then
                { model with
                    IsExporting = true
                    SortStatus = sprintf "Exporting %s games..." (count.ToString("N0")) },
                Cmd.OfAsync.either (exportPgnAsync dbState model.ClipbaseGameHeaders model.ClipbaseGameData model.ClipbaseVisible dlg.FileName) () ExportDone ExportFailed
            else
                model, Cmd.none
        else model, Cmd.none

    | ExportDone (count, path) ->
        let fileName = Path.GetFileName(path)
        MessageBox.Show(
            sprintf "Exported %s games to:\n%s" (count.ToString("N0")) path,
            "Export Games",
            MessageBoxButton.OK,
            MessageBoxImage.Information) |> ignore
        { model with
            IsExporting = false
            SortStatus = sprintf "Exported %s games to %s" (count.ToString("N0")) fileName }, Cmd.none

    | ExportFailed ex ->
        MessageBox.Show(
            sprintf "Export failed: %s" ex.Message,
            "Export Games",
            MessageBoxButton.OK,
            MessageBoxImage.Error) |> ignore
        { model with
            IsExporting = false
            SortStatus = sprintf "Export error: %s" ex.Message }, Cmd.none

    | InspectSi4Clicked ->
        match findOpenDb model.ActiveDbId model.OpenDbs with
        | Some d when not (isBusy model) ->
            let selOpt = model.CurrentGameHeader |> Option.map (fun g -> g.Index)
            { model with IsFiltering = true; SortStatus = "Verifying pure-F# .si4/.sn4/.sg4 decode..." },
            Cmd.OfAsync.either (inspectDbAsync d.Path selOpt) () InspectDone InspectFailed
        | _ -> model, Cmd.none

    | InspectDone summary ->
        MessageBox.Show(summary, "Pure F# Decode Verification", MessageBoxButton.OK, MessageBoxImage.Information) |> ignore
        { model with IsFiltering = false; SortStatus = "" }, Cmd.none

    | InspectFailed ex ->
        MessageBox.Show(sprintf "Verification failed: %s" ex.Message, "Pure F# Decode Verification", MessageBoxButton.OK, MessageBoxImage.Error) |> ignore
        { model with IsFiltering = false; SortStatus = "" }, Cmd.none

    | SortBy col ->
        let count = activeFiltered model
        if hasActiveDb model && not (isBusy model) && count > 0 then
            let curCol, curDesc = activeSort model
            let desc = if curCol = Some col then not curDesc else false
            let dbState = findOpenDb model.ActiveDbId model.OpenDbs
            { model with IsSorting = true; SortStatus = sprintf "Sorting by %s..." col },
            Cmd.OfAsync.either (sortAsync dbState model.ActiveDbId model.ClipbaseGameHeaders model.ClipbaseVisible col desc) () SortDone SortFailed
        else model, Cmd.none

    | SortDone (dbId, col, desc, savedOnDisk, visibleGameOrder) ->
        if savedOnDisk then
            invalidateTreeCacheForDb dbId model.TreeCache
        let baseModel = model |> (if savedOnDisk then invalidateIndexEntriesForDb dbId else id)
        let withVisibleOrder =
            match visibleGameOrder with
            | Some (SortedFileView projection) -> withFileHeaderProjection dbId projection baseModel
            | Some (SortedClipbaseView sortedPairs) -> { baseModel with ClipbaseVisible = sortedPairs }
            | None -> baseModel
        let updated = withVisibleOrder |> withDbSort dbId (Some col) desc
        let arrow = if desc then "▼" else "▲"
        let mode = if savedOnDisk then "saved to .si4" else "view only"
        let status = sprintf "Sorted: %s %s (%s)" col arrow mode
        if dbId = updated.ActiveDbId then
            let headerProvider = activeHeaderProvider dbId updated
            { updated with
                IsSorting = false
                SortStatus = status
                Games = VirtualGameList(activeFiltered updated, headerProvider)
                SelectedIndex = -1 }, Cmd.none
        else
            { updated with IsSorting = false }, Cmd.none

    | SortFailed ex ->
        { model with IsSorting = false; SortStatus = sprintf "Sort error: %s" ex.Message }, Cmd.none

    | RunPositionSearch ->
        startTreeSearchNow model

    | DebouncedTreeDue seqNum ->
        if seqNum = model.SearchSeq && model.AutoRefreshTree then
            startTreeSearchNow model
        else
            model, Cmd.none

    | PositionSearchDone (seqNum, treeDbId, fenKey, res, fileMatches, clipMatches, cacheMatches) ->
        let moves = res.Moves |> Array.map toTreeRowVm
        let tot = res.TotalRow |> Option.map toTreeRowVm
        if model.TreeCache.Count > 128 then
            model.TreeCache.Clear()
        model.TreeCache[(treeDbId, fenKey)] <-
            { Moves = moves
              Total = tot
              MatchingGames = res.MatchingGames
              MatchedPositions = cacheMatches }

        let baseModel = { model with IsSearching = false }
        let updated =
            match resolveTreeDbId baseModel with
            | Some currentTreeId when seqNum = baseModel.SearchSeq && treeDbId = currentTreeId ->
                let m1 =
                    { baseModel with
                        TreeMoves = moves
                        TreeTotal = tot
                        TreeStatus = sprintf "%s games" (res.MatchingGames.ToString("N0")) }
                if shouldApplyPositionFilter m1 then
                    let m2 =
                        m1
                        |> withDbFiltered treeDbId res.FilteredTotal
                        |> (match fileMatches with
                            | Some projection -> withFileHeaderProjection treeDbId projection
                            | None -> id)
                        |> (match clipMatches with
                            | Some pairs when treeDbId = 0 -> (fun m -> { m with ClipbaseVisible = pairs })
                            | _ -> id)
                        |> withDbSort treeDbId None false
                    if treeDbId = m2.ActiveDbId then
                        let headerProvider = activeHeaderProvider treeDbId m2
                        { m2 with
                            Games = VirtualGameList(res.FilteredTotal, headerProvider)
                            SelectedIndex = -1
                            SortStatus = "" }
                    else
                        m2
                else
                    m1
            | _ ->
                baseModel

        if updated.PendingTreeSearch && updated.AutoRefreshTree then
            startTreeSearchNow updated
        else
            updated, Cmd.none

    | PositionSearchFailed ex ->
        if isCancellationExn ex then
            let baseModel = { model with IsSearching = false }
            if baseModel.PendingTreeSearch && baseModel.AutoRefreshTree then
                startTreeSearchNow baseModel
            else
                baseModel, Cmd.none
        else
            { model with
                IsSearching = false
                PendingTreeSearch = false
                TreeStatus = sprintf "Search error: %s" ex.Message }, Cmd.none

    | SetToolTab tabIdx ->
        { model with SelectedToolTab = tabIdx }, Cmd.none

    | SelectEngine ->
        let initialDir =
            if not (String.IsNullOrWhiteSpace model.EnginePath) then
                Path.GetDirectoryName(model.EnginePath)
            else ""
        let dlg = OpenFileDialog(Filter = "UCI Engine (*.exe)|*.exe", InitialDirectory = initialDir)
        if dlg.ShowDialog() = Nullable true then
            let nextModel = { model with EnginePath = dlg.FileName; EngineError = "" }
            syncEngineIfRunning nextModel
            nextModel, Cmd.none
        else
            model, Cmd.none

    | ToggleEngine ->
        if model.EngineRunning then
            engineSession.StopAnalysis()
            { model with EngineRunning = false }, Cmd.none
        elif String.IsNullOrWhiteSpace model.EnginePath then
            { model with EngineError = "Select an engine .exe first." }, Cmd.none
        else
            engineSession.Analyze(model.EnginePath, model.MultiPv, model.PosState.Fen)
            { model with
                EngineRunning = true
                EngineError = ""
                SelectedToolTab = 0 }, Cmd.none

    | SetMultiPv mp ->
        let clamped = max 1 (min 4 mp)
        let nextModel = { model with MultiPv = clamped }
        syncEngineIfRunning nextModel
        nextModel, Cmd.none

    | EngineUpdated snap ->
        { model with EngineSnapshot = snap; EngineError = "" }, Cmd.none

    | EngineFailed err ->
        { model with EngineRunning = false; EngineError = err }, Cmd.none

    | SaveComment ->
        match model.FileGameSession with
        | Some session when not model.PosState.AtStart && session.SetCurrentComment(model.CommentDraft) ->
            { model with
                CurrentPgn = session.Pgn
                CommentDraft = session.CurrentComment
                SortStatus = "Comment updated in this session only (not written to the database)." }, Cmd.none
        | _ -> model, Cmd.none

    | SetCommentDraft s ->
        { model with CommentDraft = s }, Cmd.none

    | ClearComment ->
        { model with CommentDraft = "" }, Cmd.none

let private formatEngineLines (m: Model) : EngineLineVm array =
    let black = isBlackToMove m.PosState.Fen
    m.EngineSnapshot.Lines
    |> Array.map (fun l ->
        { LineNum = l.MultiPv
          Depth = l.Depth
          Score = formatEngineScore black l.ScoreMate l.ScoreCp
          Pv = l.Pv })

let private formatEngineSummary (m: Model) =
    if not (String.IsNullOrWhiteSpace m.EngineError) then
        m.EngineError
    elif not m.EngineRunning then
        if m.EngineSnapshot.MaxDepth > 0 then
            sprintf "Paused (Depth %d)" m.EngineSnapshot.MaxDepth
        else
            "Stopped"
    elif m.EngineSnapshot.MaxDepth = 0 then
        "Thinking..."
    else
        let knps = m.EngineSnapshot.BestNps / 1000L
        sprintf "Running  |  Depth %d  |  %d kN/s" m.EngineSnapshot.MaxDepth knps

let private formatBoardHeader1 (m: Model) =
    match m.CurrentGameHeader with
    | Some g ->
        let wElo = if g.WhiteElo > 0 then sprintf " (%d)" g.WhiteElo else ""
        let bElo = if g.BlackElo > 0 then sprintf " (%d)" g.BlackElo else ""
        sprintf "%s%s  --  %s%s  (%s)" g.White wElo g.Black bElo g.Result
    | None -> "No game loaded"

let private formatBoardHeader2 (m: Model) =
    match m.CurrentGameHeader with
    | Some g ->
        let site = if String.IsNullOrWhiteSpace g.Site then "" else ", " + g.Site
        sprintf "%s%s (%s)" g.Event site g.Date
    | None -> ""

let private formatTitle (m: Model) =
    if m.ActiveDbId = 0 then
        "Skiffle - clipbase"
    else
        match findOpenDb m.ActiveDbId m.OpenDbs with
        | Some d -> sprintf "Skiffle - %s%s" d.Name (if d.ReadOnly then " (read-only)" else "")
        | None -> "Skiffle"

let private formatStatus (m: Model) =
    let t = activeTotal m
    let f = activeFiltered m
    if f = t then
        sprintf "Game List: %s games" (t.ToString("N0"))
    else
        sprintf "Game List: %s / %s games" (f.ToString("N0")) (t.ToString("N0"))

let private buildDbCards (m: Model) : DbCardVm array =
    let clipTotal = m.ClipbaseGameHeaders.Length
    let clipFiltered = m.ClipbaseVisible.Length
    let clipCard =
        let active = (m.ActiveDbId = 0)
        { SlotId = 0
          Name = "clipbase"
          CountText =
            if clipTotal = 0 then "(empty)"
            else sprintf "(%s / %s)" (clipFiltered.ToString("N0")) (clipTotal.ToString("N0"))
          CardBg = if active then "#DCE9F9" else "#F8F8F8"
          CardBorder = if active then "#3A78C8" else "#B8B8B8" }

    let openCards =
        m.OpenDbs
        |> List.map (fun d ->
            let active = (m.ActiveDbId = d.Id)
            { SlotId = d.Id
              Name = d.Name
              CountText = sprintf "(%s / %s)" (d.Filtered.ToString("N0")) (d.Total.ToString("N0"))
              CardBg = if active then "#DCE9F9" else "#F8F8F8"
              CardBorder = if active then "#3A78C8" else "#B8B8B8" })
        |> Array.ofList

    Array.append [| clipCard |] openCards

let bindings () : Binding<Model, Msg> list =
    [ "Title"                   |> Binding.oneWay formatTitle
      "WindowCursor"            |> Binding.oneWay (fun m ->
          if isBusy m then System.Windows.Input.Cursors.Wait
          elif m.IsSearching then System.Windows.Input.Cursors.AppStarting
          else null)
      "Status"                  |> Binding.oneWay formatStatus
      "SortStatus"              |> Binding.oneWay (fun m -> m.SortStatus)
      "Games"                   |> Binding.oneWay (fun m -> m.Games)
      "SelectedIndex"           |> Binding.twoWay ((fun m -> m.SelectedIndex), SelectGame)
      "CurrentPgn"              |> Binding.oneWay (fun m -> m.CurrentPgn)
      "PgnHighlightLoc"         |> Binding.oneWay (fun m -> m.PosState.PgnHighlightLoc)
      "Squares"                 |> Binding.oneWay (fun m -> buildBoard m.PosState.Fen m.BoardFlipped)
      "SideToMoveBrush"         |> Binding.oneWay (fun m -> sideToMoveBrush m.PosState.Fen)
      "BoardHeaderLine1"        |> Binding.oneWay formatBoardHeader1
      "BoardHeaderLine2"        |> Binding.oneWay formatBoardHeader2
      "MoveStatus"              |> Binding.oneWay (fun m -> formatMoveStatusText m.PosState.Ply m.PosState.TotalPlies m.PosState.LastMoveSan)
      "PlayerFilter"            |> Binding.twoWay ((fun m -> m.PlayerFilter), SetPlayerFilter)
      "EventFilter"             |> Binding.twoWay ((fun m -> m.EventFilter), SetEventFilter)
      "MinEloFilter"            |> Binding.twoWay ((fun m -> m.MinEloFilter), SetMinEloFilter)
      "YearFilter"              |> Binding.twoWay ((fun m -> m.YearFilter), SetYearFilter)
      "FilterByPosition"        |> Binding.twoWay ((fun m -> m.FilterByPosition), SetFilterByPosition)
      "AutoRefreshTree"         |> Binding.twoWay ((fun m -> m.AutoRefreshTree), SetAutoRefreshTree)
      "TreeDbChoices"           |> Binding.oneWay (fun m -> m.TreeDbChoices)
      "SelectedTreeDbIndex"     |> Binding.twoWay (
          (fun m ->
              m.TreeDbChoices
              |> Seq.tryFindIndex (fun c -> c.Id = m.TreeDbId)
              |> Option.defaultValue 0),
          SetTreeDbIndex)
      "TreeStatus"              |> Binding.oneWay (fun m -> m.TreeStatus)
      "TreeStatusColor"         |> Binding.oneWay (fun m -> if m.IsSearching then "#B05000" else "#444444")
      "TreeProgressVisibility"  |> Binding.oneWay (fun m -> if m.IsSearching then Visibility.Visible else Visibility.Collapsed)
      "TreeOpacity"             |> Binding.oneWay (fun m -> if m.IsSearching then 0.55 else 1.0)
      "TreeMoves"               |> Binding.oneWay (fun m -> m.TreeMoves)
      "TreeTotalVisibility"     |> Binding.oneWay (fun m -> if m.TreeTotal.IsSome then Visibility.Visible else Visibility.Collapsed)
      "TreeTotal"               |> Binding.oneWay (fun m -> m.TreeTotal |> Option.defaultValue emptyTreeTotalRow)
      "DbCards"                 |> Binding.oneWay buildDbCards
      "SelectedToolTab"         |> Binding.twoWay ((fun m -> m.SelectedToolTab), SetToolTab)
      "EnginePathLabel"         |> Binding.oneWay (fun m ->
          if String.IsNullOrWhiteSpace m.EnginePath then "No engine selected"
          else Path.GetFileName(m.EnginePath))
      "EngineToggleText"        |> Binding.oneWay (fun m -> if m.EngineRunning then "Stop" else "Go")
      "MultiPvOptions"          |> Binding.oneWay (fun _ -> [| 1; 2; 3; 4 |])
      "SelectedMultiPv"         |> Binding.twoWay ((fun m -> m.MultiPv), SetMultiPv)
      "EngineSummary"           |> Binding.oneWay formatEngineSummary
      "EngineLines"             |> Binding.oneWay formatEngineLines
      "CommentDraft"            |> Binding.twoWay ((fun m -> m.CommentDraft), SetCommentDraft)
      "NewCommand"              |> Binding.cmdIf (fun m -> if not (isBusy m) then Some NewClicked else None)
      "OpenCommand"             |> Binding.cmdIf (fun m -> if not (isBusy m) then Some OpenClicked else None)
      "CloseDbCommand"          |> Binding.cmdIf (fun m -> if not (isBusy m) && m.ActiveDbId > 0 then Some CloseDbClicked else None)
      "ExitCommand"             |> Binding.cmd ExitClicked
      "PlayerSearchCommand"     |> Binding.cmdIf (fun m -> if not (isBusy m) && not m.IsSearching && activeTotal m > 0 then Some OpenPlayerSearch else None)
      "ApplyFilterCommand"      |> Binding.cmdIf (fun m -> if not (isBusy m) && not m.IsSearching && activeTotal m > 0 then Some ApplyFilter else None)
      "ResetFilterCommand"      |> Binding.cmdIf (fun m -> if not (isBusy m) && not m.IsSearching && activeTotal m > 0 then Some ResetFilter else None)
      "SearchPosCommand"        |> Binding.cmdIf (fun m ->
          match resolveTreeDbId m with
          | Some tid when not (isBusy m) && dbTotalById tid m > 0 && not m.IsSearching -> Some RunPositionSearch
          | _ -> None)
      "ExportGamesCommand"      |> Binding.cmdIf (fun m -> if not (isBusy m) && activeFiltered m > 0 then Some ExportGamesClicked else None)
      "InspectSi4Command"       |> Binding.cmdIf (fun m -> if not (isBusy m) && m.ActiveDbId > 0 then Some InspectSi4Clicked else None)
      "StartCommand"            |> Binding.cmdIf (fun m -> if m.PosState.AtStart then None else Some MoveStart)
      "BackCommand"             |> Binding.cmdIf (fun m -> if m.PosState.AtStart then None else Some MoveBack)
      "ForwardCommand"          |> Binding.cmdIf (fun m -> if m.PosState.AtEnd then None else Some MoveForward)
      "EndCommand"              |> Binding.cmdIf (fun m -> if m.PosState.AtEnd then None else Some MoveEnd)
      "FlipCommand"             |> Binding.cmd FlipBoard
      "ShowStockfishTabCommand" |> Binding.cmd (SetToolTab 0)
      "ShowCommentTabCommand"   |> Binding.cmd (SetToolTab 1)
      "SelectEngineCommand"   |> Binding.cmd SelectEngine
      "ToggleEngineCommand"   |> Binding.cmd ToggleEngine
      "SaveCommentCommand"      |> Binding.cmdIf (fun m ->
          if m.FileGameSession.IsSome && not m.PosState.AtStart then Some SaveComment
          else None)
      "ClearCommentCommand"     |> Binding.cmd ClearComment ]

[<EntryPoint; STAThread>]
let main _ =
    let win = MainWindow()
    let asm = System.Reflection.Assembly.GetExecutingAssembly()
    asm.GetManifestResourceNames()
    |> Array.tryFind (fun n -> n.EndsWith("skiffle.ico", StringComparison.OrdinalIgnoreCase))
    |> Option.iter (fun name ->
        use s = asm.GetManifestResourceStream(name)
        if not (isNull s) then
            win.Icon <- System.Windows.Media.Imaging.BitmapFrame.Create(s))

    win.add_SortRequested(Action<string>(fun col ->
        dispatchRef |> Option.iter (fun d -> d (SortBy col))))
    win.add_PgnMoveClicked(Action<int>(fun loc ->
        dispatchRef |> Option.iter (fun d -> d (MoveToPgnLocation loc))))
    win.add_TreeMoveClicked(Action<string>(fun uci ->
        dispatchRef |> Option.iter (fun d -> d (PlayTreeMove uci))))
    win.add_DbSwitchRequested(Action<int>(fun slotId ->
        dispatchRef |> Option.iter (fun d -> d (SwitchDb slotId))))
    win.Closed.Add(fun _ ->
        cancelTreeDebounce ()
        cancelActiveTreeSearch ()
        engineSession.Shutdown())
    Program.mkProgramWpf init update bindings
    |> Program.runWindow win