module Skiffle.Backend.Sg4Reader

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text
open System.Threading
open System.Threading.Tasks
open Skiffle.Backend.ChessCore
open Skiffle.Backend.Si4Reader
open Skiffle.Backend.Sn4Reader

[<Literal>]
let private EncodeNag = 11uy
[<Literal>]
let private EncodeComment = 12uy
[<Literal>]
let private EncodeStartMarker = 13uy
[<Literal>]
let private EncodeEndMarker = 14uy
[<Literal>]
let private EncodeEndGame = 15uy

let private commonTags =
    [| "WhiteCountry"; "BlackCountry"; "Annotator"; "PlyCount"
       "EventDate"; "Opening"; "Variation"; "Setup"; "Source"; "SetUp" |]

type DecodedMove =
    { Move: SimpleMove
      San: string
      Uci: string
      Nags: byte list
      HasComment: bool
      mutable Comment: string option
      Variations: DecodedVariation list }

and DecodedVariation =
    { HasPreComment: bool
      mutable PreComment: string option
      Moves: DecodedMove list }

type DecodedGame =
    { ExtraTags: (string * string) list
      EventDateRaw: int option
      StartFen: string option
      Root: DecodedVariation
      FinalFen: string }

type VerifyStats =
    { TotalInDb: int
      GamesTested: int
      Succeeded: int
      Failed: int
      HalfMoveMismatches: int
      Promotions: int
      Variations: int
      Comments: int
      Nags: int
      NonStandardStarts: int
      ElapsedMs: int64
      SampleErrors: string list }

let private kingDiffs = [| 0; -9; -8; -7; -1; 1; 7; 8; 9; -2; 2 |]
let private knightDiffs = [| 0; -17; -15; -10; -6; 6; 10; 15; 17 |]
let private pawnDiffs = [| 7; 8; 9; 7; 8; 9; 7; 8; 9; 7; 8; 9; 7; 8; 9; 16 |]
let private pawnPromos =
    [| EmptyPiece; EmptyPiece; EmptyPiece
       Queen; Queen; Queen
       Rook; Rook; Rook
       Bishop; Bishop; Bishop
       Knight; Knight; Knight
       EmptyPiece |]

let private readNullTermUtf8 (buf: byte array) (pos: byref<int>) =
    let start = pos
    while pos < buf.Length && buf[pos] <> 0uy do
        pos <- pos + 1
    let str = Encoding.UTF8.GetString(buf, start, pos - start)
    if pos < buf.Length then pos <- pos + 1
    str

let private decodeMove (buf: byte array) (pos: byref<int>) (b: byte) (boardPos: ChessPosition) : SimpleMove =
    let pieceNum = int (b >>> 4)
    let value = int (b &&& 0x0Fuy)
    let fromSq = boardPos.GetPieceSquare(boardPos.ToMove, pieceNum)
    let pt = pieceType boardPos.Board.[fromSq]

    match pt with
    | King ->
        if value = 0 then { From = fromSq; To = fromSq; Promote = EmptyPiece; IsNullMove = true }
        else { From = fromSq; To = fromSq + kingDiffs[value]; Promote = EmptyPiece; IsNullMove = false }
    | Knight ->
        { From = fromSq; To = fromSq + knightDiffs[value]; Promote = EmptyPiece; IsNullMove = false }
    | Rook ->
        let toSq =
            if value >= 8 then makeSquare (fyle fromSq) (value - 8)
            else makeSquare value (rank fromSq)
        { From = fromSq; To = toSq; Promote = EmptyPiece; IsNullMove = false }
    | Bishop ->
        let f = value &&& 7
        let fdiff = f - fyle fromSq
        let toSq = if value >= 8 then fromSq - 7 * fdiff else fromSq + 9 * fdiff
        { From = fromSq; To = toSq; Promote = EmptyPiece; IsNullMove = false }
    | Queen ->
        let toSq =
            if value >= 8 then makeSquare (fyle fromSq) (value - 8)
            elif value <> fyle fromSq then makeSquare value (rank fromSq)
            else
                let b2 = int buf[pos]
                pos <- pos + 1
                b2 - 64
        { From = fromSq; To = toSq; Promote = EmptyPiece; IsNullMove = false }
    | Pawn ->
        let diff = pawnDiffs[value]
        let toSq = if boardPos.ToMove = White then fromSq + diff else fromSq - diff
        { From = fromSq; To = toSq; Promote = pawnPromos[value]; IsNullMove = false }
    | _ ->
        failwithf "Invalid moving piece type %d at square %d" pt fromSq

let rec private decodeVariation (buf: byte array) (pos: byref<int>) (boardPos: ChessPosition) (level: int) : DecodedVariation =
    let mutable hasPreComment = false
    let moves = ResizeArray<DecodedMove>()
    let mutable lastPreMovePos = boardPos.Clone()
    let mutable doneVar = false

    while not doneVar && pos < buf.Length do
        let b = buf[pos]
        pos <- pos + 1
        match b with
        | EncodeEndGame when level = 0 ->
            doneVar <- true
        | EncodeEndMarker when level > 0 ->
            doneVar <- true
        | EncodeEndGame | EncodeEndMarker ->
            failwithf "Unexpected variation end token %d at level %d" b level
        | EncodeNag ->
            let nag = buf[pos]
            pos <- pos + 1
            if moves.Count > 0 then
                let idx = moves.Count - 1
                moves[idx] <- { moves[idx] with Nags = moves[idx].Nags @ [ nag ] }
        | EncodeComment ->
            if moves.Count = 0 then
                hasPreComment <- true
            else
                let idx = moves.Count - 1
                moves[idx] <- { moves[idx] with HasComment = true }
        | EncodeStartMarker ->
            if moves.Count = 0 then failwith "Variation encountered before any move"
            let varBoard = lastPreMovePos.Clone()
            let subVar = decodeVariation buf &pos varBoard (level + 1)
            let idx = moves.Count - 1
            moves[idx] <- { moves[idx] with Variations = moves[idx].Variations @ [ subVar ] }
        | _ ->
            lastPreMovePos <- boardPos.Clone()
            let sm = decodeMove buf &pos b boardPos
            let san = boardPos.MakeSAN(sm)
            let uci = boardPos.MakeUCI(sm)
            boardPos.DoSimpleMove(sm)
            moves.Add
                { Move = sm
                  San = san
                  Uci = uci
                  Nags = []
                  HasComment = false
                  Comment = None
                  Variations = [] }

    { HasPreComment = hasPreComment
      PreComment = None
      Moves = List.ofSeq moves }

let rec private readComments (buf: byte array) (pos: byref<int>) (varNode: DecodedVariation) =
    if varNode.HasPreComment then
        varNode.PreComment <- Some (readNullTermUtf8 buf &pos)
    for m in varNode.Moves do
        if m.HasComment then
            m.Comment <- Some (readNullTermUtf8 buf &pos)
        for v in m.Variations do
            readComments buf &pos v

let decodeGameBytes (buf: byte array) : DecodedGame =
    let mutable pos = 0
    let extraTags = ResizeArray<string * string>()
    let mutable eventDateRaw : int option = None

    // 1. Decode extra tags
    let mutable tagByte = buf[pos]
    pos <- pos + 1
    while tagByte <> 0uy do
        if tagByte = 255uy then
            let d = (int buf[pos] <<< 16) ||| (int buf[pos + 1] <<< 8) ||| int buf[pos + 2]
            pos <- pos + 3
            eventDateRaw <- Some d
        else
            let tagName =
                if tagByte > 240uy then
                    let idx = int tagByte - 241
                    if idx >= 0 && idx < commonTags.Length then commonTags[idx] else sprintf "Tag%d" tagByte
                else
                    let tlen = int tagByte
                    let s = Encoding.UTF8.GetString(buf, pos, tlen)
                    pos <- pos + tlen
                    s
            let vlen = int buf[pos]
            pos <- pos + 1
            let tagVal = Encoding.UTF8.GetString(buf, pos, vlen)
            pos <- pos + vlen
            extraTags.Add(tagName, tagVal)
        tagByte <- buf[pos]
        pos <- pos + 1

    // 2. Game flags & optional FEN
    let gflags = buf[pos]
    pos <- pos + 1
    let boardPos = ChessPosition()
    let mutable startFen = None
    if (gflags &&& 1uy) <> 0uy then
        let fen = readNullTermUtf8 buf &pos
        startFen <- Some fen
        boardPos.ReadFromFEN(fen)
    else
        boardPos.StdStart()

    // 3. Moves + variations
    let root = decodeVariation buf &pos boardPos 0

    // 4. Comments
    readComments buf &pos root

    { ExtraTags = List.ofSeq extraTags
      EventDateRaw = eventDateRaw
      StartFen = startFen
      Root = root
      FinalFen = boardPos.ToFEN() }

let rec private appendMoveList (sb: StringBuilder) (varNode: DecodedVariation) (startPly: int) =
    varNode.PreComment
    |> Option.iter (fun c -> sb.Append('{').Append(c).Append("} ") |> ignore)

    let mutable ply = startPly
    let mutable needNum = true

    for m in varNode.Moves do
        let moveNum = (ply / 2) + 1
        let isWhite = (ply % 2 = 0)
        if needNum || isWhite then
            if isWhite then sb.Append(moveNum).Append(". ") |> ignore
            else sb.Append(moveNum).Append("... ") |> ignore
            needNum <- false

        sb.Append(m.San) |> ignore
        for nag in m.Nags do
            sb.Append(" $").Append(nag) |> ignore
        sb.Append(' ') |> ignore

        m.Comment
        |> Option.iter (fun c ->
            sb.Append('{').Append(c).Append("} ") |> ignore
            needNum <- true)

        for v in m.Variations do
            sb.Append("( ") |> ignore
            appendMoveList sb v ply
            sb.Append(") ") |> ignore
            needNum <- true

        ply <- ply + 1

let private startPlyFromFen (fen: string option) =
    match fen with
    | None -> 0
    | Some value ->
        let fields = value.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
        if fields.Length < 6 then 0
        else
            match Int32.TryParse fields[5] with
            | true, fullMove when fullMove > 0 ->
                let sidePly = if fields[1] = "b" then 1 else 0
                ((fullMove - 1) * 2) + sidePly
            | _ -> 0

let formatMovesTextFromPly (dg: DecodedGame) (startPly: int) : string =
    let sb = StringBuilder()
    appendMoveList sb dg.Root startPly
    sb.ToString().Trim()

let formatMovesText (dg: DecodedGame) : string =
    formatMovesTextFromPly dg 0

let private formatPgnDate year month day =
    let yearText = if year = 0 then "????" else year.ToString("D4")
    let monthText = if month = 0 then "??" else month.ToString("D2")
    let dayText = if day = 0 then "??" else day.ToString("D2")
    sprintf "%s.%s.%s" yearText monthText dayText

let private formatResult resultCode =
    match resultCode with
    | 1 -> "1-0"
    | 2 -> "0-1"
    | 3 -> "1/2-1/2"
    | _ -> "*"

let private formatEco ecoCode =
    if ecoCode = 0us then None
    else
        let code = int ecoCode - 1
        let basic = code / 131
        let prefix =
            String([| char (int 'A' + basic / 100)
                      char (int '0' + (basic % 100) / 10)
                      char (int '0' + basic % 10) |])
        let extension = code % 131
        if extension = 0 then Some prefix
        else
            let extended = extension - 1
            let letter = char (int 'a' + extended / 5)
            let suffix = if extended % 5 = 0 then "" else string (extended % 5)
            Some (prefix + string letter + suffix)

let private ratingTypeNames = [| "Elo"; "Rating"; "Rapid"; "ICCF"; "USCF"; "DWZ"; "ECF" |]

let private formatPgnTag (name: string) (value: string) =
    let safeValue = if isNull value then "" else value
    let escaped = safeValue.Replace("\\", "\\\\").Replace("\"", "\\\"")
    sprintf "[%s \"%s\"]" name escaped

let formatPgnGame (entry: Si4Entry) (names: Sn4Database) (game: DecodedGame) : string =
    let result = formatResult entry.ResultCode
    let tags = ResizeArray<string * string>()
    tags.Add("Event", getName names.Events entry.EventId)
    tags.Add("Site", getName names.Sites entry.SiteId)
    tags.Add("Date", formatPgnDate entry.Year entry.Month entry.Day)
    tags.Add("Round", getName names.Rounds entry.RoundId)
    tags.Add("White", getName names.Players entry.WhiteId)
    tags.Add("Black", getName names.Players entry.BlackId)
    tags.Add("Result", result)

    if entry.WhiteElo > 0 && entry.WhiteRatingType < ratingTypeNames.Length then
        tags.Add("White" + ratingTypeNames[entry.WhiteRatingType], string entry.WhiteElo)
    if entry.BlackElo > 0 && entry.BlackRatingType < ratingTypeNames.Length then
        tags.Add("Black" + ratingTypeNames[entry.BlackRatingType], string entry.BlackElo)
    formatEco entry.EcoCode |> Option.iter (fun eco -> tags.Add("ECO", eco))

    if entry.EventYear > 0 then
        tags.Add("EventDate", formatPgnDate entry.EventYear entry.EventMonth entry.EventDay)

    let standardTagNames =
        set [ "Event"; "Site"; "Date"; "Round"; "White"; "Black"; "Result"
              "WhiteElo"; "BlackElo"; "ECO"; "EventDate"; "FEN" ]
    for tagName, tagValue in game.ExtraTags do
        if not (standardTagNames.Contains tagName) then tags.Add(tagName, tagValue)

    game.StartFen |> Option.iter (fun fen -> tags.Add("FEN", fen))

    let tagText = tags |> Seq.map (fun (name, value) -> formatPgnTag name value) |> String.concat "\n"
    let startPly = startPlyFromFen game.StartFen
    let moves = formatMovesTextFromPly game startPly
    let moveText = if String.IsNullOrEmpty moves then result else moves + " " + result
    tagText + "\n\n" + moveText + "\n\n"

let private readAndDecodeGameFromStream (fs: FileStream) (offset: uint32) (length: int) =
    fs.Seek(int64 offset, SeekOrigin.Begin) |> ignore
    let buf = Array.zeroCreate<byte> length
    fs.ReadExactly(buf, 0, length)
    decodeGameBytes buf

let readAndDecodeGame (sg4Path: string) (offset: uint32) (length: int) : DecodedGame =
    use fs = new FileStream(sg4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
    readAndDecodeGameFromStream fs offset length

type PositionTreeRow =
    { Rank: int
      Move: string
      Uci: string
      Games: int
      FreqPct: double
      WhitePct: double
      DrawPct: double
      BlackPct: double
      ScorePct: double
      AvgElo: int }

type PositionTreeResult =
    { MatchingGames: int
      MatchedPositions: (int * int) array
      TotalRow: PositionTreeRow option
      Moves: PositionTreeRow array }

[<Struct>]
type PositionTreeEntry =
    { GameIndex: int
      RowIndex: int
      ResultCode: int
      WhiteElo: int
      BlackElo: int }

type private PositionTreeAccumulator() =
    member val San = "" with get, set
    member val Uci = "" with get, set
    member val Games = 0 with get, set
    member val WhiteWins = 0 with get, set
    member val BlackWins = 0 with get, set
    member val Draws = 0 with get, set
    member val EloSum = 0L with get, set
    member val EloCount = 0 with get, set

let private findPosition (target: ChessPosition) (game: DecodedGame) =
    let position = ChessPosition()
    match game.StartFen with
    | Some fen -> position.ReadFromFEN(fen)
    | None -> position.StdStart()

    let rec search (ply: int) (moves: DecodedMove list) =
        if position.MatchesExact(target) then
            Some (ply, List.tryHead moves)
        elif not (position.CanReach(target)) then
            None
        else
            match moves with
            | [] -> None
            | move :: remaining ->
                position.DoSimpleMove(move.Move)
                search (ply + 1) remaining

    search 0 game.Root.Moves

let private addPositionTreeStats (acc: PositionTreeAccumulator) (resultCode: int) (whiteElo: int) (blackElo: int) =
    acc.Games <- acc.Games + 1
    match resultCode with
    | 1 -> acc.WhiteWins <- acc.WhiteWins + 1
    | 2 -> acc.BlackWins <- acc.BlackWins + 1
    | 3 -> acc.Draws <- acc.Draws + 1
    | _ -> ()

    let averageElo =
        if whiteElo > 0 && blackElo > 0 then (whiteElo + blackElo) / 2
        elif whiteElo > 0 then whiteElo
        else blackElo
    if averageElo > 0 then
        acc.EloSum <- acc.EloSum + int64 averageElo
        acc.EloCount <- acc.EloCount + 1

let private toPositionTreeRow (rank: int) (matches: int) (acc: PositionTreeAccumulator) =
    let decided = acc.WhiteWins + acc.BlackWins + acc.Draws
    let roundTenth (value: float) = Math.Round(value, MidpointRounding.AwayFromZero) / 10.0
    let whitePct, drawPct, blackPct, scorePct =
        if decided > 0 then
            (float acc.WhiteWins * 100.0 / float decided,
             roundTenth (float acc.Draws * 1000.0 / float decided),
             float acc.BlackWins * 100.0 / float decided,
             roundTenth ((float acc.WhiteWins + 0.5 * float acc.Draws) * 1000.0 / float decided))
        else 0.0, 0.0, 0.0, 0.0

    { Rank = rank
      Move = acc.San
      Uci = acc.Uci
      Games = acc.Games
      FreqPct = roundTenth (float acc.Games * 1000.0 / float matches)
      WhitePct = whitePct
      DrawPct = drawPct
      BlackPct = blackPct
      ScorePct = scorePct
      AvgElo = if acc.EloCount > 0 then int (acc.EloSum / int64 acc.EloCount) else 0 }

let private searchPositionTreeCore (entries: 'Entry array) (fen: string) (toTreeEntry: 'Entry -> PositionTreeEntry) (loadGame: 'Entry -> DecodedGame) =
    if isNull entries then nullArg "entries"
    if String.IsNullOrWhiteSpace fen then invalidArg "fen" "FEN cannot be empty."

    let target = ChessPosition()
    target.ReadFromFEN(fen)
    let moveStats = Dictionary<int * int * byte, PositionTreeAccumulator>()
    let total = PositionTreeAccumulator()
    total.San <- "TOTAL"
    let matchedPositions = ResizeArray<int * int>()
    let mutable matches = 0

    for sourceEntry in entries do
        let entry = toTreeEntry sourceEntry
        let game = loadGame sourceEntry
        match findPosition target game with
        | None -> ()
        | Some (matchPly, nextMove) ->
            matches <- matches + 1
            matchedPositions.Add((entry.GameIndex, min 254 matchPly))
            let key, san, uci =
                match nextMove with
                | None -> (NullSquare, NullSquare, EmptyPiece), "[end]", ""
                | Some next ->
                    (next.Move.From, next.Move.To, next.Move.Promote),
                    target.MakeSAN(next.Move),
                    next.Uci

            let mutable acc = Unchecked.defaultof<PositionTreeAccumulator>
            if not (moveStats.TryGetValue(key, &acc)) then
                acc <- PositionTreeAccumulator()
                acc.San <- san
                acc.Uci <- uci
                moveStats.Add(key, acc)
            addPositionTreeStats acc entry.ResultCode entry.WhiteElo entry.BlackElo
            addPositionTreeStats total entry.ResultCode entry.WhiteElo entry.BlackElo

    let moves =
        moveStats
        |> Seq.map (fun pair -> pair.Key, pair.Value)
        |> Seq.sortWith (fun (leftKey, left) (rightKey, right) ->
            if left.Games <> right.Games then compare right.Games left.Games
            else compare leftKey rightKey)
        |> Seq.mapi (fun index (_, acc) -> toPositionTreeRow (index + 1) matches acc)
        |> Seq.toArray

    { MatchingGames = matches
      MatchedPositions = matchedPositions.ToArray()
      TotalRow = if matches > 0 then Some (toPositionTreeRow 0 matches total) else None
      Moves = moves }

let searchPositionTreeEntries (entries: PositionTreeEntry array) (fen: string) (loadGame: PositionTreeEntry -> DecodedGame) =
    searchPositionTreeCore entries fen id loadGame

let searchPositionTree (entries: Si4Entry array) (fen: string) (loadGame: Si4Entry -> DecodedGame) =
    searchPositionTreeCore entries fen
        (fun entry ->
            { GameIndex = entry.GameIndex
              RowIndex = entry.GameIndex
              ResultCode = entry.ResultCode
              WhiteElo = entry.WhiteElo
              BlackElo = entry.BlackElo })
        loadGame

// Fast allocation-free mainline move reader (skips tags, comments, NAGs, and variations)
let private readNextMainlineMove (buf: byte array) (pos: byref<int>) (bufLen: int) (boardPos: ChessPosition) : SimpleMove voption =
    let mutable found = ValueNone
    let mutable doneScan = false
    while not doneScan && pos < bufLen do
        let b = buf[pos]
        pos <- pos + 1
        match b with
        | EncodeNag ->
            pos <- pos + 1
        | EncodeComment ->
            ()
        | EncodeStartMarker ->
            let mutable nest = 1
            while nest > 0 && pos < bufLen do
                let vb = buf[pos]
                pos <- pos + 1
                if vb = EncodeNag then pos <- pos + 1
                elif vb = EncodeStartMarker then nest <- nest + 1
                elif vb = EncodeEndMarker then nest <- nest - 1
                elif vb = EncodeEndGame then nest <- 0
        | EncodeEndMarker | EncodeEndGame ->
            doneScan <- true
        | _ ->
            found <- ValueSome (decodeMove buf &pos b boardPos)
            doneScan <- true
    found

let private fastMatchPosition (buf: byte array) (bufLen: int) (boardPos: ChessPosition) (target: ChessPosition) : struct (bool * int * SimpleMove voption) =
    let mutable pos = 0
    let mutable tagByte = buf[pos]
    pos <- pos + 1
    while tagByte <> 0uy && pos < bufLen do
        if tagByte = 255uy then
            pos <- pos + 3
        else
            if tagByte <= 240uy then
                pos <- pos + int tagByte
            let vlen = int buf[pos]
            pos <- pos + 1 + vlen
        tagByte <- buf[pos]
        pos <- pos + 1

    if pos >= bufLen then
        struct (false, 0, ValueNone)
    else
        let gflags = buf[pos]
        pos <- pos + 1
        if (gflags &&& 1uy) <> 0uy then
            let start = pos
            while pos < bufLen && buf[pos] <> 0uy do
                pos <- pos + 1
            let fen = Encoding.UTF8.GetString(buf, start, pos - start)
            if pos < bufLen then pos <- pos + 1
            boardPos.ReadFromFEN(fen)
        else
            boardPos.StdStart()

        if boardPos.MatchesExact(target) then
            let nextMove = readNextMainlineMove buf &pos bufLen boardPos
            struct (true, 0, nextMove)
        else
            let mutable ply = 0
            let mutable matched = false
            let mutable nextMove = ValueNone
            let mutable keepGoing = boardPos.CanReach(target)

            while keepGoing do
                match readNextMainlineMove buf &pos bufLen boardPos with
                | ValueNone ->
                    keepGoing <- false
                | ValueSome sm ->
                    boardPos.DoSimpleMove(sm)
                    ply <- ply + 1
                    if boardPos.MatchesExact(target) then
                        matched <- true
                        nextMove <- readNextMainlineMove buf &pos bufLen boardPos
                        keepGoing <- false
                    elif not (boardPos.CanReach(target)) then
                        keepGoing <- false

            struct (matched, ply, nextMove)

type private WorkerTreeOutput =
    { Matches: int
      MatchedPositions: ResizeArray<int * int>
      MoveStats: Dictionary<int * int * byte, PositionTreeAccumulator>
      TotalAcc: PositionTreeAccumulator }

let searchPositionTreeFileCancellable (sg4Path: string) (entries: Si4Entry array) (fen: string) (ct: CancellationToken) : PositionTreeResult =
    if isNull entries then nullArg "entries"
    if String.IsNullOrWhiteSpace fen then invalidArg "fen" "FEN cannot be empty."

    let target = ChessPosition()
    target.ReadFromFEN(fen)

    if entries.Length = 0 then
        { MatchingGames = 0
          MatchedPositions = [||]
          TotalRow = None
          Moves = [||] }
    else
        let workerCount =
            if entries.Length < 4096 then 1
            else min 8 (max 2 Environment.ProcessorCount)

        let chunkSize = (entries.Length + workerCount - 1) / workerCount
        let tasks =
            Array.init workerCount (fun workerIdx ->
                let startIdx = workerIdx * chunkSize
                let endIdx = min entries.Length (startIdx + chunkSize)
                Task.Run(fun () ->
                    let moveStats = Dictionary<int * int * byte, PositionTreeAccumulator>()
                    let totalAcc = PositionTreeAccumulator()
                    totalAcc.San <- "TOTAL"
                    let matched = ResizeArray<int * int>()
                    let mutable matchCount = 0

                    if startIdx < endIdx then
                        use fs = new FileStream(sg4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, 1024 * 1024)
                        let mutable buf = Array.zeroCreate<byte> 262144
                        let boardPos = ChessPosition()

                        let mutable i = startIdx
                        while i < endIdx && not ct.IsCancellationRequested do
                            let entry = entries[i]
                            if entry.Length > 0 then
                                if entry.Length > buf.Length then
                                    buf <- Array.zeroCreate<byte> entry.Length
                                fs.Seek(int64 entry.Offset, SeekOrigin.Begin) |> ignore
                                fs.ReadExactly(buf, 0, entry.Length)

                                let struct (isMatch, matchPly, nextSm) = fastMatchPosition buf entry.Length boardPos target
                                if isMatch then
                                    matchCount <- matchCount + 1
                                    matched.Add((entry.GameIndex, min 254 matchPly))

                                    let key =
                                        match nextSm with
                                        | ValueNone -> (NullSquare, NullSquare, EmptyPiece)
                                        | ValueSome sm -> (sm.From, sm.To, sm.Promote)

                                    let mutable acc = Unchecked.defaultof<PositionTreeAccumulator>
                                    if not (moveStats.TryGetValue(key, &acc)) then
                                        acc <- PositionTreeAccumulator()
                                        moveStats.Add(key, acc)
                                    addPositionTreeStats acc entry.ResultCode entry.WhiteElo entry.BlackElo
                                    addPositionTreeStats totalAcc entry.ResultCode entry.WhiteElo entry.BlackElo
                            i <- i + 1

                    { Matches = matchCount
                      MatchedPositions = matched
                      MoveStats = moveStats
                      TotalAcc = totalAcc }))

        Task.WaitAll(tasks |> Array.map (fun t -> t :> Task))
        ct.ThrowIfCancellationRequested()

        let merged = Dictionary<int * int * byte, PositionTreeAccumulator>()
        let grandTotal = PositionTreeAccumulator()
        grandTotal.San <- "TOTAL"
        let allMatched = ResizeArray<int * int>()
        let mutable totalMatches = 0

        for t in tasks do
            let o = t.Result
            totalMatches <- totalMatches + o.Matches
            allMatched.AddRange(o.MatchedPositions)
            grandTotal.Games <- grandTotal.Games + o.TotalAcc.Games
            grandTotal.WhiteWins <- grandTotal.WhiteWins + o.TotalAcc.WhiteWins
            grandTotal.BlackWins <- grandTotal.BlackWins + o.TotalAcc.BlackWins
            grandTotal.Draws <- grandTotal.Draws + o.TotalAcc.Draws
            grandTotal.EloSum <- grandTotal.EloSum + o.TotalAcc.EloSum
            grandTotal.EloCount <- grandTotal.EloCount + o.TotalAcc.EloCount

            for pair in o.MoveStats do
                let mutable dst = Unchecked.defaultof<PositionTreeAccumulator>
                if not (merged.TryGetValue(pair.Key, &dst)) then
                    dst <- PositionTreeAccumulator()
                    merged.Add(pair.Key, dst)
                let src = pair.Value
                dst.Games <- dst.Games + src.Games
                dst.WhiteWins <- dst.WhiteWins + src.WhiteWins
                dst.BlackWins <- dst.BlackWins + src.BlackWins
                dst.Draws <- dst.Draws + src.Draws
                dst.EloSum <- dst.EloSum + src.EloSum
                dst.EloCount <- dst.EloCount + src.EloCount

        // Compute SAN and UCI strings only once for the ~5-30 distinct moves found
        for pair in merged do
            let fromSq, toSq, promo = pair.Key
            let acc = pair.Value
            if fromSq = NullSquare then
                acc.San <- "[end]"
                acc.Uci <- ""
            else
                let sm = { From = fromSq; To = toSq; Promote = promo; IsNullMove = (fromSq = toSq) }
                acc.San <- target.MakeSAN(sm)
                acc.Uci <- target.MakeUCI(sm)

        let moves =
            merged
            |> Seq.map (fun pair -> pair.Key, pair.Value)
            |> Seq.sortWith (fun (leftKey, left) (rightKey, right) ->
                if left.Games <> right.Games then compare right.Games left.Games
                else compare leftKey rightKey)
            |> Seq.mapi (fun index (_, acc) -> toPositionTreeRow (index + 1) totalMatches acc)
            |> Seq.toArray

        { MatchingGames = totalMatches
          MatchedPositions = allMatched.ToArray()
          TotalRow = if totalMatches > 0 then Some (toPositionTreeRow 0 totalMatches grandTotal) else None
          Moves = moves }

let searchPositionTreeFile (sg4Path: string) (entries: Si4Entry array) (fen: string) =
    searchPositionTreeFileCancellable sg4Path entries fen CancellationToken.None

let exportFilteredPgn (sg4Path: string) (entries: Si4Entry array) (names: Sn4Database) (gameIds: int array) (pgnPath: string) =
    if String.IsNullOrWhiteSpace pgnPath then invalidArg "pgnPath" "PGN path cannot be empty."
    if isNull gameIds then nullArg "gameIds"
    if isNull entries then nullArg "entries"

    use source = new FileStream(sg4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, 1024 * 1024)
    use output = new StreamWriter(pgnPath, false, UTF8Encoding(false))
    for gameId in gameIds do
        if gameId < 0 || gameId >= entries.Length then
            invalidArg "gameIds" (sprintf "Game ID %d is outside the .si4 index." gameId)
        let entry = entries[gameId]
        let game = readAndDecodeGameFromStream source entry.Offset entry.Length
        output.Write(formatPgnGame entry names game)
    gameIds.Length

let rec private countFeatures (v: DecodedVariation) (promos: byref<int>) (vars: byref<int>) (comments: byref<int>) (nags: byref<int>) =
    if v.PreComment.IsSome then comments <- comments + 1
    for m in v.Moves do
        if m.Move.Promote <> EmptyPiece && m.Move.Promote <> 0uy then
            promos <- promos + 1
        if m.Comment.IsSome then comments <- comments + 1
        nags <- nags + m.Nags.Length
        vars <- vars + m.Variations.Length
        for sub in m.Variations do
            countFeatures sub &promos &vars &comments &nags

let verifyGames (basePath: string) (maxGames: int) : VerifyStats =
    let sw = Stopwatch.StartNew()
    let si4Path = basePath + ".si4"
    let sg4Path = basePath + ".sg4"
    let hdr, entries = Si4Reader.readEntriesRange si4Path 0 maxGames

    use fs = new FileStream(sg4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, 1024 * 1024)
    let mutable succeeded = 0
    let mutable failed = 0
    let mutable mismatches = 0
    let mutable promos = 0
    let mutable vars = 0
    let mutable comments = 0
    let mutable nags = 0
    let mutable nonStd = 0
    let errors = ResizeArray<string>()

    for e in entries do
        try
            fs.Seek(int64 e.Offset, SeekOrigin.Begin) |> ignore
            let buf = Array.zeroCreate<byte> e.Length
            fs.ReadExactly(buf, 0, e.Length)
            let dg = decodeGameBytes buf
            if dg.StartFen.IsSome then nonStd <- nonStd + 1
            if dg.Root.Moves.Length <> e.NumHalfMoves then
                mismatches <- mismatches + 1
                if errors.Count < 5 then
                    errors.Add(sprintf "Game #%d ply mismatch: F#=%d vs .si4=%d" (e.GameIndex + 1) dg.Root.Moves.Length e.NumHalfMoves)
            countFeatures dg.Root &promos &vars &comments &nags
            succeeded <- succeeded + 1
        with ex ->
            failed <- failed + 1
            if errors.Count < 5 then
                errors.Add(sprintf "Game #%d (offset %u, len %d): %s" (e.GameIndex + 1) e.Offset e.Length ex.Message)

    sw.Stop()
    { TotalInDb = hdr.NumGames
      GamesTested = entries.Length
      Succeeded = succeeded
      Failed = failed
      HalfMoveMismatches = mismatches
      Promotions = promos
      Variations = vars
      Comments = comments
      Nags = nags
      NonStandardStarts = nonStd
      ElapsedMs = sw.ElapsedMilliseconds
      SampleErrors = List.ofSeq errors }