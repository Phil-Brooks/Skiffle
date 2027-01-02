module Skiffle.Backend.Tests.ChessCoreTests

open System
open System.Buffers.Binary
open System.IO
open Skiffle.Backend.ChessCore
open Skiffle.Backend.DatabaseFiles
open Skiffle.Backend.Si4Reader
open Skiffle.Backend.Sn4Reader
open Skiffle.Backend.Sg4Reader
open Skiffle.Backend.GameSession
open Xunit

[<Fact>]
let ``ToFEN retains en passant target after white double pawn push`` () =
    let position = ChessPosition()
    position.StdStart()
    position.DoSimpleMove({ From = 12; To = 28; Promote = EmptyPiece; IsNullMove = false })

    Assert.Equal(
        "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1",
        position.ToFEN())

[<Fact>]
let ``ToFEN retains en passant target after black double pawn push without adjacent capturer`` () =
    let position = ChessPosition()
    position.StdStart()
    position.DoSimpleMove({ From = 12; To = 28; Promote = EmptyPiece; IsNullMove = false })
    position.DoSimpleMove({ From = 48; To = 32; Promote = EmptyPiece; IsNullMove = false })

    Assert.Equal(
        "rnbqkbnr/1ppppppp/8/p7/4P3/8/PPPP1PPP/RNBQKBNR w KQkq a6 0 2",
        position.ToFEN())

[<Fact>]
let ``Player search is case insensitive sorted and limited while reporting total matches`` () =
    let players =
        { Names = [| "Zulu"; "Alpha"; "alpha"; ""; "No Match" |]
          Frequencies = [| 2; 4; 3; 0; 1 |] }

    let result = searchPlayers players " ALP " 1

    Assert.Equal(2, result.TotalMatches)
    Assert.Single(result.Players) |> ignore
    Assert.Equal(1, result.Players[0].Id)
    Assert.Equal("Alpha", result.Players[0].Name)
    Assert.Equal(4, result.Players[0].Games)

[<Fact>]
let ``Player search excludes unused names and returns all names for a blank query`` () =
    let players =
        { Names = [| "Zulu"; "Alpha"; "alpha"; ""; "No Match" |]
          Frequencies = [| 2; 4; 3; 0; 1 |] }

    let result = searchPlayers players " " 10
    let ids = result.Players |> Array.map (fun p -> p.Id)

    Assert.Equal(4, result.TotalMatches)
    Assert.Equal(4, ids.Length)
    Assert.Equal(1, ids[0])
    Assert.Equal(2, ids[1])
    Assert.Equal(4, ids[2])
    Assert.Equal(0, ids[3])

let private makeIndexEntry gameIndex whiteId blackId =
    { GameIndex = gameIndex
      Offset = 0u
      Length = 0
      Flags = 0us
      WhiteId = whiteId
      BlackId = blackId
      EventId = 0
      SiteId = 0
      RoundId = 0
      ResultCode = 0
      EcoCode = 0us
      Year = 0
      Month = 0
      Day = 0
      WhiteElo = 0
      BlackElo = 0
      WhiteRatingType = 0
      BlackRatingType = 0
      EventYear = 0
      EventMonth = 0
      EventDay = 0
      NumHalfMoves = 0
      StoredLineCode = 0uy }

let private makeDecodedMove move san uci =
    { Move = move
      San = san
      Uci = uci
      Nags = []
      HasComment = false
      Comment = None
      Variations = [] }

let private makeDecodedGame moves =
    { ExtraTags = []
      EventDateRaw = None
      StartFen = None
      Root = { HasPreComment = false; PreComment = None; Moves = moves }
      FinalFen = "" }

let private assertGameIds (expected: int array) (actual: int array) =
    Assert.Equal(expected.Length, actual.Length)
    for i = 0 to expected.Length - 1 do
        Assert.Equal(expected[i], actual[i])

let private makeHeaderEntry gameIndex whiteId blackId eventId year whiteElo blackElo =
    { (makeIndexEntry gameIndex whiteId blackId) with
        EventId = eventId
        Year = year
        WhiteElo = whiteElo
        BlackElo = blackElo }

[<Fact>]
let ``Position tree search matches a position and aggregates next moves results and ratings`` () =
    let e4 = { From = 12; To = 28; Promote = EmptyPiece; IsNullMove = false }
    let e5 = { From = 52; To = 36; Promote = EmptyPiece; IsNullMove = false }
    let c5 = { From = 50; To = 34; Promote = EmptyPiece; IsNullMove = false }
    let position = ChessPosition()
    position.StdStart()
    position.DoSimpleMove(e4)
    let fen = position.ToFEN()
    let games =
        [| makeDecodedGame [ makeDecodedMove e4 "e4" "e2e4"; makeDecodedMove e5 "e5" "e7e5" ]
           makeDecodedGame [ makeDecodedMove e4 "e4" "e2e4"; makeDecodedMove c5 "c5" "c7c5" ]
           makeDecodedGame [ makeDecodedMove e4 "e4" "e2e4" ] |]
    let entries =
        [| { (makeIndexEntry 0 0 0) with ResultCode = 1; WhiteElo = 2000; BlackElo = 1800 }
           { (makeIndexEntry 1 0 0) with ResultCode = 2; WhiteElo = 1900; BlackElo = 1700 }
           { (makeIndexEntry 2 0 0) with ResultCode = 3; WhiteElo = 1800; BlackElo = 1700 } |]

    let result = searchPositionTree entries fen (fun entry -> games[entry.GameIndex])

    Assert.Equal(3, result.MatchingGames)
    Assert.Equal(3, result.MatchedPositions.Length)
    for i = 0 to result.MatchedPositions.Length - 1 do
        Assert.Equal(i, fst result.MatchedPositions[i])
        Assert.Equal(1, snd result.MatchedPositions[i])
    Assert.Equal(3, result.Moves.Length)
    let endMove = result.Moves |> Array.find (fun row -> row.Move = "[end]")
    let e5Move = result.Moves |> Array.find (fun row -> row.Move = "e5")
    let c5Move = result.Moves |> Array.find (fun row -> row.Move = "c5")
    Assert.Equal(1, endMove.Games)
    Assert.Equal(1, e5Move.Games)
    Assert.Equal("e7e5", e5Move.Uci)
    Assert.Equal("c7c5", c5Move.Uci)
    let total = result.TotalRow.Value
    Assert.Equal(1816, total.AvgElo)
    Assert.Equal(100.0 / 3.0, total.WhitePct)
    Assert.Equal(33.3, total.DrawPct)
    Assert.Equal(50.0, total.ScorePct)

[<Fact>]
let ``Position tree entry search reports visible game IDs and aggregates metadata`` () =
    let e4 = { From = 12; To = 28; Promote = EmptyPiece; IsNullMove = false }
    let e5 = { From = 52; To = 36; Promote = EmptyPiece; IsNullMove = false }
    let target = ChessPosition()
    target.StdStart()
    target.DoSimpleMove(e4)
    let game = makeDecodedGame [ makeDecodedMove e4 "e4" "e2e4"; makeDecodedMove e5 "e5" "e7e5" ]
    let entry =
        { GameIndex = 42
          RowIndex = 0
          ResultCode = 1
          WhiteElo = 2100
          BlackElo = 1900 }

    let result = searchPositionTreeEntries [| entry |] (target.ToFEN()) (fun _ -> game)

    Assert.Equal((42, 1), result.MatchedPositions[0])
    Assert.Equal("e5", result.Moves[0].Move)
    Assert.Equal(2000, result.TotalRow.Value.AvgElo)

[<Fact>]
let ``Position tree search returns no rows when no game contains the position`` () =
    let entries = [| makeIndexEntry 0 0 0 |]
    let game = makeDecodedGame []

    let result = searchPositionTree entries "8/8/8/8/8/8/8/K6k w - - 0 1" (fun _ -> game)

    Assert.Equal(0, result.MatchingGames)
    Assert.Empty(result.MatchedPositions)
    Assert.Empty(result.Moves)
    Assert.True(result.TotalRow.IsNone)

[<Fact>]
let ``all game IDs preserves index order for filter reset`` () =
    let entries = [| makeIndexEntry 4 0 1; makeIndexEntry 5 0 1; makeIndexEntry 6 0 1 |]

    assertGameIds [| 4; 5; 6 |] (allGameIds entries)
    Assert.Empty(allGameIds [||])

[<Fact>]
let ``Game sorting matches visible column order and keeps index order for ties`` () =
    let entries =
        [| { (makeHeaderEntry 0 0 0 0 2020 9 0) with NumHalfMoves = 20 }
           { (makeHeaderEntry 1 1 1 0 2020 2100 0) with NumHalfMoves = 40 }
           { (makeHeaderEntry 2 2 2 0 2021 800 0) with NumHalfMoves = 30 } |]
    let emptyTable = { Names = [||]; Frequencies = [||] }
    let names =
        { TimeStamp = 0u
          Players = { Names = [| "Zulu"; "alpha"; "ALPHA" |]; Frequencies = [| 1; 1; 1 |] }
          Events = emptyTable
          Sites = emptyTable
          Rounds = emptyTable }

    assertGameIds [| 1; 2; 0 |] (sortGameIds entries names [| 0; 1; 2 |] "White" false)
    assertGameIds [| 0; 1; 2 |] (sortGameIds entries names [| 0; 1; 2 |] "White" true)
    assertGameIds [| 0; 2; 1 |] (sortGameIds entries names [| 0; 1; 2 |] "WhiteElo" false)
    let clipbaseKeys =
        [| { GameIndex = 2; MatchPly = 8; WhiteId = 2; BlackId = 8; White = "Same"; WhiteElo = 2000; Black = "Opponent"; BlackElo = 2000; ResultCode = 3; Year = 2021; Month = 5; Day = 1; NumHalfMoves = 21; Event = "Event"; Site = "Site" }
           { GameIndex = 0; MatchPly = 3; WhiteId = 0; BlackId = 8; White = "same"; WhiteElo = 2000; Black = "Opponent"; BlackElo = 2000; ResultCode = 1; Year = 2021; Month = 4; Day = 1; NumHalfMoves = 20; Event = "Event"; Site = "Site" }
           { GameIndex = 1; MatchPly = 6; WhiteId = 1; BlackId = 4; White = "Same"; WhiteElo = 2000; Black = "Opponent"; BlackElo = 2000; ResultCode = 2; Year = 2021; Month = 4; Day = 2; NumHalfMoves = 21; Event = "Event"; Site = "Site" } |]

    let clipbaseLengthSort = sortGameKeys clipbaseKeys "Length" false
    assertGameIds [| 0; 1; 2 |] (clipbaseLengthSort |> Array.map (fun key -> key.GameIndex))
    Assert.Equal(3, clipbaseLengthSort[0].MatchPly)
    assertGameIds [| 2; 0 |] (filterGameKeysByPlayer clipbaseKeys 8 2 |> Array.map (fun key -> key.GameIndex))
    assertGameIds [| 0 |] (filterGameKeysByPlayer clipbaseKeys 0 1 |> Array.map (fun key -> key.GameIndex))
    assertGameIds [| 2; 0; 1 |] (filterGameKeysByHeader clipbaseKeys "same" "event" 1900 2021 |> Array.map (fun key -> key.GameIndex))
    assertGameIds [| 0; 1; 2 |] (sortGameKeys clipbaseKeys "Date" false |> Array.map (fun key -> key.GameIndex))
    let matched = sortMatchedGamePositions entries names [| 0, 3; 1, 5; 2, 7 |] "White" false
    Assert.Equal(3, matched.Length)
    Assert.Equal((1, 5), matched[0])
    Assert.Equal((2, 7), matched[1])
    Assert.Equal((0, 3), matched[2])

    let oldEntries =
        [| { entries[0] with Offset = 100u }
           { entries[1] with Offset = 200u }
           { entries[2] with Offset = 300u } |]
    let newEntries =
        [| { oldEntries[2] with GameIndex = 0 }
           { oldEntries[0] with GameIndex = 1 }
           { oldEntries[1] with GameIndex = 2 } |]
    let remapped = remapMatchedGamePositionsByOffset oldEntries newEntries [| 0, 3; 2, 7 |]
    Assert.Equal(2, remapped.Length)
    Assert.Equal((0, 7), remapped[0])
    Assert.Equal((1, 3), remapped[1])
    assertGameIds [| 0; 1 |] (remapGameIdsByOffset oldEntries newEntries [| 0; 2 |])

[<Fact>]
let ``Player filter supports both colors and color-specific modes`` () =
    let entries =
        [| makeIndexEntry 0 7 2
           makeIndexEntry 1 3 7
           makeIndexEntry 2 7 7
           makeIndexEntry 3 3 2 |]

    assertGameIds [| 0; 1; 2 |] (filterByPlayer entries 7 0)
    assertGameIds [| 0; 2 |] (filterByPlayer entries 7 1)
    assertGameIds [| 1; 2 |] (filterByPlayer entries 7 2)
    Assert.Empty(filterByPlayer entries -1 0)

[<Fact>]
let ``Header projection maps names results lengths and partially known dates`` () =
    let entry =
        { (makeHeaderEntry 4 0 1 0 2020 2100 1800) with
            Month = 5
            Day = 0
            ResultCode = 3
            NumHalfMoves = 7 }
    let playerTable = { Names = [| "Alice"; "Bob" |]; Frequencies = [| 1; 1 |] }
    let eventTable = { Names = [| "City Open" |]; Frequencies = [| 1 |] }
    let emptyTable = { Names = [||]; Frequencies = [||] }
    let names =
        { TimeStamp = 0u
          Players = playerTable
          Events = eventTable
          Sites = { emptyTable with Names = [| "Paris" |] }
          Rounds = emptyTable }

    let header = toSi4GameHeader 2 entry names

    Assert.Equal(2, header.FilteredPos)
    Assert.Equal(4, header.Index)
    Assert.Equal(5, header.GameNumber)
    Assert.Equal(0, header.MatchPly)
    Assert.Equal("Alice", header.White)
    Assert.Equal("Bob", header.Black)
    Assert.Equal("2020.05", header.Date)
    Assert.Equal("1/2-1/2", header.Result)
    Assert.Equal(4, header.Length)
    Assert.Equal("City Open", header.Event)
    Assert.Equal("Paris", header.Site)

[<Fact>]
let ``Index entry decodes rating types and event date from packed fields`` () =
    let raw = Array.zeroCreate<byte> 39
    let gameDate = uint32 ((2024 <<< 9) ||| (3 <<< 5) ||| 9)
    let eventDate = uint32 ((5 <<< 9) ||| (12 <<< 5) ||| 31)
    let packedDates = (eventDate <<< 20) ||| gameDate
    BinaryPrimitives.WriteUInt32BigEndian(raw.AsSpan(25, 4), packedDates)
    BinaryPrimitives.WriteUInt16BigEndian(raw.AsSpan(29, 2), uint16 ((2 <<< 12) ||| 2100))
    BinaryPrimitives.WriteUInt16BigEndian(raw.AsSpan(31, 2), uint16 ((6 <<< 12) ||| 1900))

    let entry = unpackEntry 0 (ReadOnlySpan<byte>(raw))

    Assert.Equal(2, entry.WhiteRatingType)
    Assert.Equal(6, entry.BlackRatingType)
    Assert.Equal(2025, entry.EventYear)
    Assert.Equal(12, entry.EventMonth)
    Assert.Equal(31, entry.EventDay)

[<Fact>]
let ``SI4 range read returns entries with their absolute game indices`` () =
    let bytes = Array.zeroCreate<byte> (IndexHeaderSize + 3 * IndexEntrySize)
    let magic = [| 83uy; 99uy; 105uy; 100uy; 46uy; 115uy; 105uy |]
    Array.Copy(magic, bytes, magic.Length)
    bytes[16] <- 3uy
    for i = 0 to 2 do
        let entryStart = IndexHeaderSize + i * IndexEntrySize
        BinaryPrimitives.WriteUInt32BigEndian(bytes.AsSpan(entryStart, 4), uint32 ((i + 1) * 100))

    let path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), System.Guid.NewGuid().ToString("N") + ".si4")
    try
        System.IO.File.WriteAllBytes(path, bytes)
        let header, page = readEntriesRange path 1 1

        Assert.Equal(3, header.NumGames)
        Assert.Single(page) |> ignore
        Assert.Equal(1, page[0].GameIndex)
        Assert.Equal(200u, page[0].Offset)
    finally
        if System.IO.File.Exists(path) then System.IO.File.Delete(path)

[<Fact>]
let ``Sorted SI4 writer reorders whole records and preserves their raw bytes`` () =
    let bytes = Array.zeroCreate<byte> (IndexHeaderSize + 3 * IndexEntrySize)
    let magic = [| 83uy; 99uy; 105uy; 100uy; 46uy; 115uy; 105uy |]
    Array.Copy(magic, bytes, magic.Length)
    bytes[16] <- 3uy
    for i = 0 to 2 do
        let entryStart = IndexHeaderSize + i * IndexEntrySize
        BinaryPrimitives.WriteUInt32BigEndian(bytes.AsSpan(entryStart, 4), uint32 ((i + 1) * 100))
        bytes[entryStart + 38] <- byte (i + 1)

    let path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), System.Guid.NewGuid().ToString("N") + ".si4")
    try
        System.IO.File.WriteAllBytes(path, bytes)
        let sorted = writeSortedEntries path [| 2; 0; 1 |]
        let writtenBytes = System.IO.File.ReadAllBytes(path)

        Assert.True(([| 300u; 100u; 200u |] = (sorted |> Array.map (fun entry -> entry.Offset))))
        Assert.True(([| 3uy; 1uy; 2uy |] = [| writtenBytes[IndexHeaderSize + 38]; writtenBytes[IndexHeaderSize + IndexEntrySize + 38]; writtenBytes[IndexHeaderSize + (2 * IndexEntrySize) + 38] |]))
        Assert.True(bytes[0..IndexHeaderSize - 1] = writtenBytes[0..IndexHeaderSize - 1])
    finally
        if System.IO.File.Exists(path) then System.IO.File.Delete(path)

[<Fact>]
let ``PGN formatting includes standard metadata escapes custom tags and starts from FEN ply`` () =
    let entry =
        { (makeIndexEntry 0 0 1) with
            EventId = 0
            SiteId = 0
            RoundId = 0
            ResultCode = 3
            EcoCode = 1us
            Year = 2024
            Month = 3
            Day = 9
            WhiteElo = 2100
            BlackElo = 1900
            WhiteRatingType = 2
            BlackRatingType = 6
            EventYear = 2023
            EventMonth = 12
            EventDay = 31 }
    let names =
        { TimeStamp = 0u
          Players = { Names = [| "Alice"; "Bob" |]; Frequencies = [| 1; 1 |] }
          Events = { Names = [| "City Open" |]; Frequencies = [| 1 |] }
          Sites = { Names = [| "Paris" |]; Frequencies = [| 1 |] }
          Rounds = { Names = [| "2.1" |]; Frequencies = [| 1 |] } }
    let game =
        { ExtraTags = [ "Annotator", "Phil \"P\" \\ Test"; "ECO", "Z99"; "SetUp", "1" ]
          EventDateRaw = None
          StartFen = Some "8/8/8/8/8/8/8/K6k b - - 0 12"
          Root =
            { HasPreComment = false
              PreComment = None
              Moves =
                [ { Move = { From = 0; To = 1; Promote = EmptyPiece; IsNullMove = false }
                    San = "Kh2"
                    Uci = "a1b1"
                    Nags = []
                    HasComment = false
                    Comment = None
                    Variations = [] } ] }
          FinalFen = "" }

    let pgn = formatPgnGame entry names game

    Assert.Contains("[Event \"City Open\"]", pgn)
    Assert.Contains("[Date \"2024.03.09\"]", pgn)
    Assert.Contains("[EventDate \"2023.12.31\"]", pgn)
    Assert.Contains("[WhiteRapid \"2100\"]", pgn)
    Assert.Contains("[BlackECF \"1900\"]", pgn)
    Assert.Contains("[Annotator \"Phil \\\"P\\\" \\\\ Test\"]", pgn)
    Assert.Contains("[FEN \"8/8/8/8/8/8/8/K6k b - - 0 12\"]", pgn)
    Assert.Contains("[SetUp \"1\"]", pgn)
    Assert.Contains("12... Kh2 1/2-1/2", pgn)
    Assert.DoesNotContain("[ECO \"Z99\"]", pgn)

[<Fact>]
let ``Header filter combines player event Elo and year criteria`` () =
    let entries =
        [| makeHeaderEntry 0 0 2 0 2020 2100 1800
           makeHeaderEntry 1 1 2 1 2021 1900 2200
           makeHeaderEntry 2 1 3 1 2020 1900 1950 |]
    let players = [| "Alice"; "Bob"; "Carol"; "Dave" |]
    let events = [| "City Open"; "World Cup" |]

    assertGameIds [| 0 |] (filterByHeader entries players events " ali " "open" 2000 2020)
    Assert.Empty(filterByHeader entries players events "bob" "world" 2000 2020)
    assertGameIds [| 1; 2 |] (filterByHeader entries players events "BOB" "" 0 0)
    assertGameIds [| 0; 1; 2 |] (filterByHeader entries players events "" "" 0 0)

[<Fact>]
let ``Game session navigates mainline positions and preserves variation locations`` () =
    let e4 = { From = 12; To = 28; Promote = EmptyPiece; IsNullMove = false }
    let d4 = { From = 11; To = 27; Promote = EmptyPiece; IsNullMove = false }
    let e5 = { From = 52; To = 36; Promote = EmptyPiece; IsNullMove = false }
    let variation =
        { HasPreComment = true
          PreComment = Some "side note"
          Moves = [ makeDecodedMove d4 "d4" "d2d4" ] }
    let firstMove =
        { (makeDecodedMove e4 "e4" "e2e4") with
            Nags = [ 1uy ]
            Comment = Some "mainline note"
            Variations = [ variation ] }
    let game = makeDecodedGame [ firstMove; makeDecodedMove e5 "e5" "e7e5" ]
    let names =
        { TimeStamp = 0u
          Players = { Names = [| "White"; "Black" |]; Frequencies = [| 1; 1 |] }
          Events = { Names = [| "Event" |]; Frequencies = [| 1 |] }
          Sites = { Names = [| "Site" |]; Frequencies = [| 1 |] }
          Rounds = { Names = [| "1" |]; Frequencies = [| 1 |] } }
    let entry = { (makeIndexEntry 0 0 1) with ResultCode = 1 }
    let session = createGameSession entry names game 0

    let afterE4 = session.MoveForward()
    Assert.Equal(1, afterE4.Ply)
    Assert.Equal("e4", afterE4.LastMoveSan)
    Assert.Equal("rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1", afterE4.Fen)
    let afterE5 = session.MoveForward()
    Assert.Equal(2, afterE5.Ply)
    Assert.Equal("e5", afterE5.LastMoveSan)

    Assert.Contains("<m_2>1. e4</m>", session.Pgn)
    Assert.Contains("<nag>!</nag>", session.Pgn)
    Assert.Contains("<c_>mainline note</c>", session.Pgn)
    Assert.Contains("<c_>side note</c>", session.Pgn)
    Assert.Contains("<m_4>1. d4</m>", session.Pgn)
    Assert.Contains("<m_5>1. ... e5</m>", session.Pgn)
    let afterD4 = session.MoveToPgnLocation(4)
    Assert.Equal(1, afterD4.Ply)
    Assert.Equal("d4", afterD4.LastMoveSan)
    Assert.Equal("rnbqkbnr/pppppppp/8/8/3P4/8/PPP1PPPP/RNBQKBNR b KQkq d3 0 1", afterD4.Fen)
    Assert.Equal(0, (session.MoveBack()).Ply)

[<Fact>]
let ``Game session accepts legal UCI moves and adds a side variation`` () =
    let e4 = { From = 12; To = 28; Promote = EmptyPiece; IsNullMove = false }
    let e5 = { From = 52; To = 36; Promote = EmptyPiece; IsNullMove = false }
    let game = makeDecodedGame [ makeDecodedMove e4 "e4" "e2e4"; makeDecodedMove e5 "e5" "e7e5" ]
    let names =
        { TimeStamp = 0u
          Players = { Names = [| "White"; "Black" |]; Frequencies = [| 1; 1 |] }
          Events = { Names = [| "Event" |]; Frequencies = [| 1 |] }
          Sites = { Names = [| "Site" |]; Frequencies = [| 1 |] }
          Rounds = { Names = [| "1" |]; Frequencies = [| 1 |] } }
    let session = createGameSession (makeIndexEntry 0 0 1) names game 0

    let played, state = session.TryPlayUciMove("d2d4")

    Assert.True(played)
    Assert.Equal("d4", state.LastMoveSan)
    Assert.Equal(1, state.Ply)
    Assert.Contains("<m_4>1. d4</m>", session.Pgn)
    Assert.Contains("<m_5>1. ... e5</m>", session.Pgn)
    Assert.Contains("<var>( ", session.Pgn)
    Assert.True(session.SetCurrentComment("reviewed variation"))
    Assert.Equal("reviewed variation", session.CurrentComment)
    Assert.Contains("<c_>reviewed variation</c>", session.Pgn)
    Assert.True(session.SetCurrentComment(""))
    Assert.Equal("", session.CurrentComment)
    Assert.DoesNotContain("<c_>reviewed variation</c>", session.Pgn)

    let invalidPlayed, unchanged = session.TryPlayUciMove("e2e5")
    Assert.False(invalidPlayed)
    Assert.Equal(state, unchanged)

[<Fact>]
let ``Empty database creation writes readable SI4 SN4 and empty SG4 files`` () =
    let directory = Path.Combine(Path.GetTempPath(), "skiffle-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(directory) |> ignore
    try
        let basePath = Path.Combine(directory, "empty")
        createEmptyDatabase basePath

        let header, entries = readAllEntries (basePath + ".si4")
        let names = readNameBase (basePath + ".sn4")

        Assert.Equal("Scid.si", header.Magic)
        Assert.Equal(400us, header.Version)
        Assert.Equal(0, header.NumGames)
        Assert.Equal(2, header.AutoLoad)
        Assert.Empty(entries)
        Assert.Empty(names.Players.Names)
        Assert.Empty(names.Events.Names)
        Assert.Empty(names.Sites.Names)
        Assert.Empty(names.Rounds.Names)
        Assert.Equal(0L, (FileInfo(basePath + ".sg4")).Length)
    finally
        Directory.Delete(directory, true)
