module Skiffle.Backend.GameSession

open System
open System.Collections.Generic
open System.Text
open Skiffle.Backend.ChessCore
open Skiffle.Backend.Si4Reader
open Skiffle.Backend.Sg4Reader
open Skiffle.Backend.Sn4Reader

type GamePositionState =
    { Fen: string
      Ply: int
      TotalPlies: int
      LastMoveSan: string
      AtStart: bool
      AtEnd: bool
      PgnHighlightLoc: int }

type private SessionMove =
    { mutable Id: int
      Move: SimpleMove
      San: string
      Uci: string
      Nags: byte list
      mutable Comment: string option
      LinePreComment: string option
      Ply: int
      IsMainLine: bool
      After: ChessPosition
      mutable Previous: SessionMove option
      mutable Next: SessionMove option
      mutable Variations: SessionMove list }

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

let private escapePgnText (text: string) =
    if isNull text then ""
    else text.Replace("<", "<lt>").Replace(">", "<gt>")

let private parseUciMove (position: ChessPosition) (uci: string) =
    if String.IsNullOrWhiteSpace uci then None
    else
        let text = uci.Trim().ToLowerInvariant()
        if text.Length <> 4 && text.Length <> 5 then None
        else
            let toSquare index =
                let file = int text[index] - int 'a'
                let rank = int text[index + 1] - int '1'
                if file < 0 || file > 7 || rank < 0 || rank > 7 then None
                else Some (makeSquare file rank)
            match toSquare 0, toSquare 2 with
            | Some fromSq, Some toSq ->
                let promote =
                    if text.Length = 4 then Some EmptyPiece
                    else
                        match text[4] with
                        | 'q' -> Some Queen
                        | 'r' -> Some Rook
                        | 'b' -> Some Bishop
                        | 'n' -> Some Knight
                        | _ -> None
                match promote with
                | None -> None
                | Some promote ->
                    position.GenerateLegalMoves()
                    |> Seq.tryFind (fun move -> move.From = fromSq && move.To = toSq && move.Promote = promote)
            | _ -> None

let private pgnResult resultCode =
    match resultCode with
    | 1 -> "1-0"
    | 2 -> "0-1"
    | 3 -> "1/2-1/2"
    | _ -> "*"

let private formatNag nag =
    match nag with
    | 1uy -> "!"
    | 2uy -> "?"
    | 3uy -> "!!"
    | 4uy -> "??"
    | 5uy -> "!?"
    | 6uy -> "?!"
    | 10uy -> "="
    | 14uy -> "+="
    | 15uy -> "=+"
    | 16uy -> "+/-"
    | 17uy -> "-/+"
    | 18uy -> "+-"
    | 19uy -> "-+"
    | _ -> "$" + string nag

type GameSession internal (entry: Si4Entry, names: Sn4Database, game: DecodedGame, jumpToPly: int) as this =
    let moveById = Dictionary<int, SessionMove>()
    let mutable mainlineTotal = game.Root.Moves.Length
    let mutable firstMove: SessionMove option = None
    let mutable currentMove: SessionMove option = None
    let rootPosition = ChessPosition()
    let mutable pgn = ""

    do
        match game.StartFen with
        | Some fen -> rootPosition.ReadFromFEN(fen)
        | None -> rootPosition.StdStart()

    let rec buildLine (line: DecodedVariation) (startPosition: ChessPosition) (previousMove: SessionMove option) (startPly: int) (isMainLine: bool) =
        let mutable head: SessionMove option = None
        let mutable previousInLine: SessionMove option = None
        let mutable position = startPosition.Clone()
        let mutable ply = startPly

        for decodedMove in line.Moves do
            let before = position.Clone()
            let after = before.Clone()
            after.DoSimpleMove(decodedMove.Move)
            let sessionMove =
                { Id = 0
                  Move = decodedMove.Move
                  San = decodedMove.San
                  Uci = decodedMove.Uci
                  Nags = decodedMove.Nags
                  Comment = decodedMove.Comment
                  LinePreComment = if previousInLine.IsNone then line.PreComment else None
                  Ply = ply + 1
                  IsMainLine = isMainLine
                  After = after
                  Previous = previousInLine |> Option.orElse previousMove
                  Next = None
                  Variations = [] }
            let variations =
                decodedMove.Variations
                |> List.map (fun variation -> buildLine variation before sessionMove.Previous ply false)
                |> List.choose (fun candidate -> candidate)
            sessionMove.Variations <- variations

            match previousInLine with
            | Some previous -> previous.Next <- Some sessionMove
            | None -> head <- Some sessionMove

            previousInLine <- Some sessionMove
            position <- after
            ply <- ply + 1

        head

    do
        firstMove <- buildLine game.Root rootPosition None 0 true
        if jumpToPly > 0 then
            let mutable cursor = firstMove
            let mutable remaining = min jumpToPly mainlineTotal
            while remaining > 0 do
                match cursor with
                | Some move ->
                    currentMove <- Some move
                    cursor <- move.Next
                    remaining <- remaining - 1
                | None -> remaining <- 0
        pgn <- this.RenderPgn()

    member private _.RenderPgn() =
        let basePgn = formatPgnGame entry names game
        let separator = basePgn.IndexOf("\n\n", StringComparison.Ordinal)
        if separator < 0 then invalidOp "Formatted PGN has no header/body separator."
        let header = basePgn.Substring(0, separator).Split([| '\n' |], StringSplitOptions.None)
        let sb = StringBuilder(basePgn.Length + 128)
        moveById.Clear()
        let mutable location = 1
        sb.Append("<tag>") |> ignore
        for i = 0 to header.Length - 1 do
            if i > 0 then sb.Append("<br>") |> ignore
            sb.Append(escapePgnText header[i]) |> ignore
        sb.Append("</tag><br><br>") |> ignore

        let rec appendLine (first: SessionMove) (startPly: int) =
            let mutable node = Some first
            let mutable ply = startPly
            let mutable needNumber = true
            while node.IsSome do
                let move = node.Value
                location <- location + 1
                move.Id <- location
                moveById.Add(location, move)
                let moveNumber = (ply / 2) + 1
                let isWhite = ply % 2 = 0
                move.LinePreComment
                |> Option.iter (fun comment ->
                    sb.Append("<c_>").Append(escapePgnText comment).Append("</c> ") |> ignore
                    needNumber <- true)

                sb.Append("<m_").Append(move.Id).Append('>') |> ignore
                if needNumber || isWhite then
                    (if isWhite then sb.Append(moveNumber).Append(". ")
                     else sb.Append(moveNumber).Append(". ... "))
                    |> ignore
                    needNumber <- false

                sb.Append(escapePgnText move.San).Append("</m>") |> ignore

                let nags = move.Nags |> List.filter ((<>) 0uy)
                if nags.IsEmpty then sb.Append(' ') |> ignore
                else
                    sb.Append("<nag>") |> ignore
                    for index = 0 to nags.Length - 1 do
                        let nag = formatNag nags[index]
                        if index > 0 || (not (nag.StartsWith("!") || nag.StartsWith("?"))) then
                            sb.Append(' ') |> ignore
                        sb.Append(escapePgnText nag) |> ignore
                    sb.Append("</nag> ") |> ignore

                move.Comment
                |> Option.iter (fun comment ->
                    sb.Append("<c_>").Append(escapePgnText comment).Append("</c> ") |> ignore
                    needNumber <- true)

                for variation in move.Variations do
                    location <- location + 1
                    sb.Append("<var>( ") |> ignore
                    appendLine variation ply
                    sb.Append(")</var> ") |> ignore
                    needNumber <- true

                ply <- ply + 1
                node <- move.Next

        match firstMove with
        | Some move -> appendLine move (startPlyFromFen game.StartFen)
        | None -> ()
        sb.Append(escapePgnText (pgnResult entry.ResultCode)).Append("<br><br>") |> ignore
        sb.ToString()

    member private this.RefreshPgn() = pgn <- this.RenderPgn()

    member private _.PositionState =
        match currentMove with
        | None ->
            { Fen = rootPosition.ToFEN()
              Ply = 0
              TotalPlies = mainlineTotal
              LastMoveSan = ""
              AtStart = true
              AtEnd = firstMove.IsNone
              PgnHighlightLoc = 1 }
        | Some move ->
            { Fen = move.After.ToFEN()
              Ply = move.Ply
              TotalPlies = mainlineTotal
              LastMoveSan = move.San
              AtStart = false
              AtEnd = move.Next.IsNone
              PgnHighlightLoc = move.Id }

    member _.Pgn = pgn
    member _.CurrentComment =
        currentMove |> Option.bind (fun move -> move.Comment) |> Option.defaultValue ""

    member this.SetCurrentComment(comment: string) =
        match currentMove with
        | None -> false
        | Some move ->
            let nextComment =
                if String.IsNullOrWhiteSpace comment then None
                else Some comment
            if move.Comment <> nextComment then
                move.Comment <- nextComment
                this.RefreshPgn()
            true

    member this.State = this.PositionState

    member _.MoveStart() =
        currentMove <- None
        this.State

    member _.MoveBack() =
        currentMove <- currentMove |> Option.bind (fun move -> move.Previous)
        this.State

    member _.MoveForward() =
        currentMove <-
            match currentMove with
            | Some move -> move.Next
            | None -> firstMove
        this.State

    member _.MoveEnd() =
        let mutable cursor =
            match currentMove with
            | Some move -> move.Next
            | None -> firstMove
        while cursor.IsSome do
            currentMove <- cursor
            cursor <- cursor.Value.Next
        this.State

    member _.MoveToPly(ply: int) =
        if ply >= 0 then
            currentMove <- None
            let mutable cursor = firstMove
            let mutable remaining = min ply mainlineTotal
            while remaining > 0 do
                match cursor with
                | Some move ->
                    currentMove <- Some move
                    cursor <- move.Next
                    remaining <- remaining - 1
                | None -> remaining <- 0
        this.State

    member _.MoveToPgnLocation(location: int) =
        match moveById.TryGetValue(location) with
        | true, move -> currentMove <- Some move
        | _ -> ()
        this.State

    member _.TryPlayUciMove(uci: string) =
        let before = currentMove |> Option.map (fun move -> move.After) |> Option.defaultValue rootPosition
        match parseUciMove before uci with
        | None -> false, this.State
        | Some move ->
            let sameMove (candidate: SessionMove) =
                candidate.Move.From = move.From
                && candidate.Move.To = move.To
                && candidate.Move.Promote = move.Promote
            let nextMainline =
                match currentMove with
                | Some current -> current.Next
                | None -> firstMove
            match nextMainline with
            | Some next when sameMove next ->
                currentMove <- Some next
                true, this.State
            | Some next ->
                match next.Variations |> List.tryFind sameMove with
                | Some variation ->
                    currentMove <- Some variation
                    true, this.State
                | None ->
                    let after = before.Clone()
                    after.DoSimpleMove(move)
                    let added =
                        { Id = 0
                          Move = move
                          San = before.MakeSAN(move)
                          Uci = before.MakeUCI(move)
                          Nags = []
                          Comment = None
                          LinePreComment = None
                          Ply = next.Ply
                          IsMainLine = false
                          After = after
                          Previous = currentMove
                          Next = None
                          Variations = [] }
                    next.Variations <- next.Variations @ [ added ]
                    currentMove <- Some added
                    this.RefreshPgn()
                    true, this.State
            | None ->
                let after = before.Clone()
                after.DoSimpleMove(move)
                let ply = (currentMove |> Option.map (fun current -> current.Ply) |> Option.defaultValue 0) + 1
                let added =
                    { Id = 0
                      Move = move
                      San = before.MakeSAN(move)
                      Uci = before.MakeUCI(move)
                      Nags = []
                      Comment = None
                      LinePreComment = None
                      Ply = ply
                      IsMainLine = currentMove.IsNone || (currentMove |> Option.exists (fun current -> current.IsMainLine))
                      After = after
                      Previous = currentMove
                      Next = None
                      Variations = [] }
                match currentMove with
                | Some current -> current.Next <- Some added
                | None -> firstMove <- Some added
                if added.IsMainLine then mainlineTotal <- max mainlineTotal added.Ply
                currentMove <- Some added
                this.RefreshPgn()
                true, this.State

let createGameSession (entry: Si4Entry) (names: Sn4Database) (game: DecodedGame) (jumpToPly: int) =
    GameSession(entry, names, game, jumpToPly)
