module Skiffle.Backend.ChessCore

open System
open System.Text

[<Literal>]
let White = 0
[<Literal>]
let Black = 1

[<Literal>]
let King = 1uy
[<Literal>]
let Queen = 2uy
[<Literal>]
let Rook = 3uy
[<Literal>]
let Bishop = 4uy
[<Literal>]
let Knight = 5uy
[<Literal>]
let Pawn = 6uy
[<Literal>]
let EmptyPiece = 7uy

[<Literal>]
let WK = 1uy
[<Literal>]
let WQ = 2uy
[<Literal>]
let WR = 3uy
[<Literal>]
let WB = 4uy
[<Literal>]
let WN = 5uy
[<Literal>]
let WP = 6uy
[<Literal>]
let BK = 9uy
[<Literal>]
let BQ = 10uy
[<Literal>]
let BR = 11uy
[<Literal>]
let BB = 12uy
[<Literal>]
let BN = 13uy
[<Literal>]
let BP = 14uy

[<Literal>]
let NullSquare = 65

[<Struct>]
type SimpleMove =
    { From: int
      To: int
      Promote: byte
      IsNullMove: bool }

let inline pieceType (p: byte) = p &&& 7uy
let inline pieceColor (p: byte) = int ((p &&& 8uy) >>> 3)
let inline makePiece (c: int) (pt: byte) = byte ((c <<< 3) ||| (int pt &&& 7))
let inline fyle (sq: int) = sq &&& 7
let inline rank (sq: int) = (sq >>> 3) &&& 7
let inline makeSquare (f: int) (r: int) = (r <<< 3) ||| f

let private fyleChar (sq: int) = char (int 'a' + fyle sq)
let private rankChar (sq: int) = char (int '1' + rank sq)

let private pieceUpperChar (pt: byte) =
    match pt with
    | King -> 'K' | Queen -> 'Q' | Rook -> 'R' | Bishop -> 'B' | Knight -> 'N' | Pawn -> 'P'
    | _ -> '?'

let private pieceFenChar (p: byte) =
    match p with
    | WK -> 'K' | WQ -> 'Q' | WR -> 'R' | WB -> 'B' | WN -> 'N' | WP -> 'P'
    | BK -> 'k' | BQ -> 'q' | BR -> 'r' | BB -> 'b' | BN -> 'n' | BP -> 'p'
    | _ -> '.'

let private charToPiece (ch: char) =
    match ch with
    | 'K' -> WK | 'Q' -> WQ | 'R' -> WR | 'B' -> WB | 'N' -> WN | 'P' -> WP
    | 'k' -> BK | 'q' -> BQ | 'r' -> BR | 'b' -> BB | 'n' -> BN | 'p' -> BP
    | _ -> EmptyPiece

type ChessPosition() =
    let board = Array.create 64 EmptyPiece
    let list0 = Array.zeroCreate<int> 16 // WHITE piece squares
    let list1 = Array.zeroCreate<int> 16 // BLACK piece squares
    let listPos = Array.create 64 0
    let count = [| 0; 0 |]
    let material = Array.zeroCreate<int> 16

    let mutable toMove = White
    let mutable epTarget = NullSquare
    let mutable castling = 0uy // bit0=WQ(1), bit1=WK(2), bit2=BQ(4), bit3=BK(8)
    let mutable halfMoveClock = 0
    let mutable plyCounter = 0

    let getList (c: int) = if c = White then list0 else list1

    member _.Board = board
    member private _.InternalMaterial : int array = material
    member _.Count0 = count[0]
    member _.Count1 = count[1]
    member _.PawnCount0 = material[int WP]
    member _.PawnCount1 = material[int BP]
    member _.ToMove with get() = toMove and set v = toMove <- v
    member _.EpTarget with get() = epTarget and set v = epTarget <- v
    member _.Castling with get() = castling and set v = castling <- v
    member _.HalfMoveClock with get() = halfMoveClock and set v = halfMoveClock <- v
    member _.PlyCounter with get() = plyCounter and set v = plyCounter <- v

    member _.CanReach(target: ChessPosition) =
        count[0] >= target.Count0 &&
        count[1] >= target.Count1 &&
        material[int WP] >= target.PawnCount0 &&
        material[int BP] >= target.PawnCount1

    member _.MatchesExact(target: ChessPosition) =
        if toMove <> target.ToMove || count[0] <> target.Count0 || count[1] <> target.Count1 then
            false
        else
            let tm = target.InternalMaterial
            if material[int WP] <> tm.[int WP] || material[int BP] <> tm.[int BP] ||
               material[int WN] <> tm.[int WN] || material[int BN] <> tm.[int BN] ||
               material[int WB] <> tm.[int WB] || material[int BB] <> tm.[int BB] ||
               material[int WR] <> tm.[int WR] || material[int BR] <> tm.[int BR] ||
               material[int WQ] <> tm.[int WQ] || material[int BQ] <> tm.[int BQ] then
                false
            else
                let tb = target.Board
                let mutable eq = true
                let mutable sq = 0
                while eq && sq < 64 do
                    if board[sq] <> tb[sq] then eq <- false
                    sq <- sq + 1
                eq

    member _.GetPieceSquare(c: int, pieceNum: int) =
        let arr = getList c
        arr[pieceNum]

    member _.Clone() : ChessPosition =
        let copy = ChessPosition()
        Array.Copy(board, copy.InternalBoard, 64)
        Array.Copy(list0, copy.InternalList0, 16)
        Array.Copy(list1, copy.InternalList1, 16)
        Array.Copy(listPos, copy.InternalListPos, 64)
        copy.SetCounts(count[0], count[1])
        Array.Copy(material, copy.InternalMaterial, 16)
        copy.ToMove <- toMove
        copy.EpTarget <- epTarget
        copy.Castling <- castling
        copy.HalfMoveClock <- halfMoveClock
        copy.PlyCounter <- plyCounter
        copy

    member private _.InternalBoard = board
    member private _.InternalList0 = list0
    member private _.InternalList1 = list1
    member private _.InternalListPos = listPos
    member private _.SetCounts(c0: int, c1: int) =
        count[0] <- c0
        count[1] <- c1

    member _.Clear() =
        Array.Fill(board, EmptyPiece)
        Array.Clear(list0, 0, 16)
        Array.Clear(list1, 0, 16)
        Array.Clear(listPos, 0, 64)
        count[0] <- 0
        count[1] <- 0
        Array.Clear(material, 0, 16)
        toMove <- White
        epTarget <- NullSquare
        castling <- 0uy
        halfMoveClock <- 0
        plyCounter <- 0

    member this.StdStart() =
        this.Clear()
        let setSq (c: int) (idx: int) (p: byte) (sq: int) =
            let lst = getList c
            lst[idx] <- sq
            listPos[sq] <- idx
            board[sq] <- p
            material[int p] <- material[int p] + 1

        setSq White 0 WK 4;  setSq Black 0 BK 60
        setSq White 1 WR 0;  setSq Black 1 BR 56
        setSq White 2 WN 1;  setSq Black 2 BN 57
        setSq White 3 WB 2;  setSq Black 3 BB 58
        setSq White 4 WQ 3;  setSq Black 4 BQ 59
        setSq White 5 WB 5;  setSq Black 5 BB 61
        setSq White 6 WN 6;  setSq Black 6 BN 62
        setSq White 7 WR 7;  setSq Black 7 BR 63

        for i = 0 to 7 do
            setSq White (8 + i) WP (8 + i)
            setSq Black (8 + i) BP (48 + i)

        count[White] <- 16
        count[Black] <- 16
        castling <- 15uy
        epTarget <- NullSquare
        toMove <- White
        halfMoveClock <- 0
        plyCounter <- 0

    member _.AddPiece(p: byte, sq: int) =
        let c = pieceColor p
        let lst = getList c
        if pieceType p = King then
            if count[c] > 0 then
                let oldSq = lst[0]
                lst[count[c]] <- oldSq
                listPos[oldSq] <- count[c]
            lst[0] <- sq
            listPos[sq] <- 0
        else
            listPos[sq] <- count[c]
            lst[count[c]] <- sq
        count[c] <- count[c] + 1
        material[int p] <- material[int p] + 1
        board[sq] <- p

    member this.ReadFromFEN(fen: string) =
        this.Clear()
        let parts = fen.Trim().Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
        if parts.Length < 2 then failwithf "Invalid FEN: %s" fen

        let mutable sqIdx = 0
        for ch in parts[0] do
            if ch = '/' then ()
            elif ch >= '1' && ch <= '8' then
                sqIdx <- sqIdx + (int ch - int '0')
            else
                let p = charToPiece ch
                if p = EmptyPiece then failwithf "Invalid FEN piece '%c'" ch
                let r = 7 - (sqIdx / 8)
                let f = sqIdx % 8
                this.AddPiece(p, makeSquare f r)
                sqIdx <- sqIdx + 1

        toMove <- if parts[1] = "b" then Black else White

        if parts.Length >= 3 then
            let cStr = parts[2]
            if cStr <> "-" then
                for ch in cStr do
                    match ch with
                    | 'Q' -> castling <- castling ||| 1uy
                    | 'K' -> castling <- castling ||| 2uy
                    | 'q' -> castling <- castling ||| 4uy
                    | 'k' -> castling <- castling ||| 8uy
                    | _ -> ()
        else
            if board[4] = WK then
                if board[0] = WR then castling <- castling ||| 1uy
                if board[7] = WR then castling <- castling ||| 2uy
            if board[60] = BK then
                if board[56] = BR then castling <- castling ||| 4uy
                if board[63] = BR then castling <- castling ||| 8uy

        if parts.Length >= 4 && parts[3] <> "-" && parts[3].Length >= 2 then
            let f = int parts[3].[0] - int 'a'
            let r = int parts[3].[1] - int '1'
            if f >= 0 && f <= 7 && (r = 2 || r = 5) then
                epTarget <- makeSquare f r

        if parts.Length >= 5 then
            match Int32.TryParse(parts[4]) with
            | true, h -> halfMoveClock <- h
            | _ -> ()

        if parts.Length >= 6 then
            match Int32.TryParse(parts[5]) with
            | true, full -> plyCounter <- max 0 ((full - 1) * 2 + (if toMove = Black then 1 else 0))
            | _ -> ()

    member _.IsSquareAttacked(sq: int, byColor: int) =
        let f0 = fyle sq
        let r0 = rank sq

        // Pawns
        let ep = makePiece byColor Pawn
        let pawnRank = if byColor = White then r0 - 1 else r0 + 1
        let pawnHit =
            if pawnRank >= 0 && pawnRank <= 7 then
                (f0 > 0 && board[makeSquare (f0 - 1) pawnRank] = ep) ||
                (f0 < 7 && board[makeSquare (f0 + 1) pawnRank] = ep)
            else false
        if pawnHit then true
        else
            // Knights
            let en = makePiece byColor Knight
            let mutable hit = false
            let mutable i = 0
            let knightDeltas = [| (-2,-1); (-2,1); (-1,-2); (-1,2); (1,-2); (1,2); (2,-1); (2,1) |]
            while not hit && i < 8 do
                let df, dr = knightDeltas[i]
                let nf, nr = f0 + df, r0 + dr
                if nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 && board[makeSquare nf nr] = en then
                    hit <- true
                i <- i + 1

            if hit then true
            else
                // King
                let ek = makePiece byColor King
                let mutable df = -1
                while not hit && df <= 1 do
                    let mutable dr = -1
                    while not hit && dr <= 1 do
                        if df <> 0 || dr <> 0 then
                            let nf, nr = f0 + df, r0 + dr
                            if nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 && board[makeSquare nf nr] = ek then
                                hit <- true
                        dr <- dr + 1
                    df <- df + 1

                if hit then true
                else
                    // Orthogonal sliders (Rook / Queen)
                    let er = makePiece byColor Rook
                    let eq = makePiece byColor Queen
                    let ortho = [| (0,1); (0,-1); (-1,0); (1,0) |]
                    let mutable d = 0
                    while not hit && d < 4 do
                        let df1, dr1 = ortho[d]
                        let mutable nf, nr = f0 + df1, r0 + dr1
                        let mutable blocked = false
                        while not blocked && nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 do
                            let p = board[makeSquare nf nr]
                            if p <> EmptyPiece then
                                if p = er || p = eq then hit <- true
                                blocked <- true
                            nf <- nf + df1
                            nr <- nr + dr1
                        d <- d + 1

                    if hit then true
                    else
                        // Diagonal sliders (Bishop / Queen)
                        let eb = makePiece byColor Bishop
                        let diag = [| (-1,1); (1,1); (-1,-1); (1,-1) |]
                        let mutable d2 = 0
                        while not hit && d2 < 4 do
                            let df2, dr2 = diag[d2]
                            let mutable nf, nr = f0 + df2, r0 + dr2
                            let mutable blocked = false
                            while not blocked && nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 do
                                let p = board[makeSquare nf nr]
                                if p <> EmptyPiece then
                                    if p = eb || p = eq then hit <- true
                                    blocked <- true
                                nf <- nf + df2
                                nr <- nr + dr2
                            d2 <- d2 + 1
                        hit

    member this.IsKingInCheck() =
        let kingSq = (getList toMove)[0]
        this.IsSquareAttacked(kingSq, 1 - toMove)

    member _.DoSimpleMove(sm: SimpleMove) =
        let enemy = 1 - toMove
        halfMoveClock <- halfMoveClock + 1
        plyCounter <- plyCounter + 1

        if sm.IsNullMove then
            toMove <- enemy
            epTarget <- NullSquare
        else
            let fromSq = sm.From
            let toSq = sm.To
            let mutable p = board[fromSq]
            let ptype = pieceType p
            let pieceNum = listPos[fromSq]

            let mutable capSq = toSq
            let mutable capPiece = board[toSq]

            // En passant capture
            if ptype = Pawn && capPiece = EmptyPiece && fyle fromSq <> fyle toSq then
                capSq <- if toMove = White then toSq - 8 else toSq + 8
                capPiece <- board[capSq]

            // Capture removal (must match Position::DoSimpleMove swap-with-last!)
            if capPiece <> EmptyPiece then
                let capNum = listPos[capSq]
                let enemyCount = count[enemy] - 1
                count[enemy] <- enemyCount
                let enemyList = getList enemy
                let lastSq = enemyList[enemyCount]
                listPos[lastSq] <- capNum
                enemyList[capNum] <- lastSq
                material[int capPiece] <- material[int capPiece] - 1
                halfMoveClock <- 0
                board[capSq] <- EmptyPiece

            // Promotion
            if sm.Promote <> EmptyPiece && sm.Promote <> 0uy then
                material[int p] <- material[int p] - 1
                p <- makePiece toMove sm.Promote
                material[int p] <- material[int p] + 1

            // Move piece
            let ownList = getList toMove
            ownList[pieceNum] <- toSq
            listPos[toSq] <- pieceNum
            board[fromSq] <- EmptyPiece
            board[toSq] <- p

            // Castling rook move
            if ptype = King && fyle fromSq = 4 && (fyle toSq = 2 || fyle toSq = 6) then
                let rookFrom, rookTo =
                    if fyle toSq = 2 then toSq - 2, toSq + 1
                    else toSq + 1, toSq - 1
                let rook = makePiece toMove Rook
                let rNum = listPos[rookFrom]
                listPos[rookTo] <- rNum
                ownList[rNum] <- rookTo
                board[rookFrom] <- EmptyPiece
                board[rookTo] <- rook

            // Clear castling flags
            if castling <> 0uy then
                if ptype = King then
                    let mask = if toMove = White then 3uy else 12uy
                    castling <- castling &&& (~~~mask)
                if toMove = White then
                    if fromSq = 0 then castling <- castling &&& (~~~1uy)
                    if fromSq = 7 then castling <- castling &&& (~~~2uy)
                    if toSq = 56 then castling <- castling &&& (~~~4uy)
                    if toSq = 63 then castling <- castling &&& (~~~8uy)
                else
                    if fromSq = 56 then castling <- castling &&& (~~~4uy)
                    if fromSq = 63 then castling <- castling &&& (~~~8uy)
                    if toSq = 0 then castling <- castling &&& (~~~1uy)
                    if toSq = 7 then castling <- castling &&& (~~~2uy)

            // Update EPTarget
            epTarget <- NullSquare
            if ptype = Pawn then
                let fr = rank fromSq
                let tr = rank toSq
                if toMove = White && fr = 1 && tr = 3 then
                    epTarget <- fromSq + 8
                elif toMove = Black && fr = 6 && tr = 4 then
                    epTarget <- fromSq - 8
                halfMoveClock <- 0

            toMove <- enemy

    member this.GenerateLegalMoves() : SimpleMove ResizeArray =
        let res = ResizeArray<SimpleMove>(40)
        let ownColor = toMove
        let enemy = 1 - ownColor
        let lst = getList ownColor
        let n = count[ownColor]

        let tryAdd (fromSq: int) (toSq: int) (promo: byte) =
            let tmp = this.Clone()
            tmp.DoSimpleMove({ From = fromSq; To = toSq; Promote = promo; IsNullMove = false })
            let kSq = if ownColor = White then tmp.GetPieceSquare(White, 0) else tmp.GetPieceSquare(Black, 0)
            if not (tmp.IsSquareAttacked(kSq, enemy)) then
                res.Add({ From = fromSq; To = toSq; Promote = promo; IsNullMove = false })

        for i = 0 to n - 1 do
            let sq = lst[i]
            let p = board[sq]
            let pt = pieceType p
            let f0, r0 = fyle sq, rank sq

            match pt with
            | Pawn ->
                let dir = if ownColor = White then 1 else -1
                let startRank = if ownColor = White then 1 else 6
                let promoRank = if ownColor = White then 7 else 0
                let nr = r0 + dir
                if nr >= 0 && nr <= 7 then
                    let oneSq = makeSquare f0 nr
                    if board[oneSq] = EmptyPiece then
                        if nr = promoRank then
                            for pr in [| Queen; Rook; Bishop; Knight |] do tryAdd sq oneSq pr
                        else
                            tryAdd sq oneSq EmptyPiece
                            if r0 = startRank then
                                let twoSq = makeSquare f0 (r0 + 2 * dir)
                                if board[twoSq] = EmptyPiece then
                                    tryAdd sq twoSq EmptyPiece
                    for df in [| -1; 1 |] do
                        let nf = f0 + df
                        if nf >= 0 && nf <= 7 then
                            let capSq = makeSquare nf nr
                            let target = board[capSq]
                            if (target <> EmptyPiece && pieceColor target = enemy) || capSq = epTarget then
                                if nr = promoRank then
                                    for pr in [| Queen; Rook; Bishop; Knight |] do tryAdd sq capSq pr
                                else
                                    tryAdd sq capSq EmptyPiece
            | Knight ->
                for df, dr in [| (-2,-1); (-2,1); (-1,-2); (-1,2); (1,-2); (1,2); (2,-1); (2,1) |] do
                    let nf, nr = f0 + df, r0 + dr
                    if nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 then
                        let dst = makeSquare nf nr
                        let t = board[dst]
                        if t = EmptyPiece || pieceColor t = enemy then
                            tryAdd sq dst EmptyPiece
            | Bishop | Rook | Queen ->
                let dirs =
                    match pt with
                    | Rook -> [| (0,1); (0,-1); (-1,0); (1,0) |]
                    | Bishop -> [| (-1,1); (1,1); (-1,-1); (1,-1) |]
                    | _ -> [| (0,1); (0,-1); (-1,0); (1,0); (-1,1); (1,1); (-1,-1); (1,-1) |]
                for df, dr in dirs do
                    let mutable nf, nr = f0 + df, r0 + dr
                    let mutable stopped = false
                    while not stopped && nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 do
                        let dst = makeSquare nf nr
                        let t = board[dst]
                        if t = EmptyPiece then
                            tryAdd sq dst EmptyPiece
                        else
                            if pieceColor t = enemy then
                                tryAdd sq dst EmptyPiece
                            stopped <- true
                        nf <- nf + df
                        nr <- nr + dr
            | King ->
                for df = -1 to 1 do
                    for dr = -1 to 1 do
                        if df <> 0 || dr <> 0 then
                            let nf, nr = f0 + df, r0 + dr
                            if nf >= 0 && nf <= 7 && nr >= 0 && nr <= 7 then
                                let dst = makeSquare nf nr
                                let t = board[dst]
                                if t = EmptyPiece || pieceColor t = enemy then
                                    tryAdd sq dst EmptyPiece
                // Castling
                let homeRank = if ownColor = White then 0 else 7
                let homeKingSq = makeSquare 4 homeRank
                if sq = homeKingSq && not (this.IsKingInCheck()) then
                    let kFlag = if ownColor = White then 2uy else 8uy
                    let qFlag = if ownColor = White then 1uy else 4uy
                    let ownRook = makePiece ownColor Rook
                    if (castling &&& kFlag) <> 0uy &&
                       board[makeSquare 5 homeRank] = EmptyPiece &&
                       board[makeSquare 6 homeRank] = EmptyPiece &&
                       board[makeSquare 7 homeRank] = ownRook &&
                       not (this.IsSquareAttacked(makeSquare 5 homeRank, enemy)) &&
                       not (this.IsSquareAttacked(makeSquare 6 homeRank, enemy)) then
                        res.Add({ From = sq; To = makeSquare 6 homeRank; Promote = EmptyPiece; IsNullMove = false })
                    if (castling &&& qFlag) <> 0uy &&
                       board[makeSquare 3 homeRank] = EmptyPiece &&
                       board[makeSquare 2 homeRank] = EmptyPiece &&
                       board[makeSquare 1 homeRank] = EmptyPiece &&
                       board[makeSquare 0 homeRank] = ownRook &&
                       not (this.IsSquareAttacked(makeSquare 3 homeRank, enemy)) &&
                       not (this.IsSquareAttacked(makeSquare 2 homeRank, enemy)) then
                        res.Add({ From = sq; To = makeSquare 2 homeRank; Promote = EmptyPiece; IsNullMove = false })
            | _ -> ()
        res

    member this.MakeSAN(sm: SimpleMove) : string =
        if sm.IsNullMove then "--"
        else
            let sb = StringBuilder(10)
            let pt = pieceType board[sm.From]
            if pt = Pawn then
                if fyle sm.From <> fyle sm.To then
                    sb.Append(fyleChar sm.From).Append('x') |> ignore
                sb.Append(fyleChar sm.To).Append(rankChar sm.To) |> ignore
                if sm.Promote <> EmptyPiece && sm.Promote <> 0uy then
                    sb.Append('=').Append(pieceUpperChar sm.Promote) |> ignore
            elif pt = King then
                if fyle sm.From = 4 && fyle sm.To = 6 then sb.Append("O-O") |> ignore
                elif fyle sm.From = 4 && fyle sm.To = 2 then sb.Append("O-O-O") |> ignore
                else
                    sb.Append('K') |> ignore
                    if board[sm.To] <> EmptyPiece then sb.Append('x') |> ignore
                    sb.Append(fyleChar sm.To).Append(rankChar sm.To) |> ignore
            else
                sb.Append(pieceUpperChar pt) |> ignore
                if material[int board[sm.From]] >= 2 then
                    let legal = this.GenerateLegalMoves()
                    let mutable sameTarget = 0
                    let mutable uniqueFile = true
                    let mutable uniqueRank = true
                    for m in legal do
                        if m.To = sm.To && m.From <> sm.From && pieceType board[m.From] = pt then
                            sameTarget <- sameTarget + 1
                            if fyle m.From = fyle sm.From then uniqueFile <- false
                            if rank m.From = rank sm.From then uniqueRank <- false
                    if sameTarget > 0 then
                        if not uniqueRank || uniqueFile then sb.Append(fyleChar sm.From) |> ignore
                        if not uniqueFile then sb.Append(rankChar sm.From) |> ignore
                if board[sm.To] <> EmptyPiece then sb.Append('x') |> ignore
                sb.Append(fyleChar sm.To).Append(rankChar sm.To) |> ignore

            let after = this.Clone()
            after.DoSimpleMove(sm)
            if after.IsKingInCheck() then
                if after.GenerateLegalMoves().Count = 0 then sb.Append('#') |> ignore
                else sb.Append('+') |> ignore
            sb.ToString()

    member _.MakeUCI(sm: SimpleMove) : string =
        if sm.IsNullMove then "0000"
        else
            let promo =
                if sm.Promote <> EmptyPiece && sm.Promote <> 0uy then
                    string (Char.ToLowerInvariant(pieceUpperChar sm.Promote))
                else ""
            sprintf "%c%c%c%c%s" (fyleChar sm.From) (rankChar sm.From) (fyleChar sm.To) (rankChar sm.To) promo

    member _.ToFEN() : string =
        let sb = StringBuilder(96)
        for r = 7 downto 0 do
            if r < 7 then sb.Append('/') |> ignore
            let mutable emptyRun = 0
            for f = 0 to 7 do
                let p = board[makeSquare f r]
                if p = EmptyPiece then
                    emptyRun <- emptyRun + 1
                else
                    if emptyRun > 0 then
                        sb.Append(emptyRun) |> ignore
                        emptyRun <- 0
                    sb.Append(pieceFenChar p) |> ignore
            if emptyRun > 0 then sb.Append(emptyRun) |> ignore

        sb.Append(' ').Append(if toMove = White then 'w' else 'b').Append(' ') |> ignore
        if castling = 0uy then
            sb.Append('-') |> ignore
        else
            if (castling &&& 2uy) <> 0uy then sb.Append('K') |> ignore
            if (castling &&& 1uy) <> 0uy then sb.Append('Q') |> ignore
            if (castling &&& 8uy) <> 0uy then sb.Append('k') |> ignore
            if (castling &&& 4uy) <> 0uy then sb.Append('q') |> ignore
        sb.Append(' ') |> ignore
        if epTarget = NullSquare then sb.Append('-') |> ignore
        else sb.Append(fyleChar epTarget).Append(rankChar epTarget) |> ignore
        sb.Append(' ').Append(halfMoveClock).Append(' ').Append((plyCounter / 2) + 1) |> ignore
        sb.ToString()