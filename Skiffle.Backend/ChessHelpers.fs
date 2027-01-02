module Skiffle.Backend.ChessHelpers

open System

let isBlackToMove (fen: string) =
    let parts = fen.Split(' ')
    parts.Length > 1 && parts[1] = "b"

let normalizeFenKey (fen: string) =
    let parts = fen.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
    if parts.Length >= 4 then sprintf "%s %s %s %s" parts[0] parts[1] parts[2] parts[3]
    else fen

let parseBoardSquares (fen: string) (flipped: bool) : char option array =
    let boardPart = fen.Split(' ')[0]
    let squares = Array.create 64 None
    let mutable idx = 0

    for ch in boardPart do
        if ch = '/' then ()
        elif ch >= '1' && ch <= '8' then
            idx <- idx + (int ch - int '0')
        elif idx < 64 then
            squares[idx] <- Some ch
            idx <- idx + 1

    if flipped then Array.rev squares else squares

let formatEngineScore (blackToMove: bool) (scoreMate: int option) (scoreCp: int option) =
    let sign = if blackToMove then -1 else 1
    match scoreMate, scoreCp with
    | Some m, _ ->
        let m' = m * sign
        if m' > 0 then sprintf "+M%d" m' else sprintf "-M%d" (abs m')
    | None, Some cp ->
        let v = float (cp * sign) / 100.0
        sprintf "%+.2f" v
    | None, None -> ""

let formatMoveStatusText (ply: int) (totalPlies: int) (lastMoveSan: string) =
    if totalPlies = 0 then "Start position"
    elif ply = 0 then sprintf "Start (0 / %d)" totalPlies
    else
        let moveNum = (ply + 1) / 2
        let dots = if ply % 2 = 1 then ". " else "... "
        sprintf "%d%s%s   (%d / %d)" moveNum dots lastMoveSan ply totalPlies