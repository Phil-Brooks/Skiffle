module Skiffle.App.Engine

open System
open System.Windows
open Skiffle.Backend.ChessHelpers
open Skiffle.Backend.UciEngine
open Types

let internal engineSession =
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

let internal formatEngineLines (m: Model) : EngineLineVm array =
    let black = isBlackToMove m.PosState.Fen
    m.EngineSnapshot.Lines
    |> Array.map (fun l ->
        { LineNum = l.MultiPv
          Depth = l.Depth
          Score = formatEngineScore black l.ScoreMate l.ScoreCp
          Pv = l.Pv })

let internal formatEngineSummary (m: Model) =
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
