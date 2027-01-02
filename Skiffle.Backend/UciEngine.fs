module Skiffle.Backend.UciEngine

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO

type PvInfo =
    { MultiPv: int
      Depth: int
      ScoreCp: int option
      ScoreMate: int option
      Nps: int64
      Pv: string }

type EngineSnapshot =
    { Lines: PvInfo array
      BestNps: int64
      MaxDepth: int }

let private tryParseInfoLine (line: string) : PvInfo option =
    if not (line.StartsWith("info ", StringComparison.Ordinal)) then None
    else
        let tokens = line.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
        let mutable depth = 0
        let mutable multiPv = 1
        let mutable scoreCp : int option = None
        let mutable scoreMate : int option = None
        let mutable isBound = false
        let mutable nps = 0L
        let mutable pvStart = -1

        let mutable i = 1
        while i < tokens.Length && pvStart < 0 do
            match tokens[i] with
            | "depth" when i + 1 < tokens.Length ->
                match Int32.TryParse(tokens[i + 1]) with
                | true, d -> depth <- d
                | _ -> ()
                i <- i + 2
            | "multipv" when i + 1 < tokens.Length ->
                match Int32.TryParse(tokens[i + 1]) with
                | true, mp -> multiPv <- mp
                | _ -> ()
                i <- i + 2
            | "nps" when i + 1 < tokens.Length ->
                match Int64.TryParse(tokens[i + 1]) with
                | true, v -> nps <- v
                | _ -> ()
                i <- i + 2
            | "score" when i + 2 < tokens.Length ->
                match tokens[i + 1], Int32.TryParse(tokens[i + 2]) with
                | "cp", (true, v) -> scoreCp <- Some v
                | "mate", (true, v) -> scoreMate <- Some v
                | _ -> ()
                if i + 3 < tokens.Length && (tokens[i + 3] = "upperbound" || tokens[i + 3] = "lowerbound") then
                    isBound <- true
                    i <- i + 4
                else
                    i <- i + 3
            | "pv" ->
                pvStart <- i + 1
            | _ ->
                i <- i + 1

        if pvStart > 0 && pvStart < tokens.Length && (scoreCp.IsSome || scoreMate.IsSome) && not isBound then
            let pvMoves = String.Join(" ", tokens, pvStart, tokens.Length - pvStart)
            Some
                { MultiPv = multiPv
                  Depth = depth
                  ScoreCp = scoreCp
                  ScoreMate = scoreMate
                  Nps = nps
                  Pv = pvMoves }
        else
            None

type UciSession(onSnapshot: EngineSnapshot -> unit, onError: string -> unit) =
    let sync = obj()
    let mutable proc : Process option = None
    let mutable currentPath = ""
    let mutable currentMultiPv = 2
    let mutable waitingReady = false
    let mutable pendingFen : string option = None
    let mutable lastEmit = DateTime.MinValue
    let pvMap = Dictionary<int, PvInfo>()

    let sendLine (cmd: string) =
        match proc with
        | Some p when not p.HasExited ->
            try
                p.StandardInput.WriteLine(cmd)
                p.StandardInput.Flush()
            with _ -> ()
        | _ -> ()

    let emitLocked (force: bool) =
        let now = DateTime.UtcNow
        if force || (now - lastEmit).TotalMilliseconds >= 80.0 then
            lastEmit <- now
            let lines =
                pvMap.Values
                |> Seq.sortBy (fun x -> x.MultiPv)
                |> Seq.toArray
            let maxDepth =
                if lines.Length = 0 then 0
                else lines |> Array.map (fun l -> l.Depth) |> Array.max
            let bestNps =
                if lines.Length = 0 then 0L
                else lines |> Array.map (fun l -> l.Nps) |> Array.max
            onSnapshot { Lines = lines; BestNps = bestNps; MaxDepth = maxDepth }

    let handleOutput (line: string) =
        if isNull line then ()
        else
            lock sync (fun () ->
                if line = "readyok" then
                    if waitingReady then
                        waitingReady <- false
                        pvMap.Clear()
                        match pendingFen with
                        | Some fen ->
                            sendLine (sprintf "position fen %s" fen)
                            sendLine "go infinite"
                        | None -> ()
                elif not waitingReady then
                    if line.StartsWith("info ", StringComparison.Ordinal) then
                        match tryParseInfoLine line with
                        | Some info ->
                            pvMap[info.MultiPv] <- info
                            emitLocked false
                        | None -> ()
                    elif line.StartsWith("bestmove ", StringComparison.Ordinal) then
                        emitLocked true
            )

    let stopProcessLocked () =
        waitingReady <- false
        pendingFen <- None
        pvMap.Clear()
        match proc with
        | Some p ->
            proc <- None
            try
                if not p.HasExited then
                    p.StandardInput.WriteLine("quit")
                    p.StandardInput.Flush()
                    if not (p.WaitForExit(300)) then
                        p.Kill()
            with _ -> ()
            try p.Dispose() with _ -> ()
        | None -> ()

    let ensureStartedLocked (exePath: string) (multiPv: int) =
        let alive =
            match proc with
            | Some p -> not p.HasExited
            | None -> false

        if not alive || not (String.Equals(currentPath, exePath, StringComparison.OrdinalIgnoreCase)) then
            stopProcessLocked ()
            if not (File.Exists exePath) then
                failwithf "Engine not found: %s" exePath

            let psi =
                ProcessStartInfo(
                    FileName = exePath,
                    UseShellExecute = false,
                    RedirectStandardInput = true,
                    RedirectStandardOutput = true,
                    RedirectStandardError = false,
                    CreateNoWindow = true)

            let p = new Process(StartInfo = psi, EnableRaisingEvents = true)
            p.OutputDataReceived.Add(fun ev -> handleOutput ev.Data)
            if not (p.Start()) then
                failwith "Failed to start engine process."
            p.BeginOutputReadLine()

            proc <- Some p
            currentPath <- exePath
            currentMultiPv <- multiPv

            let threads = max 1 (Environment.ProcessorCount / 2)
            sendLine "uci"
            sendLine (sprintf "setoption name Threads value %d" threads)
            sendLine "setoption name Hash value 128"
            sendLine (sprintf "setoption name MultiPV value %d" multiPv)
        elif currentMultiPv <> multiPv then
            currentMultiPv <- multiPv
            sendLine "stop"
            sendLine (sprintf "setoption name MultiPV value %d" multiPv)

    member _.Analyze(exePath: string, multiPv: int, fen: string) =
        try
            lock sync (fun () ->
                ensureStartedLocked exePath multiPv
                pvMap.Clear()
                pendingFen <- Some fen
                waitingReady <- true
                sendLine "stop"
                sendLine "isready"
                emitLocked true)
        with ex ->
            onError ex.Message

    member _.StopAnalysis() =
        lock sync (fun () ->
            pendingFen <- None
            waitingReady <- false
            sendLine "stop")

    member _.Shutdown() =
        lock sync stopProcessLocked

    interface IDisposable with
        member this.Dispose() = this.Shutdown()