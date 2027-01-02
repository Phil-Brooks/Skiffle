module Skiffle.Backend.Sn4Reader

open System
open System.Buffers.Binary
open System.IO
open System.Text
open Skiffle.Backend.Si4Reader

[<Literal>]
let Sn4HeaderSize = 36

type NameTable =
    { Names: string array
      Frequencies: int array }

type Sn4Database =
    { TimeStamp: uint32
      Players: NameTable
      Events: NameTable
      Sites: NameTable
      Rounds: NameTable }

let getName (table: NameTable) (id: int) =
    if id >= 0 && id < table.Names.Length then
        let s = table.Names[id]
        if isNull s then "" else s
    else ""

let getFrequency (table: NameTable) (id: int) =
    if id >= 0 && id < table.Frequencies.Length then table.Frequencies[id]
    else 0

type GameSortKey =
    { GameIndex: int
      MatchPly: int
      WhiteId: int
      BlackId: int
      White: string
      WhiteElo: int
      Black: string
      BlackElo: int
      ResultCode: int
      Year: int
      Month: int
      Day: int
      NumHalfMoves: int
      Event: string
      Site: string }

let sortGameKeys (keys: GameSortKey array) (column: string) (descending: bool) =
    if isNull keys then nullArg "keys"
    let compareNames = StringComparer.OrdinalIgnoreCase
    let compareGameKeys left right =
        let comparison =
            match column with
            | "White" -> compareNames.Compare(left.White, right.White)
            | "WhiteElo" -> compare left.WhiteElo right.WhiteElo
            | "Black" -> compareNames.Compare(left.Black, right.Black)
            | "BlackElo" -> compare left.BlackElo right.BlackElo
            | "Result" -> compare left.ResultCode right.ResultCode
            | "Year"
            | "Date" -> compare (left.Year, left.Month, left.Day) (right.Year, right.Month, right.Day)
            | "Event" -> compareNames.Compare(left.Event, right.Event)
            | "Length" -> compare left.NumHalfMoves right.NumHalfMoves
            | "Site" -> compareNames.Compare(left.Site, right.Site)
            | _ -> compare left.GameIndex right.GameIndex

        if comparison = 0 then compare left.GameIndex right.GameIndex
        elif descending then if comparison < 0 then 1 else -1
        else comparison

    Array.sortWith compareGameKeys keys

let filterGameKeysByPlayer (keys: GameSortKey array) (playerId: int) (colorMode: int) =
    if isNull keys then nullArg "keys"
    if playerId < 0 then [||]
    else
        keys
        |> Array.choose (fun key ->
            let matches =
                match colorMode with
                | 1 -> key.WhiteId = playerId
                | 2 -> key.BlackId = playerId
                | _ -> key.WhiteId = playerId || key.BlackId = playerId
            if matches then Some key else None)

let filterGameKeysByHeader (keys: GameSortKey array) (player: string) (eventName: string) (minElo: int) (year: int) =
    if isNull keys then nullArg "keys"
    let playerNeedle = if isNull player then "" else player.Trim()
    let eventNeedle = if isNull eventName then "" else eventName.Trim()
    let containsName (needle: string) (value: string) =
        String.IsNullOrWhiteSpace needle
        || (not (String.IsNullOrEmpty value) && value.IndexOf(needle, StringComparison.OrdinalIgnoreCase) >= 0)

    keys
    |> Array.choose (fun key ->
        let yearMatches = year <= 0 || key.Year = year
        let eloMatches = minElo <= 0 || key.WhiteElo >= minElo || key.BlackElo >= minElo
        let playerMatches = containsName playerNeedle key.White || containsName playerNeedle key.Black
        let eventMatches = containsName eventNeedle key.Event
        if yearMatches && eloMatches && playerMatches && eventMatches then Some key
        else None)

let sortGameIds (entries: Si4Entry array) (names: Sn4Database) (gameIds: int array) (column: string) (descending: bool) =
    let entriesById = System.Collections.Generic.Dictionary<int, Si4Entry>(entries.Length)
    for entry in entries do
        entriesById[entry.GameIndex] <- entry
    let keys =
        gameIds
        |> Array.map (fun gameId ->
            let mutable entry = Unchecked.defaultof<Si4Entry>
            if not (entriesById.TryGetValue(gameId, &entry)) then
                invalidArg "gameIds" (sprintf "Game ID %d is outside the .si4 index." gameId)
            { GameIndex = gameId
              MatchPly = 0
              WhiteId = entry.WhiteId
              BlackId = entry.BlackId
              White = getName names.Players entry.WhiteId
              WhiteElo = entry.WhiteElo
              Black = getName names.Players entry.BlackId
              BlackElo = entry.BlackElo
              ResultCode = entry.ResultCode
              Year = entry.Year
              Month = entry.Month
              Day = entry.Day
              NumHalfMoves = entry.NumHalfMoves
              Event = getName names.Events entry.EventId
              Site = getName names.Sites entry.SiteId })
    sortGameKeys keys column descending |> Array.map (fun key -> key.GameIndex)

let sortMatchedGamePositions (entries: Si4Entry array) (names: Sn4Database) (matches: (int * int) array) (column: string) (descending: bool) =
    if isNull matches then nullArg "matches"
    let matchPlies = System.Collections.Generic.Dictionary<int, int>(matches.Length)
    for gameId, matchPly in matches do
        if matchPly < 0 then invalidArg "matches" "Match ply cannot be negative."
        matchPlies[gameId] <- matchPly

    let sortedIds = sortGameIds entries names (matches |> Array.map fst) column descending
    sortedIds |> Array.map (fun gameId -> gameId, matchPlies[gameId])

let remapMatchedGamePositionsByOffset (oldEntries: Si4Entry array) (newEntries: Si4Entry array) (matches: (int * int) array) =
    if isNull oldEntries then nullArg "oldEntries"
    if isNull newEntries then nullArg "newEntries"
    if isNull matches then nullArg "matches"

    let oldEntriesById = System.Collections.Generic.Dictionary<int, Si4Entry>(oldEntries.Length)
    for entry in oldEntries do
        oldEntriesById[entry.GameIndex] <- entry

    let matchedPliesByOffset = System.Collections.Generic.Dictionary<uint32, int>(matches.Length)
    for gameId, matchPly in matches do
        if matchPly < 0 then invalidArg "matches" "Match ply cannot be negative."
        let mutable entry = Unchecked.defaultof<Si4Entry>
        if not (oldEntriesById.TryGetValue(gameId, &entry)) then
            invalidArg "matches" (sprintf "Game ID %d is outside the old .si4 index." gameId)
        if matchedPliesByOffset.ContainsKey(entry.Offset) then
            invalidArg "matches" (sprintf "Multiple position matches use SG4 offset %u." entry.Offset)
        matchedPliesByOffset.Add(entry.Offset, matchPly)

    let remapped = ResizeArray<int * int>()
    for entry in newEntries do
        let mutable matchPly = 0
        if matchedPliesByOffset.TryGetValue(entry.Offset, &matchPly) then
            remapped.Add((entry.GameIndex, matchPly))

    if remapped.Count <> matches.Length then
        invalidOp (sprintf "Could not map all %d position matches into the new .si4 index." matches.Length)
    remapped.ToArray()

let remapGameIdsByOffset (oldEntries: Si4Entry array) (newEntries: Si4Entry array) (gameIds: int array) =
    if isNull gameIds then nullArg "gameIds"
    remapMatchedGamePositionsByOffset oldEntries newEntries (gameIds |> Array.map (fun gameId -> gameId, 0))
    |> Array.map fst

type PlayerSearchEntry =
    { Id: int
      Name: string
      Games: int }

type PlayerSearchResult =
    { TotalMatches: int
      Players: PlayerSearchEntry array }

let searchPlayers (table: NameTable) (query: string) (maxResults: int) : PlayerSearchResult =
    if maxResults <= 0 then
        { TotalMatches = 0; Players = [||] }
    else
        let needle = if isNull query then "" else query.Trim()
        let matches =
            table.Names
            |> Array.mapi (fun id name ->
                let games = getFrequency table id
                if games > 0 && not (String.IsNullOrEmpty name) && name.IndexOf(needle, StringComparison.OrdinalIgnoreCase) >= 0 then
                    Some { Id = id; Name = name; Games = games }
                else
                    None)
            |> Array.choose id
            |> Array.sortWith (fun a b ->
                let byName = StringComparer.OrdinalIgnoreCase.Compare(a.Name, b.Name)
                if byName <> 0 then byName
                else StringComparer.Ordinal.Compare(a.Name, b.Name))

        { TotalMatches = matches.Length
          Players = Array.truncate maxResults matches }

let private readU16BE (buf: byte array) (pos: int) =
    (int buf[pos] <<< 8) ||| int buf[pos + 1]

let private readU24BE (buf: byte array) (pos: int) =
    (int buf[pos] <<< 16) ||| (int buf[pos + 1] <<< 8) ||| int buf[pos + 2]

let private readVarUIntBE (buf: byte array) (pos: int) (numBytes: int) =
    match numBytes with
    | 1 -> int buf[pos]
    | 2 -> readU16BE buf pos
    | _ -> readU24BE buf pos

let parseSn4 (buf: byte array) : Sn4Database =
    if buf.Length < Sn4HeaderSize then
        invalidArg "buf" "Buffer smaller than 36-byte .sn4 header."

    let magicSpan = ReadOnlySpan<byte>(buf, 0, 8)
    let nul = magicSpan.IndexOf(0uy)
    let magic = Encoding.UTF8.GetString(if nul >= 0 then magicSpan.Slice(0, nul) else magicSpan)
    if magic <> "Scid.sn" then
        failwithf "Invalid .sn4 magic header: '%s'" magic

    let timeStamp = BinaryPrimitives.ReadUInt32BigEndian(ReadOnlySpan<byte>(buf, 8, 4))

    let numNames = Array.init 4 (fun i -> readU24BE buf (12 + i * 3))
    let maxFreqs = Array.init 4 (fun i -> readU24BE buf (24 + i * 3))

    let mutable pos = Sn4HeaderSize
    let tables = Array.zeroCreate<NameTable> 4

    let mutable prevBytes = Array.zeroCreate<byte> 256
    let mutable curBytes = Array.zeroCreate<byte> 256

    for nt = 0 to 3 do
        let count = numNames[nt]
        let maxF = maxFreqs[nt]
        let names = Array.create count ""
        let freqs = Array.zeroCreate<int> count

        let idBytes = if count >= 65536 then 3 else 2
        let freqBytes =
            if maxF >= 65536 then 3
            elif maxF >= 256 then 2
            else 1

        for i = 0 to count - 1 do
            let id = readVarUIntBE buf pos idBytes
            pos <- pos + idBytes

            let freq = readVarUIntBE buf pos freqBytes
            pos <- pos + freqBytes

            let len = int buf[pos]
            pos <- pos + 1

            let prefix =
                if i > 0 then
                    let p = int buf[pos]
                    pos <- pos + 1
                    p
                else 0

            let suffixLen = len - prefix
            if prefix > 0 then
                Array.Copy(prevBytes, 0, curBytes, 0, prefix)
            if suffixLen > 0 then
                Array.Copy(buf, pos, curBytes, prefix, suffixLen)
            pos <- pos + suffixLen

            let s = Encoding.UTF8.GetString(curBytes, 0, len)
            if id >= 0 && id < count then
                names[id] <- s
                freqs[id] <- freq

            let tmp = prevBytes
            prevBytes <- curBytes
            curBytes <- tmp

        tables[nt] <- { Names = names; Frequencies = freqs }

    { TimeStamp = timeStamp
      Players = tables[0]
      Events = tables[1]
      Sites = tables[2]
      Rounds = tables[3] }

let readNameBase (sn4Path: string) : Sn4Database =
    use fs = new FileStream(sn4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, 1024 * 1024)
    let len = int fs.Length
    let buf = Array.zeroCreate<byte> len
    fs.ReadExactly(buf, 0, len)
    parseSn4 buf

type Si4GameHeader =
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
      Event: string
      Site: string }

let private formatHeaderDate (year: int) (month: int) (day: int) =
    let yearText = if year = 0 then "????" else year.ToString("D4")
    let monthText = if month = 0 then "??" else month.ToString("D2")
    let dayText = if day = 0 then "??" else day.ToString("D2")

    if dayText = "??" then
        if monthText = "??" then yearText
        else yearText + "." + monthText
    else
        yearText + "." + monthText + "." + dayText

let toSi4GameHeader (filteredPos: int) (entry: Si4Entry) (names: Sn4Database) : Si4GameHeader =
    let result =
        match entry.ResultCode with
        | 1 -> "1-0"
        | 2 -> "0-1"
        | 3 -> "1/2-1/2"
        | _ -> "*"

    { FilteredPos = filteredPos
      Index = entry.GameIndex
      GameNumber = entry.GameIndex + 1
      MatchPly = 0
      WhiteId = entry.WhiteId
      BlackId = entry.BlackId
      White = getName names.Players entry.WhiteId
      Black = getName names.Players entry.BlackId
      WhiteElo = entry.WhiteElo
      BlackElo = entry.BlackElo
      Year = entry.Year
      Month = entry.Month
      Day = entry.Day
      Date = formatHeaderDate entry.Year entry.Month entry.Day
      Result = result
      ResultCode = entry.ResultCode
      Length = (entry.NumHalfMoves + 1) / 2
      NumHalfMoves = entry.NumHalfMoves
      Event = getName names.Events entry.EventId
      Site = getName names.Sites entry.SiteId }