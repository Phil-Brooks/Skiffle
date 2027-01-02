module Skiffle.Backend.Si4Reader

open System
open System.Buffers.Binary
open System.IO
open System.Text

[<Literal>]
let IndexHeaderSize = 182

[<Literal>]
let IndexEntrySize = 47

[<Literal>]
let CustomFlagMax = 6

[<Literal>]
let CustomFlagDescLen = 9

[<Literal>]
let ScidDescLen = 108

type Si4Header =
    { Magic: string
      Version: uint16
      BaseType: uint32
      NumGames: int
      AutoLoad: int
      Description: string
      CustomFlags: string array }

[<Struct>]
type Si4Entry =
    { GameIndex: int
      Offset: uint32
      Length: int
      Flags: uint16
      WhiteId: int
      BlackId: int
      EventId: int
      SiteId: int
      RoundId: int
      ResultCode: int
      EcoCode: uint16
      Year: int
      Month: int
      Day: int
      WhiteElo: int
      BlackElo: int
      WhiteRatingType: int
      BlackRatingType: int
      EventYear: int
      EventMonth: int
      EventDay: int
      NumHalfMoves: int
      StoredLineCode: byte }

let private readU24BE (s: ReadOnlySpan<byte>) =
    (int s[0] <<< 16) ||| (int s[1] <<< 8) ||| int s[2]

let private readNullTermAscii (s: ReadOnlySpan<byte>) =
    let nul = s.IndexOf(0uy)
    let slice = if nul >= 0 then s.Slice(0, nul) else s
    Encoding.UTF8.GetString(slice)

let parseHeader (buf: ReadOnlySpan<byte>) : Si4Header =
    if buf.Length < IndexHeaderSize then
        invalidArg "buf" "Buffer smaller than 182-byte .si4 header."

    let magic = readNullTermAscii (buf.Slice(0, 8))
    if magic <> "Scid.si" then
        failwithf "Invalid .si4 magic header: '%s'" magic

    let version = BinaryPrimitives.ReadUInt16BigEndian(buf.Slice(8, 2))
    let baseType = BinaryPrimitives.ReadUInt32BigEndian(buf.Slice(10, 4))
    let numGames = readU24BE (buf.Slice(14, 3))
    let autoLoad = readU24BE (buf.Slice(17, 3))
    let desc = readNullTermAscii (buf.Slice(20, ScidDescLen))

    let flags = Array.zeroCreate<string> CustomFlagMax
    for i = 0 to CustomFlagMax - 1 do
        let start = 20 + ScidDescLen + (i * CustomFlagDescLen)
        flags[i] <- readNullTermAscii (buf.Slice(start, CustomFlagDescLen))

    { Magic = magic
      Version = version
      BaseType = baseType
      NumGames = numGames
      AutoLoad = autoLoad
      Description = desc
      CustomFlags = flags }

let unpackEntry (gameIndex: int) (p: ReadOnlySpan<byte>) : Si4Entry =
    let offset = BinaryPrimitives.ReadUInt32BigEndian(p.Slice(0, 4))
    let lenLow = int (BinaryPrimitives.ReadUInt16BigEndian(p.Slice(4, 2)))
    let lenHigh = int p[6]
    let length = lenLow + ((lenHigh &&& 0x80) <<< 9)
    let flags = BinaryPrimitives.ReadUInt16BigEndian(p.Slice(7, 2))

    let wbHigh = int p[9]
    let wLow = int (BinaryPrimitives.ReadUInt16BigEndian(p.Slice(10, 2)))
    let bLow = int (BinaryPrimitives.ReadUInt16BigEndian(p.Slice(12, 2)))
    let whiteId = ((wbHigh >>> 4) <<< 16) ||| wLow
    let blackId = ((wbHigh &&& 0x0F) <<< 16) ||| bLow

    let esrHigh = int p[14]
    let eLow = int (BinaryPrimitives.ReadUInt16BigEndian(p.Slice(15, 2)))
    let sLow = int (BinaryPrimitives.ReadUInt16BigEndian(p.Slice(17, 2)))
    let rLow = int (BinaryPrimitives.ReadUInt16BigEndian(p.Slice(19, 2)))
    let eventId = ((esrHigh >>> 5) <<< 16) ||| eLow
    let siteId = (((esrHigh >>> 2) &&& 7) <<< 16) ||| sLow
    let roundId = ((esrHigh &&& 3) <<< 16) ||| rLow

    let varCounts = BinaryPrimitives.ReadUInt16BigEndian(p.Slice(21, 2))
    let resultCode = int (varCounts >>> 12)
    let ecoCode = BinaryPrimitives.ReadUInt16BigEndian(p.Slice(23, 2))

    let dates = BinaryPrimitives.ReadUInt32BigEndian(p.Slice(25, 4))
    let dateVal = dates &&& 0x000FFFFFu
    let year = int (dateVal >>> 9)
    let month = int ((dateVal >>> 5) &&& 0xFu)
    let day = int (dateVal &&& 0x1Fu)

    let wEloRaw = BinaryPrimitives.ReadUInt16BigEndian(p.Slice(29, 2))
    let bEloRaw = BinaryPrimitives.ReadUInt16BigEndian(p.Slice(31, 2))
    let whiteElo = min 4000 (int (wEloRaw &&& 0x0FFFus))
    let blackElo = min 4000 (int (bEloRaw &&& 0x0FFFus))
    let whiteRatingType = int (wEloRaw >>> 12)
    let blackRatingType = int (bEloRaw >>> 12)
    let eventYearOffset = (int (dates >>> 20) >>> 9) &&& 7
    let eventYear = if year = 0 || eventYearOffset = 0 then 0 else year + eventYearOffset - 4
    let eventMonth = if eventYear = 0 then 0 else (int (dates >>> 20) >>> 5) &&& 0xF
    let eventDay = if eventYear = 0 then 0 else int (dates >>> 20) &&& 0x1F

    let finalMatSig = BinaryPrimitives.ReadUInt32BigEndian(p.Slice(33, 4))
    let storedLineCode = byte (finalMatSig >>> 24)

    let hmLow = int p[37]
    let hp0 = int p[38]
    let numHalfMoves = hmLow ||| ((hp0 >>> 6) <<< 8)

    { GameIndex = gameIndex
      Offset = offset
      Length = length
      Flags = flags
      WhiteId = whiteId
      BlackId = blackId
      EventId = eventId
      SiteId = siteId
      RoundId = roundId
      ResultCode = resultCode
      EcoCode = ecoCode
      Year = year
      Month = month
      Day = day
      WhiteElo = whiteElo
      BlackElo = blackElo
      WhiteRatingType = whiteRatingType
      BlackRatingType = blackRatingType
      EventYear = eventYear
      EventMonth = eventMonth
      EventDay = eventDay
      NumHalfMoves = numHalfMoves
      StoredLineCode = storedLineCode }

let readHeader (si4Path: string) : Si4Header =
    use fs = new FileStream(si4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
    let buf = Array.zeroCreate<byte> IndexHeaderSize
    fs.ReadExactly(buf, 0, IndexHeaderSize)
    parseHeader (ReadOnlySpan<byte>(buf))

let readEntry (si4Path: string) (gameIndex: int) : Si4Entry =
    use fs = new FileStream(si4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)
    fs.Seek(int64 IndexHeaderSize + int64 gameIndex * int64 IndexEntrySize, SeekOrigin.Begin) |> ignore
    let buf = Array.zeroCreate<byte> IndexEntrySize
    fs.ReadExactly(buf, 0, IndexEntrySize)
    unpackEntry gameIndex (ReadOnlySpan<byte>(buf))

let readAllEntries (si4Path: string) : Si4Header * Si4Entry array =
    use fs = new FileStream(si4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, 1024 * 1024)
    let hdrBuf = Array.zeroCreate<byte> IndexHeaderSize
    fs.ReadExactly(hdrBuf, 0, IndexHeaderSize)
    let hdr = parseHeader (ReadOnlySpan<byte>(hdrBuf))
    let entries = Array.zeroCreate<Si4Entry> hdr.NumGames
    let chunkGames = 8192
    let buf = Array.zeroCreate<byte> (chunkGames * IndexEntrySize)
    let mutable readSoFar = 0
    while readSoFar < hdr.NumGames do
        let count = min chunkGames (hdr.NumGames - readSoFar)
        let bytesNeeded = count * IndexEntrySize
        fs.ReadExactly(buf, 0, bytesNeeded)
        let span = ReadOnlySpan<byte>(buf, 0, bytesNeeded)
        for i = 0 to count - 1 do
            entries[readSoFar + i] <- unpackEntry (readSoFar + i) (span.Slice(i * IndexEntrySize, IndexEntrySize))
        readSoFar <- readSoFar + count
    hdr, entries

let writeSortedEntries (si4Path: string) (orderedGameIds: int array) : Si4Entry array =
    if isNull orderedGameIds then nullArg "orderedGameIds"
    let header, entries = readAllEntries si4Path
    if orderedGameIds.Length <> header.NumGames then
        invalidArg "orderedGameIds" "Sorted game IDs must contain every index entry exactly once."

    let seen = Array.zeroCreate<bool> header.NumGames
    for gameId in orderedGameIds do
        if gameId < 0 || gameId >= header.NumGames || seen[gameId] then
            invalidArg "orderedGameIds" "Sorted game IDs must be a permutation of the index entries."
        seen[gameId] <- true

    let fullPath = Path.GetFullPath(si4Path)
    let original = File.ReadAllBytes(fullPath)
    let entriesEnd = IndexHeaderSize + header.NumGames * IndexEntrySize
    if original.Length < entriesEnd then
        invalidOp "The .si4 file ends before all index entries are present."

    let reordered = Array.copy original
    for destination = 0 to orderedGameIds.Length - 1 do
        let source = orderedGameIds[destination]
        Buffer.BlockCopy(
            original,
            IndexHeaderSize + source * IndexEntrySize,
            reordered,
            IndexHeaderSize + destination * IndexEntrySize,
            IndexEntrySize)

    let tempPath = fullPath + "." + Guid.NewGuid().ToString("N") + ".tmp"
    try
        File.WriteAllBytes(tempPath, reordered)
        File.Move(tempPath, fullPath, true)
    finally
        if File.Exists(tempPath) then File.Delete(tempPath)

    orderedGameIds
    |> Array.mapi (fun newIndex oldIndex -> { entries[oldIndex] with GameIndex = newIndex })

let filterByPlayer (entries: Si4Entry array) (playerId: int) (colorMode: int) : int array =
    if playerId < 0 then [||]
    else
        entries
        |> Array.choose (fun entry ->
            let matches =
                match colorMode with
                | 1 -> entry.WhiteId = playerId
                | 2 -> entry.BlackId = playerId
                | _ -> entry.WhiteId = playerId || entry.BlackId = playerId
            if matches then Some entry.GameIndex else None)

let allGameIds (entries: Si4Entry array) : int array =
    entries |> Array.map (fun entry -> entry.GameIndex)

let filterByHeader
    (entries: Si4Entry array)
    (playerNames: string array)
    (eventNames: string array)
    (playerContains: string)
    (eventContains: string)
    (minElo: int)
    (year: int) : int array =
    let playerNeedle = if isNull playerContains then "" else playerContains.Trim()
    let eventNeedle = if isNull eventContains then "" else eventContains.Trim()

    let containsName (needle: string) (names: string array) (id: int) =
        if String.IsNullOrWhiteSpace needle then true
        elif id < 0 || id >= names.Length || String.IsNullOrEmpty names[id] then false
        else names[id].IndexOf(needle, StringComparison.OrdinalIgnoreCase) >= 0

    entries
    |> Array.choose (fun entry ->
        let yearMatches = year <= 0 || entry.Year = year
        let eloMatches = minElo <= 0 || entry.WhiteElo >= minElo || entry.BlackElo >= minElo
        let playerMatches =
            containsName playerNeedle playerNames entry.WhiteId ||
            containsName playerNeedle playerNames entry.BlackId
        let eventMatches = containsName eventNeedle eventNames entry.EventId

        if yearMatches && eloMatches && playerMatches && eventMatches then Some entry.GameIndex
        else None)

let readEntriesRange (si4Path: string) (startIndex: int) (count: int) : Si4Header * Si4Entry array =
    use fs = new FileStream(si4Path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite, 1024 * 1024)
    let hdrBuf = Array.zeroCreate<byte> IndexHeaderSize
    fs.ReadExactly(hdrBuf, 0, IndexHeaderSize)
    let hdr = parseHeader (ReadOnlySpan<byte>(hdrBuf))
    let actualStart = max 0 (min startIndex hdr.NumGames)
    let actualCount = max 0 (min count (hdr.NumGames - actualStart))
    let entries = Array.zeroCreate<Si4Entry> actualCount
    if actualCount > 0 then
        fs.Seek(int64 IndexHeaderSize + int64 actualStart * int64 IndexEntrySize, SeekOrigin.Begin) |> ignore
        let chunkGames = 8192
        let buf = Array.zeroCreate<byte> (chunkGames * IndexEntrySize)
        let mutable readSoFar = 0
        while readSoFar < actualCount do
            let n = min chunkGames (actualCount - readSoFar)
            let bytesNeeded = n * IndexEntrySize
            fs.ReadExactly(buf, 0, bytesNeeded)
            let span = ReadOnlySpan<byte>(buf, 0, bytesNeeded)
            for i = 0 to n - 1 do
                let idx = actualStart + readSoFar + i
                entries[readSoFar + i] <- unpackEntry idx (span.Slice(i * IndexEntrySize, IndexEntrySize))
            readSoFar <- readSoFar + n
    hdr, entries