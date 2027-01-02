module Skiffle.Backend.DatabaseFiles

open System
open System.Buffers.Binary
open System.IO
open System.Text
open Skiffle.Backend.Si4Reader

[<Literal>]
let private ScidIndexVersion = 400us

let private createSi4Header () =
    let header = Array.zeroCreate<byte> IndexHeaderSize
    Encoding.ASCII.GetBytes("Scid.si").CopyTo(header, 0)
    BinaryPrimitives.WriteUInt16BigEndian(Span<byte>(header, 8, 2), ScidIndexVersion)
    header[19] <- 2uy
    header

let private createSn4Header () =
    let header = Array.zeroCreate<byte> Sn4Reader.Sn4HeaderSize
    Encoding.ASCII.GetBytes("Scid.sn").CopyTo(header, 0)
    header

let createEmptyDatabase (basePath: string) =
    if String.IsNullOrWhiteSpace basePath then
        invalidArg "basePath" "A database base path is required."

    File.WriteAllBytes(basePath + ".si4", createSi4Header ())
    File.WriteAllBytes(basePath + ".sn4", createSn4Header ())
    File.WriteAllBytes(basePath + ".sg4", Array.empty)
