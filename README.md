<p align="center">
  <img src="docs/skiffle-logo.jpg" alt="Skiffle Logo" width="140" />
</p>

<h1 align="center">Skiffle</h1>

<p align="center">
  <strong>A fast, slimmed-down Windows chess database inspired by Scid vs. PC — written in pure .NET 10 (F# + WPF).</strong>
</p>

---

![Skiffle Screenshot](docs/screenshot.png)

## Overview

**Skiffle** aims to provide the core daily workflow of **Scid vs. PC** in a clean, lightweight, pure-.NET desktop application—with **zero C++ or Tcl/Tk dependencies**.

It natively reads and writes classic Scid database files (`.si4`, `.sn4`, `.sg4`) directly in F#, pairs them with a responsive WPF interface (`Elmish.WPF`), and integrates UCI chess engines such as Stockfish.

## Features

* **Native Scid `.si4` / `.sn4` / `.sg4` Support (Pure F#):**
  * Open existing `.si4` databases or create new ones (`File → New`).
  * Virtualized Game List capable of smoothly scrolling and sorting multi-million-game databases (both in-memory view sorting and on-disk `.si4` sorting).
* **Multi-Database Workspace & Clipbase:**
  * Keep up to **5 `.si4` databases** open simultaneously alongside an in-memory **Clipbase**, with instant switching.
* **Opening Tree & Reference Database Pinning:**
  * Displays move frequencies, Win/Draw/Loss bars, White score %, draw %, average Elo, and a `TOTAL` summary row.
  * Pin any open database (such as a large reference base) as the **Tree source** while browsing, filtering, or stepping through games in another smaller database.
  * Click any Tree move to play it directly onto the current board and PGN (automatically creating or entering variations), with optional **Auto Refresh** and **Adjust Filter**.
* **Search & Filtering:**
  * Quick inline header filter (`Player`, `Event`, `Min Elo`, `Year`).
  * Auto-filtering **Player Search** dialog (`Both` / `White` / `Black`) with one-click copy to **Clipbase**.
  * Exact position & transposition search.
* **Interactive Board & Clickable PGN:**
  * Pure-vector **Merida** SVG chess pieces (`SharpVectors.Wpf`) with board flip and keyboard navigation (`Home`, `←`, `→`, `End`).
  * Compact Scid-style PGN header, clickable moves (including variations), active move highlighting with auto-scroll, and session comment editing.
* **UCI Engine Analysis & PGN Export:**
  * Live **Stockfish** (or any UCI engine) MultiPV analysis that automatically tracks the current board position.
  * Export any filtered/sorted game list to standard `.pgn` (`Tools → Export Games...`).

## Solution Structure

| Project | Language / Target | Purpose |
| :--- | :--- | :--- |
| **`Skiffle.Backend`** | F# (`net10.0`) | Pure .NET chess core, `.si4`/`.sn4`/`.sg4` readers & writers, game session, tree search, UCI engine runner |
| **`Skiffle.Views`** | C# (`net10.0-windows`) | WPF XAML UI (`MainWindow`, `PlayerSearchWindow`, `PgnRichTextBox`) |
| **`Skiffle.App`** | F# (`net10.0-windows`) | `Elmish.WPF` MVU application shell, virtualized game list, Merida SVG piece loader |
| **`Skiffle.Tests`** | F# (`net10.0`) | Automated unit & decode verification tests *(update name if yours differs)* |

## Requirements & Building

* **OS:** Windows 10 / Windows 11 (x64)
* **SDK / IDE:** [.NET 10 SDK](https://dotnet.microsoft.com/) and Visual Studio 2026 (or `dotnet` CLI)
* **UCI Engine (optional):** Any UCI engine executable (e.g., Stockfish) can be selected in the **Stockfish** tab.

### Build & Run from CLI
```powershell
dotnet build Skiffle.App/Skiffle.App.fsproj -c Release
dotnet run --project Skiffle.App/Skiffle.App.fsproj -c Release