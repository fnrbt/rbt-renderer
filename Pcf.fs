namespace Rbt.Renderer

open System
#if !RBT
#if !FABLE_COMPILER
open System.IO
open System.IO.Compression
#endif
open System.Text
#endif

module Pcf =

    [<Literal>]
    let private pcfMagic = 0x70636601u

    [<Literal>]
    let private pcfProperties = 1u <<< 0

    [<Literal>]
    let private pcfAccelerators = 1u <<< 1

    [<Literal>]
    let private pcfBdfAccelerators = 1u <<< 8

    [<Literal>]
    let private pcfMetrics = 1u <<< 2

    [<Literal>]
    let private pcfBitmaps = 1u <<< 3

    [<Literal>]
    let private pcfEncodings = 1u <<< 5

    [<Literal>]
    let private pcfCompressedMetrics = 0x00000100u

    type PropertyValue =
        | PropertyString of string
        | PropertyNumber of int

    type GlyphMetric = {
        LeftSideBearing: int
        RightSideBearing: int
        CharacterWidth: int
        Ascent: int
        Descent: int
        Attributes: int
    }

    type GlyphBitmap = {
        Alpha: byte[]
        W: int
        H: int
        BearingX: int
        BearingY: int
        Advance: int
        ByteSize: int
    }

    type Font = {
#if RBT
        // Keep the packed strike and its constant-time character index. The
        // native rasterizer caches the decoded masks it actually paints.
        Metrics: GlyphMetric[]
        ReadGlyph: int -> GlyphBitmap option
        Lookup: int -> int option
#else
        Glyphs: GlyphBitmap option[]
        Encoding: Map<int, int>
#endif
        DefaultGlyph: int option
        PixelSize: int
        Ascender: int
        Descender: int
        DefaultAdvance: int
        Properties: Map<string, PropertyValue>
        Name: string option
    }

    type private TableEntry = {
        Kind: uint32
        Format: uint32
        Size: int
        Offset: int
    }

    let private readU16LE (data: byte[]) (off: int) =
        int data.[off] ||| (int data.[off + 1] <<< 8)

    let private readU16BE (data: byte[]) (off: int) =
        (int data.[off] <<< 8) ||| int data.[off + 1]

    let private readU16 (bigEndian: bool) (data: byte[]) (off: int) =
        if bigEndian then readU16BE data off else readU16LE data off

    let private readI16 (bigEndian: bool) (data: byte[]) (off: int) =
        let u = readU16 bigEndian data off
        if u >= 0x8000 then u - 0x10000 else u

    let private readU32LE (data: byte[]) (off: int) =
        (uint32 data.[off])
        ||| (uint32 data.[off + 1] <<< 8)
        ||| (uint32 data.[off + 2] <<< 16)
        ||| (uint32 data.[off + 3] <<< 24)

    let private readU32BE (data: byte[]) (off: int) =
        (uint32 data.[off] <<< 24)
        ||| (uint32 data.[off + 1] <<< 16)
        ||| (uint32 data.[off + 2] <<< 8)
        ||| uint32 data.[off + 3]

    let private readU32 (bigEndian: bool) (data: byte[]) (off: int) =
        if bigEndian then readU32BE data off else readU32LE data off

    let private isBigEndian (format: uint32) =
        (format &&& 0x00000004u) <> 0u

    let private isMsbBitOrder (format: uint32) =
        (format &&& 0x00000008u) <> 0u

    let private align4 n =
        (n + 3) &&& ~~~3

    let private cString (data: byte[]) (start: int) (limit: int) =
        let mutable stop = start
        while stop < limit && data.[stop] <> 0uy do
            stop <- stop + 1
        if start >= 0 && stop >= start && stop <= data.Length then
#if RBT
            String(Array.init (stop - start) (fun i ->
                let c = data.[start + i]
                if c > 127uy then '?' else char c))
#else
#if FABLE_COMPILER
            Encoding.UTF8.GetString(Array.sub data start (stop - start))
#else
            Encoding.ASCII.GetString(data, start, stop - start)
#endif
#endif
        else
            ""

    let isPcfData (data: byte[]) =
        data.Length >= 8 && readU32LE data 0 = pcfMagic

#if !FABLE_COMPILER && !RBT
    let private readPossiblyGzipFile (path: string) =
        let raw = File.ReadAllBytes path
        if raw.Length >= 2 && raw.[0] = 0x1fuy && raw.[1] = 0x8buy then
            use input = new MemoryStream(raw)
            use gzip = new GZipStream(input, CompressionMode.Decompress)
            use output = new MemoryStream()
            gzip.CopyTo(output)
            output.ToArray()
        else
            raw
#endif

    let private tables (data: byte[]) =
        if not (isPcfData data) then
            invalidArg "data" "Not a PCF font."

        let count = int (readU32LE data 4)
        if count < 0 || count > (data.Length - 8) / 16 then
            invalidArg "data" "Invalid PCF table directory."

        Array.init count (fun i ->
            let p = 8 + i * 16
            { Kind = readU32LE data p
              Format = readU32LE data (p + 4)
              Size = int (readU32LE data (p + 8))
              Offset = int (readU32LE data (p + 12)) })

    let private findTable kind (entries: TableEntry[]) =
        entries |> Array.tryFind (fun e -> e.Kind = kind)

    let private parseProperties (data: byte[]) (entry: TableEntry) =
        let off = entry.Offset
        if off < 0 || off > data.Length - 8 then
            Map.empty
        else
            let format = readU32LE data off
            let big = isBigEndian format
            let count = int (readU32 big data (off + 4))
            let propsStart = off + 8
            let stringsSizeOffset = align4 (propsStart + count * 9)
            if count < 0 || count > (data.Length - propsStart) / 9 || stringsSizeOffset > data.Length - 4 then
                Map.empty
            else
                let stringBytes = int (readU32 big data stringsSizeOffset)
                let stringsStart = stringsSizeOffset + 4
                let stringsLimit = stringsStart + min (data.Length - stringsStart) (max 0 stringBytes)

                let mutable properties = Map.empty
                for i = 0 to count - 1 do
                    let p = propsStart + i * 9
                    let nameStart = stringsStart + int (readU32 big data p)
                    if nameStart >= stringsStart && nameStart < stringsLimit then
                        let name = cString data nameStart stringsLimit
                        if name.Length > 0 then
                            let value = int (readU32 big data (p + 5))
                            let prop =
                                if data.[p + 4] = 0uy then PropertyNumber value
                                else
                                    let pos = stringsStart + value
                                    if pos < stringsStart || pos >= stringsLimit then PropertyString ""
                                    else PropertyString (cString data pos stringsLimit)
                            properties <- Map.add name prop properties
                properties

    let private parseMetrics (data: byte[]) (entry: TableEntry) =
        let off = entry.Offset
        if off < 0 || off > data.Length - 6 then
            [||]
        else
            let format = readU32LE data off
            let big = isBigEndian format
            if (format &&& pcfCompressedMetrics) <> 0u then
                let count = readU16 big data (off + 4)
                let metricsStart = off + 6
                if count > (data.Length - metricsStart) / 5 then
                    invalidArg "data" "Truncated compressed PCF metrics."
                Array.init count (fun i ->
                    let p = metricsStart + i * 5
                    let b j = int data.[p + j] - 0x80
                    { LeftSideBearing = b 0
                      RightSideBearing = b 1
                      CharacterWidth = b 2
                      Ascent = b 3
                      Descent = b 4
                      Attributes = 0 })
            else
                if off > data.Length - 8 then
                    [||]
                else
                    let count = int (readU32 big data (off + 4))
                    let metricsStart = off + 8
                    if count < 0 || count > (data.Length - metricsStart) / 12 then
                        invalidArg "data" "Invalid PCF metrics count."
                    Array.init count (fun i ->
                        let p = metricsStart + i * 12
                        { LeftSideBearing = readI16 big data p
                          RightSideBearing = readI16 big data (p + 2)
                          CharacterWidth = readI16 big data (p + 4)
                          Ascent = readI16 big data (p + 6)
                          Descent = readI16 big data (p + 8)
                          Attributes = readU16 big data (p + 10) })

    let private paddedRowBytes width glyphPadBytes =
        let bits = max 0 width
        ((bits + glyphPadBytes * 8 - 1) / (glyphPadBytes * 8)) * glyphPadBytes

    let private parseBitmaps (data: byte[]) (entry: TableEntry) (metrics: GlyphMetric[]) =
        let off = entry.Offset
        if off < 0 || off > data.Length - 8 then
            0, (fun _ -> None)
        else
            let format = readU32LE data off
            let big = isBigEndian format
            let msbBits = isMsbBitOrder format
            let glyphPadBytes = 1 <<< int (format &&& 0x3u)
            let count = int (readU32 big data (off + 4))
            let offsetsStart = off + 8
            let sizesStart = offsetsStart + count * 4
            let bitmapStart = sizesStart + 16

            if count < 0 || count > (data.Length - offsetsStart - 16) / 4 || sizesStart > data.Length - 16 then
                0, (fun _ -> None)
            else
                let sizeIndex = int (format &&& 0x3u)
                let bitmapSize = int (readU32 big data (sizesStart + sizeIndex * 4))
                let bitmapLimit = bitmapStart + min (data.Length - bitmapStart) (max 0 bitmapSize)

                let readGlyph i =
                    if i < 0 || i >= count || i >= metrics.Length then
                        None
                    else
                        let m = metrics.[i]
                        let w = max 0 (m.RightSideBearing - m.LeftSideBearing)
                        let h = max 0 (m.Ascent + m.Descent)
                        let rowBytes = paddedRowBytes w glyphPadBytes
                        let src = bitmapStart + int (readU32 big data (offsetsStart + i * 4))

                        if w = 0 || h = 0 then
                            Some {
                                Alpha = [||]
                                W = 0
                                H = 0
                                BearingX = m.LeftSideBearing
                                BearingY = -m.Ascent
                                Advance = m.CharacterWidth
                                ByteSize = 0
                            }
                        elif rowBytes <= 0 || src < bitmapStart || h > (bitmapLimit - src) / rowBytes || w > System.Int32.MaxValue / h then
                            None
                        else
                            let alpha = Array.zeroCreate<byte> (w * h)
                            for y = 0 to h - 1 do
                                let row = src + y * rowBytes
                                for x = 0 to w - 1 do
                                    let b = int data.[row + x / 8]
                                    let bit =
                                        if msbBits then
                                            7 - (x &&& 7)
                                        else
                                            x &&& 7
                                    if ((b >>> bit) &&& 1) <> 0 then
                                        alpha.[y * w + x] <- 255uy

                            Some {
                                Alpha = alpha
                                W = w
                                H = h
                                BearingX = m.LeftSideBearing
                                BearingY = -m.Ascent
                                Advance = m.CharacterWidth
                                ByteSize = alpha.Length
                            }
                count, readGlyph

    let private parseEncoding (data: byte[]) (entry: TableEntry option) =
        let off = match entry with Some table -> table.Offset | None -> -1
        if off < 0 || off > data.Length - 14 then
            (fun _ -> None), None, 0, -1
        else
            let big = isBigEndian (readU32LE data off)
            let minCol = readU16 big data (off + 4)
            let maxCol = readU16 big data (off + 6)
            let minRow = readU16 big data (off + 8)
            let maxRow = readU16 big data (off + 10)
            let defaultChar = readU16 big data (off + 12)
            let cols = maxCol - minCol + 1
            let values = off + 14
            let linear = minRow = 0 && maxRow = 0
            let lookup cp =
                let row = if linear then 0 else cp >>> 8
                let col = if linear then cp else cp &&& 255
                if row < minRow || row > maxRow || col < minCol || col > maxCol then None
                else
                    let pos = values + 2 * ((row - minRow) * cols + col - minCol)
                    if pos > data.Length - 2 then None
                    else
                        let glyph = readU16 big data pos
                        if glyph = 0xffff then None else Some glyph
            if maxRow > 255 || (not linear && maxCol > 255) || cols <= 0 || maxRow < minRow then
                (fun _ -> None), None, 0, -1
            else
                lookup, lookup defaultChar, (minRow <<< 8) + minCol, (maxRow <<< 8) + maxCol

    // bdftopcf moves FONT_ASCENT and FONT_DESCENT into the accelerator table.
    // These are the line metrics, not the ink extents of the tallest accents.
    let private lineMetrics data entries =
        let table =
            match findTable pcfBdfAccelerators entries with
            | Some entry -> Some entry
            | None -> findTable pcfAccelerators entries
        match table with
        | Some entry when entry.Offset >= 0 && entry.Offset <= Array.length data - 20 ->
            let off = entry.Offset
            let big = isBigEndian (readU32LE data off)
            Some (int (readU32 big data (off + 12)), int (readU32 big data (off + 16)))
        | _ -> None

    let private tryNumber name (properties: Map<string, PropertyValue>) =
        match Map.tryFind name properties with
        | Some (PropertyNumber value) -> Some value
        | _ -> None

    let private tryString name (properties: Map<string, PropertyValue>) =
        match Map.tryFind name properties with
        | Some (PropertyString value) when not (String.IsNullOrEmpty value) -> Some value
        | _ -> None

    let load (data: byte[]) : Font =
        let entries = tables data

        let metrics =
            match findTable pcfMetrics entries with
            | Some entry -> parseMetrics data entry
            | None -> invalidArg "data" "PCF font has no metrics table."

        let glyphCount, readGlyph =
            match findTable pcfBitmaps entries with
            | Some entry -> parseBitmaps data entry metrics
            | None -> invalidArg "data" "PCF font has no bitmap table."

        let properties =
            match findTable pcfProperties entries with
            | Some entry -> parseProperties data entry
            | None -> Map.empty

        let lookup, defaultGlyph, first, last = parseEncoding data (findTable pcfEncodings entries)
#if !RBT
        let mutable encoding = Map.empty
        for codepoint = first to last do
            match lookup codepoint with
            | Some glyph -> encoding <- Map.add codepoint glyph encoding
            | None -> ()
#endif

        let mutable maxAscent = 0
        let mutable maxDescent = 0
        let mutable totalAdvance = 0
        let mutable advancing = 0
        for m in metrics do
            maxAscent <- max maxAscent m.Ascent
            maxDescent <- max maxDescent m.Descent
            if m.CharacterWidth > 0 then
                totalAdvance <- totalAdvance + m.CharacterWidth
                advancing <- advancing + 1

        let ascent, descent = lineMetrics data entries |> Option.defaultValue (maxAscent, maxDescent)
        let ascender = tryNumber "FONT_ASCENT" properties |> Option.defaultValue ascent
        let descender = tryNumber "FONT_DESCENT" properties |> Option.defaultValue descent
        let pixelSize =
            tryNumber "PIXEL_SIZE" properties
            |> Option.defaultWith (fun () -> max 1 (ascender + descender))
            |> max 1

        let defaultAdvance =
            if advancing = 0 then pixelSize
            else int (round (float totalAdvance / float advancing))

        { DefaultGlyph = defaultGlyph
#if RBT
          Metrics = metrics
          ReadGlyph = readGlyph
          Lookup = lookup
#else
          Glyphs = Array.init glyphCount readGlyph
          Encoding = encoding
#endif
          PixelSize = pixelSize
          Ascender = ascender
          Descender = descender
          DefaultAdvance = defaultAdvance
          Properties = properties
          Name = tryString "FONT" properties }

#if !FABLE_COMPILER && !RBT
    let loadFile (path: string) : Font =
        readPossiblyGzipFile path |> load
#endif

    let glyphIndex (font: Font) (codepoint: int) =
#if RBT
        font.Lookup codepoint
#else
        Map.tryFind codepoint font.Encoding
#endif

    let hasGlyph (font: Font) (codepoint: int) =
#if RBT
        Option.isSome (glyphIndex font codepoint)
#else
        Map.containsKey codepoint font.Encoding
#endif

    let glyphIndexOrDefault (font: Font) (codepoint: int) =
        match glyphIndex font codepoint with
        | Some glyph -> Some glyph
        | None -> font.DefaultGlyph

    let glyphBitmap (font: Font) (glyphId: int) =
#if RBT
        font.ReadGlyph glyphId
#else
        if glyphId >= 0 && glyphId < font.Glyphs.Length then
            font.Glyphs.[glyphId]
        else
            None
#endif

    let glyphAdvance (font: Font) (glyphId: int) =
#if RBT
        if glyphId < 0 || glyphId >= font.Metrics.Length then font.DefaultAdvance
        else font.Metrics.[glyphId].CharacterWidth
#else
        match glyphBitmap font glyphId with
        | Some glyph -> glyph.Advance
        | None -> font.DefaultAdvance
#endif
