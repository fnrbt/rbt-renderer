namespace Rbt.Renderer

open System
open System.Collections.Generic
#if !FABLE_COMPILER && !RBT
open System.IO
open System.Runtime.CompilerServices
#endif

module Text =

    // ── Types ──

#if !RBT
    type OutlineFontData = {
        OtFont: Rbt.OpenType.Font.Font
        ShFont: Rbt.Shaper.Shaper.ParsedFont
        TextFont: global.Rbt.Text.Engine.TextFont
    }
#endif

#if RBT
    /// On-demand outline rasterizer supplied by the OS font capability host.
    /// Avoids nearest-neighbor bitmap scaling across UI sizes (Wisp/wm2).
    type ScalableFont = {
        Lookup: int -> int option
        DefaultGlyph: int option
        Rasterize: int -> int -> Pcf.GlyphBitmap option
        Advance: int -> float -> float
        Ascender: float -> float
        Descender: float -> float   // positive baseline-to-bottom distance
        LineHeight: float -> float
        UnitsPerEm: float
    }
#endif

    type FontFace =
#if !RBT
        | OutlineFace of OutlineFontData
#else
        | ScalableFace of ScalableFont
#endif
        | BitmapFace of Pcf.Font

    type FontData = {
#if !RBT
        // Kept for existing callers that inspect Rbt.OpenType data directly.
        // Bitmap fonts have these as default/null values; use helpers below in renderer code.
        OtFont: Rbt.OpenType.Font.Font
        ShFont: Rbt.Shaper.Shaper.ParsedFont
#endif
        Face: FontFace
        Id: int
    }

    type PositionedGlyph = {
        GlyphId: int
        X: float
        Y: float
        XAdv: float
    }

    type GlyphRun = {
        Font: FontData
        FontSize: float
        Glyphs: PositionedGlyph[]
#if !RBT
        Direction: Rbt.Shaper.Shaper.TextDirection
#endif
    }

    type BitmapGlyph = {
        Alpha: byte[]
        W: int
        H: int
        BearingX: int
        BearingY: int
        ByteSize: int
    }

    // ── Font loading + cache ──

    let mutable private nextFontId = 1
#if !RBT
    let private fontCache = Dictionary<int, FontData>()
    // Font loading happens concurrently (e.g. several @font-face downloads register
    // in parallel Tasks). fontCache/nextFontId/the text-engine registry are not
    // thread-safe, so serialize every loader body through this lock (Monitor is
    // re-entrant, so loaders that delegate to other loaders are fine).
    let private loadLock = obj()
#endif

    let private allocFontId () =
        let id = nextFontId
        nextFontId <- nextFontId + 1
        id

#if !RBT
    let private makeOutlineFont (otFont: Rbt.OpenType.Font.Font) (shFont: Rbt.Shaper.Shaper.ParsedFont) =
        { OtFont = otFont
          ShFont = shFont
          Face = OutlineFace { OtFont = otFont; ShFont = shFont; TextFont = global.Rbt.Text.Engine.createFont shFont }
          Id = allocFontId () }

#endif

    let private makeBitmapFont (pcfFont: Pcf.Font) =
        { Face = BitmapFace pcfFont
#if !RBT
          OtFont = Unchecked.defaultof<Rbt.OpenType.Font.Font>
          ShFont = Unchecked.defaultof<Rbt.Shaper.Shaper.ParsedFont>
#endif
          Id = allocFontId () }

#if RBT
    // The resource owner loads each face once and shares the FontData. No
    // ambient filesystem, global byte-identity cache or monitor is required.
    let loadPcf (data: byte[]) : FontData = makeBitmapFont (Pcf.load data)
#else
    let private cacheKey tag (data: byte[]) =
#if FABLE_COMPILER
        (tag * 31) ^^^ LanguagePrimitives.PhysicalHash data
#else
        // data.GetHashCode() is reference-based on byte[] (both net10.0 and netstandard2.0),
        // which is the intended identity-cache semantics here.
        (tag * 31) ^^^ data.GetHashCode()
#endif

    let loadFont (data: byte[]) : FontData =
      lock loadLock (fun () ->
        let hash = cacheKey 0x4f54544f data
        match fontCache.TryGetValue(hash) with
        | true, cached -> cached
        | _ ->
            // Unwrap WOFF/WOFF2 to raw sfnt once, then feed BOTH parsers the
            // decompressed bytes. Rbt.OpenType.Font.load unwraps internally, but
            // Rbt.Shaper.parseFont does not — handing it wrapped WOFF made it read the
            // WOFF header as a table directory and throw KeyNotFoundException on
            // tables.["head"]. Most modern web fonts ship only woff/woff2.
            let sfnt =
                if Rbt.OpenType.Woff.isWoff data then Rbt.OpenType.Woff.decodeWoff data
                elif Rbt.OpenType.Woff.isWoff2 data then Rbt.OpenType.Woff.decodeWoff2 data
                else data
            let otFont = Rbt.OpenType.Font.load sfnt
            let shFont = Rbt.Shaper.Shaper.parseFont sfnt
            let fd = makeOutlineFont otFont shFont
            fontCache.[hash] <- fd
            fd)

    let loadPcf (data: byte[]) : FontData =
      lock loadLock (fun () ->
        let hash = cacheKey 0x504346 data
        match fontCache.TryGetValue(hash) with
        | true, cached -> cached
        | _ ->
            let fd = Pcf.load data |> makeBitmapFont
            fontCache.[hash] <- fd
            fd)

#if !FABLE_COMPILER
    let loadPcfFile (path: string) : FontData =
        Pcf.loadFile path |> makeBitmapFont

    let loadFontFile (path: string) : FontData =
        if path.EndsWith(".pcf", StringComparison.OrdinalIgnoreCase)
           || path.EndsWith(".pcf.gz", StringComparison.OrdinalIgnoreCase) then
            loadPcfFile path
        else
            let data = File.ReadAllBytes(path)
            if Pcf.isPcfData data then loadPcf data else loadFont data
#endif

    /// Load a raw CFF (Type1C) font program directly, bypassing Rbt.OpenType container parsing.
    /// glyphWidths: advance width per glyph in font units (1000 = full em for most CFF).
    /// ascender/descender: font metrics in font units. unitsPerEm: typically 1000 for CFF.
    let loadCff (cffData: byte[]) (glyphWidths: int[]) (ascender: int) (descender: int) (unitsPerEm: int) : FontData =
      lock loadLock (fun () ->
        let hash = cacheKey 0x434646 cffData
        match fontCache.TryGetValue(hash) with
        | true, cached -> cached
        | _ ->
            let cff = Rbt.OpenType.Cff.parseCff cffData 0
            let numGlyphs = cff.CharStrings.Length
            let hmtx =
                Array.init numGlyphs (fun i ->
                    let w = if i < glyphWidths.Length then glyphWidths.[i] else 0
                    { Rbt.OpenType.Tables.AdvanceWidth = uint16 (max 0 (min 65535 w))
                      Rbt.OpenType.Tables.LeftSideBearing = 0s })
            let otFont : Rbt.OpenType.Font.Font =
                { Data = cffData
                  Head = { UnitsPerEm = unitsPerEm; IndexToLocFormat = 0
                           XMin = 0s; YMin = int16 descender; XMax = int16 unitsPerEm; YMax = int16 ascender }
                  Maxp = { NumGlyphs = numGlyphs }
                  Hhea = { Ascender = int16 ascender; Descender = int16 descender; LineGap = 0s
                           NumberOfHMetrics = numGlyphs }
                  Hmtx = hmtx
                  Vhea = None; Vmtx = None; OS2 = None; Post = None; Names = [||]
                  CmapSubtable = Rbt.OpenType.Cmap.Unsupported -1; CmapFormat14 = None
                  Outlines = Rbt.OpenType.Font.CffOutlines cff
                  Kern = None; Colr = None; Cpal = None; Svg = None
                  Bitmaps = None; Gdef = None; Gsub = None; Gpos = None
                  Stat = None; Vorg = None; Variation = None }
            let shFont : Rbt.Shaper.Shaper.ParsedFont =
                { Data = cffData
                  Cmap = Rbt.Shaper.OpenType.Types.EmptyCmap
                  GlyphWidths = if glyphWidths.Length >= numGlyphs then glyphWidths
                                else Array.init numGlyphs (fun i -> if i < glyphWidths.Length then glyphWidths.[i] else 0)
                  UnitsPerEm = unitsPerEm
                  Ascender = ascender
                  Descender = descender
                  LineGap = 0
                  GSUB = lazy None; GPOS = lazy None; GDEF = lazy None }
            let fd = makeOutlineFont otFont shFont
            fontCache.[hash] <- fd
            fd)

    /// Load a raw Type 1 font program directly (from PDF FontFile stream).
    let loadType1 (data: byte[]) (length1: int) (length2: int) (glyphWidths: int[]) (ascender: int) (descender: int) (unitsPerEm: int) : FontData =
      lock loadLock (fun () ->
        let hash = cacheKey 0x5431 data
        match fontCache.TryGetValue(hash) with
        | true, cached -> cached
        | _ ->
            let t1 = Rbt.OpenType.Type1.parseType1 data length1 length2
            let numGlyphs = t1.CharStrings.Length
            let hmtx =
                Array.init numGlyphs (fun i ->
                    let w = if i < glyphWidths.Length then glyphWidths.[i] else 0
                    { Rbt.OpenType.Tables.AdvanceWidth = uint16 (max 0 (min 65535 w))
                      Rbt.OpenType.Tables.LeftSideBearing = 0s })
            let otFont : Rbt.OpenType.Font.Font =
                { Data = data
                  Head = { UnitsPerEm = unitsPerEm; IndexToLocFormat = 0
                           XMin = 0s; YMin = int16 descender; XMax = int16 unitsPerEm; YMax = int16 ascender }
                  Maxp = { NumGlyphs = numGlyphs }
                  Hhea = { Ascender = int16 ascender; Descender = int16 descender; LineGap = 0s
                           NumberOfHMetrics = numGlyphs }
                  Hmtx = hmtx
                  Vhea = None; Vmtx = None; OS2 = None; Post = None; Names = [||]
                  CmapSubtable = Rbt.OpenType.Cmap.Unsupported -1; CmapFormat14 = None
                  Outlines = Rbt.OpenType.Font.Type1Outlines t1
                  Kern = None; Colr = None; Cpal = None; Svg = None
                  Bitmaps = None; Gdef = None; Gsub = None; Gpos = None
                  Stat = None; Vorg = None; Variation = None }
            let shFont : Rbt.Shaper.Shaper.ParsedFont =
                { Data = data
                  Cmap = Rbt.Shaper.OpenType.Types.EmptyCmap
                  GlyphWidths = if glyphWidths.Length >= numGlyphs then glyphWidths
                                else Array.init numGlyphs (fun i -> if i < glyphWidths.Length then glyphWidths.[i] else 0)
                  UnitsPerEm = unitsPerEm
                  Ascender = ascender; Descender = descender
                  LineGap = 0
                  GSUB = lazy None; GPOS = lazy None; GDEF = lazy None }
            let fd = makeOutlineFont otFont shFont
            fontCache.[hash] <- fd
            fd)

#endif

    let fontId (font: FontData) =
        font.Id

#if !RBT
    let tryOpenTypeFont (font: FontData) =
        match font.Face with
        | OutlineFace outline -> Some outline.OtFont
        | BitmapFace _ -> None

    let hasOutlines (font: FontData) =
        match font.Face with
        | OutlineFace _ -> true
        | BitmapFace _ -> false

    let isBitmapFont (font: FontData) =
        match font.Face with
        | BitmapFace _ -> true
        | OutlineFace _ -> false

    let tryFontBBox (font: FontData) : struct (int * int * int * int) option =
        match font.Face with
        | OutlineFace outline ->
            let h = outline.OtFont.Head
            let xMin, yMin, xMax, yMax = int h.XMin, int h.YMin, int h.XMax, int h.YMax
            if h.UnitsPerEm > 0 && xMax > xMin && yMax > yMin then
                Some (struct (xMin, yMin, xMax, yMax))
            else
                None
        | BitmapFace _ -> None

    let tryFontBBoxV (font: FontData) : struct (int * int * int * int) voption =
        match font.Face with
        | OutlineFace outline ->
            let h = outline.OtFont.Head
            let xMin, yMin, xMax, yMax = int h.XMin, int h.YMin, int h.XMax, int h.YMax
            if h.UnitsPerEm > 0 && xMax > xMin && yMax > yMin then
                ValueSome (struct (xMin, yMin, xMax, yMax))
            else
                ValueNone
        | BitmapFace _ -> ValueNone

    // ── Outline conversion + cache ──

#if FABLE_COMPILER
    let private outlineCache = Dictionary<int * int, PathSeg list>()
#else
    // Concurrent: the compositor renders on the event-loop thread while the
    // test-control / screenshot path can render on its own thread; a plain
    // Dictionary corrupts under that concurrent read+insert.
    let private outlineCache = System.Collections.Concurrent.ConcurrentDictionary<struct (int * int), PathSeg list>()
#endif

    /// Convert Rbt.OpenType PathCmd[] to renderer PathSeg list at normalized scale (font units).
    let glyphOutline (font: FontData) (glyphId: int) : PathSeg list =
        match font.Face with
        | BitmapFace _ -> []
        | OutlineFace outline ->
#if FABLE_COMPILER
            let key = (font.Id, glyphId)
#else
            let key = struct (font.Id, glyphId)
#endif
            match outlineCache.TryGetValue(key) with
            | true, cached -> cached
            | _ ->
                let cmds = Rbt.OpenType.Font.outline outline.OtFont glyphId
                let segs =
                    [ for cmd in cmds do
                        match cmd with
                        | Rbt.OpenType.Outline.MoveTo (x, y) ->
                            yield MoveTo (vec2 x (-y))
                        | Rbt.OpenType.Outline.LineTo (x, y) ->
                            yield LineTo (vec2 x (-y))
                        | Rbt.OpenType.Outline.QuadTo (cx, cy, x, y) ->
                            yield QuadTo (vec2 cx (-cy), vec2 x (-y))
                        | Rbt.OpenType.Outline.CubicTo (cx1, cy1, cx2, cy2, x, y) ->
                            yield CubicTo (vec2 cx1 (-cy1), vec2 cx2 (-cy2), vec2 x (-y))
                        | Rbt.OpenType.Outline.Close ->
                            yield Close ]
                outlineCache.[key] <- segs
                segs

    /// Translate and scale a PathSeg.
    let translatePathSeg (tx: float) (ty: float) (s: float) (seg: PathSeg) : PathSeg =
        let tr (v: Vec2) = vec2 (float v.X * s + tx) (float v.Y * s + ty)
        match seg with
        | MoveTo p -> MoveTo (tr p)
        | LineTo p -> LineTo (tr p)
        | QuadTo (cp, pt) -> QuadTo (tr cp, tr pt)
        | CubicTo (cp1, cp2, pt) -> CubicTo (tr cp1, tr cp2, tr pt)
        | ArcTo (rx, ry, rot, la, sw, pt) -> ArcTo (rx * s, ry * s, rot, la, sw, tr pt)
        | Close -> Close

#endif

    // ── Bitmap glyphs ──

    let private scaleBitmapGlyph sourcePpem targetPpem (glyph: Pcf.GlyphBitmap) =
        let sourcePpem = max 1 sourcePpem
        let targetPpem = max 1 targetPpem
        let scale = float targetPpem / float sourcePpem

        if glyph.W = 0 || glyph.H = 0 then
            { Alpha = [||]
              W = 0
              H = 0
              BearingX = int (round (float glyph.BearingX * scale))
              BearingY = int (round (float glyph.BearingY * scale))
              ByteSize = 0 }
        elif sourcePpem = targetPpem then
#if RBT
            // Native compositing treats the shared strike as read-only.
            { Alpha = glyph.Alpha
#else
            { Alpha = Array.copy glyph.Alpha
#endif
              W = glyph.W
              H = glyph.H
              BearingX = glyph.BearingX
              BearingY = glyph.BearingY
              ByteSize = glyph.Alpha.Length }
        else
            let w = max 1 (int (round (float glyph.W * scale)))
            let h = max 1 (int (round (float glyph.H * scale)))
            let alpha = Array.zeroCreate<byte> (w * h)
            for y = 0 to h - 1 do
                let sy = min (glyph.H - 1) (int (floor (float y / scale)))
                for x = 0 to w - 1 do
                    let sx = min (glyph.W - 1) (int (floor (float x / scale)))
                    alpha.[y * w + x] <- glyph.Alpha.[sy * glyph.W + sx]

            { Alpha = alpha
              W = w
              H = h
              BearingX = int (round (float glyph.BearingX * scale))
              BearingY = int (round (float glyph.BearingY * scale))
              ByteSize = alpha.Length }

    let tryGlyphBitmap (font: FontData) (glyphId: int) (ppem: int) =
        match font.Face with
#if !RBT
        | OutlineFace _ -> None
#else
        | ScalableFace sf ->
            sf.Rasterize glyphId ppem
            |> Option.map (fun g ->
                { Alpha = g.Alpha
                  W = g.W
                  H = g.H
                  BearingX = g.BearingX
                  BearingY = g.BearingY
                  ByteSize = g.ByteSize })
#endif
        | BitmapFace pcfFont ->
            Pcf.glyphBitmap pcfFont glyphId
            |> Option.map (scaleBitmapGlyph pcfFont.PixelSize ppem)

    // ── Metrics helpers ──

    let unitsPerEm (font: FontData) : float =
        match font.Face with
#if !RBT
        | OutlineFace outline -> global.Rbt.Text.Engine.unitsPerEm outline.TextFont
#else
        | ScalableFace sf -> sf.UnitsPerEm
#endif
        | BitmapFace pcfFont -> float pcfFont.PixelSize

    let ascender (font: FontData) (fontSize: float) : float =
        match font.Face with
#if !RBT
        | OutlineFace outline -> global.Rbt.Text.Engine.ascender outline.TextFont fontSize
#else
        | ScalableFace sf -> sf.Ascender fontSize
#endif
        | BitmapFace pcfFont -> float pcfFont.Ascender * fontSize / unitsPerEm font

    let descender (font: FontData) (fontSize: float) : float =
        match font.Face with
#if !RBT
        | OutlineFace outline -> global.Rbt.Text.Engine.descender outline.TextFont fontSize
#else
        | ScalableFace sf -> -(sf.Descender fontSize)
#endif
        | BitmapFace pcfFont -> -float pcfFont.Descender * fontSize / unitsPerEm font

    let lineHeight (font: FontData) (fontSize: float) : float =
        match font.Face with
#if !RBT
        | OutlineFace outline -> global.Rbt.Text.Engine.lineHeight outline.TextFont fontSize
#else
        | ScalableFace sf -> sf.LineHeight fontSize
#endif
        | BitmapFace pcfFont ->
            float (pcfFont.Ascender + pcfFont.Descender) * fontSize / unitsPerEm font

#if !RBT
    /// Windows-style ascent in screen pixels — uses OS/2 winAscent if
    /// available, falling back to hhea ascender + lineGap. Excel, Word, GDI
    /// and most native Win32 text apps anchor their box layout on these:
    /// `winAscent + winDescent` is the row height a single line "wants",
    /// and a line's baseline sits `winAscent` below its em-top. The hhea
    /// metrics are typographic ascender/descender (cap+accent height for
    /// nice line stacking) — they're smaller and would clip diacritics in
    /// fixed-height cells. OS/2 sFsSelection bit 7 (USE_TYPO_METRICS) opts
    /// fonts in to typo metrics; if set, we honor that instead.
    let private useTypoMetrics (font: FontData) =
        match font.Face with
        | OutlineFace outline ->
            match outline.OtFont.OS2 with
            | Some os2 -> (os2.FsSelection &&& 128us) <> 0us
            | None -> false
        | BitmapFace _ -> false
#endif

    let winAscent (font: FontData) (fontSize: float) : float =
        match font.Face with
        | BitmapFace _ -> ascender font fontSize
#if RBT
        | ScalableFace sf -> sf.Ascender fontSize
#else
        | OutlineFace outline ->
            match outline.OtFont.OS2 with
            | Some os2 when not (useTypoMetrics font) ->
                float os2.WinAscent * fontSize / unitsPerEm font
            | Some os2 ->
                // USE_TYPO_METRICS set -> typo ascender + half typo lineGap above baseline.
                (float os2.TypoAscender + float os2.TypoLineGap / 2.0) * fontSize / unitsPerEm font
            | None ->
                ascender font fontSize

#endif
    let winDescent (font: FontData) (fontSize: float) : float =
        // Positive number; baseline-to-em-bottom distance.
        match font.Face with
        | BitmapFace pcfFont -> float pcfFont.Descender * fontSize / unitsPerEm font
#if RBT
        | ScalableFace sf -> sf.Descender fontSize
#else
        | OutlineFace outline ->
            match outline.OtFont.OS2 with
            | Some os2 when not (useTypoMetrics font) ->
                float os2.WinDescent * fontSize / unitsPerEm font
            | Some os2 ->
                (float -os2.TypoDescender + float os2.TypoLineGap / 2.0) * fontSize / unitsPerEm font
            | None ->
                - (descender font fontSize)

#endif
    let winLineHeight (font: FontData) (fontSize: float) : float =
        winAscent font fontSize + winDescent font fontSize

    /// True iff the font maps `codepoint` to a real glyph.
    let hasGlyph (font: FontData) (codepoint: int) : bool =
        match font.Face with
#if !RBT
        | OutlineFace outline ->
            Rbt.Shaper.OpenType.Types.CmapLookup.lookup outline.ShFont.Cmap codepoint <> 0
#else
        | ScalableFace sf ->
            Option.isSome (sf.Lookup codepoint)
#endif
        | BitmapFace pcfFont ->
            Pcf.hasGlyph pcfFont codepoint

    // ── Layout engine ──

    let private bitmapGlyphId (pcfFont: Pcf.Font) cp =
        Pcf.glyphIndexOrDefault pcfFont cp |> Option.defaultValue 0

    let private bitmapAdvance pcfFont scale glyphId =
        float (Pcf.glyphAdvance pcfFont glyphId) * scale

#if !RBT
    let private layoutCache = Dictionary<struct (int * int64 * string), GlyphRun list>()
    let private layoutCacheMaxEntries = 1024

    let private runDirection (run: Rbt.Bidi.Types.DirectionalRun) =
        match run.RunDirection with
        | Rbt.Bidi.Types.LTR -> Rbt.Shaper.Shaper.LeftToRight
        | Rbt.Bidi.Types.RTL -> Rbt.Shaper.Shaper.RightToLeft

    let private layoutCodepoints (font: FontData) (fontSize: float) (codepoints: int[]) dir cursorX =
        match font.Face with
        | OutlineFace outline ->
            let scale = fontSize / unitsPerEm font
            let shaped = Rbt.Shaper.Shaper.shapeCodepoints outline.ShFont Rbt.Shaper.Shaper.ShaperConfig.defaults codepoints dir
            let glyphs =
                let mutable x = cursorX
                [| for sg in shaped.Glyphs do
                    let gx = x + float sg.XOffset * scale
                    let gy = float sg.YOffset * scale
                    let adv = float sg.XAdvance * scale
                    yield { GlyphId = sg.GlyphId; X = gx; Y = gy; XAdv = adv }
                    x <- x + adv |]
            let nextX = cursorX + float shaped.TotalXAdvance * scale
            { Font = font; FontSize = fontSize; Glyphs = glyphs; Direction = dir }, nextX
        | BitmapFace pcfFont ->
            let scale = fontSize / unitsPerEm font
            let mutable x = cursorX
            let glyphs =
                [| for cp in codepoints do
                    let glyphId = bitmapGlyphId pcfFont cp
                    let adv = bitmapAdvance pcfFont scale glyphId
                    yield { GlyphId = glyphId; X = x; Y = 0.0; XAdv = adv }
                    x <- x + adv |]
            { Font = font; FontSize = fontSize; Glyphs = glyphs; Direction = dir }, x

    let private prefersOutlineShaping codepoint =
        (codepoint >= 0x0590 && codepoint <= 0x08ff) || // Hebrew, Arabic, Syriac, Thaana, NKo
        (codepoint >= 0x0900 && codepoint <= 0x0dff) || // Indic scripts
        (codepoint >= 0x0e00 && codepoint <= 0x0eff) || // Thai, Lao
        (codepoint >= 0x0f00 && codepoint <= 0x0fff) || // Tibetan
        (codepoint >= 0x1000 && codepoint <= 0x109f) || // Myanmar
        (codepoint >= 0x1780 && codepoint <= 0x17ff) || // Khmer
        (codepoint >= 0xa800 && codepoint <= 0xa8ff) || // Syloti Nagri and related Indic blocks
        (codepoint >= 0xfb50 && codepoint <= 0xfdff) || // Arabic presentation forms
        (codepoint >= 0xfe70 && codepoint <= 0xfeff)

#endif

    let private chooseFallbackFont (fonts: FontData list) codepoint =
#if !RBT
        if prefersOutlineShaping codepoint then
            fonts
            |> List.tryFind (fun font -> hasOutlines font && hasGlyph font codepoint)
            |> Option.orElseWith (fun () -> fonts |> List.tryFind (fun font -> hasGlyph font codepoint))
            |> Option.defaultValue fonts.Head
        else
#endif
            fonts
            |> List.tryFind (fun font -> hasGlyph font codepoint)
            |> Option.defaultValue fonts.Head

#if RBT
    // PCF maps BMP codepoints. The embedded strikes are left-to-right;
    // consume a supplementary scalar as one missing glyph, not two UTF-16 units.
    let private scalarAt (text: string) i =
        let c = int text.[i]
        if c >= 0xd800 && c <= 0xdbff && i + 1 < text.Length then
            let low = int text.[i + 1]
            if low >= 0xdc00 && low <= 0xdfff then
                0x10000 + ((c - 0xd800) <<< 10) + low - 0xdc00
            else c
        else c

    // Width-only layout uses the same pen and fallback choices without
    // allocating glyph arrays (e.g. when Wisp measures candidate line breaks).
    let private walkBitmap (fonts: FontData list) size (text: string) emit =
        match fonts with
        | [] -> 0.0
        | first :: rest ->
            let mutable x = 0.0
            let mutable i = 0
            let mutable font = first
            let mutable scale = size / unitsPerEm first
            while i < text.Length do
                let cp = scalarAt text i
                i <- i + (if cp > 0xffff then 2 else 1)
                if not (List.isEmpty rest) then
                    let selected = chooseFallbackFont fonts cp
                    if selected.Id <> font.Id then
                        font <- selected
                        scale <- size / unitsPerEm font
                let struct (glyphId, advance) =
                    match font.Face with
                    | BitmapFace pcf ->
                        let gid = bitmapGlyphId pcf cp
                        struct (gid, Math.Round(bitmapAdvance pcf scale gid, MidpointRounding.AwayFromZero))
                    | ScalableFace sf ->
                        let gid =
                            match sf.Lookup cp with
                            | Some g -> g
                            | None -> Option.defaultValue 0 sf.DefaultGlyph
                        struct (gid, sf.Advance gid size)
                match emit with
                | None -> ()
                | Some draw -> draw font glyphId x advance
                x <- x + advance
            x

    let layoutWithFallback (fonts: FontData list) size text =
        match fonts with
        | [] -> []
        | first :: _ ->
            let mutable runs = []
            let mutable current = first
            let glyphs = ResizeArray<PositionedGlyph>()
            let flush () =
                if glyphs.Count > 0 then
                    runs <- { Font = current; FontSize = size; Glyphs = glyphs.ToArray() } :: runs
                    glyphs.Clear()
            let place font glyphId x advance =
                if font.Id <> current.Id then
                    flush ()
                    current <- font
                glyphs.Add { GlyphId = glyphId; X = x; Y = 0.0; XAdv = advance }
            walkBitmap fonts size text (Some place) |> ignore
            flush ()
            List.rev runs

    let layout font size text = layoutWithFallback [ font ] size text
    let measureWidthWithFallback fonts size text = walkBitmap fonts size text None
    let measureWidth font size text = walkBitmap [ font ] size text None
#else
    let private layoutRuns (fonts: FontData list) (fontSize: float) (text: string) : GlyphRun list =
        match fonts with
        | [] -> []
        | _ when String.IsNullOrEmpty text -> []
        | _ ->
            let paragraph = Rbt.Bidi.Algorithm.resolveParagraph text
            let mutable cursorX = 0.0
            let output = ResizeArray<GlyphRun>()

            for visualRun in paragraph.VisualRuns do
                let dir = runDirection visualRun
                let codepoints = ResizeArray<int>()
                let mutable currentFont : FontData option = None

                let flush () =
                    match currentFont with
                    | Some font when codepoints.Count > 0 ->
                        let run, nextX = layoutCodepoints font fontSize (codepoints.ToArray()) dir cursorX
                        cursorX <- nextX
                        output.Add run
                        codepoints.Clear()
                    | _ ->
                        codepoints.Clear()

                for ch in visualRun.Characters do
                    let font = chooseFallbackFont fonts ch.CodePoint
                    let sameFont =
                        match currentFont with
                        | Some current -> current.Id = font.Id
                        | None -> false

                    if not sameFont then
                        flush ()
                        currentFont <- Some font

                    codepoints.Add ch.CodePoint

                flush ()

            Seq.toList output

    // CAVEAT — this is an empirical match to OBSERVED Chrome output, NOT a prescribed
    // algorithm. No web/CSS standard mandates rounding glyph advances to whole pixels,
    // and modern browsers actually position text at SUBpixel offsets in many configs
    // (text-rendering, ClearType vs grayscale, and the platform rasterizer all matter).
    // Cross-browser/OS text measurement is genuinely inconsistent; there is no single
    // correct answer to reproduce. What we observed via Chrome canvas.measureText is
    // that monospace advances land on whole pixels (e.g. Lilex 0.6em = 9.12px @15.2 → 9).
    //
    // The underlying real mechanism is TrueType/Rbt.OpenType HINTING (grid-fitting): the
    // font's bytecode snaps glyph outlines — including advances — to the pixel grid at
    // the rasterized size. That is per-glyph and size-dependent, NOT a simple round().
    // We don't run a hinter, so we approximate it ONLY where the approximation holds:
    //   - Monospace: every glyph shares one advance, so hinting snaps them all to the
    //     same integer — indistinguishable from round(advance). We round, and it matches.
    //   - Proportional: per-glyph grid-fitting doesn't reduce to round(advance); naive
    //     rounding diverges and drifts the text, so we leave those advances fractional
    //     (closer to Chrome). We are declining to fake hinting where faking it is wrong.
    // Using raw fractional advances for mono made our text a touch wide and wrap one
    // word early vs Chrome; rounding fixes that while re-placing glyph origins on the
    // rounded pen and preserving each glyph's positioning offset.
    //
    // The pen is threaded GLOBALLY across runs: per-glyph fallback splits a word into
    // separate runs (e.g. Lilex latin + latin-ext for accented Polish letters), and the
    // inter-run cursor uses unrounded totals. Resetting the pen per run would make a
    // run that rounded up overlap the next — gluing an accented letter to the preceding
    // glyph. origPen tracks the true cumulative advance (matching that cursor) so each
    // run's origin re-bases onto the rounded pen.
    //
    // Monospace is detected from the font's glyph widths (one advance dominating ⇒
    // monospace), cached per font.
#if FABLE_COMPILER
    let private monoFontCache = Dictionary<int, bool>()
    let private isMonospaceFont (font: FontData) : bool =
        match monoFontCache.TryGetValue(font.Id) with
        | true, v -> v
        | _ ->
            let v =
                match font.Face with
                | OutlineFace o ->
                    let ws = o.ShFont.GlyphWidths |> Array.filter (fun w -> w > 0)
                    if ws.Length < 2 then false
                    else
                        let (_, topCount) = ws |> Array.countBy id |> Array.maxBy snd
                        float topCount / float ws.Length >= 0.9
                | BitmapFace _ -> true
            monoFontCache.[font.Id] <- v
            v
#else
    // Concurrent so the parallel render loop (one frame per thread) can populate it on a cold
    // cache without racing — the factory is pure, so an occasional duplicate computation under
    // contention is harmless (same value, stored once).
    let private monoFontCache = System.Collections.Concurrent.ConcurrentDictionary<int, bool>()
    let private isMonospaceFont (font: FontData) : bool =
        monoFontCache.GetOrAdd(font.Id, fun _ ->
            match font.Face with
            | OutlineFace o ->
                // Monospace if one advance dominates (a mono font + subset may have a
                // few odd-width glyphs, so allow ~10% exceptions rather than require all-equal).
                let ws = o.ShFont.GlyphWidths |> Array.filter (fun w -> w > 0)
                if ws.Length < 2 then false
                else
                    let (_, topCount) = ws |> Array.countBy id |> Array.maxBy snd
                    float topCount / float ws.Length >= 0.9
            | BitmapFace _ -> true)
#endif

    let private roundRunAdvances (runs: GlyphRun list) : GlyphRun list =
        let mutable origPen = 0.0
        let mutable newPen = 0.0
        runs |> List.map (fun run ->
            // Re-place glyph origins on the (threaded) pen; round advances for mono fonts.
            let isMono = isMonospaceFont run.Font
            let glyphs =
                run.Glyphs |> Array.map (fun g ->
                    let offset = g.X - origPen
                    let adv = if isMono then System.Math.Round(g.XAdv, System.MidpointRounding.AwayFromZero) else g.XAdv
                    let ng = { g with X = newPen + offset; XAdv = adv }
                    origPen <- origPen + g.XAdv
                    newPen <- newPen + adv
                    ng)
            { run with Glyphs = glyphs })

    let private layoutRunsRounded (fonts: FontData list) (fontSize: float) (text: string) : GlyphRun list =
        match fonts with
        | [] -> []
        | _ when String.IsNullOrEmpty text -> []
        | _ ->
            let paragraph = Rbt.Bidi.Algorithm.resolveParagraph text
            let mutable cursorX = 0.0
            let mutable origPen = 0.0
            let mutable newPen = 0.0
            let output = ResizeArray<GlyphRun>()

            for visualRun in paragraph.VisualRuns do
                let dir = runDirection visualRun
                let codepoints = ResizeArray<int>()
                let mutable currentFont : FontData option = None

                let flush () =
                    match currentFont with
                    | Some font when codepoints.Count > 0 ->
                        let cps = codepoints.ToArray()
                        let isMono = isMonospaceFont font
                        match font.Face with
                        | OutlineFace outline ->
                            let scale = fontSize / unitsPerEm font
                            let shaped = Rbt.Shaper.Shaper.shapeCodepoints outline.ShFont Rbt.Shaper.Shaper.ShaperConfig.defaults cps dir
                            let sgs = shaped.Glyphs
                            let glyphs = Array.zeroCreate<PositionedGlyph> sgs.Length
                            let mutable x = cursorX
                            for i = 0 to sgs.Length - 1 do
                                let sg = sgs.[i]
                                let gx = x + float sg.XOffset * scale
                                let gy = float sg.YOffset * scale
                                let adv = float sg.XAdvance * scale
                                let offset = gx - origPen
                                let rAdv = if isMono then System.Math.Round(adv, System.MidpointRounding.AwayFromZero) else adv
                                glyphs.[i] <- { GlyphId = sg.GlyphId; X = newPen + offset; Y = gy; XAdv = rAdv }
                                origPen <- origPen + adv
                                newPen <- newPen + rAdv
                                x <- x + adv
                            cursorX <- cursorX + float shaped.TotalXAdvance * scale
                            output.Add { Font = font; FontSize = fontSize; Glyphs = glyphs; Direction = dir }
                        | BitmapFace pcfFont ->
                            let scale = fontSize / unitsPerEm font
                            let glyphs = Array.zeroCreate<PositionedGlyph> cps.Length
                            let mutable x = cursorX
                            for i = 0 to cps.Length - 1 do
                                let glyphId = bitmapGlyphId pcfFont cps.[i]
                                let adv = bitmapAdvance pcfFont scale glyphId
                                let offset = x - origPen
                                let rAdv = if isMono then System.Math.Round(adv, System.MidpointRounding.AwayFromZero) else adv
                                glyphs.[i] <- { GlyphId = glyphId; X = newPen + offset; Y = 0.0; XAdv = rAdv }
                                origPen <- origPen + adv
                                newPen <- newPen + rAdv
                                x <- x + adv
                            cursorX <- x
                            output.Add { Font = font; FontSize = fontSize; Glyphs = glyphs; Direction = dir }
                        codepoints.Clear()
                    | _ ->
                        codepoints.Clear()

                for ch in visualRun.Characters do
                    let font = chooseFallbackFont fonts ch.CodePoint
                    let sameFont =
                        match currentFont with
                        | Some current -> current.Id = font.Id
                        | None -> false

                    if not sameFont then
                        flush ()
                        currentFont <- Some font

                    codepoints.Add ch.CodePoint

                flush ()

            Seq.toList output

    let layoutWithFallback (fonts: FontData list) (fontSize: float) (text: string) : GlyphRun list =
        layoutRunsRounded fonts fontSize text

    let layout (font: FontData) (fontSize: float) (text: string) : GlyphRun list =
        match font.Face with
        | OutlineFace outline ->
            let isMono = isMonospaceFont font
            let mutable origPen = 0.0
            let mutable newPen = 0.0
            global.Rbt.Text.Engine.layout outline.TextFont fontSize text
            |> List.map (fun run ->
                let src = run.Glyphs
                let glyphs = Array.zeroCreate<PositionedGlyph> src.Length
                for i = 0 to src.Length - 1 do
                    let g = src.[i]
                    let offset = g.X - origPen
                    let rAdv = if isMono then System.Math.Round(g.XAdv, System.MidpointRounding.AwayFromZero) else g.XAdv
                    glyphs.[i] <- { GlyphId = g.GlyphId; X = newPen + offset; Y = g.Y; XAdv = rAdv }
                    origPen <- origPen + g.XAdv
                    newPen <- newPen + rAdv
                { Font = font
                  FontSize = run.FontSize
                  Glyphs = glyphs
                  Direction = run.Direction })
        | BitmapFace _ ->
            let key = struct (font.Id, System.BitConverter.DoubleToInt64Bits fontSize, text)
            match layoutCache.TryGetValue(key) with
            | true, cached -> cached
            | _ ->
                if layoutCache.Count >= layoutCacheMaxEntries then layoutCache.Clear()
                let runs = layoutRunsRounded [ font ] fontSize text
                layoutCache.[key] <- runs
                runs

    let private hasHighCodepoint (text: string) : bool =
        let mutable i = 0
        let mutable found = false
        while not found && i < text.Length do
            if int text.[i] >= 0x0590 then found <- true
            i <- i + 1
        found

    let private sumRunAdvances (runs: GlyphRun list) : float =
        let mutable total = 0.0
        for r in runs do
            let gs = r.Glyphs
            for i = 0 to gs.Length - 1 do
                total <- total + gs.[i].XAdv
        total

    // Sum rounded advances so measurement matches the integer-pixel
    // grid the glyphs are actually painted on, without allocating PositionedGlyphs.
    let measureWidth (font: FontData) (fontSize: float) (text: string) : float =
        if String.IsNullOrEmpty text then 0.0
        else
            match font.Face with
            | OutlineFace outline ->
                let isMono = isMonospaceFont font
                let mutable total = 0.0
                for run in global.Rbt.Text.Engine.layout outline.TextFont fontSize text do
                    let src = run.Glyphs
                    for i = 0 to src.Length - 1 do
                        let adv = src.[i].XAdv
                        total <- total + (if isMono then System.Math.Round(adv, System.MidpointRounding.AwayFromZero) else adv)
                total
            | BitmapFace pcfFont ->
                let key = struct (font.Id, System.BitConverter.DoubleToInt64Bits fontSize, text)
                match layoutCache.TryGetValue(key) with
                | true, cached -> sumRunAdvances cached
                | _ ->
                    if not (hasHighCodepoint text) then
                        let scale = fontSize / unitsPerEm font
                        let mutable total = 0.0
                        let mutable i = 0
                        while i < text.Length do
                            let cp = int text.[i]
                            let gid = bitmapGlyphId pcfFont cp
                            total <- total + System.Math.Round(bitmapAdvance pcfFont scale gid, System.MidpointRounding.AwayFromZero)
                            i <- i + 1
                        total
                    else
                        sumRunAdvances (layout font fontSize text)

    let measureWidthWithFallback (fonts: FontData list) (fontSize: float) (text: string) : float =
        if String.IsNullOrEmpty text || List.isEmpty fonts then 0.0
        else
            match fonts with
            | [single] -> measureWidth single fontSize text
            | _ ->
                let paragraph = Rbt.Bidi.Algorithm.resolveParagraph text
                let mutable total = 0.0
                for visualRun in paragraph.VisualRuns do
                    let dir = runDirection visualRun
                    let codepoints = ResizeArray<int>()
                    let mutable currentFont : FontData option = None
                    let flush () =
                        match currentFont with
                        | Some font when codepoints.Count > 0 ->
                            let cps = codepoints.ToArray()
                            let isMono = isMonospaceFont font
                            let scale = fontSize / unitsPerEm font
                            match font.Face with
                            | OutlineFace outline ->
                                let shaped = Rbt.Shaper.Shaper.shapeCodepoints outline.ShFont Rbt.Shaper.Shaper.ShaperConfig.defaults cps dir
                                let sgs = shaped.Glyphs
                                for i = 0 to sgs.Length - 1 do
                                    let adv = float sgs.[i].XAdvance * scale
                                    total <- total + (if isMono then System.Math.Round(adv, System.MidpointRounding.AwayFromZero) else adv)
                            | BitmapFace pcfFont ->
                                for i = 0 to cps.Length - 1 do
                                    let gid = bitmapGlyphId pcfFont cps.[i]
                                    let adv = bitmapAdvance pcfFont scale gid
                                    total <- total + (if isMono then System.Math.Round(adv, System.MidpointRounding.AwayFromZero) else adv)
                            codepoints.Clear()
                        | _ ->
                            codepoints.Clear()
                    for ch in visualRun.Characters do
                        let font = chooseFallbackFont fonts ch.CodePoint
                        let sameFont =
                            match currentFont with
                            | Some current -> current.Id = font.Id
                            | None -> false
                        if not sameFont then
                            flush ()
                            currentFont <- Some font
                        codepoints.Add ch.CodePoint
                    flush ()
                total

    let clearCaches () =
        lock loadLock (fun () -> fontCache.Clear())
        outlineCache.Clear()
        monoFontCache.Clear()
        global.Rbt.Text.Engine.clearCaches()
#endif
