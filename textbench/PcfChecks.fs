module TextBench.PcfChecks

open Rbt.Renderer

// Exercise the same embedded bytes, public renderer APIs and signed baseline
// offsets under dotnet and `rbtc --define RBT --run --entry checkFont`.
let private ink (bitmap: Text.BitmapGlyph) =
    let mutable count = 0
    for a in bitmap.Alpha do
        if a = 255uy then count <- count + 1
    count

let private checkMask (font: Text.FontData) width pixels =
    match font.Face with
#if !RBT
    | Text.OutlineFace _ -> false
#endif
    | Text.BitmapFace pcf ->
        match Pcf.glyphIndex pcf (int 'A') with
        | None -> false
        | Some glyph ->
            match Text.tryGlyphBitmap font glyph 16, Text.tryGlyphBitmap font glyph 32 with
            | Some bmp, Some large ->
                bmp.W = width && bmp.H = 12 && bmp.BearingY = -12 && ink bmp = pixels
                && large.W = width * 2 && large.H = 24 && large.BearingY = -24
                && ink large = pixels * 4
            | _ -> false

let private verifyStrikes regular bold =
    if Text.fontId regular = Text.fontId bold then -1
    elif Text.unitsPerEm regular <> 16.0 || Text.ascender regular 16.0 <> 18.0
         || Text.descender regular 16.0 <> -5.0 || Text.winLineHeight regular 8.0 <> 11.5 then -2
    elif not (Text.hasGlyph regular 0x0416 && Text.hasGlyph bold 0x2026) then -3
    elif not (checkMask regular 10 37) then -4
    elif not (checkMask bold 11 61) then -5
    else 1

let checkStrike () = verifyStrikes (NotoSans.regular ()) (NotoSans.bold ())

let checkFont () =
    let regular = NotoSans.regular ()
    let bold = NotoSans.bold ()
    let status = verifyStrikes regular bold
    if status <> 1 then status
    else
        // Width depends on the weight and the per-glyph pixel grid, not an average.
        if Text.measureWidth regular 16.0 "Wi…" <> 32.0 || Text.measureWidth bold 16.0 "Wi…" <> 34.0 then -6
        elif Text.measureWidthWithFallback [regular; bold] 8.0 "Wi…" <> 17.0 then -7
        else
            match Text.layout regular 16.0 "Wi\U0001F600" with
            | [run] when run.Glyphs.Length = 3 && run.Glyphs.[1].X = 15.0
                         && run.Glyphs.[2].X = 19.0 && run.Glyphs.[2].XAdv = 16.0 -> 1
            | _ -> -8
