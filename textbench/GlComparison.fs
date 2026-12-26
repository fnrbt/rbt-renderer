module TextBench.GlComparison

open System.IO
open System.Runtime.InteropServices
open Rbt.Renderer
open SkiaSharp

// Use the GL mask's quarter-pixel origins for both controls. Full reproduces
// the earlier 16–28 px taper; the middle sample comes from production GL.
let private controls plain full paint (origin: Vec2) (run: Text.GlyphRun) =
    let snap x = floor (x * 4.0) * 0.25
    let scale = run.FontSize / Text.unitsPerEm run.Font
    let strength = if run.FontSize < 6.0 then 0.0 else max 0.0 (min 1.0 ((28.0-run.FontSize)/12.0))
    for g in run.Glyphs do
        let x, y = snap (float origin.X + g.X), snap (float origin.Y + g.Y)
        let contours =
            Text.glyphOutline run.Font g.GlyphId
            |> List.map (Text.translatePathSeg x y scale)
            |> Raster.flattenPath
        Raster.fillGlyphAA plain contours paint 4
        Raster.fillGlyphAA full (Raster.expandGlyph strength contours) paint 4

let run (fontPath: string) (font: Text.FontData) (outDir: string) =
    let sample = "Read me: AV fi 0123 @"
    let sizes = [|10; 12; 14; 16; 18; 22; 24; 28|]
    let names = [|"Zero"; "Half GL"; "Full"; "Skia"; "Half CPU"|]
    use face = SKTypeface.FromFile(fontPath)
    use label = new SKFont(face, 12.0f)
    use paint = new SKPaint(IsAntialias = true)
    let cpu, bitmap = Raster.create (), GlBackend.create ()
    for dpr in [1.0; 1.25; 1.5; 2.0] do
        let w = 24 + int (ceil (Text.measureWidth font (28.0*dpr) sample))
        let gutter, header = 104, 32
        let mutable height = 0
        let rows =
            sizes |> Array.map (fun size ->
                let ppem = float size * dpr
                let top, h = height, max 20 (int (ceil (1.45*ppem)) + 4)
                height <- height + h
                let origin = vec2 8.25 (float (top + h) - ceil (0.32*ppem) - 2.0)
                size, ppem, top, h, origin, Text.layout font ppem sample)
        let col = gutter + w
        use sheet = new SKBitmap(2*col, header + height*names.Length, SKColorType.Rgba8888, SKAlphaType.Opaque)
        use canvas = new SKCanvas(sheet)
        canvas.Clear(SKColors.White)
        paint.Color <- SKColors.Black
        canvas.DrawRect(float32 col, 0.0f, float32 col, float32 sheet.Height, paint)
        for side = 0 to 1 do
            let dark = side = 1
            let ink = if dark then SKColors.White else SKColors.Black
            let x = side*col
            paint.Color <- ink
            canvas.DrawText(sprintf "%s   /   DPR %g" (Path.GetFileName fontPath) dpr,
                            float32 (x+8), 21.0f, SKTextAlign.Left, label, paint)
            let bg, fg = if dark then Color.black, Color.white else Color.white, Color.black
            let commands =
                [ Clear bg
                  for _, _, _, _, origin, runs in rows do DrawGlyphs(origin, runs, Solid fg) ]
            let render backend = Scene.render backend w height commands
            let plain, full = Framebuffer.create w height bg, Framebuffer.create w height bg
            for _, _, _, _, origin, runs in rows do
                for run in runs do controls plain full (Solid fg) origin run
            let sources = [|plain; render bitmap; full; render cpu|]
            for size, ppem, top, h, origin, runs in rows do
                for k = 0 to names.Length-1 do
                    let y = header + top*names.Length + k*h
                    paint.Color <- if dark then SKColors.LightGray else SKColors.DimGray
                    canvas.DrawText(sprintf "%d  %s" size names.[k], float32 (x+6), float32 (y+h/2+4), SKTextAlign.Left, label, paint)
                    if k = 3 then
                        // Don't let Skia shape or advance the sample a second time.
                        use skFont = new SKFont(face, float32 ppem, Subpixel = true)
                        use builder = new SKTextBlobBuilder()
                        for run in runs do
                            let buf = builder.AllocatePositionedRun(skFont, run.Glyphs.Length)
                            let ids = buf.Glyphs
                            let positions = buf.Positions
                            for i = 0 to run.Glyphs.Length-1 do
                                let g = run.Glyphs.[i]
                                ids.[i] <- uint16 g.GlyphId
                                positions.[i] <- SKPoint(float32 g.X, float32 g.Y)
                        use blob = builder.Build()
                        paint.Color <- ink
                        canvas.DrawText(blob, float32 (x+gutter) + float32 origin.X, float32 (y-top) + float32 origin.Y, paint)
                    else
                        let source = sources.[if k < 3 then k else k-1]
                        let dst = MemoryMarshal.Cast<byte,uint32>(sheet.GetPixelSpan())
                        let src = source.Px.Span
                        for j = 0 to h-1 do
                            let offset = (y+j)*sheet.Width + x+gutter
                            for u = 0 to w-1 do
                                let i = (top+j)*w + u
                                dst.[offset+u] <- src.[i]
        let path = Path.Combine(outDir, sprintf "gl-comparison-dpr-%d.png" (int (100.0*dpr)))
        use png = sheet.Encode(SKEncodedImageFormat.Png, 100)
        use output = File.Create(path)
        png.SaveTo(output)
        printfn "Wrote %s" path
