module TextBench.GlGlyphChecks

open Rbt.Renderer

let private clear = Clear { R = 0uy; G = 0uy; B = 0uy; A = 0uy }

let private checkGamma font =
    // Exact byte samples isolate the transfer curve from font geometry.
    let mask : Raster.GlyphBitmap =
        { W = 3; H = 1; BearingX = 0; BearingY = 0; ByteSize = 3; Alpha = [|0uy;128uy;255uy|] }
    for color, mid in [Color.black, 91; Color.white, 188; { Color.white with A = 128uy }, 94] do
        let fb = Framebuffer.create 3 1 (Color.rgba 0uy 0uy 0uy 0uy)
        Raster.blitGlyphSolid fb mask 0 0 color
        let alpha i = int (Pixel.a fb.Px.Span.[i])
        if alpha 0 <> 0 || alpha 1 <> mid || alpha 2 <> int color.A then
            failwithf "Unexpected edge alpha for %A: %d, %d, %d" color (alpha 0) (alpha 1) (alpha 2)

    // Reuse a single mask at different luminances and opacities in one atlas.
    let runs = Text.layout font 16.0 "O"
    let colors = [Color.black; Color.white; Color.rgba 40uy 170uy 220uy 96uy; Color.rgba 255uy 255uy 255uy 128uy; Color.black]
    let draws = colors |> List.mapi (fun i c -> DrawGlyphs(vec2 4.25 (float (i*24+18)), runs, Solid c))
    let draw backend = Scene.render backend 24 (24 * colors.Length) (clear :: draws)
    let cpu, gl = draw (Raster.create ()), draw (GlBackend.create ())
    let mutable edges = 0
    for i = 0 to 24*24-1 do
        let alpha j = int (Pixel.a gl.Px.Span.[j*24*24+i])
        if alpha 1 > alpha 0 then edges <- edges + 1
        if alpha 0 <> alpha 4 || abs (2 * alpha 3 - alpha 1) > 1 then
            failwithf "GL coverage changed with cache reuse or opacity at %d" i
        for j = 0 to colors.Length-1 do
            let expected = int (Pixel.a cpu.Px.Span.[j*24*24+i])
            if abs (alpha j - expected) > 1 then failwithf "GL gamma mismatch at %d for %A" i colors.[j]
    if edges = 0 then failwith "No polarity-dependent glyph edges"
    printfn "PASS text gamma, opacity and mask reuse"

let private checkCoverage font =
    // One glyph per cell: shaping advances cannot move the origin off the
    // quarter-pixel grid. Use the CPU's four-sample outline path for transforms.
    let cell = 32
    let cases =
        [ for size in [12.25; 12.75; 0.75; 13.75; 16.25; 17.5; 19.0] do
              yield sprintf "%g px" size, size, None
          yield "rotation", 16.25, Some (0.8, 0.6, -0.6, 0.8)
          yield "skew", 13.75, Some (1.0, 0.25, 0.375, 1.0) ]
    let draws =
        cases |> List.mapi (fun i (_, size, transform) ->
            let x, y = 8.25, float (cell * i) + 21.5
            let glyph origin = DrawGlyphs(origin, Text.layout font size "H", Solid Color.white)
            match transform with
            | None -> glyph (vec2 x y)
            | Some (a, b, c, d) ->
                let m = { M11 = a; M12 = b; M21 = c; M22 = d; DX = x; DY = y }
                Group(m, 1.0, [glyph (vec2 0.0 0.0)]))
    let height = cell * cases.Length
    let cpu = Scene.render (Raster.create ()) cell height [clear; AntiAlias(4, draws)]
    let gl = Scene.render (GlBackend.create ()) cell height (clear :: draws)
    cases |> List.iteri (fun i (name, _, _) ->
        let mutable ink = 0
        for j = 0 to cell * cell - 1 do
            let k = i * cell * cell + j
            let expected = int (Pixel.a cpu.Px.Span.[k])
            let actual = int (Pixel.a gl.Px.Span.[k])
            ink <- ink + expected
            // The mask and the CPU blend can differ by one byte of rounding.
            if abs (actual - expected) > 1 then
                failwithf "GL glyph %s at (%d,%d): alpha %d, CPU %d" name (j % cell) (j / cell) actual expected
        if ink = 0 then failwithf "Empty CPU glyph for %s" name
        printfn "PASS GL glyph CPU coverage: %s" name)

let private checkAtlas font =
    let tint = { R = 213uy; G = 87uy; B = 41uy; A = 137uy }
    let probe = Text.layout font 40.0 "H"
    let drawProbe y = DrawGlyphs(vec2 8.25 y, probe, Solid tint)
    // Spaces move the rest of the run outside the probe column.
    let alphabet =
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789" +
        "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~ÀÁÂÃÄÅÆÇÈÉÊËÌÍÎÏÐÑÒÓÔÕÖØÙÚÛÜÝÞß"
    let longRun = Text.layout font 40.0 ("H        " + alphabet)
    let commands =
        [ yield clear
          yield drawProbe 40.5
          yield DrawGlyphs(vec2 8.25 88.5, longRun, Solid tint)
          // Bitmap entries are smaller and keyed by size as well as glyph.
          for size in [42.0 .. 47.0] do
              yield DrawGlyphs(vec2 0.0 200.0, Text.layout font size alphabet, Solid Color.white)
          yield drawProbe 136.5 ]
    let fb = Scene.render (GlBackend.create ()) 64 208 commands
    let mutable maxAlpha = 0
    for i = 0 to 48 * fb.W - 1 do
        let before = fb.Px.Span.[i]
        let during = fb.Px.Span.[i + 48 * fb.W]
        let after = fb.Px.Span.[i + 96 * fb.W]
        if before <> during || before <> after then
            failwithf "Glyph changed after atlas growth at (%d,%d)" (i % fb.W) (i / fb.W)
        // On transparent black each channel is straight tint times the
        // observed alpha, independently of how the shader obtains coverage.
        let a = int (Pixel.a before)
        maxAlpha <- max maxAlpha a
        let wrong (channel: byte) (value: byte) = abs (int value - (int channel * a + 127) / 255) > 1
        if wrong tint.R (Pixel.r before) || wrong tint.G (Pixel.g before) || wrong tint.B (Pixel.b before) then
            failwithf "Incorrect premultiplied color at (%d,%d): %08x" (i % fb.W) (i / fb.W) before
    if maxAlpha <> int tint.A then failwithf "Glyph peak alpha %d, expected %d" maxAlpha tint.A
    printfn "PASS GL glyph atlas growth, reuse and translucent color"

let private checkWeight () =
    // A rectangular ring tests outer strokes and counters independently of font data.
    let ring =
        [ [0.,0.; 8.,0.; 8.,10.; 0.,10.; 0.,0.; 0.,0.]
          [2.,2.; 2.,8.; 6.,8.; 6.,2.; 2.,2.] ]
    for size, factor in [5.,0.; 6.,1.; 14.,1.; 16.,0.8; 19.,0.5; 24.,0.; 28.,0.; 48.,0.] do
        for reverse in [false; true] do
            let input = if reverse then List.map List.rev ring else ring
            let result = Raster.darkenGlyph size input
            let check points x y =
                let left = List.minBy fst points |> fst
                let top = List.minBy snd points |> snd
                if abs (left-x) > 1e-9 || abs (top-y) > 1e-9 then
                    failwithf "Unexpected outline at %g ppem: %g,%g" size left top
            check result.[0] (-0.0375 * factor) (-0.025 * factor)
            check result.[1] (2. + 0.0375 * factor) (2. + 0.025 * factor)
    printfn "PASS stem weight, taper, reversed contours and counters"

let private checkLarge font =
    for size in [49.; 80.; 128.; 129.; 192.] do
        let cmds = [clear; DrawGlyphs(vec2 2.25 154.5, Text.layout font size "O", Solid Color.white)]
        let draw backend = Scene.render backend 176 176 cmds
        let cpu, gl = draw (Raster.create ()), draw (GlBackend.create ())
        let mutable partial = 0
        for i = 0 to gl.Px.Length - 1 do
            let a = int (Pixel.a gl.Px.Span.[i])
            if a > 0 && a < 255 then partial <- partial + 1
            if abs (a - int (Pixel.a cpu.Px.Span.[i])) > 1 then
                failwithf "Large GL glyph differs from CPU at %g px, pixel %d" size i
        if partial = 0 then failwithf "Missing AA at %g px" size
        printfn "PASS large GL glyph coverage: %g px" size

let run (font: Text.FontData) =
    checkWeight ()
    checkGamma font
    checkCoverage font
    checkAtlas font
    checkLarge font
