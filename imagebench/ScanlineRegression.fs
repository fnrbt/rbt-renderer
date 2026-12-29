module ScanlineRegression

open Rbt.Renderer

// Subdividing an edge without changing its geometry must not change coverage.
// A long contour also exercises the scanline traversal's asymptotic behavior.
let run () =
    let simple = [ [ (2.0, 2.0); (14.0, 2.0); (14.0, 14.0); (2.0, 14.0); (2.0, 2.0) ] ]
    let longContour =
        [ (2.0, 2.0) ] @ List.replicate 12000 (14.0, 2.0)
        @ [ (14.0, 14.0); (2.0, 14.0); (2.0, 2.0) ]
        |> List.singleton
    let gradient =
        LinearGradient (vec2 0.0 0.0, vec2 16.0 0.0,
                        [ { Offset = 0.0; StopColor = Color.black }
                          { Offset = 1.0; StopColor = Color.white } ], Pad)
    for rule in [ EvenOdd; NonZero ] do
        // A binary span includes both integer endpoints. At the shared
        // edge the two translucent spans blend twice, but a clip restoring
        // a layer must copy the once-painted pixel, not blend twice.
        let box l r = [ l,1.5; r,1.5; r,4.5; l,4.5; l,1.5 ]
        let contours = [box 1.25 4.; box 4. 6.]
        let tint = Color.rgba 80uy 96uy 128uy 100uy
        let src = Pixel.fromColorPremul tint
        let once = Pixel.blend src (Pixel.fromColorPremul Color.white)
        let filled = Framebuffer.create 8 6 Color.white
        Raster.scanlineFill filled contours tint rule
        if filled.Pixels.[12] <> Pixel.blend src once then
            failwithf "Shared binary span endpoint lost a blend: %A" rule
        let path =
            [ for pts in contours do
                yield MoveTo(vec2 (fst pts.Head) (snd pts.Head))
                for x,y in pts.Tail do yield LineTo(vec2 x y)
                yield Close ]
        let clipped = Framebuffer.create 8 6 Color.white
        Raster.dispatchWithTransform clipped Matrix3x2.identity (Clip(path, rule, [FillRect(rect 0. 0. 8. 6., tint)]))
        let binary = Raster.buildClipMask 8 6 contours rule
        for i = 0 to 47 do
            let x,y = i % 8, i / 8
            let inside = x >= 2 && x <= 6 && y >= 1 && y < 4
            if binary.[i] <> (if inside then 255uy else 0uy)
               || clipped.Pixels.[i] <> (if inside then once else Pixel.fromColorPremul Color.white) then
                failwithf "Binary clip at %d,%d rule=%A" x y rule
        let render paint contours =
            let fb = Framebuffer.create 16 16 (Color.rgba 0uy 0uy 0uy 0uy)
            Raster.scanlineFillPaintAA fb contours paint 4 rule
            fb.Px.ToArray()
        for paint in [ Solid Color.black; gradient ] do
            if render paint simple <> render paint longContour then
                failwithf "Subdivided scanline changed %A coverage" rule
            let pixels = render paint simple
            if Pixel.a pixels.[0] <> 0uy || Pixel.a pixels.[8 * 16 + 8] <> 255uy then
                failwith "Rectangle coverage must exclude the exterior and fill the interior"
            match paint with
            | Solid _ when pixels.[8 * 16 + 8] <> 0xff000000u ->
                failwith "Solid rectangle must paint opaque black"
            | LinearGradient _ when Pixel.r pixels.[8 * 16 + 3] >= Pixel.r pixels.[8 * 16 + 12] ->
                failwith "Linear gradient must increase from black toward white"
            | _ -> ()
        let clip contours = Raster.buildClipMaskAA 16 16 contours 4 rule
        if clip simple <> clip longContour then
            failwithf "Subdivided clip changed %A coverage" rule
        let mask = clip simple
        if mask.[0] <> 0uy || mask.[8 * 16 + 8] <> 255uy then
            failwith "Clip must exclude the exterior and cover the interior"

        // Identical coverage across rows must still sample paint in device
        // space. The half-covered edge scales alpha before byte truncation.
        let diagonal =
            LinearGradient (vec2 0. 0., vec2 16. 16.,
                            [ { Offset = 0.; StopColor = Color.black }
                              { Offset = 1.; StopColor = Color.white } ], Pad)
        let stripe = [[ 7.5,3.; 10.,3.; 10.,12.; 7.5,12.; 7.5,3. ]]
        let shaded = render diagonal stripe
        let translucent = render (Solid tint) stripe
        for y in 3..11 do
            if shaded.[y * 16 + 8] <> Pixel.fromColorPremul (Raster.samplePaintAt diagonal 8 y) then
                failwithf "Gradient lost device position at row %d: %A" y rule
            if Pixel.a translucent.[y * 16 + 7] <> 50uy then
                failwithf "Half-coverage alpha rounded too early: %A" rule

        // A fractional hole interrupts a run of straight sides, then widens.
        // Splitting the outside edges at each row forces independent sampling.
        let hole = [ 5.25,5.5; 5.25,8.; 4.,10.; 10.,10.; 10.,5.5; 5.25,5.5 ]
        let split =
            [ yield 2.,2.
              for y in 2..14 do yield 14.,float y
              for y in 14 .. -1 .. 2 do yield 2.,float y ]
        if clip [simple.Head; hole] <> clip [split; hole] then
            failwithf "Vertical clip run crossed a contour change: %A" rule

        // Clipping a white layer over black must reproduce the full-size
        // coverage mask, including fractional edges at the viewport boundary.
        for x,y in [3.25, 4.5; -2.75, 1.; 14., 13.75; 21., 4.] do
            let path = [ MoveTo(vec2 x y); LineTo(vec2 (x+8.) (y+1.)); LineTo(vec2 (x+2.) (y+6.)); Close ]
            let expected = clip (Raster.flattenPath path)
            let fb = Framebuffer.create 16 16 Color.black
            Raster.dispatchWithTransformAA fb Matrix3x2.identity 4 (Clip(path, rule, [Clear Color.white]))
            for i = 0 to expected.Length - 1 do
                if Pixel.r fb.Pixels.[i] <> expected.[i] then
                    failwithf "Clip at %g,%g rule=%A pixel=%d" x y rule i
