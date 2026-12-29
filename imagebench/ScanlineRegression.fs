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
