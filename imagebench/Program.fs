module ImageBench.Program

open Rbt.Renderer

// Compare the clipped path with forward scalar composition, including a
// rightward self-blit where copying the whole span would change the result.
let private checkBlit () =
    for shared in [false; true] do
        // Wide enough for whole vectors of mixed alpha plus a scalar tail.
        let w, h = 37, 9
        let sw, sh = if shared then w,h else 29,13
        let source = Array.init (sw * sh) (fun i ->
            [| 0x000000ffu; 0xff327132u; 0xffaabbccu; 0x7f401100u |].[i % 4] + uint32 (i % 7))
        for x,y in [float -sw,0.; -3.4,-1.8; 0.,0.; 1.1,0.; 0.,1.; 36.,8.; 37.,0.; -2147483648.,0.] do
            for opacity in [0.; 0.65; 1.] do
                let expected = if shared then Array.copy source else Array.create (w*h) 0xff555555u
                let actual = Array.copy expected
                let input = if shared then expected else source
                let dst = Framebuffer.ofArray actual w h
                let src = if shared then dst else Framebuffer.ofArray source sw sh
                for sy = 0 to sh - 1 do
                    for sx = 0 to sw - 1 do
                        let tx, ty = sx + int x, sy + int y
                        if tx >= 0 && ty >= 0 && tx < w && ty < h then
                            let p = input.[sy * sw + sx]
                            let i = ty * w + tx
                            expected.[i] <- Pixel.blend (Raster.applyOpacity p opacity) expected.[i]
                Raster.dispatchWithTransform dst (Matrix3x2.translate x y) (Blit(src, vec2 0. 0., opacity))
                if actual <> expected then failwithf "blit shared=%b offset=%g,%g opacity=%g" shared x y opacity

let private checkImageSampling () =
    // Texel centers and fractional samples share a row. Truncating only
    // after both interpolations would produce a different center pixel.
    let src = Framebuffer.ofArray [|0xff010000u; 0xff020000u; 0xff040000u; 0xff050000u|] 2 2
    let dst = Framebuffer.create 4 3 Color.blue
    Raster.dispatchWithTransform dst (Matrix3x2.translate 0.25 0.25)
        (DrawImage(src, rect 0.25 0.25 1.5 1.5, rect -0.25 -0.25 3. 3., true))
    let expected =
        [| 0xff010000u; 0xff010000u; 0xff020000u; 0xff0000ffu
           0xff020000u; 0xff020000u; 0xff030000u; 0xff0000ffu
           0xff040000u; 0xff040000u; 0xff050000u; 0xff0000ffu |]
    if Framebuffer.snapshot dst <> expected then failwith "bilinear image sampling"

let private checkRetainedScroll () =
    // Large enough to keep sampled rows between draws. Neither the source,
    // edited in place, nor the new backdrop of each draw may show stale pixels.
    let w, h, sw, sh = 256, 260, 65, 100
    let texel i =
        let a = [| 0u; 255u; 128u; 77u |].[i % 4]
        let channel k = uint32 (i * k % 256) * a / 255u
        Pixel.pack (byte (channel 101)) (byte (channel 31)) (byte (channel 7)) (byte a)
    let source = Array.init (sw * sh) texel
    let src = Framebuffer.ofArray source sw sh
    for step, offset in List.indexed [0; 0; -3; -3; -17; -40; -2] do
        if step > 0 then
            for x = 0 to sw - 1 do source.[(20 + step) * sw + x] <- texel (x + step)
        let backdrop = [| 0xff204060u; 0xffffffffu; 0x80402010u |].[step % 3]
        let actual = Array.create (w * h) backdrop
        Raster.dispatchWithTransform (Framebuffer.ofArray actual w h) (Matrix3x2.translate 0. (float offset))
            (DrawImage(src, rect 0.25 0. 64.5 100., rect 0. 0. 256. 300., true))
        for i = 0 to actual.Length - 1 do
            // Columns run past both edges; every third row is near a texel center.
            let u = 0.25 + (float (i % w) + 0.5) / 256. * 64.5 - 0.5
            let v = (float (i / w) + 0.5 - float offset) / 300. * 100. - 0.5
            let expected = Pixel.blend (Raster.sampleBilinear src u v) backdrop
            if actual.[i] <> expected then
                failwithf "retained scroll step=%d pixel %d,%d: %08X, expected %08X" step (i % w) (i / w) actual.[i] expected

let private checkAliasedClip () =
    // A full-width clip can draw in place, but not when it reads its target.
    // Moving distinct opaque pixels right and down in place would smear them.
    let w, h = 37, 12
    let original = Array.init (w * h) (fun i -> 0xff000000u ||| uint32 (i * 4093))
    let clip = [MoveTo(vec2 0. 2.); LineTo(vec2 37. 2.); LineTo(vec2 37. 10.); LineTo(vec2 0. 10.); Close]
    let expected = Array.init (w * h) (fun i ->
        let x, y = i % w, i / w
        if x > 0 && y >= 2 && y < 10 then original.[i - w - 1] else original.[i])
    for image in [false; true] do
        let actual = Array.copy original
        let fb = Framebuffer.ofArray actual w h
        let cmd =
            if image then DrawImage(fb, rect 0. 0. 37. 12., rect 1. 1. 37. 12., false)
            else Blit(fb, vec2 1. 1., 1.)
        Raster.dispatchWithTransformAA fb Matrix3x2.identity 4 (Clip(clip, EvenOdd, [cmd]))
        if actual <> expected then failwithf "aliased full-width clip image=%b" image

let private checkBlur () =
    let random = System.Random 427
    for w,h,r in [1,1,0; 1,7,12; 9,1,2; 29,17,3; 33,21,8; 32,6,0; 65,9,127; 64,4,128; 5,3,257] do
        let src = Array.init (w*h) (fun i ->
            if i % 7 < 3 then 0xffffffffu else uint32 (random.NextInt64(1L <<< 32)))
        if w >= 32 then
            // Identical rows followed by a one-channel change at the far edge.
            for y = 1 to 3 do Array.blit src 0 src (y*w) w
            src.[4*w-1] <- src.[4*w-1] ^^^ 0xffu
        let dst = Array.zeroCreate src.Length
        for horizontal in [true; false] do
            (if horizontal then Raster.boxBlurHInto else Raster.boxBlurVInto) src dst w h r
            for i = 0 to src.Length - 1 do
                let channel shift =
                    let mutable sum = 0
                    for k = -r to r do
                        let x,y = i % w, i / w
                        let j =
                            if horizontal then y*w + max 0 (min (w-1) (x+k))
                            else max 0 (min (h-1) (y+k))*w + x
                        sum <- sum + int (byte (src.[j] >>> shift))
                    byte (sum / (2*r+1))
                if dst.[i] <> Pixel.pack (channel 0) (channel 8) (channel 16) (channel 24) then
                    failwithf "blur horizontal=%b radius=%d pixel=%d" horizontal r i

let private checkBackdrop () =
    let w, h = 29, 73
    let pixels = Array.init (w*h) (fun i -> if i % 7 = 0 then 0u else 0xff000000u ||| uint32 (i * 4093))
    for y in [-20.; -2.5; 28.25; 68.] do
        let path = [MoveTo(vec2 0. y); LineTo(vec2 25. (y+2.)); LineTo(vec2 12. (y+9.)); Close]
        let mask = Raster.buildClipMask w h (Raster.flattenPath path) EvenOdd
        for filters in [[Blur 4]; [Blur 3; Brightness 0.8; Blur 1]; [DropShadow(2., -4., 2, Color.red)]; [Invert 0.25]] do
            let filtered = Raster.applyFilters w h filters (Array.copy pixels)
            let actual = Array.copy pixels
            let fb = Framebuffer.ofArray actual w h
            Raster.dispatchWithTransform fb Matrix3x2.identity (BackdropFilter(path, EvenOdd, filters, []))
            for i = 0 to actual.Length - 1 do
                let expected = if mask.[i] = 0uy then pixels.[i] else filtered.[i]
                if actual.[i] <> expected then failwithf "backdrop y=%g pixel %d: %A" y i filters
        let mutable shape = None
        let capture width height image = shape <- Some (width,height); image
        let target = Framebuffer.ofArray (Array.copy pixels) w h
        Raster.dispatchWithTransform target Matrix3x2.identity (BackdropFilter(path, EvenOdd, [Custom capture], []))
        if shape <> Some (w,h) then failwith "custom pass did not receive the whole frame"

let private checkShadowReuse () =
    let clip = [MoveTo(vec2 5.25 7.); LineTo(vec2 55. 12.); LineTo(vec2 12. 53.5); Close]
    let render cmds =
        let fb = Framebuffer.create 60 60 (Color.rgba 34uy 152uy 55uy 101uy)
        Raster.dispatchWithTransformAA fb (Matrix3x2.translate 0.5 -3.) 4 (Clip(clip, EvenOdd, cmds))
        Framebuffer.snapshot fb
    for inset in [true; false] do
        let shadow = BoxShadow(rect 10. 12. 32. 39., 2., 3., 3, 0.<px>,
                               Color.rgba 130uy 11uy 97uy 143uy, inset, Some 4.<px>)
        // Empty group forces the general layer path without changing pixels.
        if render [shadow] <> render [shadow; Group(Matrix3x2.identity, 1., [])] then
            failwithf "clipped shadow differs from isolated layer: inset=%b" inset
    let draw background offset a inset radius blur =
        let fb = Framebuffer.create 124 100 background
        let shadow = BoxShadow(rect 13.25 18. 69. 43., 2., 3., blur, 0.<px>,
                               Color.rgba 17uy 73uy 121uy a, inset, Some (radius * 1.<px>))
        Raster.dispatchWithTransform fb (Matrix3x2.translate 0. offset) shadow
        Framebuffer.snapshot fb
    for offset, a, inset, radius, blur in
        [ 0.,97uy,false,4.,3; 5.,97uy,false,4.,3; 5.75,97uy,false,4.,3
          5.,97uy,true,4.,3; 5.,97uy,false,6.,3; 5.,21uy,false,4.,3
          -14.,97uy,false,4.,3; 40.,97uy,false,4.,3; 5.,97uy,false,4.,5 ] do
        // Fresh thread = cold cache. A hit must still composite onto today's backdrop.
        let mutable expected = [||]
        let cold = System.Threading.Thread(fun () -> expected <- draw Color.red offset a inset radius blur)
        cold.Start()
        cold.Join()
        draw Color.white offset a inset radius blur |> ignore
        if draw Color.red offset a inset radius blur <> expected then
            failwithf "shadow reuse offset=%g alpha=%d inset=%b radius=%g blur=%d" offset a inset radius blur

[<EntryPoint>]
let main args =
    let useGl = args |> Array.contains "--gl"
    if not useGl then
        checkBlur ()
        printfn "box blur: ok"
        checkShadowReuse ()
        printfn "shadow reuse: ok"
        checkBackdrop ()
        printfn "backdrop filter bounds: ok"
        checkBlit ()
        printfn "clipped blit: ok"
        checkImageSampling ()
        printfn "image sampling: ok"
        checkRetainedScroll ()
        printfn "retained image scroll: ok"
        checkAliasedClip ()
        printfn "aliased clip: ok"
        ScanlineRegression.run ()
        printfn "scanline coverage: ok"
        ComponentSparseRegression.run ()
        printfn "sparse component coverage: ok"
        ComponentBoundsRegression.run ()
        printfn "bounded component coverage: ok"
    for name, width, height, commands, expectations in ImageBench.Fixtures.cases do
        let backend = if useGl then GlBackend.create () else Raster.create ()
        let fb = Scene.render backend width height (Clear (Color.rgba 0uy 0uy 0uy 0uy) :: commands)
        for x, y, expected in expectations do
            let actual = fb.Px.Span.[y * width + x]
            if actual <> expected then
                failwithf "%s (%d,%d): expected %08X, got %08X" name x y expected actual
        printfn "%s: ok" name
    0
