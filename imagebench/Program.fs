module ImageBench.Program

open Rbt.Renderer

// Compare the clipped path with forward scalar composition, including a
// rightward self-blit where copying the whole span would change the result.
let private checkBlit () =
    for shared in [false; true] do
        let w, h = 17, 9
        let sw, sh = if shared then w,h else 11,13
        let source = Array.init (sw * sh) (fun i ->
            [| 0x000000ffu; 0xff327132u; 0xffaabbccu; 0x7f401100u |].[i % 4] + uint32 (i % 7))
        for x,y in [-11.,0.; -3.4,-1.8; 0.,0.; 1.1,0.; 0.,1.; 16.,8.; 17.,0.; -2147483648.,0.] do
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

[<EntryPoint>]
let main args =
    let useGl = args |> Array.contains "--gl"
    if not useGl then
        checkBlit ()
        printfn "clipped blit: ok"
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
