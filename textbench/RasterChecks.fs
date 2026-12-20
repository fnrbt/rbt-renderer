module TextBench.RasterChecks

open Rbt.Renderer

// Run with rbtc --run --entry checkRaster or load against Rbt.Renderer.dll.
// The crop changes the destination origin. Both the transform on the path and
// the coordinates consumed by a shader must still be in the original space.
let checkRaster () =
    let ctx = DrawContext()
    ctx.Save()
    ctx.Translate(2.0, 3.0)
    ctx.SetFill(Solid Color.red)
    ctx.FillRect(0.0, 0.0, 4.0, 4.0)
    ctx.Restore()
    let clip =
        [ MoveTo(vec2 2.0 4.0); LineTo(vec2 4.0 4.0)
          LineTo(vec2 4.0 6.0); LineTo(vec2 2.0 6.0); Close ]
    ctx.Emit(Clip(clip, NonZero, [FillRect(rect 0.0 0.0 8.0 8.0, Color.green)]))
    // Averaging a transparent pixel with red must yield half-red, not a
    // straight-alpha red that gets premultiplied a second time.
    let image = Framebuffer.ofArray [|0xFFFF0000u; 0u|] 2 1
    ctx.Emit(DrawImageReduced(image, rect 0.0 0.0 2.0 1.0, rect 0.0 0.0 1.0 1.0, false))
#if RBT
    let shader (p: Gpu.vec2) =
        if p.x < 1.0f then Gpu.mkVec4 0.0f 0.0f 0.5f 0.5f
        else Gpu.mkVec4 0.0f 0.0f 1.0f 1.0f
    let layer = ShaderFill(rect 0.0 0.0 3.0 2.0, shader)
    ctx.Emit(Clip(clip, NonZero, [Group(Matrix3x2.translate 2.0 5.0, 1.0, [layer])]))
#endif
    let target = Framebuffer.create 8 8 Color.white
    let backend = Raster.create()
    backend.InitInto target
    backend.Submit(ctx.ToCmds())
    let p = Framebuffer.pixels target
    if p.[0] <> 0xFF800000u then -1
    elif p.[25] <> 0xFF000000u || p.[26] <> 0xFFFF0000u then -2
    elif p.[34] <> 0xFF00FF00u || p.[36] <> 0xFFFF0000u then -3
#if RBT
    elif p.[42] <> 0xFF007F80u || p.[43] <> 0xFF0000FFu then -4
    elif p.[44] <> 0xFFFF0000u || p.[50] <> 0xFFFF0000u then -5
#endif
    else 1
