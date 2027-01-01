namespace Rbt.Renderer
#nowarn "9"

open System
open System.Runtime.InteropServices

module GlBackend =

    let vertSrc = """
attribute vec2 aPos;
uniform mat4 uMVP;
void main() {
    gl_Position = uMVP * vec4(aPos, 0.0, 1.0);
}
"""

    let fragSrc = """
precision highp float;
uniform vec4 uColor;
void main() {
    gl_FragColor = uColor;
}
"""

    type OffscreenTarget = { Fbo: int; Texture: int; StencilRb: int; Width: int; Height: int }

    type FboPool = { mutable Available: OffscreenTarget list; W: int; H: int }

    type TexCacheEntry =
        { mutable Texture: int
          mutable W: int
          mutable H: int
          mutable SampleHash: uint64
          mutable LastUsedFrame: int64 }

    type BitmapGlyphEntry = {
        X: int; Y: int
        BearingX: int; BearingY: int; W: int; H: int
    }

    type GlState =
        { mutable W: int; mutable H: int
          mutable Egl: Egl.EglContext
          mutable Program: int
          mutable LocPos: int; mutable LocMVP: int; mutable LocColor: int
          mutable Vbo: int
          mutable Fbo: int; mutable ColorRb: int; mutable StencilRb: int
          mutable FboPool: FboPool
          mutable ActiveFbo: int
          mutable ActiveClips: ((float * float) list list * FillRule) list
          mutable TexCache: System.Collections.Generic.Dictionary<uint32[], TexCacheEntry>
          mutable FrameSerial: int64
          mutable BgraUploadSupported: int // 0 = unknown, 1 = yes, -1 = fallback RGBA
          mutable ScratchBytes: byte[]
          mutable ScratchTex: int
          mutable ScratchTexW: int
          mutable ScratchTexH: int
          mutable ScratchFbs: System.Collections.Generic.Dictionary<struct (int * int), System.Collections.Generic.Stack<Framebuffer>>
          mutable RectScratch: float32[]
          mutable VertScratch: float32[]
          GlyphScratchEntries: ResizeArray<BitmapGlyphEntry>
          GlyphScratchX: ResizeArray<int>
          GlyphScratchY: ResizeArray<int> }

    let ortho (w: float32) (h: float32) : float32[] =
        // Column-major orthographic projection: (0,0) top-left, (w,h) bottom-right, z=[-1,1]
        [| 2.0f/w; 0.0f; 0.0f; 0.0f
           0.0f; (-2.0f)/h; 0.0f; 0.0f
           0.0f; 0.0f; -1.0f; 0.0f
           -1.0f; 1.0f; 0.0f; 1.0f |]

    let transformToMat4 (m: Matrix3x2) (baseOrtho: float32[]) : float32[] =
        if m.M11 = 1.0 && m.M12 = 0.0 && m.M21 = 0.0 && m.M22 = 1.0 && m.DX = 0.0 && m.DY = 0.0 then
            baseOrtho
        else
            // Multiply: ortho * [m11 m12 0 0; m21 m22 0 0; 0 0 1 0; dx dy 0 1] (column-major)
            let a = Array.copy baseOrtho
            let m11 = float32 m.M11
            let m12 = float32 m.M12
            let m21 = float32 m.M21
            let m22 = float32 m.M22
            let dx  = float32 m.DX
            let dy  = float32 m.DY
            // Result = ortho * T, computed column by column
            let o = baseOrtho
            // col 0
            a.[0]  <- o.[0]*m11 + o.[4]*m12
            a.[1]  <- o.[1]*m11 + o.[5]*m12
            a.[2]  <- 0.0f
            a.[3]  <- 0.0f
            // col 1
            a.[4]  <- o.[0]*m21 + o.[4]*m22
            a.[5]  <- o.[1]*m21 + o.[5]*m22
            a.[6]  <- 0.0f
            a.[7]  <- 0.0f
            // col 2
            a.[8]  <- 0.0f
            a.[9]  <- 0.0f
            a.[10] <- -1.0f
            a.[11] <- 0.0f
            // col 3
            a.[12] <- o.[0]*dx + o.[4]*dy + o.[12]
            a.[13] <- o.[1]*dx + o.[5]*dy + o.[13]
            a.[14] <- 0.0f
            a.[15] <- 1.0f
            a

    let uploadVertsRange (st: GlState) (verts: float32[]) (floatCount: int) =
        Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
        if floatCount > 0 then
            use p = fixed verts
            Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (floatCount * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
        else
            Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint 0, nativeint 0, Gl.GL_DYNAMIC_DRAW)
        Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)

    let uploadVerts (st: GlState) (verts: float32[]) =
        uploadVertsRange st verts verts.Length

    let setColor (st: GlState) (c: Color) =
        let r = float32 c.R / 255.0f
        let g = float32 c.G / 255.0f
        let b = float32 c.B / 255.0f
        let a = float32 c.A / 255.0f
        // Premultiply for GL blending
        Gl.glUniform4f(st.LocColor, r*a, g*a, b*a, a)

    let setMVP (st: GlState) (mvp: float32[]) =
        Gl.glUniformMatrix4fv(st.LocMVP, 1, false, mvp)

    let drawTriangles (st: GlState) (verts: float32[]) =
        uploadVerts st verts
        Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, verts.Length / 2)

    let drawTriangleFan (st: GlState) (verts: float32[]) =
        uploadVerts st verts
        Gl.glDrawArrays(Gl.GL_TRIANGLE_FAN, 0, verts.Length / 2)

    let drawLines (st: GlState) (verts: float32[]) =
        uploadVerts st verts
        Gl.glDrawArrays(Gl.GL_LINES, 0, verts.Length / 2)

    let drawLineStrip (st: GlState) (verts: float32[]) =
        uploadVerts st verts
        Gl.glDrawArrays(Gl.GL_LINE_STRIP, 0, verts.Length / 2)

    let drawLineLoop (st: GlState) (verts: float32[]) =
        uploadVerts st verts
        Gl.glDrawArrays(Gl.GL_LINE_LOOP, 0, verts.Length / 2)

    let rectVerts (x: float) (y: float) (w: float) (h: float) : float32[] =
        let x0, y0, x1, y1 = float32 x, float32 y, float32 (x+w), float32 (y+h)
        let vertices = Array.zeroCreate<float32> 12
        let mutable at = 0
        Virgl.rectangle x0 y0 x1 y1 (fun px py ->
            vertices.[at] <- px
            vertices.[at + 1] <- py
            at <- at + 2)
        vertices

    let circleVerts (cx: float) (cy: float) (r: float) (n: int) : float32[] =
        let arr = Array.zeroCreate<float32> ((n + 2) * 2)
        arr.[0] <- float32 cx; arr.[1] <- float32 cy
        for i = 0 to n do
            let a = float i * 2.0 * Math.PI / float n
            arr.[(i+1)*2]   <- float32 (cx + r * cos a)
            arr.[(i+1)*2+1] <- float32 (cy + r * sin a)
        arr

    let contourBBox (contours: (float * float) list list) =
        let mutable minX, minY = Double.MaxValue, Double.MaxValue
        let mutable maxX, maxY = Double.MinValue, Double.MinValue
        for c in contours do
            for (x, y) in c do
                if x < minX then minX <- x
                if y < minY then minY <- y
                if x > maxX then maxX <- x
                if y > maxY then maxY <- y
        (minX, minY, maxX, maxY)

    // Bit 7 belongs to the current intersection of all enclosing clips.
    // Path fills use the lower seven bits for winding/parity so their clears
    // never destroy a parent clip. On pop, replay only the enclosing clips.
    let private shapeStencilMask (st: GlState) =
        if st.ActiveClips.IsEmpty then 0xFFu else 0x7Fu

    let private beginShapeStencil (st: GlState) (rule: FillRule) =
        let mask = shapeStencilMask st
        Gl.glEnable(Gl.GL_STENCIL_TEST)
        Gl.glColorMask(false, false, false, false)
        Gl.glStencilMask(mask)
        Gl.glClear(Gl.GL_STENCIL_BUFFER_BIT)
        Gl.glStencilFunc(Gl.GL_ALWAYS, 0, int mask)
        match rule with
        | EvenOdd -> Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_INVERT)
        | NonZero ->
            Gl.glStencilOpSeparate(Gl.GL_FRONT, Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_INCR_WRAP)
            Gl.glStencilOpSeparate(Gl.GL_BACK, Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_DECR_WRAP)

    let private coverShapeStencil (st: GlState) =
        Gl.glColorMask(true, true, true, true)
        if st.ActiveClips.IsEmpty then Gl.glStencilFunc(Gl.GL_NOTEQUAL, 0, 0xFF)
        else Gl.glStencilFunc(Gl.GL_LESS, 0x80, 0xFF)
        Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_ZERO)

    let private finishShapeStencil (st: GlState) =
        if st.ActiveClips.IsEmpty then Gl.glDisable(Gl.GL_STENCIL_TEST)
        else
            Gl.glStencilFunc(Gl.GL_NOTEQUAL, 0, 0x80)
            Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_KEEP)

    let private writeClipStencil (st: GlState) (contours: (float * float) list list) (rule: FillRule) (first: bool) =
        Gl.glUseProgram(st.Program)
        Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
        Gl.glEnableVertexAttribArray(st.LocPos)
        Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        setMVP st (ortho (float32 st.W) (float32 st.H))
        Gl.glEnable(Gl.GL_STENCIL_TEST)
        Gl.glColorMask(false, false, false, false)
        if first then
            Gl.glStencilMask(0xFFu)
            Gl.glClear(Gl.GL_STENCIL_BUFFER_BIT)
            Gl.glStencilMask(0x80u)
            Gl.glStencilFunc(Gl.GL_ALWAYS, 0x80, 0x80)
            Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_REPLACE)
            drawTriangles st (rectVerts 0.0 0.0 (float st.W) (float st.H))
        Gl.glStencilMask(0x7Fu)
        Gl.glClear(Gl.GL_STENCIL_BUFFER_BIT)
        Gl.glStencilFunc(Gl.GL_ALWAYS, 0, 0x7F)
        match rule with
        | EvenOdd -> Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_INVERT)
        | NonZero ->
            Gl.glStencilOpSeparate(Gl.GL_FRONT, Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_INCR_WRAP)
            Gl.glStencilOpSeparate(Gl.GL_BACK, Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_DECR_WRAP)
        for contour in contours do
            if contour.Length >= 3 then
                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                let mutable i = 0
                for (x, y) in contour do
                    verts.[i] <- float32 x; verts.[i+1] <- float32 y; i <- i + 2
                drawTriangleFan st verts
        // Clear the parent-clip bit wherever the new path has no coverage.
        Gl.glStencilMask(0x80u)
        Gl.glStencilFunc(Gl.GL_NOTEQUAL, 0, 0x7F)
        Gl.glStencilOp(Gl.GL_ZERO, Gl.GL_ZERO, Gl.GL_KEEP)
        drawTriangles st (rectVerts 0.0 0.0 (float st.W) (float st.H))
        Gl.glColorMask(true, true, true, true)
        Gl.glStencilFunc(Gl.GL_NOTEQUAL, 0, 0x80)
        Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_KEEP)

    let private replayClipStencil (st: GlState) =
        match List.rev st.ActiveClips with
        | [] -> Gl.glDisable(Gl.GL_STENCIL_TEST)
        | (firstContours, firstRule) :: rest ->
            writeClipStencil st firstContours firstRule true
            for contours, rule in rest do writeClipStencil st contours rule false

    // Stencil-then-cover path fill
    let stencilFillContours (st: GlState) (contours: (float * float) list list) (fillRule: FillRule) (c: Color) (mvp: float32[]) =
        if contours.IsEmpty then () else
        setMVP st mvp

        // Phase 1: write shape winding without clearing any enclosing clip.
        beginShapeStencil st fillRule

        // Draw triangle fans for each contour
        for contour in contours do
            if contour.Length >= 3 then
                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                let mutable i = 0
                for (x, y) in contour do
                    verts.[i] <- float32 x; verts.[i+1] <- float32 y
                    i <- i + 2
                drawTriangleFan st verts

        // Phase 2: cover only where both the shape and parent clip are set.
        coverShapeStencil st

        setColor st c
        let (minX, minY, maxX, maxY) = contourBBox contours
        let coverVerts = rectVerts (minX - 1.0) (minY - 1.0) (maxX - minX + 2.0) (maxY - minY + 2.0)
        drawTriangles st coverVerts

        finishShapeStencil st

    // Stencil-then-cover with a gradient shader for the cover pass
    let stencilFillContoursGradient (st: GlState) (contours: (float * float) list list) (fillRule: FillRule) (shader: GlslCompiler.CompiledShader) (mvp: float32[]) =
        if contours.IsEmpty then () else

        // Phase 1: write stencil using the solid-color program (color mask is off anyway)
        Gl.glUseProgram(st.Program)
        setMVP st mvp
        beginShapeStencil st fillRule

        for contour in contours do
            if contour.Length >= 3 then
                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                let mutable i = 0
                for (x, y) in contour do
                    verts.[i] <- float32 x; verts.[i+1] <- float32 y
                    i <- i + 2
                drawTriangleFan st verts

        // Phase 2: cover with gradient shader
        Gl.glUseProgram(shader.Program)
        Gl.glUniformMatrix4fv(shader.LocMVP, 1, false, mvp)
        // Rebind vertex attribute for gradient program
        Gl.glEnableVertexAttribArray(shader.LocPos)

        coverShapeStencil st

        let (minX, minY, maxX, maxY) = contourBBox contours
        let coverVerts = rectVerts (minX - 1.0) (minY - 1.0) (maxX - minX + 2.0) (maxY - minY + 2.0)
        uploadVerts st coverVerts
        Gl.glVertexAttribPointer(shader.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, coverVerts.Length / 2)

        // Restore solid-color program
        Gl.glUseProgram(st.Program)
        Gl.glEnableVertexAttribArray(st.LocPos)
        Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)

        finishShapeStencil st

    // Stencil-then-cover with image paint shader for the cover pass
    let stencilFillContoursImage (st: GlState) (contours: (float * float) list list) (fillRule: FillRule) (shader: GlslCompiler.ImagePaintShader) (tex: int) (invXform: Matrix3x2) (texW: int) (texH: int) (mvp: float32[]) =
        if contours.IsEmpty then () else

        // Phase 1: write stencil using the solid-color program
        Gl.glUseProgram(st.Program)
        setMVP st mvp
        beginShapeStencil st fillRule

        for contour in contours do
            if contour.Length >= 3 then
                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                let mutable i = 0
                for (x, y) in contour do
                    verts.[i] <- float32 x; verts.[i+1] <- float32 y
                    i <- i + 2
                drawTriangleFan st verts

        // Phase 2: cover with image paint shader
        Gl.glUseProgram(shader.Program)
        Gl.glUniformMatrix4fv(shader.LocMVP, 1, false, mvp)
        Gl.glActiveTexture(Gl.GL_TEXTURE0)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        if shader.LocTex >= 0 then Gl.glUniform1i(shader.LocTex, 0)
        // Pack inverse Matrix3x2 as mat4 (column-major)
        let invArr =
            [| float32 invXform.M11; float32 invXform.M12; 0.0f; 0.0f
               float32 invXform.M21; float32 invXform.M22; 0.0f; 0.0f
               0.0f; 0.0f; 1.0f; 0.0f
               float32 invXform.DX;  float32 invXform.DY;  0.0f; 1.0f |]
        if shader.LocInvXform >= 0 then Gl.glUniformMatrix4fv(shader.LocInvXform, 1, false, invArr)
        if shader.LocTexSize >= 0 then Gl.glUniform2f(shader.LocTexSize, float32 texW, float32 texH)
        Gl.glEnableVertexAttribArray(shader.LocPos)

        coverShapeStencil st

        let (minX, minY, maxX, maxY) = contourBBox contours
        let coverVerts = rectVerts (minX - 1.0) (minY - 1.0) (maxX - minX + 2.0) (maxY - minY + 2.0)
        uploadVerts st coverVerts
        Gl.glVertexAttribPointer(shader.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, coverVerts.Length / 2)

        // Restore solid-color program
        Gl.glUseProgram(st.Program)
        Gl.glEnableVertexAttribArray(st.LocPos)
        Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        finishShapeStencil st

    // Stroke via line strips (GL_LINE_STRIP per contour, with width)
    let strokeContours (st: GlState) (contours: (float * float) list list) (width: float) (c: Color) (mvp: float32[]) =
        setMVP st mvp
        setColor st c
        Gl.glLineWidth(float32 (max 1.0 width))
        for contour in contours do
            let verts = Array.zeroCreate<float32> (contour.Length * 2)
            let mutable i = 0
            for (x, y) in contour do
                verts.[i] <- float32 x; verts.[i+1] <- float32 y
                i <- i + 2
            drawLineStrip st verts

    // Get a solid color from Paint, or None for complex paints
    let solidColor (paint: Paint) =
        match paint with
        | Solid c -> Some c
        | _ -> None

    // ========== Offscreen FBO infrastructure ==========

    let createOffscreenTarget (w: int) (h: int) : OffscreenTarget =
        let mutable fbo = 0
        Gl.glGenFramebuffers(1, &fbo)
        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, fbo)
        // Create texture for color attachment
        let mutable tex = 0
        Gl.glGenTextures(1, &tex)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, w, h, 0, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, nativeint 0)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_LINEAR)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_LINEAR)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
        Gl.glFramebufferTexture2D(Gl.GL_FRAMEBUFFER, Gl.GL_COLOR_ATTACHMENT0, Gl.GL_TEXTURE_2D, tex, 0)
        // Create stencil renderbuffer
        let mutable stencilRb = 0
        Gl.glGenRenderbuffers(1, &stencilRb)
        Gl.glBindRenderbuffer(Gl.GL_RENDERBUFFER, stencilRb)
        Gl.glRenderbufferStorage(Gl.GL_RENDERBUFFER, Gl.GL_STENCIL_INDEX8, w, h)
        Gl.glFramebufferRenderbuffer(Gl.GL_FRAMEBUFFER, Gl.GL_STENCIL_ATTACHMENT, Gl.GL_RENDERBUFFER, stencilRb)
        let status = Gl.glCheckFramebufferStatus(Gl.GL_FRAMEBUFFER)
        if status <> Gl.GL_FRAMEBUFFER_COMPLETE then
            eprintfn "Offscreen FBO incomplete: 0x%X" status
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
        { Fbo = fbo; Texture = tex; StencilRb = stencilRb; Width = w; Height = h }

    let destroyOffscreenTarget (t: OffscreenTarget) =
        let mutable fbo = t.Fbo
        let mutable tex = t.Texture
        let mutable rb = t.StencilRb
        Gl.glDeleteFramebuffers(1, &fbo)
        Gl.glDeleteTextures(1, &tex)
        Gl.glDeleteRenderbuffers(1, &rb)

    let createPool w h : FboPool = { Available = []; W = w; H = h }

    let acquireFbo (pool: FboPool) =
        match pool.Available with
        | fbo :: rest -> pool.Available <- rest; fbo
        | [] -> createOffscreenTarget pool.W pool.H

    let releaseFbo (pool: FboPool) (fbo: OffscreenTarget) =
        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, fbo.Fbo)
        Gl.glClearColor(0.0f, 0.0f, 0.0f, 0.0f)
        Gl.glClear(Gl.GL_COLOR_BUFFER_BIT ||| Gl.GL_STENCIL_BUFFER_BIT)
        pool.Available <- fbo :: pool.Available

    let destroyPool (pool: FboPool) =
        pool.Available |> List.iter destroyOffscreenTarget
        pool.Available <- []

    let deleteTexture (tex: int) =
        let mutable t = tex
        Gl.glDeleteTextures(1, &t)

    let fullscreenQuadVerts = [| -1.0f; -1.0f; 1.0f; -1.0f; 1.0f; 1.0f; -1.0f; -1.0f; 1.0f; 1.0f; -1.0f; 1.0f |]

    let drawFullscreenQuad (shader: GlslCompiler.PostProcessShader) (tex0: int) (tex1: int) =
        Gl.glUseProgram(shader.Program)
        // Bind texture 0
        Gl.glActiveTexture(Gl.GL_TEXTURE0)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex0)
        if shader.LocTex0 >= 0 then Gl.glUniform1i(shader.LocTex0, 0)
        // Bind texture 1
        Gl.glActiveTexture(Gl.GL_TEXTURE1)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex1)
        if shader.LocTex1 >= 0 then Gl.glUniform1i(shader.LocTex1, 1)
        Gl.glActiveTexture(Gl.GL_TEXTURE0)
        // Unbind VBO so glVertexAttribPointer uses client-side pointer, not VBO offset
        Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, 0)
        // Draw fullscreen quad using fixed pointer
        use p = fixed fullscreenQuadVerts
        Gl.glEnableVertexAttribArray(shader.LocPos)
        Gl.glVertexAttribPointer(shader.LocPos, 2, Gl.GL_FLOAT, false, 0, NativeInterop.NativePtr.toNativeInt p)
        Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)

    let restoreMainState (st: GlState) =
        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
        Gl.glViewport(0, 0, st.W, st.H)
        Gl.glUseProgram(st.Program)
        Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
        Gl.glEnableVertexAttribArray(st.LocPos)
        Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        Gl.glEnable(Gl.GL_BLEND)
        Gl.glBlendFunc(Gl.GL_ONE, Gl.GL_ONE_MINUS_SRC_ALPHA)
        Gl.glActiveTexture(Gl.GL_TEXTURE0)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
        Gl.glActiveTexture(Gl.GL_TEXTURE1)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
        Gl.glActiveTexture(Gl.GL_TEXTURE0)

    let private restoreParentStencil active =
        if active then
            Gl.glEnable(Gl.GL_STENCIL_TEST)
            Gl.glStencilFunc(Gl.GL_NOTEQUAL, 0, 0x80)
            Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_KEEP)
        else
            Gl.glDisable(Gl.GL_STENCIL_TEST)

    let private ensureScratchBytes (st: GlState) (minLen: int) : byte[] =
        if isNull st.ScratchBytes || st.ScratchBytes.Length < minLen then
            st.ScratchBytes <- Array.zeroCreate<byte> minLen
        st.ScratchBytes

    let private rentScratchFb (st: GlState) (w: int) (h: int) : Framebuffer =
        let key = struct (w, h)
        let mutable stack = Unchecked.defaultof<System.Collections.Generic.Stack<Framebuffer>>
        if st.ScratchFbs.TryGetValue(key, &stack) && stack.Count > 0 then
            stack.Pop()
        else
            Framebuffer.ofArray (GC.AllocateUninitializedArray<uint32>(w * h)) w h

    let private releaseScratchFb (st: GlState) (fb: Framebuffer) =
        let key = struct (fb.W, fb.H)
        let mutable stack = Unchecked.defaultof<System.Collections.Generic.Stack<Framebuffer>>
        if not (st.ScratchFbs.TryGetValue(key, &stack)) then
            stack <- System.Collections.Generic.Stack<Framebuffer>()
            st.ScratchFbs.[key] <- stack
        if stack.Count < 16 then
            stack.Push(fb)

    /// O(1) 16-tap deterministic content fingerprint so mutated reused arrays
    /// (e.g. Wayland SHM ring slots) are updated in place via glTexSubImage2D
    /// while unchanged textures hit the cache with 0 bytes copied!
    let private sampleFbHash (fb: Framebuffer) : uint64 =
        let spx = fb.Px.Span
        let n = min spx.Length (fb.W * fb.H)
        let mutable h = (uint64 fb.W <<< 32) ||| uint64 fb.H
        if n > 0 then
            let step = max 1 (n / 16)
            let mutable i = 0
            while i < n do
                h <- (h ^^^ uint64 spx.[i]) * 1099511628211UL
                i <- i + step
            h <- (h ^^^ uint64 spx.[n - 1]) * 1099511628211UL
        h

    let private swizzleBgraToRgba (fb: Framebuffer) (bytes: byte[]) =
        let spx = fb.Px.Span
        let n = min spx.Length (fb.W * fb.H)
        for i = 0 to n - 1 do
            let px = spx.[i]
            let o = i * 4
            bytes.[o] <- Pixel.r px
            bytes.[o + 1] <- Pixel.g px
            bytes.[o + 2] <- Pixel.b px
            bytes.[o + 3] <- Pixel.a px

    let private uploadTexturePixels (st: GlState option) (tex: int) (fb: Framebuffer) (subImage: bool) =
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        let tryBgra =
            match st with
            | Some s -> s.BgraUploadSupported >= 0
            | None -> true
        let mutable uploadedBgra = false
        if tryBgra then
            // Drain any stale GL error before probing BGRA support once
            match st with
            | Some s when s.BgraUploadSupported = 0 -> Gl.glGetError() |> ignore
            | _ -> ()
            use pin = fb.Px.Pin()
            let ptr = Microsoft.FSharp.NativeInterop.NativePtr.toNativeInt (Microsoft.FSharp.NativeInterop.NativePtr.ofVoidPtr<byte> pin.Pointer)
            if subImage then
                Gl.glTexSubImage2D(Gl.GL_TEXTURE_2D, 0, 0, 0, fb.W, fb.H, Gl.GL_BGRA_EXT, Gl.GL_UNSIGNED_BYTE, ptr)
            else
                Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_BGRA_EXT, fb.W, fb.H, 0, Gl.GL_BGRA_EXT, Gl.GL_UNSIGNED_BYTE, ptr)
            match st with
            | Some s when s.BgraUploadSupported = 0 ->
                if Gl.glGetError() = 0 then
                    s.BgraUploadSupported <- 1
                    uploadedBgra <- true
                else
                    s.BgraUploadSupported <- -1
            | _ ->
                uploadedBgra <- true
        if not uploadedBgra then
            let needed = fb.W * fb.H * 4
            let bytes =
                match st with
                | Some s -> ensureScratchBytes s needed
                | None -> Array.zeroCreate<byte> needed
            swizzleBgraToRgba fb bytes
            use p = fixed bytes
            let ptr = if bytes.Length > 0 then NativeInterop.NativePtr.toNativeInt p else nativeint 0
            if subImage then
                Gl.glTexSubImage2D(Gl.GL_TEXTURE_2D, 0, 0, 0, fb.W, fb.H, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, ptr)
            else
                Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, fb.W, fb.H, 0, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, ptr)

    let uploadTextureWithState (st: GlState option) (fb: Framebuffer) : int =
        let mutable tex = 0
        Gl.glGenTextures(1, &tex)
        uploadTexturePixels st tex fb false
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_LINEAR)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_LINEAR)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
        tex

    let uploadTexture (fb: Framebuffer) : int =
        uploadTextureWithState None fb

    let getOrUploadTexture (st: GlState) (fb: Framebuffer) : int =
        let cacheKey =
            match Framebuffer.tryGetArray fb with
            | Some arr -> arr
            | None -> null
        if cacheKey <> null then
            let hash = sampleFbHash fb
            match st.TexCache.TryGetValue(cacheKey) with
            | true, entry ->
                entry.LastUsedFrame <- st.FrameSerial
                if entry.W = fb.W && entry.H = fb.H && entry.SampleHash = hash then
                    // Zero-copy cache hit: 0 CPU bytes copied, 0 glTexImage2D calls
                    entry.Texture
                elif entry.W = fb.W && entry.H = fb.H then
                    // Same dimensions, mutated content: in-place GL_BGRA glTexSubImage2D
                    uploadTexturePixels (Some st) entry.Texture fb true
                    Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
                    entry.SampleHash <- hash
                    entry.Texture
                else
                    // Resized backing: replace texture storage in place
                    uploadTexturePixels (Some st) entry.Texture fb false
                    Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
                    entry.W <- fb.W
                    entry.H <- fb.H
                    entry.SampleHash <- hash
                    entry.Texture
            | _ ->
                let tex = uploadTextureWithState (Some st) fb
                st.TexCache.[cacheKey] <-
                    { Texture = tex; W = fb.W; H = fb.H; SampleHash = hash; LastUsedFrame = st.FrameSerial }
                tex
        else uploadTextureWithState (Some st) fb

    let private releaseTransientTexture (st: GlState) fb =
        match Framebuffer.tryGetArray fb with
        | Some pixels ->
            let mutable entry = Unchecked.defaultof<TexCacheEntry>
            if st.TexCache.Remove(pixels, &entry) then
                let mutable tex = entry.Texture
                Gl.glDeleteTextures(1, &tex)
        | None -> ()

    let private evictStaleTexCache (st: GlState) (maxAgeFrames: int64) =
        if st.TexCache.Count > 32 then
            let stale = ResizeArray<uint32[]>()
            for kvp in st.TexCache do
                if st.FrameSerial - kvp.Value.LastUsedFrame > maxAgeFrames then
                    stale.Add kvp.Key
            for key in stale do
                let mutable entry = Unchecked.defaultof<TexCacheEntry>
                if st.TexCache.Remove(key, &entry) then
                    let mutable t = entry.Texture
                    Gl.glDeleteTextures(1, &t)

    let flushTexCache (st: GlState) =
        for kvp in st.TexCache do
            let mutable t = kvp.Value.Texture
            Gl.glDeleteTextures(1, &t)
        st.TexCache.Clear()
        if st.ScratchTex <> 0 then
            let mutable t = st.ScratchTex
            Gl.glDeleteTextures(1, &t)
            st.ScratchTex <- 0
            st.ScratchTexW <- 0
            st.ScratchTexH <- 0
        st.ScratchFbs.Clear()

    let captureCurrentFbToTexture (w: int) (h: int) : int =
        let mutable tex = 0
        Gl.glGenTextures(1, &tex)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        Gl.glCopyTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, 0, 0, w, h, 0)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_LINEAR)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_LINEAR)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
        tex

    /// Mutable flag set when softwareFallback writes pixels, cleared each frame by Init.
    /// Used by persistent GL backend's Finish to skip expensive softFb compositing when empty.
    let mutable softFbHasPixels = false

    // Software rasterizer fallback: render command to softFb, composited in Finish
    let softwareFallback (st: GlState) (cmd: Cmd) (m: Matrix3x2) (softFb: Framebuffer) =
        let tmpFb = rentScratchFb st softFb.W softFb.H
        tmpFb.Px.Span.Clear()
        try
            Raster.dispatchWithTransformAA tmpFb m 1 cmd
            let tpx = tmpFb.Px.Span
            let fpx = softFb.Px.Span
            for i = 0 to softFb.Px.Length - 1 do
                let s = tpx.[i]
                if Pixel.a s > 0uy then
                    fpx.[i] <- Raster.blendPx s fpx.[i]
                    softFbHasPixels <- true
        finally
            releaseScratchFb st tmpFb

    let spreadToWrapMode (spread: SpreadMode) =
        match spread with
        | Repeat -> Gl.GL_REPEAT
        | Reflect -> Gl.GL_MIRRORED_REPEAT
        | Pad -> Gl.GL_CLAMP_TO_EDGE

    // Stencil-then-cover with tiling paint shader (GL wrap modes handle tiling)
    let stencilFillContoursTiling (st: GlState) (contours: (float * float) list list) (fillRule: FillRule) (shader: GlslCompiler.ImagePaintShader) (tex: int) (invXform: Matrix3x2) (texW: int) (texH: int) (tileX: SpreadMode) (tileY: SpreadMode) (mvp: float32[]) =
        if contours.IsEmpty then () else

        // Phase 1: write stencil using the solid-color program
        Gl.glUseProgram(st.Program)
        setMVP st mvp
        beginShapeStencil st fillRule

        for contour in contours do
            if contour.Length >= 3 then
                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                let mutable i = 0
                for (x, y) in contour do
                    verts.[i] <- float32 x; verts.[i+1] <- float32 y
                    i <- i + 2
                drawTriangleFan st verts

        // Phase 2: cover with tiling paint shader
        Gl.glUseProgram(shader.Program)
        Gl.glUniformMatrix4fv(shader.LocMVP, 1, false, mvp)
        Gl.glActiveTexture(Gl.GL_TEXTURE0)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        // Set wrap modes per spread
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, spreadToWrapMode tileX)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, spreadToWrapMode tileY)
        if shader.LocTex >= 0 then Gl.glUniform1i(shader.LocTex, 0)
        let invArr =
            [| float32 invXform.M11; float32 invXform.M12; 0.0f; 0.0f
               float32 invXform.M21; float32 invXform.M22; 0.0f; 0.0f
               0.0f; 0.0f; 1.0f; 0.0f
               float32 invXform.DX;  float32 invXform.DY;  0.0f; 1.0f |]
        if shader.LocInvXform >= 0 then Gl.glUniformMatrix4fv(shader.LocInvXform, 1, false, invArr)
        if shader.LocTexSize >= 0 then Gl.glUniform2f(shader.LocTexSize, float32 texW, float32 texH)
        Gl.glEnableVertexAttribArray(shader.LocPos)

        coverShapeStencil st

        let (minX, minY, maxX, maxY) = contourBBox contours
        let coverVerts = rectVerts (minX - 1.0) (minY - 1.0) (maxX - minX + 2.0) (maxY - minY + 2.0)
        uploadVerts st coverVerts
        Gl.glVertexAttribPointer(shader.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, coverVerts.Length / 2)

        // Restore wrap modes and solid-color program
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
        Gl.glUseProgram(st.Program)
        Gl.glEnableVertexAttribArray(st.LocPos)
        Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
        finishShapeStencil st

    /// Unified paint dispatch for stencil-then-cover. Returns true if handled.
    let stencilFillContoursWithPaint (st: GlState) (contours: (float * float) list list) (fillRule: FillRule) (paint: Paint) (mvp: float32[]) : bool =
        match paint with
        | Solid c ->
            stencilFillContours st contours fillRule c mvp
            true
        | ImagePaint (src, xform) ->
            let tex = getOrUploadTexture st src
            let invXform = Matrix3x2.inverse xform
            let shader = GlslCompiler.buildImagePaintShader ()
            stencilFillContoursImage st contours fillRule shader tex invXform src.W src.H mvp
            true
        | TilingPaint (src, xform, tileX, tileY) ->
            let tex = getOrUploadTexture st src
            let invXform = Matrix3x2.inverse xform
            let shader = GlslCompiler.buildTilingPaintShader ()
            stencilFillContoursTiling st contours fillRule shader tex invXform src.W src.H tileX tileY mvp
            true
        | NoPaint -> true
        | _ ->
            match GlslCompiler.buildGradientShader paint with
            | Some shader ->
                stencilFillContoursGradient st contours fillRule shader mvp
                true
            | None -> false

    // ── Bitmap glyph atlas for pixel-perfect small text on GPU ──

    // Atlas growth can happen mid-run. Normalize texels only after packing every glyph.
    let private glyphQuad (verts: float32[]) i x0 y0 x1 y1 x y w h atlasW atlasH =
        let u0, v0 = float32 x / float32 atlasW, float32 y / float32 atlasH
        let u1, v1 = float32 (x + w) / float32 atlasW, float32 (y + h) / float32 atlasH
        let inline vertex j px py u v =
            verts.[i+j] <- px
            verts.[i+j+1] <- py
            verts.[i+j+2] <- u
            verts.[i+j+3] <- v
        vertex 0 x0 y0 u0 v0
        vertex 4 x1 y0 u1 v0
        vertex 8 x1 y1 u1 v1
        vertex 12 x0 y0 u0 v0
        vertex 16 x1 y1 u1 v1
        vertex 20 x0 y1 u0 v1
        i + 24

    type private BitmapGlyphAtlas = {
        mutable Pixels: byte[]
        mutable AtlasW: int; mutable AtlasH: int
        mutable CursorX: int; mutable CursorY: int; mutable RowH: int
        Entries: Collections.Generic.Dictionary<struct (int * int * Matrix3x2), BitmapGlyphEntry>
        mutable Dirty: bool
        mutable TexId: int
        mutable AllocatedAtlasH: int
        mutable DirtyMinY: int
        mutable DirtyMaxY: int
    }

    let private bitmapAtlas : BitmapGlyphAtlas =
        let w, h = 512, 512
        { Pixels = Array.zeroCreate (w * h)
          AtlasW = w; AtlasH = h
          CursorX = 0; CursorY = 0; RowH = 0
          Entries = Collections.Generic.Dictionary()
          Dirty = true; TexId = 0
          AllocatedAtlasH = 0; DirtyMinY = 0; DirtyMaxY = h }

    /// Drop the bitmap glyph atlas's GL texture so it's re-created + re-uploaded in a fresh context.
    /// The CPU-side glyph entries/pixels stay valid (only the GL texture id is per-context); marking
    /// Dirty forces the next DrawGlyphs to re-upload. Without this, the 2nd GL context in a process
    /// binds a texture id from the destroyed 1st context → garbage glyphs + aliased-texture artifacts.
    let private resetBitmapAtlasGl () =
        bitmapAtlas.TexId <- 0
        bitmapAtlas.Dirty <- true
        bitmapAtlas.AllocatedAtlasH <- 0
        bitmapAtlas.DirtyMinY <- 0
        bitmapAtlas.DirtyMaxY <- bitmapAtlas.AtlasH

    let private ensureBitmapGlyph (font: Text.FontData) glyphId (em: Matrix3x2) =
        let key = struct (Text.fontId font, glyphId, em)
        match bitmapAtlas.Entries.TryGetValue(key) with
        | true, e -> Some e
        | _ ->
            let upm = Text.unitsPerEm font
            let transform =
                { em with M11 = em.M11 / upm; M12 = em.M12 / upm
                          M21 = em.M21 / upm; M22 = em.M22 / upm }
            let ppem = sqrt (em.M21 * em.M21 + em.M22 * em.M22)
            match Raster.rasterizeGlyphWith font glyphId ppem 4 (Raster.transformPathSeg transform) with
            | None -> None
            | Some bmp ->
                let atlas = bitmapAtlas
                let gw, gh = bmp.W, bmp.H
                if gw <= 0 || gh <= 0 then None
                else
                    // Shelf packing
                    if atlas.CursorX + gw > atlas.AtlasW then
                        atlas.CursorX <- 0
                        atlas.CursorY <- atlas.CursorY + atlas.RowH
                        atlas.RowH <- 0
                    if atlas.CursorY + gh > atlas.AtlasH then
                        let newH = atlas.AtlasH * 2
                        let newPixels = Array.zeroCreate (atlas.AtlasW * newH)
                        Array.Copy(atlas.Pixels, newPixels, atlas.Pixels.Length)
                        atlas.Pixels <- newPixels
                        atlas.AtlasH <- newH
                    let ax, ay = atlas.CursorX, atlas.CursorY
                    for row = 0 to gh - 1 do
                        Array.Copy(bmp.Alpha, row * gw, atlas.Pixels, (ay + row) * atlas.AtlasW + ax, gw)
                    let entry = {
                        X = ax; Y = ay
                        BearingX = bmp.BearingX; BearingY = bmp.BearingY
                        W = gw; H = gh
                    }
                    atlas.Entries.[key] <- entry
                    atlas.CursorX <- atlas.CursorX + gw
                    atlas.RowH <- max atlas.RowH gh
                    atlas.DirtyMinY <- min atlas.DirtyMinY ay
                    atlas.DirtyMaxY <- max atlas.DirtyMaxY (ay + gh)
                    atlas.Dirty <- true
                    Some entry

    /// Read an offscreen object into premultiplied software pixels. Group
    /// accumulation uses the same per-pixel equations as the raster backend;
    /// drawing the objects themselves still uses the GL command dispatcher.
    let private readTransparencyPixels (fb: Framebuffer) (bytes: byte[]) =
        if bytes.Length > 0 then
            use p = fixed bytes
            Gl.glReadPixels(0, 0, fb.W, fb.H, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, NativeInterop.NativePtr.toNativeInt p)
        let pixels = fb.Px.Span
        for y = 0 to fb.H - 1 do
            let row = (fb.H - 1 - y) * fb.W * 4
            for x = 0 to fb.W - 1 do
                let offset = row + x * 4
                pixels.[y * fb.W + x] <- Pixel.pack bytes.[offset + 2] bytes.[offset + 1] bytes.[offset] bytes.[offset + 3]
    /// Write top-left, packed premultiplied BGRA pixels as bottom-up GL RGBA.
    let private writeTransparencyBytes (fb: Framebuffer) (bytes: byte[]) =
        let pixels = fb.Px.Span
        for y = 0 to fb.H - 1 do
            let row = (fb.H - 1 - y) * fb.W * 4
            for x = 0 to fb.W - 1 do
                let px = pixels.[y * fb.W + x]
                let offset = row + x * 4
                bytes.[offset] <- Pixel.r px
                bytes.[offset + 1] <- Pixel.g px
                bytes.[offset + 2] <- Pixel.b px
                bytes.[offset + 3] <- Pixel.a px

    let private uploadTransparencyPixels (fb: Framebuffer) (bytes: byte[]) =
        writeTransparencyBytes fb bytes
        let mutable texture = 0
        Gl.glGenTextures(1, &texture)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, texture)
        use p = fixed bytes
        let ptr = if bytes.Length > 0 then NativeInterop.NativePtr.toNativeInt p else nativeint 0
        Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, fb.W, fb.H, 0, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, ptr)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_NEAREST)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_NEAREST)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
        texture

    /// Reuse a persistent scratch texture + row-flip copy for GL_BGRA uploads, avoiding
    /// per-frame glGenTextures/glDeleteTextures and BGRA->RGBA byte swizzles.
    let private uploadTopDownToScratchTex (st: GlState) (fb: Framebuffer) : int =
        let w, h = fb.W, fb.H
        let needAlloc = st.ScratchTex = 0 || st.ScratchTexW <> w || st.ScratchTexH <> h
        if st.ScratchTex = 0 then
            let mutable t = 0
            Gl.glGenTextures(1, &t)
            st.ScratchTex <- t
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, st.ScratchTex)
        if needAlloc then
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_NEAREST)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_NEAREST)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
            st.ScratchTexW <- w
            st.ScratchTexH <- h
        let bytes = ensureScratchBytes st (w * h * 4)
        let mutable uploadedBgra = false
        if st.BgraUploadSupported >= 0 then
            if st.BgraUploadSupported = 0 then Gl.glGetError() |> ignore
            // Flip rows in bulk (1 row memcpy per scanline, ZERO per-pixel BGRA->RGBA swizzle)
            let srcU32 = fb.Px.Span
            let dstU32 = MemoryMarshal.Cast<byte, uint32>(Span<byte>(bytes, 0, w * h * 4))
            for y = 0 to h - 1 do
                srcU32.Slice(y * w, w).CopyTo(dstU32.Slice((h - 1 - y) * w, w))
            do
                use p = fixed bytes
                let ptr = if bytes.Length > 0 then NativeInterop.NativePtr.toNativeInt p else nativeint 0
                if needAlloc then
                    Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_BGRA_EXT, w, h, 0, Gl.GL_BGRA_EXT, Gl.GL_UNSIGNED_BYTE, ptr)
                else
                    Gl.glTexSubImage2D(Gl.GL_TEXTURE_2D, 0, 0, 0, w, h, Gl.GL_BGRA_EXT, Gl.GL_UNSIGNED_BYTE, ptr)
            if st.BgraUploadSupported = 0 then
                if Gl.glGetError() = 0 then
                    st.BgraUploadSupported <- 1
                    uploadedBgra <- true
                else
                    st.BgraUploadSupported <- -1
            else uploadedBgra <- true
        if not uploadedBgra then
            writeTransparencyBytes fb bytes
            use p = fixed bytes
            let ptr = if bytes.Length > 0 then NativeInterop.NativePtr.toNativeInt p else nativeint 0
            if needAlloc then
                Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, w, h, 0, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, ptr)
            else
                Gl.glTexSubImage2D(Gl.GL_TEXTURE_2D, 0, 0, 0, w, h, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, ptr)
        st.ScratchTex

    /// CPU callbacks use the same full-frame, top-left BGRA PixelPass contract
    /// as Raster. Keep adjacent passes on the CPU and upload only at the next
    /// GPU pass (or the final composite).
    let private runCustomPass w h sourceFbo hasPending (pending: uint32[]) (bytes: byte[]) (pass: PixelPass) =
        if not hasPending then
            let pixels = Array.zeroCreate<uint32> (w * h)
            let buffer = Array.zeroCreate<byte> (w * h * 4)
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, sourceFbo)
            readTransparencyPixels (Framebuffer.ofArray pixels w h) buffer
            pass w h pixels, buffer
        else
            pass w h pending, bytes

    let private flushCustomPixels texture w h hasPending (pixels: uint32[]) (bytes: byte[]) =
        if hasPending then
            writeTransparencyBytes (Framebuffer.ofArray pixels w h) bytes
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, texture)
            if bytes.Length > 0 then
                use p = fixed bytes
                Gl.glTexSubImage2D(Gl.GL_TEXTURE_2D, 0, 0, 0, w, h, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, NativeInterop.NativePtr.toNativeInt p)
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)


    let rec renderToOffscreen (st: GlState) (orthoBase: float32[]) (m: Matrix3x2) (softFb: Framebuffer) (cmds: Cmd list) (w: int) (h: int) : OffscreenTarget =
        let savedFbo = st.ActiveFbo
        let savedClips = st.ActiveClips
        let clipActive = Gl.glIsEnabled(Gl.GL_STENCIL_TEST) <> 0uy
        let target = acquireFbo st.FboPool
        st.ActiveFbo <- target.Fbo
        st.ActiveClips <- []
        try
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, target.Fbo)
            Gl.glViewport(0, 0, w, h)
            Gl.glClearColor(0.0f, 0.0f, 0.0f, 0.0f)
            Gl.glClear(Gl.GL_COLOR_BUFFER_BIT ||| Gl.GL_STENCIL_BUFFER_BIT)
            // Parent stencil belongs to its FBO. Render an un-clipped layer;
            // the parent clip is applied when the layer is composited.
            Gl.glDisable(Gl.GL_STENCIL_TEST)
            Gl.glUseProgram(st.Program)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            Gl.glEnableVertexAttribArray(st.LocPos)
            Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
            cmds |> List.iter (dispatch st orthoBase m softFb)
            st.ActiveFbo <- savedFbo
            st.ActiveClips <- savedClips
            restoreParentStencil clipActive
            target
        with _ ->
            st.ActiveFbo <- savedFbo
            st.ActiveClips <- savedClips
            releaseFbo st.FboPool target
            restoreMainState st
            restoreParentStencil clipActive
            reraise()

    and dispatch (st: GlState) (orthoBase: float32[]) (m: Matrix3x2) (softFb: Framebuffer) (cmd: Cmd) =
        let mvp = transformToMat4 m orthoBase
        match cmd with
        | WithShape (_, cmds) -> cmds |> List.iter (dispatch st orthoBase m softFb)
        | DamagePatch (_, _, _, _, fallback) ->
            fallback.Value |> List.iter (dispatch st orthoBase m softFb)
        | RetainedGlesLayer (bounds, layer) ->
            let frame =
                { Bounds = bounds
                  Transform = m
                  Projection = mvp
                  ViewportWidth = st.W
                  ViewportHeight = st.H
                  Framebuffer = st.ActiveFbo
                  ContextId = st.Egl.Context }
            try layer.Render frame
            finally
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
                Gl.glViewport(0, 0, st.W, st.H)
                restoreMainState st
        | Clear c ->
            if st.ActiveClips.IsEmpty then
                let pm = Color.toPremul c
                Gl.glClearColor(float32 pm.R / 255.0f, float32 pm.G / 255.0f, float32 pm.B / 255.0f, float32 pm.A / 255.0f)
                Gl.glClear(Gl.GL_COLOR_BUFFER_BIT)
            else
                // glClear ignores stencil; replace only the active clip region.
                setMVP st orthoBase
                setColor st c
                Gl.glDisable(Gl.GL_BLEND)
                let rv = st.RectScratch
                let mutable at = 0
                Virgl.rectangle 0.0f 0.0f (float32 st.W) (float32 st.H) (fun px py ->
                    rv.[at] <- px
                    rv.[at + 1] <- py
                    at <- at + 2)
                uploadVertsRange st rv 12
                Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)
                Gl.glEnable(Gl.GL_BLEND)
            // Keep softFb transparent - only software fallback commands write to it

        | FillRect (r, c) ->
            setMVP st mvp
            setColor st c
            let rv = st.RectScratch
            let mutable at = 0
            Virgl.rectangle (float32 r.Pos.X) (float32 r.Pos.Y) (float32 (r.Pos.X + r.Size.X)) (float32 (r.Pos.Y + r.Size.Y)) (fun px py ->
                rv.[at] <- px
                rv.[at + 1] <- py
                at <- at + 2)
            uploadVertsRange st rv 12
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)

        | ShaderFill (r, expr) ->
            let shader = GlslCompiler.buildShaderFill expr
            Gl.glUseProgram(shader.Program)
            Gl.glUniformMatrix4fv(shader.LocMVP, 1, false, mvp)
            Gl.glEnableVertexAttribArray(shader.LocPos)
            let verts = rectVerts (float r.Pos.X) (float r.Pos.Y) (float r.Size.X) (float r.Size.Y)
            uploadVerts st verts
            Gl.glVertexAttribPointer(shader.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, verts.Length / 2)
            // Restore solid-color program
            Gl.glUseProgram(st.Program)
            Gl.glEnableVertexAttribArray(st.LocPos)
            Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)

        | StrokeRect (r, c, w) ->
            setMVP st mvp
            setColor st c
            Gl.glLineWidth(float32 (max 1.0 (float w)))
            let x0, y0 = float32 (float r.Pos.X), float32 (float r.Pos.Y)
            let x1, y1 = x0 + float32 (float r.Size.X), y0 + float32 (float r.Size.Y)
            drawLineLoop st [| x0;y0; x1;y0; x1;y1; x0;y1 |]

        | FillCircle (center, radius, c) ->
            // Use polygon path + stencil fill to match software rasterizer's circleToPath
            let n = 64
            let step = 2.0 * Math.PI / float n
            let cx, cy, r = float center.X, float center.Y, float radius
            let segs =
                [ yield MoveTo (vec2 (cx + r) cy)
                  for i = 1 to n - 1 do
                      let a = float i * step
                      yield LineTo (vec2 (cx + r * cos a) (cy + r * sin a))
                  yield Close ]
            let contours = Raster.flattenPath segs
            stencilFillContours st contours EvenOdd c mvp

        | FillTri (a, b, c, col) ->
            setMVP st mvp
            setColor st col
            let verts = [| float32 (float a.X); float32 (float a.Y)
                           float32 (float b.X); float32 (float b.Y)
                           float32 (float c.X); float32 (float c.Y) |]
            drawTriangles st verts

        | Line (a, b, c, w) ->
            setMVP st mvp
            setColor st c
            Gl.glLineWidth(float32 (max 1.0 (float w)))
            let verts = [| float32 (float a.X); float32 (float a.Y)
                           float32 (float b.X); float32 (float b.Y) |]
            drawLines st verts

        | FillPath (segs, paint, fillRule) ->
            let contours = Raster.flattenPath segs
            if not (stencilFillContoursWithPaint st contours fillRule paint mvp) then
                softwareFallback st cmd m softFb

        | StrokePath (segs, style) ->
            let outlineStyle = Raster.hairlineStyleInUserSpace m style
            let contours = Raster.flattenStrokePath segs
            let allOutline = ResizeArray<PathSeg>()
            for contour, closed in contours do
                let dashed = Raster.strokeDashes contour closed (style.DashArray |> List.map float) (float style.DashOffset)
                for sub, subClosed in dashed do allOutline.AddRange(Raster.expandStroke sub subClosed outlineStyle)
            let outlineContours = Raster.flattenPath (Seq.toList allOutline)
            if not (stencilFillContoursWithPaint st outlineContours EvenOdd style.Paint mvp) then
                softwareFallback st cmd m softFb

        | Group (xform, opacity, children) ->
            if opacity < 1.0 / 255.0 then () else
            let combined = Matrix3x2.multiply xform m
            if opacity >= 1.0 - 1e-6 then
                children |> List.iter (dispatch st orthoBase combined softFb)
            else
                // Render children to offscreen, then composite with opacity shader
                let target = renderToOffscreen st orthoBase combined softFb children st.W st.H
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
                Gl.glViewport(0, 0, st.W, st.H)
                let opacityShader = GlslCompiler.buildOpacityShader opacity
                drawFullscreenQuad opacityShader target.Texture 0
                releaseFbo st.FboPool target
                restoreMainState st
        | ColorManagedGroup4 _ ->
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            let bytes = ensureScratchBytes st (st.W * st.H * 4)
            let backdrop = rentScratchFb st st.W st.H
            let scratch = rentScratchFb st st.W st.H
            try
                let backdropArr =
                    match Framebuffer.tryGetArray backdrop with
                    | Some arr -> arr
                    | None -> invalidOp "Expected array-backed scratch framebuffer"
                readTransparencyPixels backdrop bytes
                let clipActive = Gl.glIsEnabled(Gl.GL_STENCIL_TEST) <> 0uy
                if softFbHasPixels then
                    let pending = softFb.Px.Span
                    let dst = backdrop.Px.Span
                    for i = 0 to softFb.Px.Length - 1 do
                        if Pixel.a pending.[i] > 0uy then
                            dst.[i] <- Raster.blendPx pending.[i] dst.[i]
                    pending.Clear()
                    Gl.glDisable(Gl.GL_STENCIL_TEST)
                    Gl.glDisable(Gl.GL_BLEND)
                    let texture = uploadTopDownToScratchTex st backdrop
                    drawFullscreenQuad (GlslCompiler.buildPassthroughShader ()) texture 0
                    restoreMainState st
                    softFbHasPixels <- false
                Gl.glDisable(Gl.GL_STENCIL_TEST)
                let renderObject commands : ComponentCompositor.RasterRect =
                    scratch.Px.Span.Clear()
                    let target = renderToOffscreen st orthoBase m scratch commands st.W st.H
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, target.Fbo)
                    let outArr = Array.zeroCreate<uint32> (st.W * st.H)
                    let output = Framebuffer.ofArray outArr st.W st.H
                    readTransparencyPixels output bytes
                    let dest = output.Px.Span
                    let fallback = scratch.Px.Span
                    for i = 0 to output.Px.Length - 1 do
                        if Pixel.a fallback.[i] > 0uy then
                            dest.[i] <- Raster.blendPx fallback.[i] dest.[i]
                    releaseFbo st.FboPool target
                    Gl.glDisable(Gl.GL_STENCIL_TEST)
                    restoreMainState st
                    { ComponentCompositor.RasterRect.X = 0; Y = 0; Width = st.W; Height = st.H; Pixels = outArr }
                let bounds _ : ComponentCompositor.Bounds = { X = 0; Y = 0; Width = st.W; Height = st.H }
                // Compose directly in-place into backdropArr (zero ToArray / CopyTo round-trips)
                ComponentCompositor.render st.W st.H backdropArr renderObject bounds cmd
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
                restoreParentStencil clipActive
                let texture = uploadTopDownToScratchTex st backdrop
                Gl.glDisable(Gl.GL_BLEND)
                drawFullscreenQuad (GlslCompiler.buildPassthroughShader ()) texture 0
                restoreMainState st
            finally
                releaseScratchFb st scratch
                releaseScratchFb st backdrop
        | Components4 _ ->
            invalidOp "Components4 requires a four-component transparency group"
        | TransparencyGroup _
        | ColorManagedGroup _ ->
            let conversion, isolated, knockout, opacity, mode, maskCmds, children =
                match cmd with
                | TransparencyGroup (isolated, knockout, opacity, mode, maskCmds, children) ->
                    None, isolated, knockout, opacity, mode, maskCmds, children
                | ColorManagedGroup (conversion, isolated, knockout, opacity, mode, maskCmds, children) ->
                    Some conversion, isolated, knockout, opacity, mode, maskCmds, children
                | _ -> failwith "Expected a transparency group"
            if opacity > 0.0 && not children.IsEmpty then
                // Keep the unmodified parent backdrop throughout object composition.
                // In particular, a nonisolated group cannot be rendered on transparent
                // and subsequently blended onto the parent's changed framebuffer.
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
                let pixels = ensureScratchBytes st (st.W * st.H * 4)
                let backdrop = rentScratchFb st st.W st.H
                let mutable convertedOpt : Framebuffer option = None
                let mutable groupOpt : Framebuffer option = None
                let mutable alphaOpt : Framebuffer option = None
                let mutable scratchOpt : Framebuffer option = None
                let mutable sourceOpt : Framebuffer option = None
                let mutable shapeOpt : Framebuffer option = None
                let mutable candidateOpt : Framebuffer option = None
                let mutable maskOpt : Framebuffer option = None
                try
                    readTransparencyPixels backdrop pixels
                    let clipActive = Gl.glIsEnabled(Gl.GL_STENCIL_TEST) <> 0uy
                    // A preceding software-fallback draw is logically part of this
                    // group's initial backdrop, even though the GL backend normally
                    // defers those pixels until Finish. Flush it before processing
                    // objects so ordering and nonisolation remain correct.
                    if softFbHasPixels then
                        let pending = softFb.Px.Span
                        let backdropPx = backdrop.Px.Span
                        let mutable anyPending = false
                        for i = 0 to softFb.Px.Length - 1 do
                            if Pixel.a pending.[i] > 0uy then
                                backdropPx.[i] <- Raster.blendPx pending.[i] backdropPx.[i]
                                anyPending <- true
                        if anyPending then
                            pending.Clear()
                            Gl.glDisable(Gl.GL_STENCIL_TEST)
                            Gl.glDisable(Gl.GL_BLEND)
                            let texture = uploadTopDownToScratchTex st backdrop
                            drawFullscreenQuad (GlslCompiler.buildPassthroughShader ()) texture 0
                            restoreMainState st
                        softFbHasPixels <- false
                    // The parent stays in its own working space. Only nonisolated
                    // groups need a converted, immutable copy for object composition
                    // and subsequent source extraction.
                    let groupBackdrop =
                        match conversion with
                        | Some value when not isolated ->
                            let converted = rentScratchFb st st.W st.H
                            convertedOpt <- Some converted
                            let parentPixels = backdrop.Px.Span
                            let groupPixels = converted.Px.Span
                            for i = 0 to backdrop.Px.Length - 1 do
                                groupPixels.[i] <- Raster.convertTransparencyPixel value.ToGroup parentPixels.[i]
                            converted
                        | _ -> backdrop

                    let group = rentScratchFb st st.W st.H
                    groupOpt <- Some group
                    if isolated then group.Px.Span.Clear()
                    else groupBackdrop.Px.Span.CopyTo(group.Px.Span)
                    let alpha =
                        if isolated && not knockout then group
                        else
                            let a = rentScratchFb st st.W st.H
                            alphaOpt <- Some a
                            a.Px.Span.Clear()
                            a
                    let scratch = rentScratchFb st st.W st.H
                    scratchOpt <- Some scratch
                    // The parent clip stencil belongs to the parent FBO; offscreen
                    // children must begin with an independent, empty stencil.
                    Gl.glDisable(Gl.GL_STENCIL_TEST)
                    let renderObject commands destination =
                        scratch.Px.Span.Clear()
                        let target = renderToOffscreen st orthoBase m scratch commands st.W st.H
                        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, target.Fbo)
                        readTransparencyPixels destination pixels
                        let dest = destination.Px.Span
                        let fallback = scratch.Px.Span
                        for i = 0 to destination.Px.Length - 1 do
                            if Pixel.a fallback.[i] > 0uy then
                                dest.[i] <- Raster.blendPx fallback.[i] dest.[i]
                        releaseFbo st.FboPool target
                        Gl.glDisable(Gl.GL_STENCIL_TEST)
                        restoreMainState st
                    if isolated && not knockout then
                        renderObject (children |> List.collect Raster.transparencyObjects) group
                    else
                        let source = rentScratchFb st st.W st.H
                        sourceOpt <- Some source
                        let shape =
                            if knockout then
                                let s = rentScratchFb st st.W st.H
                                shapeOpt <- Some s
                                Some s
                            else None
                        let renderOnBackdrop obj (candidate: Framebuffer) =
                            scratch.Px.Span.Clear()
                            let savedFbo = st.ActiveFbo
                            let target = acquireFbo st.FboPool
                            let savedClips = st.ActiveClips
                            st.ActiveFbo <- target.Fbo
                            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, target.Fbo)
                            st.ActiveClips <- []
                            Gl.glViewport(0, 0, st.W, st.H)
                            Gl.glClearColor(0.0f, 0.0f, 0.0f, 0.0f)
                            Gl.glClear(Gl.GL_COLOR_BUFFER_BIT ||| Gl.GL_STENCIL_BUFFER_BIT)
                            Gl.glDisable(Gl.GL_STENCIL_TEST)
                            Gl.glDisable(Gl.GL_BLEND)
                            let texture = uploadTopDownToScratchTex st candidate
                            drawFullscreenQuad (GlslCompiler.buildPassthroughShader ()) texture 0
                            restoreMainState st
                            try dispatch st orthoBase m scratch obj
                            finally st.ActiveClips <- savedClips
                            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, target.Fbo)
                            readTransparencyPixels candidate pixels
                            let dest = candidate.Px.Span
                            let fallback = scratch.Px.Span
                            for i = 0 to candidate.Px.Length - 1 do
                                if Pixel.a fallback.[i] > 0uy then
                                    dest.[i] <- Raster.blendPx fallback.[i] dest.[i]
                            st.ActiveFbo <- savedFbo
                            releaseFbo st.FboPool target
                            Gl.glDisable(Gl.GL_STENCIL_TEST)
                            restoreMainState st
                        for child in children do
                            for obj in Raster.transparencyObjects child do
                                let sourceCmd, objectMode = Raster.transparencyObjectBlend obj
                                renderObject [sourceCmd] source
                                match shape with
                                | Some shapeFb -> renderObject [Cmd.shapeOf obj] shapeFb
                                | None -> ()
                                if Raster.transparencyNeedsBackdrop obj then
                                    let candidateFb =
                                        match candidateOpt with
                                        | Some value -> value
                                        | None ->
                                            let value = rentScratchFb st st.W st.H
                                            candidateOpt <- Some value
                                            value
                                    if knockout then
                                        if isolated then candidateFb.Px.Span.Clear()
                                        else groupBackdrop.Px.Span.CopyTo(candidateFb.Px.Span)
                                    else group.Px.Span.CopyTo(candidateFb.Px.Span)
                                    renderOnBackdrop obj candidateFb
                                    Raster.accumulateTransparencyCandidate group alpha groupBackdrop candidateFb source shape isolated
                                else
                                    Raster.accumulateTransparencyObject group alpha groupBackdrop source shape isolated objectMode
                    let mask =
                        match maskCmds with
                        | Some commands ->
                            let maskFb = rentScratchFb st st.W st.H
                            maskOpt <- Some maskFb
                            // Mask commands form a single transparency image.
                            renderObject commands maskFb
                            Some maskFb
                        | None -> None
                    Raster.finishTransparencyGroup backdrop group alpha mask isolated opacity mode conversion groupBackdrop
                    // Replace the parent with its original backdrop plus exactly one
                    // group composite (not one composite per child).
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
                    restoreParentStencil clipActive
                    let texture = uploadTopDownToScratchTex st backdrop
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad (GlslCompiler.buildPassthroughShader ()) texture 0
                    restoreMainState st
                finally
                    match maskOpt with Some f -> releaseScratchFb st f | None -> ()
                    match candidateOpt with Some f -> releaseScratchFb st f | None -> ()
                    match shapeOpt with Some f -> releaseScratchFb st f | None -> ()
                    match sourceOpt with Some f -> releaseScratchFb st f | None -> ()
                    match scratchOpt with Some f -> releaseScratchFb st f | None -> ()
                    match alphaOpt with Some f -> releaseScratchFb st f | None -> ()
                    match groupOpt with Some f -> releaseScratchFb st f | None -> ()
                    match convertedOpt with Some f -> releaseScratchFb st f | None -> ()
                    releaseScratchFb st backdrop


        | FillRoundedRect (r, cr, c) ->
            // Build path with ArcTo segments, flatten, stencil fill
            let x0, y0 = float r.Pos.X, float r.Pos.Y
            let w, h = float r.Size.X, float r.Size.Y
            let cr = float cr |> min (w/2.0) |> min (h/2.0) |> max 0.0
            let segs =
                [ MoveTo (vec2 (x0 + cr) y0)
                  LineTo (vec2 (x0 + w - cr) y0)
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + w) (y0 + cr))
                  LineTo (vec2 (x0 + w) (y0 + h - cr))
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + w - cr) (y0 + h))
                  LineTo (vec2 (x0 + cr) (y0 + h))
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 x0 (y0 + h - cr))
                  LineTo (vec2 x0 (y0 + cr))
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + cr) y0)
                  Close ]
            let contours = Raster.flattenPath segs
            stencilFillContours st contours EvenOdd c mvp

        | StrokeRoundedRect (r, cr, style) ->
            let x0, y0 = float r.Pos.X, float r.Pos.Y
            let w, h = float r.Size.X, float r.Size.Y
            let cr = float cr |> min (w/2.0) |> min (h/2.0) |> max 0.0
            let segs =
                [ MoveTo (vec2 (x0 + cr) y0)
                  LineTo (vec2 (x0 + w - cr) y0)
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + w) (y0 + cr))
                  LineTo (vec2 (x0 + w) (y0 + h - cr))
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + w - cr) (y0 + h))
                  LineTo (vec2 (x0 + cr) (y0 + h))
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 x0 (y0 + h - cr))
                  LineTo (vec2 x0 (y0 + cr))
                  ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + cr) y0)
                  Close ]
            let outlineStyle = Raster.hairlineStyleInUserSpace m style
            let contours = Raster.flattenStrokePath segs
            let allOutline = ResizeArray<PathSeg>()
            for contour, closed in contours do
                let dashed = Raster.strokeDashes contour closed (style.DashArray |> List.map float) (float style.DashOffset)
                for sub, subClosed in dashed do allOutline.AddRange(Raster.expandStroke sub subClosed outlineStyle)
            let outlineContours = Raster.flattenPath (Seq.toList allOutline)
            if not (stencilFillContoursWithPaint st outlineContours EvenOdd style.Paint mvp) then
                softwareFallback st cmd m softFb

        | FillRoundedRect4 (r, tl, tr, br, bl, c) ->
            let segs = Raster.roundedRectPath4 r tl tr br bl
            let contours = Raster.flattenPath segs
            stencilFillContours st contours EvenOdd c mvp

        | StrokeRoundedRect4 (r, tl, tr, br, bl, style) ->
            let outlineStyle = Raster.hairlineStyleInUserSpace m style
            let segs = Raster.roundedRectPath4 r tl tr br bl
            let contours = Raster.flattenStrokePath segs
            let allOutline = ResizeArray<PathSeg>()
            for contour, closed in contours do
                let dashed = Raster.strokeDashes contour closed (style.DashArray |> List.map float) (float style.DashOffset)
                for sub, subClosed in dashed do allOutline.AddRange(Raster.expandStroke sub subClosed outlineStyle)
            let outlineContours = Raster.flattenPath (Seq.toList allOutline)
            if not (stencilFillContoursWithPaint st outlineContours EvenOdd style.Paint mvp) then
                softwareFallback st cmd m softFb

        | DrawImageReduced (src, srcRect, dstRect, smooth) ->
            let filtered, filteredRect = ImageReduction.prepare src srcRect dstRect m
            dispatch st orthoBase m softFb (DrawImage (filtered, filteredRect, dstRect, smooth))
            // A filtered framebuffer is transient. Do not retain a new texture on
            // every frame in the persistent backend's source-image cache.
            if not (obj.ReferenceEquals(filtered, src)) then
                releaseTransientTexture st filtered

        | DrawImage (src, srcRect, dstRect, smooth) ->
            let tex = getOrUploadTexture st src
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
            let filter = if smooth then Gl.GL_LINEAR else Gl.GL_NEAREST
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, filter)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, filter)
            // Compute UV coords from srcRect (normalized to source dimensions)
            let u0 = float32 (float srcRect.Pos.X / float src.W)
            let v0 = float32 (float srcRect.Pos.Y / float src.H)
            let u1 = float32 ((float srcRect.Pos.X + float srcRect.Size.X) / float src.W)
            let v1 = float32 ((float srcRect.Pos.Y + float srcRect.Size.Y) / float src.H)
            // Vertex positions from dstRect
            let x0 = float32 (float dstRect.Pos.X)
            let y0 = float32 (float dstRect.Pos.Y)
            let x1 = float32 (float dstRect.Pos.X + float dstRect.Size.X)
            let y1 = float32 (float dstRect.Pos.Y + float dstRect.Size.Y)
            let quadVerts = st.VertScratch
            quadVerts.[0] <- x0; quadVerts.[1] <- y0; quadVerts.[2] <- u0; quadVerts.[3] <- v0
            quadVerts.[4] <- x1; quadVerts.[5] <- y0; quadVerts.[6] <- u1; quadVerts.[7] <- v0
            quadVerts.[8] <- x1; quadVerts.[9] <- y1; quadVerts.[10] <- u1; quadVerts.[11] <- v1
            quadVerts.[12] <- x0; quadVerts.[13] <- y0; quadVerts.[14] <- u0; quadVerts.[15] <- v0
            quadVerts.[16] <- x1; quadVerts.[17] <- y1; quadVerts.[18] <- u1; quadVerts.[19] <- v1
            quadVerts.[20] <- x0; quadVerts.[21] <- y1; quadVerts.[22] <- u0; quadVerts.[23] <- v1
            let texShader = GlslCompiler.buildTexturedQuadShader ()
            Gl.glUseProgram(texShader.Program)
            Gl.glUniformMatrix4fv(texShader.LocMVP, 1, false, mvp)
            Gl.glActiveTexture(Gl.GL_TEXTURE0)
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
            if texShader.LocTex0 >= 0 then Gl.glUniform1i(texShader.LocTex0, 0)
            if texShader.LocOpacity >= 0 then Gl.glUniform1f(texShader.LocOpacity, 1.0f)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            do
                use p = fixed quadVerts
                Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (24 * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
            Gl.glEnableVertexAttribArray(texShader.LocPos)
            if texShader.LocUV >= 0 then Gl.glEnableVertexAttribArray(texShader.LocUV)
            Gl.glVertexAttribPointer(texShader.LocPos, 2, Gl.GL_FLOAT, false, 16, nativeint 0)
            if texShader.LocUV >= 0 then Gl.glVertexAttribPointer(texShader.LocUV, 2, Gl.GL_FLOAT, false, 16, nativeint 8)
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)
            if texShader.LocUV >= 0 then Gl.glDisableVertexAttribArray(texShader.LocUV)
            restoreMainState st

        | BoxShadow (r, offsetX, offsetY, blurRadius, spread, color, inset, cornerRadius) ->
            let spreadF = float spread
            // Compute shadow rect (expand/contract by spread, pre-apply offset)
            let shadowRect =
                if inset then
                    rect (float r.Pos.X + spreadF) (float r.Pos.Y + spreadF) (float r.Size.X - 2.0 * spreadF) (float r.Size.Y - 2.0 * spreadF)
                else
                    rect (float r.Pos.X - spreadF + offsetX) (float r.Pos.Y - spreadF + offsetY) (float r.Size.X + 2.0 * spreadF) (float r.Size.Y + 2.0 * spreadF)
            let shadowCr =
                match cornerRadius with
                | Some cr ->
                    let adj = if inset then float cr - spreadF else float cr + spreadF
                    max 0.0 adj
                | None -> 0.0
            // Build shadow shape path
            let shadowSegs =
                if shadowCr > 0.0 then Raster.roundedRectPath shadowRect (shadowCr * 1.0<px>)
                else
                    let sx0 = float shadowRect.Pos.X
                    let sy0 = float shadowRect.Pos.Y
                    let sw = float shadowRect.Size.X
                    let sh = float shadowRect.Size.Y
                    [ MoveTo (vec2 sx0 sy0); LineTo (vec2 (sx0 + sw) sy0); LineTo (vec2 (sx0 + sw) (sy0 + sh)); LineTo (vec2 sx0 (sy0 + sh)); Close ]
            let shadowContours = Raster.flattenPath shadowSegs
            // Step 1: Render solid color fill to offscreen FBO
            let savedFbo = st.ActiveFbo
            let savedClips = st.ActiveClips
            let shadowTarget = acquireFbo st.FboPool
            st.ActiveFbo <- shadowTarget.Fbo
            st.ActiveClips <- []
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, shadowTarget.Fbo)
            Gl.glViewport(0, 0, st.W, st.H)
            Gl.glClearColor(0.0f, 0.0f, 0.0f, 0.0f)
            Gl.glClear(Gl.GL_COLOR_BUFFER_BIT ||| Gl.GL_STENCIL_BUFFER_BIT)
            Gl.glUseProgram(st.Program)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            Gl.glEnableVertexAttribArray(st.LocPos)
            Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
            // For inset, apply offset to the shadow shape via transform
            let shadowMvp =
                if inset then
                    let offsetM = { Matrix3x2.identity with DX = offsetX; DY = offsetY }
                    let combined = Matrix3x2.multiply offsetM m
                    transformToMat4 combined orthoBase
                else
                    mvp
            stencilFillContours st shadowContours EvenOdd color shadowMvp
            // Step 2: Apply 6-pass separable blur
            let mutable currentTarget = shadowTarget
            let mutable tempTargets = [shadowTarget]
            if blurRadius > 0 then
                let hShader = GlslCompiler.buildHBlurShader blurRadius st.W
                let vShader = GlslCompiler.buildVBlurShader blurRadius st.H
                for _ = 1 to 3 do
                    let hT = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, hT.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad hShader currentTarget.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    currentTarget <- hT
                    tempTargets <- hT :: tempTargets
                    let vT = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, vT.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad vShader currentTarget.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    currentTarget <- vT
                    tempTargets <- vT :: tempTargets
            // Step 3: Stencil-mask with original rect path
            st.ActiveFbo <- savedFbo
            st.ActiveClips <- savedClips
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, savedFbo)
            // Build original rect path for clip mask
            let origSegs =
                match cornerRadius with
                | Some cr -> Raster.roundedRectPath r cr
                | None ->
                    let ox0 = float r.Pos.X
                    let oy0 = float r.Pos.Y
                    let ow = float r.Size.X
                    let oh = float r.Size.Y
                    [ MoveTo (vec2 ox0 oy0); LineTo (vec2 (ox0 + ow) oy0); LineTo (vec2 (ox0 + ow) (oy0 + oh)); LineTo (vec2 ox0 (oy0 + oh)); Close ]
            let origContours = Raster.flattenPath origSegs
            // Transform to screen space for stencil
            let transformedOrigContours =
                origContours |> List.map (fun c ->
                    c |> List.map (fun (x, y) ->
                        let tx = m.M11 * x + m.M21 * y + m.DX
                        let ty = m.M12 * x + m.M22 * y + m.DY
                        (tx, ty)))
            // Restore main FBO for compositing
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            Gl.glUseProgram(st.Program)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            Gl.glEnableVertexAttribArray(st.LocPos)
            Gl.glVertexAttribPointer(st.LocPos, 2, Gl.GL_FLOAT, false, 0, nativeint 0)
            // Write original rect to stencil
            let identityMvp = orthoBase
            setMVP st identityMvp
            beginShapeStencil st EvenOdd
            for contour in transformedOrigContours do
                if contour.Length >= 3 then
                    let verts = Array.zeroCreate<float32> (contour.Length * 2)
                    let mutable i = 0
                    for (x, y) in contour do verts.[i] <- float32 x; verts.[i+1] <- float32 y; i <- i + 2
                    drawTriangleFan st verts
            // Step 4: Composite blurred shadow where stencil test passes
            Gl.glColorMask(true, true, true, true)
            // Outset: clip minus the shape; inset: clip intersect the shape.
            if inset then
                if st.ActiveClips.IsEmpty then Gl.glStencilFunc(Gl.GL_NOTEQUAL, 0, 0xFF)
                else Gl.glStencilFunc(Gl.GL_LESS, 0x80, 0xFF)
            else
                if st.ActiveClips.IsEmpty then Gl.glStencilFunc(Gl.GL_EQUAL, 0, 0xFF)
                else Gl.glStencilFunc(Gl.GL_EQUAL, 0x80, 0xFF)
            Gl.glStencilOp(Gl.GL_KEEP, Gl.GL_KEEP, Gl.GL_ZERO)
            let passthrough = GlslCompiler.buildPassthroughShader ()
            drawFullscreenQuad passthrough currentTarget.Texture 0
            finishShapeStencil st
            // Cleanup
            for t in tempTargets do releaseFbo st.FboPool t
            restoreMainState st

        | DrawBorder (r, top, right, bottom, left, tl, tr, br, bl) ->
            // For solid borders, render natively via stencil. Others fall back to software.
            let allSolid =
                (top.Style = NoBorder || top.Style = BorderSolid) &&
                (right.Style = NoBorder || right.Style = BorderSolid) &&
                (bottom.Style = NoBorder || bottom.Style = BorderSolid) &&
                (left.Style = NoBorder || left.Style = BorderSolid)
            if allSolid then
                let x0 = float r.Pos.X
                let y0 = float r.Pos.Y
                let w = float r.Size.X
                let h = float r.Size.Y
                let tw = float top.Width
                let rw = float right.Width
                let bw = float bottom.Width
                let lw = float left.Width
                // Outer path
                let outerSegs = Raster.roundedRectPath4 r tl tr br bl
                let outerContours = Raster.flattenPath outerSegs
                // Inner path
                let ftl = float tl * min 1.0 (min (w / (max 1e-10 (float tl + float tr))) (h / (max 1e-10 (float tl + float bl))))
                let ftr = float tr * min 1.0 (min (w / (max 1e-10 (float tl + float tr))) (h / (max 1e-10 (float tr + float br))))
                let fbr = float br * min 1.0 (min (w / (max 1e-10 (float bl + float br))) (h / (max 1e-10 (float tr + float br))))
                let fbl = float bl * min 1.0 (min (w / (max 1e-10 (float bl + float br))) (h / (max 1e-10 (float tl + float bl))))
                let innerTl = max 0.0 (ftl - max tw lw)
                let innerTr = max 0.0 (ftr - max tw rw)
                let innerBr = max 0.0 (fbr - max bw rw)
                let innerBl = max 0.0 (fbl - max bw lw)
                let innerRect = rect (x0 + lw) (y0 + tw) (w - lw - rw) (h - tw - bw)
                let innerSegs = Raster.roundedRectPath4 innerRect (innerTl * 1.0<px>) (innerTr * 1.0<px>) (innerBr * 1.0<px>) (innerBl * 1.0<px>)
                let innerContours = Raster.flattenPath innerSegs
                // If all sides same color, render as a single stencil fill of outer minus inner
                let allSameColor = top.Color = right.Color && right.Color = bottom.Color && bottom.Color = left.Color
                if allSameColor && top.Style <> NoBorder then
                    // Stencil: outer (increment) then inner (decrement), cover where stencil=1
                    setMVP st mvp
                    beginShapeStencil st EvenOdd
                    // Draw outer contours
                    for contour in outerContours do
                        if contour.Length >= 3 then
                            let verts = Array.zeroCreate<float32> (contour.Length * 2)
                            let mutable i = 0
                            for (x, y) in contour do verts.[i] <- float32 x; verts.[i+1] <- float32 y; i <- i + 2
                            drawTriangleFan st verts
                    // Draw inner contours (inverts back to 0 inside inner)
                    for contour in innerContours do
                        if contour.Length >= 3 then
                            let verts = Array.zeroCreate<float32> (contour.Length * 2)
                            let mutable i = 0
                            for (x, y) in contour do verts.[i] <- float32 x; verts.[i+1] <- float32 y; i <- i + 2
                            drawTriangleFan st verts
                    // Cover
                    coverShapeStencil st
                    setColor st top.Color
                    let coverVerts = rectVerts x0 y0 w h
                    drawTriangles st coverVerts
                    finishShapeStencil st
                else
                    // Per-side colors: render each side separately using stencil
                    let cx = x0 + w / 2.0
                    let cy = y0 + h / 2.0
                    let x1 = x0 + w
                    let y1 = y0 + h
                    // Write border ring to stencil (outer XOR inner)
                    let writeBorderRingToStencil () =
                        beginShapeStencil st EvenOdd
                        setMVP st mvp
                        for contour in outerContours do
                            if contour.Length >= 3 then
                                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                                let mutable i = 0
                                for (px, py) in contour do verts.[i] <- float32 px; verts.[i+1] <- float32 py; i <- i + 2
                                drawTriangleFan st verts
                        for contour in innerContours do
                            if contour.Length >= 3 then
                                let verts = Array.zeroCreate<float32> (contour.Length * 2)
                                let mutable i = 0
                                for (px, py) in contour do verts.[i] <- float32 px; verts.[i+1] <- float32 py; i <- i + 2
                                drawTriangleFan st verts
                    // Render one side: clip to triangle region, cover with color
                    let renderSide (side: BorderSide) (triVerts: float32[]) =
                        if side.Style <> NoBorder && side.Width > 0.0<px> then
                            writeBorderRingToStencil ()
                            // Intersect the border ring and enclosing clip in
                            // stencil; side geometry supplies the third boundary.
                            coverShapeStencil st
                            setColor st side.Color
                            drawTriangles st triVerts
                            finishShapeStencil st
                    // Top side: triangle from center to top-left and top-right corners
                    renderSide top [| float32 cx; float32 cy; float32 x0; float32 y0; float32 x1; float32 y0 |]
                    // Right side: triangle from center to top-right and bottom-right corners
                    renderSide right [| float32 cx; float32 cy; float32 x1; float32 y0; float32 x1; float32 y1 |]
                    // Bottom side: triangle from center to bottom-right and bottom-left corners
                    renderSide bottom [| float32 cx; float32 cy; float32 x1; float32 y1; float32 x0; float32 y1 |]
                    // Left side: triangle from center to bottom-left and top-left corners
                    renderSide left [| float32 cx; float32 cy; float32 x0; float32 y1; float32 x0; float32 y0 |]
            else
                // Non-solid border styles (dashed, dotted, double)
                let x0 = float r.Pos.X
                let y0 = float r.Pos.Y
                let w = float r.Size.X
                let h = float r.Size.Y
                let x1 = x0 + w
                let y1 = y0 + h
                let tw = float top.Width
                let rw = float right.Width
                let bw = float bottom.Width
                let lw = float left.Width
                let cx = x0 + w / 2.0
                let cy = y0 + h / 2.0
                // Outer/inner contours
                let outerSegs = Raster.roundedRectPath4 r tl tr br bl
                let outerContours = Raster.flattenPath outerSegs
                let ftl = float tl * min 1.0 (min (w / (max 1e-10 (float tl + float tr))) (h / (max 1e-10 (float tl + float bl))))
                let ftr = float tr * min 1.0 (min (w / (max 1e-10 (float tl + float tr))) (h / (max 1e-10 (float tr + float br))))
                let fbr = float br * min 1.0 (min (w / (max 1e-10 (float bl + float br))) (h / (max 1e-10 (float tr + float br))))
                let fbl = float bl * min 1.0 (min (w / (max 1e-10 (float bl + float br))) (h / (max 1e-10 (float tl + float bl))))
                let innerTl = max 0.0 (ftl - max tw lw)
                let innerTr = max 0.0 (ftr - max tw rw)
                let innerBr = max 0.0 (fbr - max bw rw)
                let innerBl = max 0.0 (fbl - max bw lw)
                let innerRect = rect (x0 + lw) (y0 + tw) (w - lw - rw) (h - tw - bw)
                let innerSegs = Raster.roundedRectPath4 innerRect (innerTl * 1.0<px>) (innerTr * 1.0<px>) (innerBr * 1.0<px>) (innerBl * 1.0<px>)
                let innerContours = Raster.flattenPath innerSegs
                // Helper: write border ring to stencil
                let writeBorderRing () =
                    beginShapeStencil st EvenOdd
                    setMVP st mvp
                    for contour in outerContours do
                        if contour.Length >= 3 then
                            let verts = Array.zeroCreate<float32> (contour.Length * 2)
                            let mutable vi = 0
                            for (px, py) in contour do verts.[vi] <- float32 px; verts.[vi+1] <- float32 py; vi <- vi + 2
                            drawTriangleFan st verts
                    for contour in innerContours do
                        if contour.Length >= 3 then
                            let verts = Array.zeroCreate<float32> (contour.Length * 2)
                            let mutable vi = 0
                            for (px, py) in contour do verts.[vi] <- float32 px; verts.[vi+1] <- float32 py; vi <- vi + 2
                            drawTriangleFan st verts
                // Render one styled side
                let renderStyledSide (side: BorderSide) (sideTriVerts: float32[]) (isHoriz: bool) (edgeStart: float) (edgeLen: float) (depthStart: float) (depthEnd: float) =
                    if side.Style = NoBorder || side.Width <= 0.0<px> then () else
                    let sw = float side.Width
                    match side.Style with
                    | BorderSolid ->
                        writeBorderRing ()
                        coverShapeStencil st
                        setColor st side.Color
                        drawTriangles st sideTriVerts
                        finishShapeStencil st
                    | BorderDashed ->
                        // Generate dash rectangles along the edge, stencil-fill within border ring
                        let dashLen = sw * 3.0
                        let mutable pos = 0.0
                        let dashRects = ResizeArray<float32[]>()
                        while pos < edgeLen do
                            let dEnd = min (pos + dashLen) edgeLen
                            let rv =
                                if isHoriz then
                                    rectVerts (edgeStart + pos) depthStart (dEnd - pos) (depthEnd - depthStart)
                                else
                                    rectVerts depthStart (edgeStart + pos) (depthEnd - depthStart) (dEnd - pos)
                            dashRects.Add(rv)
                            pos <- pos + dashLen * 2.0
                        writeBorderRing ()
                        coverShapeStencil st
                        setColor st side.Color
                        for rv in dashRects do drawTriangles st rv
                        finishShapeStencil st
                    | BorderDotted ->
                        let dotSpacing = sw
                        let mutable pos = 0.0
                        let dotRects = ResizeArray<float32[]>()
                        while pos < edgeLen do
                            let dEnd = min (pos + dotSpacing) edgeLen
                            let rv =
                                if isHoriz then
                                    rectVerts (edgeStart + pos) depthStart (dEnd - pos) (depthEnd - depthStart)
                                else
                                    rectVerts depthStart (edgeStart + pos) (depthEnd - depthStart) (dEnd - pos)
                            dotRects.Add(rv)
                            pos <- pos + dotSpacing * 2.0
                        writeBorderRing ()
                        coverShapeStencil st
                        setColor st side.Color
                        for rv in dotRects do drawTriangles st rv
                        finishShapeStencil st
                    | BorderDouble ->
                        // Outer third and inner third of the border ring
                        let third = sw / 3.0
                        // Outer third rect
                        let outerThirdRect =
                            if isHoriz then
                                if depthEnd > depthStart then // top
                                    rectVerts edgeStart depthStart edgeLen third
                                else // bottom
                                    rectVerts edgeStart (depthEnd + (depthStart - depthEnd - third)) edgeLen third
                            else
                                if depthEnd > depthStart then // left
                                    rectVerts depthStart edgeStart third edgeLen
                                else // right
                                    rectVerts (depthEnd + (depthStart - depthEnd - third)) edgeStart third edgeLen
                        // Inner third rect
                        let innerThirdRect =
                            if isHoriz then
                                if depthEnd > depthStart then // top
                                    rectVerts edgeStart (depthStart + sw - third) edgeLen third
                                else // bottom
                                    rectVerts edgeStart depthEnd edgeLen third
                            else
                                if depthEnd > depthStart then // left
                                    rectVerts (depthStart + sw - third) edgeStart third edgeLen
                                else // right
                                    rectVerts depthEnd edgeStart third edgeLen
                        writeBorderRing ()
                        coverShapeStencil st
                        setColor st side.Color
                        drawTriangles st outerThirdRect
                        // Need to re-write stencil for second band
                        writeBorderRing ()
                        coverShapeStencil st
                        setColor st side.Color
                        drawTriangles st innerThirdRect
                        finishShapeStencil st
                    | NoBorder -> ()
                // Top side
                let topTri = [| float32 cx; float32 cy; float32 x0; float32 y0; float32 x1; float32 y0 |]
                renderStyledSide top topTri true x0 w y0 (y0 + tw)
                // Right side
                let rightTri = [| float32 cx; float32 cy; float32 x1; float32 y0; float32 x1; float32 y1 |]
                renderStyledSide right rightTri false y0 h x1 (x1 - rw)
                // Bottom side
                let bottomTri = [| float32 cx; float32 cy; float32 x1; float32 y1; float32 x0; float32 y1 |]
                renderStyledSide bottom bottomTri true x0 w y1 (y1 - bw)
                // Left side
                let leftTri = [| float32 cx; float32 cy; float32 x0; float32 y1; float32 x0; float32 y0 |]
                renderStyledSide left leftTri false y0 h x0 (x0 + lw)

        | BackdropFilter (clipPath, fillRule, filters, children) ->
            // 1) Capture current framebuffer as a texture
            let dstTex = captureCurrentFbToTexture st.W st.H
            let clipActive = not st.ActiveClips.IsEmpty
            // Intermediate full-frame passes use independent targets, whose
            // stencil buffers do not contain the parent's clip.
            Gl.glDisable(Gl.GL_STENCIL_TEST)
            // 2) Apply filter chain to the captured texture
            let mutable currentTex = dstTex
            let mutable currentFbo = st.ActiveFbo
            let mutable tempTargets = []
            let mutable customPixels: uint32[] = null
            let mutable customBytes: byte[] = null
            let mutable customPending = false
            let flushCustom () =
                try flushCustomPixels currentTex st.W st.H customPending customPixels customBytes
                with _ ->
                    for t in tempTargets do releaseFbo st.FboPool t
                    deleteTexture dstTex
                    restoreMainState st
                    restoreParentStencil clipActive
                    reraise()
                customPixels <- null
                customBytes <- null
                customPending <- false
            for filter in filters do
                match filter with
                | Custom _ | DropShadow _ -> ()
                | _ -> flushCustom ()
                match filter with
                | Blur radius ->
                    let hShader = GlslCompiler.buildHBlurShader radius st.W
                    let vShader = GlslCompiler.buildVBlurShader radius st.H
                    for _ = 1 to 3 do
                        let hT = acquireFbo st.FboPool
                        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, hT.Fbo)
                        Gl.glViewport(0, 0, st.W, st.H)
                        Gl.glDisable(Gl.GL_BLEND)
                        drawFullscreenQuad hShader currentTex 0
                        Gl.glEnable(Gl.GL_BLEND)
                        currentTex <- hT.Texture
                        currentFbo <- hT.Fbo
                        tempTargets <- hT :: tempTargets
                        let vT = acquireFbo st.FboPool
                        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, vT.Fbo)
                        Gl.glViewport(0, 0, st.W, st.H)
                        Gl.glDisable(Gl.GL_BLEND)
                        drawFullscreenQuad vShader currentTex 0
                        Gl.glEnable(Gl.GL_BLEND)
                        currentTex <- vT.Texture
                        currentFbo <- vT.Fbo
                        tempTargets <- vT :: tempTargets
                | _ ->
                    let shader =
                        match filter with
                        | Brightness f -> Some (GlslCompiler.buildBrightnessShader f)
                        | Contrast f -> Some (GlslCompiler.buildContrastShader f)
                        | Saturate f -> Some (GlslCompiler.buildSaturateShader f)
                        | Grayscale f -> Some (GlslCompiler.buildGrayscaleShader f)
                        | Sepia f -> Some (GlslCompiler.buildSepiaShader f)
                        | Invert f -> Some (GlslCompiler.buildInvertShader f)
                        | HueRotate d -> Some (GlslCompiler.buildHueRotateShader d)
                        | OpacityFilter f -> Some (GlslCompiler.buildOpacityShader f)
                        | Custom pass ->
                            try
                                let pixels, bytes = runCustomPass st.W st.H currentFbo customPending customPixels customBytes pass
                                customPixels <- pixels
                                customBytes <- bytes
                                customPending <- true
                            with _ ->
                                for t in tempTargets do releaseFbo st.FboPool t
                                deleteTexture dstTex
                                restoreMainState st
                                restoreParentStencil clipActive
                                reraise()
                            None
                        | _ -> None
                    match shader with
                    | Some s ->
                        let next = acquireFbo st.FboPool
                        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                        Gl.glViewport(0, 0, st.W, st.H)
                        Gl.glDisable(Gl.GL_BLEND)
                        drawFullscreenQuad s currentTex 0
                        Gl.glEnable(Gl.GL_BLEND)
                        currentTex <- next.Texture
                        currentFbo <- next.Fbo
                        tempTargets <- next :: tempTargets
                    | None -> ()
            flushCustom ()
            // 3) Composite filtered backdrop within clip region using stencil
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            // Write clip path to stencil
            let contours = Raster.flattenPath clipPath
            let transformedContours =
                contours |> List.map (fun c ->
                    c |> List.map (fun (x, y) ->
                        let tx = m.M11 * x + m.M21 * y + m.DX
                        let ty = m.M12 * x + m.M22 * y + m.DY
                        (tx, ty)))
            Gl.glUseProgram(st.Program)
            setMVP st (ortho (float32 st.W) (float32 st.H))
            beginShapeStencil st fillRule
            for contour in transformedContours do
                if contour.Length >= 3 then
                    let verts = Array.zeroCreate<float32> (contour.Length * 2)
                    let mutable i = 0
                    for (x, y) in contour do verts.[i] <- float32 x; verts.[i+1] <- float32 y; i <- i + 2
                    drawTriangleFan st verts
            // Draw filtered texture where stencil != 0, replacing destination pixels
            coverShapeStencil st
            Gl.glDisable(Gl.GL_BLEND)
            let passthrough = GlslCompiler.buildPassthroughShader ()
            drawFullscreenQuad passthrough currentTex 0
            Gl.glEnable(Gl.GL_BLEND)
            finishShapeStencil st
            // Cleanup
            for t in tempTargets do releaseFbo st.FboPool t
            deleteTexture dstTex
            restoreMainState st
            // 4) Draw children on top
            children |> List.iter (dispatch st orthoBase m softFb)

        | Group3D (xform, opacity, children) ->
            if opacity < 1.0 / 255.0 then () else
            // Render children to offscreen FBO
            let target = renderToOffscreen st orthoBase m softFb children st.W st.H
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            // Build MVP: ortho * Matrix3x2(m) * Matrix4x4(xform) — but for the cover quad we use
            // the ortho * 4x4 directly since children are rendered in identity 2D space
            let m4 = Matrix4x4.multiply (Matrix4x4.fromMatrix3x2 m) xform
            let ortho4 =
                let o = orthoBase
                { M11 = float o.[0]; M12 = float o.[1]; M13 = float o.[2]; M14 = float o.[3]
                  M21 = float o.[4]; M22 = float o.[5]; M23 = float o.[6]; M24 = float o.[7]
                  M31 = float o.[8]; M32 = float o.[9]; M33 = float o.[10]; M34 = float o.[11]
                  M41 = float o.[12]; M42 = float o.[13]; M43 = float o.[14]; M44 = float o.[15] }
            let finalMvp = Matrix4x4.multiply ortho4 m4
            let finalArr = Matrix4x4.toFloat32Array finalMvp
            // Draw textured quad with the 3D transform using a textured-quad shader
            let texShader = GlslCompiler.buildTexturedQuadShader ()
            Gl.glUseProgram(texShader.Program)
            Gl.glUniformMatrix4fv(texShader.LocMVP, 1, false, finalArr)
            Gl.glActiveTexture(Gl.GL_TEXTURE0)
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, target.Texture)
            if texShader.LocTex0 >= 0 then Gl.glUniform1i(texShader.LocTex0, 0)
            if texShader.LocOpacity >= 0 then Gl.glUniform1f(texShader.LocOpacity, float32 opacity)
            // Full-screen quad in pixel coordinates: (0,0)-(W,H)
            let w = float32 st.W
            let h = float32 st.H
            let quadVerts = st.VertScratch
            quadVerts.[0] <- 0.0f; quadVerts.[1] <- 0.0f; quadVerts.[2] <- 0.0f; quadVerts.[3] <- 0.0f
            quadVerts.[4] <- w; quadVerts.[5] <- 0.0f; quadVerts.[6] <- 1.0f; quadVerts.[7] <- 0.0f
            quadVerts.[8] <- w; quadVerts.[9] <- h; quadVerts.[10] <- 1.0f; quadVerts.[11] <- 1.0f
            quadVerts.[12] <- 0.0f; quadVerts.[13] <- 0.0f; quadVerts.[14] <- 0.0f; quadVerts.[15] <- 0.0f
            quadVerts.[16] <- w; quadVerts.[17] <- h; quadVerts.[18] <- 1.0f; quadVerts.[19] <- 1.0f
            quadVerts.[20] <- 0.0f; quadVerts.[21] <- h; quadVerts.[22] <- 0.0f; quadVerts.[23] <- 1.0f
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            do
                use p = fixed quadVerts
                Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (24 * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
            Gl.glEnableVertexAttribArray(texShader.LocPos)
            if texShader.LocUV >= 0 then Gl.glEnableVertexAttribArray(texShader.LocUV)
            Gl.glVertexAttribPointer(texShader.LocPos, 2, Gl.GL_FLOAT, false, 16, nativeint 0)
            if texShader.LocUV >= 0 then Gl.glVertexAttribPointer(texShader.LocUV, 2, Gl.GL_FLOAT, false, 16, nativeint 8)
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)
            if texShader.LocUV >= 0 then Gl.glDisableVertexAttribArray(texShader.LocUV)
            // Cleanup
            releaseFbo st.FboPool target
            restoreMainState st

        | Filtered (filters, children) ->
            // Filter in an independent, unclipped layer; clip the final result.
            let clipActive = Gl.glIsEnabled(Gl.GL_STENCIL_TEST) <> 0uy
            let mutable current = renderToOffscreen st orthoBase m softFb children st.W st.H
            Gl.glDisable(Gl.GL_STENCIL_TEST)
            let mutable targets = [current]
            let mutable customPixels: uint32[] = null
            let mutable customBytes: byte[] = null
            let mutable customPending = false
            let flushCustom () =
                try flushCustomPixels current.Texture st.W st.H customPending customPixels customBytes
                with _ ->
                    for t in targets do releaseFbo st.FboPool t
                    restoreMainState st
                    restoreParentStencil clipActive
                    reraise()
                customPixels <- null
                customBytes <- null
                customPending <- false
            for filter in filters do
                match filter with
                | Custom _ -> ()
                | _ -> flushCustom ()
                match filter with
                | Brightness factor ->
                    let shader = GlslCompiler.buildBrightnessShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | Contrast factor ->
                    let shader = GlslCompiler.buildContrastShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | Saturate factor ->
                    let shader = GlslCompiler.buildSaturateShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | Grayscale factor ->
                    let shader = GlslCompiler.buildGrayscaleShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | Sepia factor ->
                    let shader = GlslCompiler.buildSepiaShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | Invert factor ->
                    let shader = GlslCompiler.buildInvertShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | HueRotate degrees ->
                    let shader = GlslCompiler.buildHueRotateShader degrees
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | OpacityFilter factor ->
                    let shader = GlslCompiler.buildOpacityShader factor
                    let next = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, next.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad shader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    current <- next
                    targets <- next :: targets
                | Custom pass ->
                    try
                        let pixels, bytes = runCustomPass st.W st.H current.Fbo customPending customPixels customBytes pass
                        customPixels <- pixels
                        customBytes <- bytes
                        customPending <- true
                    with _ ->
                        for t in targets do releaseFbo st.FboPool t
                        restoreMainState st
                        restoreParentStencil clipActive
                        reraise()
                | Blur radius ->
                    // 6-pass separable box blur (H→V→H→V→H→V) matching software's 3× box blur
                    let hShader = GlslCompiler.buildHBlurShader radius st.W
                    let vShader = GlslCompiler.buildVBlurShader radius st.H
                    for _ = 1 to 3 do
                        // Horizontal pass
                        let hTarget = acquireFbo st.FboPool
                        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, hTarget.Fbo)
                        Gl.glViewport(0, 0, st.W, st.H)
                        Gl.glDisable(Gl.GL_BLEND)
                        drawFullscreenQuad hShader current.Texture 0
                        Gl.glEnable(Gl.GL_BLEND)
                        current <- hTarget
                        targets <- hTarget :: targets
                        // Vertical pass
                        let vTarget = acquireFbo st.FboPool
                        Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, vTarget.Fbo)
                        Gl.glViewport(0, 0, st.W, st.H)
                        Gl.glDisable(Gl.GL_BLEND)
                        drawFullscreenQuad vShader current.Texture 0
                        Gl.glEnable(Gl.GL_BLEND)
                        current <- vTarget
                        targets <- vTarget :: targets
                | DropShadow (dx, dy, blurRadius, color) ->
                    // Step 1: Offset + colorize the source
                    let colorizeShader = GlslCompiler.buildDropShadowColorizeShader dx dy color st.W st.H
                    let shadowTarget = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, shadowTarget.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glDisable(Gl.GL_BLEND)
                    drawFullscreenQuad colorizeShader current.Texture 0
                    Gl.glEnable(Gl.GL_BLEND)
                    targets <- shadowTarget :: targets
                    // Step 2: Blur the shadow (6 passes)
                    let mutable shadowCur = shadowTarget
                    if blurRadius > 0 then
                        let hShader = GlslCompiler.buildHBlurShader blurRadius st.W
                        let vShader = GlslCompiler.buildVBlurShader blurRadius st.H
                        for _ = 1 to 3 do
                            let hT = acquireFbo st.FboPool
                            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, hT.Fbo)
                            Gl.glViewport(0, 0, st.W, st.H)
                            Gl.glDisable(Gl.GL_BLEND)
                            drawFullscreenQuad hShader shadowCur.Texture 0
                            Gl.glEnable(Gl.GL_BLEND)
                            shadowCur <- hT
                            targets <- hT :: targets
                            let vT = acquireFbo st.FboPool
                            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, vT.Fbo)
                            Gl.glViewport(0, 0, st.W, st.H)
                            Gl.glDisable(Gl.GL_BLEND)
                            drawFullscreenQuad vShader shadowCur.Texture 0
                            Gl.glEnable(Gl.GL_BLEND)
                            shadowCur <- vT
                            targets <- vT :: targets
                    // Composite into another offscreen target so later filters still
                    // see the shadow and the parent is changed only once at the end.
                    let composited = acquireFbo st.FboPool
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, composited.Fbo)
                    Gl.glViewport(0, 0, st.W, st.H)
                    Gl.glClearColor(0.0f, 0.0f, 0.0f, 0.0f)
                    Gl.glClear(Gl.GL_COLOR_BUFFER_BIT)
                    let passthrough = GlslCompiler.buildPassthroughShader ()
                    drawFullscreenQuad passthrough shadowCur.Texture 0
                    drawFullscreenQuad passthrough current.Texture 0
                    current <- composited
                    targets <- composited :: targets

            flushCustom ()
            restoreParentStencil clipActive
            // Final composite: draw result texture to parent FBO with blending
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            let passthrough = GlslCompiler.buildPassthroughShader ()
            drawFullscreenQuad passthrough current.Texture 0
            for t in targets do releaseFbo st.FboPool t
            restoreMainState st

        | Blend (mode, children) ->
            // Capture current framebuffer as dst texture
            let dstTex = captureCurrentFbToTexture st.W st.H
            // Render blend children to offscreen FBO
            let srcTarget = renderToOffscreen st orthoBase m softFb children st.W st.H
            // Draw blended result to parent FBO
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            let blendShader = GlslCompiler.buildBlendShader mode
            Gl.glDisable(Gl.GL_BLEND)
            drawFullscreenQuad blendShader srcTarget.Texture dstTex
            Gl.glEnable(Gl.GL_BLEND)
            // Cleanup
            releaseFbo st.FboPool srcTarget
            deleteTexture dstTex
            restoreMainState st

        | Clip (clipPath, fillRule, children) ->
            let contours = Raster.flattenPath clipPath
            if contours.IsEmpty then () else
            let transformedContours =
                contours |> List.map (fun c ->
                    c |> List.map (fun (x, y) ->
                        let tx = m.M11 * x + m.M21 * y + m.DX
                        let ty = m.M12 * x + m.M22 * y + m.DY
                        (tx, ty)))

            let previous = st.ActiveClips
            writeClipStencil st transformedContours fillRule previous.IsEmpty
            st.ActiveClips <- (transformedContours, fillRule) :: previous
            try children |> List.iter (dispatch st orthoBase m softFb)
            finally
                st.ActiveClips <- previous
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
                replayClipStencil st

        | Mask (maskCmds, contentCmds) ->
            let maskTarget = renderToOffscreen st orthoBase m softFb maskCmds st.W st.H
            let contentTarget = renderToOffscreen st orthoBase m softFb contentCmds st.W st.H
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            let maskShader = GlslCompiler.buildMaskShader ()
            drawFullscreenQuad maskShader contentTarget.Texture maskTarget.Texture
            releaseFbo st.FboPool maskTarget
            releaseFbo st.FboPool contentTarget
            restoreMainState st

        | StrokeToFill (segs, style, paint, fillRule) ->
            let outlineStyle = Raster.hairlineStyleInUserSpace m style
            let contours = Raster.flattenStrokePath segs
            let allOutline = ResizeArray<PathSeg>()
            for contour, closed in contours do
                let dashed = Raster.strokeDashes contour closed (style.DashArray |> List.map float) (float style.DashOffset)
                for sub, subClosed in dashed do allOutline.AddRange(Raster.expandStroke sub subClosed outlineStyle)
            let outlineContours = Raster.flattenPath (Seq.toList allOutline)
            if not (stencilFillContoursWithPaint st outlineContours fillRule paint mvp) then
                softwareFallback st cmd m softFb

        | PathBool (op, segsA, segsB, paint, fillRule) ->
            let resultSegs = Raster.pathBoolOp op segsA segsB
            let contours = Raster.flattenPath resultSegs
            if not (stencilFillContoursWithPaint st contours fillRule paint mvp) then
                softwareFallback st cmd m softFb

        | SaveRestore cmds ->
            let target = renderToOffscreen st orthoBase m softFb cmds st.W st.H
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, st.ActiveFbo)
            Gl.glViewport(0, 0, st.W, st.H)
            let passthrough = GlslCompiler.buildPassthroughShader ()
            drawFullscreenQuad passthrough target.Texture 0
            releaseFbo st.FboPool target
            restoreMainState st

        | AntiAlias (_samples, cmds) ->
            cmds |> List.iter (dispatch st orthoBase m softFb)

        | DrawGlyphs (origin, runs, paint) ->
            let ox, oy = float origin.X, float origin.Y
            let axisAligned = m.M12 = 0.0 && m.M21 = 0.0 && m.M11 > 0.0 && m.M22 > 0.0
            for run in runs do
                let fontSize = run.FontSize
                let bitmapFace = Text.isBitmapFont run.Font
                let deviceSpace = not bitmapFace || axisAligned
                let bitmapStretchX = if bitmapFace && axisAligned then m.M11 / m.M22 else 1.0
                // Cache the two device-space em vectors, not a rounded font size.
                // Bitmap strikes alone require an integer ppem and an unrotated mask.
                let em =
                    if bitmapFace then
                        let size = max 1.0 (round (if axisAligned then fontSize * m.M22 else fontSize))
                        Matrix3x2.scale size size
                    else
                        { M11 = fontSize * m.M11; M12 = fontSize * m.M12
                          M21 = fontSize * m.M21; M22 = fontSize * m.M22; DX = 0.0; DY = 0.0 }
                let cacheable =
                    em.M11 * em.M11 + em.M12 * em.M12 <= 128.0 * 128.0 &&
                    em.M21 * em.M21 + em.M22 * em.M22 <= 128.0 * 128.0
                if bitmapFace || (cacheable && (match paint with Solid _ -> true | _ -> false)) then
                    // Animated transforms can produce a different mask every frame.
                    // Reclaim shelves between runs, never while building a draw.
                    let atlas = bitmapAtlas
                    if atlas.CursorY >= 4096 then
                        atlas.Entries.Clear()
                        atlas.CursorX <- 0
                        atlas.CursorY <- 0
                        atlas.RowH <- 0
                        atlas.DirtyMinY <- 0
                        atlas.DirtyMaxY <- atlas.AtlasH
                    let entries = st.GlyphScratchEntries
                    let xs = st.GlyphScratchX
                    let ys = st.GlyphScratchY
                    entries.Clear()
                    xs.Clear()
                    ys.Clear()
                    let glyphs = run.Glyphs
                    for gi = 0 to glyphs.Length - 1 do
                        let g = glyphs.[gi]
                        let x, y = ox + g.X, oy + g.Y
                        let wx, wy = if deviceSpace then Raster.transformVec m x y else x, y
                        let wx = wx / bitmapStretchX
                        let dstX, dstY = floor wx, floor wy
                        let mask =
                            if bitmapFace then em
                            else { em with DX = floor ((wx - dstX) * 4.0) * 0.25
                                           DY = floor ((wy - dstY) * 4.0) * 0.25 }
                        match ensureBitmapGlyph run.Font g.GlyphId mask with
                        | Some entry ->
                            entries.Add entry
                            xs.Add (int dstX)
                            ys.Add (int dstY)
                        | None -> ()
                    // Upload bitmap atlas texture if dirty (sub-image when height unchanged)
                    if atlas.Dirty then
                        if atlas.TexId = 0 then
                            let mutable tex = 0
                            Gl.glGenTextures(1, &tex)
                            atlas.TexId <- tex
                            atlas.AllocatedAtlasH <- 0
                        Gl.glActiveTexture(Gl.GL_TEXTURE0)
                        Gl.glBindTexture(Gl.GL_TEXTURE_2D, atlas.TexId)
                        if atlas.AllocatedAtlasH <> atlas.AtlasH then
                            use p = fixed atlas.Pixels
                            Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_LUMINANCE, atlas.AtlasW, atlas.AtlasH, 0, Gl.GL_LUMINANCE, Gl.GL_UNSIGNED_BYTE, NativeInterop.NativePtr.toNativeInt p)
                            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_NEAREST)
                            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_NEAREST)
                            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
                            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
                            atlas.AllocatedAtlasH <- atlas.AtlasH
                        elif atlas.DirtyMaxY > atlas.DirtyMinY then
                            let y0 = max 0 atlas.DirtyMinY
                            let y1 = min atlas.AtlasH atlas.DirtyMaxY
                            if y1 > y0 then
                                use p = fixed atlas.Pixels
                                let rowPtr = NativeInterop.NativePtr.toNativeInt p + nativeint (y0 * atlas.AtlasW)
                                Gl.glTexSubImage2D(Gl.GL_TEXTURE_2D, 0, 0, y0, atlas.AtlasW, y1 - y0, Gl.GL_LUMINANCE, Gl.GL_UNSIGNED_BYTE, rowPtr)
                        atlas.Dirty <- false
                        atlas.DirtyMinY <- System.Int32.MaxValue
                        atlas.DirtyMaxY <- 0
                    // Build vertex array into reusable scratch buffer
                    let count = entries.Count
                    let neededFloats = count * 24
                    if st.VertScratch.Length < neededFloats then
                        let mutable cap = max 256 st.VertScratch.Length
                        while cap < neededFloats do cap <- cap * 2
                        st.VertScratch <- Array.zeroCreate<float32> cap
                    let verts = st.VertScratch
                    let mutable vi = 0
                    for i = 0 to count - 1 do
                        let entry = entries.[i]
                        let dstX = xs.[i]
                        let dstY = ys.[i]
                        let x0 = float32 (float (dstX + entry.BearingX) * bitmapStretchX)
                        let y0 = float32 (dstY + entry.BearingY)
                        let x1 = x0 + float32 (float entry.W * bitmapStretchX)
                        let y1 = y0 + float32 entry.H
                        vi <- glyphQuad verts vi x0 y0 x1 y1 entry.X entry.Y entry.W entry.H atlas.AtlasW atlas.AtlasH
                    let ts = TextShader.getShader ()
                    if count > 0 && vi > 0 then
                        Gl.glUseProgram(ts.Program)
                        Gl.glUniformMatrix4fv(ts.LocMVP, 1, false, if deviceSpace then orthoBase else mvp)
                        let color = match paint with Solid c -> c | _ -> Color.white
                        let a = float32 color.A / 255.0f
                        let scale = a / 255.0f
                        Gl.glUniform4f(ts.LocColor, float32 color.R * scale, float32 color.G * scale, float32 color.B * scale, a)
                        let row = Raster.TextCoverage.row color
                        Gl.glUniform1f(ts.LocRow, (float32 row + 0.5f) / float32 Raster.TextCoverage.Rows)
                        Gl.glActiveTexture(Gl.GL_TEXTURE1)
                        Gl.glBindTexture(Gl.GL_TEXTURE_2D, ts.CoverageTexture)
                        Gl.glUniform1i(ts.LocCoverage, 1)
                        Gl.glActiveTexture(Gl.GL_TEXTURE0)
                        Gl.glBindTexture(Gl.GL_TEXTURE_2D, atlas.TexId)
                        Gl.glUniform1i(ts.LocAtlas, 0)
                        Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
                        do
                            use p = fixed verts
                            Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (vi * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
                        Gl.glEnableVertexAttribArray(ts.LocPos)
                        Gl.glEnableVertexAttribArray(ts.LocUV)
                        Gl.glVertexAttribPointer(ts.LocPos, 2, Gl.GL_FLOAT, false, 16, nativeint 0)
                        Gl.glVertexAttribPointer(ts.LocUV, 2, Gl.GL_FLOAT, false, 16, nativeint 8)
                        Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, count * 6)
                        Gl.glDisableVertexAttribArray(ts.LocUV)
                        restoreMainState st
                else
                    // Large outlines and painted text: rasterize only the visible run
                    // bounds with AA, then composite in order under the active GL clip.
                    let scale = fontSize / Text.unitsPerEm run.Font
                    let ppem = sqrt (em.M21 * em.M21 + em.M22 * em.M22)
                    let mutable left, top, right, bottom = st.W, st.H, 0, 0
                    let paths =
                        run.Glyphs |> Array.choose (fun g ->
                            let path =
                                Text.glyphOutline run.Font g.GlyphId
                                |> List.map (Text.translatePathSeg (ox + g.X) (oy + g.Y) scale >> Raster.transformPathSeg m)
                            match Raster.pathBounds path with
                            | Some (x0,y0,x1,y1) when x1 >= 0 && y1 >= 0 && x0 <= st.W && y0 <= st.H ->
                                left <- min left (max 0 (x0 - 1))
                                top <- min top (max 0 (y0 - 1))
                                right <- max right (min st.W (x1 + 1))
                                bottom <- max bottom (min st.H (y1 + 1))
                                Some path
                            | _ -> None)
                    if right > left && bottom > top then
                        let tile = Framebuffer.create (right-left) (bottom-top) (Color.rgba 0uy 0uy 0uy 0uy)
                        let dx, dy = -float left, -float top
                        let localPaint = Raster.transformPaint { m with DX = m.DX + dx; DY = m.DY + dy } paint
                        for path in paths do
                            let contours =
                                Raster.flattenPath path |> Raster.darkenGlyph ppem
                                |> List.map (List.map (fun (x,y) -> x + dx, y + dy))
                            Raster.fillGlyphAA tile contours localPaint 4
                        dispatch st orthoBase Matrix3x2.identity softFb (Blit(tile, vec2 (float left) (float top), 1.0))
                        releaseTransientTexture st tile

        | Blit (src, dstPos, opacity) ->
            let tex = getOrUploadTexture st src
            let x0 = float32 (float dstPos.X)
            let y0 = float32 (float dstPos.Y)
            let x1 = x0 + float32 src.W
            let y1 = y0 + float32 src.H
            let quadVerts = st.VertScratch
            quadVerts.[0] <- x0; quadVerts.[1] <- y0; quadVerts.[2] <- 0.0f; quadVerts.[3] <- 0.0f
            quadVerts.[4] <- x1; quadVerts.[5] <- y0; quadVerts.[6] <- 1.0f; quadVerts.[7] <- 0.0f
            quadVerts.[8] <- x1; quadVerts.[9] <- y1; quadVerts.[10] <- 1.0f; quadVerts.[11] <- 1.0f
            quadVerts.[12] <- x0; quadVerts.[13] <- y0; quadVerts.[14] <- 0.0f; quadVerts.[15] <- 0.0f
            quadVerts.[16] <- x1; quadVerts.[17] <- y1; quadVerts.[18] <- 1.0f; quadVerts.[19] <- 1.0f
            quadVerts.[20] <- x0; quadVerts.[21] <- y1; quadVerts.[22] <- 0.0f; quadVerts.[23] <- 1.0f
            let texShader = GlslCompiler.buildTexturedQuadShader ()
            Gl.glUseProgram(texShader.Program)
            Gl.glUniformMatrix4fv(texShader.LocMVP, 1, false, mvp)
            Gl.glActiveTexture(Gl.GL_TEXTURE0)
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
            if texShader.LocTex0 >= 0 then Gl.glUniform1i(texShader.LocTex0, 0)
            if texShader.LocOpacity >= 0 then Gl.glUniform1f(texShader.LocOpacity, float32 opacity)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            do
                use p = fixed quadVerts
                Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (24 * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
            Gl.glEnableVertexAttribArray(texShader.LocPos)
            if texShader.LocUV >= 0 then Gl.glEnableVertexAttribArray(texShader.LocUV)
            Gl.glVertexAttribPointer(texShader.LocPos, 2, Gl.GL_FLOAT, false, 16, nativeint 0)
            if texShader.LocUV >= 0 then Gl.glVertexAttribPointer(texShader.LocUV, 2, Gl.GL_FLOAT, false, 16, nativeint 8)
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)
            if texShader.LocUV >= 0 then Gl.glDisableVertexAttribArray(texShader.LocUV)
            restoreMainState st

        | BlitExternalTexture (texId, dstPos, w, h, opacity) ->
            // Draw an EGLImage-from-dmabuf texture (already bound to EXTERNAL_OES by
            // the compositor) — same quad as Blit but with the OES sampler shader.
            let x0 = float32 (float dstPos.X)
            let y0 = float32 (float dstPos.Y)
            let x1 = x0 + float32 w
            let y1 = y0 + float32 h
            let quadVerts = st.VertScratch
            quadVerts.[0] <- x0; quadVerts.[1] <- y0; quadVerts.[2] <- 0.0f; quadVerts.[3] <- 0.0f
            quadVerts.[4] <- x1; quadVerts.[5] <- y0; quadVerts.[6] <- 1.0f; quadVerts.[7] <- 0.0f
            quadVerts.[8] <- x1; quadVerts.[9] <- y1; quadVerts.[10] <- 1.0f; quadVerts.[11] <- 1.0f
            quadVerts.[12] <- x0; quadVerts.[13] <- y0; quadVerts.[14] <- 0.0f; quadVerts.[15] <- 0.0f
            quadVerts.[16] <- x1; quadVerts.[17] <- y1; quadVerts.[18] <- 1.0f; quadVerts.[19] <- 1.0f
            quadVerts.[20] <- x0; quadVerts.[21] <- y1; quadVerts.[22] <- 0.0f; quadVerts.[23] <- 1.0f
            let texShader = GlslCompiler.buildExternalTexturedQuadShader ()
            Gl.glUseProgram(texShader.Program)
            Gl.glUniformMatrix4fv(texShader.LocMVP, 1, false, mvp)
            Gl.glActiveTexture(Gl.GL_TEXTURE0)
            Gl.glBindTexture(Gl.GL_TEXTURE_EXTERNAL_OES, int texId)
            if texShader.LocTex0 >= 0 then Gl.glUniform1i(texShader.LocTex0, 0)
            if texShader.LocOpacity >= 0 then Gl.glUniform1f(texShader.LocOpacity, float32 opacity)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            do
                use p = fixed quadVerts
                Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (24 * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
            Gl.glEnableVertexAttribArray(texShader.LocPos)
            if texShader.LocUV >= 0 then Gl.glEnableVertexAttribArray(texShader.LocUV)
            Gl.glVertexAttribPointer(texShader.LocPos, 2, Gl.GL_FLOAT, false, 16, nativeint 0)
            if texShader.LocUV >= 0 then Gl.glVertexAttribPointer(texShader.LocUV, 2, Gl.GL_FLOAT, false, 16, nativeint 8)
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)
            if texShader.LocUV >= 0 then Gl.glDisableVertexAttribArray(texShader.LocUV)
            Gl.glBindTexture(Gl.GL_TEXTURE_EXTERNAL_OES, 0)
            restoreMainState st

        | BlitTexture (texId, dstPos, w, h, opacity) ->
            // Draw a persistent compositor-managed GL_TEXTURE_2D (e.g. an SHM client
            // buffer uploaded once on commit). Identical to Blit but the texture is
            // supplied directly instead of uploaded from CPU pixels each frame.
            let x0 = float32 (float dstPos.X)
            let y0 = float32 (float dstPos.Y)
            let x1 = x0 + float32 w
            let y1 = y0 + float32 h
            let quadVerts = st.VertScratch
            quadVerts.[0] <- x0; quadVerts.[1] <- y0; quadVerts.[2] <- 0.0f; quadVerts.[3] <- 0.0f
            quadVerts.[4] <- x1; quadVerts.[5] <- y0; quadVerts.[6] <- 1.0f; quadVerts.[7] <- 0.0f
            quadVerts.[8] <- x1; quadVerts.[9] <- y1; quadVerts.[10] <- 1.0f; quadVerts.[11] <- 1.0f
            quadVerts.[12] <- x0; quadVerts.[13] <- y0; quadVerts.[14] <- 0.0f; quadVerts.[15] <- 0.0f
            quadVerts.[16] <- x1; quadVerts.[17] <- y1; quadVerts.[18] <- 1.0f; quadVerts.[19] <- 1.0f
            quadVerts.[20] <- x0; quadVerts.[21] <- y1; quadVerts.[22] <- 0.0f; quadVerts.[23] <- 1.0f
            let texShader = GlslCompiler.buildTexturedQuadShader ()
            Gl.glUseProgram(texShader.Program)
            Gl.glUniformMatrix4fv(texShader.LocMVP, 1, false, mvp)
            Gl.glActiveTexture(Gl.GL_TEXTURE0)
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, int texId)
            if texShader.LocTex0 >= 0 then Gl.glUniform1i(texShader.LocTex0, 0)
            if texShader.LocOpacity >= 0 then Gl.glUniform1f(texShader.LocOpacity, float32 opacity)
            Gl.glBindBuffer(Gl.GL_ARRAY_BUFFER, st.Vbo)
            do
                use p = fixed quadVerts
                Gl.glBufferData(Gl.GL_ARRAY_BUFFER, nativeint (24 * 4), NativeInterop.NativePtr.toNativeInt p, Gl.GL_DYNAMIC_DRAW)
            Gl.glEnableVertexAttribArray(texShader.LocPos)
            if texShader.LocUV >= 0 then Gl.glEnableVertexAttribArray(texShader.LocUV)
            Gl.glVertexAttribPointer(texShader.LocPos, 2, Gl.GL_FLOAT, false, 16, nativeint 0)
            if texShader.LocUV >= 0 then Gl.glVertexAttribPointer(texShader.LocUV, 2, Gl.GL_FLOAT, false, 16, nativeint 8)
            Gl.glDrawArrays(Gl.GL_TRIANGLES, 0, 6)
            if texShader.LocUV >= 0 then Gl.glDisableVertexAttribArray(texShader.LocUV)
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
            restoreMainState st

    let create () : Backend =
        let st : GlState =
            { W = 1; H = 1; Egl = { Egl.Display = nativeint 0; Surface = nativeint 0; Context = nativeint 0 }
              Program = 0; LocPos = 0; LocMVP = 0; LocColor = 0; Vbo = 0
              Fbo = 0; ColorRb = 0; StencilRb = 0
              FboPool = createPool 1 1; ActiveFbo = 0; ActiveClips = []
              TexCache = System.Collections.Generic.Dictionary<uint32[], TexCacheEntry>()
              FrameSerial = 0L; BgraUploadSupported = 0; ScratchBytes = null
              ScratchTex = 0; ScratchTexW = 0; ScratchTexH = 0
              ScratchFbs = System.Collections.Generic.Dictionary<struct (int * int), System.Collections.Generic.Stack<Framebuffer>>()
              RectScratch = Array.zeroCreate<float32> 12
              VertScratch = Array.zeroCreate<float32> 256
              GlyphScratchEntries = ResizeArray<BitmapGlyphEntry>()
              GlyphScratchX = ResizeArray<int>()
              GlyphScratchY = ResizeArray<int>() }
        let mutable softFb = Framebuffer.create 1 1 Color.black
        let mutable orthoBase = ortho 1.0f 1.0f

        { Init = fun w h ->
            st.W <- w; st.H <- h
            st.ActiveClips <- []
            // Tear down previous context if any
            if st.Egl.Display <> nativeint 0 then Egl.teardown st.Egl
            st.Egl <- Egl.init w h
            flushTexCache st
            GlslCompiler.clearCaches ()
            TextShader.clearCache ()
            resetBitmapAtlasGl ()
            softFb <- Framebuffer.create w h { R = 0uy; G = 0uy; B = 0uy; A = 0uy }
            orthoBase <- ortho (float32 w) (float32 h)
            destroyPool st.FboPool
            st.FboPool <- createPool w h

            // Render directly to the EGL pbuffer surface (FBO 0)
            // The pbuffer already has RGBA8 + stencil8 from the EGL config
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, 0)
            Gl.glViewport(0, 0, w, h)

            // Compile shaders
            let vs = Gl.compileShader Gl.GL_VERTEX_SHADER vertSrc
            let fs = Gl.compileShader Gl.GL_FRAGMENT_SHADER fragSrc
            st.Program <- Gl.linkProgram vs fs
            Gl.glUseProgram(st.Program)

            st.LocPos <- Gl.glGetAttribLocation(st.Program, "aPos")
            st.LocMVP <- Gl.glGetUniformLocation(st.Program, "uMVP")
            st.LocColor <- Gl.glGetUniformLocation(st.Program, "uColor")

            // VBO
            let mutable vbo = 0
            Gl.glGenBuffers(1, &vbo); st.Vbo <- vbo

            Gl.glEnableVertexAttribArray(st.LocPos)

            // Premultiplied alpha blending
            Gl.glEnable(Gl.GL_BLEND)
            Gl.glBlendFunc(Gl.GL_ONE, Gl.GL_ONE_MINUS_SRC_ALPHA)

          InitInto = fun _target -> failwith "GlBackend does not support InitInto"

          Submit = fun cmds ->
            cmds |> List.iter (dispatch st orthoBase Matrix3x2.identity softFb)

          Finish = fun () ->
            Gl.glFinish()

            // Read GL pixels
            let fb = Framebuffer.create st.W st.H Color.black
            let pixelBytes = ensureScratchBytes st (st.W * st.H * 4)
            if pixelBytes.Length > 0 then
                use p = fixed pixelBytes
                Gl.glReadPixels(0, 0, st.W, st.H, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, NativeInterop.NativePtr.toNativeInt p)

            // GL reads bottom-up; flip and merge with software fallback
            let fpx = fb.Px.Span
            let spx = softFb.Px.Span
            for y = 0 to st.H - 1 do
                let srcRow = (st.H - 1 - y) * st.W * 4
                for x = 0 to st.W - 1 do
                    let si = srcRow + x * 4
                    let glPx = Pixel.pack pixelBytes.[si+2] pixelBytes.[si+1] pixelBytes.[si] pixelBytes.[si+3]
                    let swPx = spx.[y * st.W + x]
                    fpx.[y * st.W + x] <- Raster.blendPx swPx glPx

            flushTexCache st
            destroyPool st.FboPool
            Egl.teardown st.Egl
            st.Egl <- { Egl.Display = nativeint 0; Surface = nativeint 0; Context = nativeint 0 }
            fb }

    /// Persistent result: Backend + accessors for the FBO color texture and readback
    type PersistentGlBackend =
        { Backend: Backend
          /// Get the GL texture ID of the FBO color attachment (for CUDA interop)
          GetColorTexture: unit -> int
          /// Blit the main FBO to a Y-flipped texture and return its GL texture ID.
          /// Must be called after Finish(), with EGL context current.
          GetFlippedTexture: unit -> int
          /// Copy the main FBO to the EGL window surface (FBO 0) and swap buffers.
          /// Only meaningful when the backend was created on a window surface
          /// (createPersistentOn with a GBM-backed EGL surface). Returns the
          /// eglSwapBuffers result.
          Present: unit -> bool
          /// Read back the FBO contents as a Framebuffer (software fallback)
          Readback: unit -> Framebuffer
          /// The EGL display this backend renders on (for dmabuf import / device query).
          /// Read live (valid once the context is initialized).
          EglDisplay: unit -> nativeint
          /// Clean up all GPU resources
          Destroy: unit -> unit }

    /// Create a persistent GL backend that keeps the EGL context alive across frames.
    /// Renders to an FBO with a color texture attachment (not renderbuffer) so the
    /// texture is accessible for CUDA-GL interop.
    /// When externalEgl is given, that context is used (and not torn down on Destroy);
    /// it must already be current-capable (e.g. created on a GBM surface for DRM scanout).
    let createPersistentImpl (externalEgl: Egl.EglContext option) (w: int) (h: int) : PersistentGlBackend =
        let st : GlState =
            { W = w; H = h; Egl = { Egl.Display = nativeint 0; Surface = nativeint 0; Context = nativeint 0 }
              Program = 0; LocPos = 0; LocMVP = 0; LocColor = 0; Vbo = 0
              Fbo = 0; ColorRb = 0; StencilRb = 0
              FboPool = createPool w h; ActiveFbo = 0; ActiveClips = []
              TexCache = System.Collections.Generic.Dictionary<uint32[], TexCacheEntry>()
              FrameSerial = 0L; BgraUploadSupported = 0; ScratchBytes = null
              ScratchTex = 0; ScratchTexW = 0; ScratchTexH = 0
              ScratchFbs = System.Collections.Generic.Dictionary<struct (int * int), System.Collections.Generic.Stack<Framebuffer>>()
              RectScratch = Array.zeroCreate<float32> 12
              VertScratch = Array.zeroCreate<float32> 256
              GlyphScratchEntries = ResizeArray<BitmapGlyphEntry>()
              GlyphScratchX = ResizeArray<int>()
              GlyphScratchY = ResizeArray<int>() }
        let mutable softFb = Framebuffer.create w h { R = 0uy; G = 0uy; B = 0uy; A = 0uy }
        let mutable orthoBase = ortho (float32 w) (float32 h)
        let mutable colorTex = 0
        let mutable mainFbo = 0
        let mutable stencilRb = 0
        let mutable flippedTex = 0
        let mutable flippedFbo = 0
        let mutable softFbDirty = false
        let mutable initialized = false

        let initContext () =
            if initialized then ()
            else
            // Create EGL context (persists across frames), or adopt the caller's
            st.Egl <-
                match externalEgl with
                | Some egl ->
                    if not (Egl.eglMakeCurrent(egl.Display, egl.Surface, egl.Surface, egl.Context)) then
                        failwith $"eglMakeCurrent on external context failed (error 0x%X{Egl.eglGetError()})"
                    egl
                | None -> Egl.init w h
            TextShader.clearCache ()
            resetBitmapAtlasGl ()
            st.W <- w; st.H <- h
            softFb <- Framebuffer.create w h { R = 0uy; G = 0uy; B = 0uy; A = 0uy }
            orthoBase <- ortho (float32 w) (float32 h)
            st.FboPool <- createPool w h

            // Create main FBO with color TEXTURE attachment (not renderbuffer)
            let mutable fbo = 0
            Gl.glGenFramebuffers(1, &fbo)
            mainFbo <- fbo
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, fbo)

            // Color attachment as texture (for CUDA interop)
            let mutable tex = 0
            Gl.glGenTextures(1, &tex)
            colorTex <- tex
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
            Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, w, h, 0, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, nativeint 0)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_LINEAR)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_LINEAR)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
            Gl.glFramebufferTexture2D(Gl.GL_FRAMEBUFFER, Gl.GL_COLOR_ATTACHMENT0, Gl.GL_TEXTURE_2D, tex, 0)

            // Stencil attachment (for path rendering)
            let mutable srb = 0
            Gl.glGenRenderbuffers(1, &srb)
            stencilRb <- srb
            Gl.glBindRenderbuffer(Gl.GL_RENDERBUFFER, srb)
            Gl.glRenderbufferStorage(Gl.GL_RENDERBUFFER, Gl.GL_STENCIL_INDEX8, w, h)
            Gl.glFramebufferRenderbuffer(Gl.GL_FRAMEBUFFER, Gl.GL_STENCIL_ATTACHMENT, Gl.GL_RENDERBUFFER, srb)

            let status = Gl.glCheckFramebufferStatus(Gl.GL_FRAMEBUFFER)
            if status <> Gl.GL_FRAMEBUFFER_COMPLETE then
                eprintfn "[gl-persistent] FBO incomplete: 0x%X" status

            // Create a second FBO+texture for Y-flipped output (for NVENC GL-direct path)
            let mutable fbo2 = 0
            Gl.glGenFramebuffers(1, &fbo2)
            flippedFbo <- fbo2
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, fbo2)
            let mutable tex2 = 0
            Gl.glGenTextures(1, &tex2)
            flippedTex <- tex2
            Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex2)
            Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_RGBA, w, h, 0, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, nativeint 0)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_NEAREST)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_NEAREST)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_S, Gl.GL_CLAMP_TO_EDGE)
            Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_WRAP_T, Gl.GL_CLAMP_TO_EDGE)
            Gl.glFramebufferTexture2D(Gl.GL_FRAMEBUFFER, Gl.GL_COLOR_ATTACHMENT0, Gl.GL_TEXTURE_2D, tex2, 0)
            let status2 = Gl.glCheckFramebufferStatus(Gl.GL_FRAMEBUFFER)
            if status2 <> Gl.GL_FRAMEBUFFER_COMPLETE then
                eprintfn "[gl-persistent] Flipped FBO incomplete: 0x%X" status2

            Gl.glBindTexture(Gl.GL_TEXTURE_2D, 0)
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, mainFbo)
            Gl.glViewport(0, 0, w, h)

            // Compile shaders
            let vs = Gl.compileShader Gl.GL_VERTEX_SHADER vertSrc
            let fs = Gl.compileShader Gl.GL_FRAGMENT_SHADER fragSrc
            st.Program <- Gl.linkProgram vs fs
            Gl.glUseProgram(st.Program)

            st.LocPos <- Gl.glGetAttribLocation(st.Program, "aPos")
            st.LocMVP <- Gl.glGetUniformLocation(st.Program, "uMVP")
            st.LocColor <- Gl.glGetUniformLocation(st.Program, "uColor")

            // VBO
            let mutable vbo = 0
            Gl.glGenBuffers(1, &vbo); st.Vbo <- vbo
            Gl.glEnableVertexAttribArray(st.LocPos)

            // Premultiplied alpha blending
            Gl.glEnable(Gl.GL_BLEND)
            Gl.glBlendFunc(Gl.GL_ONE, Gl.GL_ONE_MINUS_SRC_ALPHA)

            st.Fbo <- mainFbo
            st.ActiveFbo <- mainFbo
            initialized <- true

        let getFlippedTexture () =
            // Blit main FBO -> flipped FBO with Y-flip (src top-to-bottom -> dst bottom-to-top)
            Gl.glBindFramebuffer(Gl.GL_READ_FRAMEBUFFER, mainFbo)
            Gl.glBindFramebuffer(Gl.GL_DRAW_FRAMEBUFFER, flippedFbo)
            Gl.glBlitFramebuffer(0, 0, st.W, st.H, 0, st.H, st.W, 0, Gl.GL_COLOR_BUFFER_BIT, Gl.GL_NEAREST)
            // Flush command queue without stalling the CPU via blocking glFinish
            Gl.glFlush()
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, mainFbo)
            flippedTex

        let present () =
            // Copy the composited scene (mainFbo texture) to the window surface and swap.
            // A 1:1 blit is orientation-correct: the winsys framebuffer is y-flipped by
            // the driver, which exactly undoes the FBO's top-left-origin scene layout.
            Gl.glBindFramebuffer(Gl.GL_READ_FRAMEBUFFER, mainFbo)
            Gl.glBindFramebuffer(Gl.GL_DRAW_FRAMEBUFFER, 0)
            Gl.glBlitFramebuffer(0, 0, st.W, st.H, 0, 0, st.W, st.H, Gl.GL_COLOR_BUFFER_BIT, Gl.GL_NEAREST)
            let blitErr = Gl.glGetError()
            if blitErr <> 0 then
                // ES2-only context (no glBlitFramebuffer): draw the FBO texture as a quad
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, 0)
                Gl.glViewport(0, 0, st.W, st.H)
                Gl.glDisable(Gl.GL_BLEND)
                let passthrough = GlslCompiler.buildPassthroughShader ()
                drawFullscreenQuad passthrough colorTex 0
                Gl.glEnable(Gl.GL_BLEND)
                Gl.glBlendFunc(Gl.GL_ONE, Gl.GL_ONE_MINUS_SRC_ALPHA)
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, mainFbo)
            Egl.eglSwapBuffers(st.Egl.Display, st.Egl.Surface)

        let readback () =
            Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, mainFbo)
            // glReadPixels implicitly synchronizes prior GL commands; no redundant glFinish needed
            let fb = Framebuffer.create st.W st.H Color.black
            let pixelBytes = ensureScratchBytes st (st.W * st.H * 4)
            if pixelBytes.Length > 0 then
                use p = fixed pixelBytes
                Gl.glReadPixels(0, 0, st.W, st.H, Gl.GL_RGBA, Gl.GL_UNSIGNED_BYTE, NativeInterop.NativePtr.toNativeInt p)

            // GL reads bottom-up; flip and merge with software fallback only when dirty
            let fpx = fb.Px.Span
            if softFbHasPixels then
                let spx = softFb.Px.Span
                for y = 0 to st.H - 1 do
                    let srcRow = (st.H - 1 - y) * st.W * 4
                    let dstRow = y * st.W
                    for x = 0 to st.W - 1 do
                        let si = srcRow + x * 4
                        let glPx = Pixel.pack pixelBytes.[si+2] pixelBytes.[si+1] pixelBytes.[si] pixelBytes.[si+3]
                        fpx.[dstRow + x] <- Raster.blendPx spx.[dstRow + x] glPx
            else
                for y = 0 to st.H - 1 do
                    let srcRow = (st.H - 1 - y) * st.W * 4
                    let dstRow = y * st.W
                    for x = 0 to st.W - 1 do
                        let si = srcRow + x * 4
                        fpx.[dstRow + x] <- Pixel.pack pixelBytes.[si+2] pixelBytes.[si+1] pixelBytes.[si] pixelBytes.[si+3]
            fb

        let destroy () =
            if initialized then
                flushTexCache st
                TextShader.releaseCoverage ()
                destroyPool st.FboPool
                let mutable f = mainFbo
                let mutable t = colorTex
                let mutable s = stencilRb
                let mutable f2 = flippedFbo
                let mutable t2 = flippedTex
                Gl.glDeleteFramebuffers(1, &f)
                Gl.glDeleteTextures(1, &t)
                Gl.glDeleteRenderbuffers(1, &s)
                Gl.glDeleteFramebuffers(1, &f2)
                Gl.glDeleteTextures(1, &t2)
                // External contexts are owned (and torn down) by the caller
                if externalEgl.IsNone then Egl.teardown st.Egl
                st.Egl <- { Egl.Display = nativeint 0; Surface = nativeint 0; Context = nativeint 0 }
                initialized <- false

        // Initialize immediately
        initContext ()

        let backend =
            { Init = fun _w _h ->
                // Context already initialized; clear software fallback only if previous frame touched it
                if softFbHasPixels then
                    Raster.clearFb softFb { R = 0uy; G = 0uy; B = 0uy; A = 0uy }
                    softFbHasPixels <- false
                // Ensure EGL context is current
                Egl.eglMakeCurrent(st.Egl.Display, st.Egl.Surface, st.Egl.Surface, st.Egl.Context) |> ignore
                // Keep texture cache warm across frames! getOrUploadTexture validates content via
                // O(1) sample fingerprint and updates mutated backing arrays in-place via glTexSubImage2D.
                st.FrameSerial <- st.FrameSerial + 1L
                evictStaleTexCache st 60L
                // Bind main FBO and clear
                Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, mainFbo)
                st.ActiveClips <- []
                Gl.glDisable(Gl.GL_STENCIL_TEST)
                Gl.glStencilMask(0xFFu)
                st.ActiveFbo <- mainFbo
                Gl.glViewport(0, 0, st.W, st.H)
                Gl.glClearColor(0.0f, 0.0f, 0.0f, 0.0f)
                Gl.glClear(Gl.GL_COLOR_BUFFER_BIT ||| Gl.GL_STENCIL_BUFFER_BIT)
                Gl.glUseProgram(st.Program)

              InitInto = fun _target -> failwith "Persistent GlBackend does not support InitInto"

              Submit = fun cmds ->
                cmds |> List.iter (dispatch st orthoBase Matrix3x2.identity softFb)

              Finish = fun () ->
                // Composite software fallback pixels onto the GL FBO using persistent scratch texture
                // and direct GL_BGRA row-flip upload (0 glGenTextures/glDeleteTextures, 0 per-pixel swizzle).
                if softFbHasPixels then
                    let tex = uploadTopDownToScratchTex st softFb
                    Gl.glBindFramebuffer(Gl.GL_FRAMEBUFFER, mainFbo)
                    Gl.glViewport(0, 0, softFb.W, softFb.H)
                    let passthrough = GlslCompiler.buildPassthroughShader ()
                    drawFullscreenQuad passthrough tex 0
                    restoreMainState st

                // Non-blocking flush keeps GPU pipelined with Present / compositor scanout
                Gl.glFlush()
                // Return empty framebuffer (use Readback only when CPU pixels are explicitly needed)
                Framebuffer.create 1 1 Color.black }

        { Backend = backend
          GetColorTexture = fun () -> colorTex
          GetFlippedTexture = getFlippedTexture
          Present = present
          Readback = readback
          EglDisplay = fun () -> st.Egl.Display
          Destroy = destroy }

    /// Persistent GL backend with its own pbuffer EGL context (headless compositing)
    let createPersistent (w: int) (h: int) : PersistentGlBackend =
        createPersistentImpl None w h

    /// Persistent GL backend on a caller-owned EGL context/surface (e.g. GBM window
    /// surface for DRM scanout). Present() then pushes frames to that surface.
    let createPersistentOn (egl: Egl.EglContext) (w: int) (h: int) : PersistentGlBackend =
        createPersistentImpl (Some egl) w h
