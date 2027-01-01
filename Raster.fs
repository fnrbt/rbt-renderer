namespace Rbt.Renderer

open System.Collections.Generic
#if RBT
open Rbt.Stdlib
open Rbt.Stdlib.Trig
#else
open System.Runtime.Intrinsics
#endif

module Raster =

#if !RBT && !FABLE_COMPILER
    let private reducedImageCache =
        System.Runtime.CompilerServices.ConditionalWeakTable<Framebuffer, System.Collections.Concurrent.ConcurrentDictionary<struct (int * int * int * int * int * int), Framebuffer * Rect>>()

    let getReducedImageCached (srcFb: Framebuffer) (srcRect: Rect) (dstRect: Rect) (transform: Matrix3x2) : Framebuffer * Rect * Rect * bool =
        let sx, sy = float srcRect.Pos.X, float srcRect.Pos.Y
        let sw, sh = float srcRect.Size.X, float srcRect.Size.Y
        let dx, dy = float dstRect.Pos.X, float dstRect.Pos.Y
        let dw, dh = float dstRect.Size.X, float dstRect.Size.Y
        let xAxis = sqrt (transform.M11 * transform.M11 + transform.M12 * transform.M12)
        let yAxis = sqrt (transform.M21 * transform.M21 + transform.M22 * transform.M22)
        let determinant = abs (transform.M11 * transform.M22 - transform.M12 * transform.M21)
        let xLength = if yAxis > 0.0 then abs dw * determinant / yAxis else 0.0
        let yLength = if xAxis > 0.0 then abs dh * determinant / xAxis else 0.0
        let isAxisAlignedUnscaled =
            transform.M11 = 1.0 && transform.M12 = 0.0 && transform.M21 = 0.0 && transform.M22 = 1.0
        if srcFb.W <= 0 || srcFb.H <= 0 || sw <= 0.0 || sh <= 0.0 || xLength <= 0.0 || yLength <= 0.0 ||
           (xLength >= sw && yLength >= sh) then
            srcFb, srcRect, dstRect, true
        else
            let targetW =
                if isAxisAlignedUnscaled then float (max 1 (int (round (min sw xLength))))
                else min sw xLength
            let targetH =
                if isAxisAlignedUnscaled then float (max 1 (int (round (min sh yLength))))
                else min sh yLength
            let rw = max 1 (int (ceil targetW))
            let rh = max 1 (int (ceil targetH))
            let key =
                struct (
                    int (round (sx * 100.0)),
                    int (round (sy * 100.0)),
                    int (round (sw * 100.0)),
                    int (round (sh * 100.0)),
                    rw,
                    rh)
            let perFb = reducedImageCache.GetOrCreateValue(srcFb)
            let reducedFb, reducedSrc =
                perFb.GetOrAdd(key, fun _ ->
                    let targetDst = rect dx dy (float rw) (float rh)
                    ImageReduction.prepare srcFb srcRect targetDst Matrix3x2.identity)
            if isAxisAlignedUnscaled && xLength <= sw && yLength <= sh
               && abs (float reducedFb.W - dw) <= 1.0 && abs (float reducedFb.H - dh) <= 1.0 then
                reducedFb, reducedSrc, rect dx dy (float reducedFb.W) (float reducedFb.H), false
            else
                reducedFb, reducedSrc, dstRect, true
#endif

    // ── Temp framebuffer pool ──
    // Avoids allocating ~3MB per Group/Clip/Mask/etc. per frame.
#if RBT
    // The native compositor renders on its event thread. Arrays expose their full
    // length to filters, so only reuse a buffer with exactly the requested size.
    [<RcAttrs.PerProc>]
    let mutable private fbPool : uint32[] list = []

    let private rentFb clear (w: int) (h: int) : Framebuffer =
        let size = w * h
        let px =
            match fbPool with
            | arr :: rest ->
                fbPool <- rest
                if arr.Length = size then
                    if clear then Array.fill arr 0 size 0u
                    arr
                else Array.zeroCreate size
            | [] -> Array.zeroCreate size
        Framebuffer.ofArray px w h

    let private releaseTempFb (fb: Framebuffer) =
        fbPool <- fb.Px :: fbPool
#else
    // THREAD-LOCAL: rendering uses this pool as per-frame scratch, so giving each thread its own
    // pool lets frames render concurrently (parallel encode) without racing on push/pop.
    let private fbPool = new System.Threading.ThreadLocal<ResizeArray<uint32[]>>(fun () -> ResizeArray<uint32[]>(16))

    let private rentFb clear (w: int) (h: int) : Framebuffer =
        let pool = fbPool.Value
        let size = w * h
        let mutable bestIdx = -1
        let mutable bestLen = System.Int32.MaxValue
        for i = 0 to pool.Count - 1 do
            let len = pool.[i].Length
            if len >= size && len < bestLen then
                bestLen <- len
                bestIdx <- i
        let px =
            if bestIdx >= 0 then
                let arr = pool.[bestIdx]
                pool.RemoveAt(bestIdx)
                if clear then System.Array.Clear(arr, 0, size)
                arr
            elif clear then
                Array.zeroCreate size
            else
                System.GC.AllocateUninitializedArray<uint32>(size)
        { W = w; H = h; Px = System.Memory(px, 0, size) }

    let private releaseTempFb (fb: Framebuffer) =
        match Framebuffer.tryGetArray fb with
        | Some arr ->
            let pool = fbPool.Value
            if pool.Count < 16 then
                pool.Add(arr)
            else
                let mutable minIdx = 0
                let mutable minLen = pool.[0].Length
                for i = 1 to pool.Count - 1 do
                    let len = pool.[i].Length
                    if len < minLen then
                        minLen <- len
                        minIdx <- i
                if arr.Length > minLen then
                    pool.[minIdx] <- arr
        | None -> ()
#endif

    let private getTempFb w h = rentFb true w h

    // Clips start from the backdrop, not a transparent layer. Populate every
    // pixel before dispatch, including pixels outside a nonrectangular mask:
    // filters may sample them.
    let private copyRegion (src: Framebuffer) x y w h =
        let dst = rentFb false w h
        if w = src.W then Framebuffer.blit src (y * w) dst 0 (w * h)
        else
            for row = 0 to h - 1 do
                Framebuffer.blit src ((y + row) * src.W + x) dst (row * w) w
        dst

    let private restoreRegion (dst: Framebuffer) x y (src: Framebuffer) =
        for row = 0 to src.H - 1 do
            Framebuffer.blit src (row * src.W) dst ((y + row) * dst.W + x) src.W
        releaseTempFb src

    /// Blend two packed BGRA premultiplied pixels (delegates to Pixel.blend)
    let inline blendPx (src: uint32) (dst: uint32) : uint32 = Pixel.blend src dst

    /// Legacy Color blend for blendWithMode (rare blend modes that need channel extraction)
    let blend (src: Color) (dst: Color) =
        if src.A = 255uy then src
        elif src.A = 0uy then dst
        else
            let inv = 255 - int src.A
            let r = int src.R + (int dst.R * inv + 128) / 255
            let g = int src.G + (int dst.G * inv + 128) / 255
            let b = int src.B + (int dst.B * inv + 128) / 255
            let a = int src.A + (int dst.A * inv + 128) / 255
            { R = byte r; G = byte g; B = byte b; A = byte a }

    let rgbToHsl (r: float) (g: float) (b: float) =
        let cmax = max r (max g b)
        let cmin = min r (min g b)
        let d = cmax - cmin
        let l = (cmax + cmin) / 2.0
        if d < 1e-10 then (0.0, 0.0, l)
        else
            let s = if l <= 0.5 then d / (cmax + cmin) else d / (2.0 - cmax - cmin)
            let h =
                if cmax = r then (g - b) / d + (if g < b then 6.0 else 0.0)
                elif cmax = g then (b - r) / d + 2.0
                else (r - g) / d + 4.0
            (h / 6.0, s, l)

    let hslToRgb (h: float) (s: float) (l: float) =
        if s < 1e-10 then (l, l, l)
        else
            let q = if l < 0.5 then l * (1.0 + s) else l + s - l * s
            let p = 2.0 * l - q
            let hue2rgb p q (t: float) =
                let t = if t < 0.0 then t + 1.0 elif t > 1.0 then t - 1.0 else t
                if t < 1.0/6.0 then p + (q - p) * 6.0 * t
                elif t < 1.0/2.0 then q
                elif t < 2.0/3.0 then p + (q - p) * (2.0/3.0 - t) * 6.0
                else p
            (hue2rgb p q (h + 1.0/3.0), hue2rgb p q h, hue2rgb p q (h - 1.0/3.0))

    let hslLum (r: float) (g: float) (b: float) = 0.299 * r + 0.587 * g + 0.114 * b

    let hslSat (r: float) (g: float) (b: float) = max r (max g b) - min r (min g b)

    let clipColor (r: float) (g: float) (b: float) =
        let l = hslLum r g b
        let n = min r (min g b)
        let x = max r (max g b)
        let mutable r, g, b = r, g, b
        if n < 0.0 && l <> n then
            let f = l / (l - n)
            r <- l + (r - l) * f
            g <- l + (g - l) * f
            b <- l + (b - l) * f
        if x > 1.0 && x <> l then
            let f = (1.0 - l) / (x - l)
            r <- l + (r - l) * f
            g <- l + (g - l) * f
            b <- l + (b - l) * f
        (r, g, b)

    let setLum (r: float) (g: float) (b: float) (l: float) =
        let d = l - hslLum r g b
        clipColor (r + d) (g + d) (b + d)
    /// PDF nonseparable blending uses SetSat on RGB components, not an HSL
    /// hue/saturation conversion (which shifts the intermediate luminance).
    let setSat (r: float) (g: float) (b: float) (sat: float) =
        let lo = min r (min g b)
        let hi = max r (max g b)
        if hi <= lo then (0.0, 0.0, 0.0)
        else
            let mid = r + g + b - lo - hi
            let middle = (mid - lo) * sat / (hi - lo)
            let channel c = if c >= hi then sat elif c <= lo then 0.0 else middle
            (channel r, channel g, channel b)


    let blendWithMode (mode: BlendMode) (srcPx: uint32) (dstPx: uint32) : uint32 =
        // Both src and dst are in premultiplied alpha space
        match mode with
        | Normal -> blendPx srcPx dstPx
        | _ ->
            let src = Pixel.toColor srcPx
            let dst = Pixel.toColor dstPx
            let result =
                match mode with
                // Porter-Duff modes operate directly in premultiplied space
                | SrcIn ->
                    let da = float dst.A / 255.0
                    let f (v: byte) = byte (min 255.0 (float v * da))
                    { R = f src.R; G = f src.G; B = f src.B; A = f src.A }
                | SrcOut ->
                    let inv = 1.0 - float dst.A / 255.0
                    let f (v: byte) = byte (min 255.0 (float v * inv))
                    { R = f src.R; G = f src.G; B = f src.B; A = f src.A }
                | DstOver ->
                    let inv = 1.0 - float dst.A / 255.0
                    let ch (s: byte) (d: byte) = byte (min 255.0 (float d + float s * inv))
                    let oa = float dst.A + float src.A * inv
                    { R = ch src.R dst.R; G = ch src.G dst.G; B = ch src.B dst.B; A = byte (min 255.0 oa) }
                | DstAtop ->
                    let sa = float src.A / 255.0
                    let inv = 1.0 - float dst.A / 255.0
                    let ch (s: byte) (d: byte) = byte (min 255.0 (float d * sa + float s * inv))
                    { R = ch src.R dst.R; G = ch src.G dst.G; B = ch src.B dst.B; A = src.A }
                | Xor ->
                    let invS = 1.0 - float src.A / 255.0
                    let invD = 1.0 - float dst.A / 255.0
                    let ch (s: byte) (d: byte) = byte (min 255.0 (float s * invD + float d * invS))
                    let oa = float src.A * invD + float dst.A * invS
                    { R = ch src.R dst.R; G = ch src.G dst.G; B = ch src.B dst.B; A = byte (min 255.0 oa) }
                | _ ->
                    // Separable and HSL blend modes: unpremultiply, compute blend, premul composite
                    let sa = float src.A / 255.0
                    let da = float dst.A / 255.0
                    let oa = sa + da * (1.0 - sa)
                    if oa < 1e-10 then { R = 0uy; G = 0uy; B = 0uy; A = 0uy }
                    else
                        // Unpremultiply to get straight-alpha color values
                        let cs_r = if sa > 1e-10 then float src.R / (sa * 255.0) else 0.0
                        let cs_g = if sa > 1e-10 then float src.G / (sa * 255.0) else 0.0
                        let cs_b = if sa > 1e-10 then float src.B / (sa * 255.0) else 0.0
                        let cd_r = if da > 1e-10 then float dst.R / (da * 255.0) else 0.0
                        let cd_g = if da > 1e-10 then float dst.G / (da * 255.0) else 0.0
                        let cd_b = if da > 1e-10 then float dst.B / (da * 255.0) else 0.0
                        let (br, bg, bb) =
                            match mode with
                            | Hue ->
                                let (r, g, b) = setSat cs_r cs_g cs_b (hslSat cd_r cd_g cd_b)
                                setLum r g b (hslLum cd_r cd_g cd_b)
                            | Saturation ->
                                let (r, g, b) = setSat cd_r cd_g cd_b (hslSat cs_r cs_g cs_b)
                                setLum r g b (hslLum cd_r cd_g cd_b)
                            | ColorMode ->
                                setLum cs_r cs_g cs_b (hslLum cd_r cd_g cd_b)
                            | Luminosity ->
                                setLum cd_r cd_g cd_b (hslLum cs_r cs_g cs_b)
                            | _ ->
                                // Separable blend function B(Cs, Cd) per channel
                                let bfn sv dv =
                                    match mode with
                                    | Multiply -> sv * dv
                                    | Screen -> sv + dv - sv * dv
                                    | Overlay ->
                                        if dv < 0.5 then 2.0 * sv * dv
                                        else 1.0 - 2.0 * (1.0 - sv) * (1.0 - dv)
                                    | HardLight ->
                                        if sv <= 0.5 then 2.0 * sv * dv
                                        else 1.0 - 2.0 * (1.0 - sv) * (1.0 - dv)
                                    | Darken -> min sv dv
                                    | Lighten -> max sv dv
                                    | ColorDodge ->
                                        if dv <= 0.0 then 0.0
                                        elif sv >= 1.0 then 1.0
                                        else min 1.0 (dv / (1.0 - sv))
                                    | ColorBurn ->
                                        if dv >= 1.0 then 1.0
                                        elif sv <= 0.0 then 0.0
                                        else 1.0 - min 1.0 ((1.0 - dv) / sv)
                                    | SoftLight ->
                                        if sv <= 0.5 then dv - (1.0 - 2.0 * sv) * dv * (1.0 - dv)
                                        else
                                            let d = if dv <= 0.25 then ((16.0 * dv - 12.0) * dv + 4.0) * dv else sqrt dv
                                            dv + (2.0 * sv - 1.0) * (d - dv)
                                    | Difference -> abs (sv - dv)
                                    | Exclusion -> sv + dv - 2.0 * sv * dv
                                    | _ -> sv
                                (bfn cs_r cd_r, bfn cs_g cd_g, bfn cs_b cd_b)
                        // Standard premul compositing: out = (1-da)*src + (1-sa)*dst + sa*da*B
                        let compose (srcP: byte) (dstP: byte) (bv: float) =
                            let v = (1.0 - da) * float srcP + (1.0 - sa) * float dstP + sa * da * bv * 255.0
                            byte (max 0.0 (min 255.0 v))
                        { R = compose src.R dst.R br; G = compose src.G dst.G bg; B = compose src.B dst.B bb; A = byte (oa * 255.0) }
            Pixel.fromColor result

    let putPixel (fb: Framebuffer) x y (c: Color) =
        if x >= 0 && x < fb.W && y >= 0 && y < fb.H then
            let px = fb.Pixels
            let i = y * fb.W + x
            px.[i] <- blendPx (Pixel.fromColorPremul c) px.[i]

    /// Write a pre-packed premultiplied pixel with bounds check
    let inline putPx (fb: Framebuffer) x y (ppx: uint32) =
        if x >= 0 && x < fb.W && y >= 0 && y < fb.H then
            let px = fb.Pixels
            let i = y * fb.W + x
            px.[i] <- blendPx ppx px.[i]

    let applySpread (spread: SpreadMode) (t: float) =
        match spread with
        | Pad -> t |> max 0.0 |> min 1.0
        | Reflect ->
            let t2 = t - 2.0 * floor (t / 2.0)
            if t2 > 1.0 then 2.0 - t2 else t2
        | Repeat ->
            let t' = t - floor t
            if t' < 0.0 then t' + 1.0 else t'

    let private sortedStopsArray (stops: GradientStop list) : GradientStop[] =
        match stops with
        | [] -> [||]
        | [s] -> [| s |]
        | first :: rest ->
            let mutable prev = first.Offset
            let mutable sorted = true
            let mutable count = 1
            let mutable cur = rest
            while not cur.IsEmpty do
                let h = cur.Head
                if h.Offset < prev then sorted <- false
                prev <- h.Offset
                count <- count + 1
                cur <- cur.Tail
            if sorted then
                let arr = Array.zeroCreate<GradientStop> count
                let mutable i = 0
                let mutable c = stops
                while not c.IsEmpty do
                    arr.[i] <- c.Head
                    i <- i + 1
                    c <- c.Tail
                arr
            else
                stops |> List.sortBy (fun s -> s.Offset) |> List.toArray

    let sampleGradientStops (stops: GradientStop list) (t: float) =
        let sorted = stops |> List.sortBy (fun s -> s.Offset)
        match sorted with
        | [] -> Color.black
        | [s] -> s.StopColor
        | _ ->
            if t <= sorted.Head.Offset then sorted.Head.StopColor
            elif t >= (List.last sorted).Offset then (List.last sorted).StopColor
            else
                let rec findPair lst =
                    match lst with
                    | a :: (b :: _ as rest) ->
                        if t >= a.Offset && t <= b.Offset then (a, b)
                        else findPair rest
                    | _ -> (sorted.Head, sorted.Head)
                let (a, b) = findPair sorted
                let f = if b.Offset = a.Offset then 0.0 else (t - a.Offset) / (b.Offset - a.Offset)
                // Interpolate in premultiplied-alpha space (as browsers do, and to
                // match this backend's premultiplied compositing): a fade to a
                // transparent stop keeps the opaque neighbour's hue rather than
                // bleeding through black. Returned as straight (un-premul) Color
                // since the rest of the pipeline premultiplies at composite time.
                let c0 = a.StopColor
                let c1 = b.StopColor
                let a0 = float c0.A / 255.0
                let a1 = float c1.A / 255.0
                let lf (v0: float) (v1: float) = v0 + (v1 - v0) * f
                let pr = lf (float c0.R * a0) (float c1.R * a1)
                let pg = lf (float c0.G * a0) (float c1.G * a1)
                let pb = lf (float c0.B * a0) (float c1.B * a1)
                let pa = lf a0 a1
                if pa <= 0.0 then Color.rgba 0uy 0uy 0uy 0uy
                else
                    // pr/pg/pb are premultiplied in 0..255; un-premultiply by /pa.
                    let toByte (v: float) = byte (max 0.0 (min 255.0 (v / pa + 0.5)))
                    Color.rgba (toByte pr) (toByte pg) (toByte pb) (byte (max 0.0 (min 255.0 (pa * 255.0 + 0.5))))

    let sampleGradientStopsSorted (sorted: GradientStop[]) (t: float) : Color =
        if sorted.Length = 0 then Color.black
        elif sorted.Length = 1 || t <= sorted.[0].Offset then sorted.[0].StopColor
        elif t >= sorted.[sorted.Length - 1].Offset then sorted.[sorted.Length - 1].StopColor
        else
            let mutable idx = 0
            while idx + 1 < sorted.Length && not (t >= sorted.[idx].Offset && t <= sorted.[idx + 1].Offset) do
                idx <- idx + 1
            let a = sorted.[idx]
            let b = sorted.[min (idx + 1) (sorted.Length - 1)]
            let f = if b.Offset = a.Offset then 0.0 else (t - a.Offset) / (b.Offset - a.Offset)
            let c0 = a.StopColor
            let c1 = b.StopColor
            let inline lf (v0: float) (v1: float) = v0 + (v1 - v0) * f
            if c0.A = 255uy && c1.A = 255uy then
                let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v + 0.5)))
                Color.rgba
                    (toByte (lf (float c0.R) (float c1.R)))
                    (toByte (lf (float c0.G) (float c1.G)))
                    (toByte (lf (float c0.B) (float c1.B)))
                    255uy
            else
                let a0 = float c0.A / 255.0
                let a1 = float c1.A / 255.0
                let pr = lf (float c0.R * a0) (float c1.R * a1)
                let pg = lf (float c0.G * a0) (float c1.G * a1)
                let pb = lf (float c0.B * a0) (float c1.B * a1)
                let pa = lf a0 a1
                if pa <= 0.0 then Color.rgba 0uy 0uy 0uy 0uy
                else
                    let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v / pa + 0.5)))
                    Color.rgba (toByte pr) (toByte pg) (toByte pb) (byte (max 0.0 (min 255.0 (pa * 255.0 + 0.5))))

    let sampleGradientStopsSortedPremul (sorted: GradientStop[]) (t: float) =
        if sorted.Length = 0 then
            Pixel.fromColorPremul Color.black
        elif sorted.Length = 1 || t <= sorted.[0].Offset then
            Pixel.fromColorPremul sorted.[0].StopColor
        elif t >= sorted.[sorted.Length - 1].Offset then
            Pixel.fromColorPremul sorted.[sorted.Length - 1].StopColor
        else
            let mutable idx = 0
            while idx + 1 < sorted.Length && not (t >= sorted.[idx].Offset && t <= sorted.[idx + 1].Offset) do
                idx <- idx + 1
            let a = sorted.[idx]
            let b = sorted.[min (idx + 1) (sorted.Length - 1)]
            let f = if b.Offset = a.Offset then 0.0 else (t - a.Offset) / (b.Offset - a.Offset)
            let c0 = a.StopColor
            let c1 = b.StopColor
            let a0 = float c0.A / 255.0
            let a1 = float c1.A / 255.0
            let lf (v0: float) (v1: float) = v0 + (v1 - v0) * f
            let pr = lf (float c0.R * a0) (float c1.R * a1)
            let pg = lf (float c0.G * a0) (float c1.G * a1)
            let pb = lf (float c0.B * a0) (float c1.B * a1)
            let pa = lf a0 a1
            if pa <= 0.0 then 0u
            else
                let toByte (v: float) = byte (max 0.0 (min 255.0 (v + 0.5)))
                Pixel.pack (toByte pb) (toByte pg) (toByte pr) (byte (max 0.0 (min 255.0 (pa * 255.0 + 0.5))))

    let inline private clampIndex (maxIndex: int) (value: int) =
        if value < 0 then 0
        elif value > maxIndex then maxIndex
        else value

    let inline private mixBilinear (c00: uint32) (c10: uint32) (c01: uint32) (c11: uint32) (fx: float) (fy: float) : uint32 =
        let inline lerp (a: byte) (b: byte) t = float a + (float b - float a) * t
        // Truncate each horizontal interpolation before mixing the rows.
        let inline channel a b c d =
            let v = lerp (byte (lerp a b fx)) (byte (lerp c d fx)) fy
            byte (max 0.0 (min 255.0 v))
        Pixel.pack
            (channel (Pixel.b c00) (Pixel.b c10) (Pixel.b c01) (Pixel.b c11))
            (channel (Pixel.g c00) (Pixel.g c10) (Pixel.g c01) (Pixel.g c11))
            (channel (Pixel.r c00) (Pixel.r c10) (Pixel.r c01) (Pixel.r c11))
            (channel (Pixel.a c00) (Pixel.a c10) (Pixel.a c01) (Pixel.a c11))

    let sampleBilinear (src: Framebuffer) (u: float) (v: float) : uint32 =
        let x0 = int (floor u)
        let y0 = int (floor v)
        let fx = u - float x0
        let fy = v - float y0
        let left = clampIndex (src.W - 1) x0
        let top = clampIndex (src.H - 1) y0 * src.W
        let spx = src.Pixels
        let c00 = spx.[top + left]
        // Test the actual sample rather than assuming a 1:1 transform maps
        // exactly to texel centers after division and rescaling.
        if fx = 0.0 && fy = 0.0 then c00
        else
            let right = clampIndex (src.W - 1) (x0 + 1)
            let bottom = clampIndex (src.H - 1) (y0 + 1) * src.W
            let c10 = spx.[top + right]
            let c01 = spx.[bottom + left]
            let c11 = spx.[bottom + right]
            mixBilinear c00 c10 c01 c11 fx fy

    let samplePaintAt (paint: Paint) (x: int) (y: int) =
        match paint with
        | NoPaint -> Color.black
        | Solid c -> c
        | LinearGradient (p0, p1, stops, spread) ->
            let dx = float p1.X - float p0.X
            let dy = float p1.Y - float p0.Y
            let len2 = dx * dx + dy * dy
            if len2 < 0.0001 then
                match stops with
                | [] -> Color.black
                | s :: _ -> s.StopColor
            else
                let px = float x - float p0.X
                let py = float y - float p0.Y
                let tRaw = (px * dx + py * dy) / len2
                let t = applySpread spread tRaw
                sampleGradientStops stops t
        | RadialGradient (center, radius, stops, spread) ->
            let r = float radius
            if r < 0.0001 then
                match stops with
                | [] -> Color.black
                | s :: _ -> s.StopColor
            else
                let dx = float x - float center.X
                let dy = float y - float center.Y
                let dist = sqrt (dx * dx + dy * dy)
                let tRaw = dist / r
                let t = applySpread spread tRaw
                sampleGradientStops stops t
        | ConicGradient (center, angle, stops, spread) ->
            let dx = float x - float center.X
            let dy = float y - float center.Y
            let theta = atan2 dy dx
            let pi2 = 2.0 * System.Math.PI
            let mutable tRaw = (theta - angle) / pi2
            tRaw <- tRaw - floor tRaw
            let t = applySpread spread tRaw
            sampleGradientStops stops t
        | FocalRadialGradient (center, radius, focus, stops, spread) ->
            let r = float radius
            if r < 0.0001 then
                match stops with
                | [] -> Color.black
                | s :: _ -> s.StopColor
            else
                let fx = float focus.X - float center.X
                let fy = float focus.Y - float center.Y
                let dx = float x - float focus.X
                let dy = float y - float focus.Y
                let a = dx * dx + dy * dy
                let b = 2.0 * (dx * fx + dy * fy)
                let c = fx * fx + fy * fy - r * r
                let disc = b * b - 4.0 * a * c
                let tRaw =
                    if disc < 0.0 || a < 1e-10 then
                        let dist = sqrt (dx * dx + dy * dy)
                        dist / r
                    else
                        let sq = sqrt disc
                        let t1 = (-b + sq) / (2.0 * a)
                        let t2 = (-b - sq) / (2.0 * a)
                        let t = if t1 > 0.0 then t1 else t2
                        if t > 0.0 then 1.0 / t else 0.0
                let t = applySpread spread tRaw
                sampleGradientStops stops t
        | TilingPaint (src, xform, tileX, tileY) ->
            let inv = Matrix3x2.inverse xform
            let u = inv.M11 * float x + inv.M21 * float y + inv.DX
            let v = inv.M12 * float x + inv.M22 * float y + inv.DY
            let applyTile (mode: SpreadMode) (coord: float) (size: int) =
                let s = float size
                match mode with
                | Pad -> max 0.0 (min (s - 1.0) coord)
                | Repeat ->
                    let t = coord - s * floor (coord / s)
                    if t < 0.0 then t + s else t
                | Reflect ->
                    let t = coord / s
                    let t2 = t - 2.0 * floor (t / 2.0)
                    let t' = if t2 > 1.0 then 2.0 - t2 else t2
                    t' * s
            let su = applyTile tileX u src.W
            let sv = applyTile tileY v src.H
            Pixel.toColor (sampleBilinear src su sv) |> Color.fromPremul
        | ImagePaint (src, xform) ->
            let inv = Matrix3x2.inverse xform
            let u = inv.M11 * float x + inv.M21 * float y + inv.DX
            let v = inv.M12 * float x + inv.M22 * float y + inv.DY
            if u < -0.5 || u > float src.W - 0.5 || v < -0.5 || v > float src.H - 0.5 then
                { R = 0uy; G = 0uy; B = 0uy; A = 0uy }
            else
                Pixel.toColor (sampleBilinear src u v) |> Color.fromPremul

    let bresenham (fb: Framebuffer) (a: Vec2) (b: Vec2) (c: Color) (width: float<px>) =
        let x0 = int (float a.X) in let y0 = int (float a.Y)
        let x1 = int (float b.X) in let y1 = int (float b.Y)
        let pixel = Pixel.fromColorPremul c
        PixelRaster.line x0 y0 x1 y1 (int (float width / 2.0)) (fun x y -> putPx fb x y pixel)

#if !RBT && !FABLE_COMPILER
    // Blend one premultiplied, translucent color over a clipped rectangle.
    // Each 16-bit lane holds two channels of a pixel. 255*254 + 128 plus its
    // high byte fits in the lane, so this is Pixel.blend's exact rounding.
    // Premultiplied channels never exceed alpha, so the final sum of source
    // and scaled destination stays within each byte and cannot carry.
    let inline private blendSpan (row: System.Span<uint32>) (src: uint32)
                                 (low: System.Numerics.Vector<uint16>)
                                 (high: System.Numerics.Vector<uint16>)
                                 (bias: System.Numerics.Vector<uint16>)
                                 (inv: System.Numerics.Vector<uint16>)
                                 (source: System.Numerics.Vector<uint16>) =
        let mutable tail = 0
        if System.Numerics.Vector.IsHardwareAccelerated
           && row.Length >= System.Numerics.Vector<uint32>.Count then
            let blocks =
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, System.Numerics.Vector<uint16>>(row)
            for i = 0 to blocks.Length - 1 do
                let dst = blocks.[i]
                let br = let b = (dst &&& low) * inv + bias in (b + (b >>> 8)) >>> 8
                let ga = let b = (dst >>> 8) * inv + bias in (b + (b >>> 8)) &&& high
                blocks.[i] <- source + (br ||| ga)
            tail <- blocks.Length * System.Numerics.Vector<uint32>.Count
        for x = tail to row.Length - 1 do
            row.[x] <- blendPx src row.[x]

    let private blendRect (px: System.Span<uint32>) stride x0 y0 x1 y1 (src: uint32) =
        let low = System.Numerics.Vector<uint16>(0x00ffus)
        let high = System.Numerics.Vector<uint16>(0xff00us)
        let bias = System.Numerics.Vector<uint16>(0x0080us)
        let inv = System.Numerics.Vector<uint16>(uint16 (255u - (src >>> 24)))
        let source = System.Numerics.Vector.AsVectorUInt16(System.Numerics.Vector<uint32>(src))
        for y = y0 to y1 - 1 do
            blendSpan (px.Slice(y * stride + x0, x1 - x0)) src low high bias inv source

    let private pixelsOverlap (a: System.Span<uint32>) (b: System.Span<uint32>) : bool =
        let a : System.ReadOnlySpan<uint32> = System.Span<uint32>.op_Implicit a
        let b : System.ReadOnlySpan<uint32> = System.Span<uint32>.op_Implicit b
        System.MemoryExtensions.Overlaps<uint32>(a, b)

    let private samePixels (a: System.Span<uint32>) (b: System.Span<uint32>) : bool =
        let a : System.ReadOnlySpan<uint32> = System.Span<uint32>.op_Implicit a
        let b : System.ReadOnlySpan<uint32> = System.Span<uint32>.op_Implicit b
        System.MemoryExtensions.SequenceEqual<uint32>(a, b)

    // Pixel.blend for two rows of equal length. Sources need not be
    // premultiplied: channel sums stay 9 bits wide in 16-bit lanes and are
    // recombined with OR, as in the scalar code. The rows must not overlap;
    // callers check, since overlapping rows need forward pixel order.
    let private blendRow (src: System.Span<uint32>) (dst: System.Span<uint32>) =
        let mutable tail = 0
        if System.Numerics.Vector.IsHardwareAccelerated
           && src.Length >= System.Numerics.Vector<uint32>.Count then
            let alphaMask = System.Numerics.Vector<uint32>(0xff000000u)
            let mask = System.Numerics.Vector<uint32>(0x00ff00ffu)
            let full = System.Numerics.Vector<uint32>(255u)
            let bias = System.Numerics.Vector<uint16>(0x0080us)
            let zero = System.Numerics.Vector<uint32>.Zero
            let srcBlocks =
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, System.Numerics.Vector<uint32>>(src)
            let dstBlocks =
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, System.Numerics.Vector<uint32>>(dst)
            for i = 0 to srcBlocks.Length - 1 do
                let s = srcBlocks.[i]
                let alpha = s &&& alphaMask
                if System.Numerics.Vector.EqualsAll<uint32>(alpha, alphaMask) then
                    dstBlocks.[i] <- s
                elif not (System.Numerics.Vector.EqualsAll<uint32>(alpha, zero)) then
                    let d = dstBlocks.[i]
                    let inv = full - (s >>> 24)
                    let inv16 = System.Numerics.Vector.AsVectorUInt16(inv ||| (inv <<< 16))
                    let inline scale (pair: System.Numerics.Vector<uint32>) =
                        let biased = System.Numerics.Vector.AsVectorUInt16(pair) * inv16 + bias
                        System.Numerics.Vector.AsVectorUInt32((biased + (biased >>> 8)) >>> 8)
                    let rb = (s &&& mask) + scale (d &&& mask)
                    let ag = ((s >>> 8) &&& mask) + scale ((d >>> 8) &&& mask)
                    // Zero alpha keeps the destination even if color bits are set.
                    let hidden = System.Numerics.Vector.Equals<uint32>(alpha, zero)
                    dstBlocks.[i] <-
                        System.Numerics.Vector.ConditionalSelect<uint32>(hidden, d, rb ||| (ag <<< 8))
            tail <- srcBlocks.Length * System.Numerics.Vector<uint32>.Count
        for x = tail to src.Length - 1 do
            let p = src.[x]
            if Pixel.a p <> 0uy then dst.[x] <- blendPx p dst.[x]

    // blendRow for rows that may overlap. Each store must be visible to later
    // source reads, so this goes one pixel at a time in forward order.
    let private blendRowForward (src: System.Span<uint32>) (dst: System.Span<uint32>) =
        // Tie the lengths together so one loop bound can cover both spans.
        let dst = dst.Slice(0, src.Length)
        let mutable x = 0
        while x < src.Length do
            let p = src.[x]
            // Skip the store, not just the blend, for transparent pixels.
            if p >>> 24 <> 0u then
                let d = &dst.[x]
                d <- blendPx p d
            x <- x + 1

    // Bit-exact match for scanlinePaintAAXY 2-stop translucent Pad gradients (NO FMA).
    // Matches: Color.rgba (clamp(pr/pa + 0.5)) ... (clamp(pa*255 + 0.5)) |> Pixel.fromColorPremul
    // where Pixel.fromColorPremul uses: u = c * ai + 128; (u + (u >>> 8)) >>> 8.
    let inline private write2StopTranslucentPad4 (outBuf: System.Span<uint32>) (dstOff: int)
                                                 (tRaw: Vector256<double>)
                                                 (vO0: Vector256<double>) (vO1: Vector256<double>) (vDOff: Vector256<double>)
                                                 (vPr0: Vector256<double>) (vDpr: Vector256<double>)
                                                 (vPg0: Vector256<double>) (vDpg: Vector256<double>)
                                                 (vPb0: Vector256<double>) (vDpb: Vector256<double>)
                                                 (vA0: Vector256<double>) (vDa: Vector256<double>)
                                                 (vZero: Vector256<double>) (vHalf: Vector256<double>) (v255: Vector256<double>)
                                                 (vFull0: Vector128<uint32>) (vFull1: Vector128<uint32>)
                                                 (full0: uint32) (full1: uint32) =
        let leMask = X86.Avx.Compare(tRaw, vO0, X86.FloatComparisonMode.OrderedLessThanOrEqualNonSignaling)
        let leBits = X86.Avx.MoveMask(leMask)
        if leBits = 0xF then
            System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(outBuf.Slice(dstOff, 4)).[0] <- vFull0
        else
            let geMask = X86.Avx.Compare(tRaw, vO1, X86.FloatComparisonMode.OrderedGreaterThanOrEqualNonSignaling)
            let geBits = X86.Avx.MoveMask(geMask)
            if geBits = 0xF then
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(outBuf.Slice(dstOff, 4)).[0] <- vFull1
            else
                let f = X86.Avx.Divide(X86.Avx.Subtract(tRaw, vO0), vDOff)
                let pr = X86.Avx.Add(vPr0, X86.Avx.Multiply(vDpr, f))
                let pg = X86.Avx.Add(vPg0, X86.Avx.Multiply(vDpg, f))
                let pb = X86.Avx.Add(vPb0, X86.Avx.Multiply(vDpb, f))
                let pa = X86.Avx.Add(vA0, X86.Avx.Multiply(vDa, f))
                let paPosBits = X86.Avx.MoveMask(X86.Avx.Compare(pa, vZero, X86.FloatComparisonMode.OrderedGreaterThanNonSignaling))
                let r = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Divide(pr, pa), vHalf)))
                let g = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Divide(pg, pa), vHalf)))
                let b = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Divide(pb, pa), vHalf)))
                let a = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Multiply(pa, v255), vHalf)))
                let ri = X86.Avx.ConvertToVector128Int32WithTruncation(r)
                let gi = X86.Avx.ConvertToVector128Int32WithTruncation(g)
                let bi = X86.Avx.ConvertToVector128Int32WithTruncation(b)
                let ai = X86.Avx.ConvertToVector128Int32WithTruncation(a)
                let v128 = Vector128.Create(128)
                let inline pm (c: Vector128<int>) =
                    let u = Vector128.Add(Vector128.Multiply(c, ai), v128)
                    Vector128.ShiftRightLogical(Vector128.Add(u, Vector128.ShiftRightLogical(u, 8)), 8)
                let prI = pm ri
                let pgI = pm gi
                let pbI = pm bi
                let packed = Vector128.BitwiseOr(Vector128.BitwiseOr(pbI, Vector128.ShiftLeft(pgI, 8)), Vector128.BitwiseOr(Vector128.ShiftLeft(prI, 16), Vector128.ShiftLeft(ai, 24))).AsUInt32()
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(outBuf.Slice(dstOff, 4)).[0] <- packed
                if paPosBits <> 0xF then
                    if (paPosBits &&& 1) = 0 then outBuf.[dstOff] <- 0u
                    if (paPosBits &&& 2) = 0 then outBuf.[dstOff + 1] <- 0u
                    if (paPosBits &&& 4) = 0 then outBuf.[dstOff + 2] <- 0u
                    if (paPosBits &&& 8) = 0 then outBuf.[dstOff + 3] <- 0u
                if leBits <> 0 then
                    if (leBits &&& 1) <> 0 then outBuf.[dstOff] <- full0
                    if (leBits &&& 2) <> 0 then outBuf.[dstOff + 1] <- full0
                    if (leBits &&& 4) <> 0 then outBuf.[dstOff + 2] <- full0
                    if (leBits &&& 8) <> 0 then outBuf.[dstOff + 3] <- full0
                if geBits <> 0 then
                    if (geBits &&& 1) <> 0 then outBuf.[dstOff] <- full1
                    if (geBits &&& 2) <> 0 then outBuf.[dstOff + 1] <- full1
                    if (geBits &&& 4) <> 0 then outBuf.[dstOff + 2] <- full1
                    if (geBits &&& 8) <> 0 then outBuf.[dstOff + 3] <- full1

    // Bit-exact match for fillPaintRect / sampleGradientStopsSortedPremul 2-stop translucent Pad (NO FMA).
    // Directly packs byte(clamp(pr + 0.5)) without un-premul / re-premul.
    // Returns true iff every emitted pixel has R,G,B <= A (safe for SIMD blendRow).
    let inline private write2StopPremulPad4 (outBuf: System.Span<uint32>) (dstOff: int)
                                            (tRaw: Vector256<double>)
                                            (vO0: Vector256<double>) (vO1: Vector256<double>) (vDOff: Vector256<double>)
                                            (vPr0: Vector256<double>) (vDpr: Vector256<double>)
                                            (vPg0: Vector256<double>) (vDpg: Vector256<double>)
                                            (vPb0: Vector256<double>) (vDpb: Vector256<double>)
                                            (vA0: Vector256<double>) (vDa: Vector256<double>)
                                            (vZero: Vector256<double>) (vHalf: Vector256<double>) (v255: Vector256<double>)
                                            (vFull0: Vector128<uint32>) (vFull1: Vector128<uint32>)
                                            (full0: uint32) (full1: uint32) : bool =
        let leMask = X86.Avx.Compare(tRaw, vO0, X86.FloatComparisonMode.OrderedLessThanOrEqualNonSignaling)
        let leBits = X86.Avx.MoveMask(leMask)
        if leBits = 0xF then
            System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(outBuf.Slice(dstOff, 4)).[0] <- vFull0
            true
        else
            let geMask = X86.Avx.Compare(tRaw, vO1, X86.FloatComparisonMode.OrderedGreaterThanOrEqualNonSignaling)
            let geBits = X86.Avx.MoveMask(geMask)
            if geBits = 0xF then
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(outBuf.Slice(dstOff, 4)).[0] <- vFull1
                true
            else
                let f = X86.Avx.Divide(X86.Avx.Subtract(tRaw, vO0), vDOff)
                let pr = X86.Avx.Add(vPr0, X86.Avx.Multiply(vDpr, f))
                let pg = X86.Avx.Add(vPg0, X86.Avx.Multiply(vDpg, f))
                let pb = X86.Avx.Add(vPb0, X86.Avx.Multiply(vDpb, f))
                let pa = X86.Avx.Add(vA0, X86.Avx.Multiply(vDa, f))
                let paPosBits = X86.Avx.MoveMask(X86.Avx.Compare(pa, vZero, X86.FloatComparisonMode.OrderedGreaterThanNonSignaling))
                let r = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(pr, vHalf)))
                let g = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(pg, vHalf)))
                let b = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(pb, vHalf)))
                let a = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Multiply(pa, v255), vHalf)))
                let ri = X86.Avx.ConvertToVector128Int32WithTruncation(r)
                let gi = X86.Avx.ConvertToVector128Int32WithTruncation(g)
                let bi = X86.Avx.ConvertToVector128Int32WithTruncation(b)
                let ai = X86.Avx.ConvertToVector128Int32WithTruncation(a)
                let packed = Vector128.BitwiseOr(Vector128.BitwiseOr(bi, Vector128.ShiftLeft(gi, 8)), Vector128.BitwiseOr(Vector128.ShiftLeft(ri, 16), Vector128.ShiftLeft(ai, 24))).AsUInt32()
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(outBuf.Slice(dstOff, 4)).[0] <- packed
                if paPosBits <> 0xF then
                    if (paPosBits &&& 1) = 0 then outBuf.[dstOff] <- 0u
                    if (paPosBits &&& 2) = 0 then outBuf.[dstOff + 1] <- 0u
                    if (paPosBits &&& 4) = 0 then outBuf.[dstOff + 2] <- 0u
                    if (paPosBits &&& 8) = 0 then outBuf.[dstOff + 3] <- 0u
                if leBits <> 0 then
                    if (leBits &&& 1) <> 0 then outBuf.[dstOff] <- full0
                    if (leBits &&& 2) <> 0 then outBuf.[dstOff + 1] <- full0
                    if (leBits &&& 4) <> 0 then outBuf.[dstOff + 2] <- full0
                    if (leBits &&& 8) <> 0 then outBuf.[dstOff + 3] <- full0
                if geBits <> 0 then
                    if (geBits &&& 1) <> 0 then outBuf.[dstOff] <- full1
                    if (geBits &&& 2) <> 0 then outBuf.[dstOff + 1] <- full1
                    if (geBits &&& 4) <> 0 then outBuf.[dstOff + 2] <- full1
                    if (geBits &&& 8) <> 0 then outBuf.[dstOff + 3] <- full1
                let over = Vector128.BitwiseOr(Vector128.BitwiseOr(Vector128.GreaterThan(ri, ai), Vector128.GreaterThan(gi, ai)), Vector128.GreaterThan(bi, ai))
                Vector128.EqualsAll(over, Vector128<int>.Zero)
#endif

    let fillRect (fb: Framebuffer) (r: Rect) (c: Color) =
        let x0 = max 0 (int (float r.Pos.X))
        let y0 = max 0 (int (float r.Pos.Y))
        let x1 = min fb.W (int (float (r.Pos.X + r.Size.X)))
        let y1 = min fb.H (int (float (r.Pos.Y + r.Size.Y)))
        if x1 <= x0 || y1 <= y0 then () else
        let premul = Pixel.fromColorPremul c
        let pa = Pixel.a premul
        let px = fb.Pixels
        if pa = 255uy then
            // Opaque: overwrite entire spans
            for y = y0 to y1 - 1 do
                Framebuffer.fill fb (y * fb.W + x0) (x1 - x0) premul
        elif pa > 0uy then
            // Semi-transparent: blend, but skip per-pixel bounds check + toPremul
#if !RBT && !FABLE_COMPILER
            blendRect px fb.W x0 y0 x1 y1 premul
#else
            for y = y0 to y1 - 1 do
                let rowOff = y * fb.W
                for x = x0 to x1 - 1 do
                    px.[rowOff + x] <- blendPx premul px.[rowOff + x]
#endif

    let fillPaintRect (fb: Framebuffer) (x: int) (y: int) (w: int) (h: int) (paint: Paint) =
        let x0 = max 0 x
        let y0 = max 0 y
        let x1 = min fb.W (x + w)
        let y1 = min fb.H (y + h)
        if x1 > x0 && y1 > y0 then
            match paint with
            | NoPaint -> ()
            | Solid c -> fillRect fb (rect (float x0) (float y0) (float (x1 - x0)) (float (y1 - y0))) c
            | LinearGradient (p0, p1, stops, spread) ->
                let sorted = sortedStopsArray stops
                let dx = float p1.X - float p0.X
                let dy = float p1.Y - float p0.Y
                let len2 = dx * dx + dy * dy
                if len2 < 0.0001 then
                    let c =
                        if sorted.Length = 0 then Color.black
                        else sorted.[0].StopColor
                    fillRect fb (rect (float x0) (float y0) (float (x1 - x0)) (float (y1 - y0))) c
                else
                    let px = fb.Pixels
                    let invLen2 = 1.0 / len2
                    let stepX = dx * invLen2
                    let p0x = float p0.X
                    let p0y = float p0.Y
                    if dx = 0.0 then
                        // Vertical: t is constant along a scanline.
                        for py = y0 to y1 - 1 do
                            let row = py * fb.W
                            let tRaw = ((float x0 - p0x) * dx + (float py - p0y) * dy) * invLen2
                            let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                            let a = Pixel.a premul
                            if a = 255uy then
                                Framebuffer.fill fb (row + x0) (x1 - x0) premul
                            elif a > 0uy then
#if !RBT && !FABLE_COMPILER
                                // Color and alpha are interpolated and rounded separately, so
                                // a channel can exceed alpha by one. blendRect requires
                                // channels <= alpha; keep the scalar result otherwise.
                                if Pixel.r premul <= a && Pixel.g premul <= a && Pixel.b premul <= a then
                                    blendRect px fb.W x0 py x1 (py + 1) premul
                                else
                                    for pxX = x0 to x1 - 1 do
                                        px.[row + pxX] <- blendPx premul px.[row + pxX]
#else
                                for pxX = x0 to x1 - 1 do
                                    px.[row + pxX] <- blendPx premul px.[row + pxX]
#endif
                    elif dy = 0.0 then
                        // Horizontal: every scanline samples the same colors, so only
                        // the first is sampled. If it is fully opaque, the rest are
                        // copies of it. Otherwise its source colors are kept, and
                        // blended against each remaining row's own destination.
                        let width = x1 - x0
                        let first = y0 * fb.W + x0
                        let mutable colors : uint32[] = [||]
                        let mutable tRaw = ((float x0 - p0x) * dx + (float y0 - p0y) * dy) * invLen2
                        for i = 0 to width - 1 do
                            let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                            let a = Pixel.a premul
                            if a <> 255uy && colors.Length = 0 && y1 - y0 > 1 then
                                // Everything to the left was opaque, so the
                                // framebuffer already holds those source colors.
                                colors <- Array.zeroCreate<uint32> width
                                for k = 0 to i - 1 do
                                    colors.[k] <- px.[first + k]
                            if colors.Length > 0 then colors.[i] <- premul
                            if a = 255uy then
                                px.[first + i] <- premul
                            elif a > 0uy then
                                px.[first + i] <- blendPx premul px.[first + i]
                            tRaw <- tRaw + stepX
                        for py = y0 + 1 to y1 - 1 do
                            let row = py * fb.W + x0
                            if colors.Length = 0 then
                                Framebuffer.blit fb first fb row width
                            else
                                for i = 0 to width - 1 do
                                    // blendPx overwrites for opaque sources and keeps
                                    // the destination for zero alpha.
                                    px.[row + i] <- blendPx colors.[i] px.[row + i]
                    else
#if !RBT && !FABLE_COMPILER
                        if spread = Pad && sorted.Length = 2 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated
                           && sorted.[1].Offset > sorted.[0].Offset
                           && sorted.[0].StopColor.A = 255uy && sorted.[1].StopColor.A = 255uy then
                            let a = sorted.[0]
                            let b = sorted.[1]
                            let o0, o1 = a.Offset, b.Offset
                            let dOff = o1 - o0
                            let c0, c1 = a.StopColor, b.StopColor
                            let full0 = Pixel.pack c0.B c0.G c0.R 255uy
                            let full1 = Pixel.pack c1.B c1.G c1.R 255uy
                            let c0r, c0g, c0b = float c0.R, float c0.G, float c0.B
                            let dR, dG, dB = float c1.R - c0r, float c1.G - c0g, float c1.B - c0b
                            let vO0 = Vector256.Create(o0)
                            let vO1 = Vector256.Create(o1)
                            let vDOff = Vector256.Create(dOff)
                            let vC0r, vDR = Vector256.Create(c0r), Vector256.Create(dR)
                            let vC0g, vDG = Vector256.Create(c0g), Vector256.Create(dG)
                            let vC0b, vDB = Vector256.Create(c0b), Vector256.Create(dB)
                            let vZero = Vector256<double>.Zero
                            let vHalf = Vector256.Create(0.5)
                            let v255 = Vector256.Create(255.0)
                            let vAlpha255 = Vector128.Create(0xFF000000u).AsInt32()
                            let vFull0 = Vector128.Create(full0)
                            let vFull1 = Vector128.Create(full1)
                            for py = y0 to y1 - 1 do
                                let row = py * fb.W
                                let mutable tRaw = ((float x0 - p0x) * dx + (float py - p0y) * dy) * invLen2
                                let mutable pxX = x0
                                while pxX + 4 <= x1 do
                                    let t0 = tRaw
                                    let t1 = t0 + stepX
                                    let t2 = t1 + stepX
                                    let t3 = t2 + stepX
                                    tRaw <- t3 + stepX
                                    let vt = Vector256.Create(t0, t1, t2, t3)
                                    let leMask = X86.Avx.Compare(vt, vO0, X86.FloatComparisonMode.OrderedLessThanOrEqualNonSignaling)
                                    let leBits = X86.Avx.MoveMask(leMask)
                                    let dstOff = row + pxX
                                    if leBits = 0xF then
                                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- vFull0
                                    else
                                        let geMask = X86.Avx.Compare(vt, vO1, X86.FloatComparisonMode.OrderedGreaterThanOrEqualNonSignaling)
                                        let geBits = X86.Avx.MoveMask(geMask)
                                        if geBits = 0xF then
                                            System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- vFull1
                                        else
                                            let f = X86.Avx.Divide(X86.Avx.Subtract(vt, vO0), vDOff)
                                            let r = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0r, X86.Avx.Multiply(vDR, f)), vHalf)))
                                            let g = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0g, X86.Avx.Multiply(vDG, f)), vHalf)))
                                            let b = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0b, X86.Avx.Multiply(vDB, f)), vHalf)))
                                            let ri = X86.Avx.ConvertToVector128Int32WithTruncation(r)
                                            let gi = X86.Avx.ConvertToVector128Int32WithTruncation(g)
                                            let bi = X86.Avx.ConvertToVector128Int32WithTruncation(b)
                                            let packed = Vector128.BitwiseOr(Vector128.BitwiseOr(bi, Vector128.ShiftLeft(gi, 8)), Vector128.BitwiseOr(Vector128.ShiftLeft(ri, 16), vAlpha255)).AsUInt32()
                                            System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- packed
                                            if leBits <> 0 then
                                                if (leBits &&& 1) <> 0 then px.[dstOff] <- full0
                                                if (leBits &&& 2) <> 0 then px.[dstOff + 1] <- full0
                                                if (leBits &&& 4) <> 0 then px.[dstOff + 2] <- full0
                                                if (leBits &&& 8) <> 0 then px.[dstOff + 3] <- full0
                                            if geBits <> 0 then
                                                if (geBits &&& 1) <> 0 then px.[dstOff] <- full1
                                                if (geBits &&& 2) <> 0 then px.[dstOff + 1] <- full1
                                                if (geBits &&& 4) <> 0 then px.[dstOff + 2] <- full1
                                                if (geBits &&& 8) <> 0 then px.[dstOff + 3] <- full1
                                    pxX <- pxX + 4
                                while pxX < x1 do
                                    let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                                    px.[row + pxX] <- premul
                                    tRaw <- tRaw + stepX
                                    pxX <- pxX + 1
                        elif spread = Pad && sorted.Length = 2 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated
                             && sorted.[1].Offset > sorted.[0].Offset then
                            let a = sorted.[0]
                            let b = sorted.[1]
                            let o0, o1 = a.Offset, b.Offset
                            let dOff = o1 - o0
                            let c0, c1 = a.StopColor, b.StopColor
                            let full0 = Pixel.fromColorPremul c0
                            let full1 = Pixel.fromColorPremul c1
                            let a0 = float c0.A / 255.0
                            let a1 = float c1.A / 255.0
                            let pr0, pg0, pb0 = float c0.R * a0, float c0.G * a0, float c0.B * a0
                            let dpr, dpg, dpb = float c1.R * a1 - pr0, float c1.G * a1 - pg0, float c1.B * a1 - pb0
                            let da = a1 - a0
                            let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                            let vPr0, vDpr = Vector256.Create(pr0), Vector256.Create(dpr)
                            let vPg0, vDpg = Vector256.Create(pg0), Vector256.Create(dpg)
                            let vPb0, vDpb = Vector256.Create(pb0), Vector256.Create(dpb)
                            let vA0, vDa = Vector256.Create(a0), Vector256.Create(da)
                            let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                            let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                            let width = x1 - x0
                            let scratch = System.Buffers.ArrayPool<uint32>.Shared.Rent(width)
                            try
                                let rowSpan = System.Span<uint32>(scratch, 0, width)
                                for py = y0 to y1 - 1 do
                                    let row = py * fb.W
                                    let mutable tRaw = ((float x0 - p0x) * dx + (float py - p0y) * dy) * invLen2
                                    let mutable k = 0
                                    let mutable allSafe = true
                                    while k + 4 <= width do
                                        let t0 = tRaw
                                        let t1 = t0 + stepX
                                        let t2 = t1 + stepX
                                        let t3 = t2 + stepX
                                        tRaw <- t3 + stepX
                                        let vt = Vector256.Create(t0, t1, t2, t3)
                                        if not (write2StopPremulPad4 rowSpan k vt vO0 vO1 vDOff vPr0 vDpr vPg0 vDpg vPb0 vDpb vA0 vDa vZero vHalf v255 vFull0 vFull1 full0 full1) then
                                            allSafe <- false
                                        k <- k + 4
                                    while k < width do
                                        let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                                        rowSpan.[k] <- premul
                                        let pa = Pixel.a premul
                                        if Pixel.r premul > pa || Pixel.g premul > pa || Pixel.b premul > pa then
                                            allSafe <- false
                                        tRaw <- tRaw + stepX
                                        k <- k + 1
                                    if allSafe then
                                        blendRow rowSpan (px.Slice(row + x0, width))
                                    else
                                        for i = 0 to width - 1 do
                                            let premul = rowSpan.[i]
                                            let pa = Pixel.a premul
                                            if pa = 255uy then px.[row + x0 + i] <- premul
                                            elif pa > 0uy then px.[row + x0 + i] <- blendPx premul px.[row + x0 + i]
                            finally
                                System.Buffers.ArrayPool<uint32>.Shared.Return(scratch)
                        else
#endif
                        for py = y0 to y1 - 1 do
                            let row = py * fb.W
                            let mutable tRaw = ((float x0 - p0x) * dx + (float py - p0y) * dy) * invLen2
                            for pxX = x0 to x1 - 1 do
                                let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                                let a = Pixel.a premul
                                if a = 255uy then
                                    px.[row + pxX] <- premul
                                elif a > 0uy then
                                    px.[row + pxX] <- blendPx premul px.[row + pxX]
                                tRaw <- tRaw + stepX
            | RadialGradient (center, radius, stops, spread) ->
                let sorted = sortedStopsArray stops
                let r = float radius
                if r < 0.0001 then
                    let c =
                        if sorted.Length = 0 then Color.black
                        else sorted.[0].StopColor
                    fillRect fb (rect (float x0) (float y0) (float (x1 - x0)) (float (y1 - y0))) c
                else
                    let px = fb.Pixels
                    let invR = 1.0 / r
                    let cx = float center.X
                    let cy = float center.Y
#if !RBT && !FABLE_COMPILER
                    if spread = Pad && sorted.Length = 2 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated
                       && sorted.[1].Offset > sorted.[0].Offset
                       && sorted.[0].StopColor.A = 255uy && sorted.[1].StopColor.A = 255uy then
                        let a = sorted.[0]
                        let b = sorted.[1]
                        let o0, o1 = a.Offset, b.Offset
                        let dOff = o1 - o0
                        let c0, c1 = a.StopColor, b.StopColor
                        let full0 = Pixel.pack c0.B c0.G c0.R 255uy
                        let full1 = Pixel.pack c1.B c1.G c1.R 255uy
                        let c0r, c0g, c0b = float c0.R, float c0.G, float c0.B
                        let dR, dG, dB = float c1.R - c0r, float c1.G - c0g, float c1.B - c0b
                        let vCx = Vector256.Create(cx)
                        let vInvR = Vector256.Create(invR)
                        let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                        let vO0 = Vector256.Create(o0)
                        let vO1 = Vector256.Create(o1)
                        let vDOff = Vector256.Create(dOff)
                        let vC0r, vDR = Vector256.Create(c0r), Vector256.Create(dR)
                        let vC0g, vDG = Vector256.Create(c0g), Vector256.Create(dG)
                        let vC0b, vDB = Vector256.Create(c0b), Vector256.Create(dB)
                        let vZero = Vector256<double>.Zero
                        let vHalf = Vector256.Create(0.5)
                        let v255 = Vector256.Create(255.0)
                        let vAlpha255 = Vector128.Create(0xFF000000u).AsInt32()
                        let vFull0 = Vector128.Create(full0)
                        let vFull1 = Vector128.Create(full1)
                        for py = y0 to y1 - 1 do
                            let row = py * fb.W
                            let dy = float py - cy
                            let vDy2 = Vector256.Create(dy * dy)
                            let mutable pxX = x0
                            while pxX + 4 <= x1 do
                                let dxV = X86.Avx.Subtract(X86.Avx.Add(Vector256.Create(float pxX), v0123), vCx)
                                let vt = X86.Avx.Multiply(X86.Avx.Sqrt(X86.Avx.Add(X86.Avx.Multiply(dxV, dxV), vDy2)), vInvR)
                                let leMask = X86.Avx.Compare(vt, vO0, X86.FloatComparisonMode.OrderedLessThanOrEqualNonSignaling)
                                let leBits = X86.Avx.MoveMask(leMask)
                                let dstOff = row + pxX
                                if leBits = 0xF then
                                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- vFull0
                                else
                                    let geMask = X86.Avx.Compare(vt, vO1, X86.FloatComparisonMode.OrderedGreaterThanOrEqualNonSignaling)
                                    let geBits = X86.Avx.MoveMask(geMask)
                                    if geBits = 0xF then
                                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- vFull1
                                    else
                                        let f = X86.Avx.Divide(X86.Avx.Subtract(vt, vO0), vDOff)
                                        let r = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0r, X86.Avx.Multiply(vDR, f)), vHalf)))
                                        let g = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0g, X86.Avx.Multiply(vDG, f)), vHalf)))
                                        let b = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0b, X86.Avx.Multiply(vDB, f)), vHalf)))
                                        let ri = X86.Avx.ConvertToVector128Int32WithTruncation(r)
                                        let gi = X86.Avx.ConvertToVector128Int32WithTruncation(g)
                                        let bi = X86.Avx.ConvertToVector128Int32WithTruncation(b)
                                        let packed = Vector128.BitwiseOr(Vector128.BitwiseOr(bi, Vector128.ShiftLeft(gi, 8)), Vector128.BitwiseOr(Vector128.ShiftLeft(ri, 16), vAlpha255)).AsUInt32()
                                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- packed
                                        if leBits <> 0 then
                                            if (leBits &&& 1) <> 0 then px.[dstOff] <- full0
                                            if (leBits &&& 2) <> 0 then px.[dstOff + 1] <- full0
                                            if (leBits &&& 4) <> 0 then px.[dstOff + 2] <- full0
                                            if (leBits &&& 8) <> 0 then px.[dstOff + 3] <- full0
                                        if geBits <> 0 then
                                            if (geBits &&& 1) <> 0 then px.[dstOff] <- full1
                                            if (geBits &&& 2) <> 0 then px.[dstOff + 1] <- full1
                                            if (geBits &&& 4) <> 0 then px.[dstOff + 2] <- full1
                                            if (geBits &&& 8) <> 0 then px.[dstOff + 3] <- full1
                                pxX <- pxX + 4
                            while pxX < x1 do
                                let dx = float pxX - cx
                                let tRaw = sqrt (dx * dx + dy * dy) * invR
                                px.[row + pxX] <- sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                                pxX <- pxX + 1
                    elif spread = Pad && sorted.Length = 2 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated
                         && sorted.[1].Offset > sorted.[0].Offset then
                        let a = sorted.[0]
                        let b = sorted.[1]
                        let o0, o1 = a.Offset, b.Offset
                        let dOff = o1 - o0
                        let c0, c1 = a.StopColor, b.StopColor
                        let full0 = Pixel.fromColorPremul c0
                        let full1 = Pixel.fromColorPremul c1
                        let a0 = float c0.A / 255.0
                        let a1 = float c1.A / 255.0
                        let pr0, pg0, pb0 = float c0.R * a0, float c0.G * a0, float c0.B * a0
                        let dpr, dpg, dpb = float c1.R * a1 - pr0, float c1.G * a1 - pg0, float c1.B * a1 - pb0
                        let da = a1 - a0
                        let vCx = Vector256.Create(cx)
                        let vInvR = Vector256.Create(invR)
                        let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                        let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                        let vPr0, vDpr = Vector256.Create(pr0), Vector256.Create(dpr)
                        let vPg0, vDpg = Vector256.Create(pg0), Vector256.Create(dpg)
                        let vPb0, vDpb = Vector256.Create(pb0), Vector256.Create(dpb)
                        let vA0, vDa = Vector256.Create(a0), Vector256.Create(da)
                        let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                        let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                        let width = x1 - x0
                        let scratch = System.Buffers.ArrayPool<uint32>.Shared.Rent(width)
                        try
                            let rowSpan = System.Span<uint32>(scratch, 0, width)
                            for py = y0 to y1 - 1 do
                                let row = py * fb.W
                                let dy = float py - cy
                                let vDy2 = Vector256.Create(dy * dy)
                                let mutable k = 0
                                let mutable allSafe = true
                                while k + 4 <= width do
                                    let dxV = X86.Avx.Subtract(X86.Avx.Add(Vector256.Create(float (x0 + k)), v0123), vCx)
                                    let vt = X86.Avx.Multiply(X86.Avx.Sqrt(X86.Avx.Add(X86.Avx.Multiply(dxV, dxV), vDy2)), vInvR)
                                    if not (write2StopPremulPad4 rowSpan k vt vO0 vO1 vDOff vPr0 vDpr vPg0 vDpg vPb0 vDpb vA0 vDa vZero vHalf v255 vFull0 vFull1 full0 full1) then
                                        allSafe <- false
                                    k <- k + 4
                                while k < width do
                                    let dx = float (x0 + k) - cx
                                    let tRaw = sqrt (dx * dx + dy * dy) * invR
                                    let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                                    rowSpan.[k] <- premul
                                    let pa = Pixel.a premul
                                    if Pixel.r premul > pa || Pixel.g premul > pa || Pixel.b premul > pa then
                                        allSafe <- false
                                    k <- k + 1
                                if allSafe then
                                    blendRow rowSpan (px.Slice(row + x0, width))
                                else
                                    for i = 0 to width - 1 do
                                        let premul = rowSpan.[i]
                                        let pa = Pixel.a premul
                                        if pa = 255uy then px.[row + x0 + i] <- premul
                                        elif pa > 0uy then px.[row + x0 + i] <- blendPx premul px.[row + x0 + i]
                        finally
                            System.Buffers.ArrayPool<uint32>.Shared.Return(scratch)
                    else
#endif
                    for py = y0 to y1 - 1 do
                        let row = py * fb.W
                        let dy = float py - cy
                        for pxX = x0 to x1 - 1 do
                            let dx = float pxX - cx
                            let tRaw = sqrt (dx * dx + dy * dy) * invR
                            let premul = sampleGradientStopsSortedPremul sorted (applySpread spread tRaw)
                            let a = Pixel.a premul
                            if a = 255uy then
                                px.[row + pxX] <- premul
                            elif a > 0uy then
                                px.[row + pxX] <- blendPx premul px.[row + pxX]
            | _ ->
                let px = fb.Pixels
                for py = y0 to y1 - 1 do
                    let row = py * fb.W
                    for pxX = x0 to x1 - 1 do
                        let c = samplePaintAt paint pxX py
                        let premul = Pixel.fromColorPremul c
                        let a = Pixel.a premul
                        if a = 255uy then
                            px.[row + pxX] <- premul
                        elif a > 0uy then
                            px.[row + pxX] <- blendPx premul px.[row + pxX]

    /// Fast rounded rect fill using circle math for corner rows.
    /// Avoids path flattening + scanline intersection entirely.
    let fillRoundedRectFast (fb: Framebuffer) (ox: float) (oy: float) (w: float) (h: float) (cr: float) (c: Color) =
        let premul = Pixel.fromColorPremul c
        let pa = Pixel.a premul
        if pa = 0uy || oy + h + 0.5 < 0.0 || oy - 0.5 > float fb.H || ox + w + 1.0 < 0.0 || ox - 1.0 > float fb.W then () else
        let px = fb.Pixels
        let cr = min cr (min (w / 2.0) (h / 2.0))
        let r2 = cr * cr
        // Use pixel-center test: only process rows where center (row+0.5) is inside [oy, oy+h]
        let y0 = max 0 (int (ceil (oy - 0.5)))
        let y1 = min fb.H (int (floor (oy + h - 0.5)) + 1)
        let xFlatStart = max 0 (int (ceil ox))
        let xFlatEnd = min fb.W (int (floor (ox + w)) + 1)
#if !RBT && !FABLE_COMPILER
        let low = System.Numerics.Vector<uint16>(0x00ffus)
        let high = System.Numerics.Vector<uint16>(0xff00us)
        let bias = System.Numerics.Vector<uint16>(0x0080us)
        let inv = System.Numerics.Vector<uint16>(uint16 (255u - (premul >>> 24)))
        let source = System.Numerics.Vector.AsVectorUInt16(System.Numerics.Vector<uint32>(premul))
#endif
        for row = y0 to y1 - 1 do
            let fy = float row + 0.5
            let dy_top = (oy + cr) - fy
            let dy_bot = fy - (oy + h - cr)
            let xs, xe =
                if dy_top > 0.0 && dy_top <= cr then
                    let dx = sqrt (max 0.0 (r2 - dy_top * dy_top))
                    (max 0 (int (ceil (ox + cr - dx))), min fb.W (int (floor (ox + w - cr + dx)) + 1))
                elif dy_bot > 0.0 && dy_bot <= cr then
                    let dx = sqrt (max 0.0 (r2 - dy_bot * dy_bot))
                    (max 0 (int (ceil (ox + cr - dx))), min fb.W (int (floor (ox + w - cr + dx)) + 1))
                else
                    (xFlatStart, xFlatEnd)
            if xe > xs then
                let rowOff = row * fb.W
                if pa = 255uy then
                    Framebuffer.fill fb (rowOff + xs) (xe - xs) premul
                else
#if !RBT && !FABLE_COMPILER
                    blendSpan (px.Slice(rowOff + xs, xe - xs)) premul low high bias inv source
#else
                    for x = xs to xe - 1 do
                        let i = rowOff + x
                        px.[i] <- blendPx premul px.[i]
#endif

    /// Fast rounded rect fill with 4 independent corner radii.
    let fillRoundedRect4Fast (fb: Framebuffer) (ox: float) (oy: float) (w: float) (h: float)
                             (rtl: float) (rtr: float) (rbr: float) (rbl: float) (c: Color) =
        let premul = Pixel.fromColorPremul c
        let pa = Pixel.a premul
        if pa = 0uy || oy + h + 0.5 < 0.0 || oy - 0.5 > float fb.H || ox + w + 1.0 < 0.0 || ox - 1.0 > float fb.W then () else
        let px = fb.Pixels
        let maxR = min (w / 2.0) (h / 2.0)
        let rtl = min rtl maxR
        let rtr = min rtr maxR
        let rbr = min rbr maxR
        let rbl = min rbl maxR
        // Use pixel-center test: only process rows where center (row+0.5) is inside [oy, oy+h]
        let y0 = max 0 (int (ceil (oy - 0.5)))
        let y1 = min fb.H (int (floor (oy + h - 0.5)) + 1)
#if !RBT && !FABLE_COMPILER
        let low = System.Numerics.Vector<uint16>(0x00ffus)
        let high = System.Numerics.Vector<uint16>(0xff00us)
        let bias = System.Numerics.Vector<uint16>(0x0080us)
        let inv = System.Numerics.Vector<uint16>(uint16 (255u - (premul >>> 24)))
        let source = System.Numerics.Vector.AsVectorUInt16(System.Numerics.Vector<uint32>(premul))
#endif
        for row = y0 to y1 - 1 do
            let fy = float row + 0.5
            // Left edge
            let mutable xLeft = ox
            let dy_tl = (oy + rtl) - fy
            let dy_bl = fy - (oy + h - rbl)
            if dy_tl > 0.0 && dy_tl <= rtl then
                let dx = sqrt (max 0.0 (rtl * rtl - dy_tl * dy_tl))
                xLeft <- ox + rtl - dx
            elif dy_bl > 0.0 && dy_bl <= rbl then
                let dx = sqrt (max 0.0 (rbl * rbl - dy_bl * dy_bl))
                xLeft <- ox + rbl - dx
            // Right edge
            let mutable xRight = ox + w
            let dy_tr = (oy + rtr) - fy
            let dy_br = fy - (oy + h - rbr)
            if dy_tr > 0.0 && dy_tr <= rtr then
                let dx = sqrt (max 0.0 (rtr * rtr - dy_tr * dy_tr))
                xRight <- ox + w - rtr + dx
            elif dy_br > 0.0 && dy_br <= rbr then
                let dx = sqrt (max 0.0 (rbr * rbr - dy_br * dy_br))
                xRight <- ox + w - rbr + dx
            let xs = max 0 (int (ceil xLeft))
            let xe = min fb.W (int (floor xRight) + 1)
            if xe > xs then
                let rowOff = row * fb.W
                if pa = 255uy then
                    Framebuffer.fill fb (rowOff + xs) (xe - xs) premul
                else
#if !RBT && !FABLE_COMPILER
                    blendSpan (px.Slice(rowOff + xs, xe - xs)) premul low high bias inv source
#else
                    for x = xs to xe - 1 do
                        let i = rowOff + x
                        px.[i] <- blendPx premul px.[i]
#endif

    let strokeRect (fb: Framebuffer) (r: Rect) (c: Color) (w: float<px>) =
        let tl = r.Pos
        let tr = { X = r.Pos.X + r.Size.X; Y = r.Pos.Y }
        let br = { X = r.Pos.X + r.Size.X; Y = r.Pos.Y + r.Size.Y }
        let bl = { X = r.Pos.X; Y = r.Pos.Y + r.Size.Y }
        bresenham fb tl tr c w
        bresenham fb tr br c w
        bresenham fb br bl c w
        bresenham fb bl tl c w

    let fillCircle (fb: Framebuffer) (center: Vec2) (radius: float<px>) (c: Color) =
        let cx = int (float center.X)
        let cy = int (float center.Y)
        let r = int (float radius)
        let r2 = r * r
        for dy = -r to r do
            let halfW = int (sqrt (float (r2 - dy * dy)))
            for dx = -halfW to halfW do
                putPixel fb (cx + dx) (cy + dy) c

    let fillTri (fb: Framebuffer) (v0: Vec2) (v1: Vec2) (v2: Vec2) (c: Color) =
        let x0 = float v0.X in let y0 = float v0.Y
        let x1 = float v1.X in let y1 = float v1.Y
        let x2 = float v2.X in let y2 = float v2.Y
        let minX = max 0 (int (min x0 (min x1 x2)))
        let minY = max 0 (int (min y0 (min y1 y2)))
        let maxX = min (fb.W - 1) (int (max x0 (max x1 x2)))
        let maxY = min (fb.H - 1) (int (max y0 (max y1 y2)))
        if maxX < minX || maxY < minY then () else
        let edge ax ay bx by px py = (px - ax) * (by - ay) - (py - ay) * (bx - ax)
        let area = edge x0 y0 x1 y1 x2 y2
        if abs area < 0.001 then () // degenerate
        else
            for y = minY to maxY do
                for x = minX to maxX do
                    let px = float x + 0.5
                    let py = float y + 0.5
                    let w0 = edge x1 y1 x2 y2 px py
                    let w1 = edge x2 y2 x0 y0 px py
                    let w2 = edge x0 y0 x1 y1 px py
                    let inside =
                        if area > 0.0 then w0 >= 0.0 && w1 >= 0.0 && w2 >= 0.0
                        else w0 <= 0.0 && w1 <= 0.0 && w2 <= 0.0
                    if inside then putPixel fb x y c

    let clearFb (fb: Framebuffer) (c: Color) =
        Framebuffer.fill fb 0 fb.Px.Length (Pixel.fromColorPremul c)

    // ── Bezier flattening ──

    let inline private dist2 (ax: float) (ay: float) (bx: float) (by: float) =
        let dx = ax - bx
        let dy = ay - by
        dx * dx + dy * dy

    let private appendQuad (acc: ResizeArray<float * float>) (x0: float) (y0: float) (cx: float) (cy: float) (x1: float) (y1: float) (tol: float) =
        let rec sub x0 y0 cx cy x1 y1 depth =
            let mx = (x0 + 2.0 * cx + x1) / 4.0
            let my = (y0 + 2.0 * cy + y1) / 4.0
            if depth > 8 || dist2 mx my ((x0 + x1) / 2.0) ((y0 + y1) / 2.0) < tol * tol then
                acc.Add(x1, y1)
            else
                let q0x = (x0 + cx) / 2.0
                let q0y = (y0 + cy) / 2.0
                let q1x = (cx + x1) / 2.0
                let q1y = (cy + y1) / 2.0
                let mx2 = (q0x + q1x) / 2.0
                let my2 = (q0y + q1y) / 2.0
                sub x0 y0 q0x q0y mx2 my2 (depth + 1)
                sub mx2 my2 q1x q1y x1 y1 (depth + 1)
        sub x0 y0 cx cy x1 y1 0

    let flattenQuad x0 y0 cx cy x1 y1 tol =
        let acc = ResizeArray<float * float>()
        appendQuad acc x0 y0 cx cy x1 y1 tol
        acc

    let private appendCubic (acc: ResizeArray<float * float>) (x0: float) (y0: float) (c1x: float) (c1y: float) (c2x: float) (c2y: float) (x1: float) (y1: float) (tol: float) =
        let rec sub x0 y0 c1x c1y c2x c2y x1 y1 depth =
            let mx = (x0 + 3.0 * c1x + 3.0 * c2x + x1) / 8.0
            let my = (y0 + 3.0 * c1y + 3.0 * c2y + y1) / 8.0
            if depth > 8 || dist2 mx my ((x0 + x1) / 2.0) ((y0 + y1) / 2.0) < tol * tol then
                acc.Add(x1, y1)
            else
                let ab_x = (x0 + c1x) / 2.0
                let ab_y = (y0 + c1y) / 2.0
                let bc_x = (c1x + c2x) / 2.0
                let bc_y = (c1y + c2y) / 2.0
                let cd_x = (c2x + x1) / 2.0
                let cd_y = (c2y + y1) / 2.0
                let abc_x = (ab_x + bc_x) / 2.0
                let abc_y = (ab_y + bc_y) / 2.0
                let bcd_x = (bc_x + cd_x) / 2.0
                let bcd_y = (bc_y + cd_y) / 2.0
                let mid_x = (abc_x + bcd_x) / 2.0
                let mid_y = (abc_y + bcd_y) / 2.0
                sub x0 y0 ab_x ab_y abc_x abc_y mid_x mid_y (depth + 1)
                sub mid_x mid_y bcd_x bcd_y cd_x cd_y x1 y1 (depth + 1)
        sub x0 y0 c1x c1y c2x c2y x1 y1 0

    let flattenCubic x0 y0 c1x c1y c2x c2y x1 y1 tol =
        let acc = ResizeArray<float * float>()
        appendCubic acc x0 y0 c1x c1y c2x c2y x1 y1 tol
        acc

    let flattenArc (sx: float) (sy: float) (rx: float) (ry: float) (rotation: float) (largeArc: bool) (sweep: bool) (ex: float) (ey: float) (tol: float) =
        let acc = ResizeArray<float * float>()
        let pi = System.Math.PI
        let mutable rx = abs rx
        let mutable ry = abs ry
        if rx < 0.0001 || ry < 0.0001 then
            acc.Add(ex, ey)
        else
            let cosR = cos rotation
            let sinR = sin rotation
            let dx2 = (sx - ex) / 2.0
            let dy2 = (sy - ey) / 2.0
            let x1p = cosR * dx2 + sinR * dy2
            let y1p = -sinR * dx2 + cosR * dy2
            let x1p2 = x1p * x1p
            let y1p2 = y1p * y1p
            let rx2 = rx * rx
            let ry2 = ry * ry
            let lambda = x1p2 / rx2 + y1p2 / ry2
            if lambda > 1.0 then
                let s = sqrt lambda
                rx <- rx * s
                ry <- ry * s
            let rx2 = rx * rx
            let ry2 = ry * ry
            let num = rx2 * ry2 - rx2 * y1p2 - ry2 * x1p2
            let den = rx2 * y1p2 + ry2 * x1p2
            let sq = if den < 0.0001 then 0.0 else sqrt (max 0.0 (num / den))
            let sign = if largeArc = sweep then -1.0 else 1.0
            let cxp = sign * sq * rx * y1p / ry
            let cyp = sign * sq * (-ry) * x1p / rx
            let cx = cosR * cxp - sinR * cyp + (sx + ex) / 2.0
            let cy = sinR * cxp + cosR * cyp + (sy + ey) / 2.0
            let angleBetween ux uy vx vy =
                let dot = ux * vx + uy * vy
                let len = sqrt (ux * ux + uy * uy) * sqrt (vx * vx + vy * vy)
                let c = if len < 1e-10 then 1.0 else max -1.0 (min 1.0 (dot / len))
                let a = acos c
                if ux * vy - uy * vx < 0.0 then -a else a
            let theta1 = angleBetween 1.0 0.0 ((x1p - cxp) / rx) ((y1p - cyp) / ry)
            let mutable dtheta = angleBetween ((x1p - cxp) / rx) ((y1p - cyp) / ry) ((-x1p - cxp) / rx) ((-y1p - cyp) / ry)
            if not sweep && dtheta > 0.0 then dtheta <- dtheta - 2.0 * pi
            elif sweep && dtheta < 0.0 then dtheta <- dtheta + 2.0 * pi
            let steps = max 4 (int (abs dtheta / 0.2) + 1)
            for i = 1 to steps do
                let t = float i / float steps
                let theta = theta1 + dtheta * t
                let px = rx * cos theta
                let py = ry * sin theta
                let x = cosR * px - sinR * py + cx
                let y = sinR * px + cosR * py + cy
                acc.Add(x, y)
        acc

    let inline private keepArc (_: float) (_: float) (rot: float) (sweep: bool) = struct (rot, sweep)

    /// Transform points as they are consumed. orientArc receives the unscaled
    /// radii, rotation and sweep, and returns the transformed rotation and sweep.
    let inline private flattenPathWith (point: Vec2 -> struct (float * float)) radiusScale
                                       (orientArc: float -> float -> float -> bool -> struct (float * bool))
                                       (segs: PathSeg list) : (float * float) list list =
        let contours = ResizeArray<(float * float) list>()
        let cur = ResizeArray<float * float>()
        let mutable cx, cy = 0.0, 0.0
        let mutable startX, startY = 0.0, 0.0
        let finishContour () =
            if cur.Count > 1 then
                contours.Add(Seq.toList cur)
            cur.Clear()
        for seg in segs do
            match seg with
            | MoveTo p ->
                finishContour ()
                let struct (nx, ny) = point p
                cx <- nx; cy <- ny
                startX <- cx; startY <- cy
                cur.Add(cx, cy)
            | LineTo p ->
                let struct (nx, ny) = point p
                cur.Add(nx, ny)
                cx <- nx; cy <- ny
            | QuadTo (cp, pt) ->
                let struct (qx, qy) = point cp
                let struct (nx, ny) = point pt
                appendQuad cur cx cy qx qy nx ny 0.5
                cx <- nx; cy <- ny
            | CubicTo (c1, c2, pt) ->
                let struct (ax, ay) = point c1
                let struct (bx, by) = point c2
                let struct (nx, ny) = point pt
                appendCubic cur cx cy ax ay bx by nx ny 0.5
                cx <- nx; cy <- ny
            | ArcTo (rx, ry, rot, la, sw, pt) ->
                let struct (nx, ny) = point pt
                let struct (rot', sw') = orientArc (float rx) (float ry) rot sw
                let pts = flattenArc cx cy (float rx * radiusScale) (float ry * radiusScale) rot' la sw' nx ny 0.5
                for p in pts do cur.Add(p)
                cx <- nx; cy <- ny
            | Close ->
                if cur.Count > 0 then
                    cur.Add(startX, startY)
                    cx <- startX; cy <- startY
        finishContour ()
        Seq.toList contours

    let flattenPath segs = flattenPathWith (fun p -> struct (float p.X, float p.Y)) 1.0 keepArc segs

    /// Stroke contours retain whether they ended with Close. An open contour
    /// returning to its start still has two endpoint caps, not a closing join.
    let private flattenStrokePathWith (point: Vec2 -> struct (float * float)) radiusScale
                                      (orientArc: float -> float -> float -> bool -> struct (float * bool))
                                      (segs: PathSeg list) : ((float * float) list * bool) list =
        let contours = ResizeArray<(float * float) list * bool>()
        let cur = ResizeArray<float * float>()
        let tmp = ResizeArray<float * float>()
        let mutable cx, cy = 0.0, 0.0
        let mutable startX, startY = 0.0, 0.0
        let inline addPt x y =
            if cur.Count = 0 then cur.Add(x, y)
            else
                let px, py = cur.[cur.Count - 1]
                if px <> x || py <> y then cur.Add(x, y)
        let finish closed =
            if cur.Count > 1 then
                contours.Add(Seq.toList cur, closed)
            cur.Clear()
        for seg in segs do
            match seg with
            | MoveTo p ->
                finish false
                let struct (nx, ny) = point p
                cx <- nx; cy <- ny
                startX <- cx; startY <- cy
                addPt cx cy
            | LineTo p ->
                let struct (nx, ny) = point p
                addPt nx ny
                cx <- nx; cy <- ny
            | QuadTo (cp, pt) ->
                let struct (qx, qy) = point cp
                let struct (nx, ny) = point pt
                tmp.Clear()
                tmp.Add(cx, cy)
                appendQuad tmp cx cy qx qy nx ny 0.5
                for i = 1 to tmp.Count - 1 do
                    let px, py = tmp.[i]
                    addPt px py
                cx <- nx; cy <- ny
            | CubicTo (c1, c2, pt) ->
                let struct (ax, ay) = point c1
                let struct (bx, by) = point c2
                let struct (nx, ny) = point pt
                tmp.Clear()
                tmp.Add(cx, cy)
                appendCubic tmp cx cy ax ay bx by nx ny 0.5
                for i = 1 to tmp.Count - 1 do
                    let px, py = tmp.[i]
                    addPt px py
                cx <- nx; cy <- ny
            | ArcTo (rx, ry, rot, la, sw, pt) ->
                let struct (nx, ny) = point pt
                let struct (rot', sw') = orientArc (float rx) (float ry) rot sw
                let pts = flattenArc cx cy (float rx * radiusScale) (float ry * radiusScale) rot' la sw' nx ny 0.5
                for i = 0 to pts.Count - 1 do
                    let px, py = pts.[i]
                    addPt px py
                cx <- nx; cy <- ny
            | Close ->
                if cur.Count > 0 then
                    addPt startX startY
                finish true
                // A later segment after Close begins at the closed start.
                cx <- startX; cy <- startY
                addPt cx cy
        finish false
        Seq.toList contours

    let flattenStrokePath (segs: PathSeg list) =
        flattenStrokePathWith (fun p -> struct (float p.X, float p.Y)) 1.0 keepArc segs

#if !RBT && !FABLE_COMPILER
    type private FlatPathScratch =
        { mutable InUse: bool
          mutable XY: float[]
          mutable Offsets: int[]
          mutable Closed: bool[]
          mutable PtCount: int
          mutable ContourCount: int }

    let private newFlatPathScratch () =
        { InUse = false
          XY = Array.zeroCreate<float> 256
          Offsets = Array.zeroCreate<int> 16
          Closed = Array.zeroCreate<bool> 16
          PtCount = 0
          ContourCount = 0 }

    let private flatPathScratchPool =
        new System.Threading.ThreadLocal<FlatPathScratch>(newFlatPathScratch)

    let inline private acquireFlatPathScratch () =
        let p = flatPathScratchPool.Value
        if not p.InUse then
            p.InUse <- true
            p.PtCount <- 0
            p.ContourCount <- 0
            p.Offsets.[0] <- 0
            p, true
        else
            newFlatPathScratch (), false

    let inline private releaseFlatPathScratch (s: FlatPathScratch) (pooled: bool) =
        if pooled then s.InUse <- false

    let inline private flatAddXY (s: FlatPathScratch) (x: float) (y: float) =
        let idx = s.PtCount * 2
        if idx + 2 > s.XY.Length then
            let next = Array.zeroCreate<float> (max 256 (s.XY.Length * 2))
            System.Array.Copy(s.XY, next, idx)
            s.XY <- next
        s.XY.[idx] <- x
        s.XY.[idx + 1] <- y
        s.PtCount <- s.PtCount + 1

    let inline private flatAddXYDedup (s: FlatPathScratch) (startPt: int) (x: float) (y: float) =
        if s.PtCount = startPt then
            flatAddXY s x y
        else
            let last = (s.PtCount - 1) * 2
            if s.XY.[last] <> x || s.XY.[last + 1] <> y then
                flatAddXY s x y

    let inline private flatPushContour (s: FlatPathScratch) (startPt: int) (closed: bool) =
        if s.PtCount - startPt > 1 then
            let c = s.ContourCount
            if c + 2 > s.Offsets.Length then
                let nCap = max 16 (s.Offsets.Length * 2)
                let nextO = Array.zeroCreate<int> nCap
                System.Array.Copy(s.Offsets, nextO, c + 1)
                s.Offsets <- nextO
                let nextC = Array.zeroCreate<bool> nCap
                System.Array.Copy(s.Closed, nextC, c)
                s.Closed <- nextC
            s.Offsets.[c] <- startPt
            s.Closed.[c] <- closed
            s.ContourCount <- c + 1
            s.Offsets.[c + 1] <- s.PtCount
        else
            s.PtCount <- startPt

    let private appendQuadFlat (s: FlatPathScratch) (dedup: bool) (startPt: int) (x0: float) (y0: float) (cx: float) (cy: float) (x1: float) (y1: float) (tol: float) =
        let tol2 = tol * tol
        let rec sub x0 y0 cx cy x1 y1 depth =
            let mx = (x0 + 2.0 * cx + x1) / 4.0
            let my = (y0 + 2.0 * cy + y1) / 4.0
            if depth > 8 || dist2 mx my ((x0 + x1) / 2.0) ((y0 + y1) / 2.0) < tol2 then
                if dedup then flatAddXYDedup s startPt x1 y1 else flatAddXY s x1 y1
            else
                let q0x = (x0 + cx) / 2.0
                let q0y = (y0 + cy) / 2.0
                let q1x = (cx + x1) / 2.0
                let q1y = (cy + y1) / 2.0
                let mx2 = (q0x + q1x) / 2.0
                let my2 = (q0y + q1y) / 2.0
                sub x0 y0 q0x q0y mx2 my2 (depth + 1)
                sub mx2 my2 q1x q1y x1 y1 (depth + 1)
        sub x0 y0 cx cy x1 y1 0

    let private appendCubicFlat (s: FlatPathScratch) (dedup: bool) (startPt: int) (x0: float) (y0: float) (c1x: float) (c1y: float) (c2x: float) (c2y: float) (x1: float) (y1: float) (tol: float) =
        let tol2 = tol * tol
        let rec sub x0 y0 c1x c1y c2x c2y x1 y1 depth =
            let mx = (x0 + 3.0 * c1x + 3.0 * c2x + x1) / 8.0
            let my = (y0 + 3.0 * c1y + 3.0 * c2y + y1) / 8.0
            if depth > 8 || dist2 mx my ((x0 + x1) / 2.0) ((y0 + y1) / 2.0) < tol2 then
                if dedup then flatAddXYDedup s startPt x1 y1 else flatAddXY s x1 y1
            else
                let ab_x = (x0 + c1x) / 2.0
                let ab_y = (y0 + c1y) / 2.0
                let bc_x = (c1x + c2x) / 2.0
                let bc_y = (c1y + c2y) / 2.0
                let cd_x = (c2x + x1) / 2.0
                let cd_y = (c2y + y1) / 2.0
                let abc_x = (ab_x + bc_x) / 2.0
                let abc_y = (ab_y + bc_y) / 2.0
                let bcd_x = (bc_x + cd_x) / 2.0
                let bcd_y = (bc_y + cd_y) / 2.0
                let mid_x = (abc_x + bcd_x) / 2.0
                let mid_y = (abc_y + bcd_y) / 2.0
                sub x0 y0 ab_x ab_y abc_x abc_y mid_x mid_y (depth + 1)
                sub mid_x mid_y bcd_x bcd_y cd_x cd_y x1 y1 (depth + 1)
        sub x0 y0 c1x c1y c2x c2y x1 y1 0

    let private appendArcFlat (s: FlatPathScratch) (dedup: bool) (startPt: int) (sx: float) (sy: float) (rx: float) (ry: float) (rotation: float) (largeArc: bool) (sweep: bool) (ex: float) (ey: float) =
        let pi = System.Math.PI
        let mutable rx = abs rx
        let mutable ry = abs ry
        if rx < 0.0001 || ry < 0.0001 then
            if dedup then flatAddXYDedup s startPt ex ey else flatAddXY s ex ey
        else
            let cosR = cos rotation
            let sinR = sin rotation
            let dx2 = (sx - ex) / 2.0
            let dy2 = (sy - ey) / 2.0
            let x1p = cosR * dx2 + sinR * dy2
            let y1p = -sinR * dx2 + cosR * dy2
            let x1p2 = x1p * x1p
            let y1p2 = y1p * y1p
            let rx2 = rx * rx
            let ry2 = ry * ry
            let lambda = x1p2 / rx2 + y1p2 / ry2
            if lambda > 1.0 then
                let sc = sqrt lambda
                rx <- rx * sc
                ry <- ry * sc
            let rx2 = rx * rx
            let ry2 = ry * ry
            let num = rx2 * ry2 - rx2 * y1p2 - ry2 * x1p2
            let den = rx2 * y1p2 + ry2 * x1p2
            let sq = if den < 0.0001 then 0.0 else sqrt (max 0.0 (num / den))
            let sign = if largeArc = sweep then -1.0 else 1.0
            let cxp = sign * sq * rx * y1p / ry
            let cyp = sign * sq * (-ry) * x1p / rx
            let cx = cosR * cxp - sinR * cyp + (sx + ex) / 2.0
            let cy = sinR * cxp + cosR * cyp + (sy + ey) / 2.0
            let angleBetween ux uy vx vy =
                let dot = ux * vx + uy * vy
                let len = sqrt (ux * ux + uy * uy) * sqrt (vx * vx + vy * vy)
                let c = if len < 1e-10 then 1.0 else max -1.0 (min 1.0 (dot / len))
                let a = acos c
                if ux * vy - uy * vx < 0.0 then -a else a
            let theta1 = angleBetween 1.0 0.0 ((x1p - cxp) / rx) ((y1p - cyp) / ry)
            let mutable dtheta = angleBetween ((x1p - cxp) / rx) ((y1p - cyp) / ry) ((-x1p - cxp) / rx) ((-y1p - cyp) / ry)
            if not sweep && dtheta > 0.0 then dtheta <- dtheta - 2.0 * pi
            elif sweep && dtheta < 0.0 then dtheta <- dtheta + 2.0 * pi
            let steps = max 4 (int (abs dtheta / 0.2) + 1)
            for i = 1 to steps do
                let t = float i / float steps
                let theta = theta1 + dtheta * t
                let px = rx * cos theta
                let py = ry * sin theta
                let x = cosR * px - sinR * py + cx
                let y = sinR * px + cosR * py + cy
                if dedup then flatAddXYDedup s startPt x y else flatAddXY s x y

    let inline private flattenPathWithToFlat (point: Vec2 -> struct (float * float)) (radiusScale: float)
                                             (orientArc: float -> float -> float -> bool -> struct (float * bool))
                                             (segs: PathSeg list) (s: FlatPathScratch) =
        let mutable cx, cy = 0.0, 0.0
        let mutable startX, startY = 0.0, 0.0
        let mutable startPt = s.PtCount
        let mutable cur = segs
        while not cur.IsEmpty do
            match cur.Head with
            | MoveTo p ->
                flatPushContour s startPt false
                startPt <- s.PtCount
                let struct (nx, ny) = point p
                cx <- nx; cy <- ny
                startX <- cx; startY <- cy
                flatAddXY s cx cy
            | LineTo p ->
                let struct (nx, ny) = point p
                flatAddXY s nx ny
                cx <- nx; cy <- ny
            | QuadTo (cp, pt) ->
                let struct (qx, qy) = point cp
                let struct (nx, ny) = point pt
                appendQuadFlat s false startPt cx cy qx qy nx ny 0.5
                cx <- nx; cy <- ny
            | CubicTo (c1, c2, pt) ->
                let struct (ax, ay) = point c1
                let struct (bx, by) = point c2
                let struct (nx, ny) = point pt
                appendCubicFlat s false startPt cx cy ax ay bx by nx ny 0.5
                cx <- nx; cy <- ny
            | ArcTo (rx, ry, rot, la, sw, pt) ->
                let struct (nx, ny) = point pt
                let struct (rot', sw') = orientArc (float rx) (float ry) rot sw
                appendArcFlat s false startPt cx cy (float rx * radiusScale) (float ry * radiusScale) rot' la sw' nx ny
                cx <- nx; cy <- ny
            | Close ->
                if s.PtCount > startPt then
                    flatAddXY s startX startY
                    cx <- startX; cy <- startY
            cur <- cur.Tail
        flatPushContour s startPt false

    let inline private flattenStrokePathWithToFlat (point: Vec2 -> struct (float * float)) (radiusScale: float)
                                                   (orientArc: float -> float -> float -> bool -> struct (float * bool))
                                                   (segs: PathSeg list) (s: FlatPathScratch) =
        let mutable cx, cy = 0.0, 0.0
        let mutable startX, startY = 0.0, 0.0
        let mutable startPt = s.PtCount
        let mutable cur = segs
        while not cur.IsEmpty do
            match cur.Head with
            | MoveTo p ->
                flatPushContour s startPt false
                startPt <- s.PtCount
                let struct (nx, ny) = point p
                cx <- nx; cy <- ny
                startX <- cx; startY <- cy
                flatAddXYDedup s startPt cx cy
            | LineTo p ->
                let struct (nx, ny) = point p
                flatAddXYDedup s startPt nx ny
                cx <- nx; cy <- ny
            | QuadTo (cp, pt) ->
                let struct (qx, qy) = point cp
                let struct (nx, ny) = point pt
                appendQuadFlat s true startPt cx cy qx qy nx ny 0.5
                cx <- nx; cy <- ny
            | CubicTo (c1, c2, pt) ->
                let struct (ax, ay) = point c1
                let struct (bx, by) = point c2
                let struct (nx, ny) = point pt
                appendCubicFlat s true startPt cx cy ax ay bx by nx ny 0.5
                cx <- nx; cy <- ny
            | ArcTo (rx, ry, rot, la, sw, pt) ->
                let struct (nx, ny) = point pt
                let struct (rot', sw') = orientArc (float rx) (float ry) rot sw
                appendArcFlat s true startPt cx cy (float rx * radiusScale) (float ry * radiusScale) rot' la sw' nx ny
                cx <- nx; cy <- ny
            | Close ->
                if s.PtCount > startPt then
                    flatAddXYDedup s startPt startX startY
                flatPushContour s startPt true
                startPt <- s.PtCount
                cx <- startX; cy <- startY
                flatAddXYDedup s startPt cx cy
            cur <- cur.Tail
        flatPushContour s startPt false
#endif


    // ── Scanline fill ──

#if RBT
    let private sortMaskHits (hits: ResizeArray<struct (float * int)>) =
        ResizeArray.sortInPlaceBy (fun struct (x, _) -> x) hits
#else
    let private compareMaskHits =
        System.Comparison<struct (float * int)>(fun struct (a, _) struct (b, _) -> compare a b)

    let private sortMaskHits (hits: ResizeArray<struct (float * int)>) =
        let count = hits.Count
        if count = 2 then
            let struct (x, _) as a = hits.[0]
            let struct (y, _) as b = hits.[1]
            if x > y then
                hits.[0] <- b
                hits.[1] <- a
        elif count > 2 && count <= 16 then
            for i = 1 to count - 1 do
                let struct (kx, _) as key = hits.[i]
                let mutable j = i - 1
                while j >= 0 && (let struct (jx, _) = hits.[j] in jx > kx) do
                    hits.[j + 1] <- hits.[j]
                    j <- j - 1
                hits.[j + 1] <- key
        elif count > 16 then hits.Sort compareMaskHits
#endif

    // Binary fills and clips sample y at pixel centers but include both
    // integer x endpoints. Keep coincident spans separate for source-over.
    let private binarySpans w h (contours: (float * float) list list) fillRule (emit: int -> int -> int -> unit) =
        let mutable minY = h
        let mutable maxY = 0
        for contour in contours do
            for (_, y) in contour do
                minY <- min minY (int y)
                maxY <- max maxY (int y)
        let hits = ResizeArray<struct (float * int)>()
        for row = max 0 minY to min (h - 1) maxY do
            hits.Clear()
            let scanY = float row + 0.5
            for contour in contours do
                let mutable pts = contour
                while not pts.IsEmpty && not pts.Tail.IsEmpty do
                    let x0, y0 = pts.Head
                    pts <- pts.Tail
                    let x1, y1 = pts.Head
                    if (y0 <= scanY && y1 > scanY) || (y1 <= scanY && y0 > scanY) then
                        let t = (scanY - y0) / (y1 - y0)
                        hits.Add(struct (x0 + t * (x1 - x0), if y0 < y1 then 1 else -1))
            sortMaskHits hits
            let mutable winding = 0
            let mutable start = 0.0
            for i = 0 to hits.Count - 1 do
                let struct (x, dir) = hits.[i]
                if winding = 0 then start <- x
                winding <- if fillRule = EvenOdd then 1 - winding else winding + dir
                if winding = 0 then
                    let left = max 0 (int (ceil start))
                    let right = min (w - 1) (int (floor x))
                    if left <= right then emit row left right

#if !RBT && !FABLE_COMPILER
    // Match binarySpans exact inequalities for a simple closed axis-aligned rectangle.
    // Returns ValueNone if segs is not a closed axis-aligned rect,
    // or ValueSome (struct (x0, y0, x1, y1)) inclusive (empty when x1 < x0 || y1 < y0).
    let private tryRectBinaryBounds (w: int) (h: int) (segs: PathSeg list) : struct (int * int * int * int) voption =
        match segs with
        | [MoveTo p0; LineTo p1; LineTo p2; LineTo p3; Close] ->
            let x0, y0 = float p0.X, float p0.Y
            let x1, y1 = float p1.X, float p1.Y
            let x2, y2 = float p2.X, float p2.Y
            let x3, y3 = float p3.X, float p3.Y
            let minX = min (min x0 x1) (min x2 x3)
            let maxX = max (max x0 x1) (max x2 x3)
            let minY = min (min y0 y1) (min y2 y3)
            let maxY = max (max y0 y1) (max y2 y3)
            if not (minX < maxX && minY < maxY) then ValueNone
            else
                let isCorner x y = (x = minX || x = maxX) && (y = minY || y = maxY)
                let axisSeg ax ay bx by = ax = bx || ay = by
                let allDistinct =
                    (x0 <> x1 || y0 <> y1) && (x0 <> x2 || y0 <> y2) && (x0 <> x3 || y0 <> y3)
                    && (x1 <> x2 || y1 <> y2) && (x1 <> x3 || y1 <> y3) && (x2 <> x3 || y2 <> y3)
                if allDistinct
                   && isCorner x0 y0 && isCorner x1 y1 && isCorner x2 y2 && isCorner x3 y3
                   && axisSeg x0 y0 x1 y1 && axisSeg x1 y1 x2 y2 && axisSeg x2 y2 x3 y3 && axisSeg x3 y3 x0 y0 then
                    if maxY < 0.0 || minY >= float h || maxX < 0.0 || minX >= float w then
                        ValueSome (struct (1, 1, 0, 0))
                    else
                        let mutable ry0 = if minY <= 0.0 then 0 else int minY
                        let mutable ry1 = if maxY >= float (h - 1) then h - 1 else int maxY
                        while ry0 <= ry1 && not (minY <= float ry0 + 0.5) do ry0 <- ry0 + 1
                        while ry1 >= ry0 && not (maxY > float ry1 + 0.5) do ry1 <- ry1 - 1
                        let rx0 = if minX <= 0.0 then 0 else max 0 (int (ceil minX))
                        let rx1 = if maxX >= float (w - 1) then w - 1 else min (w - 1) (int (floor maxX))
                        if rx0 <= rx1 && ry0 <= ry1 then ValueSome (struct (rx0, ry0, rx1, ry1))
                        else ValueSome (struct (1, 1, 0, 0))
                else ValueNone
        | _ -> ValueNone

    let private binarySpansXY (w: int) (h: int) (xy: float[]) (offsets: int[]) (contourCount: int)
                              (fillRule: FillRule) (emit: int -> int -> int -> unit) =
        let mutable minY = h
        let mutable maxY = 0
        for c = 0 to contourCount - 1 do
            let pStart = offsets.[c]
            let pEnd = offsets.[c + 1]
            for pi = pStart to pEnd - 1 do
                let iy = int xy.[pi * 2 + 1]
                if iy < minY then minY <- iy
                if iy > maxY then maxY <- iy
        let hits = ResizeArray<struct (float * int)>()
        for row = max 0 minY to min (h - 1) maxY do
            hits.Clear()
            let scanY = float row + 0.5
            for c = 0 to contourCount - 1 do
                let pStart = offsets.[c]
                let pEnd = offsets.[c + 1]
                let mutable pi = pStart
                while pi + 1 < pEnd do
                    let x0 = xy.[pi * 2]
                    let y0 = xy.[pi * 2 + 1]
                    let x1 = xy.[(pi + 1) * 2]
                    let y1 = xy.[(pi + 1) * 2 + 1]
                    if (y0 <= scanY && y1 > scanY) || (y1 <= scanY && y0 > scanY) then
                        let t = (scanY - y0) / (y1 - y0)
                        hits.Add(struct (x0 + t * (x1 - x0), if y0 < y1 then 1 else -1))
                    pi <- pi + 1
            sortMaskHits hits
            let mutable winding = 0
            let mutable start = 0.0
            for i = 0 to hits.Count - 1 do
                let struct (x, dir) = hits.[i]
                if winding = 0 then start <- x
                winding <- if fillRule = EvenOdd then 1 - winding else winding + dir
                if winding = 0 then
                    let left = max 0 (int (ceil start))
                    let right = min (w - 1) (int (floor x))
                    if left <= right then emit row left right
#endif

    let scanlineFill (fb: Framebuffer) (contours: (float * float) list list) (c: Color) (fillRule: FillRule) =
        let src = Pixel.fromColorPremul c
        if c.A > 0uy then
            binarySpans fb.W fb.H contours fillRule (fun row left right ->
                let offset = row * fb.W
                if c.A = 255uy then Framebuffer.fill fb (offset + left) (right - left + 1) src
                else
                    let px = fb.Pixels
                    for i = offset + left to offset + right do
                        px.[i] <- blendPx src px.[i])

    let scanlineFillPaint (fb: Framebuffer) (contours: (float * float) list list) (paint: Paint) (fillRule: FillRule) =
        match paint with
        | NoPaint -> ()
        | Solid c -> scanlineFill fb contours c fillRule
        | LinearGradient _ | RadialGradient _ | ConicGradient _ | FocalRadialGradient _ | TilingPaint _ | ImagePaint _ ->
            binarySpans fb.W fb.H contours fillRule (fun row left right ->
                for x = left to right do
                    putPixel fb x row (samplePaintAt paint x row))

    let buildClipMask (w: int) (h: int) (contours: (float * float) list list) (fillRule: FillRule) : byte[] =
        let mask = Array.zeroCreate (w * h)
        binarySpans w h contours fillRule (fun row left right ->
            Array.fill mask (row * w + left) (right - left + 1) 255uy)
        mask

    // ── Analytical anti-aliased scanline fill ──

    // Keep intersections and edge lengths in device coordinates even when
    // writing a tight glyph mask. Translating before sampling changes rounding.
    let inline private addSpanCoverageAtTracked left (coverage: float[]) (w: int) (x0: float) (x1: float)
                                                (dirtyStart: byref<int>) (dirtyEnd: byref<int>) =
        if x1 <= x0 then () else
        let sx = max (float left) x0
        let ex = min (float (left + w)) x1
        if ex <= sx then () else
        let pxStart = int sx - left
        let pxEnd = (int (ex - 1e-10) - left) |> max pxStart |> min (w - 1)
        if pxStart >= w then () else
        if pxStart < dirtyStart then dirtyStart <- pxStart
        if pxEnd > dirtyEnd then dirtyEnd <- pxEnd
        if pxStart = pxEnd then
            coverage.[pxStart] <- coverage.[pxStart] + (ex - sx)
        else
            coverage.[pxStart] <- coverage.[pxStart] + (float (left + pxStart + 1) - sx)
            let mutable x = pxStart + 1
#if !RBT && !FABLE_COMPILER
            if System.Numerics.Vector.IsHardwareAccelerated then
                let vw = System.Numerics.Vector<double>.Count
                if pxEnd - x >= vw then
                    let one = System.Numerics.Vector<double>.One
                    let slice = System.Span<double>(coverage, x, pxEnd - x)
                    let blocks = System.Runtime.InteropServices.MemoryMarshal.Cast<double, System.Numerics.Vector<double>>(slice)
                    for b = 0 to blocks.Length - 1 do
                        blocks.[b] <- blocks.[b] + one
                    x <- x + blocks.Length * vw
#endif
            while x < pxEnd do
                coverage.[x] <- coverage.[x] + 1.0
                x <- x + 1
            if pxEnd < w then
                coverage.[pxEnd] <- coverage.[pxEnd] + (ex - float (left + pxEnd))

    let addSpanCoverage coverage w x0 x1 =
        let mutable ds = w
        let mutable de = -1
        addSpanCoverageAtTracked 0 coverage w x0 x1 &ds &de

    // Glyph masks remain geometric coverage. Estimate the opposite background
    // from the unpremultiplied foreground, then invert the encoded-space blend
    // to approximate a linear-light mix (SkMaskGamma, sRGB, contrast 0.5).
    module internal TextCoverage =
        [<Literal>]
        let Rows = 32

        let row (c: Color) =
            (54 * int c.R + 183 * int c.G + 19 * int c.B) >>> 11

        let table =
            let linear x =
                if x <= 0.04045 then x / 12.92 else ((x + 0.055) / 1.055) ** 2.4
            let encoded x =
                if x <= 0.0031308 then 12.92 * x else 1.055 * (x ** (1.0 / 2.4)) - 0.055
            let bytes = Array.zeroCreate<byte> (Rows * 256)
            for r = 0 to Rows - 1 do
                let src = float r / float (Rows - 1)
                let dst = 1.0 - src
                let fg, bg = linear src, linear dst
                // An even row count excludes the singular src = dst = 0.5.
                for i = 1 to 254 do
                    let a = float i / 255.0
                    let adjusted = a + a * (1.0 - a) * 0.5 * bg
                    let result = encoded (bg + adjusted * (fg - bg))
                    bytes.[r * 256 + i] <- byte (255.0 * (result - dst) / (src - dst) + 0.5)
                bytes.[r * 256 + 255] <- 255uy
            bytes

        let alpha offset (opacity: byte) (coverage: byte) =
            byte ((int table.[offset + int coverage] * int opacity + 127) / 255)

#if !RBT
    let private sortRawHits (xs: float[]) (ds: int[]) (count: int) =
        if count = 2 then
            if xs.[0] > xs.[1] then
                let tx = xs.[0]
                let td = ds.[0]
                xs.[0] <- xs.[1]; ds.[0] <- ds.[1]
                xs.[1] <- tx; ds.[1] <- td
        elif count > 2 && count <= 16 then
            for i = 1 to count - 1 do
                let kx = xs.[i]
                let kd = ds.[i]
                let mutable j = i - 1
                while j >= 0 && xs.[j] > kx do
                    xs.[j + 1] <- xs.[j]
                    ds.[j + 1] <- ds.[j]
                    j <- j - 1
                xs.[j + 1] <- kx
                ds.[j + 1] <- kd
        elif count > 16 then
            System.Array.Sort<float, int>(xs, ds, 0, count)

    type private CoverageScratch =
        { mutable InUse: bool
          mutable Coverage: float[]
          Hits: ResizeArray<struct (float * int)>
          mutable Edges: float[]
          mutable EdgeDir: int[]
          mutable Starts: int[]
          mutable Next: int[]
          mutable Active: int[]
          mutable HitX0: float[]; mutable HitDir0: int[]
          mutable HitX1: float[]; mutable HitDir1: int[]
          mutable HitX2: float[]; mutable HitDir2: int[]
          mutable HitX3: float[]; mutable HitDir3: int[]
          mutable FlatXY: float[]
          mutable FlatOffsets: int[] }

    let private coverageScratchPool =
        new System.Threading.ThreadLocal<CoverageScratch>(fun () ->
            { InUse = false
              Coverage = Array.empty
              Hits = ResizeArray<struct (float * int)>()
              Edges = Array.empty
              EdgeDir = Array.empty
              Starts = Array.empty
              Next = Array.empty
              Active = Array.empty
              HitX0 = Array.empty; HitDir0 = Array.empty
              HitX1 = Array.empty; HitDir1 = Array.empty
              HitX2 = Array.empty; HitDir2 = Array.empty
              HitX3 = Array.empty; HitDir3 = Array.empty
              FlatXY = Array.empty
              FlatOffsets = Array.empty })

    let private packContoursXY (s: CoverageScratch) (contours: (float * float) list list) : int =
        let mutable cCount = 0
        let mutable pCount = 0
        for contour in contours do
            cCount <- cCount + 1
            let mutable cur = contour
            while not cur.IsEmpty do
                pCount <- pCount + 1
                cur <- cur.Tail
        if s.FlatOffsets.Length < cCount + 1 then
            s.FlatOffsets <- Array.zeroCreate<int> (max 16 (cCount + 1))
        if s.FlatXY.Length < pCount * 2 then
            s.FlatXY <- Array.zeroCreate<float> (max 64 (pCount * 2))
        let offsets = s.FlatOffsets
        let xy = s.FlatXY
        let mutable ci = 0
        let mutable pi = 0
        for contour in contours do
            offsets.[ci] <- pi
            ci <- ci + 1
            let mutable cur = contour
            while not cur.IsEmpty do
                let x, y = cur.Head
                xy.[pi * 2] <- x
                xy.[pi * 2 + 1] <- y
                pi <- pi + 1
                cur <- cur.Tail
        offsets.[ci] <- pi
        ci
#endif

    // Fills and masks share geometric coverage, not quantized bytes: a paint
    // scales its alpha before truncation. Emit a run of identical rows at once.
    let private coverageRunsXY left minY w maxY (xy: float[]) (offsets: int[]) (contourCount: int) (n: int) fillRule
                               (emit: int -> int -> float[] -> int -> int -> unit) =
        let mutRowCount = max 0 (maxY - minY + 1)
        let mutable capacity = 0
        if minY <= maxY then
            for c = 0 to contourCount - 1 do
                capacity <- capacity + max 0 (offsets.[c + 1] - offsets.[c] - 1)
#if !RBT
        let pool = coverageScratchPool.Value
        let pooled = not pool.InUse
        let s =
            if pooled then
                pool.InUse <- true
                pool
            else
                { InUse = true; Coverage = Array.empty; Hits = ResizeArray(); Edges = Array.empty; EdgeDir = Array.empty; Starts = Array.empty; Next = Array.empty; Active = Array.empty; HitX0 = Array.empty; HitDir0 = Array.empty; HitX1 = Array.empty; HitDir1 = Array.empty; HitX2 = Array.empty; HitDir2 = Array.empty; HitX3 = Array.empty; HitDir3 = Array.empty; FlatXY = Array.empty; FlatOffsets = Array.empty }
        let mutable coverageClean = true
        try
            if s.Coverage.Length < w then s.Coverage <- Array.zeroCreate<float> w
            if s.Edges.Length < capacity * 8 then s.Edges <- Array.zeroCreate<float> (capacity * 8)
            if s.EdgeDir.Length < capacity then s.EdgeDir <- Array.zeroCreate<int> capacity
            if s.Starts.Length < mutRowCount then s.Starts <- Array.create mutRowCount (-1)
            elif mutRowCount > 0 then System.Array.Fill(s.Starts, -1, 0, mutRowCount)
            if s.Next.Length < capacity then s.Next <- Array.zeroCreate<int> capacity
            let coverage = s.Coverage
            let hits = s.Hits
            let edges = s.Edges
            let edgeDir = s.EdgeDir
            let starts = s.Starts
            let next = s.Next
#else
        let coverage = Array.zeroCreate<float> w
        let hits = ResizeArray<struct (float * int)>()
        let edges = Array.zeroCreate<float> (capacity * 8)
        let edgeDir = Array.zeroCreate<int> capacity
        let starts = Array.create mutRowCount (-1)
        let next = Array.zeroCreate<int> capacity
#endif
            let mutable edgeCount = 0
            if minY <= maxY then
                for c = 0 to contourCount - 1 do
                    let pStart = offsets.[c]
                    let pEnd = offsets.[c + 1]
                    let mutable idx = pStart
                    while idx + 1 < pEnd do
                        let x0 = xy.[idx * 2]
                        let y0 = xy.[idx * 2 + 1]
                        let x1 = xy.[(idx + 1) * 2]
                        let y1 = xy.[(idx + 1) * 2 + 1]
                        let lo, hi = min y0 y1, max y0 y1
                        if hi > float minY && lo < float maxY + 1.0 && y0 <> y1 then
                            let start = if lo > float minY then int lo - minY else 0
                            next.[edgeCount] <- starts.[start]
                            starts.[start] <- edgeCount
                            let e = edgeCount * 8
                            edges.[e] <- x0
                            edges.[e + 1] <- y0
                            edges.[e + 2] <- x1
                            edges.[e + 3] <- y1
                            edges.[e + 4] <- lo
                            edges.[e + 5] <- hi
                            edges.[e + 6] <- x1 - x0
                            edges.[e + 7] <- y1 - y0
                            edgeDir.[edgeCount] <- if y0 < y1 then 1 else -1
                            edgeCount <- edgeCount + 1
                        idx <- idx + 1
#if !RBT
            if s.Active.Length < edgeCount then s.Active <- Array.zeroCreate<int> edgeCount
            let active = s.Active
#if !FABLE_COMPILER
            let useAvx4 = n = 4 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated
            if useAvx4 && s.HitX0.Length < edgeCount then
                let sz = max 64 edgeCount
                s.HitX0 <- Array.zeroCreate<float> sz; s.HitDir0 <- Array.zeroCreate<int> sz
                s.HitX1 <- Array.zeroCreate<float> sz; s.HitDir1 <- Array.zeroCreate<int> sz
                s.HitX2 <- Array.zeroCreate<float> sz; s.HitDir2 <- Array.zeroCreate<int> sz
                s.HitX3 <- Array.zeroCreate<float> sz; s.HitDir3 <- Array.zeroCreate<int> sz
            let hX0, hD0 = s.HitX0, s.HitDir0
            let hX1, hD1 = s.HitX1, s.HitDir1
            let hX2, hD2 = s.HitX2, s.HitDir2
            let hX3, hD3 = s.HitX3, s.HitDir3
#endif
#else
            let active = Array.zeroCreate<int> edgeCount
#endif
            let mutable activeCount = 0
            let mutable row = minY
            while row <= maxY do
                let mutable dirtyStart = w
                let mutable dirtyEnd = -1
                let mutable kept = 0
                for i = 0 to activeCount - 1 do
                    let e = active.[i] * 8
                    if edges.[e + 5] > float row then
                        active.[kept] <- active.[i]
                        kept <- kept + 1
                activeCount <- kept
                let mutable edge = starts.[row - minY]
                while edge >= 0 do
                    activeCount <- activeCount + 1
                    edge <- next.[edge]
                // Merge the descending chain into the ascending list from the back.
                edge <- starts.[row - minY]
                let mutable slot = activeCount - 1
                while edge >= 0 do
                    if kept > 0 && active.[kept - 1] > edge then
                        kept <- kept - 1
                        active.[slot] <- active.[kept]
                    else
                        active.[slot] <- edge
                        edge <- next.[edge]
                    slot <- slot - 1
                let mutable limit = maxY + 1
                for i = 0 to activeCount - 1 do
                    let e = active.[i] * 8
                    let lo, hi = edges.[e + 4], edges.[e + 5]
                    if edges.[e + 6] <> 0.0 || lo > float row then limit <- row + 1
                    elif hi < float limit then limit <- max (row + 1) (int hi)
                let mutable nextRow = row + 1
                while nextRow < limit && starts.[nextRow - minY] < 0 do
                    nextRow <- nextRow + 1
                let mutable avxHandled = false
#if !RBT && !FABLE_COMPILER
                if useAvx4 then
                    avxHandled <- true
                    let fRow = float row
                    let scanY0 = fRow + 0.125
                    let scanY1 = fRow + 0.375
                    let scanY2 = fRow + 0.625
                    let scanY3 = fRow + 0.875
                    let vScanY = Vector256.Create(scanY0, scanY1, scanY2, scanY3)
                    let mutable c0 = 0
                    let mutable c1 = 0
                    let mutable c2 = 0
                    let mutable c3 = 0
                    for i = 0 to activeCount - 1 do
                        let ai = active.[i]
                        let e = ai * 8
                        let yLo = edges.[e + 4]
                        let yHi = edges.[e + 5]
                        let dir = edgeDir.[ai]
                        if yLo <= scanY0 && yHi > scanY3 then
                            let x0 = edges.[e]
                            let dx = edges.[e + 6]
                            if dx = 0.0 then
                                hX0.[c0] <- x0; hD0.[c0] <- dir; c0 <- c0 + 1
                                hX1.[c1] <- x0; hD1.[c1] <- dir; c1 <- c1 + 1
                                hX2.[c2] <- x0; hD2.[c2] <- dir; c2 <- c2 + 1
                                hX3.[c3] <- x0; hD3.[c3] <- dir; c3 <- c3 + 1
                            else
                                let vY0 = Vector256.Create(edges.[e + 1])
                                let vDy = Vector256.Create(edges.[e + 7])
                                let vX0 = Vector256.Create(x0)
                                let vDx = Vector256.Create(dx)
                                let vT = X86.Avx.Divide(X86.Avx.Subtract(vScanY, vY0), vDy)
                                let vX = X86.Avx.Add(vX0, X86.Avx.Multiply(vT, vDx))
                                hX0.[c0] <- Vector256.GetElement(vX, 0); hD0.[c0] <- dir; c0 <- c0 + 1
                                hX1.[c1] <- Vector256.GetElement(vX, 1); hD1.[c1] <- dir; c1 <- c1 + 1
                                hX2.[c2] <- Vector256.GetElement(vX, 2); hD2.[c2] <- dir; c2 <- c2 + 1
                                hX3.[c3] <- Vector256.GetElement(vX, 3); hD3.[c3] <- dir; c3 <- c3 + 1
                        else
                            let x0 = edges.[e]
                            let y0 = edges.[e + 1]
                            let y1 = edges.[e + 3]
                            let dx = edges.[e + 6]
                            let dy = edges.[e + 7]
                            if (y0 <= scanY0) <> (y1 <= scanY0) then
                                hX0.[c0] <- (if dx = 0.0 then x0 else x0 + ((scanY0 - y0) / dy) * dx); hD0.[c0] <- dir; c0 <- c0 + 1
                            if (y0 <= scanY1) <> (y1 <= scanY1) then
                                hX1.[c1] <- (if dx = 0.0 then x0 else x0 + ((scanY1 - y0) / dy) * dx); hD1.[c1] <- dir; c1 <- c1 + 1
                            if (y0 <= scanY2) <> (y1 <= scanY2) then
                                hX2.[c2] <- (if dx = 0.0 then x0 else x0 + ((scanY2 - y0) / dy) * dx); hD2.[c2] <- dir; c2 <- c2 + 1
                            if (y0 <= scanY3) <> (y1 <= scanY3) then
                                hX3.[c3] <- (if dx = 0.0 then x0 else x0 + ((scanY3 - y0) / dy) * dx); hD3.[c3] <- dir; c3 <- c3 + 1
                    let inline emitHits (xs: float[]) (ds: int[]) (cnt: int) =
                        if cnt > 0 then
                            sortRawHits xs ds cnt
                            let mutable winding = 0
                            let mutable spanStart = 0.0
                            for j = 0 to cnt - 1 do
                                let xHit = xs.[j]
                                if winding = 0 then spanStart <- xHit
                                winding <- if fillRule = EvenOdd then 1 - winding else winding + ds.[j]
                                if winding = 0 then addSpanCoverageAtTracked left coverage w spanStart xHit &dirtyStart &dirtyEnd
                    emitHits hX0 hD0 c0
                    emitHits hX1 hD1 c1
                    emitHits hX2 hD2 c2
                    emitHits hX3 hD3 c3
#endif
                if not avxHandled then
                    for sub = 0 to n - 1 do
                        hits.Clear()
                        let scanY = float row + (float sub + 0.5) / float n
                        for i = 0 to activeCount - 1 do
                            let ai = active.[i]
                            let e = ai * 8
                            let y0, y1 = edges.[e + 1], edges.[e + 3]
                            if (y0 <= scanY) <> (y1 <= scanY) then
                                let x0, dx = edges.[e], edges.[e + 6]
                                let xHit =
                                    if dx = 0.0 then x0
                                    else x0 + ((scanY - y0) / edges.[e + 7]) * dx
                                hits.Add(struct (xHit, edgeDir.[ai]))
                        sortMaskHits hits
                        let mutable winding = 0
                        let mutable spanStart = 0.0
                        for j = 0 to hits.Count - 1 do
                            let struct (xHit, dir) = hits.[j]
                            if winding = 0 then spanStart <- xHit
                            winding <- if fillRule = EvenOdd then 1 - winding else winding + dir
                            if winding = 0 then addSpanCoverageAtTracked left coverage w spanStart xHit &dirtyStart &dirtyEnd
#if !RBT
                if dirtyEnd >= dirtyStart then coverageClean <- false
#endif
                emit row nextRow coverage dirtyStart dirtyEnd
                if dirtyEnd >= dirtyStart then
                    Array.fill coverage dirtyStart (dirtyEnd - dirtyStart + 1) 0.0
#if !RBT
                    coverageClean <- true
#endif
                row <- nextRow
#if !RBT
        finally
            if not coverageClean && w > 0 then Array.fill s.Coverage 0 w 0.0
            if pooled then pool.InUse <- false
#endif

    let private coverageRuns left minY w maxY (contours: (float * float) list list) (n: int) fillRule
                             (emit: int -> int -> float[] -> int -> int -> unit) =
#if !RBT
        let pool = coverageScratchPool.Value
        let pooled = not pool.InUse
        let s =
            if pooled then
                pool.InUse <- true
                pool
            else
                { InUse = true; Coverage = Array.empty; Hits = ResizeArray(); Edges = Array.empty; EdgeDir = Array.empty; Starts = Array.empty; Next = Array.empty; Active = Array.empty; HitX0 = Array.empty; HitDir0 = Array.empty; HitX1 = Array.empty; HitDir1 = Array.empty; HitX2 = Array.empty; HitDir2 = Array.empty; HitX3 = Array.empty; HitDir3 = Array.empty; FlatXY = Array.empty; FlatOffsets = Array.empty }
        try
            let cCount = packContoursXY s contours
            let xy = s.FlatXY
            let offsets = s.FlatOffsets
            pool.InUse <- true
            let mutRowCount = max 0 (maxY - minY + 1)
            let mutable capacity = 0
            if minY <= maxY then
                for c = 0 to cCount - 1 do
                    capacity <- capacity + max 0 (offsets.[c + 1] - offsets.[c] - 1)
            let mutable coverageClean = true
            try
                if s.Coverage.Length < w then s.Coverage <- Array.zeroCreate<float> w
                if s.Edges.Length < capacity * 8 then s.Edges <- Array.zeroCreate<float> (capacity * 8)
                if s.EdgeDir.Length < capacity then s.EdgeDir <- Array.zeroCreate<int> capacity
                if s.Starts.Length < mutRowCount then s.Starts <- Array.create mutRowCount (-1)
                elif mutRowCount > 0 then System.Array.Fill(s.Starts, -1, 0, mutRowCount)
                if s.Next.Length < capacity then s.Next <- Array.zeroCreate<int> capacity
                let coverage = s.Coverage
                let hits = s.Hits
                let edges = s.Edges
                let edgeDir = s.EdgeDir
                let starts = s.Starts
                let next = s.Next
                let mutable edgeCount = 0
                if minY <= maxY then
                    for c = 0 to cCount - 1 do
                        let pStart = offsets.[c]
                        let pEnd = offsets.[c + 1]
                        let mutable idx = pStart
                        while idx + 1 < pEnd do
                            let x0 = xy.[idx * 2]
                            let y0 = xy.[idx * 2 + 1]
                            let x1 = xy.[(idx + 1) * 2]
                            let y1 = xy.[(idx + 1) * 2 + 1]
                            let lo, hi = min y0 y1, max y0 y1
                            if hi > float minY && lo < float maxY + 1.0 && y0 <> y1 then
                                let start = if lo > float minY then int lo - minY else 0
                                next.[edgeCount] <- starts.[start]
                                starts.[start] <- edgeCount
                                let e = edgeCount * 8
                                edges.[e] <- x0
                                edges.[e + 1] <- y0
                                edges.[e + 2] <- x1
                                edges.[e + 3] <- y1
                                edges.[e + 4] <- lo
                                edges.[e + 5] <- hi
                                edges.[e + 6] <- x1 - x0
                                edges.[e + 7] <- y1 - y0
                                edgeDir.[edgeCount] <- if y0 < y1 then 1 else -1
                                edgeCount <- edgeCount + 1
                            idx <- idx + 1
                if s.Active.Length < edgeCount then s.Active <- Array.zeroCreate<int> edgeCount
                let active = s.Active
#if !FABLE_COMPILER
                let useAvx4 = n = 4 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated
                if useAvx4 && s.HitX0.Length < edgeCount then
                    let sz = max 64 edgeCount
                    s.HitX0 <- Array.zeroCreate<float> sz; s.HitDir0 <- Array.zeroCreate<int> sz
                    s.HitX1 <- Array.zeroCreate<float> sz; s.HitDir1 <- Array.zeroCreate<int> sz
                    s.HitX2 <- Array.zeroCreate<float> sz; s.HitDir2 <- Array.zeroCreate<int> sz
                    s.HitX3 <- Array.zeroCreate<float> sz; s.HitDir3 <- Array.zeroCreate<int> sz
                let hX0, hD0 = s.HitX0, s.HitDir0
                let hX1, hD1 = s.HitX1, s.HitDir1
                let hX2, hD2 = s.HitX2, s.HitDir2
                let hX3, hD3 = s.HitX3, s.HitDir3
#endif
                let mutable activeCount = 0
                let mutable row = minY
                while row <= maxY do
                    let mutable dirtyStart = w
                    let mutable dirtyEnd = -1
                    let mutable kept = 0
                    for i = 0 to activeCount - 1 do
                        let e = active.[i] * 8
                        if edges.[e + 5] > float row then
                            active.[kept] <- active.[i]
                            kept <- kept + 1
                    activeCount <- kept
                    let mutable edge = starts.[row - minY]
                    while edge >= 0 do
                        activeCount <- activeCount + 1
                        edge <- next.[edge]
                    edge <- starts.[row - minY]
                    let mutable slot = activeCount - 1
                    while edge >= 0 do
                        if kept > 0 && active.[kept - 1] > edge then
                            kept <- kept - 1
                            active.[slot] <- active.[kept]
                        else
                            active.[slot] <- edge
                            edge <- next.[edge]
                        slot <- slot - 1
                    let mutable limit = maxY + 1
                    for i = 0 to activeCount - 1 do
                        let e = active.[i] * 8
                        let lo, hi = edges.[e + 4], edges.[e + 5]
                        if edges.[e + 6] <> 0.0 || lo > float row then limit <- row + 1
                        elif hi < float limit then limit <- max (row + 1) (int hi)
                    let mutable nextRow = row + 1
                    while nextRow < limit && starts.[nextRow - minY] < 0 do
                        nextRow <- nextRow + 1
                    let mutable avxHandled = false
#if !FABLE_COMPILER
                    if useAvx4 then
                        avxHandled <- true
                        let fRow = float row
                        let scanY0 = fRow + 0.125
                        let scanY1 = fRow + 0.375
                        let scanY2 = fRow + 0.625
                        let scanY3 = fRow + 0.875
                        let vScanY = Vector256.Create(scanY0, scanY1, scanY2, scanY3)
                        let mutable c0 = 0
                        let mutable c1 = 0
                        let mutable c2 = 0
                        let mutable c3 = 0
                        for i = 0 to activeCount - 1 do
                            let ai = active.[i]
                            let e = ai * 8
                            let yLo = edges.[e + 4]
                            let yHi = edges.[e + 5]
                            let dir = edgeDir.[ai]
                            if yLo <= scanY0 && yHi > scanY3 then
                                let x0 = edges.[e]
                                let dx = edges.[e + 6]
                                if dx = 0.0 then
                                    hX0.[c0] <- x0; hD0.[c0] <- dir; c0 <- c0 + 1
                                    hX1.[c1] <- x0; hD1.[c1] <- dir; c1 <- c1 + 1
                                    hX2.[c2] <- x0; hD2.[c2] <- dir; c2 <- c2 + 1
                                    hX3.[c3] <- x0; hD3.[c3] <- dir; c3 <- c3 + 1
                                else
                                    let vY0 = Vector256.Create(edges.[e + 1])
                                    let vDy = Vector256.Create(edges.[e + 7])
                                    let vX0 = Vector256.Create(x0)
                                    let vDx = Vector256.Create(dx)
                                    let vT = X86.Avx.Divide(X86.Avx.Subtract(vScanY, vY0), vDy)
                                    let vX = X86.Avx.Add(vX0, X86.Avx.Multiply(vT, vDx))
                                    hX0.[c0] <- Vector256.GetElement(vX, 0); hD0.[c0] <- dir; c0 <- c0 + 1
                                    hX1.[c1] <- Vector256.GetElement(vX, 1); hD1.[c1] <- dir; c1 <- c1 + 1
                                    hX2.[c2] <- Vector256.GetElement(vX, 2); hD2.[c2] <- dir; c2 <- c2 + 1
                                    hX3.[c3] <- Vector256.GetElement(vX, 3); hD3.[c3] <- dir; c3 <- c3 + 1
                            else
                                let x0 = edges.[e]
                                let y0 = edges.[e + 1]
                                let y1 = edges.[e + 3]
                                let dx = edges.[e + 6]
                                let dy = edges.[e + 7]
                                if (y0 <= scanY0) <> (y1 <= scanY0) then
                                    hX0.[c0] <- (if dx = 0.0 then x0 else x0 + ((scanY0 - y0) / dy) * dx); hD0.[c0] <- dir; c0 <- c0 + 1
                                if (y0 <= scanY1) <> (y1 <= scanY1) then
                                    hX1.[c1] <- (if dx = 0.0 then x0 else x0 + ((scanY1 - y0) / dy) * dx); hD1.[c1] <- dir; c1 <- c1 + 1
                                if (y0 <= scanY2) <> (y1 <= scanY2) then
                                    hX2.[c2] <- (if dx = 0.0 then x0 else x0 + ((scanY2 - y0) / dy) * dx); hD2.[c2] <- dir; c2 <- c2 + 1
                                if (y0 <= scanY3) <> (y1 <= scanY3) then
                                    hX3.[c3] <- (if dx = 0.0 then x0 else x0 + ((scanY3 - y0) / dy) * dx); hD3.[c3] <- dir; c3 <- c3 + 1
                        let inline emitHits (xs: float[]) (ds: int[]) (cnt: int) =
                            if cnt > 0 then
                                sortRawHits xs ds cnt
                                let mutable winding = 0
                                let mutable spanStart = 0.0
                                for j = 0 to cnt - 1 do
                                    let xHit = xs.[j]
                                    if winding = 0 then spanStart <- xHit
                                    winding <- if fillRule = EvenOdd then 1 - winding else winding + ds.[j]
                                    if winding = 0 then addSpanCoverageAtTracked left coverage w spanStart xHit &dirtyStart &dirtyEnd
                        emitHits hX0 hD0 c0
                        emitHits hX1 hD1 c1
                        emitHits hX2 hD2 c2
                        emitHits hX3 hD3 c3
#endif
                    if not avxHandled then
                        for sub = 0 to n - 1 do
                            hits.Clear()
                            let scanY = float row + (float sub + 0.5) / float n
                            for i = 0 to activeCount - 1 do
                                let ai = active.[i]
                                let e = ai * 8
                                let y0, y1 = edges.[e + 1], edges.[e + 3]
                                if (y0 <= scanY) <> (y1 <= scanY) then
                                    let x0, dx = edges.[e], edges.[e + 6]
                                    let xHit =
                                        if dx = 0.0 then x0
                                        else x0 + ((scanY - y0) / edges.[e + 7]) * dx
                                    hits.Add(struct (xHit, edgeDir.[ai]))
                            sortMaskHits hits
                            let mutable winding = 0
                            let mutable spanStart = 0.0
                            for j = 0 to hits.Count - 1 do
                                let struct (xHit, dir) = hits.[j]
                                if winding = 0 then spanStart <- xHit
                                winding <- if fillRule = EvenOdd then 1 - winding else winding + dir
                                if winding = 0 then addSpanCoverageAtTracked left coverage w spanStart xHit &dirtyStart &dirtyEnd
                    if dirtyEnd >= dirtyStart then coverageClean <- false
                    emit row nextRow coverage dirtyStart dirtyEnd
                    if dirtyEnd >= dirtyStart then
                        Array.fill coverage dirtyStart (dirtyEnd - dirtyStart + 1) 0.0
                        coverageClean <- true
                    row <- nextRow
            finally
                if not coverageClean && w > 0 then Array.fill s.Coverage 0 w 0.0
        finally
            if pooled then pool.InUse <- false
#else
        let cCount = contours.Length
        let offsets = Array.zeroCreate<int> (cCount + 1)
        let mutable pCount = 0
        for contour in contours do
            pCount <- pCount + contour.Length
        let xy = Array.zeroCreate<float> (pCount * 2)
        let mutable ci = 0
        let mutable pi = 0
        for contour in contours do
            offsets.[ci] <- pi
            ci <- ci + 1
            for x, y in contour do
                xy.[pi * 2] <- x
                xy.[pi * 2 + 1] <- y
                pi <- pi + 1
        offsets.[ci] <- pi
        coverageRunsXY left minY w maxY xy offsets ci n fillRule emit
#endif

    // Quantize the first row of each run into mask at (row - top) * stride.
    // A zero stride reuses one row, so uncovered bytes must be cleared. A stride
    // of w fills a complete mask, which must arrive zeroed.
    let private maskRunsXYIn left top (w: int) (h: int) (clipMinY: int) (clipMaxY: int)
                             (xy: float[]) (offsets: int[]) (contourCount: int) (samples: int) (fillRule: FillRule)
                             (mask: byte[]) (stride: int) (emit: int -> int -> int -> int -> unit) =
        let mutable minY = top + h
        let mutable maxY = 0
        for c = 0 to contourCount - 1 do
            let pStart = offsets.[c]
            let pEnd = offsets.[c + 1]
            for pi = pStart to pEnd - 1 do
                let iy = int xy.[pi * 2 + 1]
                if iy < minY then minY <- iy
                if iy > maxY then maxY <- iy
        let yStart = max (max top clipMinY) minY
        let yEnd = min (min (top + h - 1) clipMaxY) maxY
        if yStart <= yEnd then
            let n = max 1 samples
            let fullCoverage = float n
            coverageRunsXY left yStart w yEnd xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                if dirtyEnd >= dirtyStart then
                    let start = (row - top) * stride
                    if stride = 0 then
                        let mutable x = dirtyStart
                        while x <= dirtyEnd do
                            let covered = coverage.[x]
                            if covered >= fullCoverage then
                                let runStart = x
                                x <- x + 1
                                while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                    x <- x + 1
#if !RBT && !FABLE_COMPILER
                                System.Span<byte>(mask, runStart, x - runStart).Fill(255uy)
#else
                                Array.fill mask runStart (x - runStart) 255uy
#endif
                            elif covered > 0.0 then
                                mask.[x] <- byte (min 255.0 (255.0 * min 1.0 (covered / float n)))
                                x <- x + 1
                            else
                                mask.[x] <- 0uy
                                x <- x + 1
                    else
                        let mutable x = dirtyStart
                        while x <= dirtyEnd do
                            let covered = coverage.[x]
                            if covered >= fullCoverage then
                                let runStart = x
                                x <- x + 1
                                while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                    x <- x + 1
#if !RBT && !FABLE_COMPILER
                                System.Span<byte>(mask, start + runStart, x - runStart).Fill(255uy)
#else
                                Array.fill mask (start + runStart) (x - runStart) 255uy
#endif
                            elif covered > 0.0 then
                                mask.[start + x] <- byte (min 255.0 (255.0 * min 1.0 (covered / float n)))
                                x <- x + 1
                            else
                                x <- x + 1
                emit row nextRow dirtyStart dirtyEnd)

    let private maskRunsXY left top (w: int) (h: int) (xy: float[]) (offsets: int[]) (contourCount: int) (samples: int) (fillRule: FillRule)
                           (mask: byte[]) (stride: int) (emit: int -> int -> int -> int -> unit) =
        maskRunsXYIn left top w h top (top + h - 1) xy offsets contourCount samples fillRule mask stride emit

    let private maskBoundsXY (fb: Framebuffer) (xy: float[]) (offsets: int[]) (contourCount: int) =
        let mutable minX, minY = float fb.W, float fb.H
        let mutable maxX, maxY = 0., 0.
        for c = 0 to contourCount - 1 do
            let pStart = offsets.[c]
            let pEnd = offsets.[c + 1]
            for pi = pStart to pEnd - 1 do
                let px = xy.[pi * 2]
                let py = xy.[pi * 2 + 1]
                if px < minX then minX <- px
                if py < minY then minY <- py
                if px > maxX then maxX <- px
                if py > maxY then maxY <- py
        let left, top = int (max 0. minX), int (max 0. minY)
        let right = int (ceil (min (float fb.W) maxX))
        let bottom = int (ceil (min (float fb.H) maxY))
        struct (left, top, right - left, bottom - top)

    let private maskRuns left top (w: int) (h: int) (contours: (float * float) list list) (samples: int) (fillRule: FillRule)
                         (mask: byte[]) (stride: int) (emit: int -> int -> int -> int -> unit) =
        let mutable minY = top + h
        let mutable maxY = 0
        for contour in contours do
            for (_, y) in contour do
                let iy = int y
                if iy < minY then minY <- iy
                if iy > maxY then maxY <- iy
        let n = max 1 samples
        let fullCoverage = float n
        coverageRuns left (max top minY) w (min (top + h - 1) maxY) contours n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
            if dirtyEnd >= dirtyStart then
                let start = (row - top) * stride
                if stride = 0 then
                    let mutable x = dirtyStart
                    while x <= dirtyEnd do
                        let covered = coverage.[x]
                        if covered >= fullCoverage then
                            let runStart = x
                            x <- x + 1
                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                x <- x + 1
#if !RBT && !FABLE_COMPILER
                            System.Span<byte>(mask, runStart, x - runStart).Fill(255uy)
#else
                            Array.fill mask runStart (x - runStart) 255uy
#endif
                        elif covered > 0.0 then
                            mask.[x] <- byte (min 255.0 (255.0 * min 1.0 (covered / float n)))
                            x <- x + 1
                        else
                            mask.[x] <- 0uy
                            x <- x + 1
                else
                    let mutable x = dirtyStart
                    while x <= dirtyEnd do
                        let covered = coverage.[x]
                        if covered >= fullCoverage then
                            let runStart = x
                            x <- x + 1
                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                x <- x + 1
#if !RBT && !FABLE_COMPILER
                            System.Span<byte>(mask, start + runStart, x - runStart).Fill(255uy)
#else
                            Array.fill mask (start + runStart) (x - runStart) 255uy
#endif
                        elif covered > 0.0 then
                            mask.[start + x] <- byte (min 255.0 (255.0 * min 1.0 (covered / float n)))
                            x <- x + 1
                        else
                            x <- x + 1
            emit row nextRow dirtyStart dirtyEnd)

    let private buildMaskAA left top (w: int) (h: int) (contours: (float * float) list list) (samples: int) (fillRule: FillRule) : byte[] =
        let mask = Array.zeroCreate<byte> (w * h)
        maskRuns left top w h contours samples fillRule mask w (fun row nextRow dirtyStart dirtyEnd ->
            if dirtyEnd >= dirtyStart then
                let len = dirtyEnd - dirtyStart + 1
                let srcOff = (row - top) * w + dirtyStart
                for y = row + 1 to nextRow - 1 do
                    Array.blit mask srcOff mask ((y - top) * w + dirtyStart) len)
        mask

    let buildClipMaskAA w h contours samples fillRule =
        buildMaskAA 0 0 w h contours samples fillRule

    let private maskBounds (fb: Framebuffer) (contours: (float * float) list list) =
        let mutable minX, minY = float fb.W, float fb.H
        let mutable maxX, maxY = 0., 0.
        for contour in contours do
            for px, py in contour do
                minX <- min minX px
                minY <- min minY py
                maxX <- max maxX px
                maxY <- max maxY py
        let left, top = int (max 0. minX), int (max 0. minY)
        let right = int (ceil (min (float fb.W) maxX))
        let bottom = int (ceil (min (float fb.H) maxY))
        struct (left, top, right - left, bottom - top)

#if !RBT && !FABLE_COMPILER
    type private LinearGradScratch =
        { mutable Colors: Color[]
          mutable FullSrc: uint32[] }

    let private linearGradScratch =
        new System.Threading.ThreadLocal<LinearGradScratch>(fun () -> { Colors = [||]; FullSrc = [||] })
#endif

#if !RBT && !FABLE_COMPILER
    let inline private write2StopOpaquePad4 (px: System.Span<uint32>) (dstOff: int)
                                            (tRaw: Vector256<double>)
                                            (vO0: Vector256<double>) (vO1: Vector256<double>) (vDOff: Vector256<double>)
                                            (vC0r: Vector256<double>) (vDR: Vector256<double>)
                                            (vC0g: Vector256<double>) (vDG: Vector256<double>)
                                            (vC0b: Vector256<double>) (vDB: Vector256<double>)
                                            (vZero: Vector256<double>) (vHalf: Vector256<double>) (v255: Vector256<double>)
                                            (vAlpha255: Vector128<int>)
                                            (vFull0: Vector128<uint32>) (vFull1: Vector128<uint32>)
                                            (full0: uint32) (full1: uint32) =
        let leMask = X86.Avx.Compare(tRaw, vO0, X86.FloatComparisonMode.OrderedLessThanOrEqualNonSignaling)
        let leBits = X86.Avx.MoveMask(leMask)
        if leBits = 0xF then
            System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- vFull0
        else
            let geMask = X86.Avx.Compare(tRaw, vO1, X86.FloatComparisonMode.OrderedGreaterThanOrEqualNonSignaling)
            let geBits = X86.Avx.MoveMask(geMask)
            if geBits = 0xF then
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- vFull1
            else
                let f = X86.Avx.Divide(X86.Avx.Subtract(tRaw, vO0), vDOff)
                let r = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0r, X86.Avx.Multiply(vDR, f)), vHalf)))
                let g = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0g, X86.Avx.Multiply(vDG, f)), vHalf)))
                let b = X86.Avx.Min(v255, X86.Avx.Max(vZero, X86.Avx.Add(X86.Avx.Add(vC0b, X86.Avx.Multiply(vDB, f)), vHalf)))
                let ri = X86.Avx.ConvertToVector128Int32WithTruncation(r)
                let gi = X86.Avx.ConvertToVector128Int32WithTruncation(g)
                let bi = X86.Avx.ConvertToVector128Int32WithTruncation(b)
                let packed = Vector128.BitwiseOr(Vector128.BitwiseOr(bi, Vector128.ShiftLeft(gi, 8)), Vector128.BitwiseOr(Vector128.ShiftLeft(ri, 16), vAlpha255)).AsUInt32()
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(px.Slice(dstOff, 4)).[0] <- packed
                if leBits <> 0 then
                    if (leBits &&& 1) <> 0 then px.[dstOff] <- full0
                    if (leBits &&& 2) <> 0 then px.[dstOff + 1] <- full0
                    if (leBits &&& 4) <> 0 then px.[dstOff + 2] <- full0
                    if (leBits &&& 8) <> 0 then px.[dstOff + 3] <- full0
                if geBits <> 0 then
                    if (geBits &&& 1) <> 0 then px.[dstOff] <- full1
                    if (geBits &&& 2) <> 0 then px.[dstOff + 1] <- full1
                    if (geBits &&& 4) <> 0 then px.[dstOff + 2] <- full1
                    if (geBits &&& 8) <> 0 then px.[dstOff + 3] <- full1
#endif

    let private scanlinePaintAAXY glyph (fb: Framebuffer) (xy: float[]) (offsets: int[]) (contourCount: int) paint samples fillRule =
        match paint with
        | NoPaint -> ()
        | _ ->
            let struct (left, top, w, h) = maskBoundsXY fb xy offsets contourCount
            if w > 0 && h > 0 then
                let n = max 1 samples
                let inline source (c: Color) (covered: float) =
                    let a = min 1.0 (covered / float n)
                    let alpha =
                        if glyph then TextCoverage.alpha (TextCoverage.row c * 256) c.A (byte (255.0 * a))
                        else byte (float c.A * a)
                    Pixel.fromColorPremul { c with A = alpha }
                match paint with
                | Solid c ->
                    if c.A <> 0uy then
                        let fullCoverage = float n
                        let fullSrc = source c fullCoverage
                        let fullA = Pixel.a fullSrc
                        if fullA > 0uy then
#if !RBT && !FABLE_COMPILER
                            let low = System.Numerics.Vector<uint16>(0x00ffus)
                            let high = System.Numerics.Vector<uint16>(0xff00us)
                            let bias = System.Numerics.Vector<uint16>(0x0080us)
                            let inv = System.Numerics.Vector<uint16>(uint16 (255u - (fullSrc >>> 24)))
                            let sourceVec = System.Numerics.Vector.AsVectorUInt16(System.Numerics.Vector<uint32>(fullSrc))
#endif
                            coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                if dirtyEnd >= dirtyStart then
                                    // maskBounds is already clipped to the framebuffer.
                                    let px = fb.Pixels
                                    let stride = fb.W
                                    // Interior pixels repeat the same coverage, so keep its source.
                                    let mutable last = 0.0
                                    let mutable src = 0u
                                    let mutable x = dirtyStart
                                    while x <= dirtyEnd do
                                        let covered = coverage.[x]
                                        if covered >= fullCoverage then
                                            let runStart = x
                                            x <- x + 1
                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                x <- x + 1
                                            let runLen = x - runStart
                                            if fullA = 255uy then
                                                for y = row to nextRow - 1 do
                                                    Framebuffer.fill fb (y * stride + left + runStart) runLen fullSrc
                                            else
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left + runStart
#if !RBT && !FABLE_COMPILER
                                                    blendSpan (px.Slice(offset, runLen)) fullSrc low high bias inv sourceVec
#else
                                                    for k = 0 to runLen - 1 do
                                                        px.[offset + k] <- blendPx fullSrc px.[offset + k]
#endif
                                        else
                                            if covered > 0.0 then
                                                if covered <> last then
                                                    last <- covered
                                                    src <- source c covered
                                                for y = row to nextRow - 1 do
                                                    let i = y * stride + left + x
                                                    px.[i] <- blendPx src px.[i]
                                            x <- x + 1)
                | _ ->
                    match paint with
                    | LinearGradient (p0, p1, stops, spread) ->
                        let sorted = sortedStopsArray stops
                        let dx = float p1.X - float p0.X
                        let dy = float p1.Y - float p0.Y
                        let len2 = dx * dx + dy * dy
                        if len2 < 0.0001 then
                            let c = if sorted.Length = 0 then Color.black else sorted.[0].StopColor
                            coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                if dirtyEnd >= dirtyStart then
                                    let px = fb.Pixels
                                    let mutable last = 0.0
                                    let mutable src = 0u
                                    for y = row to nextRow - 1 do
                                        let offset = y * fb.W + left
                                        for x = dirtyStart to dirtyEnd do
                                            let covered = coverage.[x]
                                            if covered > 0.0 then
                                                if covered <> last then
                                                    last <- covered
                                                    src <- source c covered
                                                px.[offset + x] <- blendPx src px.[offset + x])
                        else
                            let p0x = float p0.X
                            let p0y = float p0.Y
                            if dy = 0.0 then
                                let fullCoverage = float n
#if !RBT && !FABLE_COMPILER
                                let gradScratch = linearGradScratch.Value
                                if gradScratch.Colors.Length < w then
                                    gradScratch.Colors <- Array.zeroCreate<Color> w
                                    gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                let rowColors = gradScratch.Colors
                                let rowFullSrc = gradScratch.FullSrc
                                for x = 0 to w - 1 do
                                    let c = sampleGradientStopsSorted sorted (applySpread spread (((float (left + x) - p0x) * dx) / len2))
                                    rowColors.[x] <- c
                                    rowFullSrc.[x] <- source c fullCoverage
                                coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let px = fb.Pixels
                                        let stride = fb.W
                                        let mutable x = dirtyStart
                                        while x <= dirtyEnd do
                                            let covered = coverage.[x]
                                            if covered >= fullCoverage then
                                                let runStart = x
                                                x <- x + 1
                                                while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                    x <- x + 1
                                                let runLen = x - runStart
                                                let sRun = System.Span<uint32>(rowFullSrc, runStart, runLen)
                                                for y = row to nextRow - 1 do
                                                    blendRow sRun (px.Slice(y * stride + left + runStart, runLen))
                                            else
                                                if covered > 0.0 then
                                                    let src = source rowColors.[x] covered
                                                    for y = row to nextRow - 1 do
                                                        let i = y * stride + left + x
                                                        px.[i] <- blendPx src px.[i]
                                                x <- x + 1)
#else
                                let rowColors = Array.init w (fun x ->
                                    sampleGradientStopsSorted sorted (applySpread spread (((float (left + x) - p0x) * dx) / len2)))
                                let rowFullSrc = Array.init w (fun x -> source rowColors.[x] fullCoverage)
                                coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let px = fb.Pixels
                                        for y = row to nextRow - 1 do
                                            let offset = y * fb.W + left
                                            for x = dirtyStart to dirtyEnd do
                                                let covered = coverage.[x]
                                                if covered > 0.0 then
                                                    let src =
                                                        if covered >= fullCoverage then rowFullSrc.[x]
                                                        else source rowColors.[x] covered
                                                    px.[offset + x] <- blendPx src px.[offset + x])
#endif
                            elif dx = 0.0 then
                                let fullCoverage = float n
#if !RBT && !FABLE_COMPILER
                                let low = System.Numerics.Vector<uint16>(0x00ffus)
                                let high = System.Numerics.Vector<uint16>(0xff00us)
                                let bias = System.Numerics.Vector<uint16>(0x0080us)
#endif
                                coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let px = fb.Pixels
                                        let stride = fb.W
                                        for y = row to nextRow - 1 do
                                            let offset = y * stride + left
                                            let c = sampleGradientStopsSorted sorted (applySpread spread (((float y - p0y) * dy) / len2))
                                            if c.A <> 0uy then
                                                let fullSrc = source c fullCoverage
                                                let fullA = Pixel.a fullSrc
#if !RBT && !FABLE_COMPILER
                                                let inv = System.Numerics.Vector<uint16>(uint16 (255u - (fullSrc >>> 24)))
                                                let sourceVec = System.Numerics.Vector.AsVectorUInt16(System.Numerics.Vector<uint32>(fullSrc))
#endif
                                                let mutable last = 0.0
                                                let mutable src = 0u
                                                let mutable x = dirtyStart
                                                while x <= dirtyEnd do
                                                    let covered = coverage.[x]
                                                    if covered >= fullCoverage then
                                                        let runStart = x
                                                        x <- x + 1
                                                        while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                            x <- x + 1
                                                        let runLen = x - runStart
                                                        if fullA = 255uy then
                                                            Framebuffer.fill fb (offset + runStart) runLen fullSrc
                                                        elif fullA > 0uy then
#if !RBT && !FABLE_COMPILER
                                                            blendSpan (px.Slice(offset + runStart, runLen)) fullSrc low high bias inv sourceVec
#else
                                                            for k = 0 to runLen - 1 do
                                                                px.[offset + runStart + k] <- blendPx fullSrc px.[offset + runStart + k]
#endif
                                                    else
                                                        if covered > 0.0 then
                                                            if covered <> last then
                                                                last <- covered
                                                                src <- source c covered
                                                            px.[offset + x] <- blendPx src px.[offset + x]
                                                        x <- x + 1)
                            else
#if !RBT && !FABLE_COMPILER
                                if sorted.Length = 2 then
                                    let fullCoverage = float n
                                    let a = sorted.[0]
                                    let b = sorted.[1]
                                    let o0 = a.Offset
                                    let o1 = b.Offset
                                    let dOff = o1 - o0
                                    let c0 = a.StopColor
                                    let c1 = b.StopColor
                                    let isOpaque = c0.A = 255uy && c1.A = 255uy
                                    let c0r, c0g, c0b = float c0.R, float c0.G, float c0.B
                                    let c1r, c1g, c1b = float c1.R, float c1.G, float c1.B
                                    let dR, dG, dB = c1r - c0r, c1g - c0g, c1b - c0b
                                    let a0 = if isOpaque then 1.0 else float c0.A / 255.0
                                    let a1 = if isOpaque then 1.0 else float c1.A / 255.0
                                    let pr0, pg0, pb0 = c0r * a0, c0g * a0, c0b * a0
                                    let dpr, dpg, dpb = c1r * a1 - pr0, c1g * a1 - pg0, c1b * a1 - pb0
                                    let da = a1 - a0
                                    let full0 = source c0 fullCoverage
                                    let full1 = source c1 fullCoverage
                                    let inline sample2StopColor (t: float) =
                                        if t <= o0 then c0
                                        elif t >= o1 then c1
                                        else
                                            let f = if o1 = o0 then 0.0 else (t - o0) / dOff
                                            if isOpaque then
                                                let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v + 0.5)))
                                                Color.rgba (toByte (c0r + dR * f)) (toByte (c0g + dG * f)) (toByte (c0b + dB * f)) 255uy
                                            else
                                                let pr = pr0 + dpr * f
                                                let pg = pg0 + dpg * f
                                                let pb = pb0 + dpb * f
                                                let pa = a0 + da * f
                                                if pa <= 0.0 then Color.rgba 0uy 0uy 0uy 0uy
                                                else
                                                    let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v / pa + 0.5)))
                                                    Color.rgba (toByte pr) (toByte pg) (toByte pb) (byte (max 0.0 (min 255.0 (pa * 255.0 + 0.5))))
                                    let inline sample2StopFull (t: float) =
                                        if t <= o0 then full0
                                        elif t >= o1 then full1
                                        else
                                            let c = sample2StopColor t
                                            if not glyph && isOpaque then Pixel.pack c.B c.G c.R 255uy
                                            else source c fullCoverage
                                    if isOpaque && not glyph && spread = Pad && dOff > 0.0 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated then
                                        let vP0x = Vector256.Create(p0x)
                                        let vDx = Vector256.Create(dx)
                                        let vLen2 = Vector256.Create(len2)
                                        let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                                        let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                                        let vC0r, vDR = Vector256.Create(c0r), Vector256.Create(dR)
                                        let vC0g, vDG = Vector256.Create(c0g), Vector256.Create(dG)
                                        let vC0b, vDB = Vector256.Create(c0b), Vector256.Create(dB)
                                        let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                                        let vAlpha255 = Vector128.Create(0xFF000000u).AsInt32()
                                        let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                            if dirtyEnd >= dirtyStart then
                                                let px = fb.Pixels
                                                let stride = fb.W
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left
                                                    let pyDy = (float y - p0y) * dy
                                                    let vPyDy = Vector256.Create(pyDy)
                                                    let mutable x = dirtyStart
                                                    while x <= dirtyEnd do
                                                        let covered = coverage.[x]
                                                        if covered >= fullCoverage then
                                                            let runStart = x
                                                            x <- x + 1
                                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                                x <- x + 1
                                                            let mutable pos = runStart
                                                            while pos + 4 <= x do
                                                                let xs = X86.Avx.Add(Vector256.Create(float (left + pos)), v0123)
                                                                let tRaw = X86.Avx.Divide(X86.Avx.Add(X86.Avx.Multiply(X86.Avx.Subtract(xs, vP0x), vDx), vPyDy), vLen2)
                                                                write2StopOpaquePad4 px (offset + pos) tRaw vO0 vO1 vDOff vC0r vDR vC0g vDG vC0b vDB vZero vHalf v255 vAlpha255 vFull0 vFull1 full0 full1
                                                                pos <- pos + 4
                                                            while pos < x do
                                                                px.[offset + pos] <- sample2StopFull (((float (left + pos) - p0x) * dx + pyDy) / len2)
                                                                pos <- pos + 1
                                                        else
                                                            if covered > 0.0 then
                                                                let tRaw = ((float (left + x) - p0x) * dx + pyDy) / len2
                                                                let c = sample2StopColor tRaw
                                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                            x <- x + 1)
                                    elif not isOpaque && not glyph && spread = Pad && dOff > 0.0 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated then
                                        let vP0x = Vector256.Create(p0x)
                                        let vDx = Vector256.Create(dx)
                                        let vLen2 = Vector256.Create(len2)
                                        let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                                        let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                                        let vPr0, vDpr = Vector256.Create(pr0), Vector256.Create(dpr)
                                        let vPg0, vDpg = Vector256.Create(pg0), Vector256.Create(dpg)
                                        let vPb0, vDpb = Vector256.Create(pb0), Vector256.Create(dpb)
                                        let vA0, vDa = Vector256.Create(a0), Vector256.Create(da)
                                        let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                                        let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                                        let gradScratch = linearGradScratch.Value
                                        if gradScratch.FullSrc.Length < w then
                                            gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                        let rowBuf = gradScratch.FullSrc
                                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                            if dirtyEnd >= dirtyStart then
                                                let px = fb.Pixels
                                                let stride = fb.W
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left
                                                    let pyDy = (float y - p0y) * dy
                                                    let vPyDy = Vector256.Create(pyDy)
                                                    let mutable x = dirtyStart
                                                    while x <= dirtyEnd do
                                                        let covered = coverage.[x]
                                                        if covered >= fullCoverage then
                                                            let runStart = x
                                                            x <- x + 1
                                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                                x <- x + 1
                                                            let runLen = x - runStart
                                                            let rSpan = System.Span<uint32>(rowBuf, 0, runLen)
                                                            let mutable k = 0
                                                            while k + 4 <= runLen do
                                                                let xs = X86.Avx.Add(Vector256.Create(float (left + runStart + k)), v0123)
                                                                let tRaw = X86.Avx.Divide(X86.Avx.Add(X86.Avx.Multiply(X86.Avx.Subtract(xs, vP0x), vDx), vPyDy), vLen2)
                                                                write2StopTranslucentPad4 rSpan k tRaw vO0 vO1 vDOff vPr0 vDpr vPg0 vDpg vPb0 vDpb vA0 vDa vZero vHalf v255 vFull0 vFull1 full0 full1
                                                                k <- k + 4
                                                            while k < runLen do
                                                                rSpan.[k] <- sample2StopFull (((float (left + runStart + k) - p0x) * dx + pyDy) / len2)
                                                                k <- k + 1
                                                            blendRow rSpan (px.Slice(offset + runStart, runLen))
                                                        else
                                                            if covered > 0.0 then
                                                                let tRaw = ((float (left + x) - p0x) * dx + pyDy) / len2
                                                                let c = sample2StopColor tRaw
                                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                            x <- x + 1)
                                    else
                                        let gradScratch = linearGradScratch.Value
                                        if gradScratch.FullSrc.Length < w then
                                            gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                        let rowBuf = gradScratch.FullSrc
                                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                            if dirtyEnd >= dirtyStart then
                                                let px = fb.Pixels
                                                let stride = fb.W
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left
                                                    let pyDy = (float y - p0y) * dy
                                                    let mutable x = dirtyStart
                                                    while x <= dirtyEnd do
                                                        let covered = coverage.[x]
                                                        if covered >= fullCoverage then
                                                            let runStart = x
                                                            rowBuf.[0] <- sample2StopFull (applySpread spread (((float (left + x) - p0x) * dx + pyDy) / len2))
                                                            x <- x + 1
                                                            let mutable k = 1
                                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                                rowBuf.[k] <- sample2StopFull (applySpread spread (((float (left + x) - p0x) * dx + pyDy) / len2))
                                                                x <- x + 1
                                                                k <- k + 1
                                                            blendRow (System.Span<uint32>(rowBuf, 0, k)) (px.Slice(offset + runStart, k))
                                                        else
                                                            if covered > 0.0 then
                                                                let tRaw = ((float (left + x) - p0x) * dx + pyDy) / len2
                                                                let c = sample2StopColor (applySpread spread tRaw)
                                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                            x <- x + 1)
                                else
#endif
                                coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let px = fb.Pixels
                                        for y = row to nextRow - 1 do
                                            let offset = y * fb.W + left
                                            let pyDy = (float y - p0y) * dy
                                            for x = dirtyStart to dirtyEnd do
                                                let covered = coverage.[x]
                                                if covered > 0.0 then
                                                    let tRaw = ((float (left + x) - p0x) * dx + pyDy) / len2
                                                    let c = sampleGradientStopsSorted sorted (applySpread spread tRaw)
                                                    px.[offset + x] <- blendPx (source c covered) px.[offset + x])
                    | RadialGradient (center, radius, stops, spread) ->
                        let sorted = sortedStopsArray stops
                        let r = float radius
                        if r < 0.0001 then
                            let c = if sorted.Length = 0 then Color.black else sorted.[0].StopColor
                            coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                if dirtyEnd >= dirtyStart then
                                    let px = fb.Pixels
                                    let mutable last = 0.0
                                    let mutable src = 0u
                                    for y = row to nextRow - 1 do
                                        let offset = y * fb.W + left
                                        for x = dirtyStart to dirtyEnd do
                                            let covered = coverage.[x]
                                            if covered > 0.0 then
                                                if covered <> last then
                                                    last <- covered
                                                    src <- source c covered
                                                px.[offset + x] <- blendPx src px.[offset + x])
                        else
                            let cx = float center.X
                            let cy = float center.Y
#if !RBT && !FABLE_COMPILER
                            if sorted.Length = 2 then
                                let fullCoverage = float n
                                let a = sorted.[0]
                                let b = sorted.[1]
                                let o0 = a.Offset
                                let o1 = b.Offset
                                let dOff = o1 - o0
                                let c0 = a.StopColor
                                let c1 = b.StopColor
                                let isOpaque = c0.A = 255uy && c1.A = 255uy
                                let c0r, c0g, c0b = float c0.R, float c0.G, float c0.B
                                let c1r, c1g, c1b = float c1.R, float c1.G, float c1.B
                                let dR, dG, dB = c1r - c0r, c1g - c0g, c1b - c0b
                                let a0 = if isOpaque then 1.0 else float c0.A / 255.0
                                let a1 = if isOpaque then 1.0 else float c1.A / 255.0
                                let pr0, pg0, pb0 = c0r * a0, c0g * a0, c0b * a0
                                let dpr, dpg, dpb = c1r * a1 - pr0, c1g * a1 - pg0, c1b * a1 - pb0
                                let da = a1 - a0
                                let full0 = source c0 fullCoverage
                                let full1 = source c1 fullCoverage
                                let inline sample2StopColor (t: float) =
                                    if t <= o0 then c0
                                    elif t >= o1 then c1
                                    else
                                        let f = if o1 = o0 then 0.0 else (t - o0) / dOff
                                        if isOpaque then
                                            let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v + 0.5)))
                                            Color.rgba (toByte (c0r + dR * f)) (toByte (c0g + dG * f)) (toByte (c0b + dB * f)) 255uy
                                        else
                                            let pr = pr0 + dpr * f
                                            let pg = pg0 + dpg * f
                                            let pb = pb0 + dpb * f
                                            let pa = a0 + da * f
                                            if pa <= 0.0 then Color.rgba 0uy 0uy 0uy 0uy
                                            else
                                                let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v / pa + 0.5)))
                                                Color.rgba (toByte pr) (toByte pg) (toByte pb) (byte (max 0.0 (min 255.0 (pa * 255.0 + 0.5))))
                                let inline sample2StopFull (t: float) =
                                    if t <= o0 then full0
                                    elif t >= o1 then full1
                                    else
                                        let c = sample2StopColor t
                                        if not glyph && isOpaque then Pixel.pack c.B c.G c.R 255uy
                                        else source c fullCoverage
                                if isOpaque && not glyph && spread = Pad && dOff > 0.0 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated then
                                    let vCx = Vector256.Create(cx)
                                    let vR = Vector256.Create(r)
                                    let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                                    let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                                    let vC0r, vDR = Vector256.Create(c0r), Vector256.Create(dR)
                                    let vC0g, vDG = Vector256.Create(c0g), Vector256.Create(dG)
                                    let vC0b, vDB = Vector256.Create(c0b), Vector256.Create(dB)
                                    let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                                    let vAlpha255 = Vector128.Create(0xFF000000u).AsInt32()
                                    let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                                    coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                        if dirtyEnd >= dirtyStart then
                                            let px = fb.Pixels
                                            let stride = fb.W
                                            for y = row to nextRow - 1 do
                                                let offset = y * stride + left
                                                let dy = float y - cy
                                                let dy2 = dy * dy
                                                let vDy2 = Vector256.Create(dy2)
                                                let mutable x = dirtyStart
                                                while x <= dirtyEnd do
                                                    let covered = coverage.[x]
                                                    if covered >= fullCoverage then
                                                        let runStart = x
                                                        x <- x + 1
                                                        while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                            x <- x + 1
                                                        let mutable pos = runStart
                                                        while pos + 4 <= x do
                                                            let dxV = X86.Avx.Subtract(X86.Avx.Add(Vector256.Create(float (left + pos)), v0123), vCx)
                                                            let tRaw = X86.Avx.Divide(X86.Avx.Sqrt(X86.Avx.Add(X86.Avx.Multiply(dxV, dxV), vDy2)), vR)
                                                            write2StopOpaquePad4 px (offset + pos) tRaw vO0 vO1 vDOff vC0r vDR vC0g vDG vC0b vDB vZero vHalf v255 vAlpha255 vFull0 vFull1 full0 full1
                                                            pos <- pos + 4
                                                        while pos < x do
                                                            let dx = float (left + pos) - cx
                                                            px.[offset + pos] <- sample2StopFull (sqrt (dx * dx + dy2) / r)
                                                            pos <- pos + 1
                                                    else
                                                        if covered > 0.0 then
                                                            let dx = float (left + x) - cx
                                                            let tRaw = sqrt (dx * dx + dy2) / r
                                                            let c = sample2StopColor tRaw
                                                            px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                        x <- x + 1)
                                elif not isOpaque && not glyph && spread = Pad && dOff > 0.0 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated then
                                    let vCx = Vector256.Create(cx)
                                    let vR = Vector256.Create(r)
                                    let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                                    let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                                    let vPr0, vDpr = Vector256.Create(pr0), Vector256.Create(dpr)
                                    let vPg0, vDpg = Vector256.Create(pg0), Vector256.Create(dpg)
                                    let vPb0, vDpb = Vector256.Create(pb0), Vector256.Create(dpb)
                                    let vA0, vDa = Vector256.Create(a0), Vector256.Create(da)
                                    let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                                    let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                                    let gradScratch = linearGradScratch.Value
                                    if gradScratch.FullSrc.Length < w then
                                        gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                    let rowBuf = gradScratch.FullSrc
                                    coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                        if dirtyEnd >= dirtyStart then
                                            let px = fb.Pixels
                                            let stride = fb.W
                                            for y = row to nextRow - 1 do
                                                let offset = y * stride + left
                                                let dy = float y - cy
                                                let dy2 = dy * dy
                                                let vDy2 = Vector256.Create(dy2)
                                                let mutable x = dirtyStart
                                                while x <= dirtyEnd do
                                                    let covered = coverage.[x]
                                                    if covered >= fullCoverage then
                                                        let runStart = x
                                                        x <- x + 1
                                                        while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                            x <- x + 1
                                                        let runLen = x - runStart
                                                        let rSpan = System.Span<uint32>(rowBuf, 0, runLen)
                                                        let mutable k = 0
                                                        while k + 4 <= runLen do
                                                            let dxV = X86.Avx.Subtract(X86.Avx.Add(Vector256.Create(float (left + runStart + k)), v0123), vCx)
                                                            let tRaw = X86.Avx.Divide(X86.Avx.Sqrt(X86.Avx.Add(X86.Avx.Multiply(dxV, dxV), vDy2)), vR)
                                                            write2StopTranslucentPad4 rSpan k tRaw vO0 vO1 vDOff vPr0 vDpr vPg0 vDpg vPb0 vDpb vA0 vDa vZero vHalf v255 vFull0 vFull1 full0 full1
                                                            k <- k + 4
                                                        while k < runLen do
                                                            let dx = float (left + runStart + k) - cx
                                                            rSpan.[k] <- sample2StopFull (sqrt (dx * dx + dy2) / r)
                                                            k <- k + 1
                                                        blendRow rSpan (px.Slice(offset + runStart, runLen))
                                                    else
                                                        if covered > 0.0 then
                                                            let dx = float (left + x) - cx
                                                            let tRaw = sqrt (dx * dx + dy2) / r
                                                            let c = sample2StopColor tRaw
                                                            px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                        x <- x + 1)
                                else
                                    let gradScratch = linearGradScratch.Value
                                    if gradScratch.FullSrc.Length < w then
                                        gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                    let rowBuf = gradScratch.FullSrc
                                    coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                        if dirtyEnd >= dirtyStart then
                                            let px = fb.Pixels
                                            let stride = fb.W
                                            for y = row to nextRow - 1 do
                                                let offset = y * stride + left
                                                let dy = float y - cy
                                                let dy2 = dy * dy
                                                let mutable x = dirtyStart
                                                while x <= dirtyEnd do
                                                    let covered = coverage.[x]
                                                    if covered >= fullCoverage then
                                                        let runStart = x
                                                        let dx0 = float (left + x) - cx
                                                        rowBuf.[0] <- sample2StopFull (applySpread spread (sqrt (dx0 * dx0 + dy2) / r))
                                                        x <- x + 1
                                                        let mutable k = 1
                                                        while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                            let dx = float (left + x) - cx
                                                            rowBuf.[k] <- sample2StopFull (applySpread spread (sqrt (dx * dx + dy2) / r))
                                                            x <- x + 1
                                                            k <- k + 1
                                                        blendRow (System.Span<uint32>(rowBuf, 0, k)) (px.Slice(offset + runStart, k))
                                                    else
                                                        if covered > 0.0 then
                                                            let dx = float (left + x) - cx
                                                            let tRaw = sqrt (dx * dx + dy2) / r
                                                            let c = sample2StopColor (applySpread spread tRaw)
                                                            px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                        x <- x + 1)
                            else
#endif
                            coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                if dirtyEnd >= dirtyStart then
                                    let px = fb.Pixels
                                    for y = row to nextRow - 1 do
                                        let offset = y * fb.W + left
                                        let dy = float y - cy
                                        for x = dirtyStart to dirtyEnd do
                                            let covered = coverage.[x]
                                            if covered > 0.0 then
                                                let dx = float (left + x) - cx
                                                let tRaw = sqrt (dx * dx + dy * dy) / r
                                                let c = sampleGradientStopsSorted sorted (applySpread spread tRaw)
                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x])
                    | ConicGradient (center, angle, stops, spread) ->
                        let sorted = sortedStopsArray stops
                        let cx = float center.X
                        let cy = float center.Y
                        let pi2 = 2.0 * System.Math.PI
                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                            if dirtyEnd >= dirtyStart then
                                let px = fb.Pixels
                                for y = row to nextRow - 1 do
                                    let offset = y * fb.W + left
                                    let dy = float y - cy
                                    for x = dirtyStart to dirtyEnd do
                                        let covered = coverage.[x]
                                        if covered > 0.0 then
                                            let dx = float (left + x) - cx
                                            let mutable tRaw = (atan2 dy dx - angle) / pi2
                                            tRaw <- tRaw - floor tRaw
                                            let c = sampleGradientStopsSorted sorted (applySpread spread tRaw)
                                            px.[offset + x] <- blendPx (source c covered) px.[offset + x])
                    | FocalRadialGradient (center, radius, focus, stops, spread) ->
                        let r = float radius
                        if r < 0.0001 then
                            let c =
                                match stops with
                                | [] -> Color.black
                                | s :: _ -> s.StopColor
                            coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                if dirtyEnd >= dirtyStart then
                                    let px = fb.Pixels
                                    let mutable last = 0.0
                                    let mutable src = 0u
                                    for y = row to nextRow - 1 do
                                        let offset = y * fb.W + left
                                        for x = dirtyStart to dirtyEnd do
                                            let covered = coverage.[x]
                                            if covered > 0.0 then
                                                if covered <> last then
                                                    last <- covered
                                                    src <- source c covered
                                                px.[offset + x] <- blendPx src px.[offset + x])
                        else
                            let sorted = sortedStopsArray stops
                            let focusX = float focus.X
                            let focusY = float focus.Y
                            let fx = focusX - float center.X
                            let fy = focusY - float center.Y
                            if fx = 0.0 && fy = 0.0 then
#if !RBT && !FABLE_COMPILER
                                if sorted.Length = 2 then
                                    let fullCoverage = float n
                                    let a = sorted.[0]
                                    let b = sorted.[1]
                                    let o0 = a.Offset
                                    let o1 = b.Offset
                                    let dOff = o1 - o0
                                    let c0 = a.StopColor
                                    let c1 = b.StopColor
                                    let isOpaque = c0.A = 255uy && c1.A = 255uy
                                    let c0r, c0g, c0b = float c0.R, float c0.G, float c0.B
                                    let c1r, c1g, c1b = float c1.R, float c1.G, float c1.B
                                    let dR, dG, dB = c1r - c0r, c1g - c0g, c1b - c0b
                                    let a0 = if isOpaque then 1.0 else float c0.A / 255.0
                                    let a1 = if isOpaque then 1.0 else float c1.A / 255.0
                                    let pr0, pg0, pb0 = c0r * a0, c0g * a0, c0b * a0
                                    let dpr, dpg, dpb = c1r * a1 - pr0, c1g * a1 - pg0, c1b * a1 - pb0
                                    let da = a1 - a0
                                    let full0 = source c0 fullCoverage
                                    let full1 = source c1 fullCoverage
                                    let inline sample2StopColor (t: float) =
                                        if t <= o0 then c0
                                        elif t >= o1 then c1
                                        else
                                            let f = if o1 = o0 then 0.0 else (t - o0) / dOff
                                            if isOpaque then
                                                let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v + 0.5)))
                                                Color.rgba (toByte (c0r + dR * f)) (toByte (c0g + dG * f)) (toByte (c0b + dB * f)) 255uy
                                            else
                                                let pr = pr0 + dpr * f
                                                let pg = pg0 + dpg * f
                                                let pb = pb0 + dpb * f
                                                let pa = a0 + da * f
                                                if pa <= 0.0 then Color.rgba 0uy 0uy 0uy 0uy
                                                else
                                                    let inline toByte (v: float) = byte (max 0.0 (min 255.0 (v / pa + 0.5)))
                                                    Color.rgba (toByte pr) (toByte pg) (toByte pb) (byte (max 0.0 (min 255.0 (pa * 255.0 + 0.5))))
                                    let inline sample2StopFull (t: float) =
                                        if t <= o0 then full0
                                        elif t >= o1 then full1
                                        else
                                            let c = sample2StopColor t
                                            if not glyph && isOpaque then Pixel.pack c.B c.G c.R 255uy
                                            else source c fullCoverage
                                    if isOpaque && not glyph && spread = Pad && dOff > 0.0 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated then
                                        let vCx = Vector256.Create(focusX)
                                        let vR = Vector256.Create(r)
                                        let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                                        let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                                        let vC0r, vDR = Vector256.Create(c0r), Vector256.Create(dR)
                                        let vC0g, vDG = Vector256.Create(c0g), Vector256.Create(dG)
                                        let vC0b, vDB = Vector256.Create(c0b), Vector256.Create(dB)
                                        let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                                        let vAlpha255 = Vector128.Create(0xFF000000u).AsInt32()
                                        let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                            if dirtyEnd >= dirtyStart then
                                                let px = fb.Pixels
                                                let stride = fb.W
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left
                                                    let dy = float y - focusY
                                                    let dy2 = dy * dy
                                                    let vDy2 = Vector256.Create(dy2)
                                                    let mutable x = dirtyStart
                                                    while x <= dirtyEnd do
                                                        let covered = coverage.[x]
                                                        if covered >= fullCoverage then
                                                            let runStart = x
                                                            x <- x + 1
                                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                                x <- x + 1
                                                            let mutable pos = runStart
                                                            while pos + 4 <= x do
                                                                let dxV = X86.Avx.Subtract(X86.Avx.Add(Vector256.Create(float (left + pos)), v0123), vCx)
                                                                let tRaw = X86.Avx.Divide(X86.Avx.Sqrt(X86.Avx.Add(X86.Avx.Multiply(dxV, dxV), vDy2)), vR)
                                                                write2StopOpaquePad4 px (offset + pos) tRaw vO0 vO1 vDOff vC0r vDR vC0g vDG vC0b vDB vZero vHalf v255 vAlpha255 vFull0 vFull1 full0 full1
                                                                pos <- pos + 4
                                                            while pos < x do
                                                                let dx = float (left + pos) - focusX
                                                                px.[offset + pos] <- sample2StopFull (sqrt (dx * dx + dy2) / r)
                                                                pos <- pos + 1
                                                        else
                                                            if covered > 0.0 then
                                                                let dx = float (left + x) - focusX
                                                                let tRaw = sqrt (dx * dx + dy2) / r
                                                                let c = sample2StopColor tRaw
                                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                            x <- x + 1)
                                    elif not isOpaque && not glyph && spread = Pad && dOff > 0.0 && X86.Avx.IsSupported && Vector256.IsHardwareAccelerated then
                                        let vCx = Vector256.Create(focusX)
                                        let vR = Vector256.Create(r)
                                        let v0123 = Vector256.Create(0.0, 1.0, 2.0, 3.0)
                                        let vO0, vO1, vDOff = Vector256.Create(o0), Vector256.Create(o1), Vector256.Create(dOff)
                                        let vPr0, vDpr = Vector256.Create(pr0), Vector256.Create(dpr)
                                        let vPg0, vDpg = Vector256.Create(pg0), Vector256.Create(dpg)
                                        let vPb0, vDpb = Vector256.Create(pb0), Vector256.Create(dpb)
                                        let vA0, vDa = Vector256.Create(a0), Vector256.Create(da)
                                        let vZero, vHalf, v255 = Vector256<double>.Zero, Vector256.Create(0.5), Vector256.Create(255.0)
                                        let vFull0, vFull1 = Vector128.Create(full0), Vector128.Create(full1)
                                        let gradScratch = linearGradScratch.Value
                                        if gradScratch.FullSrc.Length < w then
                                            gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                        let rowBuf = gradScratch.FullSrc
                                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                            if dirtyEnd >= dirtyStart then
                                                let px = fb.Pixels
                                                let stride = fb.W
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left
                                                    let dy = float y - focusY
                                                    let dy2 = dy * dy
                                                    let vDy2 = Vector256.Create(dy2)
                                                    let mutable x = dirtyStart
                                                    while x <= dirtyEnd do
                                                        let covered = coverage.[x]
                                                        if covered >= fullCoverage then
                                                            let runStart = x
                                                            x <- x + 1
                                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                                x <- x + 1
                                                            let runLen = x - runStart
                                                            let rSpan = System.Span<uint32>(rowBuf, 0, runLen)
                                                            let mutable k = 0
                                                            while k + 4 <= runLen do
                                                                let dxV = X86.Avx.Subtract(X86.Avx.Add(Vector256.Create(float (left + runStart + k)), v0123), vCx)
                                                                let tRaw = X86.Avx.Divide(X86.Avx.Sqrt(X86.Avx.Add(X86.Avx.Multiply(dxV, dxV), vDy2)), vR)
                                                                write2StopTranslucentPad4 rSpan k tRaw vO0 vO1 vDOff vPr0 vDpr vPg0 vDpg vPb0 vDpb vA0 vDa vZero vHalf v255 vFull0 vFull1 full0 full1
                                                                k <- k + 4
                                                            while k < runLen do
                                                                let dx = float (left + runStart + k) - focusX
                                                                rSpan.[k] <- sample2StopFull (sqrt (dx * dx + dy2) / r)
                                                                k <- k + 1
                                                            blendRow rSpan (px.Slice(offset + runStart, runLen))
                                                        else
                                                            if covered > 0.0 then
                                                                let dx = float (left + x) - focusX
                                                                let tRaw = sqrt (dx * dx + dy2) / r
                                                                let c = sample2StopColor tRaw
                                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                            x <- x + 1)
                                    else
                                        let gradScratch = linearGradScratch.Value
                                        if gradScratch.FullSrc.Length < w then
                                            gradScratch.FullSrc <- Array.zeroCreate<uint32> w
                                        let rowBuf = gradScratch.FullSrc
                                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                            if dirtyEnd >= dirtyStart then
                                                let px = fb.Pixels
                                                let stride = fb.W
                                                for y = row to nextRow - 1 do
                                                    let offset = y * stride + left
                                                    let dy = float y - focusY
                                                    let dy2 = dy * dy
                                                    let mutable x = dirtyStart
                                                    while x <= dirtyEnd do
                                                        let covered = coverage.[x]
                                                        if covered >= fullCoverage then
                                                            let runStart = x
                                                            let dx0 = float (left + x) - focusX
                                                            rowBuf.[0] <- sample2StopFull (applySpread spread (sqrt (dx0 * dx0 + dy2) / r))
                                                            x <- x + 1
                                                            let mutable k = 1
                                                            while x <= dirtyEnd && coverage.[x] >= fullCoverage do
                                                                let dx = float (left + x) - focusX
                                                                rowBuf.[k] <- sample2StopFull (applySpread spread (sqrt (dx * dx + dy2) / r))
                                                                x <- x + 1
                                                                k <- k + 1
                                                            blendRow (System.Span<uint32>(rowBuf, 0, k)) (px.Slice(offset + runStart, k))
                                                        else
                                                            if covered > 0.0 then
                                                                let dx = float (left + x) - focusX
                                                                let tRaw = sqrt (dx * dx + dy2) / r
                                                                let c = sample2StopColor (applySpread spread tRaw)
                                                                px.[offset + x] <- blendPx (source c covered) px.[offset + x]
                                                            x <- x + 1)
                                else
#endif
                                coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let px = fb.Pixels
                                        for y = row to nextRow - 1 do
                                            let offset = y * fb.W + left
                                            let dy = float y - focusY
                                            let dy2 = dy * dy
                                            for x = dirtyStart to dirtyEnd do
                                                let covered = coverage.[x]
                                                if covered > 0.0 then
                                                    let dx = float (left + x) - focusX
                                                    let tRaw = sqrt (dx * dx + dy2) / r
                                                    let c = sampleGradientStopsSorted sorted (applySpread spread tRaw)
                                                    px.[offset + x] <- blendPx (source c covered) px.[offset + x])
                            else
                                let cQuad = fx * fx + fy * fy - r * r
                                coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let px = fb.Pixels
                                        for y = row to nextRow - 1 do
                                            let offset = y * fb.W + left
                                            let dy = float y - focusY
                                            let dy2 = dy * dy
                                            let dyFy = dy * fy
                                            for x = dirtyStart to dirtyEnd do
                                                let covered = coverage.[x]
                                                if covered > 0.0 then
                                                    let dx = float (left + x) - focusX
                                                    let a = dx * dx + dy2
                                                    let b = 2.0 * (dx * fx + dyFy)
                                                    let disc = b * b - 4.0 * a * cQuad
                                                    let tRaw =
                                                        if disc < 0.0 || a < 1e-10 then
                                                            sqrt a / r
                                                        else
                                                            let sq = sqrt disc
                                                            let t1 = (-b + sq) / (2.0 * a)
                                                            let t2 = (-b - sq) / (2.0 * a)
                                                            let t = if t1 > 0.0 then t1 else t2
                                                            if t > 0.0 then 1.0 / t else 0.0
                                                    let c = sampleGradientStopsSorted sorted (applySpread spread tRaw)
                                                    px.[offset + x] <- blendPx (source c covered) px.[offset + x])
                    | _ ->
                        coverageRunsXY left top w (top + h - 1) xy offsets contourCount n fillRule (fun row nextRow coverage dirtyStart dirtyEnd ->
                            if dirtyEnd >= dirtyStart then
                                for y = row to nextRow - 1 do
                                    for x = dirtyStart to dirtyEnd do
                                        if coverage.[x] > 0.0 then
                                            let c = samplePaintAt paint (left + x) y
                                            putPx fb (left + x) y (source c coverage.[x]))

    let private scanlinePaintAA glyph (fb: Framebuffer) (contours: (float * float) list list) paint samples fillRule =
        match paint with
        | NoPaint -> ()
        | _ ->
#if !RBT && !FABLE_COMPILER
            let s, pooled = acquireFlatPathScratch ()
            try
                let mutable ci = 0
                let mutable pi = 0
                for contour in contours do
                    let startPt = pi
                    let mutable cur = contour
                    while not cur.IsEmpty do
                        let x, y = cur.Head
                        flatAddXY s x y
                        pi <- pi + 1
                        cur <- cur.Tail
                    flatPushContour s startPt false
                    ci <- s.ContourCount
                if ci > 0 then
                    scanlinePaintAAXY glyph fb s.XY s.Offsets ci paint samples fillRule
            finally
                releaseFlatPathScratch s pooled
#else
            let cCount = contours.Length
            let offsets = Array.zeroCreate<int> (cCount + 1)
            let mutable pCount = 0
            for contour in contours do
                pCount <- pCount + contour.Length
            let xy = Array.zeroCreate<float> (pCount * 2)
            let mutable ci = 0
            let mutable pi = 0
            for contour in contours do
                offsets.[ci] <- pi
                ci <- ci + 1
                for x, y in contour do
                    xy.[pi * 2] <- x
                    xy.[pi * 2 + 1] <- y
                    pi <- pi + 1
            offsets.[ci] <- pi
            if ci > 0 then
                scanlinePaintAAXY glyph fb xy offsets ci paint samples fillRule
#endif

    let scanlineFillAA fb contours c samples fillRule =
        scanlinePaintAA false fb contours (Solid c) samples fillRule

    let scanlineFillPaintAA fb contours paint samples fillRule =
        scanlinePaintAA false fb contours paint samples fillRule

    let internal fillGlyphAA fb contours paint samples =
        scanlinePaintAA true fb contours paint samples NonZero

    let private scanlineFillPaintXY (fb: Framebuffer) (xy: float[]) (offsets: int[]) (contourCount: int) (paint: Paint) (fillRule: FillRule) =
        match paint with
        | NoPaint -> ()
        | Solid c when c.A > 0uy ->
            let src = Pixel.fromColorPremul c
            let mutable minY = fb.H
            let mutable maxY = 0
            for ci = 0 to contourCount - 1 do
                let pStart = offsets.[ci]
                let pEnd = offsets.[ci + 1]
                for pi = pStart to pEnd - 1 do
                    let iy = int xy.[pi * 2 + 1]
                    if iy < minY then minY <- iy
                    if iy > maxY then maxY <- iy
            let hits = ResizeArray<struct (float * int)>()
            for row = max 0 minY to min (fb.H - 1) maxY do
                hits.Clear()
                let scanY = float row + 0.5
                for ci = 0 to contourCount - 1 do
                    let pStart = offsets.[ci]
                    let pEnd = offsets.[ci + 1]
                    let mutable pi = pStart
                    while pi + 1 < pEnd do
                        let x0 = xy.[pi * 2]
                        let y0 = xy.[pi * 2 + 1]
                        let x1 = xy.[(pi + 1) * 2]
                        let y1 = xy.[(pi + 1) * 2 + 1]
                        if (y0 <= scanY && y1 > scanY) || (y1 <= scanY && y0 > scanY) then
                            let t = (scanY - y0) / (y1 - y0)
                            hits.Add(struct (x0 + t * (x1 - x0), if y0 < y1 then 1 else -1))
                        pi <- pi + 1
                sortMaskHits hits
                let mutable winding = 0
                let mutable start = 0.0
                let rowOff = row * fb.W
                for i = 0 to hits.Count - 1 do
                    let struct (x, dir) = hits.[i]
                    if winding = 0 then start <- x
                    winding <- if fillRule = EvenOdd then 1 - winding else winding + dir
                    if winding = 0 then
                        let left = max 0 (int (ceil start))
                        let right = min (fb.W - 1) (int (floor x))
                        if left <= right then
                            if c.A = 255uy then Framebuffer.fill fb (rowOff + left) (right - left + 1) src
                            else
                                let px = fb.Pixels
                                for k = rowOff + left to rowOff + right do
                                    px.[k] <- blendPx src px.[k]
        | Solid _ -> ()
        | _ ->
            let contours =
                [ for ci = 0 to contourCount - 1 do
                    let pStart = offsets.[ci]
                    let pEnd = offsets.[ci + 1]
                    yield [ for pi = pStart to pEnd - 1 do yield (xy.[pi * 2], xy.[pi * 2 + 1]) ] ]
            scanlineFillPaint fb contours paint fillRule

    let private scanlineFillPaintAAXY (fb: Framebuffer) (xy: float[]) (offsets: int[]) (contourCount: int) (paint: Paint) (samples: int) (fillRule: FillRule) =
        scanlinePaintAAXY false fb xy offsets contourCount paint samples fillRule

    // ── Glyph bitmap cache ──

    [<Struct>]
    type GlyphBitmapKey =
        { FontHash: int; GlyphId: int; Ppem: int
          SubX: int; SubY: int; AaSamples: int }

    type GlyphBitmap =
        { Alpha: byte[]; W: int; H: int
          BearingX: int; BearingY: int; ByteSize: int }

    let private fromTextBitmapGlyph (bmp: Text.BitmapGlyph) : GlyphBitmap =
        { Alpha = bmp.Alpha
          W = bmp.W
          H = bmp.H
          BearingX = bmp.BearingX
          BearingY = bmp.BearingY
          ByteSize = bmp.ByteSize }

    let isPureTranslation (m: Matrix3x2) =
        m.M11 = 1.0 && m.M12 = 0.0 && m.M21 = 0.0 && m.M22 = 1.0

#if RBT
    // Bitmap faces have integral grid positions, independent of the AA setting.
    // A direct-mapped cache bounds memory and makes replacement constant-time.
    [<RcAttrs.PerProc>]
    let mutable private glyphCache : (GlyphBitmapKey * GlyphBitmap) option[] option = None

    let clearGlyphBitmapCache () = glyphCache <- None

    /// Scratch pixels and scaled glyphs are local to the current compositor.
    /// Drop them before copying the process heap; both caches repopulate on use.
    let withoutDesktop (spawn: unit -> 'T) =
        fbPool <- []
        clearGlyphBitmapCache ()
        spawn ()

    let rasterizeGlyphBitmap (font: Text.FontData) glyphId ppem (_subX: int) (_subY: int) (_aaSamples: int) =
        Text.tryGlyphBitmap font glyphId ppem |> Option.map fromTextBitmapGlyph

    let getCachedGlyphBitmap (font: Text.FontData) glyphId ppem subX subY aaSamples =
        let glyphSlots =
            match glyphCache with
            | Some slots -> slots
            | None ->
                let slots = Array.create 512 None
                glyphCache <- Some slots
                slots
        let fontId = Text.fontId font
        let slot = (fontId * 31 + ppem * 127 + glyphId) &&& (glyphSlots.Length - 1)
        match glyphSlots.[slot] with
        | Some (key, bmp) when key.FontHash = fontId && key.GlyphId = glyphId && key.Ppem = ppem -> Some bmp
        | _ ->
            match rasterizeGlyphBitmap font glyphId ppem subX subY aaSamples with
            | None -> None
            | Some bmp ->
                let key = { FontHash = fontId; GlyphId = glyphId; Ppem = ppem; SubX = 0; SubY = 0; AaSamples = 0 }
                glyphSlots.[slot] <- Some (key, bmp)
                Some bmp
#else
    // None records a glyph without ink, such as a space.
    let private glyphBitmapCache = Dictionary<GlyphBitmapKey, GlyphBitmap option>()
    [<Literal>]
    let private GlyphL1Size = 4096
    [<Literal>]
    let private GlyphL1Mask = 4095

    [<Struct>]
    type private GlyphL1Entry =
        { Key: GlyphBitmapKey
          Bmp: GlyphBitmap
          Valid: bool }

    type private GlyphL1Cache =
        { mutable Gen: int
          Slots: GlyphL1Entry[] }

    let mutable private glyphCacheGen = 0
    let private glyphL1Cache =
        new System.Threading.ThreadLocal<GlyphL1Cache>(fun () ->
            { Gen = -1; Slots = Array.zeroCreate<GlyphL1Entry> GlyphL1Size })

    let inline private glyphL1Slot (key: GlyphBitmapKey) =
        let mutable h =
            uint32 key.FontHash * 0x9E3779B1u
            ^^^ (uint32 key.Ppem * 0x85EBCA77u)
            ^^^ (uint32 key.GlyphId * 0xC2B2AE3Du)
            ^^^ (uint32 (key.SubX ||| (key.SubY <<< 2) ||| (key.AaSamples <<< 4)) * 0x27D4EB2Fu)
        h <- (h ^^^ (h >>> 16)) * 0x85EBCA6Bu
        h <- (h ^^^ (h >>> 13)) * 0xC2B2AE35u
        int ((h ^^^ (h >>> 16)) &&& uint32 GlyphL1Mask)

    let inline private getGlyphL1 () =
        let l1 = glyphL1Cache.Value
        let gen = System.Threading.Volatile.Read(&glyphCacheGen)
        if l1.Gen <> gen then
            System.Array.Clear(l1.Slots, 0, GlyphL1Size)
            l1.Gen <- gen
        l1
    // The outline path adds the run origin before the matrix translation.
    // Keep both, not just their sum or fractional part, for bit-exact replay.
    [<Struct>]
    type private FractionalGlyphKey =
        { FontId: int; Glyph: int; Size: float; Samples: int
          X: float; Y: float; DX: float; DY: float; Width: int; Height: int }

    let private fractionalGlyphs = Dictionary<FractionalGlyphKey, GlyphBitmap>()
    let private fractionalOrder = Queue<FractionalGlyphKey>()
    // Charge the dictionary and queue keys, bitmap and array header too.
    let private fractionalCost (bmp: GlyphBitmap) = 256 + bmp.ByteSize
    let mutable private fractionalBytes = 0

    let private clearFractionalGlyphs () =
        fractionalGlyphs.Clear()
        fractionalOrder.Clear()
        fractionalBytes <- 0

    let mutable private glyphCacheTotalBytes = 0
    let private glyphCacheBudget = 4 * 1024 * 1024 // 4 MB
    // Guards the cache dict + byte counter: rendering can happen on more than one
    // thread (event loop + test-control/screenshot), and a bare Dictionary
    // corrupts under concurrent read+insert.
    let private glyphCacheLock = obj ()

    // Offset the flattened outline in device pixels before sampling. The total
    // winding identifies the outside even for reflected glyphs and CFF fonts;
    // oppositely wound counters therefore contract instead of expanding.
    let internal expandGlyph strength (contours: (float * float) list list) =
        if strength = 0.0 then contours
        else
            let mutable area = 0.0
            for contour in contours do
                let mutable points = contour
                while not points.IsEmpty && not points.Tail.IsEmpty do
                    let x, y = points.Head
                    points <- points.Tail
                    let u, v = points.Head
                    area <- area + x * v - y * u
            let offset = strength * float (sign area)
            let normal (x, y) (u, v) =
                let dx, dy = u - x, v - y
                let length = sqrt (dx * dx + dy * dy)
                struct (dy / length, -dx / length)
            let points = ResizeArray<float * float>()
            let same (x: float, y: float) (u, v) = x = u && y = v
            let expand contour =
                points.Clear()
                for p in contour do
                    if points.Count = 0 || not (same points.[points.Count - 1] p) then points.Add p
                if points.Count > 1 && same points.[0] points.[points.Count - 1] then
                    points.RemoveAt(points.Count - 1)
                if points.Count < 3 then contour
                else
                    let first = points.[0]
                    let mutable prev = normal points.[points.Count - 1] first
                    for i = 0 to points.Count - 1 do
                        let x, y = points.[i]
                        let next = if i + 1 < points.Count then points.[i + 1] else first
                        let struct (ax, ay) = prev
                        let struct (bx, by) as n = normal (x, y) next
                        // Intersect adjacent offset edges, limiting sharp joins to 2x.
                        let k = offset / max 0.5 (1.0 + ax * bx + ay * by)
                        points.[i] <- (x + 0.075 * (ax + bx) * k, y + 0.05 * (ay + by) * k)
                        prev <- n
                    let mutable result = [points.[0]]
                    for i = points.Count - 1 downto 0 do
                        result <- points.[i] :: result
                    result
            List.map expand contours

    // Half strength adds 0.075 px across a stem and 0.05 px across a bar.
    let internal darkenGlyph ppem contours =
        if ppem < 6.0 || ppem >= 24.0 then contours
        else expandGlyph (0.5 * min 1.0 ((24.0 - ppem) / 10.0)) contours

    let private trimGlyphBitmap (alpha: byte[]) (w: int) (h: int) (bx: int) (by: int) : GlyphBitmap option =
        if w <= 0 || h <= 0 then None
        else
            let mutable top = 0
            let mutable found = false
            while top < h && not found do
                let row = top * w
                let mutable x = 0
                while x < w && alpha.[row + x] = 0uy do x <- x + 1
                if x < w then found <- true else top <- top + 1
            if not found then None
            else
                let mutable bot = h - 1
                found <- false
                while bot > top && not found do
                    let row = bot * w
                    let mutable x = 0
                    while x < w && alpha.[row + x] = 0uy do x <- x + 1
                    if x < w then found <- true else bot <- bot - 1
                let mutable left = 0
                found <- false
                while left < w && not found do
                    let mutable y = top
                    while y <= bot && alpha.[y * w + left] = 0uy do y <- y + 1
                    if y <= bot then found <- true else left <- left + 1
                let mutable right = w - 1
                found <- false
                while right > left && not found do
                    let mutable y = top
                    while y <= bot && alpha.[y * w + right] = 0uy do y <- y + 1
                    if y <= bot then found <- true else right <- right - 1
                let tw = right - left + 1
                let th = bot - top + 1
                if tw = w && th = h then
                    Some { Alpha = alpha; W = w; H = h; BearingX = bx; BearingY = by; ByteSize = alpha.Length }
                else
                    let trimmed = Array.zeroCreate<byte> (tw * th)
                    for y = 0 to th - 1 do
                        Array.blit alpha ((top + y) * w + left) trimmed (y * tw) tw
                    Some { Alpha = trimmed; W = tw; H = th; BearingX = bx + left; BearingY = by + top; ByteSize = trimmed.Length }

    let private rasterizeOutline (font: Text.FontData) glyphId (ppem: float) aaSamples
                                 (flatten: PathSeg list -> (float * float) list list) : GlyphBitmap option =
        match Text.tryGlyphBitmap font glyphId (int ppem) with
        | Some bmp ->
            Some (fromTextBitmapGlyph bmp)
        | None ->
            let outline = Text.glyphOutline font glyphId
            if outline.IsEmpty then None
            else
                let contours = flatten outline |> darkenGlyph ppem
                // Compute tight bounding box
                let mutable minX = infinity
                let mutable minY = infinity
                let mutable maxX = -infinity
                let mutable maxY = -infinity
                for contour in contours do
                    for (x, y) in contour do
                        if x < minX then minX <- x
                        if y < minY then minY <- y
                        if x > maxX then maxX <- x
                        if y > maxY then maxY <- y
                if minX >= maxX || minY >= maxY then None
                else
                    // Add 1px padding
                    let bx = int (floor minX) - 1
                    let by = int (floor minY) - 1
                    let bw = int (ceil maxX) - bx + 2
                    let bh = int (ceil maxY) - by + 2
                    if bw <= 0 || bh <= 0 || bw > 512 || bh > 512 then None
                    else
                        // Offset contours to bitmap-local coords
                        let localContours =
                            contours |> List.map (List.map (fun (x, y) -> (x - float bx, y - float by)))
                        let alpha =
                            if aaSamples > 0 then
                                buildClipMaskAA bw bh localContours aaSamples NonZero
                            else
                                buildClipMask bw bh localContours NonZero
                        trimGlyphBitmap alpha bw bh bx by

    let internal rasterizeGlyphWith (font: Text.FontData) glyphId ppem aaSamples transform : GlyphBitmap option =
        rasterizeOutline font glyphId ppem aaSamples (fun outline -> outline |> List.map transform |> flattenPath)

    let rasterizeGlyphBitmap (font: Text.FontData) (glyphId: int) (ppem: int) (subX: int) (subY: int) (aaSamples: int) : GlyphBitmap option =
        let scale = float ppem / Text.unitsPerEm font
        let tx, ty = float subX * 0.25, float subY * 0.25
        // Same arithmetic as Text.translatePathSeg, without the intermediate list.
        let point (p: Vec2) = struct (float p.X * scale + tx, float p.Y * scale + ty)
        rasterizeOutline font glyphId (float ppem) aaSamples (fun outline -> flattenPathWith point scale keepArc outline)

    let getCachedGlyphBitmap (font: Text.FontData) (glyphId: int) (ppem: int) (subX: int) (subY: int) (aaSamples: int) : GlyphBitmap option =
        let fontHash = Text.fontId font
        let key = { FontHash = fontHash; GlyphId = glyphId; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = aaSamples }
        let l1 = getGlyphL1 ()
        let slot = glyphL1Slot key
        let entry = l1.Slots.[slot]
        if entry.Valid && entry.Key = key then
            if obj.ReferenceEquals(entry.Bmp, null) then None else Some entry.Bmp
        else
            let cached =
                lock glyphCacheLock (fun () ->
                    let mutable glyph : GlyphBitmap option = None
                    if glyphBitmapCache.TryGetValue(key, &glyph) then ValueSome glyph else ValueNone)
            let result =
                match cached with
                | ValueSome glyph -> glyph
                | ValueNone ->
                    // Rasterize outside the lock (the expensive part); a duplicate raster
                    // on a race is harmless since the result is identical for a given key.
                    let glyph = rasterizeGlyphBitmap font glyphId ppem subX subY aaSamples
                    // Charge empty glyphs for their entry, so they are bounded too.
                    let cost = match glyph with Some bmp -> max 1 bmp.ByteSize | None -> 256
                    lock glyphCacheLock (fun () ->
                        // Another thread may have stored, and charged for, this glyph.
                        if not (glyphBitmapCache.ContainsKey key) then
                            if glyphCacheTotalBytes + cost > glyphCacheBudget then
                                glyphBitmapCache.Clear()
                                glyphCacheTotalBytes <- 0
                                System.Threading.Interlocked.Increment(&glyphCacheGen) |> ignore
                            glyphBitmapCache.[key] <- glyph
                            glyphCacheTotalBytes <- glyphCacheTotalBytes + cost)
                    glyph
            let gen = System.Threading.Volatile.Read(&glyphCacheGen)
            if l1.Gen <> gen then
                System.Array.Clear(l1.Slots, 0, GlyphL1Size)
                l1.Gen <- gen
            let rawBmp = match result with Some b -> b | None -> Unchecked.defaultof<GlyphBitmap>
            l1.Slots.[slot] <- { Key = key; Bmp = rawBmp; Valid = true }
            result

    let clearGlyphBitmapCache () =
        lock glyphCacheLock (fun () ->
            clearFractionalGlyphs ()
            glyphBitmapCache.Clear()
            glyphCacheTotalBytes <- 0
            System.Threading.Interlocked.Increment(&glyphCacheGen) |> ignore)
#endif

    // Exact shift-add rounding for x in [0, 65025]: (x + 127) / 255 == ((x + 128) + ((x + 128) >>> 8)) >>> 8.
    let inline private shiftDiv255 (x: int) : int =
        let u = x + 128
        (u + (u >>> 8)) >>> 8

#if !RBT && !FABLE_COMPILER
    let private glyphAlphaMask128 = Vector128.Create(0xFF000000u)
    let private glyphRbMask128 = Vector128.Create(0x00FF00FFu)
    let private glyphFullAlpha128 = Vector128.Create(255u)
    let private glyphLow16_128 = Vector128.Create(0x00FFus)
    let private glyphHigh16_128 = Vector128.Create(0xFF00us)
    let private glyphBias16_128 = Vector128.Create(0x0080us)
    let private glyphZero128 = Vector128<uint32>.Zero

    let private glyphAlphaMask256 = Vector256.Create(0xFF000000u)
    let private glyphRbMask256 = Vector256.Create(0x00FF00FFu)
    let private glyphFullAlpha256 = Vector256.Create(255u)
    let private glyphLow16_256 = Vector256.Create(0x00FFus)
    let private glyphHigh16_256 = Vector256.Create(0xFF00us)
    let private glyphBias16_256 = Vector256.Create(0x0080us)
    let private glyphZero256 = Vector256<uint32>.Zero

    type private GlyphSolidLut =
        { mutable Valid: bool
          mutable ColorKey: uint32
          mutable RowOffset: int
          mutable Full: uint32
          mutable Fa: uint32
          mutable FullVec: Vector128<uint32>
          mutable FullVec16: Vector128<uint16>
          mutable FullInv16: Vector128<uint16>
          mutable FullVec256: Vector256<uint32>
          mutable FullVec16_256: Vector256<uint16>
          mutable FullInv16_256: Vector256<uint16>
          Table: uint32[] }

    let private glyphSolidLut =
        new System.Threading.ThreadLocal<GlyphSolidLut>(fun () ->
            { Valid = false; ColorKey = 0u; RowOffset = 0
              Full = 0u; Fa = 0u
              FullVec = Vector128<uint32>.Zero; FullVec16 = Vector128<uint16>.Zero; FullInv16 = Vector128<uint16>.Zero
              FullVec256 = Vector256<uint32>.Zero; FullVec16_256 = Vector256<uint16>.Zero; FullInv16_256 = Vector256<uint16>.Zero
              Table = Array.zeroCreate<uint32> 256 })

    let private getGlyphSolidLut (color: Color) (rowOffset: int) (opaqueSrc: uint32) : GlyphSolidLut =
        let state = glyphSolidLut.Value
        let key = Pixel.pack color.B color.G color.R color.A
        if not state.Valid || state.ColorKey <> key || state.RowOffset <> rowOffset then
            let tbl = state.Table
            let cr, cg, cb, ca = int color.R, int color.G, int color.B, color.A
            tbl.[0] <- 0u
            for a = 1 to 255 do
                let outA = TextCoverage.alpha rowOffset ca (byte a)
                if outA = 255uy then
                    tbl.[a] <- opaqueSrc
                elif outA = 0uy then
                    tbl.[a] <- 0u
                else
                    let ai = int outA
                    tbl.[a] <- Pixel.pack (byte (shiftDiv255 (cb * ai))) (byte (shiftDiv255 (cg * ai))) (byte (shiftDiv255 (cr * ai))) outA
            let full = tbl.[255]
            let fa = full >>> 24
            let fullVec = Vector128.Create(full)
            state.Full <- full
            state.Fa <- fa
            state.FullVec <- fullVec
            state.FullVec16 <- fullVec.AsUInt16()
            state.FullInv16 <- Vector128.Create(uint16 (255u - fa))
            if X86.Avx2.IsSupported && Vector256.IsHardwareAccelerated then
                let fullVec256 = Vector256.Create(full)
                state.FullVec256 <- fullVec256
                state.FullVec16_256 <- fullVec256.AsUInt16()
                state.FullInv16_256 <- Vector256.Create(uint16 (255u - fa))
            state.ColorKey <- key
            state.RowOffset <- rowOffset
            state.Valid <- true
        state

    let private blitGlyphSolidPreparedLut (px: System.Span<uint32>) (fbW: int) (fbH: int)
                                          (bmp: GlyphBitmap) (dstX: int) (dstY: int) (lutState: GlyphSolidLut) =
        let left = dstX + bmp.BearingX
        let top = dstY + bmp.BearingY
        if left > -bmp.W && left < fbW && top > -bmp.H && top < fbH then
            let firstCol = max 0 (-left)
            let lastCol = min (bmp.W - 1) (fbW - 1 - left)
            let len = lastCol - firstCol + 1
            let mask = bmp.Alpha
            let lut = lutState.Table
            let fa = lutState.Fa
            let fullVec = lutState.FullVec
            let fullVec16 = lutState.FullVec16
            let fullInv16 = lutState.FullInv16
            let useAvx2 = X86.Avx2.IsSupported && Vector256.IsHardwareAccelerated && len >= 16
            let useSimd128 = Vector128.IsHardwareAccelerated && len >= 4
            let fullVec256 = lutState.FullVec256
            let fullVec16_256 = lutState.FullVec16_256
            let fullInv16_256 = lutState.FullInv16_256
            for row = max 0 (-top) to min (bmp.H - 1) (fbH - 1 - top) do
                let maskRow = row * bmp.W + firstCol
                let dstRow = (top + row) * fbW + left + firstCol
                let mSpan = System.ReadOnlySpan<byte>(mask, maskRow, len)
                let dSpan = px.Slice(dstRow, len)
                let mutable col = 0
                if useAvx2 then
                    let dBlocks256 = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(dSpan)
                    for b = 0 to dBlocks256.Length - 1 do
                        let off = b * 8
                        let m8 = System.Runtime.InteropServices.MemoryMarshal.Read<uint64>(mSpan.Slice(off, 8))
                        if m8 = 0UL then ()
                        elif m8 = 0xFFFFFFFFFFFFFFFFUL then
                            if fa = 255u then
                                dBlocks256.[b] <- fullVec256
                            elif fa <> 0u then
                                let d16 = dBlocks256.[b].AsUInt16()
                                let br = let v = (d16 &&& glyphLow16_256) * fullInv16_256 + glyphBias16_256 in (v + (v >>> 8)) >>> 8
                                let ga = let v = (d16 >>> 8) * fullInv16_256 + glyphBias16_256 in (v + (v >>> 8)) &&& glyphHigh16_256
                                dBlocks256.[b] <- (fullVec16_256 + (br ||| ga)).AsUInt32()
                        else
                            let s = Vector256.Create(
                                lut.[int (m8 &&& 0xFFUL)],
                                lut.[int ((m8 >>> 8) &&& 0xFFUL)],
                                lut.[int ((m8 >>> 16) &&& 0xFFUL)],
                                lut.[int ((m8 >>> 24) &&& 0xFFUL)],
                                lut.[int ((m8 >>> 32) &&& 0xFFUL)],
                                lut.[int ((m8 >>> 40) &&& 0xFFUL)],
                                lut.[int ((m8 >>> 48) &&& 0xFFUL)],
                                lut.[int (m8 >>> 56)])
                            let alpha = s &&& glyphAlphaMask256
                            if Vector256.EqualsAll(alpha, glyphAlphaMask256) then
                                dBlocks256.[b] <- s
                            elif not (Vector256.EqualsAll(alpha, glyphZero256)) then
                                let d = dBlocks256.[b]
                                let inv = glyphFullAlpha256 - (s >>> 24)
                                let inv16 = (inv ||| (inv <<< 16)).AsUInt16()
                                let inline scale (pair: Vector256<uint32>) =
                                    let biased = pair.AsUInt16() * inv16 + glyphBias16_256
                                    ((biased + (biased >>> 8)) >>> 8).AsUInt32()
                                let rb = (s &&& glyphRbMask256) + scale (d &&& glyphRbMask256)
                                let ag = ((s >>> 8) &&& glyphRbMask256) + scale ((d >>> 8) &&& glyphRbMask256)
                                let hidden = Vector256.Equals(alpha, glyphZero256)
                                dBlocks256.[b] <- Vector256.ConditionalSelect(hidden, d, rb ||| (ag <<< 8))
                    col <- dBlocks256.Length * 8
                if useSimd128 && len - col >= 4 then
                    let mTail = mSpan.Slice(col)
                    let dBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(dSpan.Slice(col))
                    for b = 0 to dBlocks.Length - 1 do
                        let off = b * 4
                        let m4 = System.Runtime.InteropServices.MemoryMarshal.Read<uint32>(mTail.Slice(off, 4))
                        if m4 = 0u then ()
                        elif m4 = 0xFFFFFFFFu then
                            if fa = 255u then
                                dBlocks.[b] <- fullVec
                            elif fa <> 0u then
                                let d16 = dBlocks.[b].AsUInt16()
                                let br = let v = (d16 &&& glyphLow16_128) * fullInv16 + glyphBias16_128 in (v + (v >>> 8)) >>> 8
                                let ga = let v = (d16 >>> 8) * fullInv16 + glyphBias16_128 in (v + (v >>> 8)) &&& glyphHigh16_128
                                dBlocks.[b] <- (fullVec16 + (br ||| ga)).AsUInt32()
                        else
                            let s = Vector128.Create(
                                lut.[int (m4 &&& 0xFFu)],
                                lut.[int ((m4 >>> 8) &&& 0xFFu)],
                                lut.[int ((m4 >>> 16) &&& 0xFFu)],
                                lut.[int (m4 >>> 24)])
                            let alpha = s &&& glyphAlphaMask128
                            if Vector128.EqualsAll(alpha, glyphAlphaMask128) then
                                dBlocks.[b] <- s
                            elif not (Vector128.EqualsAll(alpha, glyphZero128)) then
                                let d = dBlocks.[b]
                                let inv = glyphFullAlpha128 - (s >>> 24)
                                let inv16 = (inv ||| (inv <<< 16)).AsUInt16()
                                let inline scale (pair: Vector128<uint32>) =
                                    let biased = pair.AsUInt16() * inv16 + glyphBias16_128
                                    ((biased + (biased >>> 8)) >>> 8).AsUInt32()
                                let rb = (s &&& glyphRbMask128) + scale (d &&& glyphRbMask128)
                                let ag = ((s >>> 8) &&& glyphRbMask128) + scale ((d >>> 8) &&& glyphRbMask128)
                                let hidden = Vector128.Equals(alpha, glyphZero128)
                                dBlocks.[b] <- Vector128.ConditionalSelect(hidden, d, rb ||| (ag <<< 8))
                    col <- col + dBlocks.Length * 4
                while col < len do
                    let a = int mSpan.[col]
                    if a <> 0 then
                        let src = lut.[a]
                        let sa = src >>> 24
                        if sa = 255u then dSpan.[col] <- src
                        elif sa <> 0u then dSpan.[col] <- blendPx src dSpan.[col]
                    col <- col + 1

    let blitGlyphSolid (fb: Framebuffer) (bmp: GlyphBitmap) (dstX: int) (dstY: int) (color: Color) =
        if color.A = 0uy then () else
        let rowOffset = TextCoverage.row color * 256
        let opaqueSrc = Pixel.pack color.B color.G color.R 255uy
        let lut = getGlyphSolidLut color rowOffset opaqueSrc
        blitGlyphSolidPreparedLut fb.Pixels fb.W fb.H bmp dstX dstY lut
#else
    let inline private blitGlyphSolidPrepared (px: uint32[]) (fbW: int) (fbH: int) (bmp: GlyphBitmap) (dstX: int) (dstY: int)
                                              (rowOffset: int) (color: Color) (opaqueSrc: uint32) =
        let left = dstX + bmp.BearingX
        let top = dstY + bmp.BearingY
        // Reject before negating the offsets (including Int32.MinValue).
        if left > -bmp.W && left < fbW && top > -bmp.H && top < fbH then
            let firstCol = max 0 (-left)
            let lastCol = min (bmp.W - 1) (fbW - 1 - left)
            let mask = bmp.Alpha
            let cr, cg, cb, ca = int color.R, int color.G, int color.B, color.A
            // Neighboring pixels often share coverage; keep its premultiplied source.
            let mutable last = 0uy
            let mutable src = 0u
            for row = max 0 (-top) to min (bmp.H - 1) (fbH - 1 - top) do
                let maskRow = row * bmp.W
                let dstRow = (top + row) * fbW + left
                for col = firstCol to lastCol do
                    let a = mask.[maskRow + col]
                    if a > 0uy then
                        if a <> last then
                            last <- a
                            let outA = TextCoverage.alpha rowOffset ca a
                            if outA = 255uy then
                                src <- opaqueSrc
                            elif outA = 0uy then
                                src <- 0u
                            else
                                let ai = int outA
                                src <- Pixel.pack (byte ((cb * ai + 127) / 255)) (byte ((cg * ai + 127) / 255)) (byte ((cr * ai + 127) / 255)) outA
                        if src >>> 24 = 255u then
                            px.[dstRow + col] <- src
                        elif src <> 0u then
                            px.[dstRow + col] <- blendPx src px.[dstRow + col]

    let blitGlyphSolid (fb: Framebuffer) (bmp: GlyphBitmap) (dstX: int) (dstY: int) (color: Color) =
        if color.A = 0uy then () else
        blitGlyphSolidPrepared fb.Pixels fb.W fb.H bmp dstX dstY (TextCoverage.row color * 256) color (Pixel.pack color.B color.G color.R 255uy)
#endif

    let blitGlyphPaint (fb: Framebuffer) (bmp: GlyphBitmap) (dstX: int) (dstY: int) (paint: Paint) =
        for row = 0 to bmp.H - 1 do
            let py = dstY + bmp.BearingY + row
            if py >= 0 && py < fb.H then
                for col = 0 to bmp.W - 1 do
                    let a = bmp.Alpha.[row * bmp.W + col]
                    if a > 0uy then
                        let px = dstX + bmp.BearingX + col
                        if px >= 0 && px < fb.W then
                            let c = samplePaintAt paint px py
                            putPixel fb px py { c with A = TextCoverage.alpha (TextCoverage.row c * 256) c.A a }

    let blitGlyphTransformed (fb: Framebuffer) (bmp: GlyphBitmap) (baseX: float) (baseY: float) (m: Matrix3x2) (paint: Paint) =
        for row = 0 to bmp.H - 1 do
            for col = 0 to bmp.W - 1 do
                let a = bmp.Alpha.[row * bmp.W + col]
                if a > 0uy then
                    let sx = baseX + float bmp.BearingX + float col
                    let sy = baseY + float bmp.BearingY + float row
                    let px = int (floor (m.M11 * sx + m.M21 * sy + m.DX + 0.000001))
                    let py = int (floor (m.M12 * sx + m.M22 * sy + m.DY + 0.000001))
                    if px >= 0 && px < fb.W && py >= 0 && py < fb.H then
                        let c =
                            match paint with
                            | Solid color -> color
                            | _ -> samplePaintAt paint px py
                        putPixel fb px py { c with A = TextCoverage.alpha (TextCoverage.row c * 256) c.A a }

    // ── Dash polyline ──

    let dashPolyline (pts: (float * float) list) (dashArray: float list) (dashOffset: float) =
        match dashArray with
        | [] -> [pts]
        | _ ->
            let dashes = Array.ofList dashArray
            let totalDash = Array.sum dashes
            if totalDash < 0.001 then [pts]
            else
                let result = ResizeArray<(float * float) list>()
                let cur = ResizeArray<float * float>()
                let mutable dashIdx = 0
                let mutable dashRemain = dashes.[0]
                // Apply dash offset
                let mutable off = dashOffset % totalDash
                if off < 0.0 then off <- off + totalDash
                while off > 0.0 do
                    if off >= dashRemain then
                        off <- off - dashRemain
                        dashIdx <- (dashIdx + 1) % dashes.Length
                        dashRemain <- dashes.[dashIdx]
                    else
                        dashRemain <- dashRemain - off
                        off <- 0.0
                let mutable isOn = (dashIdx % 2 = 0)
                let arr = Array.ofList pts
                if arr.Length < 2 then [pts]
                else
                    if isOn then cur.Add(arr.[0])
                    for i = 0 to arr.Length - 2 do
                        let (x0, y0) = arr.[i]
                        let (x1, y1) = arr.[i + 1]
                        let segDx = x1 - x0
                        let segDy = y1 - y0
                        let segLen = sqrt (segDx * segDx + segDy * segDy)
                        let mutable consumed = 0.0
                        while consumed < segLen - 0.0001 do
                            let remain = segLen - consumed
                            if dashRemain <= remain then
                                consumed <- consumed + dashRemain
                                let frac = consumed / segLen
                                let px = x0 + segDx * frac
                                let py = y0 + segDy * frac
                                if isOn then
                                    cur.Add(px, py)
                                    if cur.Count > 1 then result.Add(Seq.toList cur)
                                    cur.Clear()
                                else
                                    cur.Add(px, py)
                                dashIdx <- (dashIdx + 1) % dashes.Length
                                dashRemain <- dashes.[dashIdx]
                                isOn <- not isOn
                            else
                                dashRemain <- dashRemain - remain
                                consumed <- segLen
                                if isOn then cur.Add(x1, y1)
                    if cur.Count > 1 then result.Add(Seq.toList cur)
                    if result.Count = 0 then []
                    else Seq.toList result

    /// Split a stroke into visible dashes and preserve a genuine closed seam.
    let strokeDashes pts closed dashArray dashOffset =
        let parts = dashPolyline pts dashArray dashOffset
        if not closed || List.isEmpty parts then
            parts |> List.map (fun part -> part, false)
        else
            let seam = List.head pts
            let first = List.head parts
            let last = List.last parts
            if List.head first = seam && List.last last = seam then
                if parts.Length = 1 then [first, true]
                else
                    let middle = parts |> List.skip 1 |> List.take (parts.Length - 2)
                    let joined = last @ List.tail first
                    (joined, false) :: (middle |> List.map (fun part -> part, false))
            else parts |> List.map (fun part -> part, false)


    // ── Stroke expansion ──

    let expandStroke (pts: (float * float) list) (closed: bool) (style: StrokeStyle) : PathSeg list =
        let points = Array.ofList pts
        let closed = closed && points.Length > 3
        // Move the seam into the first edge so the original close point is
        // handled by the same join logic as every other vertex. Closed paths
        // have joins, not endpoint caps.
        let arr =
            if closed then
                let x0, y0 = points.[0]
                let x1, y1 = points.[1]
                let midpoint = (x0 + x1) * 0.5, (y0 + y1) * 0.5
                Array.init (points.Length + 1) (fun i ->
                    if i = 0 || i = points.Length then midpoint
                    else points.[i])
            else points
        let n = arr.Length
        let cap = if closed then Butt else style.Cap
        if n < 2 then []
        else
            let hw = float style.Width / 2.0
            let pi = System.Math.PI

            let normalize (dx, dy) =
                let len = sqrt (dx * dx + dy * dy)
                if len < 0.0001 then (0.0, 0.0) else (dx / len, dy / len)

            let perp (dx, dy) = (-dy, dx)

            // Compute per-segment direction and perpendicular
            let dirs = Array.init (n - 1) (fun i ->
                let (x0, y0) = arr.[i]
                let (x1, y1) = arr.[i + 1]
                normalize (x1 - x0, y1 - y0))

            let perps = dirs |> Array.map perp

            let left = ResizeArray<float * float>()
            let right = ResizeArray<float * float>()

            // First point
            let (px0, py0) = perps.[0]
            let (ax, ay) = arr.[0]
            left.Add(ax + px0 * hw, ay + py0 * hw)
            right.Add(ax - px0 * hw, ay - py0 * hw)

            // Interior joins
            for i = 1 to n - 2 do
                let (ix, iy) = arr.[i]
                let (p0x, p0y) = perps.[i - 1]
                let (p1x, p1y) = perps.[i]

                let lp0 = (ix + p0x * hw, iy + p0y * hw)
                let lp1 = (ix + p1x * hw, iy + p1y * hw)
                let rp0 = (ix - p0x * hw, iy - p0y * hw)
                let rp1 = (ix - p1x * hw, iy - p1y * hw)

                match style.Join with
                | Bevel ->
                    left.Add(fst lp0, snd lp0)
                    left.Add(fst lp1, snd lp1)
                    right.Add(fst rp0, snd rp0)
                    right.Add(fst rp1, snd rp1)
                | Miter ->
                    let (d0x, d0y) = dirs.[i - 1]
                    let (d1x, d1y) = dirs.[i]
                    let cross = d0x * d1y - d0y * d1x
                    if abs cross < 0.0001 then
                        left.Add(fst lp1, snd lp1)
                        right.Add(fst rp1, snd rp1)
                    else
                        // Line-line intersection for miter
                        let miterLimit = style.MiterLimit
                        let sinHalf = abs cross / 2.0
                        let miterLen = if sinHalf < 0.0001 then miterLimit + 1.0 else 1.0 / sinHalf
                        if miterLen > miterLimit then
                            // Fallback to bevel
                            left.Add(fst lp0, snd lp0)
                            left.Add(fst lp1, snd lp1)
                            right.Add(fst rp0, snd rp0)
                            right.Add(fst rp1, snd rp1)
                        else
                            // Compute miter point
                            let (lp0x, lp0y) = lp0
                            let t_num = (fst lp1 - lp0x) * d1y - (snd lp1 - lp0y) * d1x
                            let t_den = d0x * d1y - d0y * d1x
                            let t = t_num / t_den
                            let mx = lp0x + d0x * t
                            let my = lp0y + d0y * t
                            left.Add(mx, my)

                            let (rp0x, rp0y) = rp0
                            let tr_num = (fst rp1 - rp0x) * d1y - (snd rp1 - rp0y) * d1x
                            let tr = tr_num / t_den
                            let mrx = rp0x + d0x * tr
                            let mry = rp0y + d0y * tr
                            right.Add(mrx, mry)
                | RoundJoin ->
                    // Arc from prev perp to next perp
                    let angle0 = atan2 p0y p0x
                    let angle1 = atan2 p1y p1x
                    let mutable da = angle1 - angle0
                    if da > pi then da <- da - 2.0 * pi
                    elif da < -pi then da <- da + 2.0 * pi
                    let steps = max 2 (int (abs da / 0.3) + 1)
                    for s = 0 to steps do
                        let frac = float s / float steps
                        let a = angle0 + da * frac
                        left.Add(ix + cos a * hw, iy + sin a * hw)
                    let rAngle0 = atan2 (-p0y) (-p0x)
                    let rAngle1 = atan2 (-p1y) (-p1x)
                    let mutable rda = rAngle1 - rAngle0
                    if rda > pi then rda <- rda - 2.0 * pi
                    elif rda < -pi then rda <- rda + 2.0 * pi
                    for s = 0 to steps do
                        let frac = float s / float steps
                        let a = rAngle0 + rda * frac
                        right.Add(ix + cos a * hw, iy + sin a * hw)

            // Last point
            let (pxN, pyN) = perps.[n - 2]
            let (lx, ly) = arr.[n - 1]
            left.Add(lx + pxN * hw, ly + pyN * hw)
            right.Add(lx - pxN * hw, ly - pyN * hw)

            // Build outline: left forward + end cap + right reversed + start cap
            let toVec (x, y) = vec2 x y
            let leftArr = left.ToArray()
            let rightArr = right.ToArray()

            let result = ResizeArray<PathSeg>()
            // Left side forward
            result.Add(MoveTo (toVec leftArr.[0]))
            for i = 1 to leftArr.Length - 1 do
                result.Add(LineTo (toVec leftArr.[i]))

            // End cap
            let (ex, ey) = arr.[n - 1]
            let (edx, edy) = dirs.[n - 2]
            match cap with
            | Butt ->
                result.Add(LineTo (toVec rightArr.[rightArr.Length - 1]))
            | Square ->
                let capX = ex + edx * hw
                let capY = ey + edy * hw
                let (lpx, lpy) = perps.[n - 2]
                result.Add(LineTo (toVec (capX + lpx * hw, capY + lpy * hw)))
                result.Add(LineTo (toVec (capX - lpx * hw, capY - lpy * hw)))
                result.Add(LineTo (toVec rightArr.[rightArr.Length - 1]))
            | Round ->
                let startAngle = atan2 (snd perps.[n - 2]) (fst perps.[n - 2])
                let steps = max 4 (int (pi / 0.3) + 1)
                for s = 1 to steps do
                    let frac = float s / float steps
                    let a = startAngle - pi * frac
                    result.Add(LineTo (toVec (ex + cos a * hw, ey + sin a * hw)))

            // Right side reversed
            for i = rightArr.Length - 1 downto 0 do
                result.Add(LineTo (toVec rightArr.[i]))

            // Start cap
            let (sx, sy) = arr.[0]
            let (sdx, sdy) = dirs.[0]
            match cap with
            | Butt ->
                result.Add(Close)
            | Square ->
                let capX = sx - sdx * hw
                let capY = sy - sdy * hw
                let (spx, spy) = perps.[0]
                result.Add(LineTo (toVec (capX - spx * hw, capY - spy * hw)))
                result.Add(LineTo (toVec (capX + spx * hw, capY + spy * hw)))
                result.Add(Close)
            | Round ->
                let startAngle = atan2 (-(snd perps.[0])) (-(fst perps.[0]))
                let steps = max 4 (int (pi / 0.3) + 1)
                for s = 1 to steps - 1 do
                    let frac = float s / float steps
                    let a = startAngle - pi * frac
                    result.Add(LineTo (toVec (sx + cos a * hw, sy + sin a * hw)))
                result.Add(Close)

            Seq.toList result

#if !RBT && !FABLE_COMPILER
    type private StrokeScratch =
        { mutable InUse: bool
          mutable ArrX: float[]
          mutable ArrY: float[]
          mutable DirX: float[]
          mutable DirY: float[]
          mutable PerpX: float[]
          mutable PerpY: float[]
          mutable LeftX: float[]
          mutable LeftY: float[]
          mutable RightX: float[]
          mutable RightY: float[]
          mutable LeftCount: int
          mutable RightCount: int
          mutable OutXY: float[]
          mutable OutOffs: int[] }

    let private newStrokeScratch () =
        { InUse = false
          ArrX = Array.zeroCreate<float> 64
          ArrY = Array.zeroCreate<float> 64
          DirX = Array.zeroCreate<float> 64
          DirY = Array.zeroCreate<float> 64
          PerpX = Array.zeroCreate<float> 64
          PerpY = Array.zeroCreate<float> 64
          LeftX = Array.zeroCreate<float> 128
          LeftY = Array.zeroCreate<float> 128
          RightX = Array.zeroCreate<float> 128
          RightY = Array.zeroCreate<float> 128
          LeftCount = 0
          RightCount = 0
          OutXY = Array.zeroCreate<float> 256
          OutOffs = Array.zeroCreate<int> 4 }

    let private strokeScratchPool =
        new System.Threading.ThreadLocal<StrokeScratch>(newStrokeScratch)

    let inline private acquireStrokeScratch () =
        let p = strokeScratchPool.Value
        if not p.InUse then
            p.InUse <- true
            p, true
        else
            newStrokeScratch (), false

    let inline private releaseStrokeScratch (s: StrokeScratch) (pooled: bool) =
        if pooled then s.InUse <- false

    let inline private strokeEnsureCap (s: StrokeScratch) (n: int) =
        if s.ArrX.Length < n then
            let cap = max 64 (max n (s.ArrX.Length * 2))
            s.ArrX <- Array.zeroCreate<float> cap
            s.ArrY <- Array.zeroCreate<float> cap
            s.DirX <- Array.zeroCreate<float> cap
            s.DirY <- Array.zeroCreate<float> cap
            s.PerpX <- Array.zeroCreate<float> cap
            s.PerpY <- Array.zeroCreate<float> cap

    let inline private strokeAddLeft (s: StrokeScratch) (x: float) (y: float) =
        let i = s.LeftCount
        if i >= s.LeftX.Length then
            let nCap = max 128 (s.LeftX.Length * 2)
            let nx = Array.zeroCreate<float> nCap
            let ny = Array.zeroCreate<float> nCap
            System.Array.Copy(s.LeftX, nx, i)
            System.Array.Copy(s.LeftY, ny, i)
            s.LeftX <- nx
            s.LeftY <- ny
        s.LeftX.[i] <- x
        s.LeftY.[i] <- y
        s.LeftCount <- i + 1

    let inline private strokeAddRight (s: StrokeScratch) (x: float) (y: float) =
        let i = s.RightCount
        if i >= s.RightX.Length then
            let nCap = max 128 (s.RightX.Length * 2)
            let nx = Array.zeroCreate<float> nCap
            let ny = Array.zeroCreate<float> nCap
            System.Array.Copy(s.RightX, nx, i)
            System.Array.Copy(s.RightY, ny, i)
            s.RightX <- nx
            s.RightY <- ny
        s.RightX.[i] <- x
        s.RightY.[i] <- y
        s.RightCount <- i + 1

    let inline private strokeEmitOut (s: StrokeScratch) (ptIdx: int) (x: float) (y: float) =
        let off = ptIdx * 2
        if off + 2 > s.OutXY.Length then
            let nCap = max 256 (s.OutXY.Length * 2)
            let next = Array.zeroCreate<float> nCap
            System.Array.Copy(s.OutXY, next, off)
            s.OutXY <- next
        s.OutXY.[off] <- x
        s.OutXY.[off + 1] <- y
        ptIdx + 1

    /// Expand a flat stroke contour (inXY.[pStart*2 .. pEnd*2-1]) into s.OutXY,
    /// returning the number of outline points written (0 when degenerate).
    let private buildStrokeOutlineFlatXY (inXY: float[]) (pStart: int) (pEnd: int) (closed: bool) (style: StrokeStyle) (s: StrokeScratch) : int =
        let inLen = pEnd - pStart
        if inLen < 2 then 0
        else
            let closed = closed && inLen > 3
            let n = if closed then inLen + 1 else inLen
            strokeEnsureCap s n
            let arrX = s.ArrX
            let arrY = s.ArrY
            if closed then
                let x0 = inXY.[pStart * 2]
                let y0 = inXY.[pStart * 2 + 1]
                let x1 = inXY.[(pStart + 1) * 2]
                let y1 = inXY.[(pStart + 1) * 2 + 1]
                let mx = (x0 + x1) * 0.5
                let my = (y0 + y1) * 0.5
                arrX.[0] <- mx
                arrY.[0] <- my
                for i = 1 to inLen - 1 do
                    arrX.[i] <- inXY.[(pStart + i) * 2]
                    arrY.[i] <- inXY.[(pStart + i) * 2 + 1]
                arrX.[inLen] <- mx
                arrY.[inLen] <- my
            else
                for i = 0 to inLen - 1 do
                    arrX.[i] <- inXY.[(pStart + i) * 2]
                    arrY.[i] <- inXY.[(pStart + i) * 2 + 1]
            let cap = if closed then Butt else style.Cap
            let hw = float style.Width / 2.0
            let pi = System.Math.PI
            let dirX = s.DirX
            let dirY = s.DirY
            let perpX = s.PerpX
            let perpY = s.PerpY
            for i = 0 to n - 2 do
                let dx = arrX.[i + 1] - arrX.[i]
                let dy = arrY.[i + 1] - arrY.[i]
                let len = sqrt (dx * dx + dy * dy)
                if len < 0.0001 then
                    dirX.[i] <- 0.0; dirY.[i] <- 0.0
                    perpX.[i] <- 0.0; perpY.[i] <- 0.0
                else
                    let nx = dx / len
                    let ny = dy / len
                    dirX.[i] <- nx; dirY.[i] <- ny
                    perpX.[i] <- -ny; perpY.[i] <- nx
            s.LeftCount <- 0
            s.RightCount <- 0
            let px0, py0 = perpX.[0], perpY.[0]
            let ax, ay = arrX.[0], arrY.[0]
            strokeAddLeft s (ax + px0 * hw) (ay + py0 * hw)
            strokeAddRight s (ax - px0 * hw) (ay - py0 * hw)
            for i = 1 to n - 2 do
                let ix, iy = arrX.[i], arrY.[i]
                let p0x, p0y = perpX.[i - 1], perpY.[i - 1]
                let p1x, p1y = perpX.[i], perpY.[i]
                let lp0x, lp0y = ix + p0x * hw, iy + p0y * hw
                let lp1x, lp1y = ix + p1x * hw, iy + p1y * hw
                let rp0x, rp0y = ix - p0x * hw, iy - p0y * hw
                let rp1x, rp1y = ix - p1x * hw, iy - p1y * hw
                match style.Join with
                | Bevel ->
                    strokeAddLeft s lp0x lp0y
                    strokeAddLeft s lp1x lp1y
                    strokeAddRight s rp0x rp0y
                    strokeAddRight s rp1x rp1y
                | Miter ->
                    let d0x, d0y = dirX.[i - 1], dirY.[i - 1]
                    let d1x, d1y = dirX.[i], dirY.[i]
                    let cross = d0x * d1y - d0y * d1x
                    if abs cross < 0.0001 then
                        strokeAddLeft s lp1x lp1y
                        strokeAddRight s rp1x rp1y
                    else
                        let miterLimit = style.MiterLimit
                        let sinHalf = abs cross / 2.0
                        let miterLen = if sinHalf < 0.0001 then miterLimit + 1.0 else 1.0 / sinHalf
                        if miterLen > miterLimit then
                            strokeAddLeft s lp0x lp0y
                            strokeAddLeft s lp1x lp1y
                            strokeAddRight s rp0x rp0y
                            strokeAddRight s rp1x rp1y
                        else
                            let t_den = d0x * d1y - d0y * d1x
                            let t = ((lp1x - lp0x) * d1y - (lp1y - lp0y) * d1x) / t_den
                            strokeAddLeft s (lp0x + d0x * t) (lp0y + d0y * t)
                            let tr = ((rp1x - rp0x) * d1y - (rp1y - rp0y) * d1x) / t_den
                            strokeAddRight s (rp0x + d0x * tr) (rp0y + d0y * tr)
                | RoundJoin ->
                    let angle0 = atan2 p0y p0x
                    let angle1 = atan2 p1y p1x
                    let mutable da = angle1 - angle0
                    if da > pi then da <- da - 2.0 * pi
                    elif da < -pi then da <- da + 2.0 * pi
                    let steps = max 2 (int (abs da / 0.3) + 1)
                    for step = 0 to steps do
                        let a = angle0 + da * (float step / float steps)
                        strokeAddLeft s (ix + cos a * hw) (iy + sin a * hw)
                    let rAngle0 = atan2 (-p0y) (-p0x)
                    let rAngle1 = atan2 (-p1y) (-p1x)
                    let mutable rda = rAngle1 - rAngle0
                    if rda > pi then rda <- rda - 2.0 * pi
                    elif rda < -pi then rda <- rda + 2.0 * pi
                    for step = 0 to steps do
                        let a = rAngle0 + rda * (float step / float steps)
                        strokeAddRight s (ix + cos a * hw) (iy + sin a * hw)
            let pxN, pyN = perpX.[n - 2], perpY.[n - 2]
            let lx, ly = arrX.[n - 1], arrY.[n - 1]
            strokeAddLeft s (lx + pxN * hw) (ly + pyN * hw)
            strokeAddRight s (lx - pxN * hw) (ly - pyN * hw)
            let mutable outPt = 0
            let firstX, firstY = s.LeftX.[0], s.LeftY.[0]
            for i = 0 to s.LeftCount - 1 do
                outPt <- strokeEmitOut s outPt s.LeftX.[i] s.LeftY.[i]
            let ex, ey = arrX.[n - 1], arrY.[n - 1]
            let edx, edy = dirX.[n - 2], dirY.[n - 2]
            match cap with
            | Butt ->
                outPt <- strokeEmitOut s outPt s.RightX.[s.RightCount - 1] s.RightY.[s.RightCount - 1]
            | Square ->
                let capX = ex + edx * hw
                let capY = ey + edy * hw
                let lpx, lpy = perpX.[n - 2], perpY.[n - 2]
                outPt <- strokeEmitOut s outPt (capX + lpx * hw) (capY + lpy * hw)
                outPt <- strokeEmitOut s outPt (capX - lpx * hw) (capY - lpy * hw)
                outPt <- strokeEmitOut s outPt s.RightX.[s.RightCount - 1] s.RightY.[s.RightCount - 1]
            | Round ->
                let startAngle = atan2 perpY.[n - 2] perpX.[n - 2]
                let steps = max 4 (int (pi / 0.3) + 1)
                for step = 1 to steps do
                    let a = startAngle - pi * (float step / float steps)
                    outPt <- strokeEmitOut s outPt (ex + cos a * hw) (ey + sin a * hw)
            for i = s.RightCount - 1 downto 0 do
                outPt <- strokeEmitOut s outPt s.RightX.[i] s.RightY.[i]
            let sx, sy = arrX.[0], arrY.[0]
            let sdx, sdy = dirX.[0], dirY.[0]
            match cap with
            | Butt ->
                outPt <- strokeEmitOut s outPt firstX firstY
            | Square ->
                let capX = sx - sdx * hw
                let capY = sy - sdy * hw
                let spx, spy = perpX.[0], perpY.[0]
                outPt <- strokeEmitOut s outPt (capX - spx * hw) (capY - spy * hw)
                outPt <- strokeEmitOut s outPt (capX + spx * hw) (capY + spy * hw)
                outPt <- strokeEmitOut s outPt firstX firstY
            | Round ->
                let startAngle = atan2 (-perpY.[0]) (-perpX.[0])
                let steps = max 4 (int (pi / 0.3) + 1)
                for step = 1 to steps - 1 do
                    let a = startAngle - pi * (float step / float steps)
                    outPt <- strokeEmitOut s outPt (sx + cos a * hw) (sy + sin a * hw)
                outPt <- strokeEmitOut s outPt firstX firstY
            outPt

    let private fillExpandedStrokeXY (fb: Framebuffer) (inXY: float[]) (pStart: int) (pEnd: int) (closed: bool) (style: StrokeStyle) (aaSamples: int) =
        let s, pooled = acquireStrokeScratch ()
        try
            let count = buildStrokeOutlineFlatXY inXY pStart pEnd closed style s
            if count > 1 then
                s.OutOffs.[0] <- 0
                s.OutOffs.[1] <- count
                if aaSamples > 0 then
                    scanlineFillPaintAAXY fb s.OutXY s.OutOffs 1 style.Paint aaSamples EvenOdd
                else
                    scanlineFillPaintXY fb s.OutXY s.OutOffs 1 style.Paint EvenOdd
        finally
            releaseStrokeScratch s pooled
#endif

    /// Expand a stroke contour directly into flat interleaved XY coordinates (closed contour),
    /// returning the number of points appended to outXY (0 when degenerate).
    let private buildStrokeOutlineXY (pts: (float * float) list) (closed: bool) (style: StrokeStyle) (outXY: ResizeArray<float>) : int =
#if !RBT && !FABLE_COMPILER
        let fp, fpPooled = acquireFlatPathScratch ()
        let s, sPooled = acquireStrokeScratch ()
        try
            let mutable cur = pts
            while not cur.IsEmpty do
                let x, y = cur.Head
                flatAddXY fp x y
                cur <- cur.Tail
            let count = buildStrokeOutlineFlatXY fp.XY 0 fp.PtCount closed style s
            if count > 0 then
                for i = 0 to count * 2 - 1 do
                    outXY.Add s.OutXY.[i]
            count
        finally
            releaseStrokeScratch s sPooled
            releaseFlatPathScratch fp fpPooled
#else
        let points = Array.ofList pts
        let closed = closed && points.Length > 3
        let arr =
            if closed then
                let x0, y0 = points.[0]
                let x1, y1 = points.[1]
                let midpoint = (x0 + x1) * 0.5, (y0 + y1) * 0.5
                Array.init (points.Length + 1) (fun i ->
                    if i = 0 || i = points.Length then midpoint
                    else points.[i])
            else points
        let n = arr.Length
        let cap = if closed then Butt else style.Cap
        if n < 2 then 0
        else
            let startCount = outXY.Count
            let hw = float style.Width / 2.0
            let pi = System.Math.PI
            let inline normalize dx dy =
                let len = sqrt (dx * dx + dy * dy)
                if len < 0.0001 then (0.0, 0.0) else (dx / len, dy / len)
            let dirs = Array.init (n - 1) (fun i ->
                let (x0, y0) = arr.[i]
                let (x1, y1) = arr.[i + 1]
                normalize (x1 - x0) (y1 - y0))
            let perps = dirs |> Array.map (fun (dx, dy) -> (-dy, dx))
            let left = ResizeArray<float * float>(n * 2)
            let right = ResizeArray<float * float>(n * 2)
            let (px0, py0) = perps.[0]
            let (ax, ay) = arr.[0]
            left.Add(ax + px0 * hw, ay + py0 * hw)
            right.Add(ax - px0 * hw, ay - py0 * hw)
            for i = 1 to n - 2 do
                let (ix, iy) = arr.[i]
                let (p0x, p0y) = perps.[i - 1]
                let (p1x, p1y) = perps.[i]
                let lp0x, lp0y = ix + p0x * hw, iy + p0y * hw
                let lp1x, lp1y = ix + p1x * hw, iy + p1y * hw
                let rp0x, rp0y = ix - p0x * hw, iy - p0y * hw
                let rp1x, rp1y = ix - p1x * hw, iy - p1y * hw
                match style.Join with
                | Bevel ->
                    left.Add(lp0x, lp0y)
                    left.Add(lp1x, lp1y)
                    right.Add(rp0x, rp0y)
                    right.Add(rp1x, rp1y)
                | Miter ->
                    let (d0x, d0y) = dirs.[i - 1]
                    let (d1x, d1y) = dirs.[i]
                    let cross = d0x * d1y - d0y * d1x
                    if abs cross < 0.0001 then
                        left.Add(lp1x, lp1y)
                        right.Add(rp1x, rp1y)
                    else
                        let miterLimit = style.MiterLimit
                        let sinHalf = abs cross / 2.0
                        let miterLen = if sinHalf < 0.0001 then miterLimit + 1.0 else 1.0 / sinHalf
                        if miterLen > miterLimit then
                            left.Add(lp0x, lp0y)
                            left.Add(lp1x, lp1y)
                            right.Add(rp0x, rp0y)
                            right.Add(rp1x, rp1y)
                        else
                            let t_den = d0x * d1y - d0y * d1x
                            let t = ((lp1x - lp0x) * d1y - (lp1y - lp0y) * d1x) / t_den
                            left.Add(lp0x + d0x * t, lp0y + d0y * t)
                            let tr = ((rp1x - rp0x) * d1y - (rp1y - rp0y) * d1x) / t_den
                            right.Add(rp0x + d0x * tr, rp0y + d0y * tr)
                | RoundJoin ->
                    let angle0 = atan2 p0y p0x
                    let angle1 = atan2 p1y p1x
                    let mutable da = angle1 - angle0
                    if da > pi then da <- da - 2.0 * pi
                    elif da < -pi then da <- da + 2.0 * pi
                    let steps = max 2 (int (abs da / 0.3) + 1)
                    for s = 0 to steps do
                        let a = angle0 + da * (float s / float steps)
                        left.Add(ix + cos a * hw, iy + sin a * hw)
                    let rAngle0 = atan2 (-p0y) (-p0x)
                    let rAngle1 = atan2 (-p1y) (-p1x)
                    let mutable rda = rAngle1 - rAngle0
                    if rda > pi then rda <- rda - 2.0 * pi
                    elif rda < -pi then rda <- rda + 2.0 * pi
                    for s = 0 to steps do
                        let a = rAngle0 + rda * (float s / float steps)
                        right.Add(ix + cos a * hw, iy + sin a * hw)
            let (pxN, pyN) = perps.[n - 2]
            let (lx, ly) = arr.[n - 1]
            left.Add(lx + pxN * hw, ly + pyN * hw)
            right.Add(lx - pxN * hw, ly - pyN * hw)
            let inline emitXY x y =
                outXY.Add x
                outXY.Add y
            let firstX, firstY = left.[0]
            for i = 0 to left.Count - 1 do
                let x, y = left.[i]
                emitXY x y
            let (ex, ey) = arr.[n - 1]
            let (edx, edy) = dirs.[n - 2]
            match cap with
            | Butt ->
                let rx, ry = right.[right.Count - 1]
                emitXY rx ry
            | Square ->
                let capX = ex + edx * hw
                let capY = ey + edy * hw
                let (lpx, lpy) = perps.[n - 2]
                emitXY (capX + lpx * hw) (capY + lpy * hw)
                emitXY (capX - lpx * hw) (capY - lpy * hw)
                let rx, ry = right.[right.Count - 1]
                emitXY rx ry
            | Round ->
                let startAngle = atan2 (snd perps.[n - 2]) (fst perps.[n - 2])
                let steps = max 4 (int (pi / 0.3) + 1)
                for s = 1 to steps do
                    let a = startAngle - pi * (float s / float steps)
                    emitXY (ex + cos a * hw) (ey + sin a * hw)
            for i = right.Count - 1 downto 0 do
                let x, y = right.[i]
                emitXY x y
            let (sx, sy) = arr.[0]
            let (sdx, sdy) = dirs.[0]
            match cap with
            | Butt ->
                emitXY firstX firstY
            | Square ->
                let capX = sx - sdx * hw
                let capY = sy - sdy * hw
                let (spx, spy) = perps.[0]
                emitXY (capX - spx * hw) (capY - spy * hw)
                emitXY (capX + spx * hw) (capY + spy * hw)
                emitXY firstX firstY
            | Round ->
                let startAngle = atan2 (-(snd perps.[0])) (-(fst perps.[0]))
                let steps = max 4 (int (pi / 0.3) + 1)
                for s = 1 to steps - 1 do
                    let a = startAngle - pi * (float s / float steps)
                    emitXY (sx + cos a * hw) (sy + sin a * hw)
                emitXY firstX firstY
            (outXY.Count - startCount) / 2
#endif

    /// Expand a stroke directly to a closed flat contour (no intermediate PathSeg list or double flattenPath).
    let expandStrokeContours (pts: (float * float) list) (closed: bool) (style: StrokeStyle) : (float * float) list =
        let xy = ResizeArray<float>()
        let count = buildStrokeOutlineXY pts closed style xy
        if count <= 0 then []
        else [ for i = 0 to count - 1 do yield (xy.[i * 2], xy.[i * 2 + 1]) ]

    let private fillExpandedStroke (fb: Framebuffer) (pts: (float * float) list) (closed: bool) (style: StrokeStyle) (aaSamples: int) =
#if !RBT && !FABLE_COMPILER
        let fp, fpPooled = acquireFlatPathScratch ()
        try
            let mutable cur = pts
            while not cur.IsEmpty do
                let x, y = cur.Head
                flatAddXY fp x y
                cur <- cur.Tail
            fillExpandedStrokeXY fb fp.XY 0 fp.PtCount closed style aaSamples
        finally
            releaseFlatPathScratch fp fpPooled
#else
        let xy = ResizeArray<float>()
        let count = buildStrokeOutlineXY pts closed style xy
        if count > 1 then
            let xyArr = xy.ToArray()
            let offArr = [| 0; count |]
            if aaSamples > 0 then
                scanlineFillPaintAAXY fb xyArr offArr 1 style.Paint aaSamples EvenOdd
            else
                scanlineFillPaintXY fb xyArr offArr 1 style.Paint EvenOdd
#endif

    // ── Opacity helper ──

    let applyOpacity (c: uint32) (opacity: float) : uint32 =
        // In premultiplied space, scale all channels by opacity
        let f v = byte (max 0.0 (min 255.0 (float v * opacity)))
        Pixel.pack (f (Pixel.b c)) (f (Pixel.g c)) (f (Pixel.r c)) (f (Pixel.a c))

    // ── Filter functions ──

    // A channel sum is at most 255*d. Rounding the reciprocal up adds
    // less than 255*d/2^56 < 1/d for every window fitting an int sum.
    // Thus truncation stays exact, and the product fits in 64 bits.
    let private blurReciprocal radius =
        let d = uint64 (radius * 2 + 1)
        ((1UL <<< 56) + d - 1UL) / d

    let inline private blurAverage scale b g r a =
        let inline channel (sum: int) = byte ((uint64 sum * scale) >>> 56)
        Pixel.pack (channel b) (channel g) (channel r) (channel a)

#if !RBT && !FABLE_COMPILER
    // Exact Granlund-Montgomery 16-bit vpmulhuw division parameters for odd d = 2*radius + 1 (radius = 1..127).
    // Verified exact for ALL sum = 0..255*d and ALL odd d = 3..255.
    let inline private blurDiv16Params (radius: int) =
        let d = 2 * radius + 1
        let mutable s = 1
        while (1 <<< s) < d do s <- s + 1
        let mFull = ((1UL <<< (16 + s)) + uint64 d - 1UL) / uint64 d
        let useHigh = mFull > 65535UL
        let magic = uint16 (if useHigh then mFull - 65536UL else mFull)
        let shift = byte (if useHigh then s - 1 else s)
        struct (useHigh, magic, shift)

    let inline private blurAvg16High (vMagic: Vector256<uint16>) (shift: byte) (sum: Vector256<uint16>) : Vector256<uint16> =
        let t = X86.Avx2.MultiplyHigh(sum, vMagic)
        let half = X86.Avx2.ShiftRightLogical(X86.Avx2.Subtract(sum, t), 1uy)
        X86.Avx2.ShiftRightLogical(X86.Avx2.Add(t, half), shift)

    let inline private blurAvg16Low (vMagic: Vector256<uint16>) (shift: byte) (sum: Vector256<uint16>) : Vector256<uint16> =
        X86.Avx2.ShiftRightLogical(X86.Avx2.MultiplyHigh(sum, vMagic), shift)

    let inline private blurPrefix8 (v: Vector256<uint16>) : Vector256<uint16> =
        let t1 = X86.Avx2.Add(v, X86.Avx2.ShiftLeftLogical128BitLane(v.AsByte(), 4uy).AsUInt16())
        let t2 = X86.Avx2.Add(t1, X86.Avx2.ShiftLeftLogical128BitLane(t1.AsByte(), 8uy).AsUInt16())
        let loBcast = X86.Avx2.Shuffle(t2.AsUInt32(), 0xFFuy)
        let carry = X86.Avx2.Permute2x128(loBcast, loBcast, 0x08uy).AsUInt16()
        X86.Avx2.Add(t2, carry)

    // Split into left border / branchless AVX2 8-wide interior / right border.
    // Requires radius in 1..127, w >= 8, distinct arrays, and AVX2.
    let private blurRowPacked (src: uint32[]) (dst: uint32[]) rowOff w radius scale =
        let struct (useHigh, magic, shift) = blurDiv16Params radius
        let vMask = Vector256.Create(0x00FF00FFu)
        let vMagic = Vector256.Create(magic)
        let mutable rSum = 0
        let mutable gSum = 0
        let mutable bSum = 0
        let mutable aSum = 0
        for kx = -radius to radius do
            let sx = max 0 (min (w - 1) kx)
            let c = src.[rowOff + sx]
            bSum <- bSum + int (c &&& 0xFFu)
            gSum <- gSum + int ((c >>> 8) &&& 0xFFu)
            rSum <- rSum + int ((c >>> 16) &&& 0xFFu)
            aSum <- aSum + int (c >>> 24)
        dst.[rowOff] <- blurAverage scale bSum gSum rSum aSum
        let leftEnd = min w (radius + 1)
        for x = 1 to leftEnd - 1 do
            let ac = src.[rowOff + min (w - 1) (x + radius)]
            let rc = src.[rowOff]
            bSum <- bSum + int (ac &&& 0xFFu) - int (rc &&& 0xFFu)
            gSum <- gSum + int ((ac >>> 8) &&& 0xFFu) - int ((rc >>> 8) &&& 0xFFu)
            rSum <- rSum + int ((ac >>> 16) &&& 0xFFu) - int ((rc >>> 16) &&& 0xFFu)
            aSum <- aSum + int (ac >>> 24) - int (rc >>> 24)
            dst.[rowOff + x] <- blurAverage scale bSum gSum rSum aSum
        let mutable x = leftEnd
        let intEnd = w - radius
        if x + 8 <= intEnd then
            let mutable br = Vector256.Create(uint32 bSum ||| (uint32 rSum <<< 16)).AsUInt16()
            let mutable ga = Vector256.Create(uint32 gSum ||| (uint32 aSum <<< 16)).AsUInt16()
            if useHigh then
                while x + 8 <= intEnd do
                    let a = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, rowOff + x + radius, 8)).[0]
                    let b = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, rowOff + x - radius - 1, 8)).[0]
                    let dbr = X86.Avx2.Subtract((a &&& vMask).AsUInt16(), (b &&& vMask).AsUInt16())
                    let dga = X86.Avx2.Subtract(((a >>> 8) &&& vMask).AsUInt16(), ((b >>> 8) &&& vMask).AsUInt16())
                    let brs = X86.Avx2.Add(br, blurPrefix8 dbr)
                    let gas = X86.Avx2.Add(ga, blurPrefix8 dga)
                    let outPx = (blurAvg16High vMagic shift brs).AsUInt32() ||| ((blurAvg16High vMagic shift gas).AsUInt32() <<< 8)
                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(dst, rowOff + x, 8)).[0] <- outPx
                    let brLast = X86.Avx2.Permute2x128(brs.AsUInt32(), brs.AsUInt32(), 0x11uy)
                    let gaLast = X86.Avx2.Permute2x128(gas.AsUInt32(), gas.AsUInt32(), 0x11uy)
                    br <- X86.Avx2.Shuffle(brLast, 0xFFuy).AsUInt16()
                    ga <- X86.Avx2.Shuffle(gaLast, 0xFFuy).AsUInt16()
                    x <- x + 8
            else
                while x + 8 <= intEnd do
                    let a = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, rowOff + x + radius, 8)).[0]
                    let b = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, rowOff + x - radius - 1, 8)).[0]
                    let dbr = X86.Avx2.Subtract((a &&& vMask).AsUInt16(), (b &&& vMask).AsUInt16())
                    let dga = X86.Avx2.Subtract(((a >>> 8) &&& vMask).AsUInt16(), ((b >>> 8) &&& vMask).AsUInt16())
                    let brs = X86.Avx2.Add(br, blurPrefix8 dbr)
                    let gas = X86.Avx2.Add(ga, blurPrefix8 dga)
                    let outPx = (blurAvg16Low vMagic shift brs).AsUInt32() ||| ((blurAvg16Low vMagic shift gas).AsUInt32() <<< 8)
                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(dst, rowOff + x, 8)).[0] <- outPx
                    let brLast = X86.Avx2.Permute2x128(brs.AsUInt32(), brs.AsUInt32(), 0x11uy)
                    let gaLast = X86.Avx2.Permute2x128(gas.AsUInt32(), gas.AsUInt32(), 0x11uy)
                    br <- X86.Avx2.Shuffle(brLast, 0xFFuy).AsUInt16()
                    ga <- X86.Avx2.Shuffle(gaLast, 0xFFuy).AsUInt16()
                    x <- x + 8
            let br32 = Vector256.GetElement(br.AsUInt32(), 0)
            let ga32 = Vector256.GetElement(ga.AsUInt32(), 0)
            bSum <- int (br32 &&& 0xFFFFu)
            rSum <- int (br32 >>> 16)
            gSum <- int (ga32 &&& 0xFFFFu)
            aSum <- int (ga32 >>> 16)
        while x < w do
            let ac = src.[rowOff + min (w - 1) (x + radius)]
            let rc = src.[rowOff + max 0 (x - radius - 1)]
            bSum <- bSum + int (ac &&& 0xFFu) - int (rc &&& 0xFFu)
            gSum <- gSum + int ((ac >>> 8) &&& 0xFFu) - int ((rc >>> 8) &&& 0xFFu)
            rSum <- rSum + int ((ac >>> 16) &&& 0xFFu) - int ((rc >>> 16) &&& 0xFFu)
            aSum <- aSum + int (ac >>> 24) - int (rc >>> 24)
            dst.[rowOff + x] <- blurAverage scale bSum gSum rSum aSum
            x <- x + 1
#endif

    let boxBlurHInto (src: uint32[]) (dst: uint32[]) (w: int) (h: int) (radius: int) =
        if radius <= 0 then
            if not (obj.ReferenceEquals(src, dst)) then
                System.Array.Copy(src, 0, dst, 0, w * h)
        else
            let scale = blurReciprocal radius
#if !RBT && !FABLE_COMPILER
            let packed =
                X86.Avx2.IsSupported && Vector256.IsHardwareAccelerated
                && radius >= 1 && radius <= 127
                && w >= 8 && not (obj.ReferenceEquals(src, dst))
#endif
            let blurRow rowOff =
                let mutable rSum = 0
                let mutable gSum = 0
                let mutable bSum = 0
                let mutable aSum = 0
                for kx = -radius to radius do
                    let sx = max 0 (min (w - 1) kx)
                    let c = src.[rowOff + sx]
                    rSum <- rSum + int (Pixel.r c)
                    gSum <- gSum + int (Pixel.g c)
                    bSum <- bSum + int (Pixel.b c)
                    aSum <- aSum + int (Pixel.a c)
                let mutable pixel = blurAverage scale bSum gSum rSum aSum
                dst.[rowOff] <- pixel
                for x = 1 to w - 1 do
                    let addX = min (w - 1) (x + radius)
                    let remX = max 0 (x - radius - 1)
                    let ac = src.[rowOff + addX]
                    let rc = src.[rowOff + remX]
                    if ac <> rc then
                        rSum <- rSum + int (Pixel.r ac) - int (Pixel.r rc)
                        gSum <- gSum + int (Pixel.g ac) - int (Pixel.g rc)
                        bSum <- bSum + int (Pixel.b ac) - int (Pixel.b rc)
                        aSum <- aSum + int (Pixel.a ac) - int (Pixel.a rc)
                        pixel <- blurAverage scale bSum gSum rSum aSum
                    dst.[rowOff + x] <- pixel
            for y = 0 to h - 1 do
                let offset = y * w
#if !RBT && !FABLE_COMPILER
                // A flat-sided shadow often has hundreds of identical rows.
                if y > 0 && w >= 32 && not (obj.ReferenceEquals(src,dst))
                   && System.MemoryExtensions.SequenceEqual<uint32>(
                        System.ReadOnlySpan<uint32>(src, offset - w, w),
                        System.ReadOnlySpan<uint32>(src, offset, w)) then
                    System.Array.Copy(dst, offset - w, dst, offset, w)
                elif packed then
                    blurRowPacked src dst offset w radius scale
                else
#endif
                    blurRow offset

#if !RBT && !FABLE_COMPILER
    let private blurColSumBr = new System.Threading.ThreadLocal<uint32[]>(fun () -> [||])
    let private blurColSumGa = new System.Threading.ThreadLocal<uint32[]>(fun () -> [||])

    // Row-major vertical blur using two TLS running-sum rows (sumBr, sumGa) and exact
    // 16-bit Granlund-Montgomery vpmulhuw division. Eliminates 4KB L1D set aliasing at w=1024.
    let private blurColumnsRowMajor (src: uint32[]) (dst: uint32[]) (w: int) (h: int) (radius: int) (outY0: int) (outY1: int) =
        let mutable sumBr = blurColSumBr.Value
        if sumBr.Length < w then
            sumBr <- Array.zeroCreate<uint32> w
            blurColSumBr.Value <- sumBr
        let mutable sumGa = blurColSumGa.Value
        if sumGa.Length < w then
            sumGa <- Array.zeroCreate<uint32> w
            blurColSumGa.Value <- sumGa
        let struct (useHigh, magic, shift) = blurDiv16Params radius
        let scale = blurReciprocal radius
        let vMask = Vector256.Create(0x00FF00FFu)
        let vMagic = Vector256.Create(magic)
        let limit = w - (w &&& 7)
        // Initialize running sums at row outY0 with clamped window [outY0 - radius .. outY0 + radius].
        let lo = outY0 - radius
        let hi = outY0 + radius
        let syStart = max 0 lo
        let syEnd = min (h - 1) hi
        for sy = syStart to syEnd do
            let mult =
                1
                + (if sy = 0 && lo < 0 then -lo else 0)
                + (if sy = h - 1 && hi >= h then hi - (h - 1) else 0)
            let vMult = Vector256.Create(uint16 mult)
            let uMult = uint32 mult
            let rowOff = sy * w
            let mutable x = 0
            if sy = syStart then
                while x < limit do
                    let c = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, rowOff + x, 8)).[0]
                    let br = X86.Avx2.MultiplyLow((c &&& vMask).AsUInt16(), vMult).AsUInt32()
                    let ga = X86.Avx2.MultiplyLow(((c >>> 8) &&& vMask).AsUInt16(), vMult).AsUInt32()
                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumBr, x, 8)).[0] <- br
                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumGa, x, 8)).[0] <- ga
                    x <- x + 8
                while x < w do
                    let c = src.[rowOff + x]
                    sumBr.[x] <- (c &&& 0x00FF00FFu) * uMult
                    sumGa.[x] <- ((c >>> 8) &&& 0x00FF00FFu) * uMult
                    x <- x + 1
            else
                while x < limit do
                    let c = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, rowOff + x, 8)).[0]
                    let sb = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumBr, x, 8)).[0].AsUInt16()
                    let sg = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumGa, x, 8)).[0].AsUInt16()
                    let br = X86.Avx2.Add(sb, X86.Avx2.MultiplyLow((c &&& vMask).AsUInt16(), vMult)).AsUInt32()
                    let ga = X86.Avx2.Add(sg, X86.Avx2.MultiplyLow(((c >>> 8) &&& vMask).AsUInt16(), vMult)).AsUInt32()
                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumBr, x, 8)).[0] <- br
                    System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumGa, x, 8)).[0] <- ga
                    x <- x + 8
                while x < w do
                    let c = src.[rowOff + x]
                    sumBr.[x] <- sumBr.[x] + (c &&& 0x00FF00FFu) * uMult
                    sumGa.[x] <- sumGa.[x] + ((c >>> 8) &&& 0x00FF00FFu) * uMult
                    x <- x + 1
        // Emit output row outY0.
        let dst0 = outY0 * w
        let mutable x0 = 0
        if useHigh then
            while x0 < limit do
                let sb = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumBr, x0, 8)).[0].AsUInt16()
                let sg = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumGa, x0, 8)).[0].AsUInt16()
                let outPx = (blurAvg16High vMagic shift sb).AsUInt32() ||| ((blurAvg16High vMagic shift sg).AsUInt32() <<< 8)
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(dst, dst0 + x0, 8)).[0] <- outPx
                x0 <- x0 + 8
        else
            while x0 < limit do
                let sb = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumBr, x0, 8)).[0].AsUInt16()
                let sg = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumGa, x0, 8)).[0].AsUInt16()
                let outPx = (blurAvg16Low vMagic shift sb).AsUInt32() ||| ((blurAvg16Low vMagic shift sg).AsUInt32() <<< 8)
                System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(dst, dst0 + x0, 8)).[0] <- outPx
                x0 <- x0 + 8
        while x0 < w do
            let br = sumBr.[x0]
            let ga = sumGa.[x0]
            dst.[dst0 + x0] <- blurAverage scale (int (br &&& 0xFFFFu)) (int (ga &&& 0xFFFFu)) (int (br >>> 16)) (int (ga >>> 16))
            x0 <- x0 + 1
        // Slide row-by-row for outY0 + 1 .. outY1.
        for y = outY0 + 1 to outY1 do
            let addY = min (h - 1) (y + radius)
            let remY = max 0 (y - radius - 1)
            let dstOff = y * w
            if addY = remY then
                System.Array.Copy(dst, (y - 1) * w, dst, dstOff, w)
            else
                let addOff = addY * w
                let remOff = remY * w
                let mutable x = 0
                if useHigh then
                    while x < limit do
                        let a = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, addOff + x, 8)).[0]
                        let b = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, remOff + x, 8)).[0]
                        let sb0 = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumBr, x, 8)).[0].AsUInt16()
                        let sg0 = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumGa, x, 8)).[0].AsUInt16()
                        let sb = X86.Avx2.Subtract(X86.Avx2.Add(sb0, (a &&& vMask).AsUInt16()), (b &&& vMask).AsUInt16())
                        let sg = X86.Avx2.Subtract(X86.Avx2.Add(sg0, ((a >>> 8) &&& vMask).AsUInt16()), ((b >>> 8) &&& vMask).AsUInt16())
                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumBr, x, 8)).[0] <- sb.AsUInt32()
                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumGa, x, 8)).[0] <- sg.AsUInt32()
                        let outPx = (blurAvg16High vMagic shift sb).AsUInt32() ||| ((blurAvg16High vMagic shift sg).AsUInt32() <<< 8)
                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(dst, dstOff + x, 8)).[0] <- outPx
                        x <- x + 8
                else
                    while x < limit do
                        let a = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, addOff + x, 8)).[0]
                        let b = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(src, remOff + x, 8)).[0]
                        let sb0 = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumBr, x, 8)).[0].AsUInt16()
                        let sg0 = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.ReadOnlySpan<uint32>(sumGa, x, 8)).[0].AsUInt16()
                        let sb = X86.Avx2.Subtract(X86.Avx2.Add(sb0, (a &&& vMask).AsUInt16()), (b &&& vMask).AsUInt16())
                        let sg = X86.Avx2.Subtract(X86.Avx2.Add(sg0, ((a >>> 8) &&& vMask).AsUInt16()), ((b >>> 8) &&& vMask).AsUInt16())
                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumBr, x, 8)).[0] <- sb.AsUInt32()
                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(sumGa, x, 8)).[0] <- sg.AsUInt32()
                        let outPx = (blurAvg16Low vMagic shift sb).AsUInt32() ||| ((blurAvg16Low vMagic shift sg).AsUInt32() <<< 8)
                        System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(System.Span<uint32>(dst, dstOff + x, 8)).[0] <- outPx
                        x <- x + 8
                while x < w do
                    let a = src.[addOff + x]
                    let b = src.[remOff + x]
                    let br = sumBr.[x] + (a &&& 0x00FF00FFu) - (b &&& 0x00FF00FFu)
                    let ga = sumGa.[x] + ((a >>> 8) &&& 0x00FF00FFu) - ((b >>> 8) &&& 0x00FF00FFu)
                    sumBr.[x] <- br
                    sumGa.[x] <- ga
                    dst.[dstOff + x] <- blurAverage scale (int (br &&& 0xFFFFu)) (int (ga &&& 0xFFFFu)) (int (br >>> 16)) (int (ga >>> 16))
                    x <- x + 1
#endif

    let boxBlurVIntoRange (src: uint32[]) (dst: uint32[]) (w: int) (h: int) (radius: int) (outY0: int) (outY1: int) =
        if outY0 > outY1 || w <= 0 || h <= 0 then ()
        elif radius <= 0 then
            if not (obj.ReferenceEquals(src, dst)) then
                System.Array.Copy(src, outY0 * w, dst, outY0 * w, (outY1 - outY0 + 1) * w)
        else
#if !RBT && !FABLE_COMPILER
            if X86.Avx2.IsSupported && Vector256.IsHardwareAccelerated
               && radius >= 1 && radius <= 127 && not (obj.ReferenceEquals(src, dst)) then
                blurColumnsRowMajor src dst w h radius outY0 outY1
            else
#endif
                let scale = blurReciprocal radius
                for x = 0 to w - 1 do
                    let mutable rSum = 0
                    let mutable gSum = 0
                    let mutable bSum = 0
                    let mutable aSum = 0
                    for ky = outY0 - radius to outY0 + radius do
                        let sy = max 0 (min (h - 1) ky)
                        let c = src.[sy * w + x]
                        rSum <- rSum + int (Pixel.r c)
                        gSum <- gSum + int (Pixel.g c)
                        bSum <- bSum + int (Pixel.b c)
                        aSum <- aSum + int (Pixel.a c)
                    let mutable pixel = blurAverage scale bSum gSum rSum aSum
                    dst.[outY0 * w + x] <- pixel
                    for y = outY0 + 1 to outY1 do
                        let addY = min (h - 1) (y + radius)
                        let remY = max 0 (y - radius - 1)
                        let ac = src.[addY * w + x]
                        let rc = src.[remY * w + x]
                        if ac <> rc then
                            rSum <- rSum + int (Pixel.r ac) - int (Pixel.r rc)
                            gSum <- gSum + int (Pixel.g ac) - int (Pixel.g rc)
                            bSum <- bSum + int (Pixel.b ac) - int (Pixel.b rc)
                            aSum <- aSum + int (Pixel.a ac) - int (Pixel.a rc)
                            pixel <- blurAverage scale bSum gSum rSum aSum
                        dst.[y * w + x] <- pixel

    let boxBlurVInto (src: uint32[]) (dst: uint32[]) (w: int) (h: int) (radius: int) =
        boxBlurVIntoRange src dst w h radius 0 (h - 1)

#if !RBT && !FABLE_COMPILER
    let private blurScratch = new System.Threading.ThreadLocal<uint32[]>(fun () -> [||])
    let private shadowScratch = new System.Threading.ThreadLocal<uint32[]>(fun () -> [||])
#endif

    // A private raster (e.g. a shadow mask) is already a writable first
    // buffer. Only filters whose input must survive need to copy it.
    let private blurInPlaceRange (pixels: uint32[]) w h radius outY0 outY1 =
        if radius > 0 then
            let blur (scratch: uint32[]) =
                boxBlurHInto pixels scratch w h radius
                boxBlurVInto scratch pixels w h radius
                boxBlurHInto pixels scratch w h radius
                boxBlurVInto scratch pixels w h radius
                boxBlurHInto pixels scratch w h radius
                boxBlurVIntoRange scratch pixels w h radius outY0 outY1
#if !RBT && !FABLE_COMPILER
            let needed = w * h
            // May be longer than w * h and hold old data. Both passes index by
            // w and h only, and each horizontal pass writes every pixel that the
            // vertical pass reads.
            if needed <= 1_048_576 then
                let mutable scratch = blurScratch.Value
                if scratch.Length < needed then
                    scratch <- Array.zeroCreate<uint32> needed
                    blurScratch.Value <- scratch
                blur scratch
            else
                let scratch = System.Buffers.ArrayPool<uint32>.Shared.Rent(needed)
                try blur scratch
                finally System.Buffers.ArrayPool<uint32>.Shared.Return(scratch)
#else
            blur (Array.zeroCreate<uint32> (w * h))
#endif

    let private blurInPlace (pixels: uint32[]) w h radius =
        blurInPlaceRange pixels w h radius 0 (h - 1)

    let boxBlur (px: uint32[]) (w: int) (h: int) (radius: int) =
        if radius <= 0 then px
        else
            let result = Array.copy px
            blurInPlace result w h radius
            result

    let applyBrightness (px: uint32[]) (factor: float) =
        let clamp v = byte (max 0 (min 255 (int (float v * factor))))
        px |> Array.map (fun c -> Pixel.pack (clamp (Pixel.b c)) (clamp (Pixel.g c)) (clamp (Pixel.r c)) (Pixel.a c))

    let applyContrast (px: uint32[]) (factor: float) =
        let adj v =
            let f = (float v / 255.0 - 0.5) * factor + 0.5
            byte (max 0 (min 255 (int (f * 255.0))))
        px |> Array.map (fun c -> Pixel.pack (adj (Pixel.b c)) (adj (Pixel.g c)) (adj (Pixel.r c)) (Pixel.a c))

    let applySaturate (px: uint32[]) (factor: float) =
        px |> Array.map (fun c ->
            let r = float (Pixel.r c) / 255.0
            let g = float (Pixel.g c) / 255.0
            let b = float (Pixel.b c) / 255.0
            let gray = 0.2126 * r + 0.7152 * g + 0.0722 * b
            let ch v = byte (max 0 (min 255 (int ((gray + (v - gray) * factor) * 255.0))))
            Pixel.pack (ch b) (ch g) (ch r) (Pixel.a c))

    let applyGrayscale (px: uint32[]) (factor: float) =
        px |> Array.map (fun c ->
            let a = float (Pixel.a c) / 255.0
            if a < 1e-10 then c
            else
                let r = float (Pixel.r c) / a / 255.0
                let g = float (Pixel.g c) / a / 255.0
                let b = float (Pixel.b c) / a / 255.0
                let gray = 0.2126 * r + 0.7152 * g + 0.0722 * b
                let mix v = gray + (v - gray) * (1.0 - factor)
                let ch v = byte (max 0 (min 255 (int (mix v * a * 255.0))))
                Pixel.pack (ch b) (ch g) (ch r) (Pixel.a c))

    let applySepia (px: uint32[]) (factor: float) =
        px |> Array.map (fun c ->
            let a = float (Pixel.a c) / 255.0
            if a < 1e-10 then c
            else
                let r = float (Pixel.r c) / a / 255.0
                let g = float (Pixel.g c) / a / 255.0
                let b = float (Pixel.b c) / a / 255.0
                let sr = min 1.0 (0.393 * r + 0.769 * g + 0.189 * b)
                let sg = min 1.0 (0.349 * r + 0.686 * g + 0.168 * b)
                let sb = min 1.0 (0.272 * r + 0.534 * g + 0.131 * b)
                let mr = r + (sr - r) * factor
                let mg = g + (sg - g) * factor
                let mb = b + (sb - b) * factor
                let ch v = byte (max 0 (min 255 (int (v * a * 255.0))))
                Pixel.pack (ch mb) (ch mg) (ch mr) (Pixel.a c))

    let applyInvert (px: uint32[]) (factor: float) =
        px |> Array.map (fun c ->
            let a = float (Pixel.a c) / 255.0
            if a < 1e-10 then c
            else
                let r = float (Pixel.r c) / a / 255.0
                let g = float (Pixel.g c) / a / 255.0
                let b = float (Pixel.b c) / a / 255.0
                let inv v = v * (1.0 - factor) + (1.0 - v) * factor
                let ch v = byte (max 0 (min 255 (int (inv v * a * 255.0))))
                Pixel.pack (ch b) (ch g) (ch r) (Pixel.a c))

    let applyHueRotate (px: uint32[]) (degrees: float) =
        // Rodrigues rotation matrix around (1,1,1)/sqrt(3)
        let rad = degrees * System.Math.PI / 180.0
        let cosA = cos rad
        let sinA = sin rad
        let oneMinusCos = 1.0 - cosA
        let k = 1.0 / 3.0 // (1/sqrt(3))^2
        let sq3 = 1.0 / sqrt 3.0
        // Rotation matrix: R = I*cos + (1-cos)*kkT + sin*K
        let r00 = cosA + oneMinusCos * k
        let r01 = oneMinusCos * k - sinA * sq3
        let r02 = oneMinusCos * k + sinA * sq3
        let r10 = oneMinusCos * k + sinA * sq3
        let r11 = cosA + oneMinusCos * k
        let r12 = oneMinusCos * k - sinA * sq3
        let r20 = oneMinusCos * k - sinA * sq3
        let r21 = oneMinusCos * k + sinA * sq3
        let r22 = cosA + oneMinusCos * k
        px |> Array.map (fun c ->
            let a = float (Pixel.a c) / 255.0
            if a < 1e-10 then c
            else
                let r = float (Pixel.r c) / a / 255.0
                let g = float (Pixel.g c) / a / 255.0
                let b = float (Pixel.b c) / a / 255.0
                let nr = max 0.0 (min 1.0 (r00 * r + r01 * g + r02 * b))
                let ng = max 0.0 (min 1.0 (r10 * r + r11 * g + r12 * b))
                let nb = max 0.0 (min 1.0 (r20 * r + r21 * g + r22 * b))
                let ch v = byte (max 0 (min 255 (int (v * a * 255.0))))
                Pixel.pack (ch nb) (ch ng) (ch nr) (Pixel.a c))

    let applyOpacityFilter (px: uint32[]) (factor: float) =
        px |> Array.map (fun c ->
            let ca = Pixel.a c
            let na = byte (max 0 (min 255 (int (float ca * factor))))
            let scale = if ca > 0uy then float na / float ca else 0.0
            Pixel.pack (byte (float (Pixel.b c) * scale)) (byte (float (Pixel.g c) * scale)) (byte (float (Pixel.r c) * scale)) na)

    let applyFilter (w: int) (h: int) (px: uint32[]) (f: Filter) =
        match f with
        | Blur radius -> boxBlur px w h radius
        | Brightness factor -> applyBrightness px factor
        | Contrast factor -> applyContrast px factor
        | Saturate factor -> applySaturate px factor
        | Grayscale factor -> applyGrayscale px factor
        | Sepia factor -> applySepia px factor
        | Invert factor -> applyInvert px factor
        | HueRotate degrees -> applyHueRotate px degrees
        | OpacityFilter factor -> applyOpacityFilter px factor
        | Custom pass -> pass w h px
        | DropShadow (dx, dy, blurRadius, shadowColor) ->
            // Build shadow from content alpha, offset, blur
            let shadow = Array.zeroCreate<uint32> (w * h)
            for y = 0 to h - 1 do
                for x = 0 to w - 1 do
                    let sx = x - int dx
                    let sy = y - int dy
                    if sx >= 0 && sx < w && sy >= 0 && sy < h then
                        let srcA = Pixel.a px.[sy * w + sx]
                        if srcA > 0uy then
                            let a = float srcA / 255.0 * float shadowColor.A / 255.0
                            shadow.[y * w + x] <- Pixel.fromColorPremul (Color.rgba shadowColor.R shadowColor.G shadowColor.B (byte (a * 255.0)))
            blurInPlace shadow w h blurRadius
            // Composite: shadow behind content
            for i = 0 to w * h - 1 do
                if Pixel.a px.[i] > 0uy then
                    shadow.[i] <- blendPx px.[i] shadow.[i]
            shadow

    let applyFilters (w: int) (h: int) (filters: Filter list) (px: uint32[]) =
        filters |> List.fold (fun acc f -> applyFilter w h acc f) px

    // The caller gives up px, so a leading blur can overwrite it.
    let private applyFiltersOwned (w: int) (h: int) (filters: Filter list) (px: uint32[]) =
        match filters with
        | Blur radius :: rest ->
            blurInPlace px w h radius
            applyFilters w h rest px
        | _ -> applyFilters w h filters px

    // Scan inward from the edges; pixels already inside the bounds cannot
    // extend them and need not be read.
    let private tryAlphaBoundsIn (fb: Framebuffer) (bx0: int) (by0: int) (bx1: int) (by1: int) =
        let px = fb.Pixels
        let w = fb.W
        let x0 = max 0 bx0
        let y0 = max 0 by0
        let x1 = min (w - 1) bx1
        let y1 = min (fb.H - 1) by1
        if x1 < x0 || y1 < y0 then None
        else
            let mutable minY = -1
            let mutable maxY = -1
            let mutable minX = x1 + 1
            let mutable maxX = x0 - 1
            let mutable y = y0
            while y <= y1 && minY < 0 do
                let row = y * w
                let mutable x = x0
                while x <= x1 && Pixel.a px.[row + x] = 0uy do x <- x + 1
                if x <= x1 then
                    minY <- y
                    minX <- x
                    let mutable rx = x1
                    while rx > x && Pixel.a px.[row + rx] = 0uy do rx <- rx - 1
                    maxX <- rx
                y <- y + 1
            if minY < 0 then None
            else
                y <- y1
                while y >= minY && maxY < 0 do
                    let row = y * w
                    let mutable x = x0
                    while x <= x1 && Pixel.a px.[row + x] = 0uy do x <- x + 1
                    if x <= x1 then
                        maxY <- y
                        if x < minX then minX <- x
                        let mutable rx = x1
                        while rx > maxX && Pixel.a px.[row + rx] = 0uy do rx <- rx - 1
                        if rx > maxX then maxX <- rx
                    y <- y - 1
                for yy = minY + 1 to maxY - 1 do
                    let row = yy * w
                    let mutable x = x0
                    while x < minX do
                        if Pixel.a px.[row + x] > 0uy then minX <- x
                        x <- x + 1
                    x <- x1
                    while x > maxX do
                        if Pixel.a px.[row + x] > 0uy then maxX <- x
                        x <- x - 1
                Some (minX, minY, maxX, maxY)

    let private tryAlphaBounds (fb: Framebuffer) =
        let px = fb.Pixels
        let w = fb.W
        let mutable first = 0
        let mutable last = w * fb.H - 1
        while first <= last && Pixel.a px.[first] = 0uy do first <- first + 1
        if first > last then None
        else
            while Pixel.a px.[last] = 0uy do last <- last - 1
            let minY = first / w
            let maxY = last / w
            let mutable minX = first - minY * w
            let mutable maxX = last - maxY * w
            for y = minY to maxY do
                let row = y * w
                let mutable x = 0
                while x < minX do
                    if Pixel.a px.[row + x] > 0uy then minX <- x
                    x <- x + 1
                x <- w - 1
                while x > maxX do
                    if Pixel.a px.[row + x] > 0uy then maxX <- x
                    x <- x - 1
            Some (minX, minY, maxX, maxY)

#if !RBT && !FABLE_COMPILER
    let private clearSubRect (fb: Framebuffer) (bx0: int) (by0: int) (bx1: int) (by1: int) =
        let x0 = max 0 bx0
        let y0 = max 0 by0
        let x1 = min (fb.W - 1) bx1
        let y1 = min (fb.H - 1) by1
        let cw = x1 - x0 + 1
        let ch = y1 - y0 + 1
        if cw > 0 && ch > 0 then
            if cw = fb.W then
                fb.Pixels.Slice(y0 * fb.W, ch * cw).Clear()
            else
                let px = fb.Pixels
                let w = fb.W
                for y = y0 to y1 do
                    px.Slice(y * w + x0, cw).Clear()

    let private opacityFilterLuts =
        new System.Threading.ThreadLocal<byte[] * float[]>(fun () ->
            Array.zeroCreate<byte> 256, Array.zeroCreate<float> 256)
#endif

    let private filterExpansion (filters: Filter list) =
        let mutable expansion = 0
        let mutable requiresFullFrame = false
        for filter in filters do
            match filter with
            | Blur radius ->
                expansion <- expansion + max 0 (radius * 3)
            | DropShadow (dx, dy, blurRadius, _) ->
                let offset = int (ceil (max (abs dx) (abs dy)))
                expansion <- expansion + offset + max 0 (blurRadius * 3)
            | Custom _ ->
                requiresFullFrame <- true
            | _ -> ()
        if requiresFullFrame then None else Some expansion

#if !RBT && !FABLE_COMPILER
    let private compilePointwiseFilter (f: Filter) : uint32 -> uint32 =
        match f with
        | Brightness factor ->
            let lut = Array.zeroCreate<byte> 256
            for v = 0 to 255 do
                lut.[v] <- byte (max 0 (min 255 (int (float v * factor))))
            fun c ->
                Pixel.pack lut.[int (Pixel.b c)] lut.[int (Pixel.g c)] lut.[int (Pixel.r c)] (Pixel.a c)
        | Contrast factor ->
            let lut = Array.zeroCreate<byte> 256
            for v = 0 to 255 do
                let fv = (float v / 255.0 - 0.5) * factor + 0.5
                lut.[v] <- byte (max 0 (min 255 (int (fv * 255.0))))
            fun c ->
                Pixel.pack lut.[int (Pixel.b c)] lut.[int (Pixel.g c)] lut.[int (Pixel.r c)] (Pixel.a c)
        | Saturate factor ->
            fun c ->
                let r = float (Pixel.r c) / 255.0
                let g = float (Pixel.g c) / 255.0
                let b = float (Pixel.b c) / 255.0
                let gray = 0.2126 * r + 0.7152 * g + 0.0722 * b
                let ch v = byte (max 0 (min 255 (int ((gray + (v - gray) * factor) * 255.0))))
                Pixel.pack (ch b) (ch g) (ch r) (Pixel.a c)
        | Grayscale factor ->
            fun c ->
                let a = float (Pixel.a c) / 255.0
                if a < 1e-10 then c
                else
                    let r = float (Pixel.r c) / a / 255.0
                    let g = float (Pixel.g c) / a / 255.0
                    let b = float (Pixel.b c) / a / 255.0
                    let gray = 0.2126 * r + 0.7152 * g + 0.0722 * b
                    let mix v = gray + (v - gray) * (1.0 - factor)
                    let ch v = byte (max 0 (min 255 (int (mix v * a * 255.0))))
                    Pixel.pack (ch b) (ch g) (ch r) (Pixel.a c)
        | Sepia factor ->
            fun c ->
                let a = float (Pixel.a c) / 255.0
                if a < 1e-10 then c
                else
                    let r = float (Pixel.r c) / a / 255.0
                    let g = float (Pixel.g c) / a / 255.0
                    let b = float (Pixel.b c) / a / 255.0
                    let sr = min 1.0 (0.393 * r + 0.769 * g + 0.189 * b)
                    let sg = min 1.0 (0.349 * r + 0.686 * g + 0.168 * b)
                    let sb = min 1.0 (0.272 * r + 0.534 * g + 0.131 * b)
                    let mr = r + (sr - r) * factor
                    let mg = g + (sg - g) * factor
                    let mb = b + (sb - b) * factor
                    let ch v = byte (max 0 (min 255 (int (v * a * 255.0))))
                    Pixel.pack (ch mb) (ch mg) (ch mr) (Pixel.a c)
        | Invert factor ->
            fun c ->
                let a = float (Pixel.a c) / 255.0
                if a < 1e-10 then c
                else
                    let r = float (Pixel.r c) / a / 255.0
                    let g = float (Pixel.g c) / a / 255.0
                    let b = float (Pixel.b c) / a / 255.0
                    let inv v = v * (1.0 - factor) + (1.0 - v) * factor
                    let ch v = byte (max 0 (min 255 (int (inv v * a * 255.0))))
                    Pixel.pack (ch b) (ch g) (ch r) (Pixel.a c)
        | HueRotate degrees ->
            let rad = degrees * System.Math.PI / 180.0
            let cosA = cos rad
            let sinA = sin rad
            let oneMinusCos = 1.0 - cosA
            let k = 1.0 / 3.0
            let sq3 = 1.0 / sqrt 3.0
            let r00 = cosA + oneMinusCos * k
            let r01 = oneMinusCos * k - sinA * sq3
            let r02 = oneMinusCos * k + sinA * sq3
            let r10 = oneMinusCos * k + sinA * sq3
            let r11 = cosA + oneMinusCos * k
            let r12 = oneMinusCos * k - sinA * sq3
            let r20 = oneMinusCos * k - sinA * sq3
            let r21 = oneMinusCos * k + sinA * sq3
            let r22 = cosA + oneMinusCos * k
            fun c ->
                let a = float (Pixel.a c) / 255.0
                if a < 1e-10 then c
                else
                    let r = float (Pixel.r c) / a / 255.0
                    let g = float (Pixel.g c) / a / 255.0
                    let b = float (Pixel.b c) / a / 255.0
                    let nr = max 0.0 (min 1.0 (r00 * r + r01 * g + r02 * b))
                    let ng = max 0.0 (min 1.0 (r10 * r + r11 * g + r12 * b))
                    let nb = max 0.0 (min 1.0 (r20 * r + r21 * g + r22 * b))
                    let ch v = byte (max 0 (min 255 (int (v * a * 255.0))))
                    Pixel.pack (ch nb) (ch ng) (ch nr) (Pixel.a c)
        | OpacityFilter factor ->
            fun c ->
                let ca = Pixel.a c
                let na = byte (max 0 (min 255 (int (float ca * factor))))
                let scale = if ca > 0uy then float na / float ca else 0.0
                Pixel.pack (byte (float (Pixel.b c) * scale)) (byte (float (Pixel.g c) * scale)) (byte (float (Pixel.r c) * scale)) na
        | _ -> id

    // 2D-cropped, pooled, in-place BackdropFilter execution for non-Custom filter chains.
    // When mask is null, applies unconditionally over [mx0..mx1] x [my0..my1] (zero-mask rect fast path).
    // When mask is non-null, reads mask at (y - maskY0) * maskW + (x - maskX0).
    let private filterBackdropInRect (fb: Framebuffer) (filters: Filter list) (pad: int)
                                     (mx0: int) (my0: int) (mx1: int) (my1: int)
                                     (maskX0: int) (maskY0: int) (maskW: int) (mask: byte[]) =
        let arr = filters |> List.toArray
        let mutable lastSpatial = -1
        for i = 0 to arr.Length - 1 do
            match arr.[i] with
            | Blur _ | DropShadow _ -> lastSpatial <- i
            | _ -> ()
        let pixels = fb.Pixels
        if lastSpatial < 0 then
            // Pure point-wise chain: zero crop buffer allocation; transform masked pixels in place.
            let tailFns = arr |> Array.map compilePointwiseFilter
            if isNull mask then
                for y = my0 to my1 do
                    let row = y * fb.W
                    for x = mx0 to mx1 do
                        let mutable p = pixels.[row + x]
                        for k = 0 to tailFns.Length - 1 do
                            p <- tailFns.[k] p
                        pixels.[row + x] <- p
            else
                for y = my0 to my1 do
                    let row = y * fb.W
                    let mRow = (y - maskY0) * maskW - maskX0
                    for x = mx0 to mx1 do
                        if mask.[mRow + x] > 0uy then
                            let mutable p = pixels.[row + x]
                            for k = 0 to tailFns.Length - 1 do
                                p <- tailFns.[k] p
                            pixels.[row + x] <- p
        else
            let cx0 = max 0 (mx0 - pad)
            let cy0 = max 0 (my0 - pad)
            let cx1 = min (fb.W - 1) (mx1 + pad)
            let cy1 = min (fb.H - 1) (my1 + pad)
            let cw = cx1 - cx0 + 1
            let ch = cy1 - cy0 + 1
            let len = cw * ch
            let outY0 = my0 - cy0
            let outY1 = my1 - cy0
            let tailFns =
                if lastSpatial + 1 < arr.Length then
                    Array.init (arr.Length - lastSpatial - 1) (fun i -> compilePointwiseFilter arr.[lastSpatial + 1 + i])
                else [||]
            let bufA = System.Buffers.ArrayPool<uint32>.Shared.Rent(len)
            let mutable bufB : uint32[] = null
            try
                // Copy 2D crop row-by-row.
                if cw = fb.W then
                    pixels.Slice(cy0 * fb.W, len).CopyTo(System.Span<uint32>(bufA, 0, len))
                else
                    for y = 0 to ch - 1 do
                        pixels.Slice((cy0 + y) * fb.W + cx0, cw).CopyTo(System.Span<uint32>(bufA, y * cw, cw))
                let mutable cur = bufA
                for i = 0 to lastSpatial do
                    let isLast = (i = lastSpatial)
                    match arr.[i] with
                    | Blur radius ->
                        if isLast then
                            blurInPlaceRange cur cw ch radius outY0 outY1
                        else
                            blurInPlace cur cw ch radius
                    | DropShadow (dx, dy, blurRadius, shadowColor) ->
                        if isNull bufB then
                            bufB <- System.Buffers.ArrayPool<uint32>.Shared.Rent(len)
                        let shadow = if obj.ReferenceEquals(cur, bufA) then bufB else bufA
                        System.Array.Clear(shadow, 0, len)
                        let idxOffset = int dx
                        let idyOffset = int dy
                        for y = 0 to ch - 1 do
                            let sy = y - idyOffset
                            if sy >= 0 && sy < ch then
                                let srcRow = sy * cw
                                let dstRow = y * cw
                                for x = 0 to cw - 1 do
                                    let sx = x - idxOffset
                                    if sx >= 0 && sx < cw then
                                        let srcA = Pixel.a cur.[srcRow + sx]
                                        if srcA > 0uy then
                                            let a = float srcA / 255.0 * float shadowColor.A / 255.0
                                            shadow.[dstRow + x] <- Pixel.fromColorPremul (Color.rgba shadowColor.R shadowColor.G shadowColor.B (byte (a * 255.0)))
                        if isLast then
                            blurInPlaceRange shadow cw ch blurRadius outY0 outY1
                            let pStart = outY0 * cw
                            let pEnd = (outY1 + 1) * cw - 1
                            for p = pStart to pEnd do
                                if Pixel.a cur.[p] > 0uy then
                                    shadow.[p] <- blendPx cur.[p] shadow.[p]
                        else
                            blurInPlace shadow cw ch blurRadius
                            for p = 0 to len - 1 do
                                if Pixel.a cur.[p] > 0uy then
                                    shadow.[p] <- blendPx cur.[p] shadow.[p]
                        cur <- shadow
                    | f ->
                        let fn = compilePointwiseFilter f
                        for p = 0 to len - 1 do
                            cur.[p] <- fn cur.[p]
                // Write back only [mx0..mx1] x [my0..my1], applying trailing point-wise filters on masked pixels only.
                let mw = mx1 - mx0 + 1
                let sx0 = mx0 - cx0
                if isNull mask then
                    if tailFns.Length = 0 then
                        for y = my0 to my1 do
                            let srcOff = (y - cy0) * cw + sx0
                            let dstOff = y * fb.W + mx0
                            System.Span<uint32>(cur, srcOff, mw).CopyTo(pixels.Slice(dstOff, mw))
                    else
                        for y = my0 to my1 do
                            let srcRow = (y - cy0) * cw - cx0
                            let dstRow = y * fb.W
                            for x = mx0 to mx1 do
                                let mutable p = cur.[srcRow + x]
                                for k = 0 to tailFns.Length - 1 do
                                    p <- tailFns.[k] p
                                pixels.[dstRow + x] <- p
                else
                    if tailFns.Length = 0 then
                        for y = my0 to my1 do
                            let srcRow = (y - cy0) * cw - cx0
                            let dstRow = y * fb.W
                            let mRow = (y - maskY0) * maskW - maskX0
                            for x = mx0 to mx1 do
                                if mask.[mRow + x] > 0uy then
                                    pixels.[dstRow + x] <- cur.[srcRow + x]
                    else
                        for y = my0 to my1 do
                            let srcRow = (y - cy0) * cw - cx0
                            let dstRow = y * fb.W
                            let mRow = (y - maskY0) * maskW - maskX0
                            for x = mx0 to mx1 do
                                if mask.[mRow + x] > 0uy then
                                    let mutable p = cur.[srcRow + x]
                                    for k = 0 to tailFns.Length - 1 do
                                        p <- tailFns.[k] p
                                    pixels.[dstRow + x] <- p
            finally
                if not (isNull bufB) then
                    System.Buffers.ArrayPool<uint32>.Shared.Return(bufB)
                System.Buffers.ArrayPool<uint32>.Shared.Return(bufA)

    let private filterBackdropRect (fb: Framebuffer) (filters: Filter list) (pad: int) (rx0: int) (ry0: int) (rx1: int) (ry1: int) =
        filterBackdropInRect fb filters pad rx0 ry0 rx1 ry1 0 0 0 null

    let private filterBackdropMasked (fb: Framebuffer) (filters: Filter list) (pad: int)
                                     (mx0: int) (my0: int) (mx1: int) (my1: int)
                                     (maskX0: int) (maskY0: int) (maskW: int) (mask: byte[]) =
        filterBackdropInRect fb filters pad mx0 my0 mx1 my1 maskX0 maskY0 maskW mask
#endif

    // A horizontal band (for example a fixed toolbar) only needs the rows
    // reached by the filter kernels. Custom passes observe the entire surface.
    let private filterBackdrop (fb: Framebuffer) filters (mask: byte[]) =
#if !RBT && !FABLE_COMPILER
        match filterExpansion filters with
        | Some pad when pad >= 0 ->
            let mutable first = 0
            let mutable last = mask.Length - 1
            while first <= last && mask.[first] = 0uy do first <- first + 1
            while last >= first && mask.[last] = 0uy do last <- last - 1
            if first <= last then
                let my0 = first / fb.W
                let my1 = last / fb.W
                let mutable mx0 = fb.W
                let mutable mx1 = -1
                for y = my0 to my1 do
                    let row = y * fb.W
                    let mutable x = 0
                    while x < mx0 && mask.[row + x] = 0uy do x <- x + 1
                    if x < mx0 then mx0 <- x
                    let mutable rx = fb.W - 1
                    while rx > mx1 && mask.[row + rx] = 0uy do rx <- rx - 1
                    if rx > mx1 then mx1 <- rx
                if mx0 <= mx1 then
                    filterBackdropMasked fb filters pad mx0 my0 mx1 my1 0 0 fb.W mask
        | _ ->
            let snapshot = Framebuffer.snapshot fb
            let filtered = applyFiltersOwned fb.W fb.H filters snapshot
            let pixels = fb.Pixels
            for i = 0 to mask.Length - 1 do
                if mask.[i] > 0uy then pixels.[i] <- filtered.[i]
#else
        let mutable first = 0
        let mutable last = mask.Length - 1
        let mutable rows = fb.H
        match filterExpansion filters with
        | Some pad when pad >= 0 && pad < fb.H ->
            while first <= last && mask.[first] = 0uy do first <- first + 1
            while last >= first && mask.[last] = 0uy do last <- last - 1
            if first <= last then
                let top = max 0 (first / fb.W - pad)
                let bottom = min (fb.H - 1) (last / fb.W + pad)
                rows <- bottom - top + 1
                first <- top * fb.W
                last <- (bottom + 1) * fb.W - 1
            else rows <- 0
        | _ -> ()
        if rows > 0 then
            let len = fb.W * rows
            let snapshot =
                if rows = fb.H then Framebuffer.snapshot fb
                else
                    let crop = Array.zeroCreate<uint32> len
                    Framebuffer.blit fb first (Framebuffer.ofArray crop fb.W rows) 0 crop.Length
                    crop
            let filtered = applyFiltersOwned fb.W rows filters snapshot
            let pixels = fb.Pixels
            for i = first to last do
                if mask.[i] > 0uy then pixels.[i] <- filtered.[i - first]
#endif

    let private compositeFilteredLayerIn (fb: Framebuffer) (filters: Filter list) (tmp: Framebuffer)
                                         (bx0: int) (by0: int) (bx1: int) (by1: int) =
        let fpx = fb.Pixels
        match filters with
#if !RBT && !FABLE_COMPILER
        | [ OpacityFilter factor ] ->
            let naLut, scaleLut = opacityFilterLuts.Value
            for ca = 0 to 255 do
                let na = byte (max 0 (min 255 (int (float ca * factor))))
                naLut.[ca] <- na
                scaleLut.[ca] <- if ca > 0 then float na / float ca else 0.0
            let tpx = tmp.Pixels
            let w = tmp.W
            let x0 = max 0 bx0
            let y0 = max 0 by0
            let x1 = min (w - 1) bx1
            let y1 = min (tmp.H - 1) by1
            for y = y0 to y1 do
                let row = y * w
                for x = x0 to x1 do
                    let i = row + x
                    let c = tpx.[i]
                    let ca = int (c >>> 24)
                    if ca > 0 then
                        let na = naLut.[ca]
                        if na > 0uy then
                            let scale = scaleLut.[ca]
                            let sc = Pixel.pack (byte (float (Pixel.b c) * scale)) (byte (float (Pixel.g c) * scale)) (byte (float (Pixel.r c) * scale)) na
                            fpx.[i] <- blendPx sc fpx.[i]
#endif
        | _ ->
        match filterExpansion filters with
        | Some pad ->
            match tryAlphaBoundsIn tmp bx0 by0 bx1 by1 with
            | Some (minX, minY, maxX, maxY) ->
                let x0 = max 0 (minX - pad)
                let y0 = max 0 (minY - pad)
                let x1 = min (fb.W - 1) (maxX + pad)
                let y1 = min (fb.H - 1) (maxY + pad)
                let cw = x1 - x0 + 1
                let ch = y1 - y0 + 1
                if cw > 0 && ch > 0 then
                    let len = cw * ch
#if !RBT && !FABLE_COMPILER
                    match filters with
                    | [ Blur radius ] ->
                        let crop = System.Buffers.ArrayPool<uint32>.Shared.Rent(len)
                        try
                            let tpx = tmp.Pixels
                            let cSpan = System.Span<uint32>(crop, 0, len)
                            for y = 0 to ch - 1 do
                                tpx.Slice((y0 + y) * tmp.W + x0, cw).CopyTo(cSpan.Slice(y * cw, cw))
                            blurInPlace crop cw ch radius
                            for y = 0 to ch - 1 do
                                let srcRow = y * cw
                                let dstRow = (y0 + y) * fb.W + x0
                                for x = 0 to cw - 1 do
                                    let sc = crop.[srcRow + x]
                                    if Pixel.a sc > 0uy then
                                        fpx.[dstRow + x] <- blendPx sc fpx.[dstRow + x]
                        finally
                            System.Buffers.ArrayPool<uint32>.Shared.Return(crop)
                    | [ DropShadow (dx, dy, blurRadius, shadowColor) ] ->
                        let crop = System.Buffers.ArrayPool<uint32>.Shared.Rent(len)
                        let shadow = System.Buffers.ArrayPool<uint32>.Shared.Rent(len)
                        try
                            let tpx = tmp.Pixels
                            let cSpan = System.Span<uint32>(crop, 0, len)
                            for y = 0 to ch - 1 do
                                tpx.Slice((y0 + y) * tmp.W + x0, cw).CopyTo(cSpan.Slice(y * cw, cw))
                            System.Array.Clear(shadow, 0, len)
                            let idxOffset = int dx
                            let idyOffset = int dy
                            for y = 0 to ch - 1 do
                                let sy = y - idyOffset
                                if sy >= 0 && sy < ch then
                                    let srcRow = sy * cw
                                    let dstRow = y * cw
                                    for x = 0 to cw - 1 do
                                        let sx = x - idxOffset
                                        if sx >= 0 && sx < cw then
                                            let srcA = Pixel.a crop.[srcRow + sx]
                                            if srcA > 0uy then
                                                let a = float srcA / 255.0 * float shadowColor.A / 255.0
                                                shadow.[dstRow + x] <- Pixel.fromColorPremul (Color.rgba shadowColor.R shadowColor.G shadowColor.B (byte (a * 255.0)))
                            blurInPlace shadow cw ch blurRadius
                            for i = 0 to len - 1 do
                                if Pixel.a crop.[i] > 0uy then
                                    shadow.[i] <- blendPx crop.[i] shadow.[i]
                            for y = 0 to ch - 1 do
                                let srcRow = y * cw
                                let dstRow = (y0 + y) * fb.W + x0
                                for x = 0 to cw - 1 do
                                    let sc = shadow.[srcRow + x]
                                    if Pixel.a sc > 0uy then
                                        fpx.[dstRow + x] <- blendPx sc fpx.[dstRow + x]
                        finally
                            System.Buffers.ArrayPool<uint32>.Shared.Return(shadow)
                            System.Buffers.ArrayPool<uint32>.Shared.Return(crop)
                    | _ ->
#endif
                        let crop = Array.zeroCreate<uint32> len
                        let target = Framebuffer.ofArray crop cw ch
                        for y = 0 to ch - 1 do
                            Framebuffer.blit tmp ((y0 + y) * tmp.W + x0) target (y * cw) cw
                        let filtered = applyFiltersOwned cw ch filters crop
                        for y = 0 to ch - 1 do
                            let srcRow = y * cw
                            let dstRow = (y0 + y) * fb.W + x0
                            for x = 0 to cw - 1 do
                                let sc = filtered.[srcRow + x]
                                if Pixel.a sc > 0uy then
                                    fpx.[dstRow + x] <- blendPx sc fpx.[dstRow + x]
            | None -> ()
        | None ->
            // Custom passes observe the entire surface, even an empty one.
            let filtered = applyFiltersOwned fb.W fb.H filters (Framebuffer.snapshot tmp)
            for i = 0 to fb.Px.Length - 1 do
                let sc = filtered.[i]
                if Pixel.a sc > 0uy then
                    fpx.[i] <- blendPx sc fpx.[i]

    let private compositeFilteredLayer (fb: Framebuffer) (filters: Filter list) (tmp: Framebuffer) =
        compositeFilteredLayerIn fb filters tmp 0 0 (fb.W - 1) (fb.H - 1)

    // ── Transform-aware dispatch ──

    let transformVec (m: Matrix3x2) (x: float) (y: float) =
        (m.M11 * x + m.M21 * y + m.DX, m.M12 * x + m.M22 * y + m.DY)

    let private transformArc (m: Matrix3x2) (rx: float) (ry: float) (rot: float) (sw: bool) =
        // Flip sweep direction for reflective transforms (negative determinant)
        let det = m.M11 * m.M22 - m.M12 * m.M21
        let sw' = if det < 0.0 then not sw else sw
        // For circular arcs (rx ≈ ry), rotation is irrelevant; skip to avoid
        // floating-point artifacts from atan2 returning π for reflections
        let rot' = if abs (rx - ry) < 0.001 then rot else rot + atan2 m.M12 m.M11
        struct (rot', sw')

    let transformPathSeg (m: Matrix3x2) (seg: PathSeg) =
        let xf (v: Vec2) = Matrix3x2.transformVec2 m v
        match seg with
        | MoveTo p -> MoveTo (xf p)
        | LineTo p -> LineTo (xf p)
        | QuadTo (cp, pt) -> QuadTo (xf cp, xf pt)
        | CubicTo (c1, c2, pt) -> CubicTo (xf c1, xf c2, xf pt)
        | ArcTo (rx, ry, rot, la, sw, pt) ->
            let scale = sqrt (m.M11 * m.M11 + m.M12 * m.M12)
            let struct (rot', sw') = transformArc m (float rx) (float ry) rot sw
            ArcTo (rx * scale, ry * scale, rot', la, sw', xf pt)
        | Close -> Close

    /// flattenPath (List.map (transformPathSeg m) segs), without the
    /// intermediate segments and points.
    let private flattenTransformedPath (m: Matrix3x2) (segs: PathSeg list) =
        let point (p: Vec2) =
            let x, y = float p.X, float p.Y
            struct (m.M11 * x + m.M21 * y + m.DX, m.M12 * x + m.M22 * y + m.DY)
        let scale = sqrt (m.M11 * m.M11 + m.M12 * m.M12)
        flattenPathWith point scale (transformArc m) segs

    /// flattenStrokePath (List.map (transformPathSeg m) segs), without the
    /// intermediate transformed PathSeg list.
    let private flattenTransformedStrokePath (m: Matrix3x2) (segs: PathSeg list) =
        let point (p: Vec2) =
            let x, y = float p.X, float p.Y
            struct (m.M11 * x + m.M21 * y + m.DX, m.M12 * x + m.M22 * y + m.DY)
        let scale = sqrt (m.M11 * m.M11 + m.M12 * m.M12)
        flattenStrokePathWith point scale (transformArc m) segs

#if !RBT && !FABLE_COMPILER
    let private flattenTransformedPathToFlat (m: Matrix3x2) (segs: PathSeg list) (s: FlatPathScratch) =
        let point (p: Vec2) =
            let x, y = float p.X, float p.Y
            struct (m.M11 * x + m.M21 * y + m.DX, m.M12 * x + m.M22 * y + m.DY)
        let scale = sqrt (m.M11 * m.M11 + m.M12 * m.M12)
        flattenPathWithToFlat point scale (transformArc m) segs s

    let private flattenTransformedStrokePathToFlat (m: Matrix3x2) (segs: PathSeg list) (s: FlatPathScratch) =
        let point (p: Vec2) =
            let x, y = float p.X, float p.Y
            struct (m.M11 * x + m.M21 * y + m.DX, m.M12 * x + m.M22 * y + m.DY)
        let scale = sqrt (m.M11 * m.M11 + m.M12 * m.M12)
        flattenStrokePathWithToFlat point scale (transformArc m) segs s
#endif

    let translatePathSeg (dx: float) (dy: float) (seg: PathSeg) =
        let tf (v: Vec2) = vec2 (float v.X + dx) (float v.Y + dy)
        match seg with
        | MoveTo p -> MoveTo (tf p)
        | LineTo p -> LineTo (tf p)
        | QuadTo (cp, pt) -> QuadTo (tf cp, tf pt)
        | CubicTo (c1, c2, pt) -> CubicTo (tf c1, tf c2, tf pt)
        | ArcTo (rx, ry, rot, la, sw, pt) -> ArcTo (rx, ry, rot, la, sw, tf pt)
        | Close -> Close

    let pathBounds (segs: PathSeg list) =
        let mutable any = false
        let mutable minX = System.Double.PositiveInfinity
        let mutable minY = System.Double.PositiveInfinity
        let mutable maxX = System.Double.NegativeInfinity
        let mutable maxY = System.Double.NegativeInfinity
        let add (p: Vec2) =
            any <- true
            let x = float p.X
            let y = float p.Y
            if x < minX then minX <- x
            if y < minY then minY <- y
            if x > maxX then maxX <- x
            if y > maxY then maxY <- y
        for seg in segs do
            match seg with
            | MoveTo p
            | LineTo p -> add p
            | QuadTo (cp, pt) ->
                add cp
                add pt
            | CubicTo (c1, c2, pt) ->
                add c1
                add c2
                add pt
            | ArcTo (_, _, _, _, _, pt) -> add pt
            | Close -> ()
        if any then
            Some (int (floor minX), int (floor minY), int (ceil maxX), int (ceil maxY))
        else None

    let transformRect (m: Matrix3x2) (r: Rect) =
        let p0 = Matrix3x2.transformVec2 m r.Pos
        let p1 = Matrix3x2.transformVec2 m { X = r.Pos.X + r.Size.X; Y = r.Pos.Y }
        let p2 = Matrix3x2.transformVec2 m { X = r.Pos.X + r.Size.X; Y = r.Pos.Y + r.Size.Y }
        let p3 = Matrix3x2.transformVec2 m { X = r.Pos.X; Y = r.Pos.Y + r.Size.Y }
        (p0, p1, p2, p3)

    let transformPaint (m: Matrix3x2) (paint: Paint) =
        match paint with
        | NoPaint -> NoPaint
        | Solid _ -> paint
        | LinearGradient (p0, p1, stops, spread) ->
            LinearGradient (Matrix3x2.transformVec2 m p0, Matrix3x2.transformVec2 m p1, stops, spread)
        | RadialGradient (center, radius, stops, spread) ->
            let det = m.M11 * m.M22 - m.M12 * m.M21
            let scale = sqrt (abs det)
            RadialGradient (Matrix3x2.transformVec2 m center, radius * scale, stops, spread)
        | ConicGradient (center, angle, stops, spread) ->
            let rotAngle = atan2 m.M12 m.M11
            ConicGradient (Matrix3x2.transformVec2 m center, angle + rotAngle, stops, spread)
        | FocalRadialGradient (center, radius, focus, stops, spread) ->
            let det = m.M11 * m.M22 - m.M12 * m.M21
            let scale = sqrt (abs det)
            FocalRadialGradient (Matrix3x2.transformVec2 m center, radius * scale, Matrix3x2.transformVec2 m focus, stops, spread)
        | TilingPaint (src, xform, tileX, tileY) ->
            TilingPaint (src, Matrix3x2.multiply xform m, tileX, tileY)
        | ImagePaint (src, xform) ->
            ImagePaint (src, Matrix3x2.multiply xform m)

    /// Outline expansion after path coordinates have been transformed into device space.
    let strokeStyleInDeviceSpace (m: Matrix3x2) (style: StrokeStyle) =
        let scale = sqrt (abs (m.M11 * m.M22 - m.M12 * m.M21))
        let dashArray =
            if style.DashArray.IsEmpty || scale = 1.0 then style.DashArray
            else style.DashArray |> List.map (fun d -> d * scale)
        { style with
            Paint = transformPaint m style.Paint
            Width = if style.Width = 0.0<px> then 1.0<px> else style.Width * scale
            DashArray = dashArray
            DashOffset = style.DashOffset * scale }

    /// Outline expansion before the GL transform: compensate only exact hairlines.
    let hairlineStyleInUserSpace (m: Matrix3x2) (style: StrokeStyle) =
        if style.Width <> 0.0<px> then style
        else
            let scale = sqrt (abs (m.M11 * m.M22 - m.M12 * m.M21))
            { style with Width = if scale > 0.0 then 1.0<px> / scale else 1.0<px> }

    let roundedRectPath (r: Rect) (cr: float<px>) : PathSeg list =
        let pi = System.Math.PI
        let halfW = float r.Size.X / 2.0
        let halfH = float r.Size.Y / 2.0
        let cr = float (min cr (min (halfW * 1.0<px>) (halfH * 1.0<px>)))
        let x0 = float r.Pos.X
        let y0 = float r.Pos.Y
        let x1 = x0 + float r.Size.X
        let y1 = y0 + float r.Size.Y
        [ MoveTo (vec2 (x0 + cr) y0)
          LineTo (vec2 (x1 - cr) y0)
          ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 x1 (y0 + cr))
          LineTo (vec2 x1 (y1 - cr))
          ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x1 - cr) y1)
          LineTo (vec2 (x0 + cr) y1)
          ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 x0 (y1 - cr))
          LineTo (vec2 x0 (y0 + cr))
          ArcTo (cr * 1.0<px>, cr * 1.0<px>, 0.0, false, true, vec2 (x0 + cr) y0)
          Close ]

    let roundedRectPath4 (r: Rect) (tl: float<px>) (tr: float<px>) (br: float<px>) (bl: float<px>) : PathSeg list =
        let w = float r.Size.X
        let h = float r.Size.Y
        // CSS spec: proportionally clamp when adjacent radii exceed edge length
        let scale = min 1.0 (min (w / (float tl + float tr)) (min (w / (float bl + float br)) (min (h / (float tl + float bl)) (h / (float tr + float br)))))
        let tl = float tl * scale |> max 0.0
        let tr = float tr * scale |> max 0.0
        let br = float br * scale |> max 0.0
        let bl = float bl * scale |> max 0.0
        let x0 = float r.Pos.X
        let y0 = float r.Pos.Y
        let x1 = x0 + w
        let y1 = y0 + h
        [ MoveTo (vec2 (x0 + tl) y0)
          LineTo (vec2 (x1 - tr) y0)
          ArcTo (tr * 1.0<px>, tr * 1.0<px>, 0.0, false, true, vec2 x1 (y0 + tr))
          LineTo (vec2 x1 (y1 - br))
          ArcTo (br * 1.0<px>, br * 1.0<px>, 0.0, false, true, vec2 (x1 - br) y1)
          LineTo (vec2 (x0 + bl) y1)
          ArcTo (bl * 1.0<px>, bl * 1.0<px>, 0.0, false, true, vec2 x0 (y1 - bl))
          LineTo (vec2 x0 (y0 + tl))
          ArcTo (tl * 1.0<px>, tl * 1.0<px>, 0.0, false, true, vec2 (x0 + tl) y0)
          Close ]

    let ellipsePath (cx: float) (cy: float) (rx: float) (ry: float) : PathSeg list =
        [ MoveTo (vec2 (cx + rx) cy)
          ArcTo (rx * 1.0<px>, ry * 1.0<px>, 0.0, false, true, vec2 cx (cy + ry))
          ArcTo (rx * 1.0<px>, ry * 1.0<px>, 0.0, false, true, vec2 (cx - rx) cy)
          ArcTo (rx * 1.0<px>, ry * 1.0<px>, 0.0, false, true, vec2 cx (cy - ry))
          ArcTo (rx * 1.0<px>, ry * 1.0<px>, 0.0, false, true, vec2 (cx + rx) cy)
          Close ]

    let nearestSample (src: Framebuffer) (u: float) (v: float) : uint32 =
        let x = int (round u) |> max 0 |> min (src.W - 1)
        let y = int (round v) |> max 0 |> min (src.H - 1)
        src.Pixels.[y * src.W + x]

    // ── Path Boolean Operations (Weiler-Atherton simplified) ──

    let segmentIntersect (a0x, a0y) (a1x, a1y) (b0x, b0y) (b1x, b1y) =
        let dax = a1x - a0x
        let day = a1y - a0y
        let dbx = b1x - b0x
        let dby = b1y - b0y
        let cross = dax * dby - day * dbx
        if abs cross < 1e-10 then None
        else
            let dx = b0x - a0x
            let dy = b0y - a0y
            let tA = (dx * dby - dy * dbx) / cross
            let tB = (dx * day - dy * dax) / cross
            if tA >= 0.0 && tA <= 1.0 && tB >= 0.0 && tB <= 1.0 then
                Some (a0x + tA * dax, a0y + tA * day, tA, tB)
            else None

    let pointInPolygon (px, py) (poly: (float * float)[]) =
        let mutable inside = false
        let n = poly.Length
        let mutable j = n - 1
        for i = 0 to n - 1 do
            let (xi, yi) = poly.[i]
            let (xj, yj) = poly.[j]
            if (yi > py) <> (yj > py) && px < (xj - xi) * (py - yi) / (yj - yi) + xi then
                inside <- not inside
            j <- i
        inside

    let pathBoolOp (op: BoolOp) (segsA: PathSeg list) (segsB: PathSeg list) : PathSeg list =
        let contA = flattenPath segsA
        let contB = flattenPath segsB
        let polyA = contA |> List.collect id |> Array.ofList
        let polyB = contB |> List.collect id |> Array.ofList
        if polyA.Length < 3 || polyB.Length < 3 then
            match op with
            | Union -> segsA @ segsB
            | Intersect -> []
            | BoolDifference -> segsA
            | BoolXor -> segsA @ segsB
        else
            // Scanline-based approach: build combined paths based on inside/outside test
            let toSegs (poly: (float * float)[]) =
                if poly.Length < 2 then []
                else
                    [ yield MoveTo (vec2 (fst poly.[0]) (snd poly.[0]))
                      for i = 1 to poly.Length - 1 do
                          yield LineTo (vec2 (fst poly.[i]) (snd poly.[i]))
                      yield Close ]
            let polygonAroundCentroid (points: ResizeArray<float * float>) =
                if points.Count < 3 then []
                else
                    let mutable sx = 0.0
                    let mutable sy = 0.0
                    for i = 0 to points.Count - 1 do
                        let x, y = points.[i]
                        sx <- sx + x
                        sy <- sy + y
                    let cx = sx / float points.Count
                    let cy = sy / float points.Count
                    let angle (x, y) = atan2 (y - cy) (x - cx)
#if RBT
                    ResizeArray.sortInPlaceBy angle points
                    toSegs (points.ToArray())
#else
                    points |> Seq.sortBy angle |> Array.ofSeq |> toSegs
#endif
            let aInB = pointInPolygon polyA.[0] polyB
            let bInA = pointInPolygon polyB.[0] polyA
            match op with
            | Union ->
                // Both outlines, filling with NonZero will unite them
                (toSegs polyA) @ (toSegs polyB)
            | Intersect ->
                if aInB && bInA then toSegs polyA
                elif aInB then toSegs polyA
                elif bInA then toSegs polyB
                else
                    // Clip: collect segments of A inside B and B inside A
                    let crossings = ResizeArray<float * float>()
                    for i = 0 to polyA.Length - 1 do
                        let a0 = polyA.[i]
                        let a1 = polyA.[(i + 1) % polyA.Length]
                        for j = 0 to polyB.Length - 1 do
                            let b0 = polyB.[j]
                            let b1 = polyB.[(j + 1) % polyB.Length]
                            match segmentIntersect a0 a1 b0 b1 with
                            | Some (x, y, _, _) -> crossings.Add(x, y)
                            | None -> ()
                    if crossings.Count >= 2 then
                        // Build intersection polygon from crossing points + inside points
                        let insidePts = ResizeArray<float * float>()
                        for pt in polyA do
                            if pointInPolygon pt polyB then insidePts.Add(pt)
                        for pt in polyB do
                            if pointInPolygon pt polyA then insidePts.Add(pt)
                        for pt in crossings do insidePts.Add(pt)
                        polygonAroundCentroid insidePts
                    else []
            | BoolDifference ->
                if bInA then
                    // B is fully inside A: A outline + reversed B outline (creates hole with EvenOdd)
                    let revB = Array.rev polyB
                    (toSegs polyA) @ (toSegs revB)
                elif aInB then
                    [] // A entirely inside B, difference is empty
                else
                    // Partial overlap
                    let insidePts = ResizeArray<float * float>()
                    for pt in polyA do
                        if not (pointInPolygon pt polyB) then insidePts.Add(pt)
                    for i = 0 to polyA.Length - 1 do
                        let a0 = polyA.[i]
                        let a1 = polyA.[(i + 1) % polyA.Length]
                        for j = 0 to polyB.Length - 1 do
                            let b0 = polyB.[j]
                            let b1 = polyB.[(j + 1) % polyB.Length]
                            match segmentIntersect a0 a1 b0 b1 with
                            | Some (x, y, _, _) -> insidePts.Add(x, y)
                            | None -> ()
                    polygonAroundCentroid insidePts
            | BoolXor ->
                // XOR: both outlines with EvenOdd fill
                (toSegs polyA) @ (toSegs polyB)

    let circleToPath (center: Vec2) (radius: float<px>) (nSegs: int) =
        [ let step = 2.0 * System.Math.PI / float nSegs
          yield MoveTo (vec2 (float center.X + float radius) (float center.Y))
          for i = 1 to nSegs - 1 do
              let a = float i * step
              yield LineTo (vec2 (float center.X + float radius * cos a) (float center.Y + float radius * sin a))
          yield Close ]

    /// Detect if transformed clip path is an axis-aligned rectangle.
    /// Returns (x, y, w, h) in pixel coordinates if so.
    let tryRectClip (segs: PathSeg list) : (int * int * int * int) option =
        match segs with
        | [MoveTo p0; LineTo p1; LineTo p2; LineTo p3; Close]
        | [MoveTo p0; LineTo p1; LineTo p2; LineTo p3] ->
            let minX = min (min p0.X p1.X) (min p2.X p3.X)
            let minY = min (min p0.Y p1.Y) (min p2.Y p3.Y)
            let maxX = max (max p0.X p1.X) (max p2.X p3.X)
            let maxY = max (max p0.Y p1.Y) (max p2.Y p3.Y)
            // Each point must be at a corner of the bounding rect
            let isCorner (p: Vec2) =
                (p.X = minX || p.X = maxX) && (p.Y = minY || p.Y = maxY)
            if isCorner p0 && isCorner p1 && isCorner p2 && isCorner p3 then
                let x0 = int (floor (float minX))
                let y0 = int (floor (float minY))
                let x1 = int (ceil (float maxX))
                let y1 = int (ceil (float maxY))
                if x1 > x0 && y1 > y0 then Some (x0, y0, x1 - x0, y1 - y0)
                else None
            else None
        | _ -> None

    /// A unit-opacity transform or clip is a graphics-state wrapper, not an
    /// object boundary. A non-unit-opacity Group is an indivisible object.
    let rec transparencyObjects (cmd: Cmd) : Cmd list =
        match cmd with
        | Group (xform, opacity, children) when opacity >= 1.0 ->
            children
            |> List.collect (fun child ->
                transparencyObjects child |> List.map (fun obj -> Group (xform, 1.0, [obj])))
        | Clip (path, rule, children) ->
            children
            |> List.collect (fun child ->
                transparencyObjects child |> List.map (fun obj -> Clip (path, rule, [obj])))
        | SaveRestore children ->
            children |> List.collect (fun child ->
                transparencyObjects child |> List.map (fun obj -> Group (Matrix3x2.identity, 1.0, [obj])))
        | AntiAlias (samples, children) ->
            children |> List.collect (fun child ->
                transparencyObjects child |> List.map (fun obj -> AntiAlias (samples, [obj])))
        | _ -> [cmd]
    /// A blend mode is applied against the group's backdrop, not while
    /// rendering the object onto its initially transparent source surface.
    let rec transparencyObjectBlend cmd =
        match cmd with
        | WithShape (shape, [child]) ->
            let source, mode = transparencyObjectBlend child
            WithShape (shape, [source]), mode
        | Blend (mode, children) -> SaveRestore children, mode
        | Clip (path, rule, [child]) ->
            let source, mode = transparencyObjectBlend child
            Clip (path, rule, [source]), mode
        | Group (matrix, opacity, [child]) ->
            let source, mode = transparencyObjectBlend child
            Group (matrix, opacity, [source]), mode
        | AntiAlias (samples, [child]) ->
            let source, mode = transparencyObjectBlend child
            AntiAlias (samples, [source]), mode
        | Mask (mask, [child]) ->
            let source, mode = transparencyObjectBlend child
            Mask (mask, [source]), mode
        | _ -> cmd, Normal

    /// Both nonisolated interiors and a non-Normal group boundary need the
    /// object's actual backdrop, through graphics-state-only wrappers.
    let rec transparencyNeedsBackdrop = function
        | TransparencyGroup (isolated, _, _, mode, _, _) -> not isolated || mode <> Normal
        | ColorManagedGroup (_, isolated, _, _, mode, _, _) -> not isolated || mode <> Normal
        | ColorManagedGroup4 (_, isolated, _, _, mode, _, _) -> not isolated || mode <> Normal
        | WithShape (_, [child]) -> transparencyNeedsBackdrop child
        | WithShape (_, children) -> not children.IsEmpty
        | Group (_, opacity, [child]) when opacity >= 1.0 -> transparencyNeedsBackdrop child
        | Clip (_, _, [child])
        | SaveRestore [child]
        | AntiAlias (_, [child]) -> transparencyNeedsBackdrop child
        | _ -> false

    // Apply AA at the object dispatch rather than rendering its wrapper to an
    // empty temporary surface, so a nested group retains its backdrop.
    let rec transparencyObjectSampling samples = function
        | AntiAlias (innerSamples, [child]) -> transparencyObjectSampling innerSamples child
        | Group (matrix, opacity, [child]) when opacity >= 1.0 ->
            let innerSamples, inner = transparencyObjectSampling samples child
            innerSamples, Group (matrix, opacity, [inner])
        | Clip (path, rule, [child]) ->
            let innerSamples, inner = transparencyObjectSampling samples child
            innerSamples, Clip (path, rule, [inner])
        | child -> samples, child

    /// The candidate is the object already rendered against its proper base.
    let accumulateTransparencyCandidate (group: Framebuffer) (alpha: Framebuffer)
                                        (backdrop: Framebuffer) (candidate: Framebuffer)
                                        (source: Framebuffer) (shape: Framebuffer option)
                                        (isolated: bool) =
        let gp = group.Pixels
        let ap = alpha.Pixels
        let bp = backdrop.Pixels
        let cp = candidate.Pixels
        let sp = source.Pixels
        for i = 0 to group.Px.Length - 1 do
            let sa = int (Pixel.a sp.[i])
            let oldA = int (Pixel.a ap.[i])
            match shape with
            | None ->
                gp.[i] <- cp.[i]
                ap.[i] <- uint32 (sa + (oldA * (255 - sa) + 127) / 255) <<< 24
            | Some shapeFb ->
                let inv = 255 - int (Pixel.a shapeFb.Pixels.[i])
                let old = gp.[i]
                let basePx = if isolated then 0u else bp.[i]
                let result = cp.[i]
                let channel get =
                    byte (max 0 (min 255 (int (get result) + (int (get old) - int (get basePx)) * inv / 255)))
                gp.[i] <- Pixel.pack (channel Pixel.b) (channel Pixel.g) (channel Pixel.r) (channel Pixel.a)
                ap.[i] <- uint32 (min 255 (sa + (oldA * inv + 127) / 255)) <<< 24



    /// Accumulate one already-rendered object. Alpha is tracked separately from
    /// color because a nonisolated group contains backdrop color even where its
    /// own contribution has zero alpha.
    let accumulateTransparencyObject (group: Framebuffer) (alpha: Framebuffer)
                                     (backdrop: Framebuffer) (source: Framebuffer)
                                     (shape: Framebuffer option) (isolated: bool) (mode: BlendMode) =
        let gp = group.Pixels
        let ap = alpha.Pixels
        let bp = backdrop.Pixels
        let sp = source.Pixels
        for i = 0 to group.Px.Length - 1 do
            let src = sp.[i]
            let sa = int (Pixel.a src)
            match shape with
            | None ->
                gp.[i] <- blendWithMode mode src gp.[i]
                let oldA = int (Pixel.a ap.[i])
                let newA = sa + (oldA * (255 - sa) + 127) / 255
                ap.[i] <- uint32 newA <<< 24
            | Some shapeFb ->
                let sh = int (Pixel.a shapeFb.Pixels.[i])
                let inv = 255 - sh
                let old = gp.[i]
                let basePx = if isolated then 0u else bp.[i]
                let blended = blendWithMode mode src basePx
                let channel get =
                    max 0 (min 255 (int (get blended) + ((int (get old) - int (get basePx)) * inv) / 255)) |> byte
                gp.[i] <- Pixel.pack (channel Pixel.b) (channel Pixel.g) (channel Pixel.r) (channel Pixel.a)
                let oldA = int (Pixel.a ap.[i])
                ap.[i] <- uint32 (min 255 (sa + (oldA * inv + 127) / 255)) <<< 24

    let inline private convertedChannel alpha x =
        byte (max 0.0 (min 1.0 x) * alpha + 0.5)

    let inline private extractTransparencyChannel current backdrop inv =
        byte (max 0 (min 255 (int current - (int backdrop * inv + 127) / 255)))

    /// Framebuffer pixels are premultiplied; conversions operate on straight
    /// normalized components. Preserve the original alpha through conversion.
    let convertTransparencyPixel convert pixel =
        let a = Pixel.a pixel
        if a = 0uy then 0u
        else
            let scale = 1.0 / float a
            let struct (r, g, b) =
                convert (min 1.0 (float (Pixel.r pixel) * scale))
                        (min 1.0 (float (Pixel.g pixel) * scale))
                        (min 1.0 (float (Pixel.b pixel) * scale))
            let premultipliedAlpha = float a
            Pixel.pack (convertedChannel premultipliedAlpha b)
                       (convertedChannel premultipliedAlpha g)
                       (convertedChannel premultipliedAlpha r) a

    /// Extract the group's contribution from its original backdrop before
    /// applying group-wide opacity, soft mask and blend mode exactly once.
    let finishTransparencyGroup (destination: Framebuffer) (group: Framebuffer)
                                (alpha: Framebuffer) (mask: Framebuffer option)
                                (isolated: bool) (opacity: float) (mode: BlendMode)
                                (conversion: ColorSpaceConversion option) (groupBackdrop: Framebuffer) =
        let dp = destination.Pixels
        let gp = group.Pixels
        let ap = alpha.Pixels
        let bp = groupBackdrop.Pixels
        for i = 0 to destination.Px.Length - 1 do
            let a = int (Pixel.a ap.[i])
            if a > 0 then
                let current = gp.[i]
                let backdrop = dp.[i]
                let source =
                    if isolated then current
                    else
                        let inv = 255 - a
                        let original = bp.[i]
                        Pixel.pack
                            (extractTransparencyChannel (Pixel.b current) (Pixel.b original) inv)
                            (extractTransparencyChannel (Pixel.g current) (Pixel.g original) inv)
                            (extractTransparencyChannel (Pixel.r current) (Pixel.r original) inv)
                            (byte a)
                let source =
                    match conversion with
                    | Some value -> convertTransparencyPixel value.ToParent source
                    | None -> source
                let maskAlpha =
                    match mask with
                    | Some maskFb -> float (Pixel.a maskFb.Pixels.[i]) / 255.0
                    | None -> 1.0
                let sc = applyOpacity source (opacity * maskAlpha)
                if Pixel.a sc > 0uy then dp.[i] <- blendWithMode mode sc backdrop

#if !RBT
    // A Bezier remains in its control hull. When the baseline starts outside
    // the target, reject only if every control point lies beyond the same
    // edge, leaving a pixel for the limited darkening joins.
    let private clippedGlyph (key: FractionalGlyphKey) scale outline =
        let ox, oy = key.X + key.DX, key.Y + key.DY
        let w, h = float key.Width, float key.Height
        if ox >= 0.0 && ox < w && oy >= 0.0 && oy < h then false
        else
            let beyond (p: Vec2) =
                if oy < 0.0 then float p.Y * scale + key.Y + key.DY <= -1.0
                elif oy >= h then float p.Y * scale + key.Y + key.DY >= h + 1.0
                elif ox < 0.0 then float p.X * scale + key.X + key.DX <= -1.0
                else float p.X * scale + key.X + key.DX >= w + 1.0
            outline |> List.forall (function
                | MoveTo p | LineTo p -> beyond p
                | QuadTo (a, p) -> beyond a && beyond p
                | CubicTo (a, b, p) -> beyond a && beyond b && beyond p
                | Close -> true
                | ArcTo _ -> false)

    let private drawFractionalGlyph (fb: Framebuffer) (m: Matrix3x2) samples (run: Text.GlyphRun) glyph x y paint =
        let key =
            { FontId = Text.fontId run.Font; Glyph = glyph; Size = run.FontSize; Samples = samples
              X = x; Y = y; DX = m.DX; DY = m.DY; Width = fb.W; Height = fb.H }
        let blit bmp =
            match paint with
            | Solid c -> blitGlyphSolid fb bmp 0 0 c
            | _ -> blitGlyphPaint fb bmp 0 0 paint
        match lock glyphCacheLock (fun () -> fractionalGlyphs.TryGetValue key) with
        | true, bmp -> blit bmp
        | _ ->
            let outline = Text.glyphOutline run.Font glyph
            let scale = run.FontSize / Text.unitsPerEm run.Font
            if not outline.IsEmpty && not (clippedGlyph key scale outline) then
                // Transform each control point as it is consumed. Keep the two
                // additions separate, matching translatePathSeg then translation.
                let point (p: Vec2) =
                    struct (float p.X * scale + x + m.DX, float p.Y * scale + y + m.DY)
                let contours = flattenPathWith point scale keepArc outline |> darkenGlyph run.FontSize
                let struct (left, top, w, h) = maskBounds fb contours
                if w > 512 || h > 512 then fillGlyphAA fb contours paint samples
                elif w > 0 && h > 0 then
                    let alpha = buildMaskAA left top w h contours samples NonZero
                    match trimGlyphBitmap alpha w h left top with
                    | None -> ()
                    | Some bmp ->
                        lock glyphCacheLock (fun () ->
                            if fractionalGlyphs.TryAdd(key, bmp) then
                                fractionalOrder.Enqueue key
                                fractionalBytes <- fractionalBytes + fractionalCost bmp
                                while fractionalBytes > glyphCacheBudget do
                                    let oldest = fractionalOrder.Dequeue()
                                    let mutable evicted = Unchecked.defaultof<GlyphBitmap>
                                    fractionalGlyphs.Remove(oldest, &evicted) |> ignore
                                    fractionalBytes <- fractionalBytes - fractionalCost evicted)
                        blit bmp
#endif

#if !RBT
    type private GlyphRunScratch =
        { mutable Bmps: GlyphBitmap option[]
          mutable Hits: bool[]
          mutable DstXs: int[]
          mutable DstYs: int[]
          mutable SubXs: int[]
          mutable SubYs: int[]
          mutable GlyphIds: int[] }

    let private glyphRunScratch =
        new System.Threading.ThreadLocal<GlyphRunScratch>(fun () ->
            { Bmps = [||]; Hits = [||]; DstXs = [||]; DstYs = [||]; SubXs = [||]; SubYs = [||]; GlyphIds = [||] })

    let private ensureGlyphRunScratch (needed: int) : GlyphRunScratch =
        let s = glyphRunScratch.Value
        if s.Bmps.Length < needed then
            s.Bmps <- Array.zeroCreate<GlyphBitmap option> needed
            s.Hits <- Array.zeroCreate<bool> needed
            s.DstXs <- Array.zeroCreate<int> needed
            s.DstYs <- Array.zeroCreate<int> needed
            s.SubXs <- Array.zeroCreate<int> needed
            s.SubYs <- Array.zeroCreate<int> needed
            s.GlyphIds <- Array.zeroCreate<int> needed
        s
#endif

    let private drawGlyphs (fb: Framebuffer) (m: Matrix3x2) aaSamples (origin: Vec2) (runs: Text.GlyphRun list) paint =
        let paint' = transformPaint m paint
        if (match paint' with Solid c -> c.A = 0uy | _ -> false) then () else
        let isSolid, solidColor, solidRowOffset, solidOpaqueSrc =
            match paint' with
            | Solid c -> true, c, TextCoverage.row c * 256, Pixel.pack c.B c.G c.R 255uy
            | _ -> false, Color.black, 0, 0u
#if !RBT && !FABLE_COMPILER
        let mutable hasSolidLut = false
        let mutable solidLut : GlyphSolidLut = Unchecked.defaultof<GlyphSolidLut>
        let inline ensureSolidLut () =
            if not hasSolidLut then
                solidLut <- getGlyphSolidLut solidColor solidRowOffset solidOpaqueSrc
                hasSolidLut <- true
            solidLut
#endif
        let ox, oy = float origin.X, float origin.Y
        let oxDx = ox + m.DX
        let oyDy = oy + m.DY
        let fbW = fb.W
        let fbH = fb.H
        let fbWf = float fbW
        let fbHf = float fbH
        let pureTrans = isPureTranslation m
        let cacheSamples = if aaSamples > 0 then aaSamples else 4
        for run in runs do
            let ppem = int (round run.FontSize)
            // Outline cache keys have integral ppem; do not round a fractional
            // outline size or its ink no longer matches layout.
            let exactBitmapSize =
#if RBT
                true
#else
                match run.Font.Face with
                | Text.BitmapFace _ -> true
                | Text.OutlineFace _ -> run.FontSize = float ppem
#endif
            let useBitmapCache = pureTrans && exactBitmapSize && ppem >= 1 && ppem <= 128
#if !RBT
            let deviceSize = run.FontSize * sqrt (m.M21 * m.M21 + m.M22 * m.M22)
            let cacheFractional = not exactBitmapSize && pureTrans && ppem >= 1 && ppem <= 128
#endif
            let mutable runVisible = true
            let mutable hasBBox = false
            let mutable allInside = false
            let mutable bLeft = 0.0
            let mutable bRight = 0.0
            let mutable bTop = 0.0
            let mutable bBot = 0.0
#if !RBT
            if pureTrans && ppem >= 1 && ppem <= 128 && run.Glyphs.Length > 0 then
                match Text.tryFontBBoxV run.Font with
                | ValueSome (struct (fxMin, fyMin, fxMax, fyMax)) ->
                    let s = run.FontSize / Text.unitsPerEm run.Font
                    let pad = 4.0
                    let bl = float fxMin * s - pad
                    let br = float fxMax * s + pad
                    let bt = float fyMax * s + pad
                    let bb = float fyMin * s - pad
                    let glyphs = run.Glyphs
                    let mutable minGX = glyphs.[0].X
                    let mutable maxGX = minGX
                    let mutable minGY = glyphs.[0].Y
                    let mutable maxGY = minGY
                    for i = 1 to glyphs.Length - 1 do
                        let g = glyphs.[i]
                        if g.X < minGX then minGX <- g.X
                        if g.X > maxGX then maxGX <- g.X
                        if g.Y < minGY then minGY <- g.Y
                        if g.Y > maxGY then maxGY <- g.Y
                    let topMin = oyDy + minGY - bt
                    let botMax = oyDy + maxGY - bb
                    let leftMin = oxDx + minGX + bl
                    let rightMax = oxDx + maxGX + br
                    if botMax <= 0.0 || topMin >= fbHf || rightMax <= 0.0 || leftMin >= fbWf then
                        runVisible <- false
                    else
                        hasBBox <- true
                        allInside <- topMin >= 0.0 && botMax <= fbHf && leftMin >= 0.0 && rightMax <= fbWf
                        bLeft <- bl
                        bRight <- br
                        bTop <- bt
                        bBot <- bb
                | ValueNone -> ()
#endif
            if not runVisible then ()
            elif useBitmapCache && run.Glyphs.Length > 0 then
#if !RBT
                let glyphs = run.Glyphs
                let count = glyphs.Length
                let fontHash = Text.fontId run.Font
                let l1 = getGlyphL1 ()
                let slots = l1.Slots
                let px = fb.Pixels
#if !FABLE_COMPILER
                let solidLut = if isSolid then ensureSolidLut () else Unchecked.defaultof<GlyphSolidLut>
#endif
                let mutable missIdx = -1
                let mutable i = 0
                if allInside then
                    while missIdx < 0 && i < count do
                        let g = glyphs.[i]
                        let wx = oxDx + g.X
                        let wy = oyDy + g.Y
                        let dstX = int (floor wx)
                        let dstY = int (floor wy)
                        let fracX = wx - float dstX
                        let fracY = wy - float dstY
                        let subX = if fracX >= 0.0 then int (fracX * 4.0) |> min 3 else 0
                        let subY = if fracY >= 0.0 then int (fracY * 4.0) |> min 3 else 0
                        let key = { FontHash = fontHash; GlyphId = g.GlyphId; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = cacheSamples }
                        let entry = slots.[glyphL1Slot key]
                        if entry.Valid && entry.Key = key then
                            let bmp = entry.Bmp
                            if not (obj.ReferenceEquals(bmp, null)) then
#if !FABLE_COMPILER
                                if isSolid then blitGlyphSolidPreparedLut px fbW fbH bmp dstX dstY solidLut
                                else blitGlyphPaint fb bmp dstX dstY paint'
#else
                                if isSolid then blitGlyphSolidPrepared px fbW fbH bmp dstX dstY solidRowOffset solidColor solidOpaqueSrc
                                else blitGlyphPaint fb bmp dstX dstY paint'
#endif
                        else
                            missIdx <- i
                        if missIdx < 0 then i <- i + 1
                else
                    while missIdx < 0 && i < count do
                        let g = glyphs.[i]
                        let wx = oxDx + g.X
                        let wy = oyDy + g.Y
                        if not (hasBBox && (wy - bBot <= 0.0 || wy - bTop >= fbHf || wx + bRight <= 0.0 || wx + bLeft >= fbWf)) then
                            let dstX = int (floor wx)
                            let dstY = int (floor wy)
                            let fracX = wx - float dstX
                            let fracY = wy - float dstY
                            let subX = if fracX >= 0.0 then int (fracX * 4.0) |> min 3 else 0
                            let subY = if fracY >= 0.0 then int (fracY * 4.0) |> min 3 else 0
                            let key = { FontHash = fontHash; GlyphId = g.GlyphId; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = cacheSamples }
                            let entry = slots.[glyphL1Slot key]
                            if entry.Valid && entry.Key = key then
                                let bmp = entry.Bmp
                                if not (obj.ReferenceEquals(bmp, null)) then
#if !FABLE_COMPILER
                                    if isSolid then blitGlyphSolidPreparedLut px fbW fbH bmp dstX dstY solidLut
                                    else blitGlyphPaint fb bmp dstX dstY paint'
#else
                                    if isSolid then blitGlyphSolidPrepared px fbW fbH bmp dstX dstY solidRowOffset solidColor solidOpaqueSrc
                                    else blitGlyphPaint fb bmp dstX dstY paint'
#endif
                            else
                                missIdx <- i
                        if missIdx < 0 then i <- i + 1
                if missIdx >= 0 then
                    let rem = count - missIdx
                    let sc = ensureGlyphRunScratch rem
                    let bmps = sc.Bmps
                    let hits = sc.Hits
                    let dstXs = sc.DstXs
                    let dstYs = sc.DstYs
                    let subXs = sc.SubXs
                    let subYs = sc.SubYs
                    let gids = sc.GlyphIds
                    for k = 0 to rem - 1 do
                        let g = glyphs.[missIdx + k]
                        let wx = oxDx + g.X
                        let wy = oyDy + g.Y
                        if hasBBox && (wy - bBot <= 0.0 || wy - bTop >= fbHf || wx + bRight <= 0.0 || wx + bLeft >= fbWf) then
                            bmps.[k] <- None
                            hits.[k] <- true
                        else
                            let dstX = int (floor wx)
                            let dstY = int (floor wy)
                            let fracX = wx - float dstX
                            let fracY = wy - float dstY
                            let subX = if fracX >= 0.0 then int (fracX * 4.0) |> min 3 else 0
                            let subY = if fracY >= 0.0 then int (fracY * 4.0) |> min 3 else 0
                            dstXs.[k] <- dstX
                            dstYs.[k] <- dstY
                            subXs.[k] <- subX
                            subYs.[k] <- subY
                            gids.[k] <- g.GlyphId
                            let key = { FontHash = fontHash; GlyphId = g.GlyphId; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = cacheSamples }
                            let entry = slots.[glyphL1Slot key]
                            if entry.Valid && entry.Key = key then
                                bmps.[k] <- if obj.ReferenceEquals(entry.Bmp, null) then None else Some entry.Bmp
                                hits.[k] <- true
                            else
                                hits.[k] <- false
                    let mutable missCount = 0
                    lock glyphCacheLock (fun () ->
                        for k = 0 to rem - 1 do
                            if not hits.[k] then
                                let key = { FontHash = fontHash; GlyphId = gids.[k]; Ppem = ppem; SubX = subXs.[k]; SubY = subYs.[k]; AaSamples = cacheSamples }
                                let mutable entry : GlyphBitmap option = None
                                if glyphBitmapCache.TryGetValue(key, &entry) then
                                    bmps.[k] <- entry
                                    hits.[k] <- true
                                    let rawBmp = match entry with Some b -> b | None -> Unchecked.defaultof<GlyphBitmap>
                                    slots.[glyphL1Slot key] <- { Key = key; Bmp = rawBmp; Valid = true }
                                else
                                    missCount <- missCount + 1)
                    if missCount > 0 then
                        for k = 0 to rem - 1 do
                            if not hits.[k] then
                                bmps.[k] <- rasterizeGlyphBitmap run.Font gids.[k] ppem subXs.[k] subYs.[k] cacheSamples
                        lock glyphCacheLock (fun () ->
                            for k = 0 to rem - 1 do
                                if not hits.[k] then
                                    let key = { FontHash = fontHash; GlyphId = gids.[k]; Ppem = ppem; SubX = subXs.[k]; SubY = subYs.[k]; AaSamples = cacheSamples }
                                    if not (glyphBitmapCache.ContainsKey key) then
                                        let glyph = bmps.[k]
                                        let cost = match glyph with Some bmp -> max 1 bmp.ByteSize | None -> 256
                                        if glyphCacheTotalBytes + cost > glyphCacheBudget then
                                            glyphBitmapCache.Clear()
                                            glyphCacheTotalBytes <- 0
                                            System.Threading.Interlocked.Increment(&glyphCacheGen) |> ignore
                                        glyphBitmapCache.[key] <- glyph
                                        glyphCacheTotalBytes <- glyphCacheTotalBytes + cost)
                        let genNow = System.Threading.Volatile.Read(&glyphCacheGen)
                        if l1.Gen <> genNow then
                            System.Array.Clear(slots, 0, GlyphL1Size)
                            l1.Gen <- genNow
                        for k = 0 to rem - 1 do
                            if not hits.[k] then
                                let key = { FontHash = fontHash; GlyphId = gids.[k]; Ppem = ppem; SubX = subXs.[k]; SubY = subYs.[k]; AaSamples = cacheSamples }
                                let rawBmp = match bmps.[k] with Some b -> b | None -> Unchecked.defaultof<GlyphBitmap>
                                slots.[glyphL1Slot key] <- { Key = key; Bmp = rawBmp; Valid = true }
                    if isSolid then
                        for k = 0 to rem - 1 do
                            match bmps.[k] with
#if !FABLE_COMPILER
                            | Some bmp -> blitGlyphSolidPreparedLut px fbW fbH bmp dstXs.[k] dstYs.[k] solidLut
#else
                            | Some bmp -> blitGlyphSolidPrepared px fbW fbH bmp dstXs.[k] dstYs.[k] solidRowOffset solidColor solidOpaqueSrc
#endif
                            | None -> ()
                    else
                        for k = 0 to rem - 1 do
                            match bmps.[k] with
                            | Some bmp -> blitGlyphPaint fb bmp dstXs.[k] dstYs.[k] paint'
                            | None -> ()
#else
                let px = fb.Pixels
                for g in run.Glyphs do
                    let wx = ox + g.X + m.DX
                    let wy = oy + g.Y + m.DY
                    let dstX = int (floor wx)
                    let dstY = int (floor wy)
                    let subX = int (floor ((wx - float dstX) * 4.0)) |> max 0 |> min 3
                    let subY = int (floor ((wy - float dstY) * 4.0)) |> max 0 |> min 3
                    match getCachedGlyphBitmap run.Font g.GlyphId ppem subX subY cacheSamples with
                    | Some bmp ->
                        if isSolid then
                            blitGlyphSolidPrepared px fbW fbH bmp dstX dstY solidRowOffset solidColor solidOpaqueSrc
                        else
                            blitGlyphPaint fb bmp dstX dstY paint'
                    | None -> ()
#endif
            else
            for g in run.Glyphs do
                let mutable visible = true
#if !RBT
                if hasBBox then
                    let wx = oxDx + g.X
                    let wy = oyDy + g.Y
                    if wy - bBot <= 0.0 || wy - bTop >= fbHf || wx + bRight <= 0.0 || wx + bLeft >= fbWf then
                        visible <- false
#endif
                if visible then
                    if useBitmapCache then
                        let wx = ox + g.X + m.DX
                        let wy = oy + g.Y + m.DY
                        let dstX = int (floor wx)
                        let dstY = int (floor wy)
                        let subX = int (floor ((wx - float dstX) * 4.0)) |> max 0 |> min 3
                        let subY = int (floor ((wy - float dstY) * 4.0)) |> max 0 |> min 3
                        match getCachedGlyphBitmap run.Font g.GlyphId ppem subX subY cacheSamples with
                        | Some bmp ->
                            if isSolid then
#if !RBT && !FABLE_COMPILER
                                blitGlyphSolidPreparedLut fb.Pixels fbW fbH bmp dstX dstY (ensureSolidLut ())
#else
                                blitGlyphSolidPrepared fb.Pixels fbW fbH bmp dstX dstY solidRowOffset solidColor solidOpaqueSrc
#endif
                            else
                                blitGlyphPaint fb bmp dstX dstY paint'
                        | None -> ()
#if !RBT
                    elif cacheFractional then
                        drawFractionalGlyph fb m cacheSamples run g.GlyphId (ox + g.X) (oy + g.Y) paint'
#endif
                    else
                        match Text.tryGlyphBitmap run.Font g.GlyphId ppem with
                        | Some bmp ->
                            blitGlyphTransformed fb (fromTextBitmapGlyph bmp) (ox + g.X) (oy + g.Y) m paint'
#if RBT
                        | None -> ()
#else
                        | None ->
                            let outline = Text.glyphOutline run.Font g.GlyphId
                            if not outline.IsEmpty then
                                let s = run.FontSize / Text.unitsPerEm run.Font
                                let segs = outline |> List.map (Text.translatePathSeg (ox + g.X) (oy + g.Y) s >> transformPathSeg m)
                                let contours = flattenPath segs |> darkenGlyph deviceSize
                                fillGlyphAA fb contours paint' cacheSamples
#endif

#if !RBT && !FABLE_COMPILER
    /// Zero-allocation solid glyph run draw directly from CmdBufView spans (OpCode 36).
    let private drawGlyphsSpan (fb: Framebuffer) (m: Matrix3x2) aaSamples
                               (font: Text.FontData) (fontSize: float)
                               (idsSpan: System.ReadOnlySpan<uint16>)
                               (posSpan: System.ReadOnlySpan<float>)
                               (color: Color) =
        let count = idsSpan.Length
        if color.A = 0uy || count = 0 then () else
        let solidRowOffset = TextCoverage.row color * 256
        let solidOpaqueSrc = Pixel.pack color.B color.G color.R 255uy
        let mutable hasSolidLut = false
        let mutable solidLut : GlyphSolidLut = Unchecked.defaultof<GlyphSolidLut>
        let inline ensureSolidLut () =
            if not hasSolidLut then
                solidLut <- getGlyphSolidLut color solidRowOffset solidOpaqueSrc
                hasSolidLut <- true
            solidLut
        let dx = m.DX
        let dy = m.DY
        let fbW = fb.W
        let fbH = fb.H
        let fbWf = float fbW
        let fbHf = float fbH
        let pureTrans = isPureTranslation m
        let snapY = fontSize >= 4.0 && fontSize <= 48.0 && pureTrans
        let cacheSamples = if aaSamples > 0 then aaSamples else 4
        let ppem = int (round fontSize)
        let exactBitmapSize =
            match font.Face with
            | Text.BitmapFace _ -> true
            | Text.OutlineFace _ -> fontSize = float ppem
        let useBitmapCache = pureTrans && exactBitmapSize && ppem >= 1 && ppem <= 128
        let deviceSize = fontSize * sqrt (m.M21 * m.M21 + m.M22 * m.M22)
        let cacheFractional = not exactBitmapSize && pureTrans && ppem >= 1 && ppem <= 128
        let mutable runVisible = true
        let mutable hasBBox = false
        let mutable allInside = false
        let mutable bLeft = 0.0
        let mutable bRight = 0.0
        let mutable bTop = 0.0
        let mutable bBot = 0.0
        if pureTrans && ppem >= 1 && ppem <= 128 then
            match Text.tryFontBBoxV font with
            | ValueSome (struct (fxMin, fyMin, fxMax, fyMax)) ->
                let s = fontSize / Text.unitsPerEm font
                let pad = 4.0
                let bl = float fxMin * s - pad
                let br = float fxMax * s + pad
                let bt = float fyMax * s + pad
                let bb = float fyMin * s - pad
                let mutable minGX = posSpan.[0]
                let mutable maxGX = minGX
                let mutable minGY = posSpan.[1]
                let mutable maxGY = minGY
                let mutable lastGy = minGY
                let mutable lastSnapped =
                    if snapY then System.Math.Round(minGY + dy, System.MidpointRounding.AwayFromZero) - dy
                    else minGY
                if snapY then
                    minGY <- lastSnapped
                    maxGY <- lastSnapped
                for i = 1 to count - 1 do
                    let gx = posSpan.[i * 2]
                    let gyRaw = posSpan.[i * 2 + 1]
                    let gy =
                        if snapY then
                            if gyRaw = lastGy then lastSnapped
                            else
                                let sy = System.Math.Round(gyRaw + dy, System.MidpointRounding.AwayFromZero) - dy
                                lastGy <- gyRaw
                                lastSnapped <- sy
                                sy
                        else gyRaw
                    if gx < minGX then minGX <- gx
                    if gx > maxGX then maxGX <- gx
                    if gy < minGY then minGY <- gy
                    if gy > maxGY then maxGY <- gy
                let topMin = dy + minGY - bt
                let botMax = dy + maxGY - bb
                let leftMin = dx + minGX + bl
                let rightMax = dx + maxGX + br
                if botMax <= 0.0 || topMin >= fbHf || rightMax <= 0.0 || leftMin >= fbWf then
                    runVisible <- false
                else
                    hasBBox <- true
                    allInside <- topMin >= 0.0 && botMax <= fbHf && leftMin >= 0.0 && rightMax <= fbWf
                    bLeft <- bl
                    bRight <- br
                    bTop <- bt
                    bBot <- bb
            | ValueNone -> ()
        if not runVisible then ()
        elif useBitmapCache then
            let fontHash = Text.fontId font
            let l1 = getGlyphL1 ()
            let slots = l1.Slots
            let px = fb.Pixels
            let solidLut = ensureSolidLut ()
            let mutable lastGy = System.Double.NaN
            let mutable lastSnapped = 0.0
            let mutable missIdx = -1
            let mutable i = 0
            if allInside then
                while missIdx < 0 && i < count do
                    let gx = posSpan.[i * 2]
                    let gyRaw = posSpan.[i * 2 + 1]
                    let gy =
                        if snapY then
                            if gyRaw = lastGy then lastSnapped
                            else
                                let sy = System.Math.Round(gyRaw + dy, System.MidpointRounding.AwayFromZero) - dy
                                lastGy <- gyRaw
                                lastSnapped <- sy
                                sy
                        else gyRaw
                    let wx = dx + gx
                    let wy = dy + gy
                    let dstX = int (floor wx)
                    let dstY = int (floor wy)
                    let fracX = wx - float dstX
                    let fracY = wy - float dstY
                    let subX = if fracX >= 0.0 then int (fracX * 4.0) |> min 3 else 0
                    let subY = if fracY >= 0.0 then int (fracY * 4.0) |> min 3 else 0
                    let gid = int idsSpan.[i]
                    let key = { FontHash = fontHash; GlyphId = gid; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = cacheSamples }
                    let entry = slots.[glyphL1Slot key]
                    if entry.Valid && entry.Key = key then
                        let bmp = entry.Bmp
                        if not (obj.ReferenceEquals(bmp, null)) then
                            blitGlyphSolidPreparedLut px fbW fbH bmp dstX dstY solidLut
                    else
                        missIdx <- i
                    if missIdx < 0 then i <- i + 1
            else
                while missIdx < 0 && i < count do
                    let gx = posSpan.[i * 2]
                    let gyRaw = posSpan.[i * 2 + 1]
                    let gy =
                        if snapY then
                            if gyRaw = lastGy then lastSnapped
                            else
                                let sy = System.Math.Round(gyRaw + dy, System.MidpointRounding.AwayFromZero) - dy
                                lastGy <- gyRaw
                                lastSnapped <- sy
                                sy
                        else gyRaw
                    let wx = dx + gx
                    let wy = dy + gy
                    if not (hasBBox && (wy - bBot <= 0.0 || wy - bTop >= fbHf || wx + bRight <= 0.0 || wx + bLeft >= fbWf)) then
                        let dstX = int (floor wx)
                        let dstY = int (floor wy)
                        let fracX = wx - float dstX
                        let fracY = wy - float dstY
                        let subX = if fracX >= 0.0 then int (fracX * 4.0) |> min 3 else 0
                        let subY = if fracY >= 0.0 then int (fracY * 4.0) |> min 3 else 0
                        let gid = int idsSpan.[i]
                        let key = { FontHash = fontHash; GlyphId = gid; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = cacheSamples }
                        let entry = slots.[glyphL1Slot key]
                        if entry.Valid && entry.Key = key then
                            let bmp = entry.Bmp
                            if not (obj.ReferenceEquals(bmp, null)) then
                                blitGlyphSolidPreparedLut px fbW fbH bmp dstX dstY solidLut
                        else
                            missIdx <- i
                    if missIdx < 0 then i <- i + 1
            if missIdx >= 0 then
                let rem = count - missIdx
                let sc = ensureGlyphRunScratch rem
                let bmps = sc.Bmps
                let hits = sc.Hits
                let dstXs = sc.DstXs
                let dstYs = sc.DstYs
                let subXs = sc.SubXs
                let subYs = sc.SubYs
                let gids = sc.GlyphIds
                let mutable mLastGy = System.Double.NaN
                let mutable mLastSnapped = 0.0
                for k = 0 to rem - 1 do
                    let idx = missIdx + k
                    let gx = posSpan.[idx * 2]
                    let gyRaw = posSpan.[idx * 2 + 1]
                    let gy =
                        if snapY then
                            if gyRaw = mLastGy then mLastSnapped
                            else
                                let sy = System.Math.Round(gyRaw + dy, System.MidpointRounding.AwayFromZero) - dy
                                mLastGy <- gyRaw
                                mLastSnapped <- sy
                                sy
                        else gyRaw
                    let wx = dx + gx
                    let wy = dy + gy
                    if hasBBox && (wy - bBot <= 0.0 || wy - bTop >= fbHf || wx + bRight <= 0.0 || wx + bLeft >= fbWf) then
                        bmps.[k] <- None
                        hits.[k] <- true
                    else
                        let dstX = int (floor wx)
                        let dstY = int (floor wy)
                        let fracX = wx - float dstX
                        let fracY = wy - float dstY
                        let subX = if fracX >= 0.0 then int (fracX * 4.0) |> min 3 else 0
                        let subY = if fracY >= 0.0 then int (fracY * 4.0) |> min 3 else 0
                        let gid = int idsSpan.[idx]
                        dstXs.[k] <- dstX
                        dstYs.[k] <- dstY
                        subXs.[k] <- subX
                        subYs.[k] <- subY
                        gids.[k] <- gid
                        let key = { FontHash = fontHash; GlyphId = gid; Ppem = ppem; SubX = subX; SubY = subY; AaSamples = cacheSamples }
                        let entry = slots.[glyphL1Slot key]
                        if entry.Valid && entry.Key = key then
                            bmps.[k] <- if obj.ReferenceEquals(entry.Bmp, null) then None else Some entry.Bmp
                            hits.[k] <- true
                        else
                            hits.[k] <- false
                let mutable missCount = 0
                lock glyphCacheLock (fun () ->
                    for k = 0 to rem - 1 do
                        if not hits.[k] then
                            let key = { FontHash = fontHash; GlyphId = gids.[k]; Ppem = ppem; SubX = subXs.[k]; SubY = subYs.[k]; AaSamples = cacheSamples }
                            let mutable entry : GlyphBitmap option = None
                            if glyphBitmapCache.TryGetValue(key, &entry) then
                                bmps.[k] <- entry
                                hits.[k] <- true
                                let rawBmp = match entry with Some b -> b | None -> Unchecked.defaultof<GlyphBitmap>
                                slots.[glyphL1Slot key] <- { Key = key; Bmp = rawBmp; Valid = true }
                            else
                                missCount <- missCount + 1)
                if missCount > 0 then
                    for k = 0 to rem - 1 do
                        if not hits.[k] then
                            bmps.[k] <- rasterizeGlyphBitmap font gids.[k] ppem subXs.[k] subYs.[k] cacheSamples
                    lock glyphCacheLock (fun () ->
                        for k = 0 to rem - 1 do
                            if not hits.[k] then
                                let key = { FontHash = fontHash; GlyphId = gids.[k]; Ppem = ppem; SubX = subXs.[k]; SubY = subYs.[k]; AaSamples = cacheSamples }
                                if not (glyphBitmapCache.ContainsKey key) then
                                    let glyph = bmps.[k]
                                    let cost = match glyph with Some bmp -> max 1 bmp.ByteSize | None -> 256
                                    if glyphCacheTotalBytes + cost > glyphCacheBudget then
                                        glyphBitmapCache.Clear()
                                        glyphCacheTotalBytes <- 0
                                        System.Threading.Interlocked.Increment(&glyphCacheGen) |> ignore
                                    glyphBitmapCache.[key] <- glyph
                                    glyphCacheTotalBytes <- glyphCacheTotalBytes + cost)
                    let genNow = System.Threading.Volatile.Read(&glyphCacheGen)
                    if l1.Gen <> genNow then
                        System.Array.Clear(slots, 0, GlyphL1Size)
                        l1.Gen <- genNow
                    for k = 0 to rem - 1 do
                        if not hits.[k] then
                            let key = { FontHash = fontHash; GlyphId = gids.[k]; Ppem = ppem; SubX = subXs.[k]; SubY = subYs.[k]; AaSamples = cacheSamples }
                            let rawBmp = match bmps.[k] with Some b -> b | None -> Unchecked.defaultof<GlyphBitmap>
                            slots.[glyphL1Slot key] <- { Key = key; Bmp = rawBmp; Valid = true }
                for k = 0 to rem - 1 do
                    match bmps.[k] with
                    | Some bmp -> blitGlyphSolidPreparedLut px fbW fbH bmp dstXs.[k] dstYs.[k] solidLut
                    | None -> ()
        else
            let paint' = Solid color
            let mutable lastGy = System.Double.NaN
            let mutable lastSnapped = 0.0
            for i = 0 to count - 1 do
                let gx = posSpan.[i * 2]
                let gyRaw = posSpan.[i * 2 + 1]
                let gy =
                    if snapY then
                        if gyRaw = lastGy then lastSnapped
                        else
                            let sy = System.Math.Round(gyRaw + dy, System.MidpointRounding.AwayFromZero) - dy
                            lastGy <- gyRaw
                            lastSnapped <- sy
                            sy
                    else gyRaw
                let mutable visible = true
                if hasBBox then
                    let wx = dx + gx
                    let wy = dy + gy
                    if wy - bBot <= 0.0 || wy - bTop >= fbHf || wx + bRight <= 0.0 || wx + bLeft >= fbWf then
                        visible <- false
                if visible then
                    let gid = int idsSpan.[i]
                    if cacheFractional then
                        let run : Text.GlyphRun = { Font = font; FontSize = fontSize; Glyphs = [||]; Direction = Rbt.Shaper.Shaper.LeftToRight }
                        drawFractionalGlyph fb m cacheSamples run gid gx gy paint'
                    else
                        match Text.tryGlyphBitmap font gid ppem with
                        | Some bmp -> blitGlyphTransformed fb (fromTextBitmapGlyph bmp) gx gy m paint'
                        | None ->
                            let outline = Text.glyphOutline font gid
                            if not outline.IsEmpty then
                                let s = fontSize / Text.unitsPerEm font
                                let segs = outline |> List.map (Text.translatePathSeg gx gy s >> transformPathSeg m)
                                let contours = flattenPath segs |> darkenGlyph deviceSize
                                fillGlyphAA fb contours paint' cacheSamples
#endif

#if RBT
    // The GL vertex shader passes the untransformed position through to the
    // fragment shader. Recover that same position at each covered pixel centre.
    let private shaderFill (fb: Framebuffer) (m: Matrix3x2) (r: Rect) (shader: Gpu.vec2 -> Gpu.vec4) =
        if abs (m.M11 * m.M22 - m.M12 * m.M21) >= 1e-10 then
            let a, b, c, d = transformRect m r
            let x0 = max 0 (int (floor (float (min (min a.X b.X) (min c.X d.X)))))
            let y0 = max 0 (int (floor (float (min (min a.Y b.Y) (min c.Y d.Y)))))
            let x1 = min fb.W (int (ceil (float (max (max a.X b.X) (max c.X d.X)))))
            let y1 = min fb.H (int (ceil (float (max (max a.Y b.Y) (max c.Y d.Y)))))
            let inverse = Matrix3x2.inverse m
            let left, top = float r.Pos.X, float r.Pos.Y
            let right, bottom = left + float r.Size.X, top + float r.Size.Y
            let inline channel v = byte (max 0.0f (min 1.0f v) * 255.0f + 0.5f)
            for y = y0 to y1 - 1 do
                let py = float y + 0.5
                let ux = inverse.M21 * py + inverse.DX
                let vy = inverse.M22 * py + inverse.DY
                for x = x0 to x1 - 1 do
                    let px = float x + 0.5
                    let u = inverse.M11 * px + ux
                    let v = inverse.M12 * px + vy
                    if u >= left && u < right && v >= top && v < bottom then
                        let p = shader (Gpu.mkVec2 (float32 u) (float32 v))
                        let src = Pixel.pack (channel p.z) (channel p.y) (channel p.x) (channel p.w)
                        let i = y * fb.W + x
                        fb.Px.[i] <- blendPx src fb.Px.[i]
#endif

    let private rasterShadowInto (pixels: uint32[]) w h radius color inset shifted original =
        let area = w * h
        System.Array.Clear(pixels, 0, area)
        scanlineFill (Framebuffer.ofArray pixels w h) (flattenPath shifted) color EvenOdd
        blurInPlace pixels w h radius
        if not inset then
            binarySpans w h (flattenPath original) EvenOdd (fun row left right ->
#if RBT || FABLE_COMPILER
                Array.fill pixels (row * w + left) (right - left + 1) 0u)
#else
                System.Array.Clear(pixels, row * w + left, right - left + 1))
#endif
        else
            let mask = buildClipMask w h (flattenPath original) EvenOdd
            for i = 0 to area - 1 do
                if mask.[i] = 0uy then pixels.[i] <- 0u

    let private rasterShadow w h radius color inset shifted original =
        let pixels = Array.zeroCreate<uint32> (w * h)
        rasterShadowInto pixels w h radius color inset shifted original
        pixels

#if !RBT && !FABLE_COMPILER
    let private exactPathBounds (segs: PathSeg list) : struct (float * float * float * float) =
        let mutable any = false
        let mutable minX = System.Double.PositiveInfinity
        let mutable minY = System.Double.PositiveInfinity
        let mutable maxX = System.Double.NegativeInfinity
        let mutable maxY = System.Double.NegativeInfinity
        let inline add (p: Vec2) =
            any <- true
            let x = float p.X
            let y = float p.Y
            if x < minX then minX <- x
            if y < minY then minY <- y
            if x > maxX then maxX <- x
            if y > maxY then maxY <- y
        let mutable cur = segs
        while not cur.IsEmpty do
            match cur.Head with
            | MoveTo p | LineTo p -> add p
            | QuadTo (cp, pt) -> add cp; add pt
            | CubicTo (c1, c2, pt) -> add c1; add c2; add pt
            | ArcTo (_, _, _, _, _, pt) -> add pt
            | Close -> ()
            cur <- cur.Tail
        if any then struct (minX, minY, maxX, maxY)
        else struct (0.0, 0.0, 0.0, 0.0)

    [<Struct>]
    type private BoxShadowKey =
        { CropW: int
          CropH: int
          BlurRadius: int
          ColorPacked: uint32
          Inset: bool
          RectOnly: bool
          Ox0: float; Oy0: float; Ox1: float; Oy1: float; OCr: float
          Sx0: float; Sy0: float; Sx1: float; Sy1: float; SCr: float
          M11: float; M12: float; M21: float; M22: float }

    type private ShadowCacheEntry =
        { Shifted: PathSeg list
          Original: PathSeg list
          Pixels: uint32[] }

    type private ShadowCacheItem =
        { Key: BoxShadowKey
          Entry: ShadowCacheEntry }

    type private ShadowCacheState =
        { Map: Dictionary<BoxShadowKey, ResizeArray<ShadowCacheEntry>>
          Order: Queue<ShadowCacheItem>
          mutable EntryCount: int
          mutable TotalPixels: int }

    let private shadowCache =
        new System.Threading.ThreadLocal<ShadowCacheState>(fun () ->
            { Map = Dictionary<BoxShadowKey, ResizeArray<ShadowCacheEntry>>(64)
              Order = Queue<ShadowCacheItem>(64)
              EntryCount = 0
              TotalPixels = 0 })

    /// Returns (pixels, pooledArrayOrNull). When pooledArrayOrNull is non-null, caller
    /// must return it to ArrayPool<uint32>.Shared after blending.
    let private shadowPixels (w: int) (h: int) (radius: int) (color: Color) (inset: bool)
                             (canonical: bool)
                             (ox0: float) (oy0: float) (ox1: float) (oy1: float) (oCr: float)
                             (sx0: float) (sy0: float) (sx1: float) (sy1: float) (sCr: float)
                             (m: Matrix3x2)
                             (buildPaths: unit -> struct (PathSeg list * PathSeg list)) : struct (uint32[] * uint32[]) =
        // Budget clipped variants by area (8 MiB); cap single entries at 2 MiB.
        let area64 = int64 w * int64 h
        if area64 <= 0L then
            struct ([||], null)
        elif radius <= 0 || area64 > 524_288L then
            let area = int area64
            let struct (shifted, original) = buildPaths ()
            if area <= 1_048_576 then
                let mutable buf = shadowScratch.Value
                if buf.Length < area then
                    buf <- Array.zeroCreate<uint32> area
                    shadowScratch.Value <- buf
                rasterShadowInto buf w h radius color inset shifted original
                struct (buf, null)
            else
                let buf = System.Buffers.ArrayPool<uint32>.Shared.Rent(area)
                rasterShadowInto buf w h radius color inset shifted original
                struct (buf, buf)
        else
            let area = int area64
            let mutable built = false
            let mutable shiftedCached : PathSeg list = []
            let mutable originalCached : PathSeg list = []
            let inline ensurePaths () =
                if not built then
                    let struct (s, o) = buildPaths ()
                    shiftedCached <- s
                    originalCached <- o
                    built <- true
            let key : BoxShadowKey =
                if canonical then
                    { CropW = w; CropH = h; BlurRadius = radius
                      ColorPacked = Pixel.pack color.B color.G color.R color.A
                      Inset = inset; RectOnly = true
                      Ox0 = ox0; Oy0 = oy0; Ox1 = ox1; Oy1 = oy1; OCr = oCr
                      Sx0 = sx0; Sy0 = sy0; Sx1 = sx1; Sy1 = sy1; SCr = sCr
                      M11 = m.M11; M12 = m.M12; M21 = m.M21; M22 = m.M22 }
                else
                    ensurePaths ()
                    let struct (pox0, poy0, pox1, poy1) =
                        match originalCached with
                        | [ MoveTo p0; _; LineTo p2; _; Close ] -> struct (float p0.X, float p0.Y, float p2.X, float p2.Y)
                        | _ -> exactPathBounds originalCached
                    let struct (psx0, psy0, psx1, psy1) =
                        match shiftedCached with
                        | [ MoveTo p0; _; LineTo p2; _; Close ] -> struct (float p0.X, float p0.Y, float p2.X, float p2.Y)
                        | _ -> exactPathBounds shiftedCached
                    { CropW = w; CropH = h; BlurRadius = radius
                      ColorPacked = Pixel.pack color.B color.G color.R color.A
                      Inset = inset; RectOnly = false
                      Ox0 = pox0; Oy0 = poy0; Ox1 = pox1; Oy1 = poy1; OCr = oCr
                      Sx0 = psx0; Sy0 = psy0; Sx1 = psx1; Sy1 = psy1; SCr = sCr
                      M11 = m.M11; M12 = m.M12; M21 = m.M21; M22 = m.M22 }
            let state = shadowCache.Value
            let mutable bucket = Unchecked.defaultof<ResizeArray<ShadowCacheEntry>>
            let mutable hit : uint32[] = null
            if state.Map.TryGetValue(key, &bucket) then
                let mutable i = 0
                while isNull hit && i < bucket.Count do
                    let entry = bucket.[i]
                    if entry.Pixels.Length = area && (canonical || (ensurePaths (); entry.Shifted = shiftedCached && entry.Original = originalCached)) then
                        hit <- entry.Pixels
                    i <- i + 1
            if not (isNull hit) then
                struct (hit, null)
            else
                ensurePaths ()
                while state.Order.Count > 0 && (state.EntryCount >= 64 || state.TotalPixels + area > 2_097_152) do
                    let oldItem = state.Order.Dequeue()
                    let mutable oldBucket = Unchecked.defaultof<ResizeArray<ShadowCacheEntry>>
                    if state.Map.TryGetValue(oldItem.Key, &oldBucket) then
                        let mutable idx = -1
                        let mutable j = 0
                        while idx < 0 && j < oldBucket.Count do
                            if obj.ReferenceEquals(oldBucket.[j], oldItem.Entry) then idx <- j
                            j <- j + 1
                        if idx >= 0 then
                            oldBucket.RemoveAt idx
                            state.EntryCount <- state.EntryCount - 1
                            state.TotalPixels <- state.TotalPixels - oldItem.Entry.Pixels.Length
                            if oldBucket.Count = 0 then
                                state.Map.Remove oldItem.Key |> ignore
                let pixels = rasterShadow w h radius color inset shiftedCached originalCached
                let newEntry = { Shifted = shiftedCached; Original = originalCached; Pixels = pixels }
                if not (state.Map.TryGetValue(key, &bucket)) then
                    bucket <- ResizeArray<ShadowCacheEntry>(1)
                    state.Map.[key] <- bucket
                bucket.Add newEntry
                state.Order.Enqueue { Key = key; Entry = newEntry }
                state.EntryCount <- state.EntryCount + 1
                state.TotalPixels <- state.TotalPixels + pixels.Length
                struct (pixels, null)
#endif

    let private coveredPixel (source: uint32) (original: uint32) (coverage: int) : uint32 =
        let inv = 255 - coverage
        let inline lerp (s: byte) (d: byte) = byte (shiftDiv255 (int s * coverage + int d * inv))
        Pixel.pack
            (lerp (Pixel.b source) (Pixel.b original))
            (lerp (Pixel.g source) (Pixel.g original))
            (lerp (Pixel.r source) (Pixel.r original))
            (lerp (Pixel.a source) (Pixel.a original))

#if !RBT && !FABLE_COMPILER
    let private coveredBlendRow (src: System.Span<uint32>) (dst: System.Span<uint32>) (mask: System.ReadOnlySpan<byte>) =
        let len = mask.Length
        let mutable i = 0
        if Vector256.IsHardwareAccelerated && len >= 8 then
            let maskRb = Vector256.Create(0x00FF00FFu)
            let full16 = Vector256.Create(255us)
            let bias16 = Vector256.Create(128us)
            let sBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(src.Slice(0, len))
            let dBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(dst.Slice(0, len))
            for b = 0 to sBlocks.Length - 1 do
                let off = b * 8
                let m8 = System.Runtime.InteropServices.MemoryMarshal.Read<uint64>(mask.Slice(off, 8))
                if m8 = 0xFFFFFFFFFFFFFFFFUL then
                    dBlocks.[b] <- sBlocks.[b]
                elif m8 <> 0UL then
                    let m32 =
                        if System.Runtime.Intrinsics.X86.Avx2.IsSupported then
                            System.Runtime.Intrinsics.X86.Avx2.ConvertToVector256Int32(Vector128.CreateScalarUnsafe(m8).AsByte()).AsUInt32()
                        else
                            let struct (m16, _) = Vector128.Widen(Vector128.CreateScalarUnsafe(m8).AsByte())
                            let struct (mLo, mHi) = Vector128.Widen(m16)
                            Vector256.Create(mLo, mHi)
                    let cov16 = (m32 ||| (m32 <<< 16)).AsUInt16()
                    let inv16 = full16 - cov16
                    let s = sBlocks.[b]
                    let d = dBlocks.[b]
                    let uRb = (s &&& maskRb).AsUInt16() * cov16 + (d &&& maskRb).AsUInt16() * inv16 + bias16
                    let rb = ((uRb + (uRb >>> 8)) >>> 8).AsUInt32()
                    let uGa = ((s >>> 8) &&& maskRb).AsUInt16() * cov16 + ((d >>> 8) &&& maskRb).AsUInt16() * inv16 + bias16
                    let ga = ((uGa + (uGa >>> 8)) >>> 8).AsUInt32()
                    dBlocks.[b] <- rb ||| (ga <<< 8)
            i <- sBlocks.Length * 8
        elif Vector128.IsHardwareAccelerated && len >= 4 then
            let maskRb = Vector128.Create(0x00FF00FFu)
            let full16 = Vector128.Create(255us)
            let bias16 = Vector128.Create(128us)
            let sBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(src.Slice(0, len))
            let dBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector128<uint32>>(dst.Slice(0, len))
            for b = 0 to sBlocks.Length - 1 do
                let off = b * 4
                let m4 = System.Runtime.InteropServices.MemoryMarshal.Read<uint32>(mask.Slice(off, 4))
                if m4 = 0xFFFFFFFFu then
                    dBlocks.[b] <- sBlocks.[b]
                elif m4 <> 0u then
                    let struct (m16, _) = Vector128.Widen(Vector128.CreateScalarUnsafe(m4).AsByte())
                    let struct (m32, _) = Vector128.Widen(m16)
                    let cov16 = (m32 ||| (m32 <<< 16)).AsUInt16()
                    let inv16 = full16 - cov16
                    let s = sBlocks.[b]
                    let d = dBlocks.[b]
                    let uRb = (s &&& maskRb).AsUInt16() * cov16 + (d &&& maskRb).AsUInt16() * inv16 + bias16
                    let rb = ((uRb + (uRb >>> 8)) >>> 8).AsUInt32()
                    let uGa = ((s >>> 8) &&& maskRb).AsUInt16() * cov16 + ((d >>> 8) &&& maskRb).AsUInt16() * inv16 + bias16
                    let ga = ((uGa + (uGa >>> 8)) >>> 8).AsUInt32()
                    dBlocks.[b] <- rb ||| (ga <<< 8)
            i <- sBlocks.Length * 4
        while i < len do
            let coverage = int mask.[i]
            if coverage = 255 then dst.[i] <- src.[i]
            elif coverage > 0 then dst.[i] <- coveredPixel src.[i] dst.[i] coverage
            i <- i + 1

    /// Blends premultiplied shadow pixels `src` over `dst` modulated by `mask`,
    /// bit-exact with: if a > 0 && cov > 0 then let s = blendPx sc dst in if cov = 255 then s else coveredPixel s dst cov.
    let private blendShadowMaskedRow (src: System.Span<uint32>) (dst: System.Span<uint32>) (mask: System.ReadOnlySpan<byte>) =
        let len = mask.Length
        let mutable i = 0
        if Vector256.IsHardwareAccelerated && len >= 8 then
            let alphaMask = Vector256.Create(0xFF000000u)
            let rbMask = Vector256.Create(0x00FF00FFu)
            let fullAlpha = Vector256.Create(255u)
            let bias16 = Vector256.Create(0x0080us)
            let zero = Vector256<uint32>.Zero
            let sBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(src.Slice(0, len))
            let dBlocks = System.Runtime.InteropServices.MemoryMarshal.Cast<uint32, Vector256<uint32>>(dst.Slice(0, len))
            for b = 0 to sBlocks.Length - 1 do
                let off = b * 8
                let m8 = System.Runtime.InteropServices.MemoryMarshal.Read<uint64>(mask.Slice(off, 8))
                if m8 = 0UL then ()
                elif m8 = 0xFFFFFFFFFFFFFFFFUL then
                    let s = sBlocks.[b]
                    let alpha = s &&& alphaMask
                    if Vector256.EqualsAll(alpha, alphaMask) then
                        dBlocks.[b] <- s
                    elif not (Vector256.EqualsAll(alpha, zero)) then
                        let d = dBlocks.[b]
                        let inv = fullAlpha - (s >>> 24)
                        let inv16 = (inv ||| (inv <<< 16)).AsUInt16()
                        let inline scale (pair: Vector256<uint32>) =
                            let biased = pair.AsUInt16() * inv16 + bias16
                            ((biased + (biased >>> 8)) >>> 8).AsUInt32()
                        let rb = (s &&& rbMask) + scale (d &&& rbMask)
                        let ag = ((s >>> 8) &&& rbMask) + scale ((d >>> 8) &&& rbMask)
                        let hidden = Vector256.Equals(alpha, zero)
                        dBlocks.[b] <- Vector256.ConditionalSelect(hidden, d, rb ||| (ag <<< 8))
                else
                    for k = 0 to 7 do
                        let idx = off + k
                        let sc = src.[idx]
                        if Pixel.a sc > 0uy then
                            let coverage = int mask.[idx]
                            if coverage <> 0 then
                                let d = dst.[idx]
                                let blended = blendPx sc d
                                dst.[idx] <- if coverage = 255 then blended else coveredPixel blended d coverage
            i <- sBlocks.Length * 8
        while i < len do
            let sc = src.[i]
            if Pixel.a sc > 0uy then
                let coverage = int mask.[i]
                if coverage <> 0 then
                    let d = dst.[i]
                    let blended = blendPx sc d
                    dst.[i] <- if coverage = 255 then blended else coveredPixel blended d coverage
            i <- i + 1
#endif

    let private drawShadow (fb: Framebuffer) (m: Matrix3x2) (clip: (int * int * int * int * byte[]) option) cmd =
        match cmd with
        | BoxShadow (_, _, _, _, _, color, _, _) when color.A = 0uy -> ()
        | BoxShadow (r, offsetX, offsetY, blurRadius, spread, color, inset, cornerRadius) ->
            let spreadF = float spread
            let shadowRect =
                if inset then
                    rect (float r.Pos.X + spreadF) (float r.Pos.Y + spreadF) (float r.Size.X - 2.0 * spreadF) (float r.Size.Y - 2.0 * spreadF)
                else
                    rect (float r.Pos.X - spreadF) (float r.Pos.Y - spreadF) (float r.Size.X + 2.0 * spreadF) (float r.Size.Y + 2.0 * spreadF)
            let shadowCr =
                match cornerRadius with
                | Some cr ->
                    let adj = if inset then float cr - spreadF else float cr + spreadF
                    max 0.0 adj
                | None -> 0.0
            let inline isOk v = v > -1e15 && v < 1e15
            let rawOrigCr = match cornerRadius with Some cr -> float cr | None -> 0.0
            let canonical =
                m.M12 = 0.0 && m.M21 = 0.0
                && float r.Size.X >= 0.0 && float r.Size.Y >= 0.0
                && float shadowRect.Size.X >= 0.0 && float shadowRect.Size.Y >= 0.0
                && rawOrigCr >= 0.0
                && isOk m.M11 && isOk m.M22 && isOk m.DX && isOk m.DY
                && isOk (float r.Pos.X) && isOk (float r.Pos.Y) && isOk (float r.Size.X) && isOk (float r.Size.Y)
                && isOk (float shadowRect.Pos.X) && isOk (float shadowRect.Pos.Y)
                && isOk (float shadowRect.Size.X) && isOk (float shadowRect.Size.Y)
                && isOk offsetX && isOk offsetY
            let shadowBounds, origBounds, buildFullPaths =
                if canonical then
                    let sr0x = m.M11 * float shadowRect.Pos.X + m.DX + offsetX
                    let sr0y = m.M22 * float shadowRect.Pos.Y + m.DY + offsetY
                    let sr1x = m.M11 * (float shadowRect.Pos.X + float shadowRect.Size.X) + m.DX + offsetX
                    let sr1y = m.M22 * (float shadowRect.Pos.Y + float shadowRect.Size.Y) + m.DY + offsetY
                    let or0x = m.M11 * float r.Pos.X + m.DX
                    let or0y = m.M22 * float r.Pos.Y + m.DY
                    let or1x = m.M11 * (float r.Pos.X + float r.Size.X) + m.DX
                    let or1y = m.M22 * (float r.Pos.Y + float r.Size.Y) + m.DY
                    let sb = Some (int (floor (min sr0x sr1x)), int (floor (min sr0y sr1y)), int (ceil (max sr0x sr1x)), int (ceil (max sr0y sr1y)))
                    let ob = Some (int (floor (min or0x or1x)), int (floor (min or0y or1y)), int (ceil (max or0x or1x)), int (ceil (max or0y or1y)))
                    let build () =
                        let sp =
                            if shadowCr > 0.0 then roundedRectPath shadowRect (shadowCr * 1.0<px>) |> List.map (transformPathSeg m)
                            else
                                let (p0, p1, p2, p3) = transformRect m shadowRect
                                [ MoveTo p0; LineTo p1; LineTo p2; LineTo p3; Close ]
                        let op =
                            match cornerRadius with
                            | Some cr -> roundedRectPath r cr |> List.map (transformPathSeg m)
                            | None ->
                                let (p0, p1, p2, p3) = transformRect m r
                                [ MoveTo p0; LineTo p1; LineTo p2; LineTo p3; Close ]
                        struct (sp |> List.map (translatePathSeg offsetX offsetY), op)
                    sb, ob, build
                else
                    let shadowPath =
                        if shadowCr > 0.0 then roundedRectPath shadowRect (shadowCr * 1.0<px>) |> List.map (transformPathSeg m)
                        else
                            let (p0, p1, p2, p3) = transformRect m shadowRect
                            [ MoveTo p0; LineTo p1; LineTo p2; LineTo p3; Close ]
                    let origPath =
                        match cornerRadius with
                        | Some cr -> roundedRectPath r cr |> List.map (transformPathSeg m)
                        | None ->
                            let (p0, p1, p2, p3) = transformRect m r
                            [ MoveTo p0; LineTo p1; LineTo p2; LineTo p3; Close ]
                    let shiftedShadowPath = shadowPath |> List.map (translatePathSeg offsetX offsetY)
                    pathBounds shiftedShadowPath, pathBounds origPath, (fun () -> struct (shiftedShadowPath, origPath))
            match shadowBounds with
            | None -> ()
            | Some (sx0, sy0, sx1, sy1) ->
                let pad = max 0 (blurRadius * 3)
                let rawCropX0 = max 0 (sx0 - pad)
                let rawCropY0 = max 0 (sy0 - pad)
                let rawCropX1 = min fb.W (sx1 + pad)
                let rawCropY1 = min fb.H (sy1 + pad)
                let bx0, by0, bx1, by1 =
                    match clip with
                    | None -> rawCropX0, rawCropY0, rawCropX1, rawCropY1
                    | Some (cl, ct, cw, ch, _) ->
                        max rawCropX0 cl, max rawCropY0 ct, min rawCropX1 (cl + cw), min rawCropY1 (ct + ch)
                let insetVisible =
                    if not inset then true
                    else
                        match origBounds with
                        | None -> false
                        | Some (ox0, oy0, ox1, oy1) -> ox1 > bx0 && ox0 < bx1 && oy1 > by0 && oy0 < by1
                if bx1 > bx0 && by1 > by0 && insetVisible then
                    // Overflow-safe crop shrink to clip +/- 3*r (exact blur support radius).
                    // Only shrink for blurRadius > 0 when it cuts area by more than 2x to keep cache hits high.
                    let cropX0, cropY0, cropX1, cropY1 =
                        match clip with
                        | None -> rawCropX0, rawCropY0, rawCropX1, rawCropY1
                        | Some (cl, ct, cw, ch, _) ->
                            let pad64 = int64 pad
                            let x0 = if int64 cl > int64 rawCropX0 + pad64 then cl - pad else rawCropX0
                            let y0 = if int64 ct > int64 rawCropY0 + pad64 then ct - pad else rawCropY0
                            let cr64 = int64 cl + int64 cw
                            let cb64 = int64 ct + int64 ch
                            let x1 = if cr64 < int64 rawCropX1 - pad64 then int (cr64 + pad64) else rawCropX1
                            let y1 = if cb64 < int64 rawCropY1 - pad64 then int (cb64 + pad64) else rawCropY1
                            let rawArea = int64 (rawCropX1 - rawCropX0) * int64 (rawCropY1 - rawCropY0)
                            let shrunkArea = int64 (x1 - x0) * int64 (y1 - y0)
                            if blurRadius = 0 || shrunkArea * 2L < rawArea then x0, y0, x1, y1
                            else rawCropX0, rawCropY0, rawCropX1, rawCropY1
                    let cropW = cropX1 - cropX0
                    let cropH = cropY1 - cropY0
                    if cropW > 0 && cropH > 0 then
                        let local = translatePathSeg (float -cropX0) (float -cropY0)
                        let buildLocalPaths () =
                            let struct (ssp, op) = buildFullPaths ()
                            struct (List.map local ssp, List.map local op)
#if RBT || FABLE_COMPILER
                        let struct (shifted, original) = buildLocalPaths ()
                        let pixels = rasterShadow cropW cropH blurRadius color inset shifted original
                        let pooled : uint32[] = null
#else
                        let fcx, fcy = float -cropX0, float -cropY0
                        let oCrClamped =
                            if canonical then min rawOrigCr (min (float r.Size.X * 0.5) (float r.Size.Y * 0.5))
                            else rawOrigCr
                        let sCrClamped =
                            if canonical then min shadowCr (min (float shadowRect.Size.X * 0.5) (float shadowRect.Size.Y * 0.5))
                            else shadowCr
                        let ox0 = if canonical then (m.M11 * float r.Pos.X + m.DX) + fcx else 0.0
                        let oy0 = if canonical then (m.M22 * float r.Pos.Y + m.DY) + fcy else 0.0
                        let ox1 = if canonical then (m.M11 * (float r.Pos.X + float r.Size.X) + m.DX) + fcx else 0.0
                        let oy1 = if canonical then (m.M22 * (float r.Pos.Y + float r.Size.Y) + m.DY) + fcy else 0.0
                        let lSx0 = if canonical then (m.M11 * float shadowRect.Pos.X + m.DX + offsetX) + fcx else 0.0
                        let lSy0 = if canonical then (m.M22 * float shadowRect.Pos.Y + m.DY + offsetY) + fcy else 0.0
                        let lSx1 = if canonical then (m.M11 * (float shadowRect.Pos.X + float shadowRect.Size.X) + m.DX + offsetX) + fcx else 0.0
                        let lSy1 = if canonical then (m.M22 * (float shadowRect.Pos.Y + float shadowRect.Size.Y) + m.DY + offsetY) + fcy else 0.0
                        let struct (pixels, pooled) =
                            shadowPixels cropW cropH blurRadius color inset canonical
                                ox0 oy0 ox1 oy1 oCrClamped
                                lSx0 lSy0 lSx1 lSy1 sCrClamped
                                m buildLocalPaths
#endif
                        try
                            let fpx = fb.Pixels
                            let yStart = by0 - cropY0
                            let yEnd = by1 - cropY0 - 1
                            let xStart = bx0 - cropX0
                            let xEnd = bx1 - cropX0 - 1
#if !RBT && !FABLE_COMPILER
                            let hasSkip, skipX0, skipY0, skipX1, skipY1 =
                                if not inset && canonical then
                                    let inMinX = min ox0 ox1
                                    let inMaxX = max ox0 ox1
                                    let inMinY = min oy0 oy1
                                    let inMaxY = max oy0 oy1
                                    let insetPx = if oCrClamped > 0.0 then oCrClamped * 0.30 + 1.0 else 1.0
                                    let sx0 = max xStart (int (ceil (inMinX + insetPx)))
                                    let sx1 = min xEnd (int (floor (inMaxX - insetPx)) - 1)
                                    let sy0 = max yStart (int (ceil (inMinY + insetPx)))
                                    let sy1 = min yEnd (int (floor (inMaxY - insetPx)) - 1)
                                    if sx1 >= sx0 && sy1 >= sy0 then true, sx0, sy0, sx1, sy1
                                    else false, 0, 0, -1, -1
                                else false, 0, 0, -1, -1
#endif
                            match clip with
                            | None ->
#if !RBT && !FABLE_COMPILER
                                let pSpan = System.Span<uint32>(pixels)
                                if not hasSkip then
                                    let runLen = xEnd - xStart + 1
                                    for y = yStart to yEnd do
                                        let sStart = y * cropW + xStart
                                        let dStart = (cropY0 + y) * fb.W + cropX0 + xStart
                                        blendRow (pSpan.Slice(sStart, runLen)) (fpx.Slice(dStart, runLen))
                                else
                                    let fullLen = xEnd - xStart + 1
                                    let leftLen = skipX0 - xStart
                                    let rightStart = skipX1 + 1
                                    let rightLen = xEnd - skipX1
                                    for y = yStart to yEnd do
                                        let sRow = y * cropW
                                        let dRow = (cropY0 + y) * fb.W + cropX0
                                        if y >= skipY0 && y <= skipY1 then
                                            if leftLen > 0 then
                                                blendRow (pSpan.Slice(sRow + xStart, leftLen)) (fpx.Slice(dRow + xStart, leftLen))
                                            if rightLen > 0 then
                                                blendRow (pSpan.Slice(sRow + rightStart, rightLen)) (fpx.Slice(dRow + rightStart, rightLen))
                                        else
                                            blendRow (pSpan.Slice(sRow + xStart, fullLen)) (fpx.Slice(dRow + xStart, fullLen))
#else
                                for y = yStart to yEnd do
                                    let srcRow = y * cropW
                                    let dstRow = (cropY0 + y) * fb.W + cropX0
                                    for x = xStart to xEnd do
                                        let sc = pixels.[srcRow + x]
                                        if Pixel.a sc > 0uy then
                                            let i = dstRow + x
                                            fpx.[i] <- blendPx sc fpx.[i]
#endif
                            | Some (cl, ct, cw, _ch, mask) ->
                                // Inside [bx0, bx1) x [by0, by1), clip coords (u, v) are always in bounds.
#if !RBT && !FABLE_COMPILER
                                let pSpan = System.Span<uint32>(pixels)
                                if not hasSkip then
                                    let runLen = xEnd - xStart + 1
                                    for y = yStart to yEnd do
                                        let sStart = y * cropW + xStart
                                        let dStart = (cropY0 + y) * fb.W + cropX0 + xStart
                                        let mStart = (cropY0 + y - ct) * cw + (cropX0 - cl) + xStart
                                        blendShadowMaskedRow (pSpan.Slice(sStart, runLen)) (fpx.Slice(dStart, runLen)) (System.ReadOnlySpan<byte>(mask, mStart, runLen))
                                else
                                    let fullLen = xEnd - xStart + 1
                                    let leftLen = skipX0 - xStart
                                    let rightStart = skipX1 + 1
                                    let rightLen = xEnd - skipX1
                                    for y = yStart to yEnd do
                                        let sRow = y * cropW
                                        let dRow = (cropY0 + y) * fb.W + cropX0
                                        let mRow = (cropY0 + y - ct) * cw + (cropX0 - cl)
                                        if y >= skipY0 && y <= skipY1 then
                                            if leftLen > 0 then
                                                blendShadowMaskedRow (pSpan.Slice(sRow + xStart, leftLen)) (fpx.Slice(dRow + xStart, leftLen)) (System.ReadOnlySpan<byte>(mask, mRow + xStart, leftLen))
                                            if rightLen > 0 then
                                                blendShadowMaskedRow (pSpan.Slice(sRow + rightStart, rightLen)) (fpx.Slice(dRow + rightStart, rightLen)) (System.ReadOnlySpan<byte>(mask, mRow + rightStart, rightLen))
                                        else
                                            blendShadowMaskedRow (pSpan.Slice(sRow + xStart, fullLen)) (fpx.Slice(dRow + xStart, fullLen)) (System.ReadOnlySpan<byte>(mask, mRow + xStart, fullLen))
#else
                                for y = yStart to yEnd do
                                    let srcRow = y * cropW
                                    let dstRow = (cropY0 + y) * fb.W + cropX0
                                    let maskRow = (cropY0 + y - ct) * cw + (cropX0 - cl)
                                    for x = xStart to xEnd do
                                        let sc = pixels.[srcRow + x]
                                        if Pixel.a sc > 0uy then
                                            let coverage = int mask.[maskRow + x]
                                            if coverage <> 0 then
                                                let i = dstRow + x
                                                let dst = fpx.[i]
                                                let src = blendPx sc dst
                                                fpx.[i] <- if coverage = 255 then src else coveredPixel src dst coverage
#endif
                        finally
#if !RBT && !FABLE_COMPILER
                            if not (isNull pooled) then
                                System.Buffers.ArrayPool<uint32>.Shared.Return(pooled)
#endif
                            ()
        | _ -> invalidArg "cmd" "expected a box shadow"

#if !RBT && !FABLE_COMPILER
    // The two halves of mixBilinear, including its truncation between them.
    let private interpolateRow (src: System.Span<uint32>) offset (lefts: int[]) (rights: int[]) (fxs: float[]) (dst: uint32[]) =
        for i = 0 to dst.Length - 1 do
            let left = lefts.[i]
            if left >= 0 then
                let fx = fxs.[i]
                let p = src.[offset + left]
                dst.[i] <-
                    if fx = 0.0 then p
                    else
                        let q = src.[offset + rights.[i]]
                        let inline channel (a: byte) (b: byte) = byte (float a + (float b - float a) * fx)
                        Pixel.pack
                            (channel (Pixel.b p) (Pixel.b q))
                            (channel (Pixel.g p) (Pixel.g q))
                            (channel (Pixel.r p) (Pixel.r q))
                            (channel (Pixel.a p) (Pixel.a q))

    let inline private mixRows (p: uint32) (q: uint32) (fy: float) : uint32 =
        let inline channel (a: byte) (b: byte) =
            byte (max 0.0 (min 255.0 (float a + (float b - float a) * fy)))
        Pixel.pack
            (channel (Pixel.b p) (Pixel.b q))
            (channel (Pixel.g p) (Pixel.g q))
            (channel (Pixel.r p) (Pixel.r q))
            (channel (Pixel.a p) (Pixel.a q))

    // The resampled rows of one image per thread, so that scrolling it samples
    // only the rows that appear. An output row depends on its two source rows,
    // the column coordinates and the fraction of sampleY. All are compared
    // exactly, so the source may be mutated, moved or replaced at any time.
    type private RetainedRows =
        { mutable Lefts: int[]
          mutable Rights: int[]
          mutable Fractions: float[]
          /// The range of source columns sampled.
          mutable FirstColumn: int
          mutable ColumnCount: int
          /// sampleY for each slot, or NaN. Empty until the coordinates repeat.
          mutable SampleYs: float[]
          /// Per slot: the output row, then copies of its two source rows.
          mutable Slots: uint32[] }

    let private maxRetainedPixels = 3 * 1024 * 1024 // 12 MiB per thread
    let private minRetainedArea = 256 * 256

    let private retainedRows =
        new System.Threading.ThreadLocal<RetainedRows>(fun () ->
            { Lefts = [||]; Rights = [||]; Fractions = [||]; FirstColumn = 0; ColumnCount = 0
              SampleYs = [||]; Slots = [||] })

    let private rowScratch =
        new System.Threading.ThreadLocal<uint32[] * uint32[]>(fun () -> ([||], [||]))

    let private maskRowScratch =
        new System.Threading.ThreadLocal<byte[]>(fun () -> [||])

    [<Struct>]
    type private AxisMiss = { Col: int; Left: int; Right: int; Frac: float }

    let private colMissScratch =
        new System.Threading.ThreadLocal<ResizeArray<AxisMiss>>(fun () -> ResizeArray<AxisMiss>())

    let private imgColScratch =
        new System.Threading.ThreadLocal<int[] * int[] * float[]>(fun () -> ([||], [||], [||]))

    let inline private mixH (a: uint32) (b: uint32) (fx: float) : uint32 =
        let inline ch (x: byte) (y: byte) = byte (float x + (float y - float x) * fx)
        Pixel.pack
            (ch (Pixel.b a) (Pixel.b b))
            (ch (Pixel.g a) (Pixel.g b))
            (ch (Pixel.r a) (Pixel.r b))
            (ch (Pixel.a a) (Pixel.a b))

    let private tryDrawImage1to1 (fb: Framebuffer) (src: Framebuffer) (inv: Matrix3x2) (srcRect: Rect) (dstRect: Rect)
                                 (smooth: bool) (x0: int) (y0: int) (x1: int) (y1: int) : bool =
        let inline isExactInt (v: float) = abs v < 1e9 && floor v = v
        let dx, dy = float dstRect.Pos.X, float dstRect.Pos.Y
        let dw, dh = float dstRect.Size.X, float dstRect.Size.Y
        let sx, sy = float srcRect.Pos.X, float srcRect.Pos.Y
        let sw, sh = float srcRect.Size.X, float srcRect.Size.Y
        if not (inv.M11 = 1.0 && inv.M22 = 1.0 && inv.M12 = 0.0 && inv.M21 = 0.0
                && sw = dw && sh = dh && dw > 0.0 && dh > 0.0
                && isExactInt sx && isExactInt sy && isExactInt dx && isExactInt dy
                && isExactInt inv.DX && isExactInt inv.DY) then
            false
        else
            let spx = src.Pixels
            let dpx = fb.Pixels
            if pixelsOverlap spx dpx then false
            elif not smooth then
                let width = x1 - x0
                let relX0 = int64 x0 + int64 inv.DX - int64 dx
                let baseSrcCol64 = int64 sx + relX0
                if width <= 0 || relX0 < 0L || relX0 + int64 width > int64 dw
                   || baseSrcCol64 < 0L || baseSrcCol64 + int64 width > int64 src.W then
                    false
                else
                    let baseSrcCol = int baseSrcCol64
                    let relYOff = int64 inv.DY - int64 dy
                    let sy64 = int64 sy
                    let dh64 = int64 dh
                    let srcH64 = int64 src.H
                    let srcW = src.W
                    let fbW = fb.W
                    for y = y0 to y1 - 1 do
                        let ry = int64 y + relYOff
                        if ry >= 0L && ry < dh64 then
                            let srcRow = sy64 + ry
                            if srcRow >= 0L && srcRow < srcH64 then
                                blendRow (spx.Slice(int srcRow * srcW + baseSrcCol, width)) (dpx.Slice(y * fbW + x0, width))
                    true
            else
                let width = x1 - x0
                let baseSrcCol64 = int64 sx + int64 x0 + int64 inv.DX - int64 dx
                if baseSrcCol64 < 0L || baseSrcCol64 + int64 width > int64 src.W then false
                else
                    let baseSrcCol = int baseSrcCol64
                    let misses = colMissScratch.Value
                    misses.Clear()
                    let mutable allInside = true
                    let mutable i = 0
                    while allInside && i < width do
                        let px = float (x0 + i) + 0.5
                        let u = (inv.M11 * px + inv.M21 * 0.5 + inv.DX - dx) / dw
                        if not (u >= 0.0 && u < 1.0) then
                            allInside <- false
                        else
                            let sampleX = sx + u * sw - 0.5
                            let texel = int (floor sampleX)
                            let fx = sampleX - float texel
                            if texel <> baseSrcCol + i || fx <> 0.0 then
                                misses.Add { Col = i; Left = clampIndex (src.W - 1) texel; Right = clampIndex (src.W - 1) (texel + 1); Frac = fx }
                        i <- i + 1
                    if not allInside then false
                    else
                        for y = y0 to y1 - 1 do
                            let py = float y + 0.5
                            let v = (inv.M12 * 0.5 + inv.M22 * py + inv.DY - dy) / dh
                            if v >= 0.0 && v < 1.0 then
                                let sampleY = sy + v * sh - 0.5
                                let texelY = int (floor sampleY)
                                let top = clampIndex (src.H - 1) texelY * src.W
                                let row = y * fb.W + x0
                                let fy = sampleY - float texelY
                                if fy = 0.0 then
                                    let mutable spanStart = 0
                                    for mi = 0 to misses.Count - 1 do
                                        let miss = misses.[mi]
                                        let spanLen = miss.Col - spanStart
                                        if spanLen > 0 then
                                            blendRow (spx.Slice(top + baseSrcCol + spanStart, spanLen)) (dpx.Slice(row + spanStart, spanLen))
                                        let c00 = spx.[top + miss.Left]
                                        let p = if miss.Frac = 0.0 then c00 else mixH c00 spx.[top + miss.Right] miss.Frac
                                        dpx.[row + miss.Col] <- blendPx p dpx.[row + miss.Col]
                                        spanStart <- miss.Col + 1
                                    let tailLen = width - spanStart
                                    if tailLen > 0 then
                                        blendRow (spx.Slice(top + baseSrcCol + spanStart, tailLen)) (dpx.Slice(row + spanStart, tailLen))
                                else
                                    let bottom = clampIndex (src.H - 1) (texelY + 1) * src.W
                                    let mutable spanStart = 0
                                    for mi = 0 to misses.Count - 1 do
                                        let miss = misses.[mi]
                                        for c = spanStart to miss.Col - 1 do
                                            let srcIdx = baseSrcCol + c
                                            let p = mixRows spx.[top + srcIdx] spx.[bottom + srcIdx] fy
                                            dpx.[row + c] <- blendPx p dpx.[row + c]
                                        let c00 = spx.[top + miss.Left]
                                        let c01 = spx.[bottom + miss.Left]
                                        let p =
                                            if miss.Frac = 0.0 then mixRows c00 c01 fy
                                            else mixBilinear c00 spx.[top + miss.Right] c01 spx.[bottom + miss.Right] miss.Frac fy
                                        dpx.[row + miss.Col] <- blendPx p dpx.[row + miss.Col]
                                        spanStart <- miss.Col + 1
                                    for c = spanStart to width - 1 do
                                        let srcIdx = baseSrcCol + c
                                        let p = mixRows spx.[top + srcIdx] spx.[bottom + srcIdx] fy
                                        dpx.[row + c] <- blendPx p dpx.[row + c]
                        true

    let private sameItems<'T when 'T :> System.IEquatable<'T>> (a: 'T[]) (b: 'T[]) : bool =
        System.MemoryExtensions.SequenceEqual<'T>(System.ReadOnlySpan<'T>(a), System.ReadOnlySpan<'T>(b))

    // Whether to draw through the cache. The first use of a set of columns only
    // keeps references to its coordinates, so a single draw copies no pixels.
    // The size limits also bound those arrays; the scale limit (false for NaN)
    // lets the caller convert device rows to int64.
    let private prepareRetained (cache: RetainedRows) (lefts: int[]) (rights: int[]) (fxs: float[])
                                (deviceScale: float) visibleRows =
        let width = lefts.Length
        if width < 64 || width > 8192 || visibleRows < 2 || visibleRows > 8192
           || width * visibleRows < minRetainedArea
           || not (deviceScale > 0.0 && deviceScale < 1e12) then false
        elif not (sameItems lefts cache.Lefts && sameItems rights cache.Rights && sameItems fxs cache.Fractions) then
            cache.Lefts <- lefts
            cache.Rights <- rights
            cache.Fractions <- fxs
            cache.SampleYs <- [||]
            false
        elif cache.SampleYs.Length >= visibleRows then true
        else
            let mutable first = System.Int32.MaxValue
            let mutable last = -1
            for i = 0 to width - 1 do
                if lefts.[i] >= 0 then
                    // The right texel is 0 where texel + 1 wrapped around.
                    first <- min first (min lefts.[i] rights.[i])
                    last <- max last (max lefts.[i] rights.[i])
            let columns = last - first + 1
            if last < 0 || columns > maxRetainedPixels then false
            else
                let stride = width + 2 * columns
                let count = int (min (ceil deviceScale) (float (min (2 * visibleRows) (maxRetainedPixels / stride))))
                if count < visibleRows then false
                else
                    cache.FirstColumn <- first
                    cache.ColumnCount <- columns
                    if cache.Slots.Length < count * stride then
                        cache.Slots <- Array.zeroCreate (count * stride)
                    cache.SampleYs <- Array.create count nan
                    true

    // True if the slot already holds this row. Otherwise saves the source rows
    // and clears the output; the caller sets SampleYs once it is complete.
    let private findRetained (cache: RetainedRows) (src: System.Span<uint32>) top bottom (sampleY: float) slot =
        let width = cache.Lefts.Length
        let columns = cache.ColumnCount
        let start = slot * (width + 2 * columns)
        let above = src.Slice(top + cache.FirstColumn, columns)
        let below = src.Slice(bottom + cache.FirstColumn, columns)
        let savedAbove = System.Span<uint32>(cache.Slots, start + width, columns)
        let savedBelow = System.Span<uint32>(cache.Slots, start + width + columns, columns)
        if cache.SampleYs.[slot] = sampleY && samePixels above savedAbove && samePixels below savedBelow then true
        else
            cache.SampleYs.[slot] <- nan
            above.CopyTo savedAbove
            below.CopyTo savedBelow
            System.Array.Clear(cache.Slots, start, width)
            false
#endif

    // Without rotation or skew, source x depends only on the column and source
    // y only on the row. The zero cross terms stay in the sums to keep the
    // general loop's arithmetic. Column coordinates are always precomputed.
    // Sampled rows are reused only if src does not overlap fb; otherwise
    // texels must be read as each pixel is drawn.
    let private drawImageAxisAligned (fb: Framebuffer) (src: Framebuffer) (inv: Matrix3x2) (srcRect: Rect) (dstRect: Rect)
                                     (smooth: bool) (x0: int) (y0: int) (x1: int) (y1: int) =
#if !RBT && !FABLE_COMPILER
        if tryDrawImage1to1 fb src inv srcRect dstRect smooth x0 y0 x1 y1 then () else
#endif
        let dx, dy = float dstRect.Pos.X, float dstRect.Pos.Y
        let dw, dh = float dstRect.Size.X, float dstRect.Size.Y
        let sx, sy = float srcRect.Pos.X, float srcRect.Pos.Y
        let sw, sh = float srcRect.Size.X, float srcRect.Size.Y
        let center = if smooth then 0.5 else 0.0
        let width = x1 - x0
        let spx = src.Pixels
        let dpx = fb.Pixels
#if !RBT && !FABLE_COMPILER
        // When magnifying vertically, consecutive rows share source rows. Keep
        // the last two, already interpolated horizontally, for this call only.
        // An aliased source changes while drawing and takes the direct loop.
        let separate = smooth && not (pixelsOverlap spx dpx)
        let reuseRows = separate && abs (inv.M22 * sh / dh) < 1.0
        // Large images also keep finished rows between calls.
        let cache = retainedRows.Value
        let deviceScale = dh / abs inv.M22
        let visibleRows = y1 - y0
        let mayRetain =
            separate
            && width >= 64 && width <= 8192 && visibleRows >= 2 && visibleRows <= 8192
            && width * visibleRows >= minRetainedArea
            && deviceScale > 0.0 && deviceScale < 1e12
        let lefts, rights, fxs =
            if mayRetain then
                let l = Array.create width (-1)
                let r = Array.zeroCreate<int> width
                let f = Array.zeroCreate<float> width
                (l, r, f)
            else
                let (pl, pr, pf) = imgColScratch.Value
                let l = if pl.Length >= width then System.Array.Fill(pl, -1, 0, width); pl else Array.create width (-1)
                let r = if smooth then (if pr.Length >= width then pr else Array.zeroCreate<int> width) else Array.empty<int>
                let f = if smooth then (if pf.Length >= width then pf else Array.zeroCreate<float> width) else Array.empty<float>
                if not (obj.ReferenceEquals(l, pl)) || not (obj.ReferenceEquals(r, pr)) || not (obj.ReferenceEquals(f, pf)) then
                    imgColScratch.Value <- (l, r, f)
                (l, r, f)
#else
        // A left texel of -1 marks a column outside the destination rect.
        let lefts = Array.create width (-1)
        // Nearest sampling needs neither the right texel nor the fraction.
        let rights = if smooth then Array.zeroCreate<int> width else Array.empty<int>
        let fxs = if smooth then Array.zeroCreate<float> width else Array.empty<float>
#endif
        for i = 0 to width - 1 do
            let px = float (x0 + i) + 0.5
            let u = (inv.M11 * px + inv.M21 * 0.5 + inv.DX - dx) / dw
            if u >= 0.0 && u < 1.0 then
                let sampleX = sx + u * sw - center
                let texel = int (floor sampleX)
                lefts.[i] <- clampIndex (src.W - 1) texel
                if smooth then
                    rights.[i] <- clampIndex (src.W - 1) (texel + 1)
                    fxs.[i] <- sampleX - float texel
#if !RBT && !FABLE_COMPILER
        let retain = mayRetain && prepareRetained cache lefts rights fxs deviceScale visibleRows
        // Allocated by the first row that is not already in the cache.
        let mutable above = Array.empty<uint32>
        let mutable below = Array.empty<uint32>
        // Source offsets of the rows held; -1 is empty.
        let mutable aboveRow = -1
        let mutable belowRow = -1
#endif
        for y = y0 to y1 - 1 do
            let py = float y + 0.5
            let v = (inv.M12 * 0.5 + inv.M22 * py + inv.DY - dy) / dh
            if v >= 0.0 && v < 1.0 then
                let sampleY = sy + v * sh - center
                let texel = int (floor sampleY)
                let top = clampIndex (src.H - 1) texel * src.W
                let row = y * fb.W + x0
                let fy = sampleY - float texel
                let bottom = clampIndex (src.H - 1) (texel + 1) * src.W
#if !RBT && !FABLE_COMPILER
                // Consecutive device rows of the image take consecutive slots.
                let slot = if retain then int (int64 (v * deviceScale) % int64 cache.SampleYs.Length) else -1
                let hit = retain && findRetained cache spx top bottom sampleY slot
                // Blending over the cleared slot stores the sampled pixels.
                let out = if retain then System.Span<uint32>(cache.Slots) else dpx
                let at = if retain then slot * (width + 2 * cache.ColumnCount) else row
                if hit then ()
                elif reuseRows then
                    if above.Length = 0 then
                        let (sA, sB) = rowScratch.Value
                        if sA.Length < width then
                            above <- Array.zeroCreate<uint32> width
                            below <- Array.zeroCreate<uint32> width
                            rowScratch.Value <- (above, below)
                        else
                            above <- sA
                            below <- sB
                    // Step down, or up when the image is flipped.
                    if aboveRow <> top && (belowRow = top || aboveRow = bottom) then
                        let pixels = above
                        let offset = aboveRow
                        above <- below
                        aboveRow <- belowRow
                        below <- pixels
                        belowRow <- offset
                    if aboveRow <> top then
                        interpolateRow spx top lefts rights fxs above
                        aboveRow <- top
                    if fy <> 0.0 && belowRow <> bottom then
                        interpolateRow spx bottom lefts rights fxs below
                        belowRow <- bottom
                    for i = 0 to width - 1 do
                        if lefts.[i] >= 0 then
                            let pixel = if fy = 0.0 then above.[i] else mixRows above.[i] below.[i] fy
                            out.[at + i] <- blendPx pixel out.[at + i]
                elif smooth then
#else
                let out = dpx
                let at = row
                if smooth then
#endif
                    for i = 0 to width - 1 do
                        let left = lefts.[i]
                        if left >= 0 then
                            let fx = fxs.[i]
                            let c00 = spx.[top + left]
                            let pixel =
                                if fx = 0.0 && fy = 0.0 then c00
                                else
                                    let right = rights.[i]
                                    let c10 = spx.[top + right]
                                    let c01 = spx.[bottom + left]
                                    let c11 = spx.[bottom + right]
                                    mixBilinear c00 c10 c01 c11 fx fy
                            out.[at + i] <- blendPx pixel out.[at + i]
                else
#if !RBT && !FABLE_COMPILER
                    if not (pixelsOverlap spx dpx) then
                        let mutable i = 0
                        while i < width do
                            let l0 = lefts.[i]
                            if l0 < 0 then
                                i <- i + 1
                            else
                                let spanStart = i
                                let mutable prev = l0
                                i <- i + 1
                                while i < width && lefts.[i] = prev + 1 do
                                    prev <- prev + 1
                                    i <- i + 1
                                let spanLen = i - spanStart
                                blendRow (spx.Slice(top + l0, spanLen)) (dpx.Slice(row + spanStart, spanLen))
                    else
#endif
                        for i = 0 to width - 1 do
                            let left = lefts.[i]
                            if left >= 0 then
                                dpx.[row + i] <- blendPx spx.[top + left] dpx.[row + i]
#if !RBT && !FABLE_COMPILER
                if retain then
                    cache.SampleYs.[slot] <- sampleY
                    blendRow (out.Slice(at, width)) (dpx.Slice(row, width))
#endif

    let rec private maxBlurPadCmds (cmds: Cmd list) : int =
        let mutable pad = 0
        for cmd in cmds do
            let p =
                match cmd with
                | BoxShadow (_, _, _, blurRadius, _, _, _, _) -> max 0 (blurRadius * 3)
                | Clip (_, _, inner)
                | Group (_, _, inner)
                | SaveRestore inner
                | AntiAlias (_, inner)
                | Blend (_, inner)
                | Mask (_, inner)
                | WithShape (_, inner) -> maxBlurPadCmds inner
                | Filtered (filters, inner) ->
                    let mutable fp = maxBlurPadCmds inner
                    for f in filters do
                        match f with
                        | Blur r -> fp <- max fp (max 0 (r * 3))
                        | DropShadow (ox, oy, r, _) ->
                            fp <- max fp (int (ceil (max (abs ox) (abs oy))) + max 0 (r * 3))
                        | _ -> ()
                    fp
                | _ -> 0
            if p > pad then pad <- p
        pad

#if !RBT && !FABLE_COMPILER
    // Clips normally draw into a copy of their backdrop. These commands touch
    // only pixels of their target and run no caller code, so they can draw
    // into it directly unless an image/paint reads the pixels being drawn.
    // Excludes Custom filters, ColorManagedGroup4, ShaderFill, RetainedGlesLayer,
    // BackdropFilter (reads backdrop outside a shorter row slice), and DamagePatch.
    let private paintSafeInPlace (target: Framebuffer) (paint: Paint) =
        match paint with
        | TilingPaint (src, _, _, _) -> not (pixelsOverlap src.Pixels target.Pixels)
        | ImagePaint (src, _) -> not (pixelsOverlap src.Pixels target.Pixels)
        | _ -> true

    let rec private drawsInPlace (target: Framebuffer) cmd =
        match cmd with
        | Clear _ | Line _ | FillRect _ | StrokeRect _ | FillCircle _ | FillTri _
        | FillRoundedRect _ | FillRoundedRect4 _ | DrawBorder _ | BoxShadow _
        | BlitExternalTexture _ | BlitTexture _ -> true
        | FillPath (_, paint, _) | DrawGlyphs (_, _, paint) | PathBool (_, _, _, paint, _) ->
            paintSafeInPlace target paint
        | StrokePath (_, style) | StrokeRoundedRect (_, _, style) | StrokeRoundedRect4 (_, _, _, _, _, style) ->
            paintSafeInPlace target style.Paint
        | StrokeToFill (_, style, paint, _) ->
            paintSafeInPlace target style.Paint && paintSafeInPlace target paint
        | DrawImage (src, _, _, _) | DrawImageReduced (src, _, _, _) | Blit (src, _, _) ->
            not (pixelsOverlap src.Pixels target.Pixels)
        | Group (_, _, cmds) | SaveRestore cmds | AntiAlias (_, cmds) | Blend (_, cmds)
        | Clip (_, _, cmds) | Group3D (_, _, cmds) | WithShape (_, cmds) ->
            cmds |> List.forall (drawsInPlace target)
        | Filtered (filters, cmds) ->
            filterExpansion filters <> None && cmds |> List.forall (drawsInPlace target)
        | Mask (maskCmds, cmds) ->
            maskCmds |> List.forall (drawsInPlace target) && cmds |> List.forall (drawsInPlace target)
        | TransparencyGroup (_, _, _, _, mask, cmds)
        | ColorManagedGroup (_, _, _, _, _, mask, cmds) ->
            (match mask with None -> true | Some mc -> mc |> List.forall (drawsInPlace target))
            && cmds |> List.forall (drawsInPlace target)
        | Components4 (a, b) -> drawsInPlace target a && drawsInPlace target b
        | ColorManagedGroup4 _ | ShaderFill _ | RetainedGlesLayer _ | BackdropFilter _ | DamagePatch _ -> false

#endif

    let inline private isFiniteSmall (v: float) = v > -1e15 && v < 1e15 // false for NaN / +/-Inf

    let private aabbIntersectsViewport (fb: Framebuffer) (m: Matrix3x2)
                                       (lx0: float) (ly0: float) (lx1: float) (ly1: float) (pad: float) : bool =
        if not (isFiniteSmall lx0 && isFiniteSmall ly0 && isFiniteSmall lx1 && isFiniteSmall ly1
                && isFiniteSmall m.M11 && isFiniteSmall m.M12 && isFiniteSmall m.M21 && isFiniteSmall m.M22
                && isFiniteSmall m.DX && isFiniteSmall m.DY && isFiniteSmall pad) then true
        else
            let minX, maxX, minY, maxY =
                if m.M12 = 0.0 && m.M21 = 0.0 then
                    let x0 = m.M11 * lx0 + m.DX
                    let x1 = m.M11 * lx1 + m.DX
                    let y0 = m.M22 * ly0 + m.DY
                    let y1 = m.M22 * ly1 + m.DY
                    min x0 x1, max x0 x1, min y0 y1, max y0 y1
                else
                    let x00 = m.M11 * lx0 + m.M21 * ly0 + m.DX
                    let y00 = m.M12 * lx0 + m.M22 * ly0 + m.DY
                    let x10 = m.M11 * lx1 + m.M21 * ly0 + m.DX
                    let y10 = m.M12 * lx1 + m.M22 * ly0 + m.DY
                    let x01 = m.M11 * lx0 + m.M21 * ly1 + m.DX
                    let y01 = m.M12 * lx0 + m.M22 * ly1 + m.DY
                    let x11 = m.M11 * lx1 + m.M21 * ly1 + m.DX
                    let y11 = m.M12 * lx1 + m.M22 * ly1 + m.DY
                    min (min x00 x10) (min x01 x11), max (max x00 x10) (max x01 x11),
                    min (min y00 y10) (min y01 y11), max (max y00 y10) (max y01 y11)
            not (maxX + pad < 0.0 || minX - pad > float fb.W || maxY + pad < 0.0 || minY - pad > float fb.H)

    let inline private rectIntersectsViewport (fb: Framebuffer) (m: Matrix3x2) (r: Rect) (pad: float) : bool =
        let x0, y0 = float r.Pos.X, float r.Pos.Y
        let x1, y1 = x0 + float r.Size.X, y0 + float r.Size.Y
        aabbIntersectsViewport fb m (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1) pad

    /// Conservative local-space AABB for PathSeg list. Returns ValueNone for
    /// non-finite coords so elliptic arc scaling (lambda > 1 in flattenArc) can never false-cull.
    let private trySegsLocalBounds (segs: PathSeg list) : struct (float * float * float * float) voption =
        let mutable any = false
        let mutable ok = true
        let mutable hasCur = false
        let mutable curX, curY = 0.0, 0.0
        let mutable startX, startY = 0.0, 0.0
        let mutable minX, minY = System.Double.PositiveInfinity, System.Double.PositiveInfinity
        let mutable maxX, maxY = System.Double.NegativeInfinity, System.Double.NegativeInfinity
        let mutable arcPad = 0.0
        let inline addPt (p: Vec2) =
            let x, y = float p.X, float p.Y
            if not (isFiniteSmall x && isFiniteSmall y) then ok <- false
            else
                any <- true
                if x < minX then minX <- x
                if y < minY then minY <- y
                if x > maxX then maxX <- x
                if y > maxY then maxY <- y
        let mutable cur = segs
        while ok && not cur.IsEmpty do
            match cur.Head with
            | MoveTo p ->
                addPt p
                curX <- float p.X; curY <- float p.Y
                startX <- curX; startY <- curY
                hasCur <- true
            | LineTo p ->
                addPt p
                curX <- float p.X; curY <- float p.Y
                hasCur <- true
            | QuadTo (cp, pt) ->
                addPt cp; addPt pt
                curX <- float pt.X; curY <- float pt.Y
                hasCur <- true
            | CubicTo (c1, c2, pt) ->
                addPt c1; addPt c2; addPt pt
                curX <- float pt.X; curY <- float pt.Y
                hasCur <- true
            | ArcTo (rx, ry, _, _, _, pt) ->
                let frx, fry = abs (float rx), abs (float ry)
                let ex, ey = float pt.X, float pt.Y
                if not (isFiniteSmall frx && isFiniteSmall fry && isFiniteSmall ex && isFiniteSmall ey) then
                    ok <- false
                elif abs (frx - fry) <= 1e-6 then
                    addPt pt
                    let d = 2.0 * frx
                    if d > arcPad then arcPad <- d
                elif min frx fry < 0.0001 then
                    addPt pt
                elif hasCur then
                    let minR = min frx fry
                    let maxR = max frx fry
                    let dx = (curX - ex) * 0.5
                    let dy = (curY - ey) * 0.5
                    let rChord = sqrt (dx * dx + dy * dy)
                    let maxR' = maxR * max 1.0 (rChord / minR)
                    if not (isFiniteSmall maxR') then ok <- false
                    else
                        addPt pt
                        let d = 2.0 * maxR'
                        if d > arcPad then arcPad <- d
                else
                    ok <- false
                curX <- ex; curY <- ey
                hasCur <- true
            | Close ->
                curX <- startX; curY <- startY
            cur <- cur.Tail
        if not ok then ValueNone
        elif not any then ValueSome (struct (1.0, 1.0, -1.0, -1.0)) // empty sentinel
        else ValueSome (struct (minX - arcPad, minY - arcPad, maxX + arcPad, maxY + arcPad))

    let private segsIntersectsViewport (fb: Framebuffer) (m: Matrix3x2) (segs: PathSeg list) (pad: float) : bool =
        match trySegsLocalBounds segs with
        | ValueNone -> true // unknown -> never false-cull
        | ValueSome (struct (lx0, ly0, lx1, ly1)) ->
            lx0 <= lx1 && ly0 <= ly1 && aabbIntersectsViewport fb m lx0 ly0 lx1 ly1 pad

    let inline private strokePad (style': StrokeStyle) : float =
        let hw = abs (float style'.Width) * 0.5
        let mult =
            if style'.Join = Miter then max 1.5 style'.MiterLimit
            else 1.5 // covers Square cap sqrt(2) * hw and Round cap/join
        hw * mult + 2.0

#if !RBT && !FABLE_COMPILER
    // Grow bounds (left, top, right, bottom) by the device pixels a command can
    // touch. False if that is not simple to tell. The limit keeps rounding far
    // below the pixel of padding that copyBounds adds.
    let rec private addBounds (bounds: float[]) (m: Matrix3x2) cmd =
        let inline small v = abs v < 1e9 // false for NaN
        let inline smallMatrix () =
            small m.M11 && small m.M12 && small m.M21 && small m.M22 && small m.DX && small m.DY
        let inline add x0 y0 x1 y1 =
            bounds.[0] <- min bounds.[0] (min x0 x1)
            bounds.[1] <- min bounds.[1] (min y0 y1)
            bounds.[2] <- max bounds.[2] (max x0 x1)
            bounds.[3] <- max bounds.[3] (max y0 y1)
            small x0 && small y0 && small x1 && small y1
        let inline addLocalAabb lx0 ly0 lx1 ly1 pad =
            if not (smallMatrix () && small lx0 && small ly0 && small lx1 && small ly1 && small pad) then false
            elif m.M12 = 0.0 && m.M21 = 0.0 then
                let x0 = m.M11 * lx0 + m.DX
                let x1 = m.M11 * lx1 + m.DX
                let y0 = m.M22 * ly0 + m.DY
                let y1 = m.M22 * ly1 + m.DY
                add (min x0 x1 - pad) (min y0 y1 - pad) (max x0 x1 + pad) (max y0 y1 + pad)
            else
                let x00 = m.M11 * lx0 + m.M21 * ly0 + m.DX
                let y00 = m.M12 * lx0 + m.M22 * ly0 + m.DY
                let x10 = m.M11 * lx1 + m.M21 * ly0 + m.DX
                let y10 = m.M12 * lx1 + m.M22 * ly0 + m.DY
                let x01 = m.M11 * lx0 + m.M21 * ly1 + m.DX
                let y01 = m.M12 * lx0 + m.M22 * ly1 + m.DY
                let x11 = m.M11 * lx1 + m.M21 * ly1 + m.DX
                let y11 = m.M12 * lx1 + m.M22 * ly1 + m.DY
                let minX = min (min x00 x10) (min x01 x11)
                let maxX = max (max x00 x10) (max x01 x11)
                let minY = min (min y00 y10) (min y01 y11)
                let maxY = max (max y00 y10) (max y01 y11)
                add (minX - pad) (minY - pad) (maxX + pad) (maxY + pad)
        match cmd with
        | Group (xform, _, cmds) ->
            let combined = Matrix3x2.multiply xform m
            cmds |> List.forall (addBounds bounds combined)
        | FillRect (r, _) | FillRoundedRect (r, _, _) | FillRoundedRect4 (r, _, _, _, _, _)
        | DrawImage (_, _, r, _) | DrawImageReduced (_, _, r, _) when m.M12 = 0.0 && m.M21 = 0.0 ->
            let p, _, q, _ = transformRect m r
            small m.DX && small m.DY && small (float r.Pos.X) && small (float r.Pos.Y)
            && small (float r.Size.X) && small (float r.Size.Y)
            && add (float p.X) (float p.Y) (float q.X) (float q.Y)
        | FillPath (segs, _, _) ->
            match trySegsLocalBounds segs with
            | ValueNone -> false
            | ValueSome (struct (lx0, ly0, lx1, ly1)) ->
                if lx0 > lx1 || ly0 > ly1 then true
                else addLocalAabb lx0 ly0 lx1 ly1 1.0
        | StrokePath (segs, style) ->
            let style' = strokeStyleInDeviceSpace m style
            let pad = strokePad style'
            match trySegsLocalBounds segs with
            | ValueNone -> false
            | ValueSome (struct (lx0, ly0, lx1, ly1)) ->
                if lx0 > lx1 || ly0 > ly1 then true
                else addLocalAabb lx0 ly0 lx1 ly1 pad
        | StrokeRoundedRect (r, _, style) | StrokeRoundedRect4 (r, _, _, _, _, style) ->
            let style' = strokeStyleInDeviceSpace m style
            let pad = strokePad style'
            let x0, y0 = float r.Pos.X, float r.Pos.Y
            let x1, y1 = x0 + float r.Size.X, y0 + float r.Size.Y
            addLocalAabb (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1) pad
        | Line (p0, p1, _, width) ->
            let fw = abs (float width)
            if not (small fw) then false
            else
                let x0, y0, x1, y1 = float p0.X, float p0.Y, float p1.X, float p1.Y
                addLocalAabb (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1) (fw * 0.5 + 2.0)
        | StrokeRect (r, _, width) ->
            let fw = abs (float width)
            if not (small fw) then false
            else
                let x0, y0 = float r.Pos.X, float r.Pos.Y
                let x1, y1 = x0 + float r.Size.X, y0 + float r.Size.Y
                addLocalAabb (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1) (fw * 0.5 + 2.0)
        | FillCircle (center, radius, _) ->
            let cr = abs (float radius)
            let cx, cy = float center.X, float center.Y
            if not (small cr && small cx && small cy) then false
            else addLocalAabb (cx - cr) (cy - cr) (cx + cr) (cy + cr) 1.0
        | BoxShadow (r, offsetX, offsetY, blur, spread, _, inset, _) ->
            let sf = float spread
            let rx0, ry0 = float r.Pos.X, float r.Pos.Y
            let rx1, ry1 = rx0 + float r.Size.X, ry0 + float r.Size.Y
            if not (smallMatrix () && small rx0 && small ry0 && small rx1 && small ry1 && small offsetX && small offsetY && small sf && small (float blur)) then false
            elif inset then
                addLocalAabb (min rx0 rx1) (min ry0 ry1) (max rx0 rx1) (max ry0 ry1) 2.0
            else
                let sp = max 0.0 sf
                let lx0, ly0, lx1, ly1 = min rx0 rx1 - sp, min ry0 ry1 - sp, max rx0 rx1 + sp, max ry0 ry1 + sp
                let pad = float (max 0 (blur * 3)) + 2.0
                let x00 = m.M11 * lx0 + m.M21 * ly0 + m.DX + offsetX
                let y00 = m.M12 * lx0 + m.M22 * ly0 + m.DY + offsetY
                let x10 = m.M11 * lx1 + m.M21 * ly0 + m.DX + offsetX
                let y10 = m.M12 * lx1 + m.M22 * ly0 + m.DY + offsetY
                let x01 = m.M11 * lx0 + m.M21 * ly1 + m.DX + offsetX
                let y01 = m.M12 * lx0 + m.M22 * ly1 + m.DY + offsetY
                let x11 = m.M11 * lx1 + m.M21 * ly1 + m.DX + offsetX
                let y11 = m.M12 * lx1 + m.M22 * ly1 + m.DY + offsetY
                let minX = min (min x00 x10) (min x01 x11)
                let maxX = max (max x00 x10) (max x01 x11)
                let minY = min (min y00 y10) (min y01 y11)
                let maxY = max (max y00 y10) (max y01 y11)
                add (minX - pad) (minY - pad) (maxX + pad) (maxY + pad)
        | Clip (segs, _, cmds) ->
            if cmds.IsEmpty then true
            else
                match trySegsLocalBounds segs with
                | ValueNone -> cmds |> List.forall (addBounds bounds m)
                | ValueSome (struct (lx0, ly0, lx1, ly1)) ->
                    if lx0 > lx1 || ly0 > ly1 then true
                    else
                        let cb = [| infinity; infinity; -infinity; -infinity |]
                        let inline addClip x0 y0 x1 y1 =
                            cb.[0] <- min cb.[0] (min x0 x1)
                            cb.[1] <- min cb.[1] (min y0 y1)
                            cb.[2] <- max cb.[2] (max x0 x1)
                            cb.[3] <- max cb.[3] (max y0 y1)
                            small x0 && small y0 && small x1 && small y1
                        let clipOk =
                            if not (smallMatrix () && small lx0 && small ly0 && small lx1 && small ly1) then false
                            elif m.M12 = 0.0 && m.M21 = 0.0 then
                                let x0 = m.M11 * lx0 + m.DX
                                let x1 = m.M11 * lx1 + m.DX
                                let y0 = m.M22 * ly0 + m.DY
                                let y1 = m.M22 * ly1 + m.DY
                                addClip (min x0 x1 - 1.0) (min y0 y1 - 1.0) (max x0 x1 + 1.0) (max y0 y1 + 1.0)
                            else
                                let x00 = m.M11 * lx0 + m.M21 * ly0 + m.DX
                                let y00 = m.M12 * lx0 + m.M22 * ly0 + m.DY
                                let x10 = m.M11 * lx1 + m.M21 * ly0 + m.DX
                                let y10 = m.M12 * lx1 + m.M22 * ly0 + m.DY
                                let x01 = m.M11 * lx0 + m.M21 * ly1 + m.DX
                                let y01 = m.M12 * lx0 + m.M22 * ly1 + m.DY
                                let x11 = m.M11 * lx1 + m.M21 * ly1 + m.DX
                                let y11 = m.M12 * lx1 + m.M22 * ly1 + m.DY
                                addClip (min (min x00 x10) (min x01 x11) - 1.0) (min (min y00 y10) (min y01 y11) - 1.0)
                                        (max (max x00 x10) (max x01 x11) + 1.0) (max (max y00 y10) (max y01 y11) + 1.0)
                        if not clipOk then false
                        else
                            let db = [| infinity; infinity; -infinity; -infinity |]
                            if cmds |> List.forall (addBounds db m) then
                                let ix0 = max cb.[0] db.[0]
                                let iy0 = max cb.[1] db.[1]
                                let ix1 = min cb.[2] db.[2]
                                let iy1 = min cb.[3] db.[3]
                                if ix0 >= ix1 || iy0 >= iy1 then true
                                else add ix0 iy0 ix1 iy1
                            else
                                add cb.[0] cb.[1] cb.[2] cb.[3]
        | Blit (src, pos, _) ->
            // A blit is never scaled.
            let p = Matrix3x2.transformVec2 m pos
            add (float p.X) (float p.Y) (float p.X + float src.W) (float p.Y + float src.H)
        | DrawGlyphs (origin, runs, _) when m.M12 = 0.0 && m.M21 = 0.0 ->
            let ox, oy = float origin.X, float origin.Y
            if not (small ox && small oy && small m.M11 && small m.M22 && small m.DX && small m.DY) then false
            else
                let mutable ok = true
                let mutable rList = runs
                while ok && not rList.IsEmpty do
                    let run = rList.Head
                    rList <- rList.Tail
                    let ppem = int (round run.FontSize)
                    if ppem < 1 || ppem > 128 then
                        ok <- false
                    else
                        let glyphs = run.Glyphs
                        if glyphs.Length > 0 then
                            match Text.tryFontBBoxV run.Font with
                            | ValueNone -> ok <- false
                            | ValueSome (struct (fxMin, fyMin, fxMax, fyMax)) ->
                                let s = run.FontSize / Text.unitsPerEm run.Font
                                let pad = 4.0
                                let mutable minGX = glyphs.[0].X
                                let mutable maxGX = minGX
                                let mutable minGY = glyphs.[0].Y
                                let mutable maxGY = minGY
                                for i = 1 to glyphs.Length - 1 do
                                    let g = glyphs.[i]
                                    if g.X < minGX then minGX <- g.X
                                    if g.X > maxGX then maxGX <- g.X
                                    if g.Y < minGY then minGY <- g.Y
                                    if g.Y > maxGY then maxGY <- g.Y
                                let lx0 = ox + minGX + float fxMin * s
                                let lx1 = ox + maxGX + float fxMax * s
                                let ly0 = oy + minGY - float fyMax * s
                                let ly1 = oy + maxGY - float fyMin * s
                                let dx0 = m.M11 * lx0 + m.DX
                                let dx1 = m.M11 * lx1 + m.DX
                                let dy0 = m.M22 * ly0 + m.DY
                                let dy1 = m.M22 * ly1 + m.DY
                                if not (add (min dx0 dx1 - pad) (min dy0 dy1 - pad) (max dx0 dx1 + pad) (max dy0 dy1 + pad)) then
                                    ok <- false
                ok
        | Filtered (filters, inner) ->
            if inner.IsEmpty then true
            else
                match filterExpansion filters with
                | None -> false
                | Some fpad ->
                    let innerB = [| infinity; infinity; -infinity; -infinity |]
                    if not (inner |> List.forall (addBounds innerB m)) then false
                    elif innerB.[0] > innerB.[2] || innerB.[1] > innerB.[3] then true
                    else
                        let p = float fpad
                        small p && add (innerB.[0] - p) (innerB.[1] - p) (innerB.[2] + p) (innerB.[3] + p)
        | Blend (_, inner)
        | SaveRestore inner
        | AntiAlias (_, inner)
        | WithShape (_, inner) ->
            inner |> List.forall (addBounds bounds m)
        | Mask (maskCmds, inner) ->
            if maskCmds.IsEmpty || inner.IsEmpty then true
            else
                let mb = [| infinity; infinity; -infinity; -infinity |]
                let db = [| infinity; infinity; -infinity; -infinity |]
                let mOk = maskCmds |> List.forall (addBounds mb m)
                let dOk = inner |> List.forall (addBounds db m)
                if mOk && dOk then
                    if mb.[0] > mb.[2] || mb.[1] > mb.[3] || db.[0] > db.[2] || db.[1] > db.[3] then true
                    else
                        let ix0 = max mb.[0] db.[0]
                        let iy0 = max mb.[1] db.[1]
                        let ix1 = min mb.[2] db.[2]
                        let iy1 = min mb.[3] db.[3]
                        if ix0 >= ix1 || iy0 >= iy1 then true
                        else add ix0 iy0 ix1 iy1
                elif dOk then
                    if db.[0] > db.[2] || db.[1] > db.[3] then true
                    else add db.[0] db.[1] db.[2] db.[3]
                elif mOk then
                    if mb.[0] > mb.[2] || mb.[1] > mb.[3] then true
                    else add mb.[0] mb.[1] mb.[2] mb.[3]
                else false
        | BackdropFilter (clipPath, _, _, inner) ->
            let clipOk =
                match trySegsLocalBounds clipPath with
                | ValueNone -> false
                | ValueSome (struct (lx0, ly0, lx1, ly1)) ->
                    if lx0 > lx1 || ly0 > ly1 then true
                    else addLocalAabb lx0 ly0 lx1 ly1 1.0
            clipOk && (inner |> List.forall (addBounds bounds m))
        | DrawBorder (r, top, right, bottom, left, _, _, _, _) ->
            let x0, y0 = float r.Pos.X, float r.Pos.Y
            let x1, y1 = x0 + float r.Size.X, y0 + float r.Size.Y
            let maxBw = max (max (abs (float top.Width)) (abs (float right.Width))) (max (abs (float bottom.Width)) (abs (float left.Width)))
            addLocalAabb (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1) (maxBw + 2.0)
        | _ -> false

    let private tryLayerBounds (m: Matrix3x2) (w: int) (h: int) (extraPad: int) (cmds: Cmd list)
                               : struct (int * int * int * int) voption =
        if cmds.IsEmpty then ValueSome (struct (1, 1, 0, 0))
        else
            let bounds = [| infinity; infinity; -infinity; -infinity |]
            if cmds |> List.forall (addBounds bounds m) then
                if bounds.[0] > bounds.[2] || bounds.[1] > bounds.[3] then
                    ValueSome (struct (1, 1, 0, 0))
                else
                    let pad = float (max 0 extraPad) + 1.0
                    let bx0 = max 0 (int (floor (bounds.[0] - pad)))
                    let by0 = max 0 (int (floor (bounds.[1] - pad)))
                    let bx1 = min (w - 1) (int (ceil (bounds.[2] + pad)))
                    let by1 = min (h - 1) (int (ceil (bounds.[3] + pad)))
                    ValueSome (struct (bx0, by0, bx1, by1))
            else
                ValueNone

    // The part of a w x h clip layer that must be copied in and out.
    let private copyBounds (m: Matrix3x2) w h (cmds: Cmd list) =
        let bounds = [| infinity; infinity; -infinity; -infinity |]
        if not cmds.IsEmpty && cmds |> List.forall (addBounds bounds m) then
            let clamp (size: int) (v: float) = int (max 0.0 (min (float size) v))
            let left, top = clamp w (floor bounds.[0] - 1.0), clamp h (floor bounds.[1] - 1.0)
            let right, bottom = clamp w (ceil bounds.[2] + 1.0), clamp h (ceil bounds.[3] + 1.0)
            struct (left, top, right - left, bottom - top)
        else struct (0, 0, w, h)

    let private copyBlock (src: Framebuffer) sx sy (dst: Framebuffer) dx dy w h =
        for row = 0 to h - 1 do
            Framebuffer.blit src ((sy + row) * src.W + sx) dst ((dy + row) * dst.W + dx) w
#endif

#if !RBT && !FABLE_COMPILER
    [<Struct>]
    type private HoleMaskKey =
        { Left: int; Top: int; W: int; H: int
          AaSamples: int; FillRule: FillRule
          O0x: float; O0y: float; O1x: float; O1y: float
          I0x: float; I0y: float; I1x: float; I1y: float
          IR: float }

    type private HoleMaskEntry =
        { ClipSegs: PathSeg list
          Mask: byte[] }

    type private HoleMaskCacheState =
        { Map: Dictionary<HoleMaskKey, HoleMaskEntry>
          Order: Queue<HoleMaskKey>
          mutable TotalBytes: int }

    let private holeClipMaskCache =
        new System.Threading.ThreadLocal<HoleMaskCacheState>(fun () ->
            { Map = Dictionary<HoleMaskKey, HoleMaskEntry>(64)
              Order = Queue<HoleMaskKey>(64)
              TotalBytes = 0 })

    /// Recognizes outer-rect (5 segs) @ inner-rect (5 segs) or inner-rrect (10 segs)
    /// where inner sits strictly inside outer so maskBounds equals the outer rect bounds.
    let private tryExtractHoleClipBoundsAndKey (fb: Framebuffer) (aaSamples: int) (fillRule: FillRule)
                                               (segs: PathSeg list)
                                               : struct (int * int * int * int * HoleMaskKey * bool) voption =
        let inline computeOuterBounds ox0 oy0 ox1 oy1 =
            let minX = min ox0 ox1
            let maxX = max ox0 ox1
            let minY = min oy0 oy1
            let maxY = max oy0 oy1
            let left = int (max 0.0 minX)
            let top = int (max 0.0 minY)
            let right = int (ceil (min (float fb.W) maxX))
            let bottom = int (ceil (min (float fb.H) maxY))
            struct (left, top, right - left, bottom - top, minX, minY, maxX, maxY)
        match segs with
        // Plain rect hole (10 segs)
        | [ MoveTo o0; LineTo o1; LineTo o2; LineTo o3; Close
            MoveTo i0; LineTo i1; LineTo i2; LineTo i3; Close ]
            when o0.Y = o1.Y && o1.X = o2.X && o2.Y = o3.Y && o3.X = o0.X
                 && i0.Y = i1.Y && i1.X = i2.X && i2.Y = i3.Y && i3.X = i0.X ->
            let ox0, oy0, ox1, oy1 = float o0.X, float o0.Y, float o2.X, float o2.Y
            let ix0, iy0, ix1, iy1 = float i0.X, float i0.Y, float i2.X, float i2.Y
            let struct (left, top, w, h, oMinX, oMinY, oMaxX, oMaxY) = computeOuterBounds ox0 oy0 ox1 oy1
            if min ix0 ix1 >= oMinX && max ix0 ix1 <= oMaxX && min iy0 iy1 >= oMinY && max iy0 iy1 <= oMaxY then
                let inline isInt v = abs v < 1e7 && floor v = v
                let allInt =
                    isInt ox0 && isInt oy0 && isInt ox1 && isInt oy1
                    && isInt ix0 && isInt iy0 && isInt ix1 && isInt iy1
                // Integer-aligned rect holes are exactly translation-invariant: canonicalize to (0,0).
                let lx, ly = if allInt then 0, 0 else left, top
                let fl, ft = if allInt then float left, float top else 0.0, 0.0
                let key : HoleMaskKey = {
                    Left = lx; Top = ly; W = w; H = h; AaSamples = aaSamples; FillRule = fillRule
                    O0x = ox0 - fl; O0y = oy0 - ft; O1x = ox1 - fl; O1y = oy1 - ft
                    I0x = ix0 - fl; I0y = iy0 - ft; I1x = ix1 - fl; I1y = iy1 - ft
                    IR = 0.0 }
                ValueSome (struct (left, top, w, h, key, true))
            else
                ValueNone
        // Rounded rect hole (15 segs from roundedRectPath)
        | [ MoveTo o0; LineTo o1; LineTo o2; LineTo o3; Close
            MoveTo i0; LineTo i1; ArcTo (rx, ry, 0.0, false, true, iTr)
            LineTo iR; ArcTo (rx2, ry2, 0.0, false, true, i2)
            LineTo iB; ArcTo (rx3, ry3, 0.0, false, true, iBl)
            LineTo iL; ArcTo (rx4, ry4, 0.0, false, true, iEnd); Close ]
            when o0.Y = o1.Y && o1.X = o2.X && o2.Y = o3.Y && o3.X = o0.X
                 && rx = ry && rx >= 0.0<px>
                 && rx2 = rx && ry2 = rx && rx3 = rx && ry3 = rx && rx4 = rx && ry4 = rx ->
            let ox0, oy0, ox1, oy1 = float o0.X, float o0.Y, float o2.X, float o2.Y
            let ixMin = min (min (float i0.X) (float i1.X)) (min (min (float iTr.X) (float iR.X)) (min (min (float i2.X) (float iB.X)) (min (float iBl.X) (min (float iL.X) (float iEnd.X)))))
            let ixMax = max (max (float i0.X) (float i1.X)) (max (max (float iTr.X) (float iR.X)) (max (max (float i2.X) (float iB.X)) (max (float iBl.X) (max (float iL.X) (float iEnd.X)))))
            let iyMin = min (min (float i0.Y) (float i1.Y)) (min (min (float iTr.Y) (float iR.Y)) (min (min (float i2.Y) (float iB.Y)) (min (float iBl.Y) (min (float iL.Y) (float iEnd.Y)))))
            let iyMax = max (max (float i0.Y) (float i1.Y)) (max (max (float iTr.Y) (float iR.Y)) (max (max (float i2.Y) (float iB.Y)) (max (float iBl.Y) (max (float iL.Y) (float iEnd.Y)))))
            let fr = float rx
            let struct (left, top, w, h, oMinX, oMinY, oMaxX, oMaxY) = computeOuterBounds ox0 oy0 ox1 oy1
            if fr <= (ixMax - ixMin) * 0.5 + 1e-6 && fr <= (iyMax - iyMin) * 0.5 + 1e-6
               && ixMin >= oMinX + 1.0 && ixMax <= oMaxX - 1.0
               && iyMin >= oMinY + 1.0 && iyMax <= oMaxY - 1.0 then
                let inline isInt v = abs v < 1e7 && floor v = v
                let isCanonicalRounded =
                    isInt ox0 && isInt oy0 && isInt ox1 && isInt oy1
                    && isInt fr && isInt ixMin && isInt iyMin && isInt ixMax && isInt iyMax
                    && float i0.Y = iyMin && float i1.Y = iyMin
                    && float iTr.X = ixMax && float iR.X = ixMax
                    && float i2.Y = iyMax && float iB.Y = iyMax
                    && float iBl.X = ixMin && float iL.X = ixMin
                    && iEnd.X = i0.X && iEnd.Y = i0.Y
                    && float i0.X = ixMin + fr && float i1.X = ixMax - fr
                    && float iTr.Y = iyMin + fr && float iR.Y = iyMax - fr
                    && float i2.X = ixMax - fr && float iB.X = ixMin + fr
                    && float iBl.Y = iyMax - fr && float iL.Y = iyMin + fr
                if isCanonicalRounded then
                    let fl, ft = float left, float top
                    let key : HoleMaskKey = {
                        Left = 0; Top = 0; W = w; H = h; AaSamples = aaSamples; FillRule = fillRule
                        O0x = ox0 - fl; O0y = oy0 - ft; O1x = ox1 - fl; O1y = oy1 - ft
                        I0x = ixMin - fl; I0y = iyMin - ft; I1x = ixMax - fl; I1y = iyMax - ft
                        IR = fr }
                    ValueSome (struct (left, top, w, h, key, true))
                else
                    let key : HoleMaskKey = {
                        Left = left; Top = top; W = w; H = h; AaSamples = aaSamples; FillRule = fillRule
                        O0x = ox0; O0y = oy0; O1x = ox1; O1y = oy1
                        I0x = float i0.X; I0y = float i0.Y; I1x = float i2.X; I1y = float i2.Y
                        IR = fr }
                    ValueSome (struct (left, top, w, h, key, false))
            else
                ValueNone
        | _ -> ValueNone

    let private tryLookupHoleClipMask (key: HoleMaskKey) (isRectHole: bool) (clipSegs': PathSeg list) : byte[] voption =
        let state = holeClipMaskCache.Value
        match state.Map.TryGetValue key with
        | true, entry when entry.Mask.Length = key.W * key.H && (isRectHole || entry.ClipSegs = clipSegs') ->
            ValueSome entry.Mask
        | _ -> ValueNone

    let private storeHoleClipMask (key: HoleMaskKey) (clipSegs': PathSeg list) (mask: byte[]) =
        let area64 = int64 key.W * int64 key.H
        if area64 > 0L && area64 <= 524_288L && mask.Length = int area64 then
            let state = holeClipMaskCache.Value
            if not (state.Map.ContainsKey key) then
                let size = mask.Length
                while state.Order.Count > 0 && (state.Map.Count >= 64 || state.TotalBytes + size > 8 * 1024 * 1024) do
                    let oldKey = state.Order.Dequeue()
                    match state.Map.TryGetValue oldKey with
                    | true, oldEntry ->
                        state.TotalBytes <- state.TotalBytes - oldEntry.Mask.Length
                        state.Map.Remove oldKey |> ignore
                    | false, _ -> ()
                state.Map.[key] <- { ClipSegs = clipSegs'; Mask = mask }
                state.Order.Enqueue key
                state.TotalBytes <- state.TotalBytes + size
#endif

    let rec dispatchWithTransform (fb: Framebuffer) (m: Matrix3x2) (cmd: Cmd) =
        let isIdentity (m: Matrix3x2) =
            m.M11 = 1.0 && m.M12 = 0.0 && m.M21 = 0.0 && m.M22 = 1.0 && m.DX = 0.0 && m.DY = 0.0
        match cmd with
        | WithShape (_, cmds) -> cmds |> List.iter (dispatchWithTransform fb m)
        | Clear c -> clearFb fb c
        | Line (a, b, c, w) ->
            let a' = Matrix3x2.transformVec2 m a
            let b' = Matrix3x2.transformVec2 m b
            bresenham fb a' b' c w
        | FillRect (r, c) ->
            if isIdentity m then fillRect fb r c
            else
                let (p0, p1, p2, p3) = transformRect m r
                fillTri fb p0 p1 p2 c
                fillTri fb p0 p2 p3 c
        | StrokeRect (r, c, w) ->
            if isIdentity m then strokeRect fb r c w
            else
                let (p0, p1, p2, p3) = transformRect m r
                bresenham fb p0 p1 c w
                bresenham fb p1 p2 c w
                bresenham fb p2 p3 c w
                bresenham fb p3 p0 c w
        | FillCircle (center, radius, c) ->
            let cr = abs (float radius)
            if aabbIntersectsViewport fb m (float center.X - cr) (float center.Y - cr) (float center.X + cr) (float center.Y + cr) 1.0 then
                if isIdentity m then fillCircle fb center radius c
                else
                    let path = circleToPath center radius 32 |> List.map (transformPathSeg m)
                    let contours = flattenPath path
                    scanlineFill fb contours c EvenOdd
        | FillTri (a, b, c, col) ->
            fillTri fb (Matrix3x2.transformVec2 m a) (Matrix3x2.transformVec2 m b) (Matrix3x2.transformVec2 m c) col
        | FillPath (segs, paint, fillRule) ->
            if segsIntersectsViewport fb m segs 1.0 then
                let paint' = transformPaint m paint
                let segs' = if isIdentity m then segs else segs |> List.map (transformPathSeg m)
                match tryRectClip segs' with
                | Some (x, y, w, h) -> fillPaintRect fb x y w h paint'
                | None ->
                    let contours = flattenPath segs'
                    scanlineFillPaint fb contours paint' fillRule
        | StrokePath (segs, style) ->
            let style' = strokeStyleInDeviceSpace m style
            if segsIntersectsViewport fb m segs (strokePad style') then
#if !RBT && !FABLE_COMPILER
                if style'.DashArray.IsEmpty then
                    let fp, fpPooled = acquireFlatPathScratch ()
                    try
                        flattenTransformedStrokePathToFlat m segs fp
                        for c = 0 to fp.ContourCount - 1 do
                            fillExpandedStrokeXY fb fp.XY fp.Offsets.[c] fp.Offsets.[c + 1] fp.Closed.[c] style' 0
                    finally
                        releaseFlatPathScratch fp fpPooled
                else
#endif
                let contours = flattenTransformedStrokePath m segs
                let hasDash = not style'.DashArray.IsEmpty
                let dashFloats = if hasDash then style'.DashArray |> List.map float else []
                let dashOffset = float style'.DashOffset
                for contour, closed in contours do
                    let dashed = if hasDash then strokeDashes contour closed dashFloats dashOffset else [ (contour, closed) ]
                    for sub, subClosed in dashed do
                        fillExpandedStroke fb sub subClosed style' 0
        | FillRoundedRect (r, cr, c) ->
            if rectIntersectsViewport fb m r 1.0 then
                let isPureTranslate = m.M12 = 0.0 && m.M21 = 0.0 && m.M11 = 1.0 && m.M22 = 1.0
                if isPureTranslate then
                    fillRoundedRectFast fb (float r.Pos.X + m.DX) (float r.Pos.Y + m.DY) (float r.Size.X) (float r.Size.Y) (float cr) c
                else
                    let path = roundedRectPath r cr |> List.map (transformPathSeg m)
                    let contours = flattenPath path
                    scanlineFill fb contours c EvenOdd
        | StrokeRoundedRect (r, cr, style) ->
            let style' = strokeStyleInDeviceSpace m style
            if rectIntersectsViewport fb m r (strokePad style') then
#if !RBT && !FABLE_COMPILER
                let fp, fpPooled = acquireFlatPathScratch ()
                try
                    flattenTransformedStrokePathToFlat m (roundedRectPath r cr) fp
                    for c = 0 to fp.ContourCount - 1 do
                        fillExpandedStrokeXY fb fp.XY fp.Offsets.[c] fp.Offsets.[c + 1] fp.Closed.[c] style' 0
                finally
                    releaseFlatPathScratch fp fpPooled
#else
                let contours = flattenTransformedStrokePath m (roundedRectPath r cr)
                for contour, closed in contours do
                    fillExpandedStroke fb contour closed style' 0
#endif
        | FillRoundedRect4 (r, tl, tr, br, bl, c) ->
            if rectIntersectsViewport fb m r 1.0 then
                let isPureTranslate = m.M12 = 0.0 && m.M21 = 0.0 && m.M11 = 1.0 && m.M22 = 1.0
                if isPureTranslate then
                    fillRoundedRect4Fast fb (float r.Pos.X + m.DX) (float r.Pos.Y + m.DY) (float r.Size.X) (float r.Size.Y) (float tl) (float tr) (float br) (float bl) c
                else
                    let path = roundedRectPath4 r tl tr br bl |> List.map (transformPathSeg m)
                    let contours = flattenPath path
                    scanlineFill fb contours c EvenOdd
        | StrokeRoundedRect4 (r, tl, tr, br, bl, style) ->
            let style' = strokeStyleInDeviceSpace m style
            if rectIntersectsViewport fb m r (strokePad style') then
#if !RBT && !FABLE_COMPILER
                let fp, fpPooled = acquireFlatPathScratch ()
                try
                    flattenTransformedStrokePathToFlat m (roundedRectPath4 r tl tr br bl) fp
                    for c = 0 to fp.ContourCount - 1 do
                        fillExpandedStrokeXY fb fp.XY fp.Offsets.[c] fp.Offsets.[c + 1] fp.Closed.[c] style' 0
                finally
                    releaseFlatPathScratch fp fpPooled
#else
                let contours = flattenTransformedStrokePath m (roundedRectPath4 r tl tr br bl)
                for contour, closed in contours do
                    fillExpandedStroke fb contour closed style' 0
#endif
        | DrawImageReduced (src, srcRect, dstRect, smooth) ->
            if rectIntersectsViewport fb m dstRect 1.0 then
                if smooth then
#if !RBT && !FABLE_COMPILER
                    let filtered, filteredRect, outDst, outSmooth = getReducedImageCached src srcRect dstRect m
                    dispatchWithTransform fb m (DrawImage (filtered, filteredRect, outDst, outSmooth))
#else
                    let filtered, filteredRect = ImageReduction.prepare src srcRect dstRect m
                    dispatchWithTransform fb m (DrawImage (filtered, filteredRect, dstRect, smooth))
#endif
                else
                    dispatchWithTransform fb m (DrawImage (src, srcRect, dstRect, false))
        | DrawImage (src, srcRect, dstRect, smooth) ->
            let determinant = m.M11 * m.M22 - m.M12 * m.M21
            let dx, dy = float dstRect.Pos.X, float dstRect.Pos.Y
            let dw, dh = float dstRect.Size.X, float dstRect.Size.Y
            if abs determinant > 1e-12 && dw > 0.0 && dh > 0.0 && src.W > 0 && src.H > 0 then
                let p0 = Matrix3x2.transformVec2 m (vec2 dx dy)
                let p1 = Matrix3x2.transformVec2 m (vec2 (dx + dw) dy)
                let p2 = Matrix3x2.transformVec2 m (vec2 dx (dy + dh))
                let p3 = Matrix3x2.transformVec2 m (vec2 (dx + dw) (dy + dh))
                let x0 = max 0 (int (floor (float (min (min p0.X p1.X) (min p2.X p3.X)))))
                let y0 = max 0 (int (floor (float (min (min p0.Y p1.Y) (min p2.Y p3.Y)))))
                let x1 = min fb.W (int (ceil (float (max (max p0.X p1.X) (max p2.X p3.X)))))
                let y1 = min fb.H (int (ceil (float (max (max p0.Y p1.Y) (max p2.Y p3.Y)))))
                if x1 > x0 && y1 > y0 then
                    let inv = Matrix3x2.inverse m
                    // Coordinate buffers only pay off when shared by several rows.
                    // Test y1 > y0 first so the subtraction cannot overflow.
                    if y1 - y0 > 1 && inv.M12 = 0.0 && inv.M21 = 0.0 then
                        drawImageAxisAligned fb src inv srcRect dstRect smooth x0 y0 x1 y1
                    else
                        let sx, sy = float srcRect.Pos.X, float srcRect.Pos.Y
                        let sw, sh = float srcRect.Size.X, float srcRect.Size.Y
                        let spx = src.Pixels
                        let dpx = fb.Pixels
                        for y = y0 to y1 - 1 do
                            // Scalar transformVec2: avoid two records per pixel and
                            // keep the original operation order at texel boundaries.
                            let py = float y + 0.5
                            let rowX = inv.M21 * py
                            let rowY = inv.M22 * py
                            let row = y * fb.W
                            for x = x0 to x1 - 1 do
                                let px = float x + 0.5
                                let u = (inv.M11 * px + rowX + inv.DX - dx) / dw
                                let v = (inv.M12 * px + rowY + inv.DY - dy) / dh
                                if u >= 0.0 && u < 1.0 && v >= 0.0 && v < 1.0 then
                                    let sampleX, sampleY = sx + u * sw, sy + v * sh
                                    let pixel =
                                        if smooth then sampleBilinear src (sampleX - 0.5) (sampleY - 0.5)
                                        else
                                            let ix = clampIndex (src.W - 1) (int (floor sampleX))
                                            let iy = clampIndex (src.H - 1) (int (floor sampleY))
                                            spx.[iy * src.W + ix]
                                    let index = row + x
                                    dpx.[index] <- blendPx pixel dpx.[index]
        | BoxShadow _ -> drawShadow fb m None cmd
        | DrawBorder (r, top, right, bottom, left, tl, tr, br, bl) ->
            let maxBw = max (max (abs (float top.Width)) (abs (float right.Width))) (max (abs (float bottom.Width)) (abs (float left.Width)))
            if rectIntersectsViewport fb m r (maxBw + 2.0) then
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
                // CSS proportional clamping for corner radii
                let ftl = float tl
                let ftr = float tr
                let fbr = float br
                let fbl = float bl
                let sf = min 1.0 (min (w / (max 1e-10 (ftl + ftr))) (min (w / (max 1e-10 (fbl + fbr))) (min (h / (max 1e-10 (ftl + fbl))) (h / (max 1e-10 (ftr + fbr))))))
                let tl' = ftl * sf
                let tr' = ftr * sf
                let br' = fbr * sf
                let bl' = fbl * sf
                // Build outer rounded rect path
                let outerPath = roundedRectPath4 r (tl' * 1.0<px>) (tr' * 1.0<px>) (br' * 1.0<px>) (bl' * 1.0<px>) |> List.map (transformPathSeg m)
                let outerContours = flattenPath outerPath
                let outerMask = buildClipMask fb.W fb.H outerContours EvenOdd
                // Build inner rounded rect (shrunk by border widths)
                let innerTl = max 0.0 (tl' - max tw lw)
                let innerTr = max 0.0 (tr' - max tw rw)
                let innerBr = max 0.0 (br' - max bw rw)
                let innerBl = max 0.0 (bl' - max bw lw)
                let innerRect = rect (x0 + lw) (y0 + tw) (w - lw - rw) (h - tw - bw)
                let innerPath = roundedRectPath4 innerRect (innerTl * 1.0<px>) (innerTr * 1.0<px>) (innerBr * 1.0<px>) (innerBl * 1.0<px>) |> List.map (transformPathSeg m)
                let innerContours = flattenPath innerPath
                let innerMask = buildClipMask fb.W fb.H innerContours EvenOdd
                // Inner corner positions (where diagonals from outer corner to inner corner split sides)
                let ix0 = x0 + lw
                let iy0 = y0 + tw
                let ix1 = x1 - rw
                let iy1 = y1 - bw
                // For each pixel in the border region, determine which side owns it
                for py = max 0 (int y0) to min (fb.H - 1) (int (ceil y1) - 1) do
                    for px = max 0 (int x0) to min (fb.W - 1) (int (ceil x1) - 1) do
                        let i = py * fb.W + px
                        if outerMask.[i] > 0uy && innerMask.[i] = 0uy then
                            let fpx = float px + 0.5
                            let fpy = float py + 0.5
                            // Determine side using diagonal cross-product tests at corners
                            // TL corner: diagonal from (x0,y0) to (ix0,iy0)
                            let crossTL = lw * (fpy - y0) - tw * (fpx - x0)
                            // TR corner: diagonal from (x1,y0) to (ix1,iy0)
                            let crossTR = tw * (fpx - x1) + rw * (fpy - y0)
                            // BR corner: diagonal from (x1,y1) to (ix1,iy1)
                            let crossBR = rw * (fpy - y1) - bw * (fpx - x1)
                            // BL corner: diagonal from (x0,y1) to (ix0,iy1)
                            let crossBL = bw * (fpx - x0) + lw * (fpy - y1)
                            let side =
                                if crossTL <= 0.0 && crossTR >= 0.0 then top
                                elif crossTR <= 0.0 && crossBR >= 0.0 then right
                                elif crossBR <= 0.0 && crossBL >= 0.0 then bottom
                                elif crossBL <= 0.0 && crossTL >= 0.0 then left
                                // Fallback: closest edge
                                else
                                    let dTop = fpy - y0
                                    let dBot = y1 - fpy
                                    let dLft = fpx - x0
                                    let dRgt = x1 - fpx
                                    let minD = min dTop (min dBot (min dLft dRgt))
                                    if minD = dTop then top
                                    elif minD = dRgt then right
                                    elif minD = dBot then bottom
                                    else left
                            if side.Style <> NoBorder && side.Width > 0.0<px> then
                                let drawPixel =
                                    match side.Style with
                                    | BorderSolid -> true
                                    | BorderDashed ->
                                        // Periodic dash along edge
                                        let pos =
                                            if side = top || side = bottom then fpx - x0
                                            else fpy - y0
                                        let dashLen = float side.Width * 3.0
                                        let phase = pos % (dashLen * 2.0)
                                        phase < dashLen
                                    | BorderDotted ->
                                        let pos =
                                            if side = top || side = bottom then fpx - x0
                                            else fpy - y0
                                        let dotSpacing = float side.Width
                                        let phase = pos % (dotSpacing * 2.0)
                                        phase < dotSpacing
                                    | BorderDouble ->
                                        // Two lines with gap: outer 1/3, gap 1/3, inner 1/3
                                        let depth =
                                            if side = top then fpy - y0
                                            elif side = bottom then y1 - fpy
                                            elif side = left then fpx - x0
                                            else x1 - fpx
                                        let sw = float side.Width
                                        let third = sw / 3.0
                                        depth < third || depth > (sw - third)
                                    | NoBorder -> false
                                if drawPixel then
                                    let fpx = fb.Pixels
                                    fpx.[i] <- blendPx (Pixel.fromColorPremul side.Color) fpx.[i]
        | BackdropFilter (clipPath, fillRule, filters, cmds) ->
            if segsIntersectsViewport fb m clipPath 1.0 then
                match filterExpansion filters with
                | None ->
                    let clipPath' = clipPath |> List.map (transformPathSeg m)
                    let contours = flattenPath clipPath'
                    let mask = buildClipMask fb.W fb.H contours fillRule
                    filterBackdrop fb filters mask
                | Some pad ->
#if !RBT && !FABLE_COMPILER
                    let clipPath' = clipPath |> List.map (transformPathSeg m)
                    match tryRectBinaryBounds fb.W fb.H clipPath' with
                    | ValueSome (struct (rx0, ry0, rx1, ry1)) ->
                        if rx0 <= rx1 && ry0 <= ry1 then
                            filterBackdropRect fb filters pad rx0 ry0 rx1 ry1
                    | ValueNone ->
                        let fp, fpPooled = acquireFlatPathScratch ()
                        try
                            flattenTransformedPathToFlat m clipPath fp
                            if fp.ContourCount > 0 then
                                let mutable minX = System.Double.PositiveInfinity
                                let mutable minY = System.Double.PositiveInfinity
                                let mutable maxX = System.Double.NegativeInfinity
                                let mutable maxY = System.Double.NegativeInfinity
                                for c = 0 to fp.ContourCount - 1 do
                                    let pEnd = fp.Offsets.[c + 1]
                                    for pi = fp.Offsets.[c] to pEnd - 1 do
                                        let px = fp.XY.[pi * 2]
                                        let py = fp.XY.[pi * 2 + 1]
                                        if px < minX then minX <- px
                                        if py < minY then minY <- py
                                        if px > maxX then maxX <- px
                                        if py > maxY then maxY <- py
                                if maxY >= 0.0 && minY < float fb.H && maxX >= 0.0 && minX < float fb.W then
                                    let vx0 = if minX <= 0.0 then 0 else max 0 (int (floor minX))
                                    let vx1 = if maxX >= float (fb.W - 1) then fb.W - 1 else min (fb.W - 1) (int (ceil maxX))
                                    let vy0 = if minY <= 0.0 then 0 else max 0 (int minY)
                                    let vy1 = if maxY >= float (fb.H - 1) then fb.H - 1 else min (fb.H - 1) (int maxY)
                                    let maskW = vx1 - vx0 + 1
                                    let maskH = vy1 - vy0 + 1
                                    if maskW > 0 && maskH > 0 then
                                        let maskLen = maskW * maskH
                                        let mask = System.Buffers.ArrayPool<byte>.Shared.Rent(maskLen)
                                        try
                                            System.Array.Clear(mask, 0, maskLen)
                                            let mutable mx0 = fb.W
                                            let mutable my0 = fb.H
                                            let mutable mx1 = -1
                                            let mutable my1 = -1
                                            binarySpansXY fb.W fb.H fp.XY fp.Offsets fp.ContourCount fillRule (fun row left right ->
                                                let l = max vx0 left
                                                let r = min vx1 right
                                                if row >= vy0 && row <= vy1 && l <= r then
                                                    System.Span<byte>(mask, (row - vy0) * maskW + (l - vx0), r - l + 1).Fill(255uy)
                                                    if l < mx0 then mx0 <- l
                                                    if r > mx1 then mx1 <- r
                                                    if row < my0 then my0 <- row
                                                    if row > my1 then my1 <- row)
                                            if mx0 <= mx1 && my0 <= my1 then
                                                filterBackdropMasked fb filters pad mx0 my0 mx1 my1 vx0 vy0 maskW mask
                                        finally
                                            System.Buffers.ArrayPool<byte>.Shared.Return(mask)
                        finally
                            releaseFlatPathScratch fp fpPooled
#else
                    let clipPath' = clipPath |> List.map (transformPathSeg m)
                    let contours = flattenPath clipPath'
                    let mask = buildClipMask fb.W fb.H contours fillRule
                    filterBackdrop fb filters mask
#endif
            // Draw children on top unconditionally (children are not clipped by clipPath).
            cmds |> List.iter (dispatchWithTransform fb m)
        | DamagePatch (_, _, _, _, fallback) ->
            fallback.Value |> List.iter (dispatchWithTransform fb m)
        | Group3D (xform, opacity, cmds) ->
            // Render children to temp buffer, then inverse-project each parent pixel
            let tmp = getTempFb fb.W fb.H
            cmds |> List.iter (dispatchWithTransform tmp m)
            // Combine the current 2D transform with the 4x4
            let m4 = Matrix4x4.multiply (Matrix4x4.fromMatrix3x2 m) xform
            // For each pixel in parent, find source UV by inverse-projecting
            // We need to invert the 2D→2D mapping implied by the 4x4 (z=0 input plane)
            // The mapping is: x' = (M11*x+M21*y+M41)/(M14*x+M24*y+M44), y' = (M12*x+M22*y+M42)/(M14*x+M24*y+M44)
            // Given x',y' find x,y by solving the 2x2 rational system via Cramer's rule
            // Rearranging: x'*(M14*x+M24*y+M44) = M11*x+M21*y+M41
            //   => x*(M11 - x'*M14) + y*(M21 - x'*M24) = x'*M44 - M41
            //   => x*(M12 - y'*M14) + y*(M22 - y'*M24) = y'*M44 - M42
            for py = 0 to fb.H - 1 do
                for px = 0 to fb.W - 1 do
                    let x' = float px + 0.5
                    let y' = float py + 0.5
                    let a11 = m4.M11 - x' * m4.M14
                    let a12 = m4.M21 - x' * m4.M24
                    let b1  = x' * m4.M44 - m4.M41
                    let a21 = m4.M12 - y' * m4.M14
                    let a22 = m4.M22 - y' * m4.M24
                    let b2  = y' * m4.M44 - m4.M42
                    let det = a11 * a22 - a12 * a21
                    if abs det > 1e-10 then
                        let sx = (b1 * a22 - b2 * a12) / det
                        let sy = (a11 * b2 - a21 * b1) / det
                        let isx = int (floor sx)
                        let isy = int (floor sy)
                        if isx >= 0 && isx < fb.W && isy >= 0 && isy < fb.H then
                            let sc = tmp.Pixels.[isy * fb.W + isx]
                            if Pixel.a sc > 0uy then
                                let sc' = if opacity < 1.0 then applyOpacity sc opacity else sc
                                let fpx = fb.Pixels
                                let i = py * fb.W + px
                                fpx.[i] <- blendPx sc' fpx.[i]
            releaseTempFb tmp
        | PathBool (op, segsA, segsB, paint, fillRule) ->
            let paint' = transformPaint m paint
            let segsA' = segsA |> List.map (transformPathSeg m)
            let segsB' = segsB |> List.map (transformPathSeg m)
            let resultSegs = pathBoolOp op segsA' segsB'
            let contours = flattenPath resultSegs
            scanlineFillPaint fb contours paint' fillRule
        | Blit (src, dstPos, opacity) ->
            let dp = Matrix3x2.transformVec2 m dstPos
            let dx = int (float dp.X)
            let dy = int (float dp.Y)
            // Reject before negating the offsets (including Int32.MinValue).
            // Keep forward pixel order: the source and destination can overlap.
            if dx > -src.W && dx < fb.W && dy > -src.H && dy < fb.H then
                let sx = max 0 -dx
                let tx = max 0 dx
                let width = min (src.W - sx) (fb.W - tx)
                let sy = max 0 -dy
                let ty = max 0 dy
                let height = min (src.H - sy) (fb.H - ty)
                let spx = src.Pixels
                let fpx = fb.Pixels
                if opacity = 1.0 then
#if !RBT && !FABLE_COMPILER
                    if pixelsOverlap spx fpx then
                        for row = 0 to height - 1 do
                            let s = (row + sy) * src.W + sx
                            let d = (row + ty) * fb.W + tx
                            blendRowForward (spx.Slice(s, width)) (fpx.Slice(d, width))
                    else
                        for row = 0 to height - 1 do
                            let s = (row + sy) * src.W + sx
                            let d = (row + ty) * fb.W + tx
                            blendRow (spx.Slice(s, width)) (fpx.Slice(d, width))
#else
                    for row = 0 to height - 1 do
                        let s = (row + sy) * src.W + sx
                        let d = (row + ty) * fb.W + tx
                        for x = 0 to width - 1 do
                            let p = spx.[s + x]
                            if Pixel.a p <> 0uy then
                                fpx.[d + x] <- blendPx p fpx.[d + x]
#endif
                else
                    for row = 0 to height - 1 do
                        let s = (row + sy) * src.W + sx
                        let d = (row + ty) * fb.W + tx
                        for x = 0 to width - 1 do
                            let p = spx.[s + x]
                            if Pixel.a p <> 0uy then
                                fpx.[d + x] <- blendPx (applyOpacity p opacity) fpx.[d + x]
        | BlitExternalTexture _ ->
            // EGLImage/dmabuf textures live in GPU memory; the software backend has
            // no GL context to sample them. Skipped (e.g. headless PNG screenshots of
            // GPU-buffer surfaces are blank — the GPU streaming path renders them).
            ()
        | BlitTexture _ ->
            // Persistent GL texture; no GL context here. The compositor emits a
            // plain Blit instead for the software path, so this is normally unreached.
            ()
        | Group (xform, opacity, cmds) ->
            let combined = Matrix3x2.multiply xform m
            if opacity >= 1.0 then
                cmds |> List.iter (dispatchWithTransform fb combined)
            else
#if !RBT && !FABLE_COMPILER
                let bx0, by0, bx1, by1, empty =
                    match tryLayerBounds combined fb.W fb.H 0 cmds with
                    | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                    | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
                if not empty then
                    let tmp = rentFb false fb.W fb.H
                    clearSubRect tmp bx0 by0 bx1 by1
                    cmds |> List.iter (dispatchWithTransform tmp combined)
                    let tpx = tmp.Pixels
                    let fpx = fb.Pixels
                    for y = by0 to by1 do
                        let row = y * fb.W
                        for x = bx0 to bx1 do
                            let i = row + x
                            let raw = tpx.[i]
                            if raw >>> 24 <> 0u then
                                let sc = applyOpacity raw opacity
                                if sc >>> 24 <> 0u then
                                    fpx.[i] <- blendPx sc fpx.[i]
                    releaseTempFb tmp
#else
                let tmp = getTempFb fb.W fb.H
                cmds |> List.iter (dispatchWithTransform tmp combined)
                let tpx = tmp.Pixels
                let fpx = fb.Pixels
                for i = 0 to tmp.Px.Length - 1 do
                    let raw = tpx.[i]
                    if raw >>> 24 <> 0u then
                        let sc = applyOpacity raw opacity
                        if sc >>> 24 <> 0u then
                            fpx.[i] <- blendPx sc fpx.[i]
                releaseTempFb tmp
#endif
        | TransparencyGroup (isolated, knockout, opacity, mode, mask, cmds) ->
            dispatchTransparencyGroup fb m 0 None isolated knockout opacity mode mask cmds
        | ColorManagedGroup (conversion, isolated, knockout, opacity, mode, mask, cmds) ->
            dispatchTransparencyGroup fb m 0 (Some conversion) isolated knockout opacity mode mask cmds
        | ColorManagedGroup4 _ -> dispatchComponentGroup fb m 0 cmd
        | Components4 _ -> invalidOp "Components4 requires a component-managed group"
        | Clip (clipSegs, fillRule, cmds) ->
            let clipSegs' = if isIdentity m then clipSegs else clipSegs |> List.map (transformPathSeg m)
            match tryRectClip clipSegs' with
            | Some (cx, cy, cw, ch) ->
                // Fast path: axis-aligned rect clip — no mask needed
                let cx' = max 0 cx
                let cy' = max 0 cy
                let cw' = max 0 (min fb.W (cx + cw) - cx')
                let ch' = max 0 (min fb.H (cy + ch) - cy')
                if cw' > 0 && ch' > 0 then
                    let tmp = copyRegion fb cx' cy' cw' ch'
                    let m' = { m with DX = m.DX - float cx'; DY = m.DY - float cy' }
                    cmds |> List.iter (dispatchWithTransform tmp m')
                    restoreRegion fb cx' cy' tmp
            | None ->
                if segsIntersectsViewport fb m clipSegs 1.0 then
                    let contours = flattenPath clipSegs'
                    let tmp = copyRegion fb 0 0 fb.W fb.H
                    cmds |> List.iter (dispatchWithTransform tmp m)
                    binarySpans fb.W fb.H contours fillRule (fun row left right ->
                        let start = row * fb.W + left
                        Framebuffer.blit tmp start fb start (right - left + 1))
                    releaseTempFb tmp
        | Filtered (filters, cmds) ->
#if !RBT && !FABLE_COMPILER
            match filterExpansion filters with
            | None ->
                let tmp = getTempFb fb.W fb.H
                cmds |> List.iter (dispatchWithTransform tmp m)
                compositeFilteredLayer fb filters tmp
                releaseTempFb tmp
            | Some fpad ->
                let bx0, by0, bx1, by1, empty =
                    match tryLayerBounds m fb.W fb.H fpad cmds with
                    | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                    | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
                if not empty then
                    let tmp = rentFb false fb.W fb.H
                    clearSubRect tmp bx0 by0 bx1 by1
                    cmds |> List.iter (dispatchWithTransform tmp m)
                    compositeFilteredLayerIn fb filters tmp bx0 by0 bx1 by1
                    releaseTempFb tmp
#else
            let tmp = getTempFb fb.W fb.H
            cmds |> List.iter (dispatchWithTransform tmp m)
            compositeFilteredLayer fb filters tmp
            releaseTempFb tmp
#endif
        | Mask (maskCmds, cmds) ->
#if !RBT && !FABLE_COMPILER
            let cBounds = tryLayerBounds m fb.W fb.H 0 cmds
            let mBounds = tryLayerBounds m fb.W fb.H 0 maskCmds
            let skip =
                match cBounds, mBounds with
                | ValueSome (struct (cx0, cy0, cx1, cy1)), _ when cx1 < cx0 || cy1 < cy0 -> true
                | _, ValueSome (struct (mx0, my0, mx1, my1)) when mx1 < mx0 || my1 < my0 -> true
                | ValueSome (struct (cx0, cy0, cx1, cy1)), ValueSome (struct (mx0, my0, mx1, my1)) ->
                    max cx0 mx0 > min cx1 mx1 || max cy0 my0 > min cy1 my1
                | _ -> false
            if not skip then
                let cx0, cy0, cx1, cy1 =
                    match cBounds with
                    | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1
                    | ValueNone -> 0, 0, fb.W - 1, fb.H - 1
                let mx0, my0, mx1, my1 =
                    match mBounds with
                    | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1
                    | ValueNone -> 0, 0, fb.W - 1, fb.H - 1
                let ix0, iy0, ix1, iy1 = max cx0 mx0, max cy0 my0, min cx1 mx1, min cy1 my1
                let maskFb = rentFb false fb.W fb.H
                clearSubRect maskFb mx0 my0 mx1 my1
                maskCmds |> List.iter (dispatchWithTransform maskFb m)
                let tmp = rentFb false fb.W fb.H
                clearSubRect tmp cx0 cy0 cx1 cy1
                cmds |> List.iter (dispatchWithTransform tmp m)
                let tpx = tmp.Pixels
                let mpx = maskFb.Pixels
                let fpx = fb.Pixels
                for y = iy0 to iy1 do
                    let row = y * fb.W
                    for x = ix0 to ix1 do
                        let i = row + x
                        let sc = tpx.[i]
                        if sc >>> 24 <> 0u then
                            let ma = Pixel.a mpx.[i]
                            if ma = 255uy then
                                fpx.[i] <- blendPx sc fpx.[i]
                            elif ma > 0uy then
                                let sc' = applyOpacity sc (float ma / 255.0)
                                if sc' >>> 24 <> 0u then
                                    fpx.[i] <- blendPx sc' fpx.[i]
                releaseTempFb tmp
                releaseTempFb maskFb
#else
            let maskFb = getTempFb fb.W fb.H
            maskCmds |> List.iter (dispatchWithTransform maskFb m)
            let tmp = getTempFb fb.W fb.H
            cmds |> List.iter (dispatchWithTransform tmp m)
            let tpx = tmp.Pixels
            let mpx = maskFb.Pixels
            let fpx = fb.Pixels
            for i = 0 to fb.Px.Length - 1 do
                let sc = tpx.[i]
                if sc >>> 24 <> 0u then
                    let ma = Pixel.a mpx.[i]
                    if ma = 255uy then
                        fpx.[i] <- blendPx sc fpx.[i]
                    elif ma > 0uy then
                        let sc' = applyOpacity sc (float ma / 255.0)
                        if sc' >>> 24 <> 0u then
                            fpx.[i] <- blendPx sc' fpx.[i]
            releaseTempFb tmp
            releaseTempFb maskFb
#endif
        | StrokeToFill (segs, style, paint, fillRule) ->
            let style' = strokeStyleInDeviceSpace m style
            if segsIntersectsViewport fb m segs (strokePad style') then
                let paint' = transformPaint m paint
                let contours = flattenTransformedStrokePath m segs
                let hasDash = not style'.DashArray.IsEmpty
                let dashFloats = if hasDash then style'.DashArray |> List.map float else []
                let dashOffset = float style'.DashOffset
                let allXY = ResizeArray<float>()
                let allOffs = ResizeArray<int>()
                allOffs.Add 0
                for contour, closed in contours do
                    let dashed = if hasDash then strokeDashes contour closed dashFloats dashOffset else [ (contour, closed) ]
                    for sub, subClosed in dashed do
                        if buildStrokeOutlineXY sub subClosed style' allXY > 0 then
                            allOffs.Add(allXY.Count / 2)
                if allOffs.Count > 1 then
                    scanlineFillPaintXY fb (allXY.ToArray()) (allOffs.ToArray()) (allOffs.Count - 1) paint' fillRule
        | SaveRestore cmds ->
#if !RBT && !FABLE_COMPILER
            let bx0, by0, bx1, by1, empty =
                match tryLayerBounds m fb.W fb.H 0 cmds with
                | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
            if not empty then
                let tmp = rentFb false fb.W fb.H
                clearSubRect tmp bx0 by0 bx1 by1
                cmds |> List.iter (dispatchWithTransform tmp m)
                let cw = bx1 - bx0 + 1
                if cw = fb.W && by0 = 0 && by1 = fb.H - 1 then
                    blendRow tmp.Px.Span fb.Px.Span
                else
                    let tpx = tmp.Pixels
                    let fpx = fb.Pixels
                    let w = fb.W
                    for y = by0 to by1 do
                        let start = y * w + bx0
                        blendRow (tpx.Slice(start, cw)) (fpx.Slice(start, cw))
                releaseTempFb tmp
#else
            let tmp = getTempFb fb.W fb.H
            cmds |> List.iter (dispatchWithTransform tmp m)
            let tpx = tmp.Pixels
            let fpx = fb.Pixels
            for i = 0 to fb.Px.Length - 1 do
                let sc = tpx.[i]
                if sc >>> 24 <> 0u then
                    fpx.[i] <- blendPx sc fpx.[i]
            releaseTempFb tmp
#endif
        | Blend (mode, cmds) ->
#if !RBT && !FABLE_COMPILER
            let bx0, by0, bx1, by1, empty =
                match tryLayerBounds m fb.W fb.H 0 cmds with
                | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
            if not empty then
                let tmp = rentFb false fb.W fb.H
                clearSubRect tmp bx0 by0 bx1 by1
                cmds |> List.iter (dispatchWithTransform tmp m)
                let tpx = tmp.Pixels
                let fpx = fb.Pixels
                for y = by0 to by1 do
                    let row = y * fb.W
                    for x = bx0 to bx1 do
                        let i = row + x
                        let sc = tpx.[i]
                        if Pixel.a sc > 0uy then
                            fpx.[i] <- blendWithMode mode sc fpx.[i]
                releaseTempFb tmp
#else
            let tmp = getTempFb fb.W fb.H
            cmds |> List.iter (dispatchWithTransform tmp m)
            let tpx = tmp.Pixels
            let fpx = fb.Pixels
            for i = 0 to fb.Px.Length - 1 do
                let sc = tpx.[i]
                if Pixel.a sc > 0uy then
                    fpx.[i] <- blendWithMode mode sc fpx.[i]
            releaseTempFb tmp
#endif
        | AntiAlias (samples, cmds) ->
#if !RBT && !FABLE_COMPILER
            let bx0, by0, bx1, by1, empty =
                match tryLayerBounds m fb.W fb.H 0 cmds with
                | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
            if not empty then
                let tmp = rentFb false fb.W fb.H
                clearSubRect tmp bx0 by0 bx1 by1
                cmds |> List.iter (dispatchWithTransformAA tmp m samples)
                let cw = bx1 - bx0 + 1
                if cw = fb.W && by0 = 0 && by1 = fb.H - 1 then
                    blendRow tmp.Px.Span fb.Px.Span
                else
                    let tpx = tmp.Pixels
                    let fpx = fb.Pixels
                    let w = fb.W
                    for y = by0 to by1 do
                        let start = y * w + bx0
                        blendRow (tpx.Slice(start, cw)) (fpx.Slice(start, cw))
                releaseTempFb tmp
#else
            let tmp = getTempFb fb.W fb.H
            cmds |> List.iter (dispatchWithTransformAA tmp m samples)
            let tpx = tmp.Pixels
            let fpx = fb.Pixels
            for i = 0 to fb.Px.Length - 1 do
                let sc = tpx.[i]
                if sc >>> 24 <> 0u then
                    fpx.[i] <- blendPx sc fpx.[i]
            releaseTempFb tmp
#endif
        | DrawGlyphs (origin, runs, paint) -> drawGlyphs fb m 0 origin runs paint
#if RBT
        | ShaderFill (r, shader) -> shaderFill fb m r shader
#else
        | RetainedGlesLayer (bounds, layer) ->
            layer.SoftwareFallback bounds |> List.iter (dispatchWithTransform fb m)
        | ShaderFill _ -> ()
#endif

    and dispatchWithTransformAA (fb: Framebuffer) (m: Matrix3x2) (aaSamples: int) (cmd: Cmd) =
        if aaSamples <= 0 then
            dispatchWithTransform fb m cmd
        else
            let isIdentity (m: Matrix3x2) =
                m.M11 = 1.0 && m.M12 = 0.0 && m.M21 = 0.0 && m.M22 = 1.0 && m.DX = 0.0 && m.DY = 0.0
            match cmd with
            | WithShape (_, cmds) -> cmds |> List.iter (dispatchWithTransformAA fb m aaSamples)
            | FillRect (r, c) ->
                // Axis-aligned rects don't need AA — use fast path directly
                if isIdentity m then fillRect fb r c
                else
                    let isPureTranslate = m.M12 = 0.0 && m.M21 = 0.0 && m.M11 = 1.0 && m.M22 = 1.0
                    if isPureTranslate then
                        let r' = { Pos = vec2 (float r.Pos.X + m.DX) (float r.Pos.Y + m.DY); Size = r.Size }
                        fillRect fb r' c
                    else
                        let (p0, p1, p2, p3) = transformRect m r
                        fillTri fb p0 p1 p2 c
                        fillTri fb p0 p2 p3 c
            | FillPath (segs, paint, fillRule) ->
                if segsIntersectsViewport fb m segs 1.0 then
                    let paint' = transformPaint m paint
                    // Only the shapes tryRectClip accepts need a transformed list.
                    let rectClip =
                        match segs with
                        | [MoveTo _; LineTo _; LineTo _; LineTo _]
                        | [MoveTo _; LineTo _; LineTo _; LineTo _; Close] ->
                            segs |> List.map (transformPathSeg m) |> tryRectClip
                        | _ -> None
                    match rectClip with
                    | Some (x, y, w, h) -> fillPaintRect fb x y w h paint'
                    | None ->
#if !RBT && !FABLE_COMPILER
                        let fp, fpPooled = acquireFlatPathScratch ()
                        try
                            flattenTransformedPathToFlat m segs fp
                            if fp.ContourCount > 0 then
                                scanlineFillPaintAAXY fb fp.XY fp.Offsets fp.ContourCount paint' aaSamples fillRule
                        finally
                            releaseFlatPathScratch fp fpPooled
#else
                        let contours = flattenTransformedPath m segs
                        scanlineFillPaintAA fb contours paint' aaSamples fillRule
#endif
            | FillCircle (center, radius, c) ->
                let cr = abs (float radius)
                if aabbIntersectsViewport fb m (float center.X - cr) (float center.Y - cr) (float center.X + cr) (float center.Y + cr) 1.0 then
                    let path = circleToPath center radius 64 |> List.map (transformPathSeg m)
                    let contours = flattenPath path
                    scanlineFillAA fb contours c aaSamples EvenOdd
            | StrokePath (segs, style) ->
                let style' = strokeStyleInDeviceSpace m style
                if segsIntersectsViewport fb m segs (strokePad style') then
#if !RBT && !FABLE_COMPILER
                    if style'.DashArray.IsEmpty then
                        let fp, fpPooled = acquireFlatPathScratch ()
                        try
                            flattenTransformedStrokePathToFlat m segs fp
                            for c = 0 to fp.ContourCount - 1 do
                                fillExpandedStrokeXY fb fp.XY fp.Offsets.[c] fp.Offsets.[c + 1] fp.Closed.[c] style' aaSamples
                        finally
                            releaseFlatPathScratch fp fpPooled
                    else
#endif
                    let contours = flattenTransformedStrokePath m segs
                    let hasDash = not style'.DashArray.IsEmpty
                    let dashFloats = if hasDash then style'.DashArray |> List.map float else []
                    let dashOffset = float style'.DashOffset
                    for contour, closed in contours do
                        let dashed = if hasDash then strokeDashes contour closed dashFloats dashOffset else [ (contour, closed) ]
                        for sub, subClosed in dashed do
                            fillExpandedStroke fb sub subClosed style' aaSamples
            | FillRoundedRect (r, cr, c) ->
                if rectIntersectsViewport fb m r 1.0 then
                    let isPureTranslate = m.M12 = 0.0 && m.M21 = 0.0 && m.M11 = 1.0 && m.M22 = 1.0
                    if isPureTranslate then
                        fillRoundedRectFast fb (float r.Pos.X + m.DX) (float r.Pos.Y + m.DY) (float r.Size.X) (float r.Size.Y) (float cr) c
                    else
                        let path = roundedRectPath r cr |> List.map (transformPathSeg m)
                        let contours = flattenPath path
                        scanlineFillAA fb contours c aaSamples EvenOdd
            | StrokeRoundedRect (r, cr, style) ->
                let style' = strokeStyleInDeviceSpace m style
                if rectIntersectsViewport fb m r (strokePad style') then
#if !RBT && !FABLE_COMPILER
                    let fp, fpPooled = acquireFlatPathScratch ()
                    try
                        flattenTransformedStrokePathToFlat m (roundedRectPath r cr) fp
                        for c = 0 to fp.ContourCount - 1 do
                            fillExpandedStrokeXY fb fp.XY fp.Offsets.[c] fp.Offsets.[c + 1] fp.Closed.[c] style' aaSamples
                    finally
                        releaseFlatPathScratch fp fpPooled
#else
                    let contours = flattenTransformedStrokePath m (roundedRectPath r cr)
                    for contour, closed in contours do
                        fillExpandedStroke fb contour closed style' aaSamples
#endif
            | FillRoundedRect4 (r, tl, tr, br, bl, c) ->
                if rectIntersectsViewport fb m r 1.0 then
                    let isPureTranslate = m.M12 = 0.0 && m.M21 = 0.0 && m.M11 = 1.0 && m.M22 = 1.0
                    if isPureTranslate then
                        fillRoundedRect4Fast fb (float r.Pos.X + m.DX) (float r.Pos.Y + m.DY) (float r.Size.X) (float r.Size.Y) (float tl) (float tr) (float br) (float bl) c
                    else
                        let path = roundedRectPath4 r tl tr br bl |> List.map (transformPathSeg m)
                        let contours = flattenPath path
                        scanlineFillAA fb contours c aaSamples EvenOdd
            | StrokeRoundedRect4 (r, tl, tr, br, bl, style) ->
                let style' = strokeStyleInDeviceSpace m style
                if rectIntersectsViewport fb m r (strokePad style') then
#if !RBT && !FABLE_COMPILER
                    let fp, fpPooled = acquireFlatPathScratch ()
                    try
                        flattenTransformedStrokePathToFlat m (roundedRectPath4 r tl tr br bl) fp
                        for c = 0 to fp.ContourCount - 1 do
                            fillExpandedStrokeXY fb fp.XY fp.Offsets.[c] fp.Offsets.[c + 1] fp.Closed.[c] style' aaSamples
                    finally
                        releaseFlatPathScratch fp fpPooled
#else
                    let contours = flattenTransformedStrokePath m (roundedRectPath4 r tl tr br bl)
                    for contour, closed in contours do
                        fillExpandedStroke fb contour closed style' aaSamples
#endif
            | Clip (clipSegs, fillRule, cmds) ->
                let clipSegs' = if isIdentity m then clipSegs else clipSegs |> List.map (transformPathSeg m)
                match tryRectClip clipSegs' with
                | Some (cx, cy, cw, ch) ->
                    // Fast path: axis-aligned rect clip — no mask needed
                    let cx' = max 0 cx
                    let cy' = max 0 cy
                    let cw' = max 0 (min fb.W (cx + cw) - cx')
                    let ch' = max 0 (min fb.H (cy + ch) - cy')
                    if cw' > 0 && ch' > 0 then
                        let m' = { m with DX = m.DX - float cx'; DY = m.DY - float cy' }
#if !RBT && !FABLE_COMPILER
                        // Full-width rows are contiguous and can be the target themselves.
                        let rows : Framebuffer =
                            if cw' = fb.W then { W = cw'; H = ch'; Px = fb.Px.Slice(cy' * cw', cw' * ch') } else fb
                        let fused =
                            match cmds with
                            | [ Clip (innerPath, innerRule, innerCmds) ] ->
                                let innerSegs' = if isIdentity m' then innerPath else innerPath |> List.map (transformPathSeg m')
                                match tryRectClip innerSegs', innerCmds with
                                | None, [ BoxShadow _ ] -> false
                                | Some (ix, iy, iw, ih), _ ->
                                    let ix' = max 0 ix
                                    let iy' = max 0 iy
                                    let iw' = max 0 (min cw' (ix + iw) - ix')
                                    let ih' = max 0 (min ch' (iy + ih) - iy')
                                    if iw' > 0 && ih' > 0 then
                                        let m'' = { m' with DX = m'.DX - float ix'; DY = m'.DY - float iy' }
                                        let ox, oy = cx' + ix', cy' + iy'
                                        if iw' = fb.W && innerCmds |> List.forall (drawsInPlace { W = iw'; H = ih'; Px = fb.Px.Slice(oy * iw', iw' * ih') }) then
                                            innerCmds |> List.iter (dispatchWithTransformAA { W = iw'; H = ih'; Px = fb.Px.Slice(oy * iw', iw' * ih') } m'' aaSamples)
                                        else
                                            let struct (left, top, w, h) = copyBounds m'' iw' ih' innerCmds
                                            if w > 0 && h > 0 then
                                                let tmp = rentFb false iw' ih'
                                                copyBlock fb (ox + left) (oy + top) tmp left top w h
                                                innerCmds |> List.iter (dispatchWithTransformAA tmp m'' aaSamples)
                                                copyBlock tmp left top fb (ox + left) (oy + top) w h
                                                releaseTempFb tmp
                                    true
                                | None, _ ->
                                    let clipTarget = { W = cw'; H = ch'; Px = System.Memory<uint32>.Empty }
                                    if segsIntersectsViewport clipTarget m' innerPath 1.0 then
                                        let fp, fpPooled = acquireFlatPathScratch ()
                                        try
                                            flattenTransformedPathToFlat m' innerPath fp
                                            if fp.ContourCount > 0 then
                                                let struct (left, top, w, h) = maskBoundsXY clipTarget fp.XY fp.Offsets fp.ContourCount
                                                if w > 0 && h > 0 then
                                                    let m'' = { m' with DX = m'.DX - float left; DY = m'.DY - float top }
                                                    let struct (cbL, cbT, cbW, cbH) = copyBounds m'' w h innerCmds
                                                    if cbW > 0 && cbH > 0 then
                                                        let tmp = rentFb false w h
                                                        copyBlock fb (cx' + left + cbL) (cy' + top + cbT) tmp cbL cbT cbW cbH
                                                        innerCmds |> List.iter (dispatchWithTransformAA tmp m'' aaSamples)
                                                        let mutable maskRow = maskRowScratch.Value
                                                        if maskRow.Length < w then
                                                            maskRow <- Array.zeroCreate<byte> w
                                                            maskRowScratch.Value <- maskRow
                                                        maskRunsXYIn left top w h (top + cbT) (top + cbT + cbH - 1) fp.XY fp.Offsets fp.ContourCount aaSamples innerRule maskRow 0 (fun row nextRow dirtyStart dirtyEnd ->
                                                            if dirtyEnd >= dirtyStart then
                                                                let yLo = max row (top + cbT)
                                                                let yHi = min (nextRow - 1) (top + cbT + cbH - 1)
                                                                let xLo = max dirtyStart cbL
                                                                let xHi = min dirtyEnd (cbL + cbW - 1)
                                                                if yHi >= yLo && xHi >= xLo then
                                                                    let tpx = tmp.Pixels
                                                                    let fpx = fb.Pixels
                                                                    let runLen = xHi - xLo + 1
                                                                    let mSlice = System.ReadOnlySpan<byte>(maskRow, xLo, runLen)
                                                                    for y = yLo to yHi do
                                                                        let fStart = (cy' + y) * fb.W + cx' + left + xLo
                                                                        let tStart = (y - top) * w + xLo
                                                                        coveredBlendRow (tpx.Slice(tStart, runLen)) (fpx.Slice(fStart, runLen)) mSlice
                                                        )
                                                        releaseTempFb tmp
                                        finally
                                            releaseFlatPathScratch fp fpPooled
                                    true
                            | _ -> false
                        if fused then ()
                        elif cw' = fb.W && cmds |> List.forall (drawsInPlace rows) then
                            cmds |> List.iter (dispatchWithTransformAA rows m' aaSamples)
                        elif cx' = 0 && cw' < fb.W then
                            let leftRows : Framebuffer = { W = fb.W; H = ch'; Px = fb.Px.Slice(cy' * fb.W, fb.W * ch') }
                            let mRows = { m with DY = m.DY - float cy' }
                            let b = [| infinity; infinity; -infinity; -infinity |]
                            let fitsLeft =
                                cmds |> List.forall (addBounds b mRows)
                                && (b.[0] > b.[2] || b.[2] + 1.0 < float cw')
                                && maxBlurPadCmds cmds = 0
                                && cmds |> List.forall (drawsInPlace leftRows)
                            if fitsLeft then
                                cmds |> List.iter (dispatchWithTransformAA leftRows mRows aaSamples)
                            else
                                let struct (left, top, w, h) = copyBounds m' cw' ch' cmds
                                if w > 0 && h > 0 then
                                    let tmp = rentFb false cw' ch'
                                    copyBlock fb (cx' + left) (cy' + top) tmp left top w h
                                    cmds |> List.iter (dispatchWithTransformAA tmp m' aaSamples)
                                    copyBlock tmp left top fb (cx' + left) (cy' + top) w h
                                    releaseTempFb tmp
                        else
                            let inline isExactIntTranslate (x: Matrix3x2) =
                                x.M11 = 1.0 && x.M12 = 0.0 && x.M21 = 0.0 && x.M22 = 1.0
                                && abs x.DX < 1e7 && abs x.DY < 1e7
                                && floor x.DX = x.DX && floor x.DY = x.DY
                            let clipX0, clipY0 = float cx', float cy'
                            let clipX1, clipY1 = float (cx' + cw'), float (cy' + ch')
                            let rec isNoOpShiftInvariant (cm: Matrix3x2) (cmd: Cmd) =
                                match cmd with
                                | Group (gm, op, inner) ->
                                    op >= 1.0 && isExactIntTranslate gm && inner |> List.forall (isNoOpShiftInvariant (Matrix3x2.multiply gm cm))
                                | FillRect _ | FillRoundedRect _ | FillRoundedRect4 _ ->
                                    if not (isExactIntTranslate cm) then false
                                    else
                                        let b = [| infinity; infinity; -infinity; -infinity |]
                                        addBounds b cm cmd && (b.[0] > b.[2] || (b.[0] >= clipX0 && b.[1] >= clipY0 && b.[2] < clipX1 && b.[3] < clipY1))
                                | DrawGlyphs (_, _, Solid _) ->
                                    let b = [| infinity; infinity; -infinity; -infinity |]
                                    addBounds b cm cmd && (b.[0] > b.[2] || (b.[0] >= clipX0 && b.[1] >= clipY0 && b.[2] < clipX1 && b.[3] < clipY1))
                                | DrawImage (src, _, _, _) ->
                                    if pixelsOverlap src.Pixels fb.Pixels then false
                                    else
                                        let b = [| infinity; infinity; -infinity; -infinity |]
                                        addBounds b cm cmd && (b.[0] > b.[2] || (b.[0] >= clipX0 && b.[1] >= clipY0 && b.[2] < clipX1 && b.[3] < clipY1))
                                | _ -> false
                            if cx' > 0 && cw' < fb.W && isExactIntTranslate m && cmds |> List.forall (isNoOpShiftInvariant m) then
                                cmds |> List.iter (dispatchWithTransformAA fb m aaSamples)
                            else
                                // The layer keeps the clip's size and origin, so coordinates round
                                // as before; pixels outside the copied block stay undefined.
                                let struct (left, top, w, h) = copyBounds m' cw' ch' cmds
                                if w > 0 && h > 0 then
                                    let tmp = rentFb false cw' ch'
                                    copyBlock fb (cx' + left) (cy' + top) tmp left top w h
                                    cmds |> List.iter (dispatchWithTransformAA tmp m' aaSamples)
                                    copyBlock tmp left top fb (cx' + left) (cy' + top) w h
                                    releaseTempFb tmp
#else
                        let tmp = copyRegion fb cx' cy' cw' ch'
                        cmds |> List.iter (dispatchWithTransformAA tmp m' aaSamples)
                        restoreRegion fb cx' cy' tmp
#endif
                | None ->
                    if segsIntersectsViewport fb m clipSegs 1.0 then
                        match cmds with
                        | [BoxShadow _ as shadow] ->
                            // The shadow is already a complete layer. Apply clip coverage
                            // after blending against the backdrop, never before rounding.
#if !RBT && !FABLE_COMPILER
                            match tryExtractHoleClipBoundsAndKey fb aaSamples fillRule clipSegs' with
                            | ValueSome (struct (left, top, w, h, key, isRectHole)) ->
                                if w > 0 && h > 0 then
                                    let mask =
                                        match tryLookupHoleClipMask key isRectHole clipSegs' with
                                        | ValueSome cached -> cached
                                        | ValueNone ->
                                            let contours = flattenPath clipSegs'
                                            let built = buildMaskAA left top w h contours aaSamples fillRule
                                            storeHoleClipMask key clipSegs' built
                                            built
                                    drawShadow fb m (Some (left, top, w, h, mask)) shadow
                            | ValueNone ->
                                let contours = flattenPath clipSegs'
                                let struct (left, top, w, h) = maskBounds fb contours
                                if w > 0 && h > 0 then
                                    let mask = buildMaskAA left top w h contours aaSamples fillRule
                                    drawShadow fb m (Some (left, top, w, h, mask)) shadow
#else
                            let contours = flattenPath clipSegs'
                            let struct (left, top, w, h) = maskBounds fb contours
                            if w > 0 && h > 0 then
                                let mask = buildMaskAA left top w h contours aaSamples fillRule
                                drawShadow fb m (Some (left, top, w, h, mask)) shadow
#endif
                        | _ ->
#if !RBT && !FABLE_COMPILER
                            let fp, fpPooled = acquireFlatPathScratch ()
                            try
                                flattenTransformedPathToFlat m clipSegs fp
                                if fp.ContourCount > 0 then
                                    let struct (left, top, w, h) = maskBoundsXY fb fp.XY fp.Offsets fp.ContourCount
                                    if w > 0 && h > 0 then
                                        let m' = { m with DX = m.DX - float left; DY = m.DY - float top }
                                        let struct (cbL, cbT, cbW, cbH) = copyBounds m' w h cmds
                                        if cbW > 0 && cbH > 0 then
                                            let tmp = rentFb false w h
                                            copyBlock fb (left + cbL) (top + cbT) tmp cbL cbT cbW cbH
                                            cmds |> List.iter (dispatchWithTransformAA tmp m' aaSamples)
                                            let mutable maskRow = maskRowScratch.Value
                                            if maskRow.Length < w then
                                                maskRow <- Array.zeroCreate<byte> w
                                                maskRowScratch.Value <- maskRow
                                            maskRunsXYIn left top w h (top + cbT) (top + cbT + cbH - 1) fp.XY fp.Offsets fp.ContourCount aaSamples fillRule maskRow 0 (fun row nextRow dirtyStart dirtyEnd ->
                                                if dirtyEnd >= dirtyStart then
                                                    let yLo = max row (top + cbT)
                                                    let yHi = min (nextRow - 1) (top + cbT + cbH - 1)
                                                    let xLo = max dirtyStart cbL
                                                    let xHi = min dirtyEnd (cbL + cbW - 1)
                                                    if yHi >= yLo && xHi >= xLo then
                                                        let tpx = tmp.Pixels
                                                        let fpx = fb.Pixels
                                                        let runLen = xHi - xLo + 1
                                                        let mSlice = System.ReadOnlySpan<byte>(maskRow, xLo, runLen)
                                                        for y = yLo to yHi do
                                                            let fStart = y * fb.W + left + xLo
                                                            let tStart = (y - top) * w + xLo
                                                            coveredBlendRow (tpx.Slice(tStart, runLen)) (fpx.Slice(fStart, runLen)) mSlice
                                            )
                                            releaseTempFb tmp
                            finally
                                releaseFlatPathScratch fp fpPooled
#else
                            let contours = flattenPath clipSegs'
                            let struct (left, top, w, h) = maskBounds fb contours
                            if w > 0 && h > 0 then
                                let tmp = copyRegion fb left top w h
                                let m' = { m with DX = m.DX - float left; DY = m.DY - float top }
                                cmds |> List.iter (dispatchWithTransformAA tmp m' aaSamples)
                                let maskRow = Array.zeroCreate<byte> w
                                maskRuns left top w h contours aaSamples fillRule maskRow 0 (fun row nextRow dirtyStart dirtyEnd ->
                                    if dirtyEnd >= dirtyStart then
                                        let tpx = tmp.Pixels
                                        let fpx = fb.Pixels
                                        for y = row to nextRow - 1 do
                                            let fStart = y * fb.W + left
                                            let tStart = (y - top) * w
                                            for x = dirtyStart to dirtyEnd do
                                                let coverage = int maskRow.[x]
                                                if coverage = 255 then fpx.[fStart + x] <- tpx.[tStart + x]
                                                elif coverage > 0 then
                                                    fpx.[fStart + x] <- coveredPixel tpx.[tStart + x] fpx.[fStart + x] coverage
                                )
                                releaseTempFb tmp
#endif
            | Group (xform, opacity, cmds) ->
                let combined = Matrix3x2.multiply xform m
                if opacity >= 1.0 then
                    cmds |> List.iter (dispatchWithTransformAA fb combined aaSamples)
                else
#if !RBT && !FABLE_COMPILER
                    let bx0, by0, bx1, by1, empty =
                        match tryLayerBounds combined fb.W fb.H 0 cmds with
                        | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                        | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
                    if not empty then
                        let tmp = rentFb false fb.W fb.H
                        clearSubRect tmp bx0 by0 bx1 by1
                        cmds |> List.iter (dispatchWithTransformAA tmp combined aaSamples)
                        match tryAlphaBoundsIn tmp bx0 by0 bx1 by1 with
                        | Some (minX, minY, maxX, maxY) ->
                            let tpx = tmp.Pixels
                            let fpx = fb.Pixels
                            for y = minY to maxY do
                                let row = y * fb.W
                                for x = minX to maxX do
                                    let i = row + x
                                    let raw = tpx.[i]
                                    if raw >>> 24 <> 0u then
                                        let sc = applyOpacity raw opacity
                                        if Pixel.a sc > 0uy then
                                            fpx.[i] <- blendPx sc fpx.[i]
                        | None -> ()
                        releaseTempFb tmp
#else
                    let tmp = getTempFb fb.W fb.H
                    cmds |> List.iter (dispatchWithTransformAA tmp combined aaSamples)
                    match tryAlphaBounds tmp with
                    | Some (minX, minY, maxX, maxY) ->
                        let tpx = tmp.Pixels
                        let fpx = fb.Pixels
                        for y = minY to maxY do
                            let row = y * fb.W
                            for x = minX to maxX do
                                let i = row + x
                                let raw = tpx.[i]
                                if raw >>> 24 <> 0u then
                                    let sc = applyOpacity raw opacity
                                    if Pixel.a sc > 0uy then
                                        fpx.[i] <- blendPx sc fpx.[i]
                    | None -> ()
                    releaseTempFb tmp
#endif
            | TransparencyGroup (isolated, knockout, opacity, mode, mask, cmds) ->
                dispatchTransparencyGroup fb m aaSamples None isolated knockout opacity mode mask cmds
            | ColorManagedGroup (conversion, isolated, knockout, opacity, mode, mask, cmds) ->
                dispatchTransparencyGroup fb m aaSamples (Some conversion) isolated knockout opacity mode mask cmds
            | ColorManagedGroup4 _ -> dispatchComponentGroup fb m aaSamples cmd
            | PathBool (op, segsA, segsB, paint, fillRule) ->
                let paint' = transformPaint m paint
                let segsA' = segsA |> List.map (transformPathSeg m)
                let segsB' = segsB |> List.map (transformPathSeg m)
                let resultSegs = pathBoolOp op segsA' segsB'
                let contours = flattenPath resultSegs
                scanlineFillPaintAA fb contours paint' aaSamples fillRule
            | Mask (maskCmds, cmds) ->
#if !RBT && !FABLE_COMPILER
                let cBounds = tryLayerBounds m fb.W fb.H 0 cmds
                let mBounds = tryLayerBounds m fb.W fb.H 0 maskCmds
                let skip =
                    match cBounds, mBounds with
                    | ValueSome (struct (cx0, cy0, cx1, cy1)), _ when cx1 < cx0 || cy1 < cy0 -> true
                    | _, ValueSome (struct (mx0, my0, mx1, my1)) when mx1 < mx0 || my1 < my0 -> true
                    | ValueSome (struct (cx0, cy0, cx1, cy1)), ValueSome (struct (mx0, my0, mx1, my1)) ->
                        max cx0 mx0 > min cx1 mx1 || max cy0 my0 > min cy1 my1
                    | _ -> false
                if not skip then
                    let cx0, cy0, cx1, cy1 =
                        match cBounds with
                        | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1
                        | ValueNone -> 0, 0, fb.W - 1, fb.H - 1
                    let mx0, my0, mx1, my1 =
                        match mBounds with
                        | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1
                        | ValueNone -> 0, 0, fb.W - 1, fb.H - 1
                    let ix0, iy0, ix1, iy1 = max cx0 mx0, max cy0 my0, min cx1 mx1, min cy1 my1
                    let maskFb = rentFb false fb.W fb.H
                    clearSubRect maskFb mx0 my0 mx1 my1
                    maskCmds |> List.iter (dispatchWithTransformAA maskFb m aaSamples)
                    let tmp = rentFb false fb.W fb.H
                    clearSubRect tmp cx0 cy0 cx1 cy1
                    cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                    match tryAlphaBoundsIn tmp ix0 iy0 ix1 iy1 with
                    | Some (minX, minY, maxX, maxY) ->
                        let tpx = tmp.Pixels
                        let mpx = maskFb.Pixels
                        let fpx = fb.Pixels
                        for y = minY to maxY do
                            let row = y * fb.W
                            for x = minX to maxX do
                                let i = row + x
                                let sc = tpx.[i]
                                if sc >>> 24 <> 0u then
                                    let ma = Pixel.a mpx.[i]
                                    if ma = 255uy then
                                        fpx.[i] <- blendPx sc fpx.[i]
                                    elif ma > 0uy then
                                        let sc' = applyOpacity sc (float ma / 255.0)
                                        if sc' >>> 24 <> 0u then
                                            fpx.[i] <- blendPx sc' fpx.[i]
                    | None -> ()
                    releaseTempFb tmp
                    releaseTempFb maskFb
#else
                let maskFb = getTempFb fb.W fb.H
                maskCmds |> List.iter (dispatchWithTransformAA maskFb m aaSamples)
                let tmp = getTempFb fb.W fb.H
                cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                match tryAlphaBounds tmp with
                | Some (minX, minY, maxX, maxY) ->
                    let tpx = tmp.Pixels
                    let mpx = maskFb.Pixels
                    let fpx = fb.Pixels
                    for y = minY to maxY do
                        let row = y * fb.W
                        for x = minX to maxX do
                            let i = row + x
                            let sc = tpx.[i]
                            if sc >>> 24 <> 0u then
                                let ma = Pixel.a mpx.[i]
                                if ma = 255uy then
                                    fpx.[i] <- blendPx sc fpx.[i]
                                elif ma > 0uy then
                                    let sc' = applyOpacity sc (float ma / 255.0)
                                    if sc' >>> 24 <> 0u then
                                        fpx.[i] <- blendPx sc' fpx.[i]
                | None -> ()
                releaseTempFb tmp
                releaseTempFb maskFb
#endif
            | StrokeToFill (segs, style, paint, fillRule) ->
                let style' = strokeStyleInDeviceSpace m style
                if segsIntersectsViewport fb m segs (strokePad style') then
                    let paint' = transformPaint m paint
                    let contours = flattenTransformedStrokePath m segs
                    let hasDash = not style'.DashArray.IsEmpty
                    let dashFloats = if hasDash then style'.DashArray |> List.map float else []
                    let dashOffset = float style'.DashOffset
                    let allXY = ResizeArray<float>()
                    let allOffs = ResizeArray<int>()
                    allOffs.Add 0
                    for contour, closed in contours do
                        let dashed = if hasDash then strokeDashes contour closed dashFloats dashOffset else [ (contour, closed) ]
                        for sub, subClosed in dashed do
                            if buildStrokeOutlineXY sub subClosed style' allXY > 0 then
                                allOffs.Add(allXY.Count / 2)
                    if allOffs.Count > 1 then
                        scanlineFillPaintAAXY fb (allXY.ToArray()) (allOffs.ToArray()) (allOffs.Count - 1) paint' aaSamples fillRule
            | SaveRestore cmds ->
#if !RBT && !FABLE_COMPILER
                let bx0, by0, bx1, by1, empty =
                    match tryLayerBounds m fb.W fb.H 0 cmds with
                    | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                    | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
                if not empty then
                    let tmp = rentFb false fb.W fb.H
                    clearSubRect tmp bx0 by0 bx1 by1
                    cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                    let cw = bx1 - bx0 + 1
                    if cw = fb.W && by0 = 0 && by1 = fb.H - 1 then
                        blendRow tmp.Px.Span fb.Px.Span
                    else
                        let tpx = tmp.Pixels
                        let fpx = fb.Pixels
                        let w = fb.W
                        for y = by0 to by1 do
                            let start = y * w + bx0
                            blendRow (tpx.Slice(start, cw)) (fpx.Slice(start, cw))
                    releaseTempFb tmp
#else
                let tmp = getTempFb fb.W fb.H
                cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                let tpx = tmp.Pixels
                let fpx = fb.Pixels
                for i = 0 to fb.Px.Length - 1 do
                    let sc = tpx.[i]
                    if sc >>> 24 <> 0u then
                        fpx.[i] <- blendPx sc fpx.[i]
                releaseTempFb tmp
#endif
            | AntiAlias (samples, cmds) ->
                cmds |> List.iter (dispatchWithTransformAA fb m samples)
            | Blend (mode, cmds) ->
#if !RBT && !FABLE_COMPILER
                let bx0, by0, bx1, by1, empty =
                    match tryLayerBounds m fb.W fb.H 0 cmds with
                    | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                    | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
                if not empty then
                    let tmp = rentFb false fb.W fb.H
                    clearSubRect tmp bx0 by0 bx1 by1
                    cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                    let tpx = tmp.Pixels
                    let fpx = fb.Pixels
                    for y = by0 to by1 do
                        let row = y * fb.W
                        for x = bx0 to bx1 do
                            let i = row + x
                            let sc = tpx.[i]
                            if Pixel.a sc > 0uy then
                                fpx.[i] <- blendWithMode mode sc fpx.[i]
                    releaseTempFb tmp
#else
                let tmp = getTempFb fb.W fb.H
                cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                let tpx = tmp.Pixels
                let fpx = fb.Pixels
                for i = 0 to fb.Px.Length - 1 do
                    let sc = tpx.[i]
                    if Pixel.a sc > 0uy then
                        fpx.[i] <- blendWithMode mode sc fpx.[i]
                releaseTempFb tmp
#endif
            | Filtered (filters, cmds) ->
#if !RBT && !FABLE_COMPILER
                match filterExpansion filters with
                | None ->
                    let tmp = getTempFb fb.W fb.H
                    cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                    compositeFilteredLayer fb filters tmp
                    releaseTempFb tmp
                | Some fpad ->
                    let bx0, by0, bx1, by1, empty =
                        match tryLayerBounds m fb.W fb.H fpad cmds with
                        | ValueSome (struct (x0, y0, x1, y1)) -> x0, y0, x1, y1, (x1 < x0 || y1 < y0)
                        | ValueNone -> 0, 0, fb.W - 1, fb.H - 1, false
                    if not empty then
                        let tmp = rentFb false fb.W fb.H
                        clearSubRect tmp bx0 by0 bx1 by1
                        cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                        compositeFilteredLayerIn fb filters tmp bx0 by0 bx1 by1
                        releaseTempFb tmp
#else
                let tmp = getTempFb fb.W fb.H
                cmds |> List.iter (dispatchWithTransformAA tmp m aaSamples)
                compositeFilteredLayer fb filters tmp
                releaseTempFb tmp
#endif
            | DrawGlyphs (origin, runs, paint) -> drawGlyphs fb m aaSamples origin runs paint
            | DamagePatch (_, _, _, _, fallback) ->
                fallback.Value |> List.iter (dispatchWithTransformAA fb m aaSamples)
            | _ -> dispatchWithTransform fb m cmd
    and dispatchTransparencyGroup (fb: Framebuffer) (m: Matrix3x2) (aaSamples: int)
                                  (conversion: ColorSpaceConversion option) (isolated: bool) (knockout: bool) (opacity: float)
                                  (mode: BlendMode) (maskCmds: Cmd list option) (cmds: Cmd list) =
        if opacity > 0.0 && not cmds.IsEmpty then
            let groupBackdrop =
                match conversion with
                | Some value when not isolated ->
                    let converted = getTempFb fb.W fb.H
                    for i = 0 to fb.Px.Length - 1 do
                        converted.Pixels.[i] <- convertTransparencyPixel value.ToGroup fb.Pixels.[i]
                    converted
                | _ -> fb
            let group = getTempFb fb.W fb.H
            if not isolated then Framebuffer.blit groupBackdrop 0 group 0 group.Px.Length
            let alpha = if isolated && not knockout then group else getTempFb fb.W fb.H
            if isolated && not knockout then
                for cmd in cmds do
                    for obj in transparencyObjects cmd do
                        let samples, obj = transparencyObjectSampling aaSamples obj
                        dispatchWithTransformAA group m samples obj
            else
                let source = getTempFb fb.W fb.H
                let shape = if knockout then Some (getTempFb fb.W fb.H) else None
                let mutable candidate = None
                for cmd in cmds do
                    for obj in transparencyObjects cmd do
                        let samples, obj = transparencyObjectSampling aaSamples obj
                        let sourceCmd, objectMode = transparencyObjectBlend obj
                        Framebuffer.fill source 0 source.Px.Length 0u
                        dispatchWithTransformAA source m samples sourceCmd
                        match shape with
                        | Some shapeFb ->
                            Framebuffer.fill shapeFb 0 shapeFb.Px.Length 0u
                            dispatchWithTransformAA shapeFb m samples (Cmd.shapeOf obj)
                        | None -> ()
                        if transparencyNeedsBackdrop obj then
                            let candidateFb =
                                match candidate with
                                | Some value -> value
                                | None ->
                                    let value = getTempFb fb.W fb.H
                                    candidate <- Some value
                                    value
                            if knockout then
                                if isolated then Framebuffer.fill candidateFb 0 candidateFb.Px.Length 0u
                                else Framebuffer.blit groupBackdrop 0 candidateFb 0 candidateFb.Px.Length
                            else Framebuffer.blit group 0 candidateFb 0 candidateFb.Px.Length
                            dispatchWithTransformAA candidateFb m samples obj
                            accumulateTransparencyCandidate group alpha groupBackdrop candidateFb source shape isolated
                        else
                            accumulateTransparencyObject group alpha groupBackdrop source shape isolated objectMode
                match candidate with Some candidateFb -> releaseTempFb candidateFb | None -> ()
                match shape with Some shapeFb -> releaseTempFb shapeFb | None -> ()
                releaseTempFb source
            let mask =
                match maskCmds with
                | None -> None
                | Some children ->
                    let maskFb = getTempFb fb.W fb.H
                    children |> List.iter (dispatchWithTransformAA maskFb m aaSamples)
                    Some maskFb
            finishTransparencyGroup fb group alpha mask isolated opacity mode conversion groupBackdrop
            match mask with Some maskFb -> releaseTempFb maskFb | None -> ()
            if not (isolated && not knockout) then releaseTempFb alpha
            releaseTempFb group
            if not isolated && conversion.IsSome then releaseTempFb groupBackdrop

    and dispatchComponentGroup (fb: Framebuffer) (m: Matrix3x2) (aaSamples: int) (cmd: Cmd) =
        let pixels, copyBack =
            match Framebuffer.tryGetArray fb with
            | Some pixels when pixels.Length = fb.W * fb.H -> pixels, false
            | _ -> Framebuffer.snapshot fb, true
        let renderObject commands : ComponentCompositor.RasterRect =
            let result = Array.zeroCreate<uint32> (fb.W * fb.H)
            let target = Framebuffer.ofArray result fb.W fb.H
            commands |> List.iter (dispatchWithTransformAA target m aaSamples)
            { ComponentCompositor.RasterRect.X = 0; Y = 0; Width = fb.W; Height = fb.H; Pixels = result }
        let bounds _ : ComponentCompositor.Bounds = { X = 0; Y = 0; Width = fb.W; Height = fb.H }
        ComponentCompositor.render fb.W fb.H pixels renderObject bounds cmd
        if copyBack then Framebuffer.blit (Framebuffer.ofArray pixels fb.W fb.H) 0 fb 0 pixels.Length


    let dispatch (fb: Framebuffer) (cmd: Cmd) =
        dispatchWithTransform fb Matrix3x2.identity cmd

    /// Rasterize an offscreen four-component surface. Both returned images
    /// have the same premultiplied alpha; the fourth component is grayscale.
    let rasterizeComponents width height transform aaSamples complement commands =
        let renderObject children : ComponentCompositor.RasterRect =
            let pixels = Array.zeroCreate<uint32> (width * height)
            let target = Framebuffer.ofArray pixels width height
            children |> List.iter (dispatchWithTransformAA target transform aaSamples)
            { ComponentCompositor.RasterRect.X = 0; Y = 0; Width = width; Height = height; Pixels = pixels }
        let bounds _ : ComponentCompositor.Bounds = { X = 0; Y = 0; Width = width; Height = height }
        let first, fourth =
            ComponentCompositor.renderComponents width height renderObject bounds complement commands
        Framebuffer.ofArray first width height, Framebuffer.ofArray fourth width height

    let private hasArcTo (segs: PathSeg list) : bool =
        let mutable found = false
        let mutable sc = segs
        while not found && not sc.IsEmpty do
            match sc.Head with
            | ArcTo _ -> found <- true
            | _ -> ()
            sc <- sc.Tail
        found

#if !RBT && !FABLE_COMPILER
    let private aabbHitsRect (m: Matrix3x2) (lx0: float) (ly0: float) (lx1: float) (ly1: float) (pad: float)
                             (rx0: float) (ry0: float) (rx1: float) (ry1: float) : bool =
        if not (isFiniteSmall lx0 && isFiniteSmall ly0 && isFiniteSmall lx1 && isFiniteSmall ly1
                && isFiniteSmall m.M11 && isFiniteSmall m.M12 && isFiniteSmall m.M21 && isFiniteSmall m.M22
                && isFiniteSmall m.DX && isFiniteSmall m.DY && isFiniteSmall pad) then true
        else
            let minX, maxX, minY, maxY =
                if m.M12 = 0.0 && m.M21 = 0.0 then
                    let x0 = m.M11 * lx0 + m.DX
                    let x1 = m.M11 * lx1 + m.DX
                    let y0 = m.M22 * ly0 + m.DY
                    let y1 = m.M22 * ly1 + m.DY
                    min x0 x1, max x0 x1, min y0 y1, max y0 y1
                else
                    let x00 = m.M11 * lx0 + m.M21 * ly0 + m.DX
                    let y00 = m.M12 * lx0 + m.M22 * ly0 + m.DY
                    let x10 = m.M11 * lx1 + m.M21 * ly0 + m.DX
                    let y10 = m.M12 * lx1 + m.M22 * ly0 + m.DY
                    let x01 = m.M11 * lx0 + m.M21 * ly1 + m.DX
                    let y01 = m.M12 * lx0 + m.M22 * ly1 + m.DY
                    let x11 = m.M11 * lx1 + m.M21 * ly1 + m.DX
                    let y11 = m.M12 * lx1 + m.M22 * ly1 + m.DY
                    min (min x00 x10) (min x01 x11), max (max x00 x10) (max x01 x11),
                    min (min y00 y10) (min y01 y11), max (max y00 y10) (max y01 y11)
            not (maxX + pad <= rx0 || minX - pad >= rx1 || maxY + pad <= ry0 || minY - pad >= ry1)

    /// Returns ValueNone if any command prevents exact scroll-blit reuse.
    /// Otherwise returns ValueSome (blurPad, hasBackdropFilter).
    let private scrollBlurPad (prevM: Matrix3x2) (currM: Matrix3x2) (targetW: int) (targetH: int)
                              (scrollDx: int) (scrollDy: int) (cmds: Cmd list) : struct (int * bool) voption =
        let vw, vh = float targetW, float targetH
        let dstOvX0 = float (if scrollDx < 0 then 0 else scrollDx)
        let dstOvY0 = float (if scrollDy < 0 then 0 else scrollDy)
        let copyW = targetW - abs scrollDx
        let copyH = targetH - abs scrollDy
        let dstOvX1 = dstOvX0 + float copyW
        let dstOvY1 = dstOvY0 + float copyH
        let srcOvX0 = float (if scrollDx < 0 then -scrollDx else 0)
        let srcOvY0 = float (if scrollDy < 0 then -scrollDy else 0)
        let srcOvX1 = srcOvX0 + float copyW
        let srcOvY1 = srcOvY0 + float copyH
        let mutable hasBackdropFilter = false
        let inline hitsRect (b: float[]) (extraPad: float) (rx0: float) (ry0: float) (rx1: float) (ry1: float) =
            b.[0] <= b.[2] && b.[1] <= b.[3]
            && not (b.[2] + extraPad <= rx0 || b.[0] - extraPad >= rx1 || b.[3] + extraPad <= ry0 || b.[1] - extraPad >= ry1)
        let inline cmdHitsViewport (pm: Matrix3x2) (cm: Matrix3x2) (extraPad: float) (c: Cmd) =
            let pb = [| infinity; infinity; -infinity; -infinity |]
            let cb = [| infinity; infinity; -infinity; -infinity |]
            let pOk = addBounds pb pm c
            let cOk = addBounds cb cm c
            (not pOk || hitsRect pb extraPad srcOvX0 srcOvY0 srcOvX1 srcOvY1)
            || (not cOk || hitsRect cb extraPad 0.0 0.0 vw vh)
        let inline segsHitsRect (m: Matrix3x2) (segs: PathSeg list) (pad: float) (rx0: float) (ry0: float) (rx1: float) (ry1: float) =
            match trySegsLocalBounds segs with
            | ValueNone -> true
            | ValueSome (struct (lx0, ly0, lx1, ly1)) ->
                lx0 <= lx1 && ly0 <= ly1 && aabbHitsRect m lx0 ly0 lx1 ly1 pad rx0 ry0 rx1 ry1
        let rec scan (pm: Matrix3x2) (cm: Matrix3x2) (cs: Cmd list) : int voption =
            let mutable pad = 0
            let mutable ok = true
            let mutable cur = cs
            while ok && not cur.IsEmpty do
                let cmd = cur.Head
                cur <- cur.Tail
                let p =
                    match cmd with
                    | BoxShadow (_, _, _, blurRadius, _, _, _, _) ->
                        let r = max 0 blurRadius
                        if r > 10000 then ValueNone
                        else
                            let bp = r * 3
                            if not (cmdHitsViewport pm cm (float bp + 2.0) cmd) then ValueSome 0
                            else ValueSome bp
                    | Clip (clipSegs, _, inner) ->
                        if not (segsHitsRect pm clipSegs 1.0 0.0 0.0 vw vh)
                           && not (segsHitsRect cm clipSegs 1.0 0.0 0.0 vw vh) then
                            ValueSome 0
                        else scan pm cm inner
                    | Group (gm, _, inner) ->
                        scan (Matrix3x2.multiply gm pm) (Matrix3x2.multiply gm cm) inner
                    | SaveRestore inner
                    | AntiAlias (_, inner)
                    | Blend (_, inner)
                    | WithShape (_, inner) -> scan pm cm inner
                    | Mask (maskCmds, inner) ->
                        match scan pm cm maskCmds, scan pm cm inner with
                        | ValueSome mp, ValueSome ip -> ValueSome (max mp ip)
                        | _ -> ValueNone
                    | Filtered (filters, inner) ->
                        let mutable filterPad = 0
                        let mutable fOk = true
                        let mutable fCur = filters
                        while fOk && not fCur.IsEmpty do
                            match fCur.Head with
                            | Blur r ->
                                let add = max 0 r * 3
                                if r > 10000 || filterPad + add > 100000 then fOk <- false
                                else filterPad <- filterPad + add
                            | DropShadow (ox, oy, r, _) ->
                                let off = int (ceil (max (abs ox) (abs oy)))
                                let add = off + max 0 r * 3
                                if r > 10000 || off > 100000 || filterPad + add > 100000 then fOk <- false
                                else filterPad <- filterPad + add
                            | Custom _ -> fOk <- false
                            | _ -> ()
                            fCur <- fCur.Tail
                        if not fOk then ValueNone
                        elif not (cmdHitsViewport pm cm 2.0 cmd) then ValueSome 0
                        else
                            match scan pm cm inner with
                            | ValueNone -> ValueNone
                            | ValueSome innerPad ->
                                if innerPad + filterPad <= 100000 then ValueSome (innerPad + filterPad)
                                else ValueNone
                    | BackdropFilter (clipPath, _, filters, inner) ->
                        let mutable fp = 0
                        let mutable fOk = true
                        let mutable fCur = filters
                        while fOk && not fCur.IsEmpty do
                            match fCur.Head with
                            | Blur r ->
                                let add = max 0 r * 3
                                if r > 10000 || fp + add > 100000 then fOk <- false
                                else fp <- fp + add
                            | DropShadow (ox, oy, r, _) ->
                                let off = int (ceil (max (abs ox) (abs oy)))
                                let add = off + max 0 r * 3
                                if r > 10000 || off > 100000 || fp + add > 100000 then fOk <- false
                                else fp <- fp + add
                            | Custom _ -> fOk <- false
                            | _ -> ()
                            fCur <- fCur.Tail
                        let onScreen =
                            segsHitsRect pm clipPath (float fp + 2.0) srcOvX0 srcOvY0 srcOvX1 srcOvY1
                            || segsHitsRect cm clipPath (float fp + 2.0) 0.0 0.0 vw vh
                        if onScreen then
                            if not fOk || scrollDx <> 0 || fp > 48 then ValueNone
                            else
                                hasBackdropFilter <- true
                                match scan pm cm inner with
                                | ValueNone -> ValueNone
                                | ValueSome ip -> ValueSome (max fp ip)
                        else
                            scan pm cm inner
                    | TransparencyGroup (_, _, _, _, mask, inner)
                    | ColorManagedGroup (_, _, _, _, _, mask, inner)
                    | ColorManagedGroup4 (_, _, _, _, _, mask, inner) ->
                        match scan pm cm inner with
                        | ValueNone -> ValueNone
                        | ValueSome ip ->
                            match mask with
                            | None -> ValueSome ip
                            | Some m ->
                                match scan pm cm m with
                                | ValueNone -> ValueNone
                                | ValueSome mp -> ValueSome (max ip mp)
                    | Components4 (a, b) ->
                        match scan pm cm [a], scan pm cm [b] with
                        | ValueSome pa, ValueSome pb -> ValueSome (max pa pb)
                        | _ -> ValueNone
                    | Group3D _
                    | DamagePatch _ -> ValueNone
                    | RetainedGlesLayer _ -> ValueNone
                    | StrokePath (segs, style) when hasArcTo segs ->
                        let sp = strokePad (strokeStyleInDeviceSpace cm style) + 2.0
                        let psp = strokePad (strokeStyleInDeviceSpace pm style) + 2.0
                        if segsHitsRect cm segs sp dstOvX0 dstOvY0 dstOvX1 dstOvY1
                           || segsHitsRect pm segs psp srcOvX0 srcOvY0 srcOvX1 srcOvY1 then
                            ValueNone
                        else ValueSome 0
                    | _ -> ValueSome 0
                match p with
                | ValueNone -> ok <- false
                | ValueSome v -> if v > pad then pad <- v
            if ok then ValueSome pad else ValueNone
        match scan prevM currM cmds with
        | ValueSome p -> ValueSome (struct (p, hasBackdropFilter))
        | ValueNone -> ValueNone
#endif

#if !RBT && !FABLE_COMPILER
    [<Struct>]
    type private DirtyRect = { X0: int; Y0: int; X1: int; Y1: int }

    let inline private isExactIntScroll (v: float) = abs v < 1e7 && floor v = v

    let inline private sameAfterScroll (scrollDx: float) (scrollDy: float) (pm: Matrix3x2) (cm: Matrix3x2) =
        pm.M11 = cm.M11 && pm.M12 = cm.M12 && pm.M21 = cm.M21 && pm.M22 = cm.M22
        && pm.DX + scrollDx = cm.DX && pm.DY + scrollDy = cm.DY

    let private addTransformedBounds (out: ResizeArray<DirtyRect>) (w: int) (h: int) (pad: int)
                                     (m: Matrix3x2) (cmds: Cmd list) : bool =
        let bounds = [| infinity; infinity; -infinity; -infinity |]
        if cmds.IsEmpty then true
        elif not (cmds |> List.forall (addBounds bounds m)) then false
        else
            let x0 = max 0 (int (floor bounds.[0]) - 1 - pad)
            let y0 = max 0 (int (floor bounds.[1]) - 1 - pad)
            let x1 = min w (int (ceil bounds.[2]) + 1 + pad)
            let y1 = min h (int (ceil bounds.[3]) + 1 + pad)
            if x1 > x0 && y1 > y0 then out.Add { X0 = x0; Y0 = y0; X1 = x1; Y1 = y1 }
            true

    /// Compare prevCmds vs currCmds. Fast-path O(1) if ReferenceEquals.
    /// Otherwise allows differing pure-translate Group transforms wrapping identical
    /// inner Cmd list references (fixed/sticky layers), collecting BOTH shifted-old
    /// (ghost erase) and new device rects. Returns false to force full repaint if any
    /// other node differs or bounds cannot be determined conservatively.
    let private tryCollectDynamicDirty (w: int) (h: int) (pad: int)
                                       (prevM: Matrix3x2) (currM: Matrix3x2)
                                       (scrollDx: int) (scrollDy: int)
                                       (prevCmds: Cmd list) (currCmds: Cmd list)
                                       (out: ResizeArray<DirtyRect>) : bool =
        let fdx, fdy = float scrollDx, float scrollDy
        let rec diffLists (curPad: int) (pm: Matrix3x2) (cm: Matrix3x2) (a: Cmd list) (b: Cmd list) =
            if obj.ReferenceEquals(a, b) && sameAfterScroll fdx fdy pm cm then true
            else
                let mutable ok = true
                let mutable ca = a
                let mutable cb = b
                while ok && not ca.IsEmpty && not cb.IsEmpty do
                    let ha, hb = ca.Head, cb.Head
                    ca <- ca.Tail
                    cb <- cb.Tail
                    if obj.ReferenceEquals(ha, hb) then
                        if not (sameAfterScroll fdx fdy pm cm) then
                            let shiftedOld = { pm with DX = pm.DX + fdx; DY = pm.DY + fdy }
                            if not (addTransformedBounds out w h curPad shiftedOld [ha] && addTransformedBounds out w h curPad cm [hb]) then
                                ok <- false
                    else
                        match ha, hb with
                        | Group (ga, oa, ia), Group (gb, ob, ib)
                            when oa = ob && ga = gb ->
                            if not (diffLists curPad (Matrix3x2.multiply ga pm) (Matrix3x2.multiply gb cm) ia ib) then ok <- false
                        | Group (ga, oa, ia), Group (gb, ob, ib)
                            when ga <> gb ->
                            let oldFull = Matrix3x2.multiply ga pm
                            let newFull = Matrix3x2.multiply gb cm
                            if not (obj.ReferenceEquals(ia, ib) && oa = ob && sameAfterScroll fdx fdy oldFull newFull) then
                                // Moved fixed/sticky layer (even when inner list is rebuilt):
                                // erase old ghost shifted by (scrollDx, scrollDy) + paint new.
                                let shiftedOld = { oldFull with DX = oldFull.DX + fdx; DY = oldFull.DY + fdy }
                                if not (addTransformedBounds out w h curPad shiftedOld ia && addTransformedBounds out w h curPad newFull ib) then
                                    ok <- false
                        | Clip (pa, ra, ia), Clip (pb, rb, ib)
                            when ra = rb && obj.ReferenceEquals(pa, pb) && sameAfterScroll fdx fdy pm cm ->
                            if not (diffLists curPad pm cm ia ib) then ok <- false
                        | Filtered (fa, ia), Filtered (fb, ib) ->
                            let sameFilters =
                                obj.ReferenceEquals(fa, fb)
                                || (let rec eq a b =
                                        match a, b with
                                        | [], [] -> true
                                        | Blur x :: ar, Blur y :: br -> x = y && eq ar br
                                        | Brightness x :: ar, Brightness y :: br
                                        | Contrast x :: ar, Contrast y :: br
                                        | Saturate x :: ar, Saturate y :: br
                                        | Grayscale x :: ar, Grayscale y :: br
                                        | Sepia x :: ar, Sepia y :: br
                                        | Invert x :: ar, Invert y :: br
                                        | HueRotate x :: ar, HueRotate y :: br
                                        | OpacityFilter x :: ar, OpacityFilter y :: br -> x = y && eq ar br
                                        | DropShadow (dx1, dy1, r1, c1) :: ar, DropShadow (dx2, dy2, r2, c2) :: br ->
                                            dx1 = dx2 && dy1 = dy2 && r1 = r2 && c1 = c2 && eq ar br
                                        | _ -> false
                                    eq fa fb)
                            if sameFilters then
                                match filterExpansion fa with
                                | Some ep ->
                                    if not (diffLists (curPad + ep) pm cm ia ib) then ok <- false
                                | None -> ok <- false
                            else ok <- false
                        | Blend (ma, ia), Blend (mb, ib) when ma = mb ->
                            if not (diffLists curPad pm cm ia ib) then ok <- false
                        | Mask (ma, ia), Mask (mb, ib) ->
                            if not (diffLists curPad pm cm ma mb && diffLists curPad pm cm ia ib) then ok <- false
                        | _ -> ok <- false
                ok && ca.IsEmpty && cb.IsEmpty
        if obj.ReferenceEquals(prevCmds, currCmds) then true
        else diffLists pad prevM currM prevCmds currCmds
#endif

#if !RBT && !FABLE_COMPILER
    // ========================================================================
    // Phase 3: Direct flat 8B-aligned "DSL1" CmdBufView consumer.
    // Executes flat SHM command buffers directly into Framebuffer with zero
    // intermediate DrawOp list, ScrollNode tree, or Cmd list allocations.
    // ========================================================================

    [<Literal>]
    let CmdBufMagic = 0x314C5344u
    [<Literal>]
    let CmdBufHeaderBytes = 128
    [<Literal>]
    let CmdBufInvalidOff = -1
    [<Literal>]
    let CmdBufFlagIsDamagePatch = 2
    [<Literal>]
    let CmdOpStaticGroupBegin = 60
    [<Literal>]
    let CmdOpScopeEnd = 61

    [<Struct>]
    type CmdBufHeader =
        val OpCode: int
        val Flags: int
        val AuxCount: int
        val ByteLen: int
        new(opCode: int, flags: int, auxCount: int, byteLen: int) =
            { OpCode = opCode; Flags = flags; AuxCount = auxCount; ByteLen = byteLen }

    /// Validated zero-copy view over a "DSL1" command buffer slot.
    type CmdBufView =
        { Bytes: byte[]
          SlotOffset: int
          SlotLength: int
          State: int
          SlotGen: int64
          FrameId: int64
          BaseFrameId: int64
          Flags: int
          RootOpCount: int
          ContentWidth: float
          ContentHeight: float
          ScrollbarWidth: float
          Background: Color
          TitleStrOff: int
          DirtyRectAuxOff: int
          CmdOff: int
          CmdLen: int
          StrOff: int
          StrLen: int
          PathOff: int
          PathLen: int
          GlyphOff: int
          GlyphLen: int
          AuxOff: int
          AuxLen: int }

    /// Host callbacks decoupling rbt-renderer from Browser.ImageHandles / FontCache / SvgPath cache.
    type CmdBufHooks =
        { ResolveImage: int -> int -> int -> Framebuffer
          ParseSvgPath: string -> PathSeg list * (float * float * float * float) option
          ResolveFont: int -> int -> float -> Text.FontData * (float * (int -> PathSeg list)) option
          GetDefaultFont: unit -> Text.FontData }

    let inline private cbvI32 (b: byte[]) (off: int) : int =
        System.Buffers.Binary.BinaryPrimitives.ReadInt32LittleEndian(System.ReadOnlySpan<byte>(b, off, 4))

    let inline private cbvU32 (b: byte[]) (off: int) : uint32 =
        System.Buffers.Binary.BinaryPrimitives.ReadUInt32LittleEndian(System.ReadOnlySpan<byte>(b, off, 4))

    let inline private cbvI64 (b: byte[]) (off: int) : int64 =
        System.Buffers.Binary.BinaryPrimitives.ReadInt64LittleEndian(System.ReadOnlySpan<byte>(b, off, 8))

    let inline private cbvF64 (b: byte[]) (off: int) : float =
        System.Buffers.Binary.BinaryPrimitives.ReadDoubleLittleEndian(System.ReadOnlySpan<byte>(b, off, 8))

    let inline private cbvColor (rgba: uint32) : Color =
        Color.rgba (byte (rgba &&& 255u)) (byte ((rgba >>> 8) &&& 255u)) (byte ((rgba >>> 16) &&& 255u)) (byte ((rgba >>> 24) &&& 255u))

    let inline private cbvApplyAlpha (opacity: float) (c: Color) : Color =
        if opacity >= 1.0 then c
        else Color.rgba c.R c.G c.B (byte (float c.A * opacity))

    let private cbvValidSec (slotLen: int) (secOff: int) (secLen: int) =
        secOff >= CmdBufHeaderBytes && secLen >= 0 && secOff <= slotLen - secLen && ((secOff &&& 7) = 0)

    let tryCreateCmdBufView (bytes: byte[]) (offset: int) (length: int) : CmdBufView option =
        if isNull bytes || offset < 0 || length < CmdBufHeaderBytes || offset > bytes.Length - length then None
        elif cbvU32 bytes offset <> CmdBufMagic then None
        else
            let cmdOff = cbvI32 bytes (offset + 0x58)
            let cmdLen = cbvI32 bytes (offset + 0x5C)
            let strOff = cbvI32 bytes (offset + 0x60)
            let strLen = cbvI32 bytes (offset + 0x64)
            let pathOff = cbvI32 bytes (offset + 0x68)
            let pathLen = cbvI32 bytes (offset + 0x6C)
            let glyphOff = cbvI32 bytes (offset + 0x70)
            let glyphLen = cbvI32 bytes (offset + 0x74)
            let auxOff = cbvI32 bytes (offset + 0x78)
            let auxLen = cbvI32 bytes (offset + 0x7C)
            if not (cbvValidSec length cmdOff cmdLen
                    && cbvValidSec length strOff strLen
                    && cbvValidSec length pathOff pathLen
                    && cbvValidSec length glyphOff glyphLen
                    && cbvValidSec length auxOff auxLen) then None
            else
                Some {
                    Bytes = bytes; SlotOffset = offset; SlotLength = length
                    State = cbvI32 bytes (offset + 0x04)
                    SlotGen = cbvI64 bytes (offset + 0x08)
                    FrameId = cbvI64 bytes (offset + 0x10)
                    BaseFrameId = cbvI64 bytes (offset + 0x18)
                    Flags = cbvI32 bytes (offset + 0x20)
                    RootOpCount = cbvI32 bytes (offset + 0x24)
                    ContentWidth = cbvF64 bytes (offset + 0x28)
                    ContentHeight = cbvF64 bytes (offset + 0x30)
                    ScrollbarWidth = cbvF64 bytes (offset + 0x38)
                    Background = cbvColor (cbvU32 bytes (offset + 0x40))
                    TitleStrOff = cbvI32 bytes (offset + 0x50)
                    DirtyRectAuxOff = cbvI32 bytes (offset + 0x54)
                    CmdOff = cmdOff; CmdLen = cmdLen
                    StrOff = strOff; StrLen = strLen
                    PathOff = pathOff; PathLen = pathLen
                    GlyphOff = glyphOff; GlyphLen = glyphLen
                    AuxOff = auxOff; AuxLen = auxLen
                }

    let private cbvReadUtf16 (bytes: byte[]) (secBase: int) (secLen: int) (relOff: int) : string =
        if relOff = CmdBufInvalidOff then ""
        elif relOff < 0 || relOff > secLen - 4 || ((relOff &&& 3) <> 0) then failwith "Invalid CmdBufView string offset"
        else
            let absOff = secBase + relOff
            let count = cbvI32 bytes absOff
            if count < 0 || count > (secLen - relOff - 4) / 2 then failwith "Truncated CmdBufView string"
            if count = 0 then ""
            elif System.BitConverter.IsLittleEndian then
                System.String(System.Runtime.InteropServices.MemoryMarshal.Cast<byte, char>(System.ReadOnlySpan<byte>(bytes, absOff + 4, count * 2)))
            else
                let chars = Array.zeroCreate<char> count
                for i = 0 to count - 1 do
                    let idx = absOff + 4 + (i <<< 1)
                    chars.[i] <- char (int bytes.[idx] ||| (int bytes.[idx + 1] <<< 8))
                System.String(chars)

    let cmdBufViewReadString (v: CmdBufView) (relOff: int) : string =
        cbvReadUtf16 v.Bytes (v.SlotOffset + v.StrOff) v.StrLen relOff

    let cmdBufViewReadPath (v: CmdBufView) (relOff: int) : string =
        cbvReadUtf16 v.Bytes (v.SlotOffset + v.PathOff) v.PathLen relOff

    let cmdBufViewReadTitle (v: CmdBufView) : string =
        cmdBufViewReadString v v.TitleStrOff

    let cmdBufViewReadDirtyRect (v: CmdBufView) : Rect option =
        let relOff = v.DirtyRectAuxOff
        if relOff = CmdBufInvalidOff then None
        elif relOff < 0 || relOff > v.AuxLen - 32 || ((relOff &&& 7) <> 0) then failwith "Invalid CmdBufView dirty rect offset"
        else
            let p = v.SlotOffset + v.AuxOff + relOff
            Some (rect (cbvF64 v.Bytes p) (cbvF64 v.Bytes (p + 8)) (cbvF64 v.Bytes (p + 16)) (cbvF64 v.Bytes (p + 24)))

    let cmdBufViewReadHeader (v: CmdBufView) (cmdRelPos: int) : CmdBufHeader =
        if cmdRelPos < 0 || cmdRelPos > v.CmdLen - 8 || ((cmdRelPos &&& 7) <> 0) then
            failwith "Truncated CmdBufView command header"
        let p = v.SlotOffset + v.CmdOff + cmdRelPos
        let b = v.Bytes
        let byteLen = cbvI32 b (p + 4)
        if byteLen < 0 || byteLen > v.CmdLen - (cmdRelPos + 8) || ((byteLen &&& 7) <> 0) then
            failwith "Invalid CmdBufView command byte length"
        CmdBufHeader(int b.[p], int b.[p + 1], int b.[p + 2] ||| (int b.[p + 3] <<< 8), byteLen)

    let private cbvGlyphSpans (v: CmdBufView) (glyphRelOff: int) : int * int * int =
        if glyphRelOff < 0 || glyphRelOff > v.GlyphLen - 8 || ((glyphRelOff &&& 7) <> 0) then
            failwith "Invalid CmdBufView glyph offset"
        let gBase = v.SlotOffset + v.GlyphOff + glyphRelOff
        let count = cbvI32 v.Bytes gBase
        let idEnd = 8 + count * 2
        let posStartRel = (idEnd + 7) &&& (~~~7)
        if count < 0 || posStartRel + count * 16 > v.GlyphLen - glyphRelOff then
            failwith "Truncated CmdBufView glyph entry"
        count, gBase + 8, gBase + posStartRel

    let cmdBufViewReadGlyphIds (v: CmdBufView) (glyphRelOff: int) : System.ReadOnlySpan<uint16> =
        let count, idAbs, _ = cbvGlyphSpans v glyphRelOff
        if count = 0 then System.ReadOnlySpan<uint16>.Empty
        else System.Runtime.InteropServices.MemoryMarshal.Cast<byte, uint16>(System.ReadOnlySpan<byte>(v.Bytes, idAbs, count * 2))

    let cmdBufViewReadGlyphPosXY (v: CmdBufView) (glyphRelOff: int) : System.ReadOnlySpan<float> =
        let count, _, posAbs = cbvGlyphSpans v glyphRelOff
        if count = 0 then System.ReadOnlySpan<float>.Empty
        else System.Runtime.InteropServices.MemoryMarshal.Cast<byte, float>(System.ReadOnlySpan<byte>(v.Bytes, posAbs, count * 16))

    let private cbvAuxBase (v: CmdBufView) (auxRelOff: int) (byteLen: int) : int =
        if byteLen = 0 then 0
        elif auxRelOff < 0 || byteLen < 0 || auxRelOff > v.AuxLen - byteLen || ((auxRelOff &&& 7) <> 0) then
            failwith "Invalid CmdBufView aux slice"
        else v.SlotOffset + v.AuxOff + auxRelOff

    let private cbvReadStops (opacity: float) (v: CmdBufView) (auxOff: int) (count: int) : GradientStop list =
        if count <= 0 then []
        else
            let b = cbvAuxBase v auxOff (count * 16)
            let mutable acc = []
            for i = count - 1 downto 0 do
                let p = b + i * 16
                let off = cbvF64 v.Bytes p
                let c = cbvApplyAlpha opacity (cbvColor (cbvU32 v.Bytes (p + 8)))
                acc <- { Offset = off; StopColor = c } :: acc
            acc

    let private cbvReadFilters (v: CmdBufView) (auxOff: int) (count: int) : Filter list =
        if count <= 0 then []
        else
            let b = cbvAuxBase v auxOff (count * 16)
            let mutable acc = []
            for i = count - 1 downto 0 do
                let p = b + i * 16
                let tag = int v.Bytes.[p]
                let valF = cbvF64 v.Bytes (p + 8)
                let f =
                    match tag with
                    | 0 -> Grayscale valF | 1 -> Sepia valF | 2 -> Brightness valF
                    | 3 -> Contrast valF | 4 -> Saturate valF | 5 -> Invert valF
                    | 6 -> OpacityFilter valF | 7 -> Blur (int valF) | 8 -> HueRotate valF
                    | _ -> failwithf "Invalid CmdBufView filter tag %d" tag
                acc <- f :: acc
            acc

    let private cbvReadDash (v: CmdBufView) (auxOff: int) (count: int) : float<px> list =
        if count <= 0 then []
        else
            let b = cbvAuxBase v auxOff (count * 8)
            let mutable acc = []
            for i = count - 1 downto 0 do
                acc <- (cbvF64 v.Bytes (b + i * 8)) * 1.0<px> :: acc
            acc

    let private cbvReadPoints (v: CmdBufView) (auxOff: int) (count: int) (close: bool) : PathSeg list =
        if count <= 0 then []
        else
            let b = cbvAuxBase v auxOff (count * 16)
            let mutable acc = if close then [ Close ] else []
            for i = count - 1 downto 1 do
                let p = b + i * 16
                acc <- LineTo(vec2 (cbvF64 v.Bytes p) (cbvF64 v.Bytes (p + 8))) :: acc
            MoveTo(vec2 (cbvF64 v.Bytes b) (cbvF64 v.Bytes (b + 8))) :: acc

    let private cbvRectPath (x: float) (y: float) (w: float) (h: float) : PathSeg list =
        [ MoveTo(vec2 x y); LineTo(vec2 (x + w) y); LineTo(vec2 (x + w) (y + h)); LineTo(vec2 x (y + h)); Close ]

    let private cbvGradFillPath x y w h (radius: float option) : PathSeg list =
        match radius with
        | Some r when r > 0.0 -> roundedRectPath (rect x y w h) (r * 1.0<px>)
        | _ -> cbvRectPath x y w h

    let private cbvLinearEndpoints x y w h angle =
        let radians = (angle - 90.0) * System.Math.PI / 180.0
        let cssRad = angle * System.Math.PI / 180.0
        let cx, cy = x + w / 2.0, y + h / 2.0
        let halfLen = (abs (w * sin cssRad) + abs (h * cos cssRad)) / 2.0
        vec2 (cx - halfLen * cos radians) (cy - halfLen * sin radians),
        vec2 (cx + halfLen * cos radians) (cy + halfLen * sin radians)

    let private cbvToBlendMode (mode: string) : BlendMode =
        match mode with
        | "normal" -> Normal | "multiply" -> Multiply | "screen" -> Screen | "overlay" -> Overlay
        | "darken" -> Darken | "lighten" -> Lighten | "color-dodge" -> ColorDodge | "color-burn" -> ColorBurn
        | "hard-light" -> HardLight | "soft-light" -> SoftLight | "difference" -> Difference | "exclusion" -> Exclusion
        | "hue" -> Hue | "saturation" -> Saturation | "color" -> ColorMode | "luminosity" -> Luminosity
        | _ ->
            match mode.Trim().ToLowerInvariant() with
            | "multiply" -> Multiply | "screen" -> Screen | "overlay" -> Overlay
            | "darken" -> Darken | "lighten" -> Lighten | "color-dodge" -> ColorDodge | "color-burn" -> ColorBurn
            | "hard-light" -> HardLight | "soft-light" -> SoftLight | "difference" -> Difference | "exclusion" -> Exclusion
            | "hue" -> Hue | "saturation" -> Saturation | "color" -> ColorMode | "luminosity" -> Luminosity
            | _ -> Normal

    let private cbvLuminanceToAlpha : PixelPass =
        fun w h src ->
            let count = w * h
            let dst = Array.zeroCreate<uint32> count
            for i = 0 to count - 1 do
                let p = src.[i]
                if (p >>> 24) <> 0u then
                    let r = float ((p >>> 16) &&& 0xFFu)
                    let g = float ((p >>> 8) &&& 0xFFu)
                    let b = float (p &&& 0xFFu)
                    dst.[i] <- uint32 (min 255 (max 0 (int (System.Math.Round(0.2126 * r + 0.7152 * g + 0.0722 * b))))) <<< 24
            dst

    let private cbvStickyDelta
        baseX baseY boxW boxH leftOpt rightOpt topOpt bottomOpt cbOpt portX portY portW portH sx sy =
        let dx =
            match leftOpt, rightOpt with
            | Some l, _ ->
                let desired = max 0.0 (portX + l - baseX + sx)
                match cbOpt with Some (cbX, _, cbW, _) -> min desired (max 0.0 (cbX + cbW - baseX - boxW)) | None -> desired
            | None, Some r ->
                let desired = min 0.0 (portX + portW - r - boxW - baseX + sx)
                match cbOpt with Some (cbX, _, _, _) -> max desired (min 0.0 (cbX - baseX)) | None -> desired
            | None, None -> 0.0
        let dy =
            match topOpt, bottomOpt with
            | Some t, _ ->
                let desired = max 0.0 (portY + t - baseY + sy)
                match cbOpt with Some (_, cbY, _, cbH) -> min desired (max 0.0 (cbY + cbH - baseY - boxH)) | None -> desired
            | None, Some b -> min 0.0 (portY + portH - b - boxH - baseY + sy)
            | None, None -> 0.0
        if abs dx > 0.5 || abs dy > 0.5 then dx, dy else 0.0, 0.0

    /// Flat-cursor blur padding query over a CmdBufView (O(1) skipping via ByteLen for non-blur ops).
    let rec maxBlurPadCmdBuf (v: CmdBufView) (startPos: int) (endPos: int) : int =
        let mutable pad = 0
        let mutable pos = startPos
        while pos < endPos do
            let hdr = cmdBufViewReadHeader v pos
            let p = pos + 8
            let nextPos = p + hdr.ByteLen
            let pPad =
                match hdr.OpCode with
                | 41 -> // DrawBoxShadow
                    let blur = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 48)
                    let rBlur = if blur <= 0.0 then 0 else max 1 (int (blur * 0.5))
                    rBlur * 3
                | 42 -> // DrawTextShadow
                    let blur = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 32)
                    let ox = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 16)
                    let oy = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 24)
                    int (ceil (max (abs ox) (abs oy))) + max 0 (int blur * 3)
                | 43 -> // DrawTextShadowGlyphs
                    let blur = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 24)
                    let ox = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 8)
                    let oy = cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p + 16)
                    int (ceil (max (abs ox) (abs oy))) + max 0 (int blur * 3)
                | 47 -> // SaveLayerWithFilters
                    let auxOff = cbvI32 v.Bytes (v.SlotOffset + v.CmdOff + p + 32)
                    let count = cbvI32 v.Bytes (v.SlotOffset + v.CmdOff + p + 36)
                    let mutable fp = 0
                    if count > 0 then
                        let b = cbvAuxBase v auxOff (count * 16)
                        for i = 0 to count - 1 do
                            let fpOff = b + i * 16
                            if int v.Bytes.[fpOff] = 7 then
                                fp <- max fp (max 0 (int (cbvF64 v.Bytes (fpOff + 8)) * 3))
                    fp
                | 48 -> // SaveLayerWithBlur
                    max 0 (int (cbvF64 v.Bytes (v.SlotOffset + v.CmdOff + p)) * 3)
                | 54 | 56 -> maxBlurPadCmdBuf v (p + 8) nextPos
                | 58 -> maxBlurPadCmdBuf v (p + 40) nextPos
                | CmdOpStaticGroupBegin -> maxBlurPadCmdBuf v (p + 8) nextPos
                | _ -> 0
            if pPad > pad then pad <- pPad
            pos <- nextPos
        pad

    /// Flat-cursor conservative scroll-blit eligibility & blur padding query over a CmdBufView.
    /// Preserves the Wave 19A `hasArcTo` StrokePath guard.
    let rec scrollBlurPadCmdBuf (v: CmdBufView) (startPos: int) (endPos: int) (parseSvgPath: string -> PathSeg list) : int voption =
        let mutable pad = 0
        let mutable ok = true
        let mutable pos = startPos
        while ok && pos < endPos do
            let hdr = cmdBufViewReadHeader v pos
            let p = pos + 8
            let nextPos = p + hdr.ByteLen
            let pBase = v.SlotOffset + v.CmdOff + p
            let res =
                match hdr.OpCode with
                | 34 -> // StrokePath — preserve Wave 19A hasArcTo guard
                    let pathOff = cbvI32 v.Bytes pBase
                    if hasArcTo (parseSvgPath (cmdBufViewReadPath v pathOff)) then ValueNone else ValueSome 0
                | 41 -> // DrawBoxShadow
                    let blur = cbvF64 v.Bytes (pBase + 48)
                    let rBlur = if blur <= 0.0 then 0 else max 1 (int (blur * 0.5))
                    if rBlur > 10000 then ValueNone else ValueSome (rBlur * 3)
                | 42 | 43 ->
                    let ox, oy, blur =
                        if hdr.OpCode = 42 then cbvF64 v.Bytes (pBase + 16), cbvF64 v.Bytes (pBase + 24), cbvF64 v.Bytes (pBase + 32)
                        else cbvF64 v.Bytes (pBase + 8), cbvF64 v.Bytes (pBase + 16), cbvF64 v.Bytes (pBase + 24)
                    let r = int blur
                    let off = int (ceil (max (abs ox) (abs oy)))
                    if r > 10000 || off > 100000 || off + max 0 r * 3 > 100000 then ValueNone
                    else ValueSome (off + max 0 r * 3)
                | 47 ->
                    let auxOff = cbvI32 v.Bytes (pBase + 32)
                    let count = cbvI32 v.Bytes (pBase + 36)
                    let mutable fp = 0
                    let mutable fOk = true
                    if count > 0 then
                        let b = cbvAuxBase v auxOff (count * 16)
                        for i = 0 to count - 1 do
                            let fpOff = b + i * 16
                            if int v.Bytes.[fpOff] = 7 then
                                let r = int (cbvF64 v.Bytes (fpOff + 8))
                                let add = max 0 r * 3
                                if r > 10000 || fp + add > 100000 then fOk <- false else fp <- fp + add
                    if fOk then ValueSome fp else ValueNone
                | 48 ->
                    let r = int (cbvF64 v.Bytes pBase)
                    if r > 10000 then ValueNone else ValueSome (max 0 r * 3)
                | 54 | 58 -> ValueNone
                | 56 | 57 -> ValueNone // luminance mask / backdrop filter disable scroll-blit
                | CmdOpStaticGroupBegin -> scrollBlurPadCmdBuf v (p + 8) nextPos parseSvgPath
                | _ -> ValueSome 0
            match res with
            | ValueNone -> ok <- false
            | ValueSome rv -> if rv > pad then pad <- rv
            pos <- nextPos
        if ok then ValueSome pad else ValueNone

    type private CbvState =
        { mutable FillColor: Color
          mutable StrokeColor: Color
          mutable LineWidth: float
          mutable StrokeCap: LineCap
          mutable StrokeJoin: LineJoin
          mutable DashArray: float<px> list
          mutable DashOffset: float<px>
          mutable Opacity: float
          mutable FontSize: float }

    let private cbvDefaultState () =
        { FillColor = Color.black; StrokeColor = Color.black; LineWidth = 1.0
          StrokeCap = Butt; StrokeJoin = Miter; DashArray = []; DashOffset = 0.0<px>
          Opacity = 1.0; FontSize = 16.0 }

    let private cbvCopyState (s: CbvState) =
        { FillColor = s.FillColor; StrokeColor = s.StrokeColor; LineWidth = s.LineWidth
          StrokeCap = s.StrokeCap; StrokeJoin = s.StrokeJoin; DashArray = s.DashArray
          DashOffset = s.DashOffset; Opacity = s.Opacity; FontSize = s.FontSize }

    type private CbvScope =
        | CbvSaved of CbvState * Matrix3x2
        | CbvScroll of prevMatrix: Matrix3x2
        | CbvRectClip of targetFb: Framebuffer * savedMatrix: Matrix3x2 * savedState: CbvState * cx: int * cy: int * empty: bool
        | CbvMaskClip of targetFb: Framebuffer * savedMatrix: Matrix3x2 * savedState: CbvState * contours: (float * float) list list * fillRule: FillRule * empty: bool
        | CbvMaskLayer of targetFb: Framebuffer * maskFb: Framebuffer * savedMatrix: Matrix3x2 * savedState: CbvState
        | CbvFilterLayer of targetFb: Framebuffer * filters: Filter list * savedMatrix: Matrix3x2
        | CbvBlendLayer of targetFb: Framebuffer * mode: BlendMode * savedMatrix: Matrix3x2

    /// Executes a flat "DSL1" CmdBufView range directly into `initialFb`.
    /// Zero DrawOp list, zero ScrollNode tree, zero Cmd list allocations on the hot path.
    let rec private dispatchCmdBufRange
        (initialFb: Framebuffer)
        (initialMatrix: Matrix3x2)
        (aaSamples: int)
        (scrollX: float)
        (scrollY: float)
        (zoom: float)
        (v: CmdBufView)
        (hooks: CmdBufHooks)
        (startPos: int)
        (endPos: int)
        (depth: int) : unit =
        if depth >= 128 then failwith "CmdBufView nesting limit exceeded"
        let mutable fb = initialFb
        let mutable m = initialMatrix
        let mutable state = cbvDefaultState ()
        let mutable scopes : CbvScope list = []
        let mutable lastFontFace = -1
        let mutable lastFontWeight = -1
        let mutable lastFontSize = System.Double.NaN
        let mutable lastFontData = Unchecked.defaultof<Text.FontData>
        let mutable lastVarInfo : (float * (int -> PathSeg list)) option = None
        let pathCache = Dictionary<int, PathSeg list * (float * float * float * float) option>()
        let sx = max 0.0 scrollX
        let sy = max 0.0 scrollY
        let cmdBase = v.SlotOffset + v.CmdOff
        let bytes = v.Bytes

        let inline getPath (pathOff: int) =
            let mutable cached = ([], None)
            if pathCache.TryGetValue(pathOff, &cached) then cached
            else
                let entry = hooks.ParseSvgPath (cmdBufViewReadPath v pathOff)
                pathCache.[pathOff] <- entry
                entry

        let inline lookupFont face weight size =
            if face = lastFontFace && weight = lastFontWeight && size = lastFontSize then
                lastFontData, lastVarInfo
            else
                let f, vi = hooks.ResolveFont face weight size
                lastFontFace <- face
                lastFontWeight <- weight
                lastFontSize <- size
                lastFontData <- f
                lastVarInfo <- vi
                f, vi

        let inline strokeStyle () : StrokeStyle =
            { Width = state.LineWidth * 1.0<px>
              Cap = state.StrokeCap
              Join = state.StrokeJoin
              Paint = Solid (cbvApplyAlpha state.Opacity state.StrokeColor)
              DashArray = state.DashArray
              DashOffset = state.DashOffset
              MiterLimit = 4.0 }

        let inline isPureTranslate (mx: Matrix3x2) =
            mx.M11 = 1.0 && mx.M12 = 0.0 && mx.M21 = 0.0 && mx.M22 = 1.0

        let mutable pos = startPos
        while pos < endPos do
            let hdr = cmdBufViewReadHeader v pos
            let p = pos + 8
            let nextPos = p + hdr.ByteLen
            let pBase = cmdBase + p
            if nextPos > endPos then failwith "Truncated CmdBufView nested command"
            match hdr.OpCode with
            | 0 -> // Save
                scopes <- CbvSaved (cbvCopyState state, m) :: scopes
            | 1 | 16 | 50 -> // Restore / RestoreClip / RestoreLayer
                let mutable unwinding = true
                while unwinding do
                    match scopes with
                    | CbvScroll pm :: rest -> m <- pm; scopes <- rest
                    | _ -> unwinding <- false
                match scopes with
                | CbvSaved (s, pm) :: rest ->
                    state <- s; m <- pm; scopes <- rest
                | CbvScroll pm :: rest ->
                    m <- pm; scopes <- rest
                | CbvRectClip (prevFb, pm, ps, cx, cy, empty) :: rest ->
                    if not empty then restoreRegion prevFb cx cy fb
                    fb <- prevFb; m <- pm; state <- ps; scopes <- rest
                | CbvMaskClip (prevFb, pm, ps, contours, fillRule, empty) :: rest ->
                    if not empty then
                        binarySpans prevFb.W prevFb.H contours fillRule (fun row left right ->
                            let sIdx = row * prevFb.W + left
                            Framebuffer.blit fb sIdx prevFb sIdx (right - left + 1))
                        releaseTempFb fb
                    fb <- prevFb; m <- pm; state <- ps; scopes <- rest
                | CbvMaskLayer (prevFb, maskFb, pm, ps) :: rest ->
                    let tpx = fb.Pixels
                    let mpx = maskFb.Pixels
                    let fpx = prevFb.Pixels
                    for i = 0 to prevFb.Px.Length - 1 do
                        let sc = tpx.[i]
                        if (sc >>> 24) <> 0u then
                            let ma = Pixel.a mpx.[i]
                            if ma = 255uy then fpx.[i] <- blendPx sc fpx.[i]
                            elif ma > 0uy then
                                let sc' = applyOpacity sc (float ma / 255.0)
                                if (sc' >>> 24) <> 0u then fpx.[i] <- blendPx sc' fpx.[i]
                    releaseTempFb fb
                    releaseTempFb maskFb
                    fb <- prevFb; m <- pm; state <- ps; scopes <- rest
                | CbvFilterLayer (prevFb, filters, pm) :: rest ->
                    compositeFilteredLayer prevFb filters fb
                    releaseTempFb fb
                    fb <- prevFb; m <- pm; scopes <- rest
                | CbvBlendLayer (prevFb, mode, pm) :: rest ->
                    let tpx = fb.Pixels
                    let fpx = prevFb.Pixels
                    for i = 0 to prevFb.Px.Length - 1 do
                        let sc = tpx.[i]
                        if Pixel.a sc > 0uy then fpx.[i] <- blendWithMode mode sc fpx.[i]
                    releaseTempFb fb
                    fb <- prevFb; m <- pm; scopes <- rest
                | [] -> ()
            | 2 -> // Translate
                m <- Matrix3x2.multiply (Matrix3x2.translate (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8))) m
            | 3 -> // Rotate
                m <- Matrix3x2.multiply (Matrix3x2.rotate (cbvF64 bytes pBase * System.Math.PI / 180.0)) m
            | 4 -> // Scale
                m <- Matrix3x2.multiply (Matrix3x2.scale (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8))) m
            | 5 -> // Skew
                let tx = System.Math.Tan(cbvF64 bytes pBase * System.Math.PI / 180.0)
                let ty = System.Math.Tan(cbvF64 bytes (pBase + 8) * System.Math.PI / 180.0)
                m <- Matrix3x2.multiply { M11 = 1.0; M12 = ty; M21 = tx; M22 = 1.0; DX = 0.0; DY = 0.0 } m
            | 6 -> // ConcatMatrix
                let cm = { M11 = cbvF64 bytes pBase; M12 = cbvF64 bytes (pBase + 8); M21 = cbvF64 bytes (pBase + 16)
                           M22 = cbvF64 bytes (pBase + 24); DX = cbvF64 bytes (pBase + 32); DY = cbvF64 bytes (pBase + 40) }
                m <- Matrix3x2.multiply cm m
            | 7 -> state.FillColor <- cbvColor (cbvU32 bytes pBase)
            | 8 -> state.StrokeColor <- cbvColor (cbvU32 bytes pBase)
            | 9 -> state.LineWidth <- cbvF64 bytes pBase
            | 10 ->
                let cap = cmdBufViewReadString v (cbvI32 bytes pBase)
                state.StrokeCap <- match cap with "round" -> Round | "square" -> Square | _ -> Butt
            | 11 ->
                let join = cmdBufViewReadString v (cbvI32 bytes pBase)
                state.StrokeJoin <- match join with "round" -> RoundJoin | "bevel" -> Bevel | _ -> Miter
            | 12 ->
                state.DashOffset <- (cbvF64 bytes pBase) * 1.0<px>
                state.DashArray <- cbvReadDash v (cbvI32 bytes (pBase + 8)) (cbvI32 bytes (pBase + 12))
            | 13 ->
                state.Opacity <- state.Opacity * max 0.0 (min 1.0 (cbvF64 bytes pBase))
            | 14 -> // SaveClip (fast axis-aligned rect path, zero PathSeg alloc)
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                if w <= 0.0 || h <= 0.0 then
                    scopes <- CbvRectClip (fb, m, cbvCopyState state, 0, 0, true) :: scopes
                elif isPureTranslate m then
                    let cx = int (floor (x + m.DX))
                    let cy = int (floor (y + m.DY))
                    let cw = int (ceil (x + w + m.DX)) - cx
                    let ch = int (ceil (y + h + m.DY)) - cy
                    let cx' = max 0 cx
                    let cy' = max 0 cy
                    let cw' = max 0 (min fb.W (cx + cw) - cx')
                    let ch' = max 0 (min fb.H (cy + ch) - cy')
                    if cw' > 0 && ch' > 0 then
                        let tmp = copyRegion fb cx' cy' cw' ch'
                        let prevFb, prevM = fb, m
                        fb <- tmp
                        m <- { m with DX = m.DX - float cx'; DY = m.DY - float cy' }
                        scopes <- CbvRectClip (prevFb, prevM, cbvCopyState state, cx', cy', false) :: scopes
                    else
                        scopes <- CbvRectClip (fb, m, cbvCopyState state, 0, 0, true) :: scopes
                else
                    let segs' = cbvRectPath x y w h |> List.map (transformPathSeg m)
                    let contours = flattenPath segs'
                    let tmp = copyRegion fb 0 0 fb.W fb.H
                    let prevFb = fb
                    fb <- tmp
                    scopes <- CbvMaskClip (prevFb, m, cbvCopyState state, contours, NonZero, false) :: scopes
            | 15 -> // SaveClipPath
                let segs, bounds = getPath (cbvI32 bytes pBase)
                if bounds.IsNone then
                    scopes <- CbvRectClip (fb, m, cbvCopyState state, 0, 0, true) :: scopes
                else
                    let segs' = if m = Matrix3x2.identity then segs else segs |> List.map (transformPathSeg m)
                    let contours = flattenPath segs'
                    let tmp = copyRegion fb 0 0 fb.W fb.H
                    let prevFb = fb
                    fb <- tmp
                    scopes <- CbvMaskClip (prevFb, m, cbvCopyState state, contours, NonZero, false) :: scopes
            | 17 -> // FillRect (direct zero-Cmd fast path)
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let c = cbvApplyAlpha state.Opacity state.FillColor
                if c.A > 0uy && w > 0.0 && h > 0.0 then
                    if isPureTranslate m then fillRect fb (rect (x + m.DX) (y + m.DY) w h) c
                    else dispatchWithTransformAA fb m aaSamples (FillRect (rect x y w h, c))
            | 18 -> // StrokeRect
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                dispatchWithTransformAA fb m aaSamples (StrokeRect (rect x y w h, cbvApplyAlpha state.Opacity state.StrokeColor, state.LineWidth * 1.0<px>))
            | 19 -> // FillRoundRect (direct zero-Cmd fast path)
                let x, y, w, h, r = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24), cbvF64 bytes (pBase + 32)
                let c = cbvApplyAlpha state.Opacity state.FillColor
                if c.A > 0uy && w > 0.0 && h > 0.0 then
                    if isPureTranslate m then fillRoundedRectFast fb (x + m.DX) (y + m.DY) w h r c
                    else dispatchWithTransformAA fb m aaSamples (FillRoundedRect (rect x y w h, r * 1.0<px>, c))
            | 20 -> // FillRoundRectPerCorner (direct zero-Cmd fast path)
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let tl, tr, br, bl = cbvF64 bytes (pBase + 32), cbvF64 bytes (pBase + 40), cbvF64 bytes (pBase + 48), cbvF64 bytes (pBase + 56)
                let c = cbvApplyAlpha state.Opacity state.FillColor
                if c.A > 0uy && w > 0.0 && h > 0.0 then
                    if isPureTranslate m then fillRoundedRect4Fast fb (x + m.DX) (y + m.DY) w h tl tr br bl c
                    else dispatchWithTransformAA fb m aaSamples (FillRoundedRect4 (rect x y w h, tl * 1.0<px>, tr * 1.0<px>, br * 1.0<px>, bl * 1.0<px>, c))
            | 21 -> // StrokeRoundRect
                let x, y, w, h, r = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24), cbvF64 bytes (pBase + 32)
                dispatchWithTransformAA fb m aaSamples (StrokeRoundedRect (rect x y w h, r * 1.0<px>, strokeStyle ()))
            | 22 -> // DrawLine
                let x1, y1, x2, y2 = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let c = cbvApplyAlpha state.Opacity state.StrokeColor
                match hdr.Flags &&& 7 with
                | 0 -> dispatchWithTransformAA fb m aaSamples (Line (vec2 x1 y1, vec2 x2 y2, c, state.LineWidth * 1.0<px>))
                | 1 ->
                    let st = { strokeStyle () with DashArray = [ 10.0<px>; 5.0<px> ]; MiterLimit = 10.0 }
                    dispatchWithTransformAA fb m aaSamples (StrokePath ([MoveTo(vec2 x1 y1); LineTo(vec2 x2 y2)], st))
                | 2 ->
                    let st = { strokeStyle () with DashArray = [ 2.0<px>; 3.0<px> ]; MiterLimit = 10.0 }
                    dispatchWithTransformAA fb m aaSamples (StrokePath ([MoveTo(vec2 x1 y1); LineTo(vec2 x2 y2)], st))
                | 3 ->
                    let gap = state.LineWidth
                    dispatchWithTransformAA fb m aaSamples (Line (vec2 x1 y1, vec2 x2 y2, c, state.LineWidth * 1.0<px>))
                    if abs (y2 - y1) < 0.1 then dispatchWithTransformAA fb m aaSamples (Line (vec2 x1 (y1 + gap), vec2 x2 (y2 + gap), c, state.LineWidth * 1.0<px>))
                    else dispatchWithTransformAA fb m aaSamples (Line (vec2 (x1 + gap) y1, vec2 (x2 + gap) y2, c, state.LineWidth * 1.0<px>))
                | _ ->
                    let segs = [
                        yield MoveTo(vec2 x1 y1)
                        let mutable xPos = x1
                        let mutable up = true
                        while xPos < x2 do
                            let nextX = min (xPos + 3.0) x2
                            yield QuadTo(vec2 (xPos + 1.5) (y1 + (if up then -2.0 else 2.0)), vec2 nextX y1)
                            xPos <- nextX; up <- not up ]
                    dispatchWithTransformAA fb m aaSamples (StrokePath (segs, strokeStyle ()))
            | 23 -> // FillCircle
                dispatchWithTransformAA fb m aaSamples (FillCircle (vec2 (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)), (cbvF64 bytes (pBase + 16)) * 1.0<px>, cbvApplyAlpha state.Opacity state.FillColor))
            | 24 -> // StrokeCircle
                let r = cbvF64 bytes (pBase + 16)
                dispatchWithTransformAA fb m aaSamples (StrokePath (ellipsePath (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)) r r, strokeStyle ()))
            | 25 -> // FillEllipse
                dispatchWithTransformAA fb m aaSamples (FillPath (ellipsePath (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)) (cbvF64 bytes (pBase + 16)) (cbvF64 bytes (pBase + 24)), Solid (cbvApplyAlpha state.Opacity state.FillColor), EvenOdd))
            | 26 -> // StrokeEllipse
                dispatchWithTransformAA fb m aaSamples (StrokePath (ellipsePath (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)) (cbvF64 bytes (pBase + 16)) (cbvF64 bytes (pBase + 24)), strokeStyle ()))
            | 27 -> dispatchWithTransformAA fb m aaSamples (FillPath (cbvReadPoints v (cbvI32 bytes pBase) (cbvI32 bytes (pBase + 4)) true, Solid (cbvApplyAlpha state.Opacity state.FillColor), NonZero))
            | 28 -> dispatchWithTransformAA fb m aaSamples (StrokePath (cbvReadPoints v (cbvI32 bytes pBase) (cbvI32 bytes (pBase + 4)) true, strokeStyle ()))
            | 29 -> dispatchWithTransformAA fb m aaSamples (StrokePath (cbvReadPoints v (cbvI32 bytes pBase) (cbvI32 bytes (pBase + 4)) false, strokeStyle ()))
            | 30 -> // FillPath
                let segs, _ = getPath (cbvI32 bytes pBase)
                let rule = if (hdr.Flags &&& 1) = 0 then NonZero else EvenOdd
                dispatchWithTransformAA fb m aaSamples (FillPath (segs, Solid (cbvApplyAlpha state.Opacity state.FillColor), rule))
            | 31 -> // FillPathWithLinearGradient
                let segs, _ = getPath (cbvI32 bytes (pBase + 32))
                let rule = if (hdr.Flags &&& 1) = 0 then NonZero else EvenOdd
                let spread = if (hdr.Flags &&& 2) <> 0 then Repeat else Pad
                let stops = cbvReadStops state.Opacity v (cbvI32 bytes (pBase + 36)) (cbvI32 bytes (pBase + 40))
                dispatchWithTransformAA fb m aaSamples (FillPath (segs, LinearGradient (vec2 (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)), vec2 (cbvF64 bytes (pBase + 16)) (cbvF64 bytes (pBase + 24)), stops, spread), rule))
            | 32 -> // FillPathWithRadialGradient
                let segs, _ = getPath (cbvI32 bytes (pBase + 40))
                let rule = if (hdr.Flags &&& 1) = 0 then NonZero else EvenOdd
                let spread = if (hdr.Flags &&& 2) <> 0 then Repeat else Pad
                let stops = cbvReadStops state.Opacity v (cbvI32 bytes (pBase + 44)) (cbvI32 bytes (pBase + 48))
                dispatchWithTransformAA fb m aaSamples (FillPath (segs, FocalRadialGradient (vec2 (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)), (cbvF64 bytes (pBase + 16)) * 1.0<px>, vec2 (cbvF64 bytes (pBase + 24)) (cbvF64 bytes (pBase + 32)), stops, spread), rule))
            | 33 -> // FillPathWithConicGradient
                let segs, _ = getPath (cbvI32 bytes (pBase + 24))
                let rule = if (hdr.Flags &&& 1) = 0 then NonZero else EvenOdd
                let spread = if (hdr.Flags &&& 2) <> 0 then Repeat else Pad
                let stops = cbvReadStops state.Opacity v (cbvI32 bytes (pBase + 28)) (cbvI32 bytes (pBase + 32))
                dispatchWithTransformAA fb m aaSamples (FillPath (segs, ConicGradient (vec2 (cbvF64 bytes (pBase + 8)) (cbvF64 bytes (pBase + 16)), (cbvF64 bytes pBase - 90.0) * System.Math.PI / 180.0, stops, spread), rule))
            | 34 -> // StrokePath
                let segs, _ = getPath (cbvI32 bytes pBase)
                dispatchWithTransformAA fb m aaSamples (StrokePath (segs, strokeStyle ()))
            | 35 -> // FillText
                let text = cmdBufViewReadString v (cbvI32 bytes (pBase + 16))
                let runs = Text.layout (hooks.GetDefaultFont ()) state.FontSize text
                drawGlyphs fb m aaSamples (vec2 (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8))) runs (Solid (cbvApplyAlpha state.Opacity state.FillColor))
            | 36 -> // DrawGlyphs (direct ReadOnlySpan read + direct drawGlyphs call)
                let fontSize = cbvF64 bytes pBase
                let gOff = cbvI32 bytes (pBase + 8)
                let face = cbvI32 bytes (pBase + 12)
                let weight = cbvI32 bytes (pBase + 16)
                let color = cbvApplyAlpha state.Opacity state.FillColor
                let font, varInfo = lookupFont face weight fontSize
                let idsSpan = cmdBufViewReadGlyphIds v gOff
                let posSpan = cmdBufViewReadGlyphPosXY v gOff
                let count = idsSpan.Length
                match varInfo with
                | Some (upem, outline) when count > 0 ->
                    let scale = fontSize / upem
                    let segs = ResizeArray<PathSeg>()
                    for i = 0 to count - 1 do
                        let gx, gy = posSpan.[i * 2], posSpan.[i * 2 + 1]
                        for seg in outline (int idsSpan.[i]) do
                            segs.Add(Text.translatePathSeg gx gy scale seg)
                    dispatchWithTransformAA fb m aaSamples (FillPath (Seq.toList segs, Solid color, NonZero))
                | _ when count > 0 ->
                    drawGlyphsSpan fb m aaSamples font fontSize idsSpan posSpan color
                | _ -> ()
            | 37 -> // SetFont
                state.FontSize <- cbvF64 bytes pBase
            | 38 | 39 -> // DrawImage / DrawImageNearest
                if state.Opacity > 0.0 then
                    let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                    let iw, ih, handle = cbvI32 bytes (pBase + 32), cbvI32 bytes (pBase + 36), cbvI32 bytes (pBase + 40)
                    let srcFb = hooks.ResolveImage handle iw ih
                    let imgCmd = DrawImage (srcFb, rect 0.0 0.0 (float iw) (float ih), rect x y w h, hdr.OpCode = 38)
                    if state.Opacity < 1.0 then dispatchWithTransformAA fb m aaSamples (Filtered ([ OpacityFilter state.Opacity ], [ imgCmd ]))
                    else dispatchWithTransformAA fb m aaSamples imgCmd
            | 40 -> // DrawImageRegion
                if state.Opacity > 0.0 then
                    let dx, dy, dw, dh = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                    let sxR, syR, swR, shR = cbvF64 bytes (pBase + 32), cbvF64 bytes (pBase + 40), cbvF64 bytes (pBase + 48), cbvF64 bytes (pBase + 56)
                    let iw, ih, handle = cbvI32 bytes (pBase + 64), cbvI32 bytes (pBase + 68), cbvI32 bytes (pBase + 72)
                    let srcFb = hooks.ResolveImage handle iw ih
                    let imgCmd = DrawImage (srcFb, rect sxR syR swR shR, rect dx dy dw dh, true)
                    if state.Opacity < 1.0 then dispatchWithTransformAA fb m aaSamples (Filtered ([ OpacityFilter state.Opacity ], [ imgCmd ]))
                    else dispatchWithTransformAA fb m aaSamples imgCmd
            | 41 -> // DrawBoxShadow
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let ox, oy, blur, spread = cbvF64 bytes (pBase + 32), cbvF64 bytes (pBase + 40), cbvF64 bytes (pBase + 48), cbvF64 bytes (pBase + 56)
                let inset = (hdr.Flags &&& 1) <> 0
                let radius = if (hdr.Flags &&& 2) <> 0 then Some (cbvF64 bytes (pBase + 64)) else None
                let c = cbvApplyAlpha state.Opacity (cbvColor (cbvU32 bytes (pBase + 72)))
                let rBlur = if blur <= 0.0 then 0 else max 1 (int (blur * 0.5))
                if not inset && w > 0.0 && h > 0.0 then
                    let clampR r bw bh = max 0.0 (min r (min bw bh / 2.0))
                    let pad = abs ox + abs oy + float rBlur * 3.0 + max 0.0 spread + 8.0
                    let outer = cbvRectPath (x - pad) (y - pad) (w + 2.0 * pad) (h + 2.0 * pad)
                    let inner = cbvGradFillPath x y w h (radius |> Option.map (fun r -> clampR r w h))
                    let sh = BoxShadow (rect x y w h, ox, oy, rBlur, spread * 1.0<px>, c, false, radius |> Option.map (fun r -> r * 1.0<px>))
                    dispatchWithTransformAA fb m aaSamples (Clip (outer @ inner, EvenOdd, [ sh ]))
                else
                    dispatchWithTransformAA fb m aaSamples (BoxShadow (rect x y w h, ox, oy, rBlur, spread * 1.0<px>, c, inset, radius |> Option.map (fun r -> r * 1.0<px>)))
            | 42 -> // DrawTextShadow
                let text = cmdBufViewReadString v (cbvI32 bytes (pBase + 40))
                let c = cbvApplyAlpha state.Opacity (cbvColor (cbvU32 bytes (pBase + 44)))
                let runs = Text.layout (hooks.GetDefaultFont ()) state.FontSize text
                dispatchWithTransformAA fb m aaSamples (Filtered ([ DropShadow (cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24), int (cbvF64 bytes (pBase + 32)), c) ], [ DrawGlyphs (vec2 (cbvF64 bytes pBase) (cbvF64 bytes (pBase + 8)), runs, Solid c) ]))
            | 43 -> // DrawTextShadowGlyphs
                let fontSize = cbvF64 bytes pBase
                let ox, oy, blur = cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let gOff = cbvI32 bytes (pBase + 32)
                let face, weight = cbvI32 bytes (pBase + 36), cbvI32 bytes (pBase + 40)
                let c = cbvApplyAlpha state.Opacity (cbvColor (cbvU32 bytes (pBase + 44)))
                let font, varInfo = lookupFont face weight fontSize
                let idsSpan = cmdBufViewReadGlyphIds v gOff
                let posSpan = cmdBufViewReadGlyphPosXY v gOff
                let count = idsSpan.Length
                match varInfo with
                | Some (upem, outline) when count > 0 ->
                    let scale = fontSize / upem
                    let segs = ResizeArray<PathSeg>()
                    for i = 0 to count - 1 do
                        let gx, gy = posSpan.[i * 2], posSpan.[i * 2 + 1]
                        for seg in outline (int idsSpan.[i]) do
                            segs.Add(Text.translatePathSeg gx gy scale seg)
                    dispatchWithTransformAA fb m aaSamples (Filtered ([ DropShadow (ox, oy, int blur, c) ], [ FillPath (Seq.toList segs, Solid c, NonZero) ]))
                | _ when count > 0 ->
                    let glyphs = Array.zeroCreate<Text.PositionedGlyph> count
                    for i = 0 to count - 1 do
                        glyphs.[i] <- { GlyphId = int idsSpan.[i]; X = posSpan.[i * 2]; Y = posSpan.[i * 2 + 1]; XAdv = 0.0 }
                    let run : Text.GlyphRun = { Font = font; FontSize = fontSize; Glyphs = glyphs; Direction = Rbt.Shaper.Shaper.LeftToRight }
                    dispatchWithTransformAA fb m aaSamples (Filtered ([ DropShadow (ox, oy, int blur, c) ], [ DrawGlyphs (vec2 0.0 0.0, [run], Solid c) ]))
                | _ -> ()
            | 44 -> // FillLinearGradient
                let x, y, w, h, angle = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24), cbvF64 bytes (pBase + 32)
                let radius = if (hdr.Flags &&& 1) <> 0 then Some (cbvF64 bytes (pBase + 40)) else None
                let spread = if (hdr.Flags &&& 2) <> 0 then Repeat else Pad
                let stops = cbvReadStops state.Opacity v (cbvI32 bytes (pBase + 48)) (cbvI32 bytes (pBase + 52))
                let p0, p1 = cbvLinearEndpoints x y w h angle
                dispatchWithTransformAA fb m aaSamples (FillPath (cbvGradFillPath x y w h radius, LinearGradient (p0, p1, stops, spread), NonZero))
            | 45 -> // FillRadialGradient
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let cx, cy, rx = cbvF64 bytes (pBase + 32), cbvF64 bytes (pBase + 40), cbvF64 bytes (pBase + 48)
                let radius = if (hdr.Flags &&& 1) <> 0 then Some (cbvF64 bytes (pBase + 64)) else None
                let spread = if (hdr.Flags &&& 2) <> 0 then Repeat else Pad
                let stops = cbvReadStops state.Opacity v (cbvI32 bytes (pBase + 72)) (cbvI32 bytes (pBase + 76))
                dispatchWithTransformAA fb m aaSamples (FillPath (cbvGradFillPath x y w h radius, RadialGradient (vec2 cx cy, (max 0.0 rx) * 1.0<px>, stops, spread), NonZero))
            | 46 -> // FillConicGradient
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let angle, atX, atY = cbvF64 bytes (pBase + 32), cbvF64 bytes (pBase + 40), cbvF64 bytes (pBase + 48)
                let radius = if (hdr.Flags &&& 1) <> 0 then Some (cbvF64 bytes (pBase + 56)) else None
                let stops = cbvReadStops state.Opacity v (cbvI32 bytes (pBase + 64)) (cbvI32 bytes (pBase + 68))
                dispatchWithTransformAA fb m aaSamples (FillPath (cbvGradFillPath x y w h radius, ConicGradient (vec2 (x + w * atX / 100.0) (y + h * atY / 100.0), (angle - 90.0) * System.Math.PI / 180.0, stops, Pad), NonZero))
            | 47 -> // SaveLayerWithFilters
                let filters = cbvReadFilters v (cbvI32 bytes (pBase + 32)) (cbvI32 bytes (pBase + 36))
                let tmp = getTempFb fb.W fb.H
                scopes <- CbvFilterLayer (fb, filters, m) :: scopes
                fb <- tmp
            | 48 -> // SaveLayerWithBlur
                let filters = [ Blur (int (cbvF64 bytes pBase)) ]
                let tmp = getTempFb fb.W fb.H
                scopes <- CbvFilterLayer (fb, filters, m) :: scopes
                fb <- tmp
            | 49 -> // FillPathWithPattern
                let pwF, phF = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8)
                let segs, _ = getPath (cbvI32 bytes (pBase + 16))
                let pw, ph = max 1 (int (System.Math.Round pwF)), max 1 (int (System.Math.Round phF))
                let patFb = rentFb true pw ph
                dispatchCmdBufRange patFb Matrix3x2.identity aaSamples 0.0 0.0 zoom v hooks (p + 24) nextPos (depth + 1)
                let sxP = if float pw > 0.0 then pwF / float pw else 1.0
                let syP = if float ph > 0.0 then phF / float ph else 1.0
                let patM = if abs (sxP - 1.0) > 1e-4 || abs (syP - 1.0) > 1e-4 then Matrix3x2.scale sxP syP else Matrix3x2.identity
                dispatchWithTransformAA fb m aaSamples (FillPath (segs, TilingPaint (patFb, patM, Repeat, Repeat), if (hdr.Flags &&& 1) = 0 then NonZero else EvenOdd))
                releaseTempFb patFb
            | 51 -> // SaveClipPathUnion
                let auxOff = cbvI32 bytes pBase
                let count = cbvI32 bytes (pBase + 4)
                let maskFb = getTempFb fb.W fb.H
                if count > 0 then
                    let b = cbvAuxBase v auxOff (count * 56)
                    for i = 0 to count - 1 do
                        let fp = b + i * 56
                        let segs, _ = getPath (cbvI32 bytes fp)
                        let rule = if (cbvI32 bytes (fp + 4) &&& 1) = 0 then NonZero else EvenOdd
                        let fm = { M11 = cbvF64 bytes (fp + 8); M12 = cbvF64 bytes (fp + 16); M21 = cbvF64 bytes (fp + 24)
                                   M22 = cbvF64 bytes (fp + 32); DX = cbvF64 bytes (fp + 40); DY = cbvF64 bytes (fp + 48) }
                        dispatchWithTransformAA maskFb (Matrix3x2.multiply fm m) aaSamples (FillPath (segs, Solid Color.white, rule))
                let tmp = getTempFb fb.W fb.H
                scopes <- CbvMaskLayer (fb, maskFb, m, cbvCopyState state) :: scopes
                fb <- tmp
            | 52 -> // TranslateViewportFixed
                scopes <- CbvScroll m :: scopes
                if sx <> 0.0 || sy <> 0.0 then m <- Matrix3x2.multiply (Matrix3x2.translate sx sy) m
            | 53 -> // TranslateViewportSticky
                let f = hdr.Flags
                let baseX, baseY, boxW, boxH = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let lOpt = if (f &&& 1) <> 0 then Some (cbvF64 bytes (pBase + 32)) else None
                let rOpt = if (f &&& 2) <> 0 then Some (cbvF64 bytes (pBase + 40)) else None
                let tOpt = if (f &&& 4) <> 0 then Some (cbvF64 bytes (pBase + 48)) else None
                let bOpt = if (f &&& 8) <> 0 then Some (cbvF64 bytes (pBase + 56)) else None
                let cbOpt = if (f &&& 16) <> 0 then Some (cbvF64 bytes (pBase + 64), cbvF64 bytes (pBase + 72), cbvF64 bytes (pBase + 80), cbvF64 bytes (pBase + 88)) else None
                let px, py, pw, ph = cbvF64 bytes (pBase + 96), cbvF64 bytes (pBase + 104), cbvF64 bytes (pBase + 112), cbvF64 bytes (pBase + 120)
                let dx, dy = cbvStickyDelta baseX baseY boxW boxH lOpt rOpt tOpt bOpt cbOpt px py pw ph sx sy
                scopes <- CbvScroll m :: scopes
                if dx <> 0.0 || dy <> 0.0 then m <- Matrix3x2.multiply (Matrix3x2.translate dx dy) m
            | 54 -> // SaveMask
                let maskFb = getTempFb fb.W fb.H
                dispatchCmdBufRange maskFb m aaSamples 0.0 0.0 zoom v hooks (p + 8) nextPos (depth + 1)
                let tmp = getTempFb fb.W fb.H
                scopes <- CbvMaskLayer (fb, maskFb, m, cbvCopyState state) :: scopes
                fb <- tmp
            | 55 -> // SaveBlendMode
                let mode = cbvToBlendMode (cmdBufViewReadString v (cbvI32 bytes pBase))
                let tmp = getTempFb fb.W fb.H
                scopes <- CbvBlendLayer (fb, mode, m) :: scopes
                fb <- tmp
            | 56 -> // SaveMaskLuminance
                let rawFb = getTempFb fb.W fb.H
                dispatchCmdBufRange rawFb m aaSamples 0.0 0.0 zoom v hooks (p + 8) nextPos (depth + 1)
                let maskFb = getTempFb fb.W fb.H
                compositeFilteredLayer maskFb [ Custom cbvLuminanceToAlpha ] rawFb
                releaseTempFb rawFb
                let tmp = getTempFb fb.W fb.H
                scopes <- CbvMaskLayer (fb, maskFb, m, cbvCopyState state) :: scopes
                fb <- tmp
            | 57 -> // ApplyBackdropFilter
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let radius = if (hdr.Flags &&& 1) <> 0 then Some (cbvF64 bytes (pBase + 32)) else None
                let filters = cbvReadFilters v (cbvI32 bytes (pBase + 40)) (cbvI32 bytes (pBase + 44))
                dispatchWithTransformAA fb m aaSamples (BackdropFilter (cbvGradFillPath x y w h radius, NonZero, filters, []))
            | 58 -> // DamagePatch inline
                let x, y, w, h = cbvF64 bytes pBase, cbvF64 bytes (pBase + 8), cbvF64 bytes (pBase + 16), cbvF64 bytes (pBase + 24)
                let bg = cbvColor (cbvU32 bytes (pBase + 32))
                let cx0 = max 0 (int (floor (x + m.DX)))
                let cy0 = max 0 (int (floor (y + m.DY)))
                let cx1 = min fb.W (int (ceil (x + w + m.DX)))
                let cy1 = min fb.H (int (ceil (y + h + m.DY)))
                if cx1 > cx0 && cy1 > cy0 then
                    let pad = let raw = maxBlurPadCmdBuf v (p + 40) nextPos in if raw > 0 then raw + 1 else 0
                    let px0, py0 = max 0 (cx0 - pad), max 0 (cy0 - pad)
                    let px1, py1 = min fb.W (cx1 + pad), min fb.H (cy1 + pad)
                    let tmp = rentFb false (px1 - px0) (py1 - py0)
                    clearFb tmp bg
                    dispatchCmdBufRange tmp { m with DX = m.DX - float px0; DY = m.DY - float py0 } aaSamples scrollX scrollY zoom v hooks (p + 40) nextPos (depth + 1)
                    let sxC, syC = cx0 - px0, cy0 - py0
                    let cwC, chC = cx1 - cx0, cy1 - cy0
                    for row = 0 to chC - 1 do
                        Framebuffer.blit tmp ((syC + row) * tmp.W + sxC) fb ((cy0 + row) * fb.W + cx0) cwC
                    releaseTempFb tmp
            | CmdOpStaticGroupBegin ->
                dispatchCmdBufRange fb m aaSamples scrollX scrollY zoom v hooks (p + 8) nextPos (depth + 1)
            | CmdOpScopeEnd -> ()
            | other -> failwithf "Unsupported CmdBufView opcode %d" other
            pos <- nextPos

        // Unwind any unclosed scopes safely (never leak pooled framebuffers).
        while not scopes.IsEmpty do
            match scopes with
            | CbvRectClip (prevFb, pm, ps, cx, cy, empty) :: rest ->
                if not empty then restoreRegion prevFb cx cy fb
                fb <- prevFb; m <- pm; state <- ps; scopes <- rest
            | CbvMaskClip (prevFb, pm, ps, _, _, empty) :: rest ->
                if not empty then releaseTempFb fb
                fb <- prevFb; m <- pm; state <- ps; scopes <- rest
            | CbvMaskLayer (prevFb, maskFb, pm, ps) :: rest ->
                releaseTempFb fb; releaseTempFb maskFb
                fb <- prevFb; m <- pm; state <- ps; scopes <- rest
            | CbvFilterLayer (prevFb, _, pm) :: rest
            | CbvBlendLayer (prevFb, _, pm) :: rest ->
                releaseTempFb fb
                fb <- prevFb; m <- pm; scopes <- rest
            | CbvSaved (s, pm) :: rest -> state <- s; m <- pm; scopes <- rest
            | CbvScroll pm :: rest -> m <- pm; scopes <- rest
            | [] -> ()

    /// Phase 3 public entry point: rasterizes a flat "DSL1" CmdBufView directly into `target`.
    /// When `CmdBufFlagIsDamagePatch` is set and `DirtyRect` is present, repaints only the
    /// blur-padded dirty rect into `target` (preserving the rest of `target`).
    let rasterizeCmdBuf
        (target: Framebuffer)
        (view: CmdBufView)
        (hooks: CmdBufHooks)
        (scrollX: float)
        (scrollY: float)
        (zoom: float)
        (aaSamples: int) : unit =
        let baseM =
            if zoom = 1.0 then Matrix3x2.translate (-scrollX) (-scrollY)
            else Matrix3x2.multiply (Matrix3x2.translate (-scrollX) (-scrollY)) (Matrix3x2.scale zoom zoom)
        if (view.Flags &&& CmdBufFlagIsDamagePatch) <> 0 then
            match cmdBufViewReadDirtyRect view with
            | Some r ->
                let cx0 = max 0 (int (floor (float r.Pos.X + baseM.DX)))
                let cy0 = max 0 (int (floor (float r.Pos.Y + baseM.DY)))
                let cx1 = min target.W (int (ceil (float (r.Pos.X + r.Size.X) + baseM.DX)))
                let cy1 = min target.H (int (ceil (float (r.Pos.Y + r.Size.Y) + baseM.DY)))
                if cx1 > cx0 && cy1 > cy0 then
                    let pad = let raw = maxBlurPadCmdBuf view 0 view.CmdLen in if raw > 0 then raw + 1 else 0
                    let px0, py0 = max 0 (cx0 - pad), max 0 (cy0 - pad)
                    let px1, py1 = min target.W (cx1 + pad), min target.H (cy1 + pad)
                    let tmp = rentFb false (px1 - px0) (py1 - py0)
                    clearFb tmp view.Background
                    dispatchCmdBufRange tmp { baseM with DX = baseM.DX - float px0; DY = baseM.DY - float py0 } aaSamples scrollX scrollY zoom view hooks 0 view.CmdLen 0
                    let sxC, syC = cx0 - px0, cy0 - py0
                    let cwC, chC = cx1 - cx0, cy1 - cy0
                    for row = 0 to chC - 1 do
                        Framebuffer.blit tmp ((syC + row) * tmp.W + sxC) target ((cy0 + row) * target.W + cx0) cwC
                    releaseTempFb tmp
            | None ->
                clearFb target view.Background
                dispatchCmdBufRange target baseM aaSamples scrollX scrollY zoom view hooks 0 view.CmdLen 0
        else
            clearFb target view.Background
            dispatchCmdBufRange target baseM aaSamples scrollX scrollY zoom view hooks 0 view.CmdLen 0
#endif

    let create () : Backend =
        let mutable fb = Framebuffer.create 1 1 Color.black
        let mutable retainedFb : Framebuffer option = None
        let mutable retainedFrameId = 0L
        let mutable retainedW = 0
        let mutable retainedH = 0
        let mutable retainedBg = Color.rgba 0uy 0uy 0uy 0uy
        let mutable retainedXform = Matrix3x2.identity
        let mutable retainedScrollValid = false
        let mutable retainedScrollCmds : Cmd list = []
        let mutable targetW = 1
        let mutable targetH = 1
        let mutable externalTarget = false
        let ensureFreshFb () =
            match retainedFb with
            | Some prev when prev.W = targetW && prev.H = targetH ->
                fb <- prev
            | _ ->
#if !RBT
                fb <- Framebuffer.ofArray (System.GC.AllocateUninitializedArray<uint32>(targetW * targetH)) targetW targetH
#else
                fb <- Framebuffer.ofArray (Array.zeroCreate<uint32>(targetW * targetH)) targetW targetH
#endif
        let isPureTranslate (m: Matrix3x2) =
            m.M11 = 1.0 && m.M12 = 0.0 && m.M21 = 0.0 && m.M22 = 1.0
#if !RBT
        let profileSubmit (cmds: Cmd list) =
            let times = Dictionary<string, float>()
            let counts = Dictionary<string, int>()
            let add kind ms =
                let mutable oldMs = 0.0
                if times.TryGetValue(kind, &oldMs) then
                    times.[kind] <- oldMs + ms
                else
                    times.[kind] <- ms
                let mutable oldCount = 0
                if counts.TryGetValue(kind, &oldCount) then
                    counts.[kind] <- oldCount + 1
                else
                    counts.[kind] <- 1
            let paintKind = function
                | NoPaint -> "NoPaint"
                | Solid _ -> "Solid"
                | LinearGradient _ -> "LinearGradient"
                | RadialGradient _ -> "RadialGradient"
                | ConicGradient _ -> "ConicGradient"
                | FocalRadialGradient _ -> "FocalRadialGradient"
                | TilingPaint _ -> "TilingPaint"
                | ImagePaint _ -> "ImagePaint"
            let kindOf = function
                | WithShape _ -> "WithShape"
                | Clear _ -> "Clear"
                | Line _ -> "Line"
                | FillRect _ -> "FillRect"
                | StrokeRect _ -> "StrokeRect"
                | FillCircle _ -> "FillCircle"
                | FillTri _ -> "FillTri"
                | FillPath(_, paint, _) -> "FillPath:" + paintKind paint
                | StrokePath(_, style) -> "StrokePath:" + paintKind style.Paint
                | Group _ -> "Group"
                | TransparencyGroup _ -> "TransparencyGroup"
                | ColorManagedGroup _ -> "ColorManagedGroup"
                | ColorManagedGroup4 _ -> "ColorManagedGroup4"
                | Components4 _ -> "Components4"
                | Clip _ -> "Clip"
                | Filtered _ -> "Filtered"
                | FillRoundedRect _ -> "FillRoundedRect"
                | StrokeRoundedRect _ -> "StrokeRoundedRect"
                | FillRoundedRect4 _ -> "FillRoundedRect4"
                | StrokeRoundedRect4 _ -> "StrokeRoundedRect4"
                | DrawImage _ -> "DrawImage"
                | DrawImageReduced _ -> "DrawImageReduced"
                | BoxShadow _ -> "BoxShadow"
                | PathBool _ -> "PathBool"
                | Blit _ -> "Blit"
                | BlitExternalTexture _ -> "BlitExternalTexture"
                | BlitTexture _ -> "BlitTexture"
                | Mask _ -> "Mask"
                | StrokeToFill(_, _, paint, _) -> "StrokeToFill:" + paintKind paint
                | SaveRestore _ -> "SaveRestore"
                | Blend _ -> "Blend"
                | AntiAlias _ -> "AntiAlias"
                | DrawGlyphs _ -> "DrawGlyphs"
                | DrawBorder _ -> "DrawBorder"
                | BackdropFilter _ -> "BackdropFilter"
                | Group3D _ -> "Group3D"
                | ShaderFill _ -> "ShaderFill"
                | RetainedGlesLayer _ -> "RetainedGlesLayer"
                | DamagePatch _ -> "DamagePatch"
            let sw = System.Diagnostics.Stopwatch()
            let rec submitOne (m: Matrix3x2) (aaSamples: int) (cmd: Cmd) =
                match cmd with
                | Group (xform, opacity, children) when opacity >= 1.0 ->
                    let combined = Matrix3x2.multiply xform m
                    children |> List.iter (submitOne combined aaSamples)
                | AntiAlias (samples, children) ->
                    children |> List.iter (submitOne m samples)
                | _ ->
                    sw.Restart()
                    dispatchWithTransformAA fb m aaSamples cmd
                    add (kindOf cmd) sw.Elapsed.TotalMilliseconds
            cmds |> List.iter (submitOne Matrix3x2.identity 4)
            let summary =
                times
                |> Seq.map (fun kvp ->
                    let count =
                        let mutable c = 0
                        if counts.TryGetValue(kvp.Key, &c) then c else 0
                    kvp.Key, count, kvp.Value)
                |> Seq.sortByDescending (fun (_, _, ms) -> ms)
                |> Seq.truncate 12
                |> Seq.map (fun (kind, count, ms) -> sprintf "%s=%d/%.1fms" kind count ms)
                |> String.concat " "
            eprintfn "[raster-profile] %s" summary
#endif
        let mutable needsBlackClear = false
        let startsWithClear (cmds: Cmd list) =
            match cmds with
            | Clear _ :: _ -> true
            | _ -> false
#if !RBT && !FABLE_COMPILER
        let tryScrollBlit (m: Matrix3x2) (bg: Color) (fid: int64) (body: Cmd list) : bool =
            if externalTarget
               || not retainedScrollValid
               || retainedFb.IsNone
               || retainedW <> targetW
               || retainedH <> targetH
               || retainedBg <> bg
               || not (isPureTranslate retainedXform)
               || not (isPureTranslate m)
               || not (isExactIntScroll retainedXform.DX)
               || not (isExactIntScroll retainedXform.DY)
               || not (isExactIntScroll m.DX)
               || not (isExactIntScroll m.DY)
               || System.Environment.GetEnvironmentVariable("BROWSER_TRACE_RASTER_PROFILE") = "1" then
                false
            else
                let scrollDx = int (m.DX - retainedXform.DX)
                let scrollDy = int (m.DY - retainedXform.DY)
                if (scrollDx = 0 && scrollDy = 0)
                   || abs scrollDx >= targetW
                   || abs scrollDy >= targetH then
                    false
                else
                    match scrollBlurPad retainedXform m targetW targetH scrollDx scrollDy body with
                    | ValueNone -> false
                    | ValueSome (struct (rawPad, _)) when rawPad > 48 -> false
                    | ValueSome (struct (rawPad, hasBackdropFilter)) ->
                        let blurPad = if rawPad > 0 then rawPad + 1 else 0
                        if (scrollDy <> 0 && blurPad * 2 >= targetH)
                           || (scrollDx <> 0 && blurPad * 2 >= targetW) then
                            false
                        else
                            let dynDirty = ResizeArray<DirtyRect>()
                            if not (tryCollectDynamicDirty targetW targetH 0 retainedXform m scrollDx scrollDy retainedScrollCmds body dynDirty) then
                                false
                            else
                                // Build disjoint strip dirty rects (including opposite-edge blurPad strip only when
                                // a BoxShadow, Filtered(Blur|DropShadow), or BackdropFilter actually intersects that edge strip).
                                let rec blurEffectIntersectsStrip (bm: Matrix3x2) (sx0: float) (sy0: float) (sx1: float) (sy1: float) (cmds: Cmd list) : bool =
                                    let mutable hit = false
                                    let mutable cur = cmds
                                    while not hit && not cur.IsEmpty do
                                        let c = cur.Head
                                        cur <- cur.Tail
                                        match c with
                                        | BoxShadow (_, _, _, blurRadius, _, _, _, _) ->
                                            if blurRadius > 0 then
                                                let bounds = [| infinity; infinity; -infinity; -infinity |]
                                                if not (addBounds bounds bm c) then hit <- true
                                                elif bounds.[2] > sx0 && bounds.[0] < sx1 && bounds.[3] > sy0 && bounds.[1] < sy1 then hit <- true
                                        | Filtered (filters, inner) ->
                                            let mutable filterPad = 0
                                            let mutable hasSpatial = false
                                            for f in filters do
                                                match f with
                                                | Blur r when r > 0 ->
                                                    hasSpatial <- true
                                                    filterPad <- filterPad + r * 3
                                                | DropShadow (ox, oy, r, _) ->
                                                    let off = int (ceil (max (abs ox) (abs oy)))
                                                    if r > 0 || off > 0 then
                                                        hasSpatial <- true
                                                        filterPad <- filterPad + off + max 0 r * 3
                                                | _ -> ()
                                            if hasSpatial then
                                                let bounds = [| infinity; infinity; -infinity; -infinity |]
                                                if inner.IsEmpty || not (inner |> List.forall (addBounds bounds bm)) then hit <- true
                                                else
                                                    let p = float filterPad + 1.0
                                                    if bounds.[2] + p > sx0 && bounds.[0] - p < sx1 && bounds.[3] + p > sy0 && bounds.[1] - p < sy1 then
                                                        hit <- true
                                            elif blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 inner then
                                                hit <- true
                                        | BackdropFilter (clipPath, _, filters, inner) ->
                                            let mutable filterPad = 0
                                            let mutable hasSpatial = false
                                            for f in filters do
                                                match f with
                                                | Blur r when r > 0 ->
                                                    hasSpatial <- true
                                                    filterPad <- filterPad + r * 3
                                                | DropShadow (ox, oy, r, _) ->
                                                    let off = int (ceil (max (abs ox) (abs oy)))
                                                    if r > 0 || off > 0 then
                                                        hasSpatial <- true
                                                        filterPad <- filterPad + off + max 0 r * 3
                                                | _ -> ()
                                            if hasSpatial then
                                                match trySegsLocalBounds clipPath with
                                                | ValueNone -> hit <- true
                                                | ValueSome (struct (lx0, ly0, lx1, ly1)) when lx0 <= lx1 && ly0 <= ly1 ->
                                                    if aabbHitsRect bm lx0 ly0 lx1 ly1 (float filterPad + 1.0) sx0 sy0 sx1 sy1 then
                                                        hit <- true
                                                | _ -> ()
                                            if not hit && blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 inner then
                                                hit <- true
                                        | Clip (segs, _, inner) ->
                                            let mutable clipMiss = false
                                            match trySegsLocalBounds segs with
                                            | ValueSome (struct (lx0, ly0, lx1, ly1)) when lx0 <= lx1 && ly0 <= ly1 ->
                                                let x00 = bm.M11 * lx0 + bm.M21 * ly0 + bm.DX
                                                let y00 = bm.M12 * lx0 + bm.M22 * ly0 + bm.DY
                                                let x10 = bm.M11 * lx1 + bm.M21 * ly0 + bm.DX
                                                let y10 = bm.M12 * lx1 + bm.M22 * ly0 + bm.DY
                                                let x01 = bm.M11 * lx0 + bm.M21 * ly1 + bm.DX
                                                let y01 = bm.M12 * lx0 + bm.M22 * ly1 + bm.DY
                                                let x11 = bm.M11 * lx1 + bm.M21 * ly1 + bm.DX
                                                let y11 = bm.M12 * lx1 + bm.M22 * ly1 + bm.DY
                                                let cminX = min (min x00 x10) (min x01 x11) - 1.0
                                                let cmaxX = max (max x00 x10) (max x01 x11) + 1.0
                                                let cminY = min (min y00 y10) (min y01 y11) - 1.0
                                                let cmaxY = max (max y00 y10) (max y01 y11) + 1.0
                                                if cmaxX <= sx0 || cminX >= sx1 || cmaxY <= sy0 || cminY >= sy1 then clipMiss <- true
                                            | _ -> ()
                                            if not clipMiss && blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 inner then hit <- true
                                        | Group (gm, _, inner) ->
                                            if blurEffectIntersectsStrip (Matrix3x2.multiply gm bm) sx0 sy0 sx1 sy1 inner then hit <- true
                                        | SaveRestore inner
                                        | AntiAlias (_, inner)
                                        | Blend (_, inner)
                                        | WithShape (_, inner) ->
                                            if blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 inner then hit <- true
                                        | Mask (maskCmds, inner) ->
                                            if blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 maskCmds
                                               || blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 inner then hit <- true
                                        | TransparencyGroup (_, _, _, _, mask, inner)
                                        | ColorManagedGroup (_, _, _, _, _, mask, inner)
                                        | ColorManagedGroup4 (_, _, _, _, _, mask, inner) ->
                                            if blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 inner
                                               || (match mask with Some mc -> blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 mc | None -> false) then
                                                hit <- true
                                        | Components4 (a, b) ->
                                            if blurEffectIntersectsStrip bm sx0 sy0 sx1 sy1 [a; b] then hit <- true
                                        | _ -> ()
                                    hit
                                let rec backdropFilterMaxPadOverlapping (bm: Matrix3x2) (sx0: float) (sy0: float) (sx1: float) (sy1: float) (cmds: Cmd list) : int =
                                    let mutable best = -1
                                    let mutable cur = cmds
                                    while not cur.IsEmpty do
                                        let c = cur.Head
                                        cur <- cur.Tail
                                        match c with
                                        | BackdropFilter (clipPath, _, filters, inner) ->
                                            let mutable fp = 0
                                            let mutable fOk = true
                                            for f in filters do
                                                match f with
                                                | Blur r -> fp <- fp + max 0 r * 3
                                                | DropShadow (ox, oy, r, _) ->
                                                    fp <- fp + int (ceil (max (abs ox) (abs oy))) + max 0 r * 3
                                                | Custom _ -> fOk <- false
                                                | _ -> ()
                                            let hitPad =
                                                if not fOk then blurPad
                                                else
                                                    match trySegsLocalBounds clipPath with
                                                    | ValueNone -> blurPad
                                                    | ValueSome (struct (lx0, ly0, lx1, ly1)) when lx0 <= lx1 && ly0 <= ly1 ->
                                                        if aabbHitsRect bm lx0 ly0 lx1 ly1 (float fp + 1.0) sx0 sy0 sx1 sy1 then fp + 1
                                                        else -1
                                                    | _ -> -1
                                            if hitPad > best then best <- hitPad
                                            let ib = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 inner
                                            if ib > best then best <- ib
                                        | Clip (segs, _, inner) ->
                                            let mutable clipMiss = false
                                            match trySegsLocalBounds segs with
                                            | ValueSome (struct (lx0, ly0, lx1, ly1)) when lx0 <= lx1 && ly0 <= ly1 ->
                                                if not (aabbHitsRect bm lx0 ly0 lx1 ly1 1.0 sx0 sy0 sx1 sy1) then clipMiss <- true
                                            | _ -> ()
                                            if not clipMiss then
                                                let ib = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 inner
                                                if ib > best then best <- ib
                                        | Group (gm, _, inner) ->
                                            let ib = backdropFilterMaxPadOverlapping (Matrix3x2.multiply gm bm) sx0 sy0 sx1 sy1 inner
                                            if ib > best then best <- ib
                                        | SaveRestore inner | AntiAlias (_, inner) | Blend (_, inner)
                                        | WithShape (_, inner) | Filtered (_, inner) ->
                                            let ib = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 inner
                                            if ib > best then best <- ib
                                        | Mask (maskCmds, inner) ->
                                            let mb = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 maskCmds
                                            let ib = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 inner
                                            let mx = max mb ib
                                            if mx > best then best <- mx
                                        | TransparencyGroup (_, _, _, _, mask, inner)
                                        | ColorManagedGroup (_, _, _, _, _, mask, inner)
                                        | ColorManagedGroup4 (_, _, _, _, _, mask, inner) ->
                                            let ib = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 inner
                                            if ib > best then best <- ib
                                            match mask with
                                            | Some mc ->
                                                let mb = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 mc
                                                if mb > best then best <- mb
                                            | None -> ()
                                        | Components4 (a, b) ->
                                            let ib = backdropFilterMaxPadOverlapping bm sx0 sy0 sx1 sy1 [a; b]
                                            if ib > best then best <- ib
                                        | _ -> ()
                                    best
                                let mutable topCoveredEnd = 0
                                let mutable botCoveredStart = targetH
                                let dirty = ResizeArray<DirtyRect>(4 + dynDirty.Count)
                                if scrollDy < 0 then
                                    let rawB0 = max 0 (targetH + scrollDy)
                                    let seamB0 = max 0 (rawB0 - blurPad)
                                    let b0 =
                                        if blurPad > 0 && blurEffectIntersectsStrip m 0.0 (float seamB0) (float targetW) (float rawB0) body then
                                            seamB0
                                        else rawB0
                                    dirty.Add { X0 = 0; Y0 = b0; X1 = targetW; Y1 = targetH }
                                    botCoveredStart <- b0
                                    if blurPad > 0 then
                                        let t1 = min targetH blurPad
                                        if blurEffectIntersectsStrip m 0.0 0.0 (float targetW) (float t1) body then
                                            dirty.Add { X0 = 0; Y0 = 0; X1 = targetW; Y1 = t1 }
                                            topCoveredEnd <- t1
                                elif scrollDy > 0 then
                                    let rawT1 = min targetH scrollDy
                                    let seamT1 = min targetH (rawT1 + blurPad)
                                    let t1 =
                                        if blurPad > 0 && blurEffectIntersectsStrip m 0.0 (float rawT1) (float targetW) (float seamT1) body then
                                            seamT1
                                        else rawT1
                                    dirty.Add { X0 = 0; Y0 = 0; X1 = targetW; Y1 = t1 }
                                    topCoveredEnd <- t1
                                    if blurPad > 0 then
                                        let b0 = max 0 (targetH - blurPad)
                                        if blurEffectIntersectsStrip m 0.0 (float b0) (float targetW) (float targetH) body then
                                            dirty.Add { X0 = 0; Y0 = b0; X1 = targetW; Y1 = targetH }
                                            botCoveredStart <- b0
                                if botCoveredStart > topCoveredEnd then
                                    if scrollDx < 0 then
                                        let r0 = max 0 (targetW + scrollDx - blurPad)
                                        dirty.Add { X0 = r0; Y0 = topCoveredEnd; X1 = targetW; Y1 = botCoveredStart }
                                        if blurPad > 0 then
                                            let l1 = min targetW blurPad
                                            if blurEffectIntersectsStrip m 0.0 (float topCoveredEnd) (float l1) (float botCoveredStart) body then
                                                dirty.Add { X0 = 0; Y0 = topCoveredEnd; X1 = l1; Y1 = botCoveredStart }
                                    elif scrollDx > 0 then
                                        let l1 = min targetW (scrollDx + blurPad)
                                        dirty.Add { X0 = 0; Y0 = topCoveredEnd; X1 = l1; Y1 = botCoveredStart }
                                        if blurPad > 0 then
                                            let r0 = max 0 (targetW - blurPad)
                                            if blurEffectIntersectsStrip m (float r0) (float topCoveredEnd) (float targetW) (float botCoveredStart) body then
                                                dirty.Add { X0 = r0; Y0 = topCoveredEnd; X1 = targetW; Y1 = botCoveredStart }
                                for i = 0 to dynDirty.Count - 1 do
                                    let d = dynDirty.[i]
                                    if d.X1 > d.X0 && d.Y1 > d.Y0 then
                                        if hasBackdropFilter then
                                            let bp = backdropFilterMaxPadOverlapping m (float d.X0) (float d.Y0) (float d.X1) (float d.Y1) body
                                            if bp >= 0 then
                                                dirty.Add { X0 = 0; Y0 = max 0 (d.Y0 - bp); X1 = targetW; Y1 = min targetH (d.Y1 + bp) }
                                            else
                                                dirty.Add d
                                        else
                                            dirty.Add d
                                // Merge pairs whose blurPad-expanded union area does not exceed the sum
                                // of their expanded areas (merges overlaps, containments, and adjacent strips
                                // without bloating L-shapes).
                                let inline expandedArea (r: DirtyRect) =
                                    let px0 = max 0 (r.X0 - blurPad)
                                    let py0 = max 0 (r.Y0 - blurPad)
                                    let px1 = min targetW (r.X1 + blurPad)
                                    let py1 = min targetH (r.Y1 + blurPad)
                                    int64 (px1 - px0) * int64 (py1 - py0)
                                let mutable mergedAny = true
                                while mergedAny do
                                    mergedAny <- false
                                    let mutable i = 0
                                    while i < dirty.Count do
                                        let mutable a = dirty.[i]
                                        let mutable aArea = expandedArea a
                                        let mutable j = i + 1
                                        while j < dirty.Count do
                                            let b = dirty.[j]
                                            let u : DirtyRect =
                                                { X0 = min a.X0 b.X0
                                                  Y0 = min a.Y0 b.Y0
                                                  X1 = max a.X1 b.X1
                                                  Y1 = max a.Y1 b.Y1 }
                                            let uArea = expandedArea u
                                            if uArea <= aArea + expandedArea b then
                                                a <- u
                                                aArea <- uArea
                                                dirty.[i] <- a
                                                dirty.RemoveAt j
                                                mergedAny <- true
                                            else
                                                j <- j + 1
                                        i <- i + 1
                                let mutable totalExpandedArea = 0L
                                for i = 0 to dirty.Count - 1 do
                                    let d = dirty.[i]
                                    if d.X1 > d.X0 && d.Y1 > d.Y0 then
                                        totalExpandedArea <- totalExpandedArea + expandedArea d
                                let viewportArea = int64 targetW * int64 targetH
                                let maxDirtyArea = (viewportArea * 3L) / 4L
                                if dirty.Count > 3
                                   || totalExpandedArea >= maxDirtyArea
                                   || totalExpandedArea + int64 (max 0 (dirty.Count - 1)) * (viewportArea / 16L) >= maxDirtyArea then
                                    false
                                else
                                    // 1. Shift overlapping pixels inside retainedFb.
                                    fb <- retainedFb.Value
                                    needsBlackClear <- false
                                    let copyW = targetW - abs scrollDx
                                    let copyH = targetH - abs scrollDy
                                    let srcX = if scrollDx < 0 then -scrollDx else 0
                                    let dstX = if scrollDx < 0 then 0 else scrollDx
                                    let srcY = if scrollDy < 0 then -scrollDy else 0
                                    let dstY = if scrollDy < 0 then 0 else scrollDy
                                    if scrollDy > 0 then
                                        // Moving DOWN (srcY < dstY): iterate rows DESCENDING to avoid overwriting unread sources.
                                        for y = copyH - 1 downto 0 do
                                            Framebuffer.blit fb ((srcY + y) * targetW + srcX) fb ((dstY + y) * targetW + dstX) copyW
                                    else
                                        // Moving UP (srcY > dstY) or pure horizontal (Span.CopyTo / Array.blit are memmove-safe).
                                        for y = 0 to copyH - 1 do
                                            Framebuffer.blit fb ((srcY + y) * targetW + srcX) fb ((dstY + y) * targetW + dstX) copyW
                                    // 2. Re-render each merged dirty rect into a blurPad-expanded tmp buffer (matches viewport edge-clamping).
                                    for i = 0 to dirty.Count - 1 do
                                        let d = dirty.[i]
                                        if d.X1 > d.X0 && d.Y1 > d.Y0 then
                                            let px0 = max 0 (d.X0 - blurPad)
                                            let py0 = max 0 (d.Y0 - blurPad)
                                            let px1 = min targetW (d.X1 + blurPad)
                                            let py1 = min targetH (d.Y1 + blurPad)
                                            let pw, ph = px1 - px0, py1 - py0
                                            let m' = { m with DX = m.DX - float px0; DY = m.DY - float py0 }
                                            let tmp = rentFb false pw ph
                                            clearFb tmp bg
                                            body |> List.iter (dispatchWithTransformAA tmp m' 4)
                                            let sx, sy = d.X0 - px0, d.Y0 - py0
                                            let cw, ch = d.X1 - d.X0, d.Y1 - d.Y0
                                            for row = 0 to ch - 1 do
                                                Framebuffer.blit tmp ((sy + row) * pw + sx) fb ((d.Y0 + row) * targetW + d.X0) cw
                                            releaseTempFb tmp
                                    retainedFb <- Some fb
                                    retainedFrameId <- fid
                                    retainedW <- targetW
                                    retainedH <- targetH
                                    retainedBg <- bg
                                    retainedXform <- m
                                    retainedScrollCmds <- body
                                    retainedScrollValid <- true
                                    true
#endif
        { Init = fun w h ->
            targetW <- w
            targetH <- h
            externalTarget <- false
            needsBlackClear <- true
          InitInto = fun target ->
            externalTarget <- true
            retainedFb <- None
            retainedFrameId <- 0L
            retainedScrollValid <- false
            retainedScrollCmds <- []
            fb <- target
            targetW <- target.W
            targetH <- target.H
            needsBlackClear <- true
          Submit = fun cmds ->
            let patchMatch =
                match cmds with
                | [ Clear bg; DamagePatch (fid, bfid, dirty, patchCmds, fallback) ] ->
                    Some (Matrix3x2.identity, bg, fid, bfid, dirty, patchCmds, fallback)
                | [ Clear bg; Group (m, 1.0, [ DamagePatch (fid, bfid, dirty, patchCmds, fallback) ]) ]
                    when isPureTranslate m ->
                    Some (m, bg, fid, bfid, dirty, patchCmds, fallback)
                | _ -> None
            match patchMatch with
            | Some (m, bg, fid, bfid, dirty, patchCmds, _fallback)
                when not externalTarget
                     && bfid > 0L
                     && dirty.IsSome
                     && retainedFrameId = bfid
                     && retainedFb.IsSome
                     && retainedW = targetW
                     && retainedH = targetH
                     && retainedBg = bg
                     && retainedXform = m ->
                fb <- retainedFb.Value
                needsBlackClear <- false
                let r = dirty.Value
                let x0 = max 0 (int (floor (float r.Pos.X + m.DX)))
                let y0 = max 0 (int (floor (float r.Pos.Y + m.DY)))
                let x1 = min targetW (int (ceil (float (r.Pos.X + r.Size.X) + m.DX)))
                let y1 = min targetH (int (ceil (float (r.Pos.Y + r.Size.Y) + m.DY)))
                if x1 > x0 && y1 > y0 then
                    let rawPad = maxBlurPadCmds patchCmds
                    let blurPad = if rawPad > 0 then rawPad + 1 else 0
                    let px0 = max 0 (x0 - blurPad)
                    let py0 = max 0 (y0 - blurPad)
                    let px1 = min targetW (x1 + blurPad)
                    let py1 = min targetH (y1 + blurPad)
                    let pw = px1 - px0
                    let ph = py1 - py0
                    let m' = { m with DX = m.DX - float px0; DY = m.DY - float py0 }
                    let tmp = rentFb false pw ph
                    clearFb tmp bg
                    patchCmds |> List.iter (dispatchWithTransformAA tmp m' 4)
                    let copyW = x1 - x0
                    let copyH = y1 - y0
                    let sx = x0 - px0
                    let sy = y0 - py0
                    for row = 0 to copyH - 1 do
                        Framebuffer.blit tmp ((sy + row) * pw + sx) fb ((y0 + row) * targetW + x0) copyW
                    releaseTempFb tmp
                retainedFrameId <- fid
                retainedScrollValid <- false
                retainedScrollCmds <- []
            | Some (m, bg, fid, _, _, _, fallback) ->
                let fallbackBody = fallback.Value
#if !RBT && !FABLE_COMPILER
                if not (tryScrollBlit m bg fid fallbackBody) then
#endif
                    if not externalTarget then ensureFreshFb ()
                    needsBlackClear <- false
                    clearFb fb bg
                    let body =
                        if m = Matrix3x2.identity then fallbackBody
                        else [ Group (m, 1.0, fallbackBody) ]
#if !RBT
                    if System.Environment.GetEnvironmentVariable("BROWSER_TRACE_RASTER_PROFILE") = "1" then
                        profileSubmit body
                    else
#endif
                        body |> List.iter (dispatchWithTransformAA fb Matrix3x2.identity 4)
                    if not externalTarget then
                        retainedFb <- Some fb
                        retainedFrameId <- fid
                        retainedW <- targetW
                        retainedH <- targetH
                        retainedBg <- bg
                        retainedXform <- m
                        retainedScrollCmds <- fallbackBody
                        retainedScrollValid <- true
            | None ->
#if !RBT && !FABLE_COMPILER
                let scrollShape =
                    match cmds with
                    | [ Clear bg; Group (m, 1.0, body) ] when isPureTranslate m -> Some (m, bg, body)
                    | _ -> None
                match scrollShape with
                | Some (m, bg, body) ->
                    if not (tryScrollBlit m bg 0L body) then
                        if not externalTarget then ensureFreshFb ()
                        needsBlackClear <- false
                        clearFb fb bg
                        if System.Environment.GetEnvironmentVariable("BROWSER_TRACE_RASTER_PROFILE") = "1" then
                            profileSubmit cmds
                        else
                            body |> List.iter (dispatchWithTransformAA fb m 4)
                        if not externalTarget then
                            retainedFb <- Some fb
                            retainedFrameId <- 0L
                            retainedW <- targetW
                            retainedH <- targetH
                            retainedBg <- bg
                            retainedXform <- m
                            retainedScrollCmds <- body
                            retainedScrollValid <- true
                | None ->
#endif
                    if not externalTarget then ensureFreshFb ()
                    retainedFb <- None
                    retainedFrameId <- 0L
                    retainedScrollValid <- false
                    retainedScrollCmds <- []
                    if needsBlackClear then
                        needsBlackClear <- false
                        if not (startsWithClear cmds) then clearFb fb Color.black
#if !RBT
                    if System.Environment.GetEnvironmentVariable("BROWSER_TRACE_RASTER_PROFILE") = "1" then
                        profileSubmit cmds
                    else
#endif
                        cmds |> List.iter (dispatchWithTransformAA fb Matrix3x2.identity 4)
          Finish = fun () ->
            if needsBlackClear then
                needsBlackClear <- false
                if not externalTarget then ensureFreshFb ()
                clearFb fb Color.black
            fb }
