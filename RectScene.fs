/// Ordered retained drawing in device pixels. Each back buffer keeps its own
/// last complete scene. The sink takes premultiplied BGRA, as in PixelRaster.
module Rbt.Renderer.RectScene

[<Struct>]
type private Bounds = { X: int; Y: int; Right: int; Bottom: int }

let private bounds x y right bottom = { X = x; Y = y; Right = right; Bottom = bottom }
let private empty = bounds 0 0 0 0
let private nonempty b = b.X < b.Right && b.Y < b.Bottom
let private intersect a b =
    bounds (max a.X b.X) (max a.Y b.Y) (min a.Right b.Right) (min a.Bottom b.Bottom)

let private extent x w = int (min 2147483647L (int64 x + int64 w))

// Signed Q8 coefficients and origins. Keep projected coordinates in int32
// and products of edge deltas in int64, including opposite signed extremes.
[<Struct>]
type private Matrix = { A: int64; B: int64; C: int64; D: int64; Tx: int64; Ty: int64 }

type View = private { Clip: Bounds; M: Matrix }

let viewport width height =
    { Clip = bounds 0 0 width height
      M = { A = 256L; B = 0L; C = 0L; D = 256L; Tx = 0L; Ty = 0L } }

/// Intersect a device-space scissor. Views are immutable: keep the parent to
/// restore both clipping and transformation after drawing a child.
let clip view x y w h =
    let box = if w <= 0 || h <= 0 then empty else bounds x y (extent x w) (extent y h)
    { view with Clip = intersect view.Clip box }

let private px m (x: int) (y: int) = m.A * int64 x + m.C * int64 y + m.Tx
let private py m (x: int) (y: int) = m.B * int64 x + m.D * int64 y + m.Ty
let private determinant m = m.A * m.D - m.B * m.C

/// Compose a local transform before the parent. Columns (a,b), (c,d) are
/// in 1/256 units; translation is in whole local pixels. Composed scales
/// and shears up to 64, translations up to 2^20 pixels, are supported.
let affine view (a: int) (b: int) (c: int) (d: int) dx dy =
    let m = view.M
    let product u v x y = (u * int64 x + v * int64 y) / 256L
    let next =
        { A = product m.A m.C a b; B = product m.B m.D a b
          C = product m.A m.C c d; D = product m.B m.D c d
          Tx = px m dx dy; Ty = py m dx dy }
    if abs next.A > 16384L || abs next.B > 16384L || abs next.C > 16384L || abs next.D > 16384L ||
       abs next.Tx > 268435456L || abs next.Ty > 268435456L then failwith "scene transform out of range"
    { view with M = next }

let translate view x y = affine view 256 0 0 256 x y

// Snapshot once on upload. A retained command compares immutable resources by
// identity, never by hashing pixels or relying on caller-maintained versions.
[<ReferenceEquality>]
type Image = private { Width: int; Height: int; Pixels: uint32[] }
[<ReferenceEquality>]
type Glyph = private { Width: int; Height: int; Alpha: byte[] }
[<ReferenceEquality>]
type Path = private { Box: Bounds; Contours: int[][]; Count: int }

let private dimensions width height length =
    if width <= 0 || height <= 0 || width > 32767 || height > 32767 || width * height <> length then
        failwith "invalid scene bitmap dimensions"

/// A tightly packed, row-major premultiplied BGRA image.
let image width height (pixels: uint32[]) =
    dimensions width height pixels.Length
    { Width = width; Height = height; Pixels = Array.copy pixels }

/// Row-major A8 coverage. Place the glyph at its ink origin, not its baseline.
let glyph width height (alpha: byte[]) =
    dimensions width height alpha.Length
    { Width = width; Height = height; Alpha = Array.copy alpha }

let private localBox x y right bottom =
    if x < -32768 || y < -32768 || right > 32767 || bottom > 32767 then failwith "scene coordinate out of range"
    bounds x y right bottom

/// Even-odd fill of implicitly closed contours, each an interleaved sequence
/// of signed 16-bit integer x,y pairs. Curves can be flattened by the producer.
let path (contours: int[][]) =
    let mutable left = 32767
    let mutable top = 32767
    let mutable right = -32768
    let mutable bottom = -32768
    let mutable count = 0
    for points in contours do
        if points.Length < 6 || points.Length % 2 <> 0 then failwith "invalid scene contour"
        count <- count + points.Length / 2
        for i = 0 to points.Length / 2 - 1 do
            let x = points.[2 * i]
            let y = points.[2 * i + 1]
            left <- min left x
            top <- min top y
            right <- max right x
            bottom <- max bottom y
    { Box = localBox left top right bottom; Contours = Array.map Array.copy contours; Count = count }

type private Paint =
    | Solid
    | Quad of Matrix * Bounds
    | Polygon of Matrix * Path
    | Bitmap of Matrix * Image
    | Mask of Matrix * Glyph

[<Struct>]
type private Item = { Box: Bounds; Color: uint32; Paint: Paint }

[<Struct>]
type private Edge = { X0: int64; Y0: int64; X1: int64; Y1: int64 }

type Scene = private {
    Items: Item[]
    mutable Count: int
    mutable HasResources: bool
    mutable Edges: Edge[]
    mutable Crossings: int[]
}

// A new backing buffer has undefined pixels, unlike an empty scene.
let create capacity =
    { Items = Array.zeroCreate capacity; Count = -1; HasResources = false; Edges = [||]; Crossings = [||] }

let clear scene =
    if scene.HasResources then
        for i = 0 to scene.Count - 1 do
            scene.Items.[i] <- { Box = empty; Color = 0u; Paint = Solid }
        scene.HasResources <- false
    scene.Count <- 0

let private append scene box color paint =
    if scene.Count < 0 || scene.Count >= scene.Items.Length then failwith "scene not cleared or capacity exceeded"
    scene.Items.[scene.Count] <- { Box = box; Color = color; Paint = paint }
    scene.Count <- scene.Count + 1

/// Fast device-space fill for producers that already supply pixel coordinates.
let add scene x y w h color =
    if w > 0 && h > 0 && color >>> 24 <> 0u then
        append scene (bounds x y (extent x w) (extent y h)) color Solid

// Project the local box conservatively. The actual shape, not its bounding
// rectangle, determines which pixels are touched during replay.
let private project view box =
    let m = view.M
    let axis a b t =
        let x0 = a * int64 box.X
        let x1 = a * int64 box.Right
        let y0 = b * int64 box.Y
        let y1 = b * int64 box.Bottom
        struct (t + min x0 x1 + min y0 y1, t + max x0 x1 + max y0 y1)
    let struct (x, right) = axis m.A m.C m.Tx
    let struct (y, bottom) = axis m.B m.D m.Ty
    let low v = int (v >>> 8)
    let high v = int ((v + 255L) >>> 8)
    intersect view.Clip (bounds (low x) (low y) (high right) (high bottom))

let inline private record scene view box color makePaint =
    if nonempty box && color >>> 24 <> 0u && determinant view.M <> 0L then
        let visible = project view box
        if nonempty visible then
            scene.HasResources <- true
            append scene visible color (makePaint view.M)

let fillRect scene view x y w h color =
    if w > 0 && h > 0 && color >>> 24 <> 0u then
        let box = localBox x y (extent x w) (extent y h)
        let m = view.M
        if m.B = 0L && m.C = 0L then
            let center p = int ((p + 127L) >>> 8)
            let x0 = center (px m x y)
            let x1 = center (px m box.Right box.Bottom)
            let y0 = center (py m x y)
            let y1 = center (py m box.Right box.Bottom)
            let visible = intersect view.Clip (bounds (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1))
            if nonempty visible then append scene visible color Solid
        else record scene view box color (fun matrix -> Quad(matrix, box))

let fillPath scene view (shape: Path) color =
    record scene view shape.Box color (fun m -> Polygon(m, shape))

let drawImage scene view (source: Image) =
    record scene view (bounds 0 0 source.Width source.Height) 0xFFFFFFFFu (fun m -> Bitmap(m, source))

let drawGlyph scene view (source: Glyph) color =
    record scene view (bounds 0 0 source.Width source.Height) color (fun m -> Mask(m, source))

// Only the unmatched middle can affect the output. Include removed as well as
// added bounds, and intersect each separately to discard offscreen changes.
let damage width height before after =
    if width <= 0 || height <= 0 then struct (0, 0, 0, 0)
    elif before.Count < 0 then struct (0, 0, width, height)
    else
        let mutable first = 0
        let mutable a = before.Count
        let mutable b = after.Count
        while first < a && first < b && before.Items.[first] = after.Items.[first] do
            first <- first + 1
        while a > first && b > first && before.Items.[a - 1] = after.Items.[b - 1] do
            a <- a - 1
            b <- b - 1
        let mutable x = width
        let mutable y = height
        let mutable right = 0
        let mutable bottom = 0
        let viewport = bounds 0 0 width height
        for pass = 0 to 1 do
            let items = if pass = 0 then before.Items else after.Items
            let limit = if pass = 0 then a else b
            for i = first to limit - 1 do
                let r = intersect viewport items.[i].Box
                if nonempty r then
                    x <- min x r.X
                    y <- min y r.Y
                    right <- max right r.Right
                    bottom <- max bottom r.Bottom
        if right > x then struct (x, y, right - x, bottom - y) else struct (0, 0, 0, 0)

let private edge scene i x0 y0 x1 y1 =
    scene.Edges.[i] <-
        if y0 <= y1 then { X0 = x0; Y0 = y0; X1 = x1; Y1 = y1 }
        else { X0 = x1; Y0 = y1; X1 = x0; Y1 = y0 }

let private reserve scene count =
    if scene.Edges.Length < count then
        scene.Edges <- Array.zeroCreate count
        scene.Crossings <- Array.zeroCreate count

// Pixel centres; include the upper endpoint, exclude the lower. Sort just
// the crossing edges on this scanline, then emit disjoint clipped spans.
let private spans scene count box color fill =
    let xs = scene.Crossings
    for y = box.Y to box.Bottom - 1 do
        let cy = int64 y * 256L + 128L
        let mutable n = 0
        for i = 0 to count - 1 do
            let e = scene.Edges.[i]
            if e.Y0 <= cy && cy < e.Y1 then
                let dy = e.Y1 - e.Y0
                let num = (e.X0 - 128L) * dy + (cy - e.Y0) * (e.X1 - e.X0)
                let den = 256L * dy
                let x = int (if num > 0L then (num + den - 1L) / den else num / den)
                let mutable k = n
                while k > 0 && xs.[k - 1] > x do
                    xs.[k] <- xs.[k - 1]
                    k <- k - 1
                xs.[k] <- x
                n <- n + 1
        for i = 0 to n / 2 - 1 do
            let first = max box.X xs.[2 * i]
            let stop = min box.Right xs.[2 * i + 1]
            if stop > first then fill first y (stop - first) 1 color

let private polygon scene m (shape: Path) box color fill =
    reserve scene shape.Count
    let mutable i = 0
    for points in shape.Contours do
        let mutable x = px m points.[points.Length - 2] points.[points.Length - 1]
        let mutable y = py m points.[points.Length - 2] points.[points.Length - 1]
        for j = 0 to points.Length / 2 - 1 do
            let x1 = px m points.[2 * j] points.[2 * j + 1]
            let y1 = py m points.[2 * j] points.[2 * j + 1]
            edge scene i x y x1 y1
            i <- i + 1
            x <- x1
            y <- y1
    spans scene i box color fill

let private quad scene m r box color fill =
    reserve scene 4
    let side i x y u v = edge scene i (px m x y) (py m x y) (px m u v) (py m u v)
    side 0 r.X r.Y r.Right r.Y
    side 1 r.Right r.Y r.Right r.Bottom
    side 2 r.Right r.Bottom r.X r.Bottom
    side 3 r.X r.Bottom r.X r.Y
    spans scene 4 box color fill

let private tint color coverage =
    if coverage = 255uy then color
    elif coverage = 0uy then 0u
    else
        let channel n = (((color >>> n) &&& 255u) * uint32 coverage + 127u) / 255u
        channel 0 ||| (channel 8 <<< 8) ||| (channel 16 <<< 16) ||| (channel 24 <<< 24)

// Inverse map destination centres for nearest-neighbour sampling. Step the
// two numerators across the row; the common denominator is always positive.
let private bitmap m width height box sample fill =
    let det = determinant m
    let sign = if det < 0L then -1L else 1L
    let den = abs det
    let umax = int64 width * den
    let vmax = int64 height * den
    let du = sign * 256L * m.D
    let dv = -sign * 256L * m.B
    let dx = int64 box.X * 256L + 128L - m.Tx
    let direct = m.A = 256L && m.D = 256L && m.B = 0L && m.C = 0L && (m.Tx ||| m.Ty) &&& 255L = 0L
    for y = box.Y to box.Bottom - 1 do
        let dy = int64 y * 256L + 128L - m.Ty
        let mutable u = sign * (dx * m.D - dy * m.C)
        let mutable v = sign * (dy * m.A - dx * m.B)
        let mutable start = box.X
        let mutable color = 0u
        let row = if direct then (y - int (m.Ty >>> 8)) * width - int (m.Tx >>> 8) else 0
        for x = box.X to box.Right - 1 do
            let mutable next = 0u
            if direct then next <- sample (row + x)
            else
                if u >= 0L && v >= 0L && u < umax && v < vmax then
                    next <- sample (int (v / den) * width + int (u / den))
                u <- u + du
                v <- v + dv
            if next <> color then
                if color >>> 24 <> 0u then fill start y (x - start) 1 color
                start <- x
                color <- next
        if color >>> 24 <> 0u then fill start y (box.Right - start) 1 color

/// Compare with the actual back buffer, not the visible frame. Only a solid
/// fill can hide all earlier draws; paths and masks may have holes. Use a
/// fixed opaque background, or record the changing background as a fill.
let repaint width height background before after fill =
    let struct (x, y, w, h) = damage width height before after
    if w > 0 then
        let repair = bounds x y (x + w) (y + h)
        let mutable first = after.Count - 1
        let mutable covered = false
        while first >= 0 && not covered do
            let item = after.Items.[first]
            covered <- item.Paint = Solid && item.Color >>> 24 = 255u && intersect repair item.Box = repair
            if not covered then first <- first - 1
        if not covered then fill x y w h background
        for i = max first 0 to after.Count - 1 do
            let item = after.Items.[i]
            let box = intersect repair item.Box
            if nonempty box then
                match item.Paint with
                | Solid -> fill box.X box.Y (box.Right - box.X) (box.Bottom - box.Y) item.Color
                | Quad(m, r) -> quad after m r box item.Color fill
                | Polygon(m, shape) -> polygon after m shape box item.Color fill
                | Bitmap(m, source) -> bitmap m source.Width source.Height box (fun i -> source.Pixels.[i]) fill
                | Mask(m, source) -> bitmap m source.Width source.Height box (fun i -> tint item.Color source.Alpha.[i]) fill
