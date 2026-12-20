/// Bounded, ordered fills in integer device coordinates. The producer clips
/// to the viewport; each backing buffer retains its own last complete scene.
module Rbt.Renderer.RectScene

[<Struct>]
type private Rect = { X: int; Y: int; Right: int; Bottom: int; Color: uint32 }

type Scene = private { Items: Rect[]; mutable Count: int }

// A new backing buffer has undefined pixels, unlike an empty scene.
let create capacity = { Items = Array.zeroCreate capacity; Count = -1 }
let clear scene = scene.Count <- 0

/// The sink consumes premultiplied BGRA words, as in PixelRaster.blend.
let add scene x y w h color =
    if w > 0 && h > 0 && color >>> 24 <> 0u then
        scene.Items.[scene.Count] <- { X = x; Y = y; Right = x + w; Bottom = y + h; Color = color }
        scene.Count <- scene.Count + 1

let private same (a: Rect) (b: Rect) =
    a.X = b.X && a.Y = b.Y && a.Right = b.Right && a.Bottom = b.Bottom && a.Color = b.Color

// Only the unmatched middle of each list can affect the output. Include
// removed as well as added bounds; a later translucent fill is replayed too.
let damage width height before after =
    if before.Count < 0 then struct (0, 0, width, height)
    else
        let mutable first = 0
        let mutable a = before.Count
        let mutable b = after.Count
        while first < a && first < b && same before.Items.[first] after.Items.[first] do
            first <- first + 1
        while a > first && b > first && same before.Items.[a - 1] after.Items.[b - 1] do
            a <- a - 1
            b <- b - 1
        if first = a && first = b then struct (0, 0, 0, 0)
        else
            let mutable x = width
            let mutable y = height
            let mutable right = 0
            let mutable bottom = 0
            for pass = 0 to 1 do
                let items = if pass = 0 then before.Items else after.Items
                let limit = if pass = 0 then a else b
                for i = first to limit - 1 do
                    let r = items.[i]
                    x <- min x r.X
                    y <- min y r.Y
                    right <- max right r.Right
                    bottom <- max bottom r.Bottom
            struct (x, y, right - x, bottom - y)

/// Compare with the contents of this actual back buffer, not the visible
/// frame. Start at the topmost opaque fill covering the entire repair area.
let repaint width height background before after fill =
    let struct (x, y, w, h) = damage width height before after
    if w > 0 then
        let right = x + w
        let bottom = y + h
        let mutable first = after.Count - 1
        let mutable covered = false
        while first >= 0 && not covered do
            let r = after.Items.[first]
            covered <- r.Color >>> 24 = 255u && r.X <= x && r.Y <= y && r.Right >= right && r.Bottom >= bottom
            if not covered then first <- first - 1
        if not covered then fill x y w h background
        for i = max first 0 to after.Count - 1 do
            let r = after.Items.[i]
            let left = max x r.X
            let top = max y r.Y
            let rw = min right r.Right - left
            let rh = min bottom r.Bottom - top
            if rw > 0 && rh > 0 then fill left top rw rh r.Color
