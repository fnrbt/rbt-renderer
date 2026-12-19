/// Integer raster operations shared by managed and native surface backends.
module Rbt.Renderer.PixelRaster

/// Premultiplied BGRA source over destination. Round /255 independently in
/// the two 16-bit lanes, pairing B with R and G with A.
let inline blend (src: uint32) (dst: uint32) =
    let sa = src >>> 24
    if sa = 255u then src
    elif sa = 0u then dst
    else
        let inv = 255u - sa
        let inline scale pair =
            let biased = pair * inv + 0x00800080u
            ((biased + ((biased >>> 8) &&& 0x00FF00FFu)) >>> 8) &&& 0x00FF00FFu
        let rb = (src &&& 0x00FF00FFu) + scale (dst &&& 0x00FF00FFu)
        let ag = ((src >>> 8) &&& 0x00FF00FFu) + scale ((dst >>> 8) &&& 0x00FF00FFu)
        rb ||| (ag <<< 8)

/// Bresenham with square stamps. The target owns clipping and pixel storage.
let inline line x0 y0 x1 y1 halfWidth (plot: int -> int -> unit) =
    let dx = abs (x1 - x0)
    let dy = -(abs (y1 - y0))
    let sx = if x0 < x1 then 1 else -1
    let sy = if y0 < y1 then 1 else -1
    let mutable x = x0
    let mutable y = y0
    let mutable err = dx + dy
    let mutable drawing = true
    while drawing do
        for oy = -halfWidth to halfWidth do
            for ox = -halfWidth to halfWidth do
                plot (x + ox) (y + oy)
        drawing <- x <> x1 || y <> y1
        if drawing then
            let twice = 2 * err
            if twice >= dy then
                err <- err + dy
                x <- x + sx
            if twice <= dx then
                err <- err + dx
                y <- y + sy
