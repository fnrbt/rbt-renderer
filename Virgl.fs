module Rbt.Renderer.Virgl

// Device-pixel solid geometry. The native backend does not require a
// floating-point runtime; desktop GL uses the same winding with float32.
let inline rectangle x0 y0 x1 y1 vertex =
    vertex x0 y0
    vertex x1 y0
    vertex x1 y1
    vertex x0 y0
    vertex x1 y1
    vertex x0 y1

type Solid =
    | FillRect of int * int * int * int * int
    | Triangle of int * int * int * int * int * int * int
    // Replace the half-open clip for subsequent solids. Clear always covers the target.
    | SetClip of int * int * int * int

let private vertexCount command =
    match command with
    | FillRect _ -> 6
    | Triangle _ -> 3
    | SetClip _ -> 0

// All inputs are signed 16-bit coordinates or 8-bit channels. Normalize
// the integer ratio into a binary32 significand without floating point.
let private ratio value scale =
    if value = 0 then 0
    else
        let mutable n = if value < 0 then -value else value
        let mutable d = scale
        let mutable exp = 127
        while n < d do
            n <- n * 2
            exp <- exp - 1
        while n >= 2 * d do
            d <- d * 2
            exp <- exp + 1
        let bits = int (((int64 n <<< 23) + int64 (d / 2)) / int64 d)
        (if value < 0 then 1 <<< 31 else 0) ||| ((exp - 1) <<< 23) + bits

// SUBMIT_3D payload for a fresh VirGL context with resources 3 and 4 attached.
// 3: 160x120 B8G8R8A8_UNORM PIPE_TEXTURE_2D render target, level/layer zero.
// 4: R8_UNORM PIPE_BUFFER with VERTEX_BUFFER bind; no backing needed.
let solidWords clear (commands: Solid[]) : int[] =
    let vertex = "VERT\nDCL IN[0..1]\nDCL OUT[0], POSITION\nDCL OUT[1], GENERIC[0]\n0: MOV OUT[0], IN[0]\n1: MOV OUT[1], IN[1]\n2: END\n"
    let fragment = "FRAG\nDCL IN[0], GENERIC[0], LINEAR\nDCL OUT[0], COLOR\n0: MOV OUT[0], IN[0]\n1: END\n"
    let textWords (text: string) = (text.Length + 4) / 4  // Includes NUL and dword padding.
    let mutable count = 0
    let mutable draws = 0
    let mutable startRun = true
    for i = 0 to commands.Length - 1 do
        let n = vertexCount commands.[i]
        if startRun && n > 0 then draws <- draws + 1
        startRun <- n = 0
        count <- count + n
    // One vertex upload; each nonempty run needs a scissor and DRAW_VBO.
    let fixedWords = 107 + count * 8 + draws * (4 + 13)
    let words = Array.zeroCreate<int> (fixedWords + textWords vertex + textWords fragment)
    let mutable at = 0
    let emit word =
        words.[at] <- word
        at <- at + 1
    let packet cmd obj payload = emit (cmd ||| (obj <<< 8) ||| (payload <<< 16))
    let create obj payload = packet 1 obj payload
    let bind obj handle =
        packet 2 obj 1
        emit handle
    let shader handle stage (text: string) =
        let dwords = textWords text
        create 4 (5 + dwords)  // SHADER; one TGSI text chunk, no stream output.
        emit handle; emit stage; emit (text.Length + 1); emit 300; emit 0
        for i = 0 to dwords - 1 do
            let mutable word = 0
            for j = 0 to 3 do
                let index = i * 4 + j
                if index < text.Length then
                    word <- word ||| (int text.[index] <<< (j * 8))
            emit word
        packet 31 0 2         // BIND_SHADER
        emit handle; emit stage

    create 8 5               // SURFACE: handle, resource, format, level, layer range.
    emit 1; emit 3; emit 1; emit 0; emit 0
    packet 5 0 3             // SET_FRAMEBUFFER_STATE: one color surface, no depth/stencil.
    emit 1; emit 0; emit 1

    create 1 11              // BLEND: disabled; color attachment 0 writes RGBA.
    emit 2; emit 0; emit 0; emit (15 <<< 27)
    for i = 1 to 7 do emit 0
    bind 1 2
    create 3 5               // DSA: no depth, stencil or alpha tests.
    emit 3; emit 0; emit 0; emit 0; emit 0
    bind 3 3
    create 2 9               // RASTERIZER: fill, scissor, half-pixel and bottom-edge rules.
    emit 4; emit 0x60004002; emit 0x3f800000; emit 0; emit 0
    emit 0x3f800000; emit 0; emit 0; emit 0

    packet 4 0 7             // SET_VIEWPORT_STATE: slot 0; scale then translate (80, 60, .5).
    emit 0; emit 0x42a00000; emit 0x42700000; emit 0x3f000000
    emit 0x42a00000; emit 0x42700000; emit 0x3f000000
    let channel rgb shift = ratio ((rgb >>> shift) &&& 255) 255
    packet 7 0 8             // CLEAR color attachment 0.
    emit 4; emit (channel clear 16); emit (channel clear 8); emit (channel clear 0); emit 0x3f800000
    emit 0; emit 0; emit 0
    bind 2 4                 // Enable scissoring only after the full-surface clear.

    packet 9 0 (11 + count * 8)
    emit 4; emit 0; emit 0; emit (count * 32); emit 0
    emit 0; emit 0; emit 0; emit (count * 32); emit 1; emit 1
    let painter rgb =
        let r = channel rgb 16
        let g = channel rgb 8
        let b = channel rgb 0
        fun x y ->
            emit (ratio (x - 80) 80); emit (ratio (y - 60) 60); emit 0; emit 0x3f800000
            emit r; emit g; emit b; emit 0x3f800000
    for i = 0 to commands.Length - 1 do
        match commands.[i] with
        | FillRect (x0, y0, x1, y1, rgb) -> rectangle x0 y0 x1 y1 (painter rgb)
        | Triangle (x0, y0, x1, y1, x2, y2, rgb) ->
            let point = painter rgb
            point x0 y0; point x1 y1; point x2 y2
        | SetClip _ -> ()
    create 5 9               // Position and color, R32G32B32A32_FLOAT.
    emit 5
    emit 0; emit 0; emit 0; emit 31
    emit 16; emit 0; emit 0; emit 31
    bind 5 5
    packet 6 0 3
    emit 32; emit 0; emit 4

    shader 6 0 vertex
    shader 7 1 fragment
    let xy x y = x ||| (y <<< 16)
    let mutable lo = 0
    let mutable hi = xy 160 120
    let mutable first = 0
    let mutable stop = 0
    let draw () =
        if stop > first then
            packet 15 0 3    // SET_SCISSOR_STATE: slot 0, min XY, exclusive max XY.
            emit 0; emit lo; emit hi
            packet 8 0 12    // DRAW_VBO: non-indexed PIPE_PRIM_TRIANGLES.
            emit first; emit (stop - first); emit 4; emit 0; emit 0; emit 0
            emit 0; emit 0; emit 0; emit first; emit (stop - 1); emit 0
            first <- stop
    for i = 0 to commands.Length - 1 do
        match commands.[i] with
        | SetClip (x0, y0, x1, y1) ->
            draw ()
            // Intersect before packing unsigned VirGL fields. An inverted
            // or disjoint interval becomes empty, never a negative extent.
            let left = max 0 (min 160 x0)
            let top = max 0 (min 120 y0)
            lo <- xy left top
            hi <- xy (max left (min 160 x1)) (max top (min 120 y1))
        | solid -> stop <- stop + vertexCount solid
    draw ()
    words
