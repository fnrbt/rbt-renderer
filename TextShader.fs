namespace Rbt.Renderer

module TextShader =

    let textVertSrc = """
attribute vec2 aPos;
attribute vec2 aUV;
uniform mat4 uMVP;
varying vec2 vUV;
void main() {
    vUV = aUV;
    gl_Position = uMVP * vec4(aPos, 0.0, 1.0);
}
"""

    let private fragSrc = """
precision highp float;
uniform sampler2D uAtlas;
uniform sampler2D uCoverage;
uniform float uRow;
uniform vec4 uColor;
varying vec2 vUV;
void main() {
    float mask = texture2D(uAtlas, vUV).r;
    float coverage = texture2D(uCoverage, vec2((mask * 255.0 + 0.5) / 256.0, uRow)).r;
    gl_FragColor = uColor * coverage;
}
"""

    type TextShaderProgram = {
        Program: int
        LocPos: int
        LocUV: int
        LocMVP: int
        LocAtlas: int
        LocColor: int
        LocCoverage: int
        LocRow: int
        CoverageTexture: int
    }

    let mutable private cached : TextShaderProgram option = None
    let private uploadCoverage () =
        let mutable tex = 0
        Gl.glGenTextures(1, &tex)
        Gl.glActiveTexture(Gl.GL_TEXTURE1)
        Gl.glBindTexture(Gl.GL_TEXTURE_2D, tex)
        let pin = System.Runtime.InteropServices.GCHandle.Alloc(Raster.TextCoverage.table, System.Runtime.InteropServices.GCHandleType.Pinned)
        try
            Gl.glTexImage2D(Gl.GL_TEXTURE_2D, 0, Gl.GL_LUMINANCE, 256, Raster.TextCoverage.Rows, 0, Gl.GL_LUMINANCE, Gl.GL_UNSIGNED_BYTE, pin.AddrOfPinnedObject())
        finally pin.Free()
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MIN_FILTER, Gl.GL_NEAREST)
        Gl.glTexParameteri(Gl.GL_TEXTURE_2D, Gl.GL_TEXTURE_MAG_FILTER, Gl.GL_NEAREST)
        Gl.glActiveTexture(Gl.GL_TEXTURE0)
        tex


    let getShader () : TextShaderProgram =
        match cached with
        | Some s -> s
        | None ->
            let vs = Gl.compileShader Gl.GL_VERTEX_SHADER textVertSrc
            let fs = Gl.compileShader Gl.GL_FRAGMENT_SHADER fragSrc
            let prog = Gl.linkProgram vs fs
            let s : TextShaderProgram =
                { Program = prog
                  LocPos = Gl.glGetAttribLocation(prog, "aPos")
                  LocUV = Gl.glGetAttribLocation(prog, "aUV")
                  LocMVP = Gl.glGetUniformLocation(prog, "uMVP")
                  LocAtlas = Gl.glGetUniformLocation(prog, "uAtlas")
                  LocColor = Gl.glGetUniformLocation(prog, "uColor")
                  LocCoverage = Gl.glGetUniformLocation(prog, "uCoverage")
                  LocRow = Gl.glGetUniformLocation(prog, "uRow")
                  CoverageTexture = uploadCoverage () }
            cached <- Some s
            s

    let clearCache () =
        cached <- None

    let internal releaseCoverage () =
        match cached with
        | Some shader ->
            let mutable tex = shader.CoverageTexture
            Gl.glDeleteTextures(1, &tex)
            clearCache ()
        | None -> ()
