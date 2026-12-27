package kevinlee.newyear.paint

import cats.syntax.all.*
import org.scalajs.dom
import org.scalajs.dom.WebGLRenderingContext.*

import scala.scalajs.js
import scala.scalajs.js.typedarray.Float32Array

/** The parts of WebGL2 that `scala-js-dom` does not have. */
@js.native
@js.annotation.JSGlobal("WebGL2RenderingContext")
private[paint] class Gl extends dom.WebGLRenderingContext {
  def drawArraysInstanced(mode: Int, first: Int, count: Int, instances: Int): Unit = js.native
  def vertexAttribDivisor(index: Int, divisor: Int): Unit                          = js.native
  def createVertexArray(): js.Object                                               = js.native
  def bindVertexArray(array: js.Object): Unit                                      = js.native
}

/** A program of the graphics chip with its inputs. */
final private[paint] class GlProgram(gl: Gl, val program: dom.WebGLProgram, names: List[String]) {

  private val places: Map[String, dom.WebGLUniformLocation] =
    names.map(name => name -> gl.getUniformLocation(program, name)).toMap

  def use(): Unit = gl.useProgram(program)

  def texture(name: String, unit: Int): Unit                   = places.get(name).foreach(gl.uniform1i(_, unit))
  def set(name: String, x: Double): Unit                       = places.get(name).foreach(gl.uniform1f(_, x))
  def set(name: String, x: Double, y: Double): Unit            = places.get(name).foreach(gl.uniform2f(_, x, y))
  def set(name: String, x: Double, y: Double, z: Double): Unit = places.get(name).foreach(gl.uniform3f(_, x, y, z))
  def set(name: String, x: Double, y: Double, z: Double, w: Double): Unit =
    places.get(name).foreach(gl.uniform4f(_, x, y, z, w))
}

/** A texture and its size in pixels. */
final private[paint] class GlTexture(val texture: dom.WebGLTexture, val width: Int, val height: Int)

private[paint] object Gl {

  private def compiled(gl: Gl, kind: Int, source: String): Either[String, dom.WebGLShader] = {
    val shader = gl.createShader(kind)
    gl.shaderSource(shader, source)
    gl.compileShader(shader)
    (gl.getShaderParameter(shader, COMPILE_STATUS): Any) match {
      case true => shader.asRight[String]
      case _ => ("A shader does not compile: " + gl.getShaderInfoLog(shader)).asLeft[dom.WebGLShader]
    }
  }

  def of(canvas: dom.HTMLCanvasElement): Either[String, Gl] =
    Option(
      canvas
        .getContext("webgl2", js.Dynamic.literal(alpha = false, antialias = false))
        .asInstanceOf[Gl] // scalafix:ok DisableSyntax.asInstanceOf
    ).toRight("The browser has no WebGL2")

  /** Each vertex shader has the input `a` at the place 0: a corner of a square, from 0 to 1. */
  def program(
    gl: Gl,
    vertex: String,
    fragment: String,
    attributes: List[String],
    uniforms: List[String]
  ): Either[String, GlProgram] =
    for {
      v <- compiled(gl, VERTEX_SHADER, "#version 300 es\nprecision highp float;\n" + vertex)
      f <- compiled(gl, FRAGMENT_SHADER, "#version 300 es\nprecision highp float;\n" + fragment)
      program = gl.createProgram()
      _       = gl.attachShader(program, v)
      _       = gl.attachShader(program, f)
      _       = attributes.zipWithIndex.foreach { case (name, i) => gl.bindAttribLocation(program, i, name) }
      _       = gl.linkProgram(program)
      made <- (gl.getProgramParameter(program, LINK_STATUS): Any) match {
                case true => new GlProgram(gl, program, uniforms).asRight[String]
                case _ => ("A shader does not link: " + gl.getProgramInfoLog(program)).asLeft[GlProgram]
              }
    } yield made

  def texture(gl: Gl, width: Int, height: Int, wrap: Int, filter: Int): GlTexture = {
    val texture = gl.createTexture()
    gl.activeTexture(TEXTURE0)
    gl.bindTexture(TEXTURE_2D, texture)
    gl.texParameteri(TEXTURE_2D, TEXTURE_WRAP_S, wrap)
    gl.texParameteri(TEXTURE_2D, TEXTURE_WRAP_T, wrap)
    gl.texParameteri(TEXTURE_2D, TEXTURE_MIN_FILTER, filter)
    gl.texParameteri(TEXTURE_2D, TEXTURE_MAG_FILTER, LINEAR)
    gl.texImage2D(TEXTURE_2D, 0, RGBA, width, height, 0, RGBA, UNSIGNED_BYTE, null) // scalafix:ok DisableSyntax.null
    new GlTexture(texture, width, height)
  }

  def bind(gl: Gl, unit: Int, texture: GlTexture): Unit = {
    gl.activeTexture(TEXTURE0 + unit)
    gl.bindTexture(TEXTURE_2D, texture.texture)
  }

  /** The 2 triangles of the square from 0 to 1. */
  val Corners: Float32Array = new Float32Array(js.Array(0.0f, 0.0f, 1.0f, 0.0f, 0.0f, 1.0f, 1.0f, 1.0f))
}
