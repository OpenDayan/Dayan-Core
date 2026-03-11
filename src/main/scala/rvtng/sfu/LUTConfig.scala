package rvtng.sfu

import scala.math.{Pi, sin, log, sqrt, pow, abs, max, min}

/** LUT配置和生成：二次多项式插值 */

/** 二次多项式系数 */
case class QuadCoeff(c0: Float, c1: Float, c2: Float)

/** LUT元数据和系数 */
case class LUTData(
    name: String,
    segCount: Int,
    domainMin: Double,
    domainMax: Double,
    coeffs: IndexedSeq[QuadCoeff]
) {
  val segWidth: Double = (domainMax - domainMin) / segCount

  /** 二次插值评估 */
  def evalQuadratic(x: Double): Double = {
    val xClamped = max(domainMin, min(domainMax, x))
    val xNorm = (xClamped - domainMin) / (domainMax - domainMin)
    var idx = (xNorm * segCount).toInt
    
    if (idx < 0) idx = 0
    if (idx >= segCount) idx = segCount - 1
    
    val segStart = domainMin + idx * segWidth
    val segEnd = if (idx == segCount - 1) domainMax else segStart + segWidth
    val t = max(0.0, min(xClamped - segStart, segEnd - segStart))
    
    val c = coeffs(idx)
    c.c0.toDouble + t * (c.c1.toDouble + t * c.c2.toDouble)
  }
}

object LUTGenerator {
  
  /** 三点拟合二次多项式 */
  private def fit3Point(
    f: Double => Double,
    x0: Double,
    x1: Double
  ): QuadCoeff = {
    val y0 = f(x0)
    val y1 = f(x1)
    val xm = 0.5 * (x0 + x1)
    val ym = f(xm)
    
    val tm = xm - x0
    val delta = x1 - x0
    
    val c0 = y0
    val rhs1 = ym - y0
    val rhs2 = y1 - y0
    val det = tm * delta * (delta - tm)
    
    val (c1, c2) = if (abs(det) < 1e-18) {
      ((y1 - y0) / delta, 0.0)
    } else {
      (
        (rhs1 * delta * delta - rhs2 * tm * tm) / det,
        (rhs2 * tm - rhs1 * delta) / det
      )
    }
    
    QuadCoeff(c0.toFloat, c1.toFloat, c2.toFloat)
  }
  
  /** 生成LUT */
  def generateLUT(
    name: String,
    f: Double => Double,
    xmin: Double,
    xmax: Double,
    segCount: Int
  ): LUTData = {
    val segWidth = (xmax - xmin) / segCount
    
    val coeffs = (0 until segCount).map { i =>
      val x0 = xmin + segWidth * i
      val x1 = if (i == segCount - 1) xmax else (x0 + segWidth)
      fit3Point(f, x0, x1)
    }
    
    LUTData(name, segCount, xmin, xmax, coeffs)
  }
  
  // 各函数的LUT
  
  val LUT_SIN: LUTData = generateLUT("sin", x => sin(x), 0.0, 2.0, 64)
  
  val LUT_LOG2: LUTData = generateLUT("log2", x => log(x) / log(2.0), 1.0, 2.0, 256)
  
  // EXP2: 修改为 [0.0, 1.0) 范围，匹配小数部分的自然分离
  val LUT_EXP2: LUTData = generateLUT("exp2", x => pow(2.0, x), 0.0, 1.0, 64)
  
  val LUT_RSQRT_LOW: LUTData = generateLUT("rsqrt_low", x => 1.0 / sqrt(x), 0.5, 1.0, 32)
  
  val LUT_RSQRT_HIGH: LUTData = generateLUT("rsqrt_high", x => 1.0 / sqrt(x), 1.0, 2.0, 64)
  
  val LUT_RCP: LUTData = generateLUT(
    "rcp",
    x => 1.0 / x,
    1.0,
    2.0,
    64
  )
  
  // 操作码定义
  val OP_LOG2 = 0
  val OP_EXP2 = 1
  val OP_SIN = 2
  val OP_COS = 3
  val OP_RSQRT = 4
  val OP_RCP = 5
  
  val opNameMap: Map[Int, String] = Map(
    OP_LOG2 -> "log2",
    OP_EXP2 -> "exp2",
    OP_SIN -> "sin",
    OP_COS -> "cos",
    OP_RSQRT -> "rsqrt",
    OP_RCP -> "rcp"
  )
}