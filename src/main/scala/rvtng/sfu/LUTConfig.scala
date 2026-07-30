package rvtng.sfu

import scala.math.{Pi, sin, log, sqrt, pow, tanh, abs, max, min}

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

  /** 
   * 最小二乘法拟合（用于SIN/COS）
   */
  /**
   * 最小二乘拟合（7点采样）
   * 注：仅用于为Min-Max算法提供初始值，不再直接用于LUT生成
   */
  private def fitLeastSquares(
    f: Double => Double,
    x0: Double,
    x1: Double
  ): QuadCoeff = {
    val delta = x1 - x0
    val samplePoints = Array(0.0, 1.0/6.0, 2.0/6.0, 3.0/6.0, 4.0/6.0, 5.0/6.0, 1.0)
    val samples = samplePoints.map { t => 
      val x = x0 + t * delta
      (t, f(x))
    }
    
    var sum_1 = 0.0
    var sum_t = 0.0
    var sum_t2 = 0.0
    var sum_t3 = 0.0
    var sum_t4 = 0.0
    var sum_y = 0.0
    var sum_ty = 0.0
    var sum_t2y = 0.0
    
    samples.foreach { case (t, y) =>
      val t2 = t * t
      val t3 = t2 * t
      val t4 = t2 * t2
      sum_1 += 1.0
      sum_t += t
      sum_t2 += t2
      sum_t3 += t3
      sum_t4 += t4
      sum_y += y
      sum_ty += t * y
      sum_t2y += t2 * y
    }
    
    val n = samples.length.toDouble
    val det = n * (sum_t2 * sum_t4 - sum_t3 * sum_t3) - 
              sum_t * (sum_t * sum_t4 - sum_t3 * sum_t2) + 
              sum_t2 * (sum_t * sum_t3 - sum_t2 * sum_t2)
    
    if (abs(det) < 1e-20) {
      val slope = if (abs(delta) > 1e-20) (samples.last._2 - samples.head._2) / delta else 0.0
      QuadCoeff(samples.head._2.toFloat, slope.toFloat, 0.0f)
    } else {
      val det_c0 = sum_y * (sum_t2 * sum_t4 - sum_t3 * sum_t3) - 
                   sum_t * (sum_ty * sum_t4 - sum_t3 * sum_t2y) + 
                   sum_t2 * (sum_ty * sum_t3 - sum_t2 * sum_t2y)
      
      val det_c1 = n * (sum_ty * sum_t4 - sum_t3 * sum_t2y) - 
                   sum_y * (sum_t * sum_t4 - sum_t3 * sum_t2) + 
                   sum_t2 * (sum_t * sum_t2y - sum_t2 * sum_ty)
      
      val det_c2 = n * (sum_t2 * sum_t2y - sum_ty * sum_t3) - 
                   sum_t * (sum_t * sum_t2y - sum_ty * sum_t2) + 
                   sum_y * (sum_t * sum_t3 - sum_t2 * sum_t2)
      
      val c0 = det_c0 / det
      val c1 = det_c1 / det / delta
      val c2 = det_c2 / det / (delta * delta)
      
      QuadCoeff(c0.toFloat, c1.toFloat, c2.toFloat)
    }
  }
  
  /**
   * Min-Max优化拟合：最小化分段内的最大误差
   * 使用坐标下降 + 多尺度搜索（实践中效果很好）
   */
  private def fitMinMax(
    f: Double => Double,
    x0: Double,
    x1: Double
  ): QuadCoeff = {
    val delta = x1 - x0
    
    // 步骤1: 获取最小二乘解作为初始猜测
    val initialCoeff = fitLeastSquares(f, x0, x1)
    
    // 定义评估函数：返回(最大误差, 最大误差位置)
    def evaluateError(c0: Double, c1: Double, c2: Double, numSamples: Int = 200): (Double, Double) = {
      var maxError = 0.0
      var maxErrorPos = 0.0
      
      (0 to numSamples).foreach { i =>
        val t = i.toDouble / numSamples
        val x = x0 + t * delta
        val actual = f(x)
        val approx = c0 + t * delta * (c1 + t * delta * c2)
        val error = abs(actual - approx)
        if (error > maxError) {
          maxError = error
          maxErrorPos = t
        }
      }
      (maxError, maxErrorPos)
    }
    
    // 步骤2: 多尺度坐标下降优化
    var bestC0 = initialCoeff.c0.toDouble
    var bestC1 = initialCoeff.c1.toDouble
    var bestC2 = initialCoeff.c2.toDouble
    var (bestMaxError, _) = evaluateError(bestC0, bestC1, bestC2)
    
    // 多尺度搜索：从粗到细
    val scales = Array(0.1, 0.03, 0.01, 0.003)
    
    scales.foreach { scale =>
      var improved = true
      var iterations = 0
      val maxIterations = 10
      
      while (improved && iterations < maxIterations) {
        improved = false
        iterations += 1
        
        // 6个方向：±c0, ±c1, ±c2
        val directions = Array(
          (scale * abs(bestC0).max(1e-6), 0.0, 0.0),
          (-scale * abs(bestC0).max(1e-6), 0.0, 0.0),
          (0.0, scale * abs(bestC1).max(1e-6), 0.0),
          (0.0, -scale * abs(bestC1).max(1e-6), 0.0),
          (0.0, 0.0, scale * abs(bestC2).max(1e-6)),
          (0.0, 0.0, -scale * abs(bestC2).max(1e-6))
        )
        
        directions.foreach { case (dc0, dc1, dc2) =>
          val c0 = bestC0 + dc0
          val c1 = bestC1 + dc1
          val c2 = bestC2 + dc2
          
          val (maxError, _) = evaluateError(c0, c1, c2)
          
          if (maxError < bestMaxError * 0.999) {  // 至少0.1%的改进
            bestC0 = c0
            bestC1 = c1
            bestC2 = c2
            bestMaxError = maxError
            improved = true
          }
        }
      }
    }
    
    QuadCoeff(bestC0.toFloat, bestC1.toFloat, bestC2.toFloat)
  }
  
  /** 
   * 统一的拟合接口：根据函数类型选择算法
   */
  private def fit3Point(
    f: Double => Double,
    x0: Double,
    x1: Double,
    funcName: String = ""
  ): QuadCoeff = {
    // 使用Min-Max优化（坐标下降法）
    fitMinMax(f, x0, x1)
  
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
    
    val algorithm = "Min-Max (Coordinate Descent)"
    println(s"[LUT Gen] Generating $name with ${segCount} segments using $algorithm...")
    val startTime = System.currentTimeMillis()

    val coeffs = (0 until segCount).map { i =>
      if (i % 20 == 0) print(s".")
      val x0 = xmin + segWidth * i
      val x1 = if (i == segCount - 1) xmax else (x0 + segWidth)
      fit3Point(f, x0, x1, name)
    }
    
    val duration = System.currentTimeMillis() - startTime
    println(s" Done in ${duration}ms")

    LUTData(name, segCount, xmin, xmax, coeffs)
  }

  // 各函数的LUT

  val LUT_SIN: LUTData = generateLUT("sin", x => sin(x), 0.0, 2.0, 64)

  val LUT_LOG2: LUTData = generateLUT("log2", x => log(x) / log(2.0), 1.0, 2.0, 512)

  // EXP2: 修改为 [0.0, 1.0) 范围，匹配小数部分的自然分离
  val LUT_EXP2: LUTData = generateLUT("exp2", x => pow(2.0, x), 0.0, 1.0, 64)

  val LUT_RSQRT_LOW: LUTData = generateLUT("rsqrt_low", x => 1.0 / sqrt(x), 0.5, 1.0, 64)

  val LUT_RSQRT_HIGH: LUTData = generateLUT("rsqrt_high", x => 1.0 / sqrt(x), 1.0, 2.0, 64)

  val LUT_SQRT_LOW: LUTData = generateLUT("sqrt_low", x => sqrt(x), 0.5, 1.0, 64)

  val LUT_SQRT_HIGH: LUTData = generateLUT("sqrt_high", x => sqrt(x), 1.0, 2.0, 64)

  val LUT_RCP: LUTData = generateLUT(
    "rcp",
    x => 1.0 / x,
    1.0,
    2.0,
    128
  )

  // TANH是奇函数，只查询正半轴；|x| >= 8时由后处理直接饱和到±1，
  // 在边界处的绝对误差小于2.4e-7。
  val LUT_TANH: LUTData = generateLUT("tanh", x => tanh(x), 0.0, 8.0, 128)

  // 操作码定义
  val OP_LOG2 = 0
  val OP_EXP2 = 1
  val OP_SIN = 2
  val OP_COS = 3
  val OP_RSQRT = 4
  val OP_RCP = 5
  val OP_TANH = 6
  val OP_SQRT = 7

  val opNameMap: Map[Int, String] = Map(
    OP_LOG2 -> "log2",
    OP_EXP2 -> "exp2",
    OP_SIN -> "sin",
    OP_COS -> "cos",
    OP_RSQRT -> "rsqrt",
    OP_RCP -> "rcp",
    OP_TANH -> "tanh",
    OP_SQRT -> "sqrt"
  )
}
