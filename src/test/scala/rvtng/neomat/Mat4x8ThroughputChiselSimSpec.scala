/*
 * NeoMat Chisel test metadata
 * Tier: Performance
 * Covers: All ten matreg GEMM/Conv cases with the 4x8 configuration.
 * Notes: Uses the same workloads and measurement window as the 16x8 suite.
 */
package rvtng.neomat

class Mat4x8ThroughputChiselSimSpec extends MatShapeThroughputChiselSimSpec(4, 8)
