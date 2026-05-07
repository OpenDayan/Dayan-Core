#pragma once
#include <vector>
#include <math.h>
#include <stdint.h>

static inline float GenRandomFloat(float scale) {
    return (double)scale * (rand() - RAND_MAX/2) / (double)RAND_MAX;
}

static inline std::vector<float> GenRandomFloats(int count, float scale) {
    std::vector<float> r(count);
    for(int i = 0; i < count; i ++) {
        r[i] = GenRandomFloat(scale);
    }
    return r;
}

static inline std::vector<int> GenRandomInt(int count, int scale) {
    std::vector<int> r(count);
    for(int i = 0; i < count ; i ++) {
        r[i] = (long long)scale * (rand() - RAND_MAX / 2) / (long long) RAND_MAX;
    }
    return r;
}

static inline float ScaleToFP32(int scale) {
    return exp2f((float)scale);
}

static inline uint8_t getUpper(uint16_t a) {
    return (a >> 8) & 0xff;
}

static inline uint8_t getLower(uint16_t a) {
    return a & 0xff;
}

// static inline uint16_t FP32ToBF16(float a) {
//     uint32_t aI = *(int*)&a;
//     return (aI >> 16) & 0xffff;
// }

static inline uint16_t FP32ToBF16(float a) {
    union { float f; uint32_t u; } conv = { .f = a };
    uint32_t u = conv.u;

    // Extract exponent bits
    uint32_t exp = u & 0x7F800000;

    // Truncated BF16 value (no rounding yet)
    uint32_t t = (u >> 16) & 0xFFFF;

    // Special cases: infinity and NaN (exponent all ones)
    if (exp == 0x7F800000) {
        if ((u & 0x7FFFFF) == 0) {
            // Infinity: return t (preserves sign)
            return (uint16_t) t;
        } else {
            // NaN: ensure at least one mantissa bit is set (to stay NaN)
            if ((t & 0x007F) == 0) {
                t |= 0x0040;                // set highest mantissa bit (quiet NaN)
            }
            return (uint16_t) t;
        }
    }
    // Low 16 bits of the original mantissa (bits 15..0)
    uint32_t low = u & 0xFFFF;

    // Round-to-nearest-even decision
    if (low > 0x8000 || (low == 0x8000 && (t & 1))) {
        t += 1;   // rounding may cause overflow to infinity (handled naturally)
    }

    return (uint16_t)t;
}

static inline float BF16ToFP32(uint16_t a) {
    uint32_t e = a << 16;
    float aF = *(float*)&e;
    return aF;
}

static inline float BF16Clip(float a) {
    return BF16ToFP32(FP32ToBF16(a));
}

union fp32_int32 {
    float f;
    uint32_t bits;
};

static inline uint32_t FP32ToSExp(float a) {
    fp32_int32 f;
    f.f = a;
    int raw_exp = (f.bits & (0xff << 23)) >> 23;
    int newval = raw_exp + 1 - 127; // [-126, 129]
    return newval & 0x1ff;
}

static inline uint32_t FP32ToSFrac(float a, int width) {
    fp32_int32 f;
    f.f = a;
    uint32_t sgn = (f.bits & (0x1 << 31)) >> 31;
    uint32_t raw_exp = (f.bits & (0xff << 23)) >> 23;
    int64_t  raw_frac = f.bits & (0x7fffff);
    if(raw_exp) raw_frac |= 0x800000;
    if(sgn) raw_frac = -raw_frac; // Width == 25, s.24
    if(width < 25) raw_frac = raw_frac >> (25 - width);
    else raw_frac = raw_frac << (width - 25);
    return raw_frac & ((1ull << (unsigned long long)width) - 1);
}

template<int N>
constexpr int exp_i2() {
    return 1 << N;
}

template<int N>
constexpr float exp_f2() {
    if constexpr (N>0) return exp_f2<N-1>()*2;
    if constexpr (N<0) return exp_f2<N+1>()/2;
    if constexpr (N==0) return 1.;
    return 0.; // This should never happen, but just in case.
}

template<int _E> //, int M=7-E>  1.7 bits!
struct FP8 {
    uint8_t bits;
    using type = FP8<_E>;
    static constexpr int E      = _E;
    static constexpr int M      = (7-_E);
    static constexpr int E_BIAS = exp_i2<E-1>()-1;
    static constexpr float MAX  = (2-exp_f2<-M+1>())*exp_f2<exp_i2<E-1>()>();
    static constexpr float MIN  = exp_f2<-M>()*exp_f2<2-exp_i2<E-1>()>();
};
// template<int E>
// inline float to_float(const FP8<E>& in) {
//     fp32_int32 out = {0};
//     out.bits = in.bits & 0x80;
//     out.bits <<= 24;
//     uint32_t _bits = in.bits & 0x7F;
//     _bits <<= (23-FP8<E>::M);
//     out.bits |= _bits;
//     out.f *= exp_f2<127-FP8<E>::E_BIAS>();
//     return out.f;
// }
// TODO: Fixme, Not working in RISCV
static int isubnorm[8] = {
            0x00000000,
            0x3b000000,
            0x3b800000,
            0x3bc00000,
            0x3c000000,
            0x3c200000,
            0x3c400000,
            0x3c600000};
template<int E>
inline float FP8ToFP32(uint8_t r) {
    FP8<E> in;
    in.bits = r;
    fp32_int32 out = {0};
    out.bits = in.bits & 0x80;
    out.bits <<= 24;
    if(E == 4) {
        if((in.bits & 0x7f) < 0x08) {
            out.bits |= isubnorm[in.bits & 0x7f];
            return out.f;
        }
    }
    uint32_t _bits = in.bits & 0x7F;
    _bits <<= (23-FP8<E>::M);
    out.bits |= _bits;
    out.f *= exp_f2<127-FP8<E>::E_BIAS>();
    return out.f;
}
// template<int E>
// inline float fp8Mul(const FP8<E>& a, const FP8<E>& b) {
//     fp32_int32 out = {0};
//     out.bits = (a.bits ^ b.bits) & 0x80;
//     out.bits <<= 24;
//     // Calculate mantissa
//     long mant_a = (a.bits & ((1 << FP8<E>::M) - 1));
//     long mant_b = (b.bits & ((1 << FP8<E>::M) - 1));
//     // Calculate exponent
//     long exp_a = (a.bits >> FP8<E>::M) & ((1 << E) - 1);
//     long exp_b = (a.bits >> FP8<E>::M) & ((1 << E) - 1);
//     // Handle subnormal numbers
//     if(exp_a) mant_a |= (1 << FP8<E>::M); // mant_a is Q1.M
//     if(exp_b) mant_b |= (1 << FP8<E>::M); // mant_b is Q1.M
//     long exp = exp_a + exp_b - FP8<E>::E_BIAS;
//     long mant = mant_a * mant_b; // mant is Q2.2M
//     mant = (mant >> FP8<E>::M) + (mant & ((1 << FP8<E>::M) - 1)) ? 1 : 0; // mant is Q2.M
//     long mant_clz = __builtin_clz(mant);
//     const machine_width = sizeof(long) * 8;
//     long width = machine_width - mant_clz;
//     if(width == 0) return 0.0f;
//     return out.f;
// }
template<int E>
inline uint8_t FP32ToFP8(float value) {
    FP8<E> out;
    fp32_int32 in = {value};
    out.bits = (in.bits >> 24) & 0x80;
    in.bits &= 0x7fffffff;
    if (in.f >= FP8<E>::MAX) {
        out.bits |= 0x7E;
    } else if (in.f < FP8<E>::MIN) { // => 0.
    } else if(E == 4 && in.bits < 0x3C800000) { // 2^-6
        if(in.bits >= 0x3c500000)      out.bits |= 0x7;
        else if(in.bits >= 0x3c300000) out.bits |= 0x6;
        else if(in.bits >= 0x3c100000) out.bits |= 0x5;
        else if(in.bits >= 0x3be00000) out.bits |= 0x4;
        else if(in.bits >= 0x3ba00000) out.bits |= 0x3;
        else if(in.bits >= 0x3b400000) out.bits |= 0x2;
        else if(in.bits >  0x3a000000) out.bits |= 0x1;
        return out.bits;
    } else {
        in.f *= exp_f2<FP8<E>::E_BIAS-127>();
        uint32_t eps = (0x3fffff>>FP8<E>::M) + ((in.bits >> (23-FP8<E>::M)) & 0x1);
        in.bits += eps;
        out.bits |= (in.bits >> (23-FP8<E>::M)) & 0x7F;
    }
    return out.bits;
}

typedef int (*resultHandlerT)(int m, int n, float);

// Standard FP8 Matrix Multiplication Impl.
void CalcFP8MatMul(uint8_t* a, uint8_t* b, resultHandlerT c, int tM, int tN, int tK) {
    float A[tK];
    for(int m = 0 ; m < tM; m ++) {
        // A Array
        for(int k = 0; k < tK; k ++) {
            A[k] = FP8ToFP32<4>(a[m * tK + k]);
        }
        for(int n = 0 ; n < tN ; n ++) {
            float acc = 0.f;
            for(int k = 0; k < tK; k ++) {
                acc += A[k] * FP8ToFP32<4>(b[n * tK + k]);
            }
            // c[m * tN] = acc;
            if(c(m, n, acc)) return;
        }
    }
}

// ============ SignedFIX / SignedFP Utility Functions ============
// SignedFIX(wI, wF): signed fixed-point, value = data * 2^(-wF)
// SignedFP(wE, wI, wF): signed floating-point, value = frac_data * 2^(-wF) * 2^exp

struct SignedFPRep {
    int64_t exp;
    int64_t frac_data;
};

// 辅助函数：对称舍入（远离零方向），用于右移时四舍五入
static inline int64_t roundDiv2(int64_t a) {
    // 等价于 (a + (a >= 0 ? 1 : -1)) >> 1，确保正负数对称
    return (a >= 0) ? ((a + 1) >> 1) : ((a - 1) >> 1);
}

// Convert float to SignedFIX data representation
static inline int64_t floatToSignedFIX(float value, int wI, int wF) {
    double scaled = (double)value * exp2((double)wF);
    int width = wI + wF;
    int64_t maxVal = (1LL << (width - 1)) - 1;
    int64_t minVal = -(1LL << (width - 1));
    int64_t data = (int64_t)round(scaled);
    if (data > maxVal) data = maxVal;
    if (data < minVal) data = minVal;
    return data;
}

// Convert SignedFIX data back to FP32 (software reference model)
static inline float signedFIXToFP32(int64_t data, int wF) {
    return (float)((double)data * exp2((double)-wF));
}

// Convert FP32 bit pattern directly to SignedFIX data (software reference for fromFN)
static inline int64_t fp32ToSignedFIX(uint32_t fpBits, int wI, int wF) {
    float value = *(float*)&fpBits;
    return floatToSignedFIX(value, wI, wF);
}

// Convert float to SignedFP(wE, wI, wF) representation
static inline SignedFPRep floatToSignedFP(float value, int wE, int wI, int wF) {
    SignedFPRep rep = {0, 0};
    int fracWidth = wI + wF;
    int64_t maxFrac = (1LL << (fracWidth - 1)) - 1;
    int64_t minFrac = -(1LL << (fracWidth - 1));
    int64_t maxExp = (1LL << (wE - 1)) - 1;
    int64_t minExp = -(1LL << (wE - 1));

    if (value == 0.0f) return rep;

    // 1. 初始 exp = 0
    double scaled = (double)value * exp2((double)wF);
    int64_t frac = (int64_t)round(scaled);   // 四舍五入（远离零）

    if (frac == 0) {
        // 值过小，递减 exp 直到获得非零尾数
        for (int64_t e = -1; e >= minExp; e--) {
            scaled = (double)value * exp2((double)(wF - e));
            frac = (int64_t)round(scaled);
            if (frac != 0) {
                rep.exp = e;
                rep.frac_data = frac;
                return rep;
            }
        }
        // 即使达到最小 exp 仍为零，强制设为最小非零值（保留符号）
        rep.exp = minExp;
        rep.frac_data = (value > 0.0f) ? 1 : -1;
        return rep;
    }

    int64_t exp = 0;

    // 2. 左移归一化：尽可能扩大尾数以保留精度（同时降低指数）
    // 安全比较，避免 frac*2 溢出
    while (exp > minExp) {
        if (frac >= 0) {
            if (frac > maxFrac / 2) break;        // 左移会溢出
            frac *= 2;
        } else {
            if (frac < minFrac / 2) break;        // 注意：负边界也要防溢出
            frac *= 2;
        }
        exp--;
    }

    // 3. 右移处理溢出（尾数超出可表示范围）
    while ((frac > maxFrac || frac < minFrac) && exp < maxExp) {
        frac = roundDiv2(frac);                  // 对称舍入
        exp++;
    }

    // 4. 饱和处理
    if (frac > maxFrac) frac = maxFrac;
    if (frac < minFrac) frac = minFrac;
    if (exp > maxExp) exp = maxExp;
    if (exp < minExp) exp = minExp;

    rep.exp = exp;
    rep.frac_data = frac;
    return rep;
}

// Convert SignedFP representation back to FP32 (software reference model)
static inline float signedFPToFP32(int64_t exp, int64_t frac_data, int wF) {
    return (float)((double)frac_data * exp2((double)(-wF + exp)));
}