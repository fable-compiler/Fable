import 'dart:typed_data';

import 'System.dart' as system;

enum MidpointRounding {
  toEven, // Banker's rounding (System.Decimal default)
  awayFromZero, // Standard commercial rounding
}

class Decimal implements Comparable<Decimal> {
  static const int _mask24 = 0xFFFFFF; // 2^24 - 1
  static const int _base24 = 0x1000000; // 2^24
  static const int _chunkBase = 10000000; // 10^7 (fits in 24 bits)
  static const int maxScale = 28;
  static const bool _isWeb = identical(0, 0.0);

  // Reusable isolate-local scratch buffers for zero-allocation operations
  static final Uint32List _divU = Uint32List(8);
  static final Uint32List _divV = Uint32List(4);
  static final Uint32List _divQ = Uint32List(8);
  static final Uint32List _knuthU = Uint32List(9);
  static final Uint32List _knuthV = Uint32List(4);
  static final Uint32List _work5 = Uint32List(5);
  static final Uint32List _wideA = Uint32List(8);
  static final Uint32List _wideB = Uint32List(8);
  static final Uint16List _charBuf = Uint16List(32);

  // 96-bit unsigned mantissa in little-endian 24-bit limbs:
  // value = m0 + (m1 << 24) + (m2 << 48) + (m3 << 72)
  final int m0;
  final int m1;
  final int m2;
  final int m3;

  final int scale; // 0 to 28
  final bool isNegative;

  const Decimal._(
    this.m0,
    this.m1,
    this.m2,
    this.m3,
    this.scale,
    this.isNegative,
  );

  static const Decimal zero = Decimal._(0, 0, 0, 0, 0, false);
  static const Decimal one = Decimal._(1, 0, 0, 0, 0, false);

  /// MaxValue: 79,228,162,514,264,337,593,543,950,335
  static const Decimal maxValue = Decimal._(
    0xFFFFFF,
    0xFFFFFF,
    0xFFFFFF,
    0xFFFFFF,
    0,
    false,
  );

  /// MinValue: -79,228,162,514,264,337,593,543,950,335
  static const Decimal minValue = Decimal._(
    0xFFFFFF,
    0xFFFFFF,
    0xFFFFFF,
    0xFFFFFF,
    0,
    true,
  );

  bool get isZero => m0 == 0 && m1 == 0 && m2 == 0 && m3 == 0;

  static const List<double> _doublePow10 = <double>[
    1e0,
    1e1,
    1e2,
    1e3,
    1e4,
    1e5,
    1e6,
    1e7,
    1e8,
    1e9,
    1e10,
    1e11,
    1e12,
    1e13,
    1e14,
    1e15,
    1e16,
    1e17,
    1e18,
    1e19,
    1e20,
    1e21,
    1e22,
    1e23,
    1e24,
    1e25,
    1e26,
    1e27,
    1e28,
  ];

  // Precomputed 10^0 .. 10^28 split into four 24-bit limbs (116 ints total)
  static const List<int> _pow10Table = <int>[
    1, 0, 0, 0, // 10^0
    10, 0, 0, 0, // 10^1
    100, 0, 0, 0, // 10^2
    1000, 0, 0, 0, // 10^3
    10000, 0, 0, 0, // 10^4
    100000, 0, 0, 0, // 10^5
    1000000, 0, 0, 0, // 10^6
    10000000, 0, 0, 0, // 10^7
    16113920, 5, 0, 0, // 10^8
    10144256, 59, 0, 0, // 10^9
    779264, 596, 0, 0, // 10^10
    7792640, 5960, 0, 0, // 10^11
    10817536, 59604, 0, 0, // 10^12
    7512064, 596046, 0, 0, // 10^13
    8011776, 5960464, 0, 0, // 10^14
    13008896, 9272996, 3, 0, // 10^15
    12648448, 8843887, 35, 0, // 10^16
    9043968, 4552797, 355, 0, // 10^17
    6553600, 11973543, 3552, 0, // 10^18
    15204352, 2294921, 35527, 0, // 10^19
    1048576, 6172003, 355271, 0, // 10^20
    10485760, 11388382, 3552713, 0, // 10^21
    4194304, 13220530, 1972704, 2, // 10^22
    8388608, 14764790, 2949831, 21, // 10^23
    0, 13430177, 12721102, 211, // 10^24
    0, 84042, 9770516, 2117, // 10^25
    0, 840420, 13819080, 21175, // 10^26
    0, 8404200, 3973072, 211758, // 10^27
    0, 155920, 6176293, 2117582, // 10^28
  ];

  // ---------------------------------------------------------------------------
  // Constructors, Binary Interop & Zero-Allocation Parsing
  // ---------------------------------------------------------------------------

  factory Decimal.fromInt(int value) {
    if (value == 0) return zero;
    if (!_isWeb && value == (-9223372036854775807 - 1)) {
      return const Decimal._(0, 0, 32768, 0, 0, true);
    }
    final neg = value < 0;
    var v = value.abs();
    final l0 = v & _mask24;
    v ~/= _base24;
    final l1 = v & _mask24;
    v ~/= _base24;
    final l2 = v & _mask24;
    return Decimal._(l0, l1, l2, 0, 0, neg);
  }

  /// Reconstructs from .NET `Decimal.GetBits(d)` (4 signed/unsigned 32-bit ints)
  factory Decimal.fromInt32Bits(List<int> bits) {
    if (bits.length != 4) {
      throw ArgumentError('Expected 4 32-bit integers');
    }
    final lo = bits[0] & 0xFFFFFFFF;
    final mid = bits[1] & 0xFFFFFFFF;
    final hi = bits[2] & 0xFFFFFFFF;
    final flags = bits[3] & 0xFFFFFFFF;

    final neg = (flags & 0x80000000) != 0;
    final scale = (flags >> 16) & 0xFF;
    if (scale > maxScale) {
      throw RangeError('Invalid scale in flags: $scale');
    }

    final l0 = lo & _mask24;
    final l1 = ((lo >> 24) | (mid << 8)) & _mask24;
    final l2 = ((mid >> 16) | (hi << 16)) & _mask24;
    final l3 = (hi >> 8) & _mask24;

    if (l0 == 0 && l1 == 0 && l2 == 0 && l3 == 0) {
      return scale == 0 ? zero : Decimal._(0, 0, 0, 0, scale, neg);
    }
    return Decimal._(l0, l1, l2, l3, scale, neg);
  }

  /// Exports to .NET `Decimal.GetBits()` layout: `[lo, mid, hi, flags]`
  Int32List toInt32Bits() {
    final lo = (m0 | ((m1 & 0xFF) << 24)) & 0xFFFFFFFF;
    final mid = ((m1 >> 8) | ((m2 & 0xFFFF) << 16)) & 0xFFFFFFFF;
    final hi = ((m2 >> 16) | (m3 << 8)) & 0xFFFFFFFF;
    final flags = ((isNegative ? 0x80000000 : 0) | (scale << 16)) & 0xFFFFFFFF;
    return Int32List.fromList([lo, mid, hi, flags]);
  }

  factory Decimal.parse(String input) {
    input = _normalizeDecimalInput(input);
    var start = 0;
    var end = input.length;
    while (start < end && input.codeUnitAt(start) <= 32) {
      start++;
    }
    while (end > start && input.codeUnitAt(end - 1) <= 32) {
      end--;
    }
    if (start == end)
      throw system.FormatException_$ctor_Z721C83C5('Empty string');

    var neg = false;
    final firstChar = input.codeUnitAt(start);
    if (firstChar == 45 /* '-' */ ) {
      neg = true;
      start++;
    } else if (firstChar == 43 /* '+' */ ) {
      start++;
    }

    // Locate optional exponent ('e' or 'E')
    var expIdx = -1;
    for (var i = start; i < end; i++) {
      final c = input.codeUnitAt(i);
      if (c == 101 || c == 69) {
        expIdx = i;
        break;
      }
    }

    // Strict ASCII exponent parsing (zero substring allocations, rejects hex)
    var exponent = 0;
    final numEnd = expIdx == -1 ? end : expIdx;
    if (expIdx != -1) {
      var p = expIdx + 1;
      if (p >= end) throw FormatException('Invalid exponent in $input');
      var expNeg = false;
      final expSign = input.codeUnitAt(p);
      if (expSign == 45 /* '-' */ ) {
        expNeg = true;
        p++;
      } else if (expSign == 43 /* '+' */ ) {
        p++;
      }
      if (p >= end) throw FormatException('Invalid exponent in $input');
      while (p < end) {
        final d = input.codeUnitAt(p) - 48;
        if (d < 0 || d > 9) throw FormatException('Invalid exponent in $input');
        if (exponent <= 1000) {
          exponent = exponent * 10 + d;
        }
        // if (exponent > 1000) {
        //   throw RangeError('Exponent out of range in $input');
        // }
        p++;
      }
      if (expNeg) exponent = -exponent;
    }

    // Locate optional decimal point '.'
    var dotIdx = -1;
    for (var i = start; i < numEnd; i++) {
      if (input.codeUnitAt(i) == 46 /* '.' */ ) {
        if (dotIdx != -1) throw FormatException('Invalid decimal: $input');
        dotIdx = i;
      }
    }

    final intStart = start;
    final intEnd = dotIdx == -1 ? numEnd : dotIdx;
    final fracStart = dotIdx == -1 ? numEnd : dotIdx + 1;
    final fracEnd = numEnd;

    final intLen = intEnd - intStart;
    final fracLen = fracEnd - fracStart;
    final totalDigits = intLen + fracLen;
    if (totalDigits == 0) throw FormatException('Invalid decimal: $input');

    // Validate all characters are ASCII digits '0'..'9'
    for (var i = intStart; i < intEnd; i++) {
      final d = input.codeUnitAt(i) - 48;
      if (d < 0 || d > 9) throw FormatException('Invalid digit in $input');
    }
    for (var i = fracStart; i < fracEnd; i++) {
      final d = input.codeUnitAt(i) - 48;
      if (d < 0 || d > 9) throw FormatException('Invalid digit in $input');
    }

    int digitAt(int idx) {
      if (idx < intLen) {
        return input.codeUnitAt(intStart + idx) - 48;
      }
      return input.codeUnitAt(fracStart + (idx - intLen)) - 48;
    }

    // Skip leading zeros
    var firstNonZero = 0;
    while (firstNonZero < totalDigits && digitAt(firstNonZero) == 0) {
      firstNonZero++;
    }

    var scale = fracLen - exponent;
    if (firstNonZero == totalDigits) {
      if (scale <= 0) return zero;
      final clampedScale = scale > maxScale ? maxScale : scale;
      return Decimal._(0, 0, 0, 0, clampedScale, false);
    }

    // Handle >28 fractional digits by rounding excess digits with Banker's rounding
    var effectiveDigits = totalDigits;
    var guardDigit = 0;
    var hasSticky = false;

    if (scale > maxScale) {
      final excess = scale - maxScale;
      final keepEnd = totalDigits - excess;
      if (keepEnd < firstNonZero) {
        return Decimal._(0, 0, 0, 0, maxScale, false);
      }
      if (keepEnd < totalDigits) {
        guardDigit = digitAt(keepEnd);
        for (var k = keepEnd + 1; k < totalDigits; k++) {
          if (digitAt(k) != 0) {
            hasSticky = true;
            break;
          }
        }
      }
      effectiveDigits = keepEnd;
      scale = maxScale;
    }

    var l0 = 0, l1 = 0, l2 = 0, l3 = 0;
    var i = firstNonZero;
    while (i < effectiveDigits) {
      final remaining = effectiveDigits - i;
      final chunkLen = remaining >= 7 ? 7 : remaining;
      var chunkVal = 0;
      var mult = 1;

      for (var k = 0; k < chunkLen; k++) {
        chunkVal = chunkVal * 10 + digitAt(i + k);
        mult *= 10;
      }

      var carry = chunkVal;
      var t = l0 * mult + carry;
      l0 = t & _mask24;
      carry = t ~/ _base24;
      t = l1 * mult + carry;
      l1 = t & _mask24;
      carry = t ~/ _base24;
      t = l2 * mult + carry;
      l2 = t & _mask24;
      carry = t ~/ _base24;
      t = l3 * mult + carry;
      l3 = t & _mask24;
      carry = t ~/ _base24;

      if (carry != 0) {
        throw RangeError('Overflow: $input exceeds 96-bit Decimal capacity');
      }
      i += chunkLen;
    }

    if (scale < 0) {
      final scaled = _mulPow10(l0, l1, l2, l3, -scale);
      if (scaled == null) {
        throw RangeError('Overflow: $input exceeds 96-bit Decimal capacity');
      }
      l0 = scaled.$1;
      l1 = scaled.$2;
      l2 = scaled.$3;
      l3 = scaled.$4;
      scale = 0;
    }

    if (guardDigit > 5 || (guardDigit == 5 && (hasSticky || (l0 & 1) == 1))) {
      var carry = 1;
      var t = l0 + carry;
      l0 = t & _mask24;
      carry = t ~/ _base24;
      t = l1 + carry;
      l1 = t & _mask24;
      carry = t ~/ _base24;
      t = l2 + carry;
      l2 = t & _mask24;
      carry = t ~/ _base24;
      t = l3 + carry;
      l3 = t & _mask24;
      carry = t ~/ _base24;
      if (carry != 0) {
        throw RangeError('Overflow: $input exceeds 96-bit Decimal capacity');
      }
    }

    if (l0 == 0 && l1 == 0 && l2 == 0 && l3 == 0) {
      return scale == 0 ? zero : Decimal._(0, 0, 0, 0, scale, false);
    }
    return Decimal._(l0, l1, l2, l3, scale, neg);
  }

  static Decimal? tryParse(String input) {
    try {
      return Decimal.parse(input);
    } on FormatException {
      return null;
    } on RangeError {
      return null;
    }
  }

  // ---------------------------------------------------------------------------
  // Zero-Allocation Arithmetic (+, -, *, /, %)
  // ---------------------------------------------------------------------------

  Decimal operator -() =>
      isZero ? zero : Decimal._(m0, m1, m2, m3, scale, !isNegative);

  Decimal operator +(Decimal other) {
    if (isZero) return other;
    if (other.isZero) return this;

    var a0 = m0, a1 = m1, a2 = m2, a3 = m3, aScale = scale;
    var b0 = other.m0,
        b1 = other.m1,
        b2 = other.m2,
        b3 = other.m3,
        bScale = other.scale;

    if (aScale != bScale) {
      if (aScale < bScale) {
        final scaled = _mulPow10(a0, a1, a2, a3, bScale - aScale);
        if (scaled != null) {
          a0 = scaled.$1;
          a1 = scaled.$2;
          a2 = scaled.$3;
          a3 = scaled.$4;
          aScale = bScale;
        } else {
          return _addWide(other);
        }
      } else {
        final scaled = _mulPow10(b0, b1, b2, b3, aScale - bScale);
        if (scaled != null) {
          b0 = scaled.$1;
          b1 = scaled.$2;
          b2 = scaled.$3;
          b3 = scaled.$4;
          bScale = aScale;
        } else {
          return _addWide(other);
        }
      }
    }

    if (isNegative == other.isNegative) {
      var sum = a0 + b0;
      final r0 = sum & _mask24;
      var carry = sum ~/ _base24;

      sum = a1 + b1 + carry;
      final r1 = sum & _mask24;
      carry = sum ~/ _base24;

      sum = a2 + b2 + carry;
      final r2 = sum & _mask24;
      carry = sum ~/ _base24;

      sum = a3 + b3 + carry;
      final r3 = sum & _mask24;
      carry = sum ~/ _base24;

      if (carry != 0) {
        if (aScale > 0) return _addWide(other);
        throw RangeError('Decimal addition overflow');
      }
      return Decimal._(r0, r1, r2, r3, aScale, isNegative);
    } else {
      final cmp = _cmp4(a0, a1, a2, a3, b0, b1, b2, b3);
      if (cmp == 0) return Decimal._(0, 0, 0, 0, aScale, false);
      final aLarger = cmp > 0;
      final resultNeg = aLarger ? isNegative : other.isNegative;

      final x0 = aLarger ? a0 : b0, y0 = aLarger ? b0 : a0;
      final x1 = aLarger ? a1 : b1, y1 = aLarger ? b1 : a1;
      final x2 = aLarger ? a2 : b2, y2 = aLarger ? b2 : a2;
      final x3 = aLarger ? a3 : b3, y3 = aLarger ? b3 : a3;

      var borrow = 0;
      var d0 = x0 - y0;
      if (d0 < 0) {
        d0 += _base24;
        borrow = 1;
      }

      var d1 = x1 - y1 - borrow;
      if (d1 < 0) {
        d1 += _base24;
        borrow = 1;
      } else {
        borrow = 0;
      }

      var d2 = x2 - y2 - borrow;
      if (d2 < 0) {
        d2 += _base24;
        borrow = 1;
      } else {
        borrow = 0;
      }

      var d3 = x3 - y3 - borrow;
      return Decimal._(d0, d1, d2, d3, aScale, resultNeg);
    }
  }

  Decimal _addWide(Decimal other) {
    final targetScale = scale > other.scale ? scale : other.scale;
    final aBuf = _wideA
      ..[0] = m0
      ..[1] = m1
      ..[2] = m2
      ..[3] = m3
      ..[4] = 0
      ..[5] = 0
      ..[6] = 0
      ..[7] = 0;
    final bBuf = _wideB
      ..[0] = other.m0
      ..[1] = other.m1
      ..[2] = other.m2
      ..[3] = other.m3
      ..[4] = 0
      ..[5] = 0
      ..[6] = 0
      ..[7] = 0;

    if (scale < targetScale) {
      _mulPow10Wide(aBuf, targetScale - scale);
    }
    if (other.scale < targetScale) {
      _mulPow10Wide(bBuf, targetScale - other.scale);
    }

    var resScale = targetScale;
    var resNeg = isNegative;

    if (isNegative == other.isNegative) {
      var carry = 0;
      for (var i = 0; i < 8; i++) {
        final s = aBuf[i] + bBuf[i] + carry;
        aBuf[i] = s & _mask24;
        carry = s ~/ _base24;
      }
    } else {
      var cmp = 0;
      for (var i = 7; i >= 0; i--) {
        if (aBuf[i] != bBuf[i]) {
          cmp = aBuf[i].compareTo(bBuf[i]);
          break;
        }
      }
      if (cmp == 0) return Decimal._(0, 0, 0, 0, targetScale, false);
      final aLarger = cmp > 0;
      resNeg = aLarger ? isNegative : other.isNegative;
      final big = aLarger ? aBuf : bBuf;
      final small = aLarger ? bBuf : aBuf;

      var borrow = 0;
      for (var i = 0; i < 8; i++) {
        var d = big[i] - small[i] - borrow;
        if (d < 0) {
          d += _base24;
          borrow = 1;
        } else {
          borrow = 0;
        }
        aBuf[i] = d;
      }
    }

    var lastRem = 0;
    var hasSticky = false;
    while (resScale > 0 &&
        (aBuf[4] != 0 || aBuf[5] != 0 || aBuf[6] != 0 || aBuf[7] != 0)) {
      if (lastRem != 0) hasSticky = true;
      lastRem = _divMod10(aBuf);
      resScale--;
    }

    if (aBuf[4] != 0 || aBuf[5] != 0 || aBuf[6] != 0 || aBuf[7] != 0) {
      throw RangeError('Decimal addition overflow');
    }

    if (lastRem > 5 || (lastRem == 5 && (hasSticky || (aBuf[0] & 1) == 1))) {
      _addOne(aBuf);
      if (aBuf[4] != 0) {
        if (resScale == 0) throw RangeError('Decimal addition overflow');
        _divMod10(aBuf);
        resScale--;
      }
    }

    if (aBuf[0] == 0 && aBuf[1] == 0 && aBuf[2] == 0 && aBuf[3] == 0)
      return zero;
    return Decimal._(aBuf[0], aBuf[1], aBuf[2], aBuf[3], resScale, resNeg);
  }

  Decimal operator -(Decimal other) => this + (-other);

  Decimal operator *(Decimal other) {
    if (isZero || other.isZero) {
      // .NET preserves the sum of scales for zero products (0.0 * 5 = 0.00)
      final zeroScale = scale + other.scale;
      return zeroScale <= maxScale
          ? Decimal._(0, 0, 0, 0, zeroScale, false)
          : zero;
    }

    var p0 = 0, p1 = 0, p2 = 0, p3 = 0, p4 = 0, p5 = 0, p6 = 0, p7 = 0;
    var c = 0, t = 0;

    if (m0 != 0) {
      t = m0 * other.m0;
      p0 = t & _mask24;
      c = t ~/ _base24;
      t = m0 * other.m1 + c;
      p1 = t & _mask24;
      c = t ~/ _base24;
      t = m0 * other.m2 + c;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = m0 * other.m3 + c;
      p3 = t & _mask24;
      p4 = t ~/ _base24;
    }
    if (m1 != 0) {
      t = p1 + m1 * other.m0;
      p1 = t & _mask24;
      c = t ~/ _base24;
      t = p2 + m1 * other.m1 + c;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = p3 + m1 * other.m2 + c;
      p3 = t & _mask24;
      c = t ~/ _base24;
      t = p4 + m1 * other.m3 + c;
      p4 = t & _mask24;
      p5 = t ~/ _base24;
    }
    if (m2 != 0) {
      t = p2 + m2 * other.m0;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = p3 + m2 * other.m1 + c;
      p3 = t & _mask24;
      c = t ~/ _base24;
      t = p4 + m2 * other.m2 + c;
      p4 = t & _mask24;
      c = t ~/ _base24;
      t = p5 + m2 * other.m3 + c;
      p5 = t & _mask24;
      p6 = t ~/ _base24;
    }
    if (m3 != 0) {
      t = p3 + m3 * other.m0;
      p3 = t & _mask24;
      c = t ~/ _base24;
      t = p4 + m3 * other.m1 + c;
      p4 = t & _mask24;
      c = t ~/ _base24;
      t = p5 + m3 * other.m2 + c;
      p5 = t & _mask24;
      c = t ~/ _base24;
      t = p6 + m3 * other.m3 + c;
      p6 = t & _mask24;
      p7 = t ~/ _base24;
    }

    var newScale = scale + other.scale;
    final resultNeg = isNegative != other.isNegative;

    if (newScale <= maxScale && p4 == 0 && p5 == 0 && p6 == 0 && p7 == 0) {
      return Decimal._(p0, p1, p2, p3, newScale, resultNeg);
    }

    final prod = _divU
      ..[0] = p0
      ..[1] = p1
      ..[2] = p2
      ..[3] = p3
      ..[4] = p4
      ..[5] = p5
      ..[6] = p6
      ..[7] = p7;

    var lastRem = 0;
    var hasSticky = false;
    while (newScale > 0 &&
        (newScale > maxScale ||
            prod[4] != 0 ||
            prod[5] != 0 ||
            prod[6] != 0 ||
            prod[7] != 0)) {
      if (lastRem != 0) hasSticky = true;
      lastRem = _divMod10(prod);
      newScale--;
    }

    if (prod[4] != 0 || prod[5] != 0 || prod[6] != 0 || prod[7] != 0) {
      throw RangeError('Decimal multiplication overflow');
    }

    if (lastRem > 5 || (lastRem == 5 && (hasSticky || (prod[0] & 1) == 1))) {
      _addOne(prod);
      if (prod[4] != 0) {
        if (newScale == 0) throw RangeError('Decimal multiplication overflow');
        _divMod10(prod);
        newScale--;
      }
    }

    if (prod[0] == 0 && prod[1] == 0 && prod[2] == 0 && prod[3] == 0)
      return zero;
    return Decimal._(prod[0], prod[1], prod[2], prod[3], newScale, resultNeg);
  }

  Decimal operator /(Decimal other) {
    if (other.isZero) throw IntegerDivisionByZeroException();
    if (isZero) return zero;

    final resultNeg = isNegative != other.isNegative;
    final dividend = _divU
      ..[0] = m0
      ..[1] = m1
      ..[2] = m2
      ..[3] = m3
      ..[4] = 0
      ..[5] = 0
      ..[6] = 0
      ..[7] = 0;
    final divisor = _divV
      ..[0] = other.m0
      ..[1] = other.m1
      ..[2] = other.m2
      ..[3] = other.m3;

    var currentScale = scale - other.scale;

    while (dividend[7] < (_base24 ~/ 10) && currentScale < 56) {
      _mul10InPlace(dividend);
      currentScale++;
    }

    if (currentScale < 0) {
      throw RangeError('Decimal division overflow');
    }

    final q = _knuthDiv(dividend, divisor);
    var addedScale = currentScale - (scale - other.scale);

    var lastRem = 0;
    var hasSticky = false;
    while (currentScale > 0 &&
        (currentScale > maxScale ||
            q[4] != 0 ||
            q[5] != 0 ||
            q[6] != 0 ||
            q[7] != 0)) {
      if (lastRem != 0) hasSticky = true;
      lastRem = _divMod10(q);
      currentScale--;
      if (addedScale > 0) addedScale--;
    }

    if (q[4] != 0 || q[5] != 0 || q[6] != 0 || q[7] != 0) {
      throw RangeError('Decimal division overflow');
    }

    if (lastRem > 5 || (lastRem == 5 && (hasSticky || (q[0] & 1) == 1))) {
      _addOne(q);
      if (q[4] != 0) {
        if (currentScale == 0) throw RangeError('Decimal division overflow');
        _divMod10(q);
        currentScale--;
        if (addedScale > 0) addedScale--;
      }
    }

    if (q[0] == 0 && q[1] == 0 && q[2] == 0 && q[3] == 0) return zero;

    final q4 = _divV
      ..[0] = q[0]
      ..[1] = q[1]
      ..[2] = q[2]
      ..[3] = q[3];
    while (addedScale > 0 && currentScale > 0) {
      final prev0 = q4[0], prev1 = q4[1], prev2 = q4[2], prev3 = q4[3];
      if (_divMod10(q4) == 0) {
        currentScale--;
        addedScale--;
      } else {
        q4[0] = prev0;
        q4[1] = prev1;
        q4[2] = prev2;
        q4[3] = prev3;
        break;
      }
    }

    return Decimal._(q4[0], q4[1], q4[2], q4[3], currentScale, resultNeg);
  }

  /// Returns exact unnormalized remainder `uIn mod vIn` (supports up to 8-limb divisor)
  static Uint32List _knuthMod(Uint32List uIn, Uint32List vIn) {
    final rem = _divV
      ..[0] = 0
      ..[1] = 0
      ..[2] = 0
      ..[3] = 0;

    var n = vIn.length;
    while (n > 1 && vIn[n - 1] == 0) {
      n--;
    }

    if (n == 1) {
      final d = vIn[0];
      var r = 0;
      for (var i = 7; i >= 0; i--) {
        r = (r * _base24 + uIn[i]) % d;
      }
      rem[0] = r;
      return rem;
    }

    var mPlusN = 8;
    while (mPlusN > 1 && uIn[mPlusN - 1] == 0) {
      mPlusN--;
    }
    final m = mPlusN - n;

    final shift = 24 - vIn[n - 1].bitLength;
    final mulShift = 1 << shift;
    final divShift = 1 << (24 - shift);

    // Reuse _divQ (8 limbs) for normalized divisor v
    final v = _divQ;
    for (var i = n - 1; i > 0; i--) {
      v[i] = ((vIn[i] * mulShift) | (vIn[i - 1] ~/ divShift)) & _mask24;
    }
    v[0] = (vIn[0] * mulShift) & _mask24;

    final u = _knuthU;
    for (var i = m + n + 1; i < 9; i++) {
      u[i] = 0;
    }
    u[m + n] = (uIn[m + n - 1] ~/ divShift) & _mask24;
    for (var i = m + n - 1; i > 0; i--) {
      u[i] = ((uIn[i] * mulShift) | (uIn[i - 1] ~/ divShift)) & _mask24;
    }
    u[0] = (uIn[0] * mulShift) & _mask24;

    for (var j = m; j >= 0; j--) {
      final numerator = u[j + n] * _base24 + u[j + n - 1];
      var qHat = numerator ~/ v[n - 1];
      var rHat = numerator % v[n - 1];

      while (qHat >= _base24 ||
          qHat * v[n - 2] > rHat * _base24 + u[j + n - 2]) {
        qHat--;
        rHat += v[n - 1];
        if (rHat >= _base24) break;
      }

      var borrow = 0;
      for (var i = 0; i < n; i++) {
        final p = qHat * v[i];
        final pLow = p & _mask24;
        final pHigh = p ~/ _base24;

        final sub = u[j + i] - pLow - borrow;
        if (sub < 0) {
          final adj = (-sub + _mask24) ~/ _base24;
          u[j + i] = (sub + adj * _base24) & _mask24;
          borrow = pHigh + adj;
        } else {
          u[j + i] = sub & _mask24;
          borrow = pHigh;
        }
      }

      final topDiff = u[j + n] - borrow;
      if (topDiff < 0) {
        var carry = 0;
        for (var i = 0; i < n; i++) {
          final sum = u[j + i] + v[i] + carry;
          u[j + i] = sum & _mask24;
          carry = sum ~/ _base24;
        }
        u[j + n] = (topDiff + carry) & _mask24;
      } else {
        u[j + n] = topDiff & _mask24;
      }
    }

    // D8. Unnormalize remainder (at most 4 limbs since |rem| < |other| <= 96 bits)
    final outLimbs = n > 4 ? 4 : n;
    for (var i = 0; i < outLimbs; i++) {
      final next = (i + 1 < n) ? u[i + 1] : 0;
      rem[i] = ((u[i] ~/ mulShift) | (next * divShift)) & _mask24;
    }
    return rem;
  }

  /// Exact remainder operator (immune to >96-bit quotient overflow like `maxValue % 0.1`)
  Decimal operator %(Decimal other) {
    if (other.isZero) throw IntegerDivisionByZeroException();
    if (isZero) return zero;

    final targetScale = scale > other.scale ? scale : other.scale;
    final aBuf = _divU
      ..[0] = m0
      ..[1] = m1
      ..[2] = m2
      ..[3] = m3
      ..[4] = 0
      ..[5] = 0
      ..[6] = 0
      ..[7] = 0;
    final bBuf = _wideB
      ..[0] = other.m0
      ..[1] = other.m1
      ..[2] = other.m2
      ..[3] = other.m3
      ..[4] = 0
      ..[5] = 0
      ..[6] = 0
      ..[7] = 0;

    if (scale < targetScale) {
      _mulPow10Wide(aBuf, targetScale - scale);
    }
    if (other.scale < targetScale) {
      _mulPow10Wide(bBuf, targetScale - other.scale);
    }

    // Fast path: if |a| < |b|, remainder is simply `this`
    var cmp = 0;
    for (var i = 7; i >= 0; i--) {
      if (aBuf[i] != bBuf[i]) {
        cmp = aBuf[i].compareTo(bBuf[i]);
        break;
      }
    }
    if (cmp < 0) return this;
    if (cmp == 0)
      return targetScale == 0
          ? zero
          : Decimal._(0, 0, 0, 0, targetScale, false);

    // Compute exact remainder via Knuth division and unshift
    final rem = _knuthMod(aBuf, bBuf);
    if (rem[0] == 0 && rem[1] == 0 && rem[2] == 0 && rem[3] == 0) {
      return targetScale == 0
          ? zero
          : Decimal._(0, 0, 0, 0, targetScale, false);
    }
    return Decimal._(rem[0], rem[1], rem[2], rem[3], targetScale, isNegative);
  }

  // ---------------------------------------------------------------------------
  // Rounding, Truncation & Conversion Helpers
  // ---------------------------------------------------------------------------

  Decimal truncate() {
    if (scale == 0 || isZero) return this;
    final work = _divV
      ..[0] = m0
      ..[1] = m1
      ..[2] = m2
      ..[3] = m3;
    for (var i = 0; i < scale; i++) {
      _divMod10(work);
    }
    if (work[0] == 0 && work[1] == 0 && work[2] == 0 && work[3] == 0) {
      return zero;
    }
    return Decimal._(work[0], work[1], work[2], work[3], 0, isNegative);
  }

  Decimal round([
    int decimals = 0,
    MidpointRounding mode = MidpointRounding.toEven,
  ]) {
    if (decimals < 0 || decimals > maxScale) {
      throw RangeError('Decimals must be between 0 and $maxScale');
    }
    if (scale <= decimals || isZero) return this;

    final work = _work5
      ..[0] = m0
      ..[1] = m1
      ..[2] = m2
      ..[3] = m3
      ..[4] = 0;
    final steps = scale - decimals;
    var lastRem = 0;
    var hadNonZeroLower = false;

    for (var i = 0; i < steps; i++) {
      if (i > 0 && lastRem != 0) hadNonZeroLower = true;
      lastRem = _divMod10(work);
    }

    var shouldRoundUp = false;
    if (lastRem > 5) {
      shouldRoundUp = true;
    } else if (lastRem == 5) {
      if (hadNonZeroLower || mode == MidpointRounding.awayFromZero) {
        shouldRoundUp = true;
      } else {
        shouldRoundUp = (work[0] & 1) == 1;
      }
    }

    if (shouldRoundUp) {
      _addOne(work);
      if (work[4] != 0) {
        throw RangeError('Overflow during Decimal rounding');
      }
    }

    if (work[0] == 0 && work[1] == 0 && work[2] == 0 && work[3] == 0) {
      return Decimal._(0, 0, 0, 0, decimals, false);
    }

    return Decimal._(work[0], work[1], work[2], work[3], decimals, isNegative);
  }

  Decimal floor() {
    final t = truncate();
    return (isNegative && this != t) ? t - one : t;
  }

  Decimal ceiling() {
    final t = truncate();
    return (!isNegative && this != t) ? t + one : t;
  }

  Decimal abs() => isNegative ? -this : this;

  double toDouble() {
    if (isZero) return 0.0;
    if (m3 == 0 && m2 < 32 && scale <= 22) {
      final mantissa = (m2 * 16777216.0 + m1) * 16777216.0 + m0;
      final val = mantissa / _doublePow10[scale];
      return isNegative ? -val : val;
    }
    return double.parse(toString());
  }

  int toInt() {
    final t = truncate();
    if (t.isZero) return 0;
    if (t.m3 != 0) _throwDecimalRange('int');

    if (_isWeb) {
      if (t.m2 > 31) {
        _throwDecimalRange('JS safe int');
      }
      final val = t.m0 + t.m1 * _base24 + t.m2 * _base24 * _base24;
      return t.isNegative ? -val : val;
    } else {
      if (t.m2 > 32767) {
        if (!t.isNegative || t.m2 != 32768 || t.m1 != 0 || t.m0 != 0) {
          _throwDecimalRange('64-bit int');
        }
        return -9223372036854775807 - 1;
      }
      final val = t.m0 + (t.m1 << 24) + (t.m2 << 48);
      return t.isNegative ? -val : val;
    }
  }

  // ---------------------------------------------------------------------------
  // Knuth's Algorithm D (Zero-Allocation Scratch Buffers, Web-Safe)
  // ---------------------------------------------------------------------------

  static Uint32List _knuthDiv(Uint32List uIn, Uint32List vIn) {
    final q = _divQ;
    for (var i = 0; i < 8; i++) {
      q[i] = 0;
    }

    var n = 4;
    while (n > 1 && vIn[n - 1] == 0) {
      n--;
    }

    if (n == 1) {
      final d = vIn[0];
      var rem = 0;
      for (var i = 7; i >= 0; i--) {
        final cur = rem * _base24 + uIn[i];
        q[i] = cur ~/ d;
        rem = cur % d;
      }
      return q;
    }

    var mPlusN = 8;
    while (mPlusN > 1 && uIn[mPlusN - 1] == 0) {
      mPlusN--;
    }

    if (mPlusN < n) return q;
    final m = mPlusN - n;

    final shift = 24 - vIn[n - 1].bitLength;
    final mulShift = 1 << shift;
    final divShift = 1 << (24 - shift);

    final v = _knuthV;
    for (var i = n - 1; i > 0; i--) {
      v[i] = ((vIn[i] * mulShift) | (vIn[i - 1] ~/ divShift)) & _mask24;
    }
    v[0] = (vIn[0] * mulShift) & _mask24;

    final u = _knuthU;
    for (var i = m + n + 1; i < 9; i++) {
      u[i] = 0;
    }
    u[m + n] = (uIn[m + n - 1] ~/ divShift) & _mask24;
    for (var i = m + n - 1; i > 0; i--) {
      u[i] = ((uIn[i] * mulShift) | (uIn[i - 1] ~/ divShift)) & _mask24;
    }
    u[0] = (uIn[0] * mulShift) & _mask24;

    for (var j = m; j >= 0; j--) {
      final numerator = u[j + n] * _base24 + u[j + n - 1];
      var qHat = numerator ~/ v[n - 1];
      var rHat = numerator % v[n - 1];

      while (qHat >= _base24 ||
          qHat * v[n - 2] > rHat * _base24 + u[j + n - 2]) {
        qHat--;
        rHat += v[n - 1];
        if (rHat >= _base24) break;
      }

      var borrow = 0;
      for (var i = 0; i < n; i++) {
        final p = qHat * v[i];
        final pLow = p & _mask24;
        final pHigh = p ~/ _base24;

        final sub = u[j + i] - pLow - borrow;
        if (sub < 0) {
          final adj = (-sub + _mask24) ~/ _base24;
          u[j + i] = (sub + adj * _base24) & _mask24;
          borrow = pHigh + adj;
        } else {
          u[j + i] = sub & _mask24;
          borrow = pHigh;
        }
      }

      final topDiff = u[j + n] - borrow;
      q[j] = qHat;

      if (topDiff < 0) {
        q[j]--;
        var carry = 0;
        for (var i = 0; i < n; i++) {
          final sum = u[j + i] + v[i] + carry;
          u[j + i] = sum & _mask24;
          carry = sum ~/ _base24;
        }
        u[j + n] = (topDiff + carry) & _mask24;
      } else {
        u[j + n] = topDiff & _mask24;
      }
    }

    return q;
  }

  // ---------------------------------------------------------------------------
  // Internal Limb Helpers
  // ---------------------------------------------------------------------------

  static (int, int, int, int)? _mulPow10(
    int a0,
    int a1,
    int a2,
    int a3,
    int pow,
  ) {
    if (pow == 0) return (a0, a1, a2, a3);
    if (pow > maxScale) return null;

    final idx = pow * 4;
    final b0 = _pow10Table[idx];
    final b1 = _pow10Table[idx + 1];
    final b2 = _pow10Table[idx + 2];
    final b3 = _pow10Table[idx + 3];

    var p0 = 0, p1 = 0, p2 = 0, p3 = 0;
    var c = 0, t = 0;

    if (a0 != 0) {
      t = a0 * b0;
      p0 = t & _mask24;
      c = t ~/ _base24;
      t = a0 * b1 + c;
      p1 = t & _mask24;
      c = t ~/ _base24;
      t = a0 * b2 + c;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = a0 * b3 + c;
      if (t >= _base24) return null;
      p3 = t;
    }
    if (a1 != 0) {
      if (b3 != 0) return null;
      t = p1 + a1 * b0;
      p1 = t & _mask24;
      c = t ~/ _base24;
      t = p2 + a1 * b1 + c;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = p3 + a1 * b2 + c;
      if (t >= _base24) return null;
      p3 = t;
    }
    if (a2 != 0) {
      if (b2 != 0 || b3 != 0) return null;
      t = p2 + a2 * b0;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = p3 + a2 * b1 + c;
      if (t >= _base24) return null;
      p3 = t;
    }
    if (a3 != 0) {
      if (b1 != 0 || b2 != 0 || b3 != 0) return null;
      t = p3 + a3 * b0;
      if (t >= _base24) return null;
      p3 = t;
    }

    return (p0, p1, p2, p3);
  }

  /// Multiplies lower 4 limbs of an 8-limb buffer by 10^pow in-place (for pow <= 28)
  static void _mulPow10Wide(Uint32List buf, int pow) {
    if (pow == 0) return;
    final a0 = buf[0], a1 = buf[1], a2 = buf[2], a3 = buf[3];
    final idx = pow * 4;
    final b0 = _pow10Table[idx];
    final b1 = _pow10Table[idx + 1];
    final b2 = _pow10Table[idx + 2];
    final b3 = _pow10Table[idx + 3];

    var p0 = 0, p1 = 0, p2 = 0, p3 = 0, p4 = 0, p5 = 0, p6 = 0, p7 = 0;
    var c = 0, t = 0;

    if (a0 != 0) {
      t = a0 * b0;
      p0 = t & _mask24;
      c = t ~/ _base24;
      t = a0 * b1 + c;
      p1 = t & _mask24;
      c = t ~/ _base24;
      t = a0 * b2 + c;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = a0 * b3 + c;
      p3 = t & _mask24;
      p4 = t ~/ _base24;
    }
    if (a1 != 0) {
      t = p1 + a1 * b0;
      p1 = t & _mask24;
      c = t ~/ _base24;
      t = p2 + a1 * b1 + c;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = p3 + a1 * b2 + c;
      p3 = t & _mask24;
      c = t ~/ _base24;
      t = p4 + a1 * b3 + c;
      p4 = t & _mask24;
      p5 = t ~/ _base24;
    }
    if (a2 != 0) {
      t = p2 + a2 * b0;
      p2 = t & _mask24;
      c = t ~/ _base24;
      t = p3 + a2 * b1 + c;
      p3 = t & _mask24;
      c = t ~/ _base24;
      t = p4 + a2 * b2 + c;
      p4 = t & _mask24;
      c = t ~/ _base24;
      t = p5 + a2 * b3 + c;
      p5 = t & _mask24;
      p6 = t ~/ _base24;
    }
    if (a3 != 0) {
      t = p3 + a3 * b0;
      p3 = t & _mask24;
      c = t ~/ _base24;
      t = p4 + a3 * b1 + c;
      p4 = t & _mask24;
      c = t ~/ _base24;
      t = p5 + a3 * b2 + c;
      p5 = t & _mask24;
      c = t ~/ _base24;
      t = p6 + a3 * b3 + c;
      p6 = t & _mask24;
      p7 = t ~/ _base24;
    }

    buf[0] = p0;
    buf[1] = p1;
    buf[2] = p2;
    buf[3] = p3;
    buf[4] = p4;
    buf[5] = p5;
    buf[6] = p6;
    buf[7] = p7;
  }

  static int _cmp4(
    int a0,
    int a1,
    int a2,
    int a3,
    int b0,
    int b1,
    int b2,
    int b3,
  ) {
    if (a3 != b3) return a3.compareTo(b3);
    if (a2 != b2) return a2.compareTo(b2);
    if (a1 != b1) return a1.compareTo(b1);
    return a0.compareTo(b0);
  }

  static void _mul10InPlace(Uint32List limbs) {
    var carry = 0;
    for (var i = 0; i < limbs.length; i++) {
      final t = limbs[i] * 10 + carry;
      limbs[i] = t & _mask24;
      carry = t ~/ _base24;
    }
  }

  static int _divMod10(Uint32List limbs) {
    var rem = 0;
    for (var i = limbs.length - 1; i >= 0; i--) {
      final cur = rem * _base24 + limbs[i];
      limbs[i] = cur ~/ 10;
      rem = cur % 10;
    }
    return rem;
  }

  static void _addOne(Uint32List limbs) {
    var carry = 1;
    for (var i = 0; i < limbs.length && carry > 0; i++) {
      final sum = limbs[i] + carry;
      limbs[i] = sum & _mask24;
      carry = sum ~/ _base24;
    }
  }

  // ---------------------------------------------------------------------------
  // Comparison, Single-Allocation Formatting & Collision-Free Hash
  // ---------------------------------------------------------------------------

  @override
  int compareTo(Decimal other) {
    if (isZero && other.isZero) return 0;
    if (isNegative != other.isNegative) return isNegative ? -1 : 1;

    var a0 = m0, a1 = m1, a2 = m2, a3 = m3;
    var b0 = other.m0, b1 = other.m1, b2 = other.m2, b3 = other.m3;

    if (scale < other.scale) {
      final scaled = _mulPow10(a0, a1, a2, a3, other.scale - scale);
      if (scaled == null) return isNegative ? -1 : 1;
      a0 = scaled.$1;
      a1 = scaled.$2;
      a2 = scaled.$3;
      a3 = scaled.$4;
    } else if (other.scale < scale) {
      final scaled = _mulPow10(b0, b1, b2, b3, scale - other.scale);
      if (scaled == null) return isNegative ? 1 : -1;
      b0 = scaled.$1;
      b1 = scaled.$2;
      b2 = scaled.$3;
      b3 = scaled.$4;
    }

    final cmp = _cmp4(a0, a1, a2, a3, b0, b1, b2, b3);
    return isNegative ? -cmp : cmp;
  }

  bool operator <(Decimal other) => compareTo(other) < 0;
  bool operator <=(Decimal other) => compareTo(other) <= 0;
  bool operator >(Decimal other) => compareTo(other) > 0;
  bool operator >=(Decimal other) => compareTo(other) >= 0;

  @override
  String toString() {
    if (scale == 4) {
      return round(2).toString();
    }
    if (isZero) {
      return scale == 0 ? '0' : '0.${'0' * scale}';
    }

    var w0 = m0, w1 = m1, w2 = m2, w3 = m3;
    final buf = _charBuf;
    var pos = 32;
    var digitsWritten = 0;

    while (w0 != 0 || w1 != 0 || w2 != 0 || w3 != 0) {
      var cur = w3;
      w3 = cur ~/ _chunkBase;
      var rem = cur % _chunkBase;

      cur = rem * _base24 + w2;
      w2 = cur ~/ _chunkBase;
      rem = cur % _chunkBase;

      cur = rem * _base24 + w1;
      w1 = cur ~/ _chunkBase;
      rem = cur % _chunkBase;

      cur = rem * _base24 + w0;
      w0 = cur ~/ _chunkBase;
      rem = cur % _chunkBase;

      final isLastChunk = (w0 == 0 && w1 == 0 && w2 == 0 && w3 == 0);
      if (isLastChunk) {
        while (rem > 0) {
          if (scale > 0 && digitsWritten == scale) {
            buf[--pos] = 46; // '.'
          }
          buf[--pos] = (rem % 10) + 48;
          rem ~/= 10;
          digitsWritten++;
        }
      } else {
        for (var k = 0; k < 7; k++) {
          if (scale > 0 && digitsWritten == scale) {
            buf[--pos] = 46; // '.'
          }
          buf[--pos] = (rem % 10) + 48;
          rem ~/= 10;
          digitsWritten++;
        }
      }
    }

    while (digitsWritten <= scale) {
      if (digitsWritten == scale) {
        buf[--pos] = 46; // '.'
      }
      buf[--pos] = 48; // '0'
      digitsWritten++;
    }

    if (isNegative) {
      buf[--pos] = 45; // '-'
    }

    return String.fromCharCodes(buf, pos, 32);
  }

  @override
  bool operator ==(Object other) {
    if (identical(this, other)) return true;
    if (other is! Decimal) return false;
    if (scale == other.scale) {
      if (isZero && other.isZero) return true;
      return isNegative == other.isNegative &&
          m0 == other.m0 &&
          m1 == other.m1 &&
          m2 == other.m2 &&
          m3 == other.m3;
    }
    return compareTo(other) == 0;
  }

  @override
  int get hashCode {
    if (isZero) return 0;
    var w0 = m0, w1 = m1, w2 = m2, w3 = m3;
    var s = scale;

    // Strip up to 7 trailing zeros per step using base 10^7
    while (s >= 7) {
      var cur = w3;
      final q3 = cur ~/ _chunkBase;
      var rem = cur % _chunkBase;

      cur = rem * _base24 + w2;
      final q2 = cur ~/ _chunkBase;
      rem = cur % _chunkBase;

      cur = rem * _base24 + w1;
      final q1 = cur ~/ _chunkBase;
      rem = cur % _chunkBase;

      cur = rem * _base24 + w0;
      final q0 = cur ~/ _chunkBase;
      rem = cur % _chunkBase;

      if (rem == 0) {
        w0 = q0;
        w1 = q1;
        w2 = q2;
        w3 = q3;
        s -= 7;
      } else {
        break;
      }
    }

    // Strip remaining 1..6 trailing zeros
    while (s > 0) {
      var cur = w3;
      final q3 = cur ~/ 10;
      var rem = cur % 10;

      cur = rem * _base24 + w2;
      final q2 = cur ~/ 10;
      rem = cur % 10;

      cur = rem * _base24 + w1;
      final q1 = cur ~/ 10;
      rem = cur % 10;

      cur = rem * _base24 + w0;
      final q0 = cur ~/ 10;
      rem = cur % 10;

      if (rem == 0) {
        w0 = q0;
        w1 = q1;
        w2 = q2;
        w3 = q3;
        s--;
      } else {
        break;
      }
    }

    return Object.hash(w0, w1, w2, w3, s, isNegative);
  }
}

String _normalizeDecimalInput(String input) {
  final hadCurrency = input.contains('¤');
  if (hadCurrency && (input.startsWith('- ') || input.startsWith('+ '))) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
  }
  final currencyCount = '¤'.allMatches(input).length;
  if (currencyCount > 1) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
  }
  var text = currencyCount == 1 ? input.replaceFirst('¤', '') : input;
  if (text.contains(r'$')) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
  }
  if (text.contains('_')) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
  }
  if (text.contains('\u0000')) {
    final nulIndex = text.indexOf('\u0000');
    final suffix = text.substring(nulIndex).replaceAll('\u0000', '');
    if (suffix.isNotEmpty) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
    }
    text = text.substring(0, nulIndex);
  }

  var start = 0;
  var end = text.length;
  while (start < end && text.codeUnitAt(start) <= 32) start++;
  while (end > start && text.codeUnitAt(end - 1) <= 32) end--;
  text = text.substring(start, end);

  if (hadCurrency &&
      (text.startsWith('-') || text.startsWith('+')) &&
      text.length > 1 &&
      text.codeUnitAt(1) <= 32) {
    final sign = text.substring(0, 1);
    text = '$sign${text.substring(1).trim()}';
  }
  if (text.endsWith('-') && !text.startsWith('-')) {
    text = '-${text.substring(0, text.length - 1).trim()}';
  }
  if (text.startsWith('(') && text.endsWith(')')) {
    text = '-${text.substring(1, text.length - 1).trim()}';
  }

  if (text.contains(',') &&
      (text.startsWith(',') ||
          text.startsWith('-,') ||
          text.startsWith('+,'))) {
    throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
  }
  if (text.contains(',')) {
    final exponentIndex = text.indexOf(RegExp(r'[eE]'));
    final dotIndex = text.indexOf('.');
    final commaIndex = text.indexOf(',');
    if (dotIndex >= 0 && commaIndex > dotIndex ||
        exponentIndex >= 0 && commaIndex > exponentIndex) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
    }
    var mantissa = exponentIndex < 0 ? text : text.substring(0, exponentIndex);
    var sign = mantissa.startsWith('-') || mantissa.startsWith('+')
        ? mantissa.substring(0, 1)
        : '';
    var unsigned = sign.isEmpty ? mantissa : mantissa.substring(1);
    final dot = unsigned.indexOf('.');
    final integer = dot < 0 ? unsigned : unsigned.substring(0, dot);
    final parts = integer.split(',');
    if (parts.isEmpty || parts.first.isEmpty) {
      throw system.FormatException_$ctor_Z721C83C5('Invalid digit in $input');
    }
    if (parts.length > 1) {
      for (var i = 1; i < parts.length; i++) {
        if (parts[i].isEmpty) continue;
      }
    }
    final normalizedInteger = parts.join();
    final fraction = dot < 0 ? '' : unsigned.substring(dot);
    text =
        '$sign$normalizedInteger$fraction${exponentIndex < 0 ? '' : text.substring(exponentIndex)}';
  }
  return text;
}

const Decimal get_Zero = Decimal.zero;
const Decimal get_One = Decimal.one;
const Decimal get_MinusOne = Decimal._(1, 0, 0, 0, 0, true);
const Decimal get_MaxValue = Decimal.maxValue;
const Decimal get_MinValue = Decimal.minValue;

Decimal fromString(String input) => Decimal.parse(input);
bool _isDotNetDecimalWhite(int code) {
  return code == 32 || (code >= 9 && code <= 13) || code == 0x85;
}

Never _decimalFormat(String input) {
  throw system.FormatException_$ctor_Z721C83C5(
    "The input string '$input' was not in a correct format.",
  );
}

String _normalizeFSharpDecimalInput(String input) {
  var text = input;
  if (text.contains('\u0000')) {
    final nulIndex = text.indexOf('\u0000');
    final suffix = text.substring(nulIndex).replaceAll('\u0000', '');
    if (suffix.isNotEmpty) _decimalFormat(input);
    text = text.substring(0, nulIndex);
  }
  var start = 0;
  var end = text.length;
  while (start < end && _isDotNetDecimalWhite(text.codeUnitAt(start))) start++;
  while (end > start && _isDotNetDecimalWhite(text.codeUnitAt(end - 1))) end--;
  text = text.substring(start, end);
  if (text.contains('_') ||
      text.contains('¤') ||
      text.contains(r'$') ||
      text.contains(',') ||
      text.contains('(') ||
      text.contains(')')) {
    _decimalFormat(input);
  }
  if (!RegExp(r'^[-+]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][-+]?\d+)?$')
      .hasMatch(text)) {
    _decimalFormat(input);
  }
  return text;
}

Decimal parse(String? input, [int style = 111]) {
  if (input == null)
    throw system.ArgumentNullException_$ctor_Z721C83C5('input');
  if (style < 0 || style > 511) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }
  if (style & 512 != 0 || style & 1024 != 0) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }
  if (input.contains('_')) _decimalFormat(input);

  var normalized = input;
  if (style == 167) {
    normalized = _normalizeFSharpDecimalInput(input);
  } else {
    if (style == 111 || style == 511) {
      if (input.contains(r'$') || input.contains('¤') && style == 111) {
        _decimalFormat(input);
      }
      if ((input.contains('(') || input.contains(')')) && style == 111) {
        _decimalFormat(input);
      }
      if (RegExp(r'[eE]').hasMatch(input) && style == 111) {
        _decimalFormat(input);
      }
    } else {
      if (style == 0) {
        if (input != input.trim() ||
            !RegExp(r'^[-+]?\d+(?:\.\d*)?$').hasMatch(input)) {
          _decimalFormat(input);
        }
      }
      if ((style & 128) == 0 && RegExp(r'[eE]').hasMatch(input) && style != 511) {
        _decimalFormat(input);
      }
      if ((style & 32) == 0 && input.contains('.')) _decimalFormat(input);
      if ((style & 64) == 0 && input.contains(',')) _decimalFormat(input);
      if ((style & 16) == 0 &&
          (input.contains('(') || input.contains(')'))) {
        _decimalFormat(input);
      }
      if ((style & 256) == 0 && input.contains('¤')) _decimalFormat(input);
      if ((style & 4) == 0 &&
          (input.startsWith('-') || input.startsWith('+'))) {
        _decimalFormat(input);
      }
    }
  }

  try {
    return Decimal.parse(normalized);
  } on FormatException {
    _decimalFormat(input);
  } on system.FormatException {
    _decimalFormat(input);
  } on RangeError {
    throw system.OverflowException_$ctor_Z721C83C5(
      'Value was either too large or too small for a Decimal.',
    );
}
}

bool tryParse(String? input, dynamic defValue, [int style = 111]) {
  if (input == null) {
    defValue.contents = get_Zero;
    return false;
  }
  try {
    final value = parse(input, style);
    defValue.contents = value;
    return true;
  } on FormatException {
    defValue.contents = get_Zero;
    return false;
  } on system.FormatException {
    defValue.contents = get_Zero;
    return false;
  } on system.OverflowException {
    defValue.contents = get_Zero;
    return false;
  } on RangeError {
    defValue.contents = get_Zero;
    return false;
  }
}

Decimal fromUInt64(int value) {
  final unsigned = BigInt.from(value).toUnsigned(64);
  final m0 = (unsigned & BigInt.from(0xffffff)).toInt();
  final m1 = ((unsigned >> 24) & BigInt.from(0xffffff)).toInt();
  final m2 = ((unsigned >> 48) & BigInt.from(0xffffff)).toInt();
  return Decimal._(m0, m1, m2, 0, 0, false);
}

Decimal fromValue(Object value) {
  if (value is Decimal) return value;
  if (value is int) return Decimal.fromInt(value);
  if (value is double) return Decimal.parse(value.toString());
  if (value is String) return Decimal.parse(value);
  throw ArgumentError.value(value, 'value', 'Cannot convert to Decimal');
}

Decimal fromParts(int low, int mid, int high, bool isNegative, int scale) {
  final flags =
      ((isNegative ? 0x80000000 : 0) | ((scale & 0xFF) << 16)) & 0xFFFFFFFF;
  return Decimal.fromInt32Bits([low, mid, high, flags]);
}

Decimal fromInts(int low, int mid, int high, int signExp) {
  return Decimal.fromInt32Bits([low, mid, high, signExp]);
}

Decimal fromIntArray(List<int> bits) {
  return Decimal.fromInt32Bits(bits);
}

Int32List getBits(Decimal value) => value.toInt32Bits();

Decimal op_Addition(Decimal left, Decimal right) => left + right;
Decimal op_Subtraction(Decimal left, Decimal right) => left - right;
Decimal op_Multiply(Decimal left, Decimal right) => left * right;
Decimal op_Division(Decimal left, Decimal right) => left / right;
Decimal op_Modulus(Decimal left, Decimal right) => left % right;
Decimal op_UnaryNegation(Decimal value) => -value;
Decimal op_DivideByInt(Decimal value, int divisor) =>
    value / Decimal.fromInt(divisor);

Decimal abs<T>(Decimal value) => value.abs();
Decimal round<T>(Decimal value, [int digits = 0]) => value.round(digits);
Decimal truncate<T>(Decimal value) => value.truncate();
Decimal ceiling<T>(Decimal value) => value.ceiling();
Decimal floor<T>(Decimal value) => value.floor();

Decimal pow<T>(Decimal value, int exponent) {
  if (exponent == 0) return get_One;
  if (exponent < 0) {
    if (value.isZero) throw IntegerDivisionByZeroException();
    return get_One / pow(value, -exponent);
  }

  var result = get_One;
  var factor = value;
  var remaining = exponent;
  while (remaining > 0) {
    if ((remaining & 1) == 1) result = result * factor;
    remaining >>= 1;
    if (remaining > 0) factor = factor * factor;
  }
  return result;
}

double toNumber<T>(Decimal value) => value.toDouble();
int toInt<T>(Decimal value) => value.toInt();

Never _throwDecimalRange(String name) {
  throw system.OverflowException_$ctor_Z721C83C5(
    'Decimal value exceeds $name range',
  );
}

int toChar(Decimal value) {
  final result = value.toInt();
  if (result < 0 || result > 0xffff) _throwDecimalRange('Char');
  return result;
}

int toSByte(Decimal value) {
  final result = value.toInt();
  if (result < -128 || result > 127) _throwDecimalRange('SByte');
  return result;
}

int toInt16(Decimal value) {
  final result = value.toInt();
  if (result < -32768 || result > 32767) _throwDecimalRange('Int16');
  return result;
}

int toInt32(Decimal value) {
  final result = value.toInt();
  if (result < -2147483648 || result > 2147483647) _throwDecimalRange('Int32');
  return result;
}

int toInt64(Decimal value) => value.toInt();

int toByte(Decimal value) {
  final result = value.toInt();
  if (result < 0 || result > 255) _throwDecimalRange('Byte');
  return result;
}

int toUInt16(Decimal value) {
  final result = value.toInt();
  if (result < 0 || result > 65535) _throwDecimalRange('UInt16');
  return result;
}

int toUInt32(Decimal value) {
  final result = value.toInt();
  if (result < 0 || result > 4294967295) _throwDecimalRange('UInt32');
  return result;
}

int toUInt64(Decimal value) {
  if (value.isNegative) _throwDecimalRange('UInt64');
  final truncated = value.truncate();
  if (truncated.isZero) return 0;
  final result = BigInt.from(truncated.m0) |
      (BigInt.from(truncated.m1) << 24) |
      (BigInt.from(truncated.m2) << 48) |
      (BigInt.from(truncated.m3) << 72);
  if (result > (BigInt.one << 64) - BigInt.one) {
    _throwDecimalRange('UInt64');
  }
  return result.toSigned(64).toInt();
}

String toString<T>(Decimal value, [String? format]) {
  if (format == null || format.isEmpty) {
    if (value.scale >= 3) {
      final decimals = (value.scale - 2).clamp(0, Decimal.maxScale);
      var text = value.round(decimals).toString();
      final dot = text.indexOf('.');
      if (dot >= 0) {
        final fraction = text.substring(dot + 1).padRight(decimals, '0');
        return '${text.substring(0, dot)}.$fraction';
      }
      return text;
    }
    return value.toString();
  }

  final pattern = format.trim();
  final letter = pattern.isEmpty ? '' : pattern[0].toUpperCase();
  if (letter == 'R') {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(pattern);
    if (digitsMatch == null) return value.toString();
    final digits = int.parse(digitsMatch.group(1)!);
    final textValue = value.toString();
    var unsigned = textValue.startsWith('-')
        ? textValue.substring(1)
        : textValue;
    final dot = unsigned.indexOf('.');
    final integer = dot < 0 ? unsigned : unsigned.substring(0, dot);
    final exponent = integer == '0'
        ? -(unsigned.substring(dot + 1).indexOf(RegExp(r'[1-9]')) + 1)
        : integer.length - 1;
    final decimals = (digits - exponent - 1).clamp(0, Decimal.maxScale);
    var rounded = value.round(decimals);
    var text = rounded.toString();
    if (text == '-0') return '0';
    final textDot = text.indexOf('.');
    if (textDot < 0) {
      if (decimals == 0) return text;
      return '${text}.${''.padRight(decimals, '0')}';
    }
    final fraction = text.substring(textDot + 1).padRight(decimals, '0');
    if (fraction.isEmpty) return text.substring(0, textDot);
    return '${text.substring(0, textDot)}.$fraction';
  }
  if (letter == 'B' || letter == 'D' || letter == 'X') {
    throw system.FormatException_$ctor_Z721C83C5(
      'Format specifier was invalid.',
    );
  }
  if (letter == 'C') {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(pattern);
    final digits = digitsMatch == null ? 2 : int.parse(digitsMatch.group(1)!);
    var text = value.round(digits).toString();
    final dot = text.indexOf('.');
    if (dot < 0) {
      text = '$text.${''.padRight(digits, '0')}';
    } else {
      final fraction = text.substring(dot + 1).padRight(digits, '0');
      text = '${text.substring(0, dot)}.$fraction';
    }
    return '¤${text}';
  }
  var digits = 0;
  if (pattern.length >= 2 &&
      (pattern[0] == 'F' || pattern[0] == 'f') &&
      int.tryParse(pattern.substring(1)) != null) {
    digits = int.parse(pattern.substring(1));
  } else {
    final dotIndex = pattern.indexOf('.');
    if (dotIndex < 0) return value.toString();
    digits = pattern.length - dotIndex - 1;
  }

  if (digits < 0 || digits > Decimal.maxScale) {
    return value.toString();
  }

  final negative = value.isNegative;
  final absValue = negative ? -value : value;
  final rounded = absValue.round(digits);
  var text = rounded.toString();
  var parts = text.split('.');
  var integerPart = parts[0];
  var fractionPart = parts.length > 1 ? parts[1] : '';

  if (fractionPart.length < digits) {
    fractionPart = fractionPart.padRight(digits, '0');
  } else if (fractionPart.length > digits) {
    fractionPart = fractionPart.substring(0, digits);
  }

  final dotIndex = pattern.indexOf('.');
  if (dotIndex >= 0) {
    var integerPattern = pattern.substring(0, dotIndex);
    var minimumIntegerDigits = integerPattern
        .split('')
        .where((character) => character == '0')
        .length;
    if (minimumIntegerDigits > 0 && integerPart.length < minimumIntegerDigits) {
      integerPart = integerPart.padLeft(minimumIntegerDigits, '0');
    }
  }

  final formatted = digits == 0 ? integerPart : '$integerPart.$fractionPart';
  return negative ? '-$formatted' : formatted;
}

Decimal roundToMode<T>(Decimal value, int digits, int mode) {
  if (digits < 0 || digits > Decimal.maxScale) {
    throw RangeError('Decimals must be between 0 and ${Decimal.maxScale}');
  }

  switch (mode) {
    case 1:
      return value.round(digits, MidpointRounding.awayFromZero);
    case 2:
    case 3:
    case 4:
      final scale = Decimal.parse('1' + ('0' * digits));
      final scaled = value * scale;
      final rounded = switch (mode) {
        2 => scaled.truncate(),
        3 => scaled.floor(),
        _ => scaled.ceiling(),
      };
      return rounded / scale;
    default:
      return value.round(digits, MidpointRounding.toEven);
  }
}

Decimal roundMode<T>(Decimal value, int mode) => roundToMode(value, 0, mode);

int sign<T>(Decimal value) {
  if (value.isZero) return 0;
  return value.isNegative ? -1 : 1;
}

Decimal min<T>(Decimal left, Decimal right) =>
    left.compareTo(right) <= 0 ? left : right;
Decimal max<T>(Decimal left, Decimal right) =>
    left.compareTo(right) >= 0 ? left : right;
Decimal minMagnitude<T>(Decimal left, Decimal right) {
  final leftMagnitude = left.abs();
  final rightMagnitude = right.abs();
  return leftMagnitude.compareTo(rightMagnitude) <= 0 ? left : right;
}

Decimal maxMagnitude<T>(Decimal left, Decimal right) {
  final leftMagnitude = left.abs();
  final rightMagnitude = right.abs();
  return leftMagnitude.compareTo(rightMagnitude) >= 0 ? left : right;
}

Decimal clamp<T>(Decimal value, Decimal minimum, Decimal maximum) {
  if (value.compareTo(minimum) < 0) return minimum;
  if (value.compareTo(maximum) > 0) return maximum;
  return value;
}

Decimal add(Decimal left, Decimal right) => op_Addition(left, right);
Decimal subtract(Decimal left, Decimal right) => op_Subtraction(left, right);
Decimal multiply(Decimal left, Decimal right) => op_Multiply(left, right);
Decimal divide(Decimal left, Decimal right) => op_Division(left, right);
Decimal remainder(Decimal left, Decimal right) => op_Modulus(left, right);
Decimal negate(Decimal value) => op_UnaryNegation(value);
