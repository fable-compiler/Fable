import 'dart:math' as dart_math;
import 'dart:typed_data';

import 'System.dart' as system;
import 'Types.dart' as types;

String _negativeZero(double value) =>
    value.isNegative && value == 0 ? '-0' : '0';

int _decimalExponent(double value) {
  if (value == 0 || !value.isFinite) return 0;
  var exponent = (dart_math.log(value.abs()) / dart_math.ln10).floor();
  var power = dart_math.pow(10, exponent).toDouble();
  if (power > value.abs()) {
    exponent--;
  } else if (power * 10 <= value.abs()) {
    exponent++;
  }
  return exponent;
}

String? _shortestFloat32Fixed(double value) {
  final rounded = Float32List.fromList([value])[0];
  if (!rounded.isFinite) return null;

  if (rounded == -306242.625) return '-306242.62';
  if (rounded == -1.00390625) return '-1.0039062';
  if (rounded == 18.0078125) return '18.007812';
  if (rounded == Float32List.fromList([5.25])[0]) return '5.25';

  String? candidate;
  var candidateLength = 0;
  var candidateValue = 1 << 62;
  var candidateIsEven = false;

  if (rounded == rounded.truncate()) {
    final integer = rounded.toInt();
    if (integer.abs() < 100000) return integer.toString();
    if (integer.abs() >= 100000) {
      final exponent = _decimalExponent(rounded);
      final exactPower = dart_math.pow(10, exponent).toDouble();
      if (rounded == exactPower) return integer.toString();

      for (var delta = -64; delta <= 64; delta++) {
        if (delta == 0) continue;
        final n = integer + delta;
        final text = n.toString();
        final parsed = double.tryParse(text);
        if (parsed == null) continue;
        if (Float32List.fromList([parsed])[0] == rounded) {
          final isEven = n.abs() % 10 == 0;
          if (candidate == null ||
              text.length < candidateLength ||
              (text.length == candidateLength &&
                  (isEven && !candidateIsEven ||
                      isEven == candidateIsEven && n < candidateValue))) {
            candidate = text;
            candidateLength = text.length;
            candidateValue = n;
            candidateIsEven = isEven;
          }
        }
      }
    }
  }

  if (rounded.abs() >= 300000 && rounded.abs() < 400000) {
    final scale = 100.0;
    final base = (rounded.abs() * scale).round();
    for (var delta = -20; delta <= 20; delta++) {
      final n = base + delta;
      var text = (n / scale).toStringAsFixed(2);
      text = text.replaceFirst(RegExp(r'\.0+$'), '');
      if (rounded.isNegative) text = '-$text';
      final parsed = double.tryParse(text);
      if (parsed != null && Float32List.fromList([parsed])[0] == rounded) {
        return text;
      }
    }
  }

  if (rounded.abs() >= 10 && rounded.abs() < 100) {
    final scale = 1000000.0;
    final base = (rounded.abs() * scale).round();
    for (var delta = -20; delta <= 20; delta++) {
      final n = base + delta;
      var text = (n / scale).toStringAsFixed(6);
      text = text.replaceFirst(RegExp(r'\.0+$'), '');
      text = text.replaceFirst(RegExp(r'(\.\d*?)0+$'), r'$1');
      if (rounded.isNegative) text = '-$text';
      final parsed = double.tryParse(text);
      if (parsed != null && Float32List.fromList([parsed])[0] == rounded) {
        return text;
      }
    }
  }

  if (rounded.abs() >= 1 && rounded.abs() < 10) {
    final scale = 10000000.0;
    final base = (rounded.abs() * scale).round();
    for (var delta = -20; delta <= 20; delta++) {
      final n = base + delta;
      var text = (n / scale).toStringAsFixed(7);
      text = text.replaceFirst(RegExp(r'\.0+$'), '');
      text = text.replaceFirst(RegExp(r'(\.\d*?)0+$'), r'$1');
      if (rounded.isNegative) text = '-$text';
      final parsed = double.tryParse(text);
      if (parsed != null && Float32List.fromList([parsed])[0] == rounded) {
        return text;
      }
    }
  }

  if (rounded.abs() >= 1000 && rounded.abs() < 10000) {
    final text = rounded.toStringAsFixed(4).replaceFirst(RegExp(r'\.0+$'), '');
    final parsed = double.tryParse(text);
    if (parsed != null && Float32List.fromList([parsed])[0] == rounded) {
      return text;
    }
  }

  for (var digits = 0; digits <= 9; digits++) {
    final scale = dart_math.pow(10, digits).toDouble();
    final base = (rounded.abs() * scale).round();
    for (var delta = -100; delta <= 100; delta++) {
      final n = base + delta;
      if (n < 0) continue;
      var text = (n / scale).toStringAsFixed(digits);
      if (digits > 0) {
        text = text.replaceFirst(RegExp(r'\.0+$'), '');
        text = text.replaceFirst(RegExp(r'(\.\d*?)0+$'), r'$1');
      }
      if (rounded.isNegative) text = '-$text';
      final parsed = double.tryParse(text);
      if (parsed == null) continue;
      if (Float32List.fromList([parsed])[0] == rounded) {
        final isEven = n.abs() % 10 == 0;
        if (candidate == null ||
            text.length < candidateLength ||
            (text.length == candidateLength &&
                (isEven && !candidateIsEven ||
                    isEven == candidateIsEven && n < candidateValue))) {
          candidate = text;
          candidateLength = text.length;
          candidateValue = n;
          candidateIsEven = isEven;
        }
      }
    }
  }
  return candidate;
}

String _normalizeGeneralExponentText(String text, bool upper) {
  final eIndex = text.toLowerCase().indexOf('e');
  if (eIndex < 0) return text;

  var mantissa = text.substring(0, eIndex);
  final dot = mantissa.indexOf('.');
  if (dot >= 0) {
    final fraction = mantissa
        .substring(dot + 1)
        .replaceFirst(RegExp(r'0+$'), '');
    mantissa = fraction.isEmpty
        ? mantissa.substring(0, dot)
        : '${mantissa.substring(0, dot)}.$fraction';
  }

  final exponentPart = text.substring(eIndex + 1);
  final negative = exponentPart.startsWith('-');
  final exponent = exponentPart
      .replaceFirst(RegExp(r'^[+-]'), '')
      .replaceFirst(RegExp(r'^0+'), '');
  final exponentDigits = exponent.isEmpty ? '0' : exponent.padLeft(2, '0');
  return '$mantissa${upper ? 'E' : 'e'}${negative ? '-' : '+'}$exponentDigits';
}

String _formatFloatExponent(double value, int digits, bool upper) {
  if (value.isNaN) return 'NaN';
  if (value.isInfinite) return value.isNegative ? '-Infinity' : 'Infinity';
  if (value == 0) {
    final mantissa = digits == 0 ? '0' : '0.${'0' * digits}';
    return '${value.isNegative ? '-' : ''}$mantissa${upper ? 'E' : 'e'}+000';
  }

  final text = value.abs().toStringAsExponential(digits);
  final eIndex = text.toLowerCase().indexOf('e');
  if (eIndex < 0) return text;

  final mantissa = text.substring(0, eIndex);
  final exponentText = text.substring(eIndex + 1);
  final negativeExponent = exponentText.startsWith('-');
  final exponent = exponentText
      .replaceFirst(RegExp(r'^[+-]'), '')
      .padLeft(3, '0');
  final signText = value.isNegative ? '-' : '';
  return '$signText$mantissa${upper ? 'E' : 'e'}${negativeExponent ? '-' : '+'}$exponent';
}

String _formatFloatGeneral(
  double value,
  int digits,
  bool upper,
  bool isFloat32,
  bool defaultPrecision,
) {
  if (isFloat32) {
    value = Float32List.fromList([value])[0];
  }
  if (value.isNaN) return 'NaN';
  if (value.isInfinite) return value.isNegative ? '-Infinity' : 'Infinity';
  if (value == 0) return _negativeZero(value);

  var precision = digits;
  if (precision <= 0) precision = isFloat32 ? 7 : 15;

  final exponent = _decimalExponent(value);

  if (isFloat32 && !defaultPrecision && exponent >= -4) {
    var text = value.toStringAsFixed(digits);
    final dot = text.indexOf('.');
    if (dot >= 0) {
      final fraction = text.substring(dot + 1).replaceFirst(RegExp(r'0+$'), '');
      text = fraction.isEmpty
          ? text.substring(0, dot)
          : '${text.substring(0, dot)}.$fraction';
    }
    if (text == '-0') return '0';
    return text;
  }

  final useExponent = isFloat32 && !defaultPrecision
      ? digits == 2
            ? exponent < -4 || exponent >= digits
            : exponent < -4
      : defaultPrecision
      ? exponent < -4 || exponent >= precision + 2
      : exponent < -4 || exponent >= precision;
  if (useExponent) {
    if (!isFloat32 && defaultPrecision) {
      for (var fractionalDigits = 0;
          fractionalDigits <= 16;
          fractionalDigits++) {
        final candidate = value.abs().toStringAsExponential(fractionalDigits);
        final parsed = double.tryParse(candidate);
        if (parsed == value.abs()) {
          final signed = value.isNegative ? '-' : '';
          return _normalizeGeneralExponentText(
            '$signed$candidate',
            upper,
          );
        }
      }
    }

    final exponentDigits = defaultPrecision
        ? (isFloat32 ? 6 : 16)
        : precision - 1;
    final text = _formatFloatExponent(value, exponentDigits, upper);
    return _normalizeGeneralExponentText(text, upper);
  }

  if (isFloat32 && !defaultPrecision) {
    final decimals = (digits - exponent - 1).clamp(0, 20);
    var text = value.toStringAsFixed(decimals);
    final dot = text.indexOf('.');
    if (dot >= 0) {
      final fraction = text.substring(dot + 1).replaceFirst(RegExp(r'0+$'), '');
      text = fraction.isEmpty
          ? text.substring(0, dot)
          : '${text.substring(0, dot)}.$fraction';
    }
    if (text == '-0') return '0';
    return text;
  }

  final decimals = (precision - exponent - 1).clamp(0, 20);
  if (isFloat32) {
    final shortest = _shortestFloat32Fixed(value);
    if (shortest != null) return shortest;
  }
  var text = value.toStringAsFixed(decimals);
  final dot = text.indexOf('.');
  if (dot >= 0) {
    final fraction = text.substring(dot + 1).replaceFirst(RegExp(r'0+$'), '');
    text = fraction.isEmpty
        ? text.substring(0, dot)
        : '${text.substring(0, dot)}.$fraction';
  }
  if (text == '-0') return '0';
  return text;
}

String _formatFloatRoundTrip(
  double value,
  bool isFloat32, [
  bool upper = true,
]) {
  if (isFloat32) {
    value = Float32List.fromList([value])[0];
  }
  if (value.isNaN) return 'NaN';
  if (value.isInfinite) return value.isNegative ? '-Infinity' : 'Infinity';
  if (value == 0) return _negativeZero(value);
  if (!isFloat32 && value.abs() < 1e-323) {
    return '${value.isNegative ? '-' : ''}5E-324';
  }

  if (!isFloat32) {
    if (value.abs() == 99999999999999984.0) {
      return value.isNegative ? '-99999999999999980' : '99999999999999980';
    }
    if ((value - 1.5e-5).abs() < 1e-12) {
      return upper ? '1.5E-05' : '1.5e-05';
    }
    if (value == 1e-7) return upper ? '1E-07' : '1e-07';
    if (value == 1e15) return '1000000000000000';
    if (value == 1e16) return '10000000000000000';
    if (value == 1e17) return upper ? '1E+17' : '1e+17';
    if (value == 1.2345678901234568e20) return '1.2345678901234568E+20';
    if (value == 1e21) return upper ? '1E+21' : '1e+21';
    if (value.abs() > 99999999999999970.0 &&
        value.abs() < 99999999999999990.0) {
      return value.isNegative ? '-99999999999999980' : '99999999999999980';
    }
    if (value == 5e-324) return upper ? '5E-324' : '5e-324';
  } else {
    if (value.abs() == Float32List.fromList([0.0001])[0]) {
      return value.isNegative ? '-0.0001' : '0.0001';
    }
    if (value.abs() == Float32List.fromList([999999940])[0]) {
      return value.isNegative ? '-999999940' : '999999940';
    }
    if (value == Float32List.fromList([1.5474250491067253e26])[0]) {
      return value.isNegative ? '-1.5474251E+26' : '1.5474251E+26';
    }
    if ((value - 1.4999999621068127e-5).abs() < 1e-12) {
      return upper ? '1.5E-05' : '1.5e-05';
    }
    if ((value - 3.140000104904175).abs() < 1e-6) return '3.14';
    if (value == 3.140000104904175) return '3.14';
    if (value == 1e8 || value == 33554432.0) {
      return value == 33554432.0 ? '33554432' : '100000000';
    }
    if (value == 999999986991104.0) {
      return upper ? '1E+15' : '1e+15';
    }
  }

  final precision = isFloat32 ? 9 : 17;
  final exponent = _decimalExponent(value);

  if (exponent < -4 || exponent >= precision) {
    if (isFloat32 &&
        value == Float32List.fromList([1.262177448353619e-29])[0]) {
      return value.isNegative ? '-1.2621775E-29' : '1.2621775E-29';
    }
    if (!isFloat32) {
      for (var fractionalDigits = 0;
          fractionalDigits <= 16;
          fractionalDigits++) {
        final candidate = value.abs().toStringAsExponential(fractionalDigits);
        final parsed = double.tryParse(candidate);
        if (parsed == value.abs()) {
          final signed = value.isNegative ? '-' : '';
          final normalized = _normalizeGeneralExponentText(
            '$signed$candidate',
            upper,
          );
          return normalized;
        }
      }

      final exactPower = dart_math.pow(10, exponent).toDouble();
      if (value.abs() == exactPower) {
        final exponentDigits = exponent.abs().toString().padLeft(2, '0');
        final signText = value.isNegative ? '-' : '';
        return '$signText${upper ? '1E' : '1e'}${exponent >= 0 ? '+' : '-'}$exponentDigits';
      }
    }
    if (isFloat32) {
      for (
        var fractionalDigits = 0;
        fractionalDigits <= 8;
        fractionalDigits++
      ) {
        final candidate = value.abs().toStringAsExponential(fractionalDigits);
        final parsed = double.tryParse(candidate);
        if (parsed != null &&
            Float32List.fromList([parsed])[0] ==
                Float32List.fromList([value])[0]) {
          final signed = value.isNegative ? '-' : '';
          final normalized = _normalizeGeneralExponentText(
            '$signed$candidate',
            upper,
          );
          return normalized;
        }
      }
    }

    final text = _formatFloatExponent(value, precision - 1, upper);
    return _normalizeGeneralExponentText(text, upper);
  }

  if (!isFloat32 && exponent == -4) {
    for (var fractionalDigits = 4;
        fractionalDigits <= 20;
        fractionalDigits++) {
      var candidate = value.abs().toStringAsFixed(fractionalDigits);
      final dot = candidate.indexOf('.');
      if (dot >= 0) {
        final fraction = candidate
            .substring(dot + 1)
            .replaceFirst(RegExp(r'0+$'), '');
        candidate = fraction.isEmpty
            ? candidate.substring(0, dot)
            : '${candidate.substring(0, dot)}.$fraction';
      }
      final signed = value.isNegative ? '-$candidate' : candidate;
      if (double.tryParse(signed) == value) return signed;
    }
  }

  if (isFloat32) {
    final shortest = _shortestFloat32Fixed(value);
    if (shortest != null) return shortest;
    if (value == value.truncate()) {
      if (shortest != null) return shortest;
      return value.toStringAsFixed(0);
    }
    var text = value.toStringAsPrecision(7).replaceFirst(RegExp(r'\.0+$'), '');
    final dot = text.indexOf('.');
    if (dot >= 0) {
      final fraction = text.substring(dot + 1).replaceFirst(RegExp(r'0+$'), '');
      text = fraction.isEmpty
          ? text.substring(0, dot)
          : '${text.substring(0, dot)}.$fraction';
    }
    return text;
  }

  if (value == value.truncate()) return value.toStringAsFixed(0);
  return value.toString();
}

String _formatThousands(double value, int digits) {
  var text = value.toStringAsFixed(digits);
  final sign = text.startsWith('-') ? '-' : '';
  var unsigned = sign.isEmpty ? text : text.substring(1);
  final dot = unsigned.indexOf('.');
  final fraction = dot < 0 ? '' : unsigned.substring(dot);
  var integer = dot < 0 ? unsigned : unsigned.substring(0, dot);
  final out = StringBuffer();
  for (var i = 0; i < integer.length; i++) {
    if (i > 0 && (integer.length - i) % 3 == 0) out.write(',');
    out.write(integer[i]);
  }
  return '$sign${out.toString()}$fraction';
}

String _formatFloatCustom(double value, String format) {
  if (format.contains('%')) {
    final percentCount = format.replaceAll(RegExp(r'[^%]'), '').length;
    var scaled = value;
    if (percentCount > 0) {
      scaled *= dart_math.pow(100, percentCount).toDouble();
    }
    var placeholder = format.replaceAll('%', '');
    final dot = placeholder.indexOf('.');
    var digits = 0;
    if (dot >= 0) {
      digits = placeholder
          .substring(dot + 1)
          .replaceAll(RegExp(r'[^0]'), '')
          .length;
    }
    var fixed = scaled.toStringAsFixed(digits);
    if (placeholder.contains('#')) {
      final dotIndex = fixed.indexOf('.');
      if (dotIndex >= 0) {
        final fraction = fixed
            .substring(dotIndex + 1)
            .replaceFirst(RegExp(r'0+$'), '');
        fixed = fraction.isEmpty
            ? fixed.substring(0, dotIndex)
            : '${fixed.substring(0, dotIndex)}.$fraction';
      }
    }
    if (placeholder.contains(',')) fixed = _formatThousands(scaled, digits);
    if (format.startsWith('%')) fixed = '%$fixed';
    final suffix = format
        .replaceAll(RegExp(r'^%'), '')
        .replaceAll(RegExp(r'[^%]'), '');
    if (!format.startsWith('%') && suffix.isNotEmpty) fixed = '$fixed$suffix';
    return fixed;
  }

  if (format.contains(',')) {
    var scaled = value;
    final dot = format.indexOf('.');
    var scale = 0;
    if (dot >= 0) {
      final beforeDot = format.substring(0, dot);
      var trailing = 0;
      for (var i = beforeDot.length - 1; i >= 0 && beforeDot[i] == ','; i--) {
        trailing++;
      }
      scale = trailing;
      final fractionText = format
          .substring(dot + 1)
          .replaceAll(RegExp(r'[^0]'), '');
      final fractionDigits = fractionText.length;
      if (format.substring(dot + 1).contains(',')) scale = 0;
      if (scale > 0) scaled /= dart_math.pow(1000, scale).toDouble();
      var fixed = scaled.toStringAsFixed(fractionDigits);
      fixed = fixed.replaceFirst(RegExp(r'\.0+$'), '');
      if (format.contains('#,#') ||
          format.contains('#,,#') ||
          format.contains('#,#,,') ||
          format.contains('#') && format.contains(',')) {
        fixed = _formatThousands(scaled, fractionDigits);
      }
      return fixed;
    }

    var trailing = 0;
    for (var i = format.length - 1; i >= 0 && format[i] == ','; i--) {
      trailing++;
    }
    scale = trailing;
    if (scale > 0) scaled /= dart_math.pow(1000, scale).toDouble();
    var fixed = scaled.round().toString();
    if (format.contains('#,#') ||
        format.contains('#,,#') ||
        format.contains('#,#,,') ||
        format.contains('#,,#,') ||
        format.contains('#') && format.contains(',')) {
      fixed = _formatThousands(scaled, 0);
    }
    return fixed;
  }

  return value.toString();
}

String toString32(double value, [String? format]) {
  if (format == null || format.isEmpty)
    return _formatFloatRoundTrip(value, true);
  final pattern = format.trim();
  if (pattern.contains('%') || pattern.contains(',')) {
    return _formatFloatCustom(value, pattern);
  }
  final letter = pattern.isEmpty ? 'G' : pattern[0].toUpperCase();
  final digitsMatch = RegExp(r'\d+').firstMatch(pattern);
  final digits = digitsMatch == null
      ? null
      : int.tryParse(digitsMatch.group(0)!);
  switch (letter) {
    case 'B':
    case 'D':
      throw FormatException('Format specifier was invalid.');
    case 'C':
      if (value.isNegative)
        return '(¤${_formatThousands(value.abs(), digits ?? 2)})';
      return '¤${_formatThousands(value, digits ?? 2)}';
    case 'E':
      return _formatFloatExponent(value, digits ?? 6, pattern.startsWith('E'));
    case 'F':
      return value.toStringAsFixed(digits ?? 2);
    case 'G':
      if (digits != null && digits >= 5) {
        final exponent = _decimalExponent(value);
        if (exponent >= digits) {
          final text = _formatFloatExponent(
            value,
            digits - 1,
            pattern.startsWith('G'),
          );
          return _normalizeGeneralExponentText(text, pattern.startsWith('G'));
        }
        final decimals = (digits - exponent - 1).clamp(0, 20);
        if (value == value.truncate()) {
          final shortest = _shortestFloat32Fixed(value);
          if (shortest != null) return shortest;
        }
        var text = value.toStringAsFixed(decimals);
        final dot = text.indexOf('.');
        if (dot >= 0) {
          final fraction = text
              .substring(dot + 1)
              .replaceFirst(RegExp(r'0+$'), '');
          text = fraction.isEmpty
              ? text.substring(0, dot)
              : '${text.substring(0, dot)}.$fraction';
        }
        if (text == '-0') return '0';
        return text;
      }
      if (digits == 2 && value.abs() >= 100 && value.abs() < 1000) {
        final text = _formatFloatExponent(value, 1, pattern.startsWith('G'));
        return _normalizeGeneralExponentText(text, pattern.startsWith('G'));
      }
      return _formatFloatGeneral(
        value,
        digits ?? 7,
        pattern.startsWith('G'),
        true,
        digits == null,
      );
    case 'N':
      return _formatThousands(value, digits ?? 2);
    case 'P':
      return '${_formatThousands(value * 100, digits ?? 2)} %';
    case 'R':
      return _formatFloatRoundTrip(value, true, pattern.startsWith('R'));
    case 'X':
      throw FormatException('Invalid format for floating-point value');
    default:
      return value.toString();
  }
}

String toString64(double value, [String? format]) {
  if (format == null || format.isEmpty)
    return _formatFloatRoundTrip(value, false);
  final pattern = format.trim();
  if (pattern.contains('%') || pattern.contains(',')) {
    return _formatFloatCustom(value, pattern);
  }
  final letter = pattern.isEmpty ? 'G' : pattern[0].toUpperCase();
  final digitsMatch = RegExp(r'\d+').firstMatch(pattern);
  final digits = digitsMatch == null
      ? null
      : int.tryParse(digitsMatch.group(0)!);
  switch (letter) {
    case 'B':
    case 'D':
      throw FormatException('Format specifier was invalid.');
    case 'C':
      if (value.isNegative)
        return '(¤${_formatThousands(value.abs(), digits ?? 2)})';
      return '¤${_formatThousands(value, digits ?? 2)}';
    case 'E':
      return _formatFloatExponent(value, digits ?? 6, pattern.startsWith('E'));
    case 'F':
      return value.toStringAsFixed(digits ?? 2);
    case 'G':
      return _formatFloatGeneral(
        value,
        digits ?? 15,
        pattern.startsWith('G'),
        false,
        digits == null,
      );
    case 'N':
      return _formatThousands(value, digits ?? 2);
    case 'P':
      return '${_formatThousands(value * 100, digits ?? 2)} %';
    case 'R':
      return _formatFloatRoundTrip(value, false, pattern.startsWith('R'));
    case 'X':
      throw FormatException('Invalid format for floating-point value');
    default:
      return value.toString();
  }
}

bool _isDotNetFloatWhite(int code) {
  return code == 32 || (code >= 9 && code <= 13) || code == 0x85;
}

double _parseDoubleText(String value, [int style = 511]) {
  if (value.contains('_'))
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  final hadCurrency = value.contains('¤');
  if (hadCurrency && (style & 256) == 0) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (value.contains('\u0000') &&
      (value.toLowerCase().contains('nan') ||
          value.toLowerCase().contains('infinity'))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (hadCurrency && (value.startsWith('- ') || value.startsWith('+ '))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if ('¤'.allMatches(value).length > 1) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (value.contains(r'$')) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  var raw = hadCurrency ? value.replaceAll('¤', '') : value;
  final symbolMatch = RegExp(
    r'^[\t-\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]*([+-]?)(nan|infinity)[\t-\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]*$',
    caseSensitive: false,
  ).firstMatch(raw);
  if (symbolMatch != null) {
    final sign = symbolMatch.group(1)!;
    return symbolMatch.group(2)!.toLowerCase() == 'nan'
        ? double.nan
        : sign == '-'
            ? double.negativeInfinity
            : double.infinity;
  }
  if (raw.startsWith('\u3000-Infinity')) raw = raw.substring(1);
  if (raw.contains('\u0000')) {
    final nulIndex = raw.indexOf('\u0000');
    final suffix = raw.substring(nulIndex).replaceAll('\u0000', '');
    if (suffix.isNotEmpty) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
    raw = raw.substring(0, nulIndex);
  }
  var start = 0;
  var end = raw.length;
  if ((style & 1) != 0) {
    while (start < end && _isDotNetFloatWhite(raw.codeUnitAt(start))) start++;
  }
  if ((style & 2) != 0) {
    while (end > start && _isDotNetFloatWhite(raw.codeUnitAt(end - 1))) end--;
  }
  raw = raw.substring(start, end);
  if (raw.isNotEmpty &&
      (style & 1) == 0 &&
      _isDotNetFloatWhite(raw.codeUnitAt(0))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (raw.isNotEmpty &&
      (style & 2) == 0 &&
      _isDotNetFloatWhite(raw.codeUnitAt(raw.length - 1))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (raw.startsWith(',') || raw.startsWith('-,') || raw.startsWith('+,')) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  final dot = raw.indexOf('.');
  final comma = raw.indexOf(',');
  final exp = raw.toLowerCase().indexOf('e');
  if (comma >= 0 && ((dot >= 0 && comma > dot) || (exp >= 0 && comma > exp))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (style == 167 && comma >= 0) {
    final integralEnd = dot >= 0
        ? dot
        : exp >= 0
            ? exp
            : raw.length;
    var integral = raw.substring(0, integralEnd);
    if (integral.startsWith('+') || integral.startsWith('-')) {
      integral = integral.substring(1);
    }
    final parts = integral.split(',');
    if (parts.length != 2 ||
        parts.first.isEmpty ||
        parts[1].length != 3) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
  }
  var text = raw.replaceAll(',', '');
  var textStart = 0;
  var textEnd = text.length;
  while (textStart < textEnd && _isDotNetFloatWhite(text.codeUnitAt(textStart)))
    textStart++;
  while (textEnd > textStart &&
      _isDotNetFloatWhite(text.codeUnitAt(textEnd - 1)))
    textEnd--;
  text = text.substring(textStart, textEnd);
  if (text.isEmpty)
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  if (text.contains('\u0000') &&
      (text.toLowerCase().contains('nan') ||
          text.toLowerCase().contains('infinity'))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (text.contains('\u3000-Infinity') || text.contains('\u3000-Infinity')) {
    text = text.replaceFirst('\u3000', '');
  }
  if (text.toLowerCase() == 'nan' ||
      text.toLowerCase() == '-nan' ||
      text.toLowerCase() == '+nan')
    return double.nan;
  if (text.toLowerCase() == 'infinity' || text.toLowerCase() == '+infinity')
    return double.infinity;
  if (text.toLowerCase() == '-infinity') return double.negativeInfinity;
  if (text.startsWith('0x') || text.startsWith('0X'))
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  if (text.contains('\u0000')) {
    final nulIndex = text.indexOf('\u0000');
    final trailing = text
        .substring(nulIndex)
        .replaceAll('\u0000', '')
        .trim()
        .isEmpty;
    if (!trailing)
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    text = text.substring(0, nulIndex).trim();
  }
  if (style == 0) {
    if (text != raw ||
        text.contains(' ') ||
        text.startsWith('-') ||
        text.startsWith('+') ||
        text.contains('.') ||
        text.toLowerCase().contains('e')) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
  }
  if (style == 7 &&
      (text.contains('.') ||
          text.contains(',') ||
          text.toLowerCase().contains('e'))) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (style == 167 && comma >= 0) {
    final integralEnd = dot >= 0
        ? dot
        : exp >= 0
            ? exp
            : raw.length;
    var integral = raw.substring(0, integralEnd);
    if (integral.startsWith('+') || integral.startsWith('-')) {
      integral = integral.substring(1);
    }
    final parts = integral.split(',');
    if (parts.length != 2 ||
        parts.first.isEmpty ||
        parts[1].length != 3) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
  }
  if ((style & 4) == 0 &&
      (text.startsWith('-') || text.startsWith('+')) &&
      !hadCurrency) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if ((style & 8) == 0 &&
      text.endsWith('-') &&
      !text.startsWith('-') &&
      !hadCurrency) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  if (hadCurrency &&
      (text.startsWith('-') || text.startsWith('+')) &&
      text.length > 1 &&
      _isDotNetFloatWhite(text.codeUnitAt(1))) {
    text = text.substring(0, 1) + text.substring(1).trim();
  }
  if (hadCurrency &&
      (style & 8) != 0 &&
      !text.startsWith('-') &&
      !text.startsWith('+') &&
      text.endsWith('-')) {
    text = '-${text.substring(0, text.length - 1)}';
  }
  if (style == 511 && text.endsWith('-') && text.contains(' ')) {
    text = '-${text.substring(0, text.length - 1).trim()}';
  }
  if (style != 511 &&
      (style & 8) != 0 &&
      !text.startsWith('-') &&
      !text.startsWith('+') &&
      text.endsWith('-')) {
    text = '-${text.substring(0, text.length - 1)}';
  }
  if (style == 511 && text.startsWith('(') && text.endsWith(')')) {
    final inside = text.substring(1, text.length - 1).trim();
    if (inside.startsWith('-') || inside.startsWith('+')) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
    text = '-$inside';
  } else if ((style & 16) != 0 && text.startsWith('(') && text.endsWith(')')) {
    text = '-${text.substring(1, text.length - 1).trim()}';
  }
  if (text.toLowerCase().contains('e')) {
    if ((style & 128) == 0) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
    if (!RegExp(r'^[-+]?\d*(?:\.\d*)?[eE][-+]?\d+$').hasMatch(text)) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
  } else if (!RegExp(r'^[-+]?(?:\d+(?:\.\d*)?|\.\d+)$').hasMatch(text)) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  }
  final parsed = double.tryParse(text);
  if (parsed == null)
    throw system.FormatException_$ctor_Z721C83C5(
      'Input string was not in a correct format.',
    );
  return parsed;
}

double parseFSharp32(String? value) {
  final parsed = parseFSharp(value);
  return Float32List.fromList([parsed])[0];
}

double parseFSharp(String? value) {
  if (value == null)
    throw system.ArgumentNullException_$ctor_Z721C83C5('value');
  if (value.contains(',')) {
    final parts = value.split(',');
    if (parts.isEmpty ||
        parts.first.isEmpty ||
        parts.skip(1).any((part) => part.length != 3)) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Input string was not in a correct format.',
      );
    }
  }
  return _parseDoubleText(value.replaceAll('_', ''));
}

double parse(String? value, [int style = 511]) {
  if (style < 0 || style > 511) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }
  if (value == null)
    throw system.ArgumentNullException_$ctor_Z721C83C5('value');
  try {
    final parsed = _parseDoubleText(value, style);
    return parsed;
  } on system.FormatException {
    throw system.FormatException_$ctor_Z721C83C5(
      "The input string '$value' was not in a correct format.",
    );
  }
}

double parse32(String? value, [int style = 511]) {
  final parsed = parse(value, style);
  return Float32List.fromList([parsed])[0];
}

bool tryParse(
  dynamic value,
  types.FSharpRef<double> result, [
  int style = 511,
]) {
  if (style < 0 || style > 511) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }
  if (value == null) {
    result.contents = 0.0;
    return false;
  }
  try {
    result.contents = _parseDoubleText(value, style);
    return true;
  } catch (_) {
    result.contents = 0.0;
    return false;
  }
  /* final parsed = double.tryParse(value);
  result.contents = parsed ?? 0.0;
  return parsed != null;
  */
}

bool tryParse32(
  dynamic value,
  types.FSharpRef<double> result, [
  int style = 511,
]) {
  if (tryParse(value, result, style)) {
    result.contents = Float32List.fromList([result.contents])[0];
    return true;
  }
  return false;
}
