import 'dart:math' as dart_math;

import 'String.dart' as string;
import 'System.dart' as system;
import 'Types.dart' as types;

Never _argumentNull(String? value, [String parameter = 'value']) {
  throw system.ArgumentNullException_$ctor_Z721C83C5(parameter);
}

Never _format() {
  throw system.FormatException_$ctor_Z721C83C5(
    'Input string was not in a correct format.',
  );
}

Never _overflow([int bits = 32, bool unsigned = false]) {
  final String typeName;
  if (bits == 8) {
    typeName = unsigned ? 'an unsigned byte' : 'a signed byte';
  } else if (bits == 16) {
    typeName = unsigned ? 'a UInt16' : 'an Int16';
  } else if (bits == 32) {
    typeName = unsigned ? 'a UInt32' : 'an Int32';
  } else {
    typeName = unsigned ? 'an unsigned integer' : 'a signed integer';
  }
  throw system.OverflowException_$ctor_Z721C83C5(
    'Value was either too large or too small for $typeName.',
  );
}

BigInt _parseUnsignedHex(String value) =>
    BigInt.tryParse(value, radix: 16) ?? _format();

int _checkRange(BigInt value, int bits, bool unsigned) {
  final min = unsigned ? BigInt.zero : -(BigInt.from(1) << (bits - 1));
  final max = unsigned
      ? (BigInt.from(1) << bits) - BigInt.one
      : (BigInt.from(1) << (bits - 1)) - BigInt.one;
  if (value < min || value > max) _overflow(bits, unsigned);
  return value.toInt();
}

String _trimForStyle(String value, int style) {
  var start = 0;
  if ((style & 1) != 0) {
    while (start < value.length && _isDotNetWhite(value.codeUnitAt(start))) {
      start++;
    }
  }
  var end = value.length;
  if ((style & 2) != 0) {
    while (end > start && _isDotNetWhite(value.codeUnitAt(end - 1))) {
      end--;
    }
  }
  return value.substring(start, end);
}

bool _isDotNetWhite(int code) => code == 32 || (code >= 9 && code <= 13);

String _trimConvertWhite(String value) {
  var start = 0;
  while (start < value.length && _isDotNetWhite(value.codeUnitAt(start))) {
    start++;
  }
  var end = value.length;
  while (end > start && _isDotNetWhite(value.codeUnitAt(end - 1))) {
    end--;
  }
  return value.substring(start, end);
}

void _checkNumberStyle(int style) {
  if (style < 0 ||
      style > 2047 ||
      ((style & 512) != 0 &&
          style != 512 &&
          style != 513 &&
          style != 514 &&
          style != 515) ||
      ((style & 1024) != 0 &&
          style != 1024 &&
          style != 1025 &&
          style != 1026 &&
          style != 1027 &&
          style != 1028)) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Invalid NumberStyles.',
      'style',
    );
  }
}

String _normalizeRadixNuls(String text, int style) {
  if ((style & 1) != 0) {
    var start = 0;
    while (start < text.length && _isDotNetWhite(text.codeUnitAt(start))) {
      start++;
    }
    text = text.substring(start);
  }
  var nulEnd = text.length;
  while (nulEnd > 0 && text.codeUnitAt(nulEnd - 1) == 0) {
    nulEnd--;
  }
  text = text.substring(0, nulEnd);
  if (!text.contains('\u0000') && (style & 2) != 0) {
    var end = text.length;
    while (end > 0 && _isDotNetWhite(text.codeUnitAt(end - 1))) {
      end--;
    }
    text = text.substring(0, end);
  }
  return text;
}

BigInt _parseText(String value, int style, int bits, bool unsigned) {
  _checkNumberStyle(style);
  final hexStyle = (style & 512) != 0;
  final binaryStyle = (style & 1024) != 0;
  var text = hexStyle || binaryStyle ? value : _trimForStyle(value, style);
  if (hexStyle || binaryStyle) {
    text = _normalizeRadixNuls(text, style);
  }
  if (text.isEmpty) _format();

  var negative = false;
  if ((style & 8) != 0 &&
      !text.startsWith('-') &&
      !text.startsWith('+') &&
      text.endsWith('-')) {
    negative = true;
    text = text.substring(0, text.length - 1);
  }
  if (text.startsWith('-') || text.startsWith('+')) {
    if ((style & 4) == 0) _format();
  }
  if (text.startsWith('-')) {
    negative = true;
    text = text.substring(1);
  } else if (text.startsWith('+')) {
    text = text.substring(1);
  }
  if (text.startsWith('-') || text.startsWith('+')) _format();

  if (text.startsWith('(') && text.endsWith(')')) {
    negative = true;
    text = text.substring(1, text.length - 1).trim();
  }

  if (text.isEmpty) _format();
  if (!hexStyle && !binaryStyle) {
    if (text.contains('.') && (style & 32) == 0) _format();
    if (text.toLowerCase().contains('e') && (style & 128) == 0) _format();
  }

  BigInt parsed;

  if (hexStyle) {
    if (!RegExp(r'^([0-9A-Fa-f]+)$').hasMatch(text)) _format();
    if (!unsigned && text.length > ((bits + 3) ~/ 4)) {
      _overflow(bits, unsigned);
    }
    parsed = _parseUnsignedHex(text);
  } else if (binaryStyle) {
    if (!RegExp(r'^([01]+)$').hasMatch(text)) _format();
    parsed =
        BigInt.tryParse(text, radix: 2) ?? _format();
  } else {
    if (text.toLowerCase().startsWith('0x') ||
        text.toLowerCase().startsWith('0b') ||
        text.toLowerCase().startsWith('0o')) {
      _format();
    }
    if (text.startsWith('0x') || text.startsWith('0X')) {
      parsed =
          BigInt.tryParse(text.substring(2), radix: 16) ?? _format();
    } else if (text.startsWith('0b') || text.startsWith('0B')) {
      parsed =
          BigInt.tryParse(text.substring(2), radix: 2) ?? _format();
    } else if (text.startsWith('0o') || text.startsWith('0O')) {
      parsed =
          BigInt.tryParse(text.substring(2), radix: 8) ?? _format();
    } else {
      if (text.contains(',')) {
        if ((style & 64) == 0) _format();
        text = text.replaceAll(',', '');
      }
      if (text.contains('_')) _format();
      if (text.contains('.') && !text.toLowerCase().contains('e')) {
        final parts = text.split('.');
        if (parts.length != 2 ||
            parts.any((part) => part.isEmpty) ||
            parts.any((part) => !RegExp(r'^\d+$').hasMatch(part))) {
          _format();
        }
        final digits = parts.join();
        parsed =
            BigInt.tryParse(digits) ?? _format();
        final scale = parts[1].length;
        if (unsigned && negative) _overflow(bits, unsigned);
        if (scale > 0) {
          final divisor = BigInt.from(10).pow(scale);
          if (parsed.remainder(divisor) != BigInt.zero) {
            _overflow(bits, unsigned);
          }
          parsed = parsed ~/ divisor;
        }
      } else if (text.toLowerCase().contains('e')) {
        final match = RegExp(r'^((?:\d+(?:\.\d*)?|\.\d+))[eE]([+-]?\d+)$')
            .firstMatch(text);
        if (match == null) _format();
        final mantissaText = match.group(1)!;
        final mantissaParts = mantissaText.split('.');
        final digits = mantissaParts.join();
        final coefficient = BigInt.tryParse(digits);
        if (coefficient == null) _format();
        if (coefficient == BigInt.zero) {
          if (unsigned && negative) _overflow(bits, unsigned);
          parsed = BigInt.zero;
        } else {
          var exponentText = match.group(2)!;
          var exponentSign = 1;
          if (exponentText.startsWith('-')) {
            exponentSign = -1;
            exponentText = exponentText.substring(1);
          } else if (exponentText.startsWith('+')) {
            exponentText = exponentText.substring(1);
          }
          final exponentMagnitude = int.tryParse(exponentText);
          if (exponentMagnitude == null || exponentMagnitude > 1000000) {
            _overflow(bits, unsigned);
          }
          final effectiveExponent = exponentSign * exponentMagnitude! -
              (mantissaParts.length == 2 ? mantissaParts[1].length : 0);
          if (effectiveExponent.abs() > 1000000) {
            _overflow(bits, unsigned);
          }
          if (effectiveExponent >= 0) {
            parsed = coefficient! * (BigInt.from(10).pow(effectiveExponent));
          } else {
            final divisor = BigInt.from(10).pow(-effectiveExponent);
            if (coefficient!.remainder(divisor) != BigInt.zero) {
              _overflow(bits, unsigned);
            }
            parsed = coefficient ~/ divisor;
          }
          if (unsigned && negative) _overflow(bits, unsigned);
        }
      } else {
        if (!RegExp(r'^\d+$').hasMatch(text)) _format();
        parsed =
            BigInt.tryParse(text) ?? _format();
      }
    }
  }

  if (hexStyle || binaryStyle) {
    if (!unsigned && text.length * (hexStyle ? 4 : 1) >= bits) {
      final signBit = BigInt.one << (bits - 1);
      final mask = (BigInt.one << bits) - BigInt.one;
      parsed &= mask;
      if ((parsed & signBit) != BigInt.zero) parsed -= BigInt.one << bits;
    }
  }

  if (negative) parsed = -parsed;
  return parsed;
}

String _formatIntegerExponent(int value, int digits, bool upper) {
  if (value == 0) {
    final fraction = ''.padRight(digits, '0');
    final mantissa = digits == 0 ? '0' : '0.$fraction';
    return '$mantissa${upper ? 'E' : 'e'}+000';
  }
  final sign = value < 0 ? '-' : '';
  final absText = value.abs().toString();
  var exponent = absText.length - 1;
  var mantissa;
  if (digits == 0) {
    mantissa = absText.substring(0, 1);
  } else {
    var fraction = absText.substring(1).padRight(digits, '0');
    if (absText.length > digits + 1) {
      fraction = absText.substring(1, digits + 1);
      final nextIndex = digits + 1;
      final nextDigit =
          int.tryParse(absText.substring(nextIndex, nextIndex + 1)) ?? 0;
      if (nextDigit >= 5) {
        var rounded = (int.tryParse(fraction) ?? 0) + 1;
        if (rounded.toString().length > digits) {
          exponent++;
          rounded = 0;
        }
        fraction = rounded.toString().padLeft(digits, '0');
      }
    }
    mantissa = '${absText.substring(0, 1)}.$fraction';
  }
  final exponentText = exponent.abs().toString().padLeft(3, '0');
  return '$sign$mantissa${upper ? 'E' : 'e'}${exponent >= 0 ? '+' : '-'}$exponentText';
}

String _formatIntegerGeneral(int value, int? digits, bool upper) {
  if (digits == null || digits == 0) return value.toString();
  if (value == 0) return '0';
  final sign = value < 0 ? '-' : '';
  final absText = value.abs().toString();
  final exponent = absText.length - 1;
  if (exponent >= digits) {
    final scale = exponent - digits + 1;
    final rounded = (value.abs() / dart_math.pow(10, scale)).round();
    var mantissaText = rounded.toString();
    var mantissa;
    if (mantissaText.length == 1) {
      mantissa = mantissaText;
    } else {
      mantissa = '${mantissaText.substring(0, 1)}.${mantissaText.substring(1)}';
    }
    mantissa = mantissa
        .replaceFirst(RegExp(r'\.0+$'), '')
        .replaceFirst(RegExp(r'(\.\d*?)0+$'), r'$1');
    final exponentText = exponent.abs().toString().padLeft(2, '0');
    return '$sign$mantissa${upper ? 'E' : 'e'}${exponent >= 0 ? '+' : '-'}$exponentText';
  }
  return '$sign$absText';
}

String toStringFormat(int value, String format) {
  final lower = format.toLowerCase();
  final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
  final digits = digitsMatch == null
      ? null
      : int.tryParse(digitsMatch.group(1)!);
  if (lower.startsWith('b')) {
    var text = value < 0
        ? (BigInt.from(value) & BigInt.from(0xffffffff)).toRadixString(2)
        : value.toRadixString(2);
    if (digits != null) text = text.padLeft(digits, '0');
    return text;
  }
  if (lower.startsWith('e')) {
    return _formatIntegerExponent(value, digits ?? 6, format.startsWith('E'));
  }
  if (lower.startsWith('g') || lower.startsWith('r')) {
    return _formatIntegerGeneral(
      value,
      digits,
      format.startsWith('G') || format.startsWith('R'),
    );
  }
  if (lower.startsWith('f')) {
    final count = digits ?? 2;
    final fraction = ''.padRight(count, '0');
    final sign = value < 0 ? '-' : '';
    return '$sign${value.abs()}${count == 0 ? '' : '.$fraction'}';
  }
  if (lower.startsWith('c')) {
    final count = digits ?? 2;
    final sign = value < 0 ? '-' : '';
    final absText = value.abs().toString();
    final grouped = StringBuffer();
    for (var i = 0; i < absText.length; i++) {
      if (i > 0 && (absText.length - i) % 3 == 0) grouped.write(',');
      grouped.write(absText[i]);
    }
    final fraction = ''.padRight(count, '0');
    final text = '¤${grouped.toString()}${count == 0 ? '' : '.$fraction'}';
    return sign.isEmpty ? text : '($text)';
  }
  if (lower.startsWith('n')) {
    final count = digits ?? 2;
    final text = value.abs().toString();
    final grouped = StringBuffer();
    for (var i = 0; i < text.length; i++) {
      if (i > 0 && (text.length - i) % 3 == 0) grouped.write(',');
      grouped.write(text[i]);
    }
    final sign = value < 0 ? '-' : '';
    final fraction = ''.padRight(count, '0');
    return '$sign${grouped.toString()}${count == 0 ? '' : '.$fraction'}';
  }
  if (lower.startsWith('p')) {
    final count = digits ?? 2;
    final scaled = (value * 100).abs();
    final text = scaled.toString();
    final grouped = StringBuffer();
    for (var i = 0; i < text.length; i++) {
      if (i > 0 && (text.length - i) % 3 == 0) grouped.write(',');
      grouped.write(text[i]);
    }
    final fraction = ''.padRight(count, '0');
    final sign = value < 0 ? '-' : '';
    return '$sign${grouped.toString()}${count == 0 ? '' : '.$fraction'} %';
  }
  if (format.toLowerCase().startsWith('x')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
    var text = value < 0
        ? (BigInt.from(value) & BigInt.from(0xffffffff)).toRadixString(16)
        : value.toRadixString(16);
    text = text.padLeft(width, '0');
    return format.startsWith('X') ? text.toUpperCase() : text.toLowerCase();
  }
  if (format.toLowerCase().startsWith('d')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
    final sign = value < 0 ? '-' : '';
    return '$sign${value.abs().toString().padLeft(width, '0')}';
  }
  return string.format('{0:$format}', value);
}

int parse(
  String? value, [
  int style = 511,
  bool unsigned = false,
  int bits = 32,
]) {
  if (value == null) _argumentNull(value, 's');
  try {
    final parsed = _parseText(value, style, bits, unsigned);
    return _checkRange(parsed, bits, unsigned);
  } on system.FormatException {
    throw system.FormatException_$ctor_Z721C83C5(
      "The input string '$value' was not in a correct format.",
    );
  }
}

int convertString(String? value, [bool unsigned = false, int bits = 32]) {
  if (value == null) return 0;
  var text = _trimConvertWhite(value);
  if (text.isEmpty) _format();
  if (text.contains('_') ||
      text.contains('.') ||
      text.toLowerCase().contains('e'))
    _format();

  var negative = false;
  if (text.startsWith('-')) {
    negative = true;
    text = text.substring(1);
  } else if (text.startsWith('+')) {
    text = text.substring(1);
  }
  if (!RegExp(r'^\d+$').hasMatch(text)) _format();
  var parsed = BigInt.tryParse(text) ?? BigInt.zero;
  if (negative) parsed = -parsed;
  return _checkRange(parsed, bits, unsigned);
}

int convertStringFSharp(String? value, [bool unsigned = false, int bits = 32]) {
  if (value == null) _argumentNull(value);
  var text = value.trim().replaceAll('_', '');
  if (text.isEmpty) _format();

  var negative = false;
  if (text.startsWith('+')) {
    if (text.startsWith('+0x') ||
        text.startsWith('+0X') ||
        text.startsWith('+0b') ||
        text.startsWith('+0B') ||
        text.startsWith('+0o') ||
        text.startsWith('+0O')) {
      _format();
    }
  }
  if (text.startsWith('-')) {
    negative = true;
    text = text.substring(1);
  } else if (text.startsWith('+')) {
    text = text.substring(1);
  }
  if (text.startsWith('-') || text.startsWith('+')) _format();
  if (text.isEmpty) _format();

  BigInt parsed;
  if (text.startsWith('0x') || text.startsWith('0X')) {
    parsed =
        BigInt.tryParse(text.substring(2), radix: 16) ?? _format();
  } else if (text.startsWith('0b') || text.startsWith('0B')) {
    parsed =
        BigInt.tryParse(text.substring(2), radix: 2) ?? _format();
  } else if (text.startsWith('0o') || text.startsWith('0O')) {
    parsed =
        BigInt.tryParse(text.substring(2), radix: 8) ?? _format();
  } else {
    parsed =
        BigInt.tryParse(text) ?? _format();
  }

  if (negative) parsed = -parsed;
  return _checkRange(parsed, bits, unsigned);
}

int parseBase(
  String? value,
  int radix, [
  bool unsigned = false,
  int bits = 32,
]) {
  if (value == null || value.isEmpty) return 0;
  if (radix != 2 && radix != 8 && radix != 10 && radix != 16) {
    throw system.ArgumentException_$ctor_Z384F8060('Invalid radix.', 'radix');
  }
  var text = _trimConvertWhite(value);
  if (text.startsWith('+')) text = text.substring(1);
  if (radix == 16 && (text.startsWith('0x') || text.startsWith('0X'))) {
    text = text.substring(2);
  }
  if (radix == 2 && (text.startsWith('0b') || text.startsWith('0B'))) {
    text = text.substring(2);
  }
  if (radix == 8 && (text.startsWith('0o') || text.startsWith('0O'))) {
    text = text.substring(2);
  }
  final parsed = BigInt.tryParse(text, radix: radix);
  if (parsed == null) _format();
  return _checkRange(parsed!, bits, unsigned);
}

bool tryParse(
  String? value, [
  int style = 511,
  bool unsigned = false,
  int bits = 32,
  types.FSharpRef<int>? result,
]) {
  result?.contents = 0;
  _checkNumberStyle(style);
  if (value == null) return false;
  try {
    final parsed = parse(value, style, unsigned, bits);
    result?.contents = parsed;
    return true;
  } on FormatException {
    return false;
  } on system.FormatException {
    return false;
  } on system.ArgumentNullException {
    return false;
  } on system.ArgumentException {
    return false;
  } on system.OverflowException {
    return false;
  }
}

String ToString(int value, [String? format]) =>
    format == null || format.isEmpty ? value.toString() : value.toString();

String toStringRadix(int value, int radix) {
  if (radix == 10) return value.toString();
  if (value < 0) value = 0xFFFFFFFF + value + 1;
  return value.toRadixString(radix);
}
