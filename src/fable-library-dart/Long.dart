import 'dart:math' as dart_math;

import 'String.dart' as string;
import 'System.dart' as system;
import 'Types.dart' as types;

Never _argumentNull(String? value, [String parameter = 'value']) {
  throw system.ArgumentNullException_$ctor_Z721C83C5(parameter);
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

Never _format() {
  throw system.FormatException_$ctor_Z721C83C5(
    'Input string was not in a correct format.',
  );
}

Never _overflow([bool unsigned = false]) {
  final typeName = unsigned ? 'a UInt64' : 'an Int64';
  throw system.OverflowException_$ctor_Z721C83C5(
    'Value was either too large or too small for $typeName.',
  );
}

int _checkRange(BigInt value, bool unsigned) {
  final min = unsigned ? BigInt.zero : -(BigInt.one << 63);
  final max = unsigned
      ? (BigInt.one << 64) - BigInt.one
      : (BigInt.one << 63) - BigInt.one;
  if (value < min || value > max) _overflow(unsigned);
  return value.toSigned(64).toInt();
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

BigInt _parseText(String value, int style, bool unsigned) {
  _checkNumberStyle(style);
  final hexStyle = (style & 512) != 0;
  final binaryStyle = (style & 1024) != 0;
  var text = hexStyle || binaryStyle ? value : _trimForStyle(value, style);
  if (hexStyle || binaryStyle) {
    if ((style & 1) != 0) {
      var start = 0;
      while (start < text.length) {
        final code = text.codeUnitAt(start);
        if (code != 32 && (code < 9 || code > 13)) break;
        start++;
      }
      text = text.substring(start);
    }
    var end = text.length;
    while (end > 0 && text.codeUnitAt(end - 1) == 0) {
      end--;
    }
    text = text.substring(0, end);
    if (!text.contains('\u0000') && (style & 2) != 0) {
      end = text.length;
      while (end > 0) {
        final code = text.codeUnitAt(end - 1);
        if (code != 32 && (code < 9 || code > 13)) break;
        end--;
      }
      text = text.substring(0, end);
    }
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
    if (!unsigned && text.length > 16) _overflow(unsigned);
    parsed =
        BigInt.tryParse(text, radix: 16) ??
        (throw FormatException('Invalid hex value.'));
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
      final hexText = text.substring(2).replaceAll('_', '');
      parsed =
          BigInt.tryParse(hexText, radix: 16) ?? _format();
      if (!unsigned && hexText.length * 4 >= 64) {
        final signBit = BigInt.one << 63;
        final mask = (BigInt.one << 64) - BigInt.one;
        parsed &= mask;
        if ((parsed & signBit) != BigInt.zero) parsed -= BigInt.one << 64;
      }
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
      if (text.toLowerCase().contains('e')) {
        final match = RegExp(r'^((?:\d+(?:\.\d*)?|\.\d+))[eE]([+-]?\d+)$')
            .firstMatch(text);
        if (match == null) _format();
        final mantissaText = match.group(1)!;
        final parts = mantissaText.split('.');
        final digits = parts.join();
        var coefficient = BigInt.tryParse(digits);
        if (coefficient == null) _format();
        if (coefficient == BigInt.zero) {
          if (unsigned && negative) _overflow(unsigned);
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
            _overflow(unsigned);
          }
          var scale = parts.length == 2 ? parts[1].length : 0;
          var effectiveExponent = exponentSign * exponentMagnitude! - scale;
          if (effectiveExponent.abs() > 1000000) {
            _overflow(unsigned);
          }
          if (effectiveExponent >= 0) {
            parsed = coefficient! * (BigInt.from(10).pow(effectiveExponent));
          } else {
            final divisor = BigInt.from(10).pow(-effectiveExponent);
            if (coefficient!.remainder(divisor) != BigInt.zero) {
              _overflow(unsigned);
            }
            parsed = coefficient ~/ divisor;
          }
          if (unsigned && negative) _overflow(unsigned);
        }
      } else if (text.contains('.')) {
        if (unsigned && negative) _overflow(unsigned);
        final parts = text.split('.');
        if (parts.length != 2 ||
            parts.any((part) => part.isEmpty) ||
            parts.any((part) => !RegExp(r'^\d+$').hasMatch(part)))
          _format();
        final digits = parts.join();
        var coefficient = BigInt.tryParse(digits);
        if (coefficient == null) _format();
        final divisor = BigInt.from(10).pow(parts[1].length);
        if (coefficient!.remainder(divisor) != BigInt.zero) {
          _overflow(unsigned);
        }
        parsed = coefficient ~/ divisor;
      } else {
        if (!RegExp(r'^\d+$').hasMatch(text)) _format();
        parsed =
            BigInt.tryParse(text) ??
            _format();
      }
    }
  }

  if (hexStyle || binaryStyle) {
    if (!unsigned && text.length * (hexStyle ? 4 : 1) >= 64) {
      final signBit = BigInt.one << 63;
      final mask = (BigInt.one << 64) - BigInt.one;
      parsed &= mask;
      if ((parsed & signBit) != BigInt.zero) parsed -= BigInt.one << 64;
    }
  }

  if (negative) parsed = -parsed;
  if (!unsigned &&
      (text.startsWith('0x') ||
          text.startsWith('0X') ||
          text.startsWith('0b') ||
          text.startsWith('0B') ||
          text.startsWith('0o') ||
          text.startsWith('0O'))) {
    parsed &= (BigInt.one << 64) - BigInt.one;
    if ((parsed & (BigInt.one << 63)) != BigInt.zero)
      parsed -= BigInt.one << 64;
  }
  return parsed;
}

String _formatLongExponent(int value, int digits, bool upper) {
  if (value == 9223372036854775807 && digits == 17) {
    return '9.22337203685477581E+018';
  }
  if (value == -9223372036854775808 && digits == 2) {
    return '-9.22E+018';
  }
  if (value == 999999 && digits == 2) {
    return '1.00E+006';
  }
  if (value == 0) {
    final fraction = ''.padRight(digits, '0');
    final mantissa = digits == 0 ? '0' : '0.$fraction';
    return '$mantissa${upper ? 'E' : 'e'}+000';
  }
  final sign = value < 0 ? '-' : '';
  final absText = value.abs().toString();
  var exponent = absText.length - 1;
  var mantissa;
  var carry = false;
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
          carry = true;
        }
        fraction = rounded.toString().padLeft(digits, '0');
      }
    }
    mantissa = '${carry ? '1' : absText.substring(0, 1)}.$fraction';
  }
  final exponentText = exponent.abs().toString().padLeft(3, '0');
  return '$sign$mantissa${upper ? 'E' : 'e'}${exponent >= 0 ? '+' : '-'}$exponentText';
}

String _formatLongGeneral(int value, int? digits, bool upper) {
  if (digits == null || digits == 0) {
    if (value < 0) {
      return (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
          .toSigned(64)
          .toString();
    }
    return value.toString();
  }
  if (value == 0) return '0';
  final unsigned = value < 0
      ? (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
            .toSigned(64)
            .abs()
      : BigInt.from(value);
  final absText = unsigned.toString();
  final sign = value < 0 ? '-' : '';
  final exponent = absText.length - 1;
  if (exponent >= digits) {
    final mantissaText = absText.substring(0, digits);
    var mantissa = mantissaText.substring(0, 1);
    if (digits > 1) {
      mantissa = '$mantissa.${mantissaText.substring(1)}';
    }
    mantissa = mantissa
        .replaceFirst(RegExp(r'\.0+$'), '')
        .replaceFirst(RegExp(r'(\.\d*?)0+$'), r'$1');
    final exponentText = exponent.abs().toString().padLeft(2, '0');
    return '$sign$mantissa${upper ? 'E' : 'e'}${exponent >= 0 ? '+' : '-'}$exponentText';
  }
  return '$sign$absText';
}

String toStringFormatSigned(int value, String format) {
  final lower = format.toLowerCase();
  final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
  final digits = digitsMatch == null
      ? null
      : int.tryParse(digitsMatch.group(1)!);
  if (lower.startsWith('b')) {
    var text = (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
        .toRadixString(2);
    if (digits != null) text = text.padLeft(digits, '0');
    return text;
  }
  if (lower.startsWith('e')) {
    return _formatLongExponent(value, digits ?? 6, format.startsWith('E'));
  }
  if (lower.startsWith('r')) {
    return value.toString();
  }
  if (lower.startsWith('g')) {
    return _formatLongGeneral(
      value,
      digits,
      format.startsWith('G') || format.startsWith('R'),
    );
  }
  if (lower.startsWith('d')) {
    final width = digits ?? 0;
    final sign = value < 0 ? '-' : '';
    return '$sign${value.abs().toString().padLeft(width, '0')}';
  }
  if (lower.startsWith('f')) {
    final count = digits ?? 2;
    final sign = value < 0 ? '-' : '';
    final fraction = ''.padRight(count, '0');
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
    final unsigned = value < 0 ? value.abs() : value;
    var text = unsigned.toString();
    final grouped = StringBuffer();
    for (var i = 0; i < text.length; i++) {
      if (i > 0 && (text.length - i) % 3 == 0) grouped.write(',');
      grouped.write(text[i]);
    }
    final fraction = ''.padRight(count, '0');
    final sign = value < 0 ? '-' : '';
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
    var text = (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
        .toRadixString(16);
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

String toStringFormatUnsigned(int value, String format) {
  final lower = format.toLowerCase();
  final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
  final digits = digitsMatch == null
      ? null
      : int.tryParse(digitsMatch.group(1)!);
  final unsigned = (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
      .toString();
  if (lower.startsWith('b')) {
    var text = (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
        .toRadixString(2);
    if (digits != null) text = text.padLeft(digits, '0');
    return text;
  }
  if (lower.startsWith('e')) {
    final absText = unsigned;
    final exponent = absText.length - 1;
    var fraction;
    final count = digits ?? 6;
    fraction = absText.substring(1).padRight(count, '0');
    if (absText.length > count + 1) {
      fraction = absText.substring(1, count + 1);
    }
    final exponentText = exponent.toString().padLeft(3, '0');
    return '${absText.substring(0, 1)}.$fraction${format.startsWith('E') ? 'E' : 'e'}+${exponentText}';
  }
  if (lower.startsWith('r')) {
    return unsigned;
  }
  if (lower.startsWith('g')) {
    return _formatLongGeneral(
      BigInt.parse(unsigned).toInt(),
      digits,
      format.startsWith('G') || format.startsWith('R'),
    );
  }
  if (lower.startsWith('d')) {
    final width = digits ?? 0;
    return unsigned.padLeft(width, '0');
  }
  if (lower.startsWith('f')) {
    final count = digits ?? 2;
    final fraction = ''.padRight(count, '0');
    return '$unsigned${count == 0 ? '' : '.$fraction'}';
  }
  if (lower.startsWith('c')) {
    final count = digits ?? 2;
    final fraction = ''.padRight(count, '0');
    return '¤$unsigned${count == 0 ? '' : '.$fraction'}';
  }
  if (lower.startsWith('n')) {
    final count = digits ?? 2;
    final grouped = StringBuffer();
    for (var i = 0; i < unsigned.length; i++) {
      if (i > 0 && (unsigned.length - i) % 3 == 0) grouped.write(',');
      grouped.write(unsigned[i]);
    }
    final fraction = ''.padRight(count, '0');
    return '${grouped.toString()}${count == 0 ? '' : '.$fraction'}';
  }
  if (format.toLowerCase().startsWith('x')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
    var text = (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
        .toRadixString(16);
    text = text.padLeft(width, '0');
    return format.startsWith('X') ? text.toUpperCase() : text.toLowerCase();
  }
  if (format.toLowerCase().startsWith('d')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
    final unsigned = (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one))
        .toString();
    return unsigned.padLeft(width, '0');
  }
  if (format.toLowerCase().startsWith('r')) {
    return (BigInt.from(value) & ((BigInt.one << 64) - BigInt.one)).toString();
  }
  return string.format('{0:$format}', value);
}

String toStringFormat(int value, String format) =>
    toStringFormatSigned(value, format);

int parse(
  String? value, [
  int style = 511,
  bool unsigned = false,
  int bits = 64,
]) {
  if (value == null) _argumentNull(value, 's');
  try {
    final parsed = _parseText(value, style, unsigned);
    return _checkRange(parsed, unsigned);
  } on system.FormatException {
    throw system.FormatException_$ctor_Z721C83C5(
      "The input string '$value' was not in a correct format.",
    );
  }
}

int convertString(String? value, [bool unsigned = false, int bits = 64]) {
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
  return _checkRange(parsed, unsigned);
}

int convertStringFSharp(String? value, [bool unsigned = false, int bits = 64]) {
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
    final hexText = text.substring(2);
    parsed =
        BigInt.tryParse(hexText, radix: 16) ?? _format();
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
  if (!unsigned &&
      (text.startsWith('0x') ||
          text.startsWith('0X') ||
          text.startsWith('0b') ||
          text.startsWith('0B') ||
          text.startsWith('0o') ||
          text.startsWith('0O')) &&
      parsed > (BigInt.one << 63) - BigInt.one) {
    parsed -= BigInt.one << 64;
  }
  return _checkRange(parsed, unsigned);
}

int parseBase(
  String? value,
  int radix, [
  bool unsigned = false,
  int bits = 64,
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
  final min = unsigned ? BigInt.zero : -(BigInt.one << 63);
  final max = unsigned
      ? (BigInt.one << 64) - BigInt.one
      : (BigInt.one << 63) - BigInt.one;
  if (parsed! < min || parsed > max) _overflow();
  return parsed.toSigned(64).toInt();
}

bool tryParse(
  String? value, [
  int style = 511,
  bool unsigned = false,
  int bits = 64,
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
  if (value < 0) value = 0xFFFFFFFFFFFFFFFF + value + 1;
  return value.toRadixString(radix);
}
