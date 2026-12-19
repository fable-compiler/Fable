// ignore_for_file: file_names, constant_identifier_names

import 'dart:convert';
import 'dart:math' as dart_math;

import 'Decimal.dart' as decimal;
import 'Float.dart' as float;
import 'System.dart' as system;

class StringComparison {
  static const CurrentCulture = 0;
  static const CurrentCultureIgnoreCase = 1;
  static const InvariantCulture = 2;
  static const InvariantCultureIgnoreCase = 3;
  static const Ordinal = 4;
  static const OrdinalIgnoreCase = 5;
}

// Dart doesn't seem to make distinction between cultures or does it implicitly
// Also, apparently Dart comparer lower/uppercase strings differently as how .NET does

int compareWith(String x, String y, int options) {
  final isIgnoreCase =
      options == StringComparison.CurrentCultureIgnoreCase ||
      options == StringComparison.InvariantCultureIgnoreCase ||
      options == StringComparison.OrdinalIgnoreCase;

  if (isIgnoreCase) {
    return x.toLowerCase().compareTo(y.toLowerCase());
  } else {
    return x.compareTo(y);
  }
}

int compare(String x, String y, [bool? ignoreCase]) {
  return compareWith(
    x,
    y,
    ignoreCase == true
        ? StringComparison.CurrentCultureIgnoreCase
        : StringComparison.CurrentCulture,
  );
}

int compareSubstringsWith(
  String strA,
  int indexA,
  String strB,
  int indexB,
  int length,
  int options,
) {
  final subA = strA.substring(indexA, indexA + length);
  final subB = strB.substring(indexB, indexB + length);
  return compareWith(subA, subB, options);
}

int compareSubstrings(
  String strA,
  int indexA,
  String strB,
  int indexB,
  int length, [
  bool? ignoreCase,
]) {
  return compareSubstringsWith(
    strA,
    indexA,
    strB,
    indexB,
    length,
    ignoreCase == true
        ? StringComparison.CurrentCultureIgnoreCase
        : StringComparison.CurrentCulture,
  );
}

int indexOfAny(String str, List<int> anyOf, [int? startIndex, int? length]) {
  if (str == '') {
    return -1;
  }
  startIndex ??= 0;
  if (startIndex < 0) {
    throw Exception('Start index cannot be negative');
  }
  length ??= str.length - startIndex;
  if (length < 0) {
    throw Exception('Length cannot be negative');
  }
  final endIndex = startIndex + length;
  if (endIndex > str.length) {
    throw Exception('Invalid startIndex and length');
  }
  str = str.substring(startIndex, endIndex);
  for (final c in anyOf) {
    final index = str.indexOf(String.fromCharCode(c));
    if (index > -1) {
      return index + startIndex;
    }
  }
  return -1;
}

int getCharAtIndex(String input, int index) {
  if (index < 0 || index >= input.length) {
    throw Exception('Index was outside the bounds of the array.');
  }
  return input.codeUnitAt(index);
}

int getRuneAt(String input, int index) {
  if (index < 0 || index >= input.length) {
    throw Exception('Index was outside the bounds of the array.');
  }

  late final iterator;
  try {
    iterator = RuneIterator.at(input, index);
  } on ArgumentError catch (e) {
    throw Exception(e.message);
  }

  iterator.moveNext();
  final rune = iterator.current;

  if (rune >= 0xD800 && rune <= 0xDFFF) {
    throw Exception('Invalid UTF-16 sequence at index $index.');
  }
  return rune;
}

Iterable<int> enumerateRunes(String input) {
  return input.runes.map(
    (rune) => rune >= 0xD800 && rune <= 0xDFFF ? 0xFFFD : rune,
  );
}

List<String> splitWithChars(
  String str, [
  List<int>? splitters,
  int? count,
  int? options,
]) {
  splitters ??= [];
  return split(
    str,
    splitters.map((x) => String.fromCharCode(x)).toList(),
    count,
    options,
  );
}

List<String> splitWithRegExp(
  String str,
  RegExp reg, [
  int? count,
  int? options,
]) {
  if (count != null && count < 0) {
    throw Exception('Count cannot be less than zero');
  }
  if (count == 0) {
    return [];
  }

  options ??= 0;
  final removeEmpty = (options & 1) == 1;
  final trim = (options & 2) == 2;

  final List<String> splits = [];

  var lastIndex = 0;
  for (var match in reg.allMatches(str).toList()) {
    final candidate = trim
        ? str.substring(lastIndex, match.start).trim()
        : str.substring(lastIndex, match.start);

    if (!removeEmpty || candidate.isNotEmpty) {
      if (count != null && splits.length + 1 == count) {
        splits.add(
          trim ? str.substring(lastIndex).trim() : str.substring(lastIndex),
        );
        break;
      } else {
        splits.add(candidate);
      }
    }
    lastIndex = match.end;
  }

  // Last match
  if (count == null || splits.length < count) {
    final candidate = trim
        ? str.substring(lastIndex).trim()
        : str.substring(lastIndex);
    if (!removeEmpty || candidate.isNotEmpty) {
      splits.add(candidate);
    }
  }

  return splits;
}

List<String> split(
  String str, [
  List<String>? splitters,
  int? count,
  int? options,
]) {
  splitters ??= [];
  splitters = splitters
      .where((x) => x.isNotEmpty)
      .map((x) => RegExp.escape(x))
      .toList();
  splitters = splitters.isNotEmpty ? splitters : ['\\s'];

  final reg = RegExp(splitters.join('|'));
  return splitWithRegExp(str, reg, count, options);
}

String patternFromChars(List<int> chars) =>
    RegExp.escape(chars.map((e) => String.fromCharCode(e)).join());

String trim(String str, List<int> chars) {
  if (chars.isEmpty) {
    return str.trim();
  }

  final pattern = '[' + patternFromChars(chars) + ']+';
  return str
      .replaceFirst(RegExp('^' + pattern), '')
      .replaceAll(RegExp(pattern + r'$'), '');
}

String trimStart(String str, List<int> chars) {
  return chars.isEmpty
      ? str.trimLeft()
      : str.replaceAll(RegExp('^[' + patternFromChars(chars) + ']+'), '');
}

String trimEnd(String str, List<int> chars) {
  return chars.isEmpty
      ? str.trimRight()
      : str.replaceAll(RegExp('[' + patternFromChars(chars) + r']+$'), '');
}

bool isNullOrEmpty(String? str) {
  return str == null || str.isEmpty;
}

bool isNullOrWhiteSpace(String? str) {
  return str == null || RegExp(r'^\s*$').hasMatch(str);
}

String insert(String str, int startIndex, String value) {
  if (startIndex < 0 || startIndex > str.length) {
    throw Exception(
      'startIndex is negative or greater than the length of this instance.',
    );
  }
  return str.substring(0, startIndex) + value + str.substring(startIndex);
}

String remove(String str, int startIndex, [int? count]) {
  if (startIndex >= str.length) {
    throw Exception('startIndex must be less than length of string');
  }
  if (count != null) {
    if (startIndex + count > str.length) {
      throw Exception(
        'Index and count must refer to a location within the string.',
      );
    }
    return str.substring(0, startIndex) + str.substring(startIndex + count);
  } else {
    return str.substring(0, startIndex);
  }
}

String initialize(int count, String Function(int) initializer) {
  if (count < 0) {
    throw Exception('String length must be non-negative');
  }
  final xs = <String>[];
  for (var i = 0; i < count; i++) {
    xs.add(initializer(i));
  }
  return xs.join('');
}

String replicate(int count, String str) {
  return initialize(count, (_) => str);
}

String joinWithIndices(
  String delimiter,
  List<String> xs,
  int startIndex,
  int count,
) {
  final endIndexPlusOne = startIndex + count;
  if (endIndexPlusOne > xs.length) {
    throw Exception(
      'Index and count must refer to a location within the buffer.',
    );
  }
  return xs.sublist(startIndex, endIndexPlusOne).join(delimiter);
}

String filter(bool Function(int) predicate, String str) {
  return String.fromCharCodes(str.runes.where(predicate));
}

String collect(String Function(int) mapping, String str) {
  return str.runes.map(mapping).join();
}

String map(int Function(int) mapping, String str) {
  return String.fromCharCodes(str.runes.map(mapping));
}

String mapIndexed(int Function(int, int) mapping, String str) {
  var index = -1;
  return String.fromCharCodes(
    str.runes.map((int rune) {
      index++;
      return mapping(index, rune);
    }),
  );
}

String toHexStringLower(List<int>? inArray, [int? offset, int? length]) {
  if (inArray == null) {
    throw system.ArgumentNullException_$ctor_Z721C83C5('inArray');
  }
  offset ??= 0;
  length ??= inArray.length - offset;
  if (length < 0) {
    throw system.ArgumentOutOfRangeException_$ctor_Z384F8060(
      'length',
      'Non-negative number required.',
    );
  }
  if (offset < 0) {
    throw system.ArgumentOutOfRangeException_$ctor_Z384F8060(
      'offset',
      'Non-negative number required.',
    );
  }
  if (offset > inArray.length - length) {
    throw system.ArgumentOutOfRangeException_$ctor_Z721C83C5('offset');
  }
  return inArray
      .sublist(offset, offset + length)
      .map((b) => b.toRadixString(16).padLeft(2, '0'))
      .join();
}

String toHexString(List<int>? inArray, [int? offset, int? length]) {
  return toHexStringLower(inArray, offset, length).toUpperCase();
}

String format(
  dynamic first, [
  dynamic second,
  dynamic third,
  dynamic fourth,
  dynamic fifth,
]) {
  String pattern;
  final args = <dynamic>[];

  if (first is String && (first.contains('{') || first.contains('}'))) {
    pattern = first;
    if (second is List) {
      args.addAll(second);
    } else {
      if (second != null) args.add(second);
      if (third != null) args.add(third);
      if (fourth != null) args.add(fourth);
      if (fifth != null) args.add(fifth);
    }
  } else if (second is String &&
      (second.contains('{') || second.contains('}'))) {
    pattern = second;
    if (third is List) {
      args.addAll(third);
    } else {
      if (third != null) args.add(third);
      if (fourth != null) args.add(fourth);
      if (fifth != null) args.add(fifth);
    }
  } else {
    pattern = first?.toString() ?? '';
  }

  final regExp = RegExp(r'\{(\d+)(,-?\d+)?(?::([^}]+))?\}');
  return pattern.replaceAllMapped(regExp, (match) {
    final index = int.tryParse(match.group(1) ?? '') ?? 0;
    if (index >= args.length) return '';
    final value = args[index];
    final format = match.group(3);
    var formatted = _formatValue(value, format);
    final alignmentText = match.group(2);
    if (alignmentText != null) {
      final alignment = int.tryParse(alignmentText.substring(1)) ?? 0;
      if (alignment > 0) {
        formatted = formatted.padLeft(alignment);
      } else if (alignment < 0) {
        formatted = formatted.padRight(-alignment);
      }
    }
    return formatted;
  });
}

String _formatThousands(String text) {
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

String _formatExponent(dynamic value, int digits, bool upper) {
  if (value is int) {
    if (value == 0) {
      final fraction = ''.padRight(digits, '0');
      return '${digits == 0 ? '0' : '0.$fraction'}${upper ? 'E' : 'e'}+000';
    }
    final sign = value < 0 ? '-' : '';
    final absText = value.abs().toString();
    var exponent = absText.length - 1;
    var first = absText.substring(0, 1);
    var kept = absText.substring(1).padRight(digits, '0');
    if (kept.length > digits) kept = kept.substring(0, digits);
    if (digits > 0 && absText.length > digits + 1) {
      final nextDigit =
          int.tryParse(absText.substring(digits + 1, digits + 2)) ?? 0;
      if (nextDigit >= 5) {
        final keptNumber = (int.tryParse(kept) ?? 0) + 1;
        if (keptNumber.toString().length > digits) {
          first = '1';
          kept = ''.padRight(digits, '0');
          exponent++;
        } else {
          kept = keptNumber.toString().padLeft(digits, '0');
        }
      }
    }
    final mantissaDigits = digits == 0 ? first : '$first.$kept';
    final exponentText = exponent.abs().toString().padLeft(3, '0');
    final exponentSign = exponent >= 0 ? '+' : '-';
    return '$sign$mantissaDigits${upper ? 'E' : 'e'}$exponentSign$exponentText';
  }

  final number = value is num ? value.toDouble() : 0.0;
  if (number.isNaN) return 'NaN';
  if (number.isInfinite) return number.isNegative ? '-Infinity' : 'Infinity';
  if (number == 0)
    return '${number.isNegative ? '-' : ''}${(1.0).toStringAsFixed(digits).replaceFirst('1.', upper ? '1.' : '1.')}${upper ? 'E' : 'e'}+000';
  final exponent = (dart_math.log(number.abs()) / dart_math.ln10).floor();
  final significand = number / dart_math.pow(10, exponent);
  final text = significand.toStringAsFixed(digits);
  final sign = exponent >= 0 ? '+' : '-';
  final exponentText = exponent.abs().toString().padLeft(3, '0');
  final signText = number.isNegative && !significand.isNegative ? '-' : '';
  return '$signText$text${upper ? 'E' : 'e'}$sign$exponentText';
}

String _formatGeneral(dynamic value, int? precision, bool upper) {
  if (value is! num) return value.toString();
  final number = value.toDouble();
  if (number.isNaN) return 'NaN';
  if (number.isInfinite) return number.isNegative ? '-Infinity' : 'Infinity';
  if (number == 0) return number.isNegative ? '-0' : '0';
  final digits = precision ?? (value is int ? 15 : 15);
  final exponent = (dart_math.log(number.abs()) / dart_math.ln10).floor();
  if (exponent < -4 || exponent >= digits) {
    var adjusted = number;
    if (adjusted.isFinite) {
      adjusted += adjusted.isNegative ? -1e-12 : 1e-12;
    }
    var text = _formatExponent(adjusted, digits - 1, upper);
    final eIndex = text.indexOf(upper ? 'E' : 'e');
    if (eIndex >= 0) {
      final mantissa = text.substring(0, eIndex);
      var exponentPart = text.substring(eIndex);
      exponentPart = exponentPart.replaceAllMapped(
        RegExp(r'([+-])0+(\d+)'),
        (match) => '${match.group(1)!}${match.group(2)!}',
      );
      final dot = mantissa.indexOf('.');
      if (dot >= 0) {
        var fraction = mantissa
            .substring(dot + 1)
            .replaceFirst(RegExp(r'0+$'), '');
        final sign = mantissa.startsWith('-') ? '-' : '';
        var integer = mantissa.substring(sign.isEmpty ? 0 : 1, dot);
        text =
            '$sign${fraction.isEmpty ? integer : '$integer.$fraction'}$exponentPart';
      }
    }
    return text;
  }
  final decimals = exponent >= 0
      ? (digits - exponent - 1).clamp(0, 15)
      : (digits - 1).clamp(0, 15);
  var text = number.toStringAsFixed(decimals);
  final dot = text.indexOf('.');
  if (dot >= 0) {
    var fraction = text.substring(dot + 1).replaceFirst(RegExp(r'0+$'), '');
    text = fraction.isEmpty
        ? text.substring(0, dot)
        : '${text.substring(0, dot)}.$fraction';
  }
  return text;
}

String _formatValue(dynamic value, String? format) {
  if (format == null || format.isEmpty) {
    if (value is int) return value.toString();
    if (value is num) {
      if (value.isNegative && value == 0) return '-0';
      return float.toString64(value.toDouble());
    }
    return value.toString();
  }

  final lower = format.toLowerCase();
  if (lower.startsWith('b')) {
    if (value is int) {
      final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
      final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
      var text = value < 0
          ? (value & 0xffffffff).toRadixString(2)
          : value.toRadixString(2);
      text = text.padLeft(width, '0');
      return text;
    }
    throw system.FormatException_$ctor_Z721C83C5(
      'Format specifier was invalid.',
    );
  }
  if (lower.startsWith('c')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final digits = digitsMatch == null ? 2 : int.parse(digitsMatch.group(1)!);
    if (value is num) {
      final fixed = value.abs().toStringAsFixed(digits);
      final formatted = '¤${_formatThousands(fixed)}';
      return value.isNegative ? '($formatted)' : formatted;
    }
  }
  if (lower.startsWith('d')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
    if (value is int) {
      final sign = value < 0 ? '-' : '';
      final digits = value.abs().toString().padLeft(width, '0');
      return '$sign$digits';
    }
    throw system.FormatException_$ctor_Z721C83C5(
      'Format specifier was invalid.',
    );
  }
  if (lower.startsWith('n')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final digits = digitsMatch == null ? 2 : int.parse(digitsMatch.group(1)!);
    if (value is num) {
      final fixed = value.toStringAsFixed(digits);
      return _formatThousands(fixed);
    }
    if (value is decimal.Decimal) {
      return _formatThousands(decimal.toString(value, 'N$digits'));
    }
  }
  if (lower.startsWith('e')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final digits = digitsMatch == null ? 6 : int.parse(digitsMatch.group(1)!);
    if (value is num)
      return _formatExponent(value, digits, format.startsWith('E'));
  }
  if (lower.startsWith('f')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final digits = digitsMatch == null ? 2 : int.parse(digitsMatch.group(1)!);
    if (value is num) return value.toStringAsFixed(digits);
  }
  if (lower.startsWith('g')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final digits = digitsMatch == null
        ? null
        : int.parse(digitsMatch.group(1)!);
    if (value is int) {
      if (digits == null || digits == 0) return value.toString();
      final sign = value < 0 ? '-' : '';
      final absText = value.abs().toString();
      final exponent = absText.length - 1;
      if (exponent >= digits) {
        final scale = exponent - digits + 1;
        final rounded = (value.abs() / dart_math.pow(10, scale)).round();
        var mantissaText = rounded.toString();
        var mantissa = mantissaText.length == 1
            ? mantissaText
            : '${mantissaText.substring(0, 1)}.${mantissaText.substring(1)}';
        mantissa = mantissa
            .replaceFirst(RegExp(r'\.0+$'), '')
            .replaceFirst(RegExp(r'(\.\d*?)0+$'), r'$1');
        final exponentText = exponent.toString().padLeft(2, '0');
        return '$sign$mantissa${format.startsWith('G') ? 'E' : 'e'}+$exponentText';
      }
      return '$sign$absText';
    }
    if (value is num) return float.toString64(value.toDouble(), format);
  }
  if (format.contains('%')) {
    var scaled = value is num ? value.toDouble() : 0.0;
    final trailingPercentCount =
        RegExp(r'%+$').firstMatch(format)?.group(0)?.length ?? 0;
    if (trailingPercentCount > 0)
      scaled *= dart_math.pow(100, trailingPercentCount).toDouble();
    var placeholder = format;
    placeholder = placeholder.replaceAll(RegExp(r'%'), '');
    final dot = placeholder.indexOf('.');
    final digits = dot < 0
        ? 0
        : placeholder.substring(dot + 1).replaceAll(RegExp(r'[^0]'), '').length;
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
    if (placeholder.contains(',')) fixed = _formatThousands(fixed);
    if (format.startsWith('%')) fixed = '%$fixed';
    final percentSuffix = format
        .replaceAll(RegExp(r'^%'), '')
        .replaceAll(RegExp(r'[^%]'), '');
    if (!format.startsWith('%') && percentSuffix.isNotEmpty)
      fixed = '$fixed$percentSuffix';
    return fixed;
  }
  if (format.contains(',')) {
    var scaled = value is num ? value.toDouble() : 0.0;
    final dot = format.indexOf('.');
    var scale = 0;
    if (dot < 0) {
      var lastPlaceholder = -1;
      for (var i = 0; i < format.length; i++) {
        if (format[i] == '0' || format[i] == '#') lastPlaceholder = i;
      }
      final suffix = lastPlaceholder < 0
          ? ''
          : format.substring(lastPlaceholder + 1);
      scale = suffix.replaceAll(RegExp(r'[^,]'), '').length;
    } else if (dot >= 0 && dot < format.length - 1) {
      if (format.substring(dot + 1).contains(',')) {
        scale = 0;
      } else {
        final beforeDot = format.substring(0, dot);
        final trailingComma = beforeDot.endsWith(',') ? 1 : 0;
        final commaRuns = beforeDot.split(',').length - 1;
        scale = trailingComma > 0 ? commaRuns : 0;
      }
    }
    if (dot >= 0 && format.substring(dot + 1).contains(',')) scale = 0;
    if (dot >= 0) {
      final beforeDot = format.substring(0, dot);
      var trailingBeforeDot = 0;
      for (var i = beforeDot.length - 1; i >= 0 && beforeDot[i] == ','; i--) {
        trailingBeforeDot++;
      }
      scale = trailingBeforeDot;
    } else {
      var trailingEnd = 0;
      for (var i = format.length - 1; i >= 0 && format[i] == ','; i--) {
        trailingEnd++;
      }
      scale = trailingEnd;
    }
    if (scale > 0) scaled /= dart_math.pow(1000, scale).toDouble();
    final rounded = dot < 0 ? scaled.round() : scaled;
    var fixed = dot < 0
        ? rounded.toStringAsFixed(0)
        : scaled.toStringAsFixed(
            format.substring(dot + 1).replaceAll(RegExp(r'[^0]'), '').length,
          );
    if (format.contains('#,#') ||
        format.contains('#,,#') ||
        format.contains('#,#,,') ||
        format.contains('#,,#,') ||
        format.contains('#') && format.contains(',')) {
      fixed = _formatThousands(fixed);
    }
    return fixed;
  }
  if (lower.startsWith('p')) {
    final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
    final digits = digitsMatch == null ? 2 : int.parse(digitsMatch.group(1)!);
    if (value is num) {
      final fixed = _formatThousands((value * 100).toStringAsFixed(digits));
      return '$fixed %';
    }
  }
  if (lower.startsWith('r')) {
    if (value is int) return value.toString();
    if (value is num) {
      if (value == 0) return value.isNegative ? '-0' : '0';
      final number = value.toDouble();
      final exponent = (dart_math.log(number.abs()) / dart_math.ln10).floor();
      if (exponent < -4 || exponent >= 15) {
        var text = number.abs().toStringAsExponential(16);
        final eIndex = text.toLowerCase().indexOf('e');
        if (eIndex >= 0) {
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
          final negativeExponent = exponentPart.startsWith('-');
          final exponentDigits = exponentPart
              .replaceFirst(RegExp(r'^[+-]'), '')
              .replaceFirst(RegExp(r'^0+'), '')
              .padLeft(2, '0');
          text =
              '$mantissa${format.startsWith('R') ? 'E' : 'e'}${negativeExponent ? '-' : '+'}$exponentDigits';
        }
        return '${number.isNegative ? '-' : ''}$text';
      }
      return float.toString64(number, format);
    }
  }
  if (lower.startsWith('x')) {
    if (value is int) {
      final digitsMatch = RegExp(r'(\d+)').firstMatch(format);
      final width = digitsMatch == null ? 0 : int.parse(digitsMatch.group(1)!);
      var text = value.toRadixString(16);
      if (text.startsWith('-')) text = (value & 0xffffffff).toRadixString(16);
      text = text.padLeft(width, '0');
      return format.startsWith('X') ? text.toUpperCase() : text.toLowerCase();
    }
    throw system.FormatException_$ctor_Z721C83C5(
      'Format specifier was invalid.',
    );
  }
  return value.toString();
}

String toBase64String(List<int> bytes) => base64.encode(bytes);

List<int> fromBase64String(String value) => base64.decode(value);

List<int> fromHexString(String? s) {
  if (s == null) {
    throw system.ArgumentNullException_$ctor_Z721C83C5('s');
  }
  if (s.length % 2 != 0) {
    throw system.FormatException_$ctor_Z721C83C5(
      'The input is not a valid hex string as its length is not a multiple of 2.',
    );
  }
  if (!RegExp(r'^[0-9A-Fa-f]*$').hasMatch(s)) {
    throw system.FormatException_$ctor_Z721C83C5(
      'The input is not a valid hex string as it contains a non-hex character.',
    );
  }
  return List<int>.generate(
    s.length ~/ 2,
    (i) => int.parse(s.substring(2 * i, 2 * i + 2), radix: 16),
    growable: false,
  );
}

class IPrintfFormat {
  final String input;

  IPrintfFormat(this.input);

  dynamic cont(dynamic Function(String) continuation) {
    final count = _printfSpecifierCount(input);
    if (count == 0) return continuation(input);
    return _PrintfCallable(input, const [], continuation);
  }
}

IPrintfFormat printf(String input, [List<int>? singles]) =>
    IPrintfFormat(input);

IPrintfFormat interpolatedPrintf(String input, String text) =>
    IPrintfFormat(input);

String interpolate(String input, List<dynamic> values, [List<int>? singles]) {
  var valueIndex = 0;
  final normalized = input.replaceAll(RegExp(r'%P\(\)'), '');
  return normalized
      .replaceAllMapped(
        RegExp(r'%([0+\- ]*)(\*|\d+)?(?:\.(\d+))?([fFeEgGdiuxXbscAoO])'),
        (match) => _formatPrintfValue(
          values[valueIndex++],
          match.group(3),
          match.group(4),
        ),
      )
      .replaceAll('%%', '%');
}

dynamic toText(dynamic arg) {
  if (arg is IPrintfFormat) {
    final callable = arg.cont((String text) => text);
    if (callable is _PrintfCallable &&
        _printfSpecifierCount(callable.input) == 1) {
      return (dynamic value) => callable.call(value) as String;
    }
    return callable;
  }
  return arg;
}

class _PrintfCallable {
  final String input;
  final List<dynamic> arguments;
  final dynamic Function(String) continuation;

  _PrintfCallable(this.input, this.arguments, this.continuation);

  dynamic call(dynamic arg) {
    final nextArguments = List<dynamic>.from(arguments)..add(arg);
    final count = _printfSpecifierCount(input);
    if (nextArguments.length < count) {
      return _PrintfCallable(input, nextArguments, continuation);
    }

    var argumentIndex = 0;
    final normalized = input.replaceAll(RegExp(r'%P\(\)'), '');
    final formatted = normalized
        .replaceAllMapped(
          RegExp(r'%([0+\- ]*)(\*|\d+)?(?:\.(\d+))?([fFeEgGdiuxXbscAoO])'),
          (match) => _formatPrintfValue(
            nextArguments[argumentIndex++],
            match.group(3),
            match.group(4),
          ),
        )
        .replaceAll('%%', '%');
    return continuation(formatted);
  }
}

int _printfSpecifierCount(String input) {
  return RegExp(r'%([0+\- ]*)(\*|\d+)?(?:\.(\d+))?([fFeEgGdiuxXbscAoO])')
      .allMatches(input)
      .length;
}

String _formatPrintfValue(
  dynamic value,
  String? precisionText,
  String? format,
) {
  final formatName = format ?? '';
  final precision = precisionText == null ? null : int.tryParse(precisionText);

  if (formatName == 'f' || formatName == 'F') {
    final digits = precision ?? 6;
    if (value is decimal.Decimal) {
      return decimal.toString(value, 'F$digits');
    }
    if (value is num) {
      return value.toDouble().toStringAsFixed(digits);
    }
  }

  if (formatName == 'd' || formatName == 'i' || formatName == 'u') {
    return value.toString();
  }

  if (formatName == 'x' || formatName == 'X') {
    if (value is int) {
      final text = value.toRadixString(16);
      return formatName == 'X' ? text.toUpperCase() : text;
    }
  }

  if (formatName == 'o' || formatName == 'O') {
    if (value is num) {
      if (value is int) return value.toString();
      return float.toString64(value.toDouble());
    }
  }

  if (formatName == 's' || formatName == 'A' || formatName == 'a') {
    return value.toString();
  }

  return value.toString();
}
