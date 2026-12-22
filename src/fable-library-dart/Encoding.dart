import 'dart:convert';

import 'Types.dart' as types;

class Encoding {
  final bool unicode;
  final bool utf32;
  const Encoding._(this.unicode, [this.utf32 = false]);

  static const unicodeEncoding = Encoding._(true);
  static const utf8Encoding = Encoding._(false);
  static const utf32Encoding = Encoding._(false, true);

  List<int> getBytes(dynamic value, [int? startIndex, int? length]) {
    if (value is String) {
      var chars = value.codeUnits;
      if (startIndex != null && length != null) {
        chars = chars.sublist(startIndex, startIndex + length);
      }
      if (utf32) return _encodeUtf32(chars);
      if (unicode) return _encodeUtf16(chars);
      return _encodeUtf8(chars);
    }

    if (value is Iterable<int>) {
      final chars = value.toList(growable: false);
      final offset = startIndex ?? 0;
      final count = length ?? (chars.length - offset);
      final sub = chars.sublist(offset, offset + count);
      if (utf32) return _encodeUtf32(sub);
      if (unicode) return _encodeUtf16(sub);
      return _encodeUtf8(sub);
    }

    throw ArgumentError.value(value, 'value');
  }

  String getString(List<int> bytes, [int? startIndex, int? length]) {
    final offset = startIndex ?? 0;
    final count = length ?? (bytes.length - offset);
    final sub = bytes.sublist(offset, offset + count);
    if (utf32) return _decodeUtf32(sub);
    if (unicode) {
      final codeUnits = <int>[];
      for (var i = 0; i + 1 < sub.length; i += 2) {
        codeUnits.add(sub[i] | (sub[i + 1] << 8));
      }
      if (sub.length.isOdd) codeUnits.add(0xFFFD);
      return String.fromCharCodes(codeUnits);
    }
    return utf8.decode(sub, allowMalformed: true);
  }
}

List<int> _encodeUtf16(List<int> codeUnits) {
  final bytes = <int>[];
  for (final codeUnit in codeUnits) {
    bytes.add(codeUnit & 0xff);
    bytes.add((codeUnit >> 8) & 0xff);
  }
  return bytes;
}

// .NET's default fallback replaces unmappable characters with U+FFFD.
List<int> _encodeUtf8(List<int> codeUnits) {
  final bytes = <int>[];
  var i = 0;
  while (i < codeUnits.length) {
    final unit = codeUnits[i];
    if (unit >= 0xD800 && unit <= 0xDBFF && i + 1 < codeUnits.length) {
      final next = codeUnits[i + 1];
      if (next >= 0xDC00 && next <= 0xDFFF) {
        final rune = 0x10000 + ((unit - 0xD800) << 10) + (next - 0xDC00);
        _writeUtf8(bytes, rune);
        i += 2;
        continue;
      }
    }
    if (unit >= 0xD800 && unit <= 0xDFFF) {
      _writeUtf8(bytes, 0xFFFD);
    } else {
      _writeUtf8(bytes, unit);
    }
    i++;
  }
  return bytes;
}

void _writeUtf8(List<int> bytes, int rune) {
  if (rune < 0x80) {
    bytes.add(rune);
  } else if (rune < 0x800) {
    bytes.add(0xC0 | (rune >> 6));
    bytes.add(0x80 | (rune & 0x3F));
  } else if (rune < 0x10000) {
    bytes.add(0xE0 | (rune >> 12));
    bytes.add(0x80 | ((rune >> 6) & 0x3F));
    bytes.add(0x80 | (rune & 0x3F));
  } else {
    bytes.add(0xF0 | (rune >> 18));
    bytes.add(0x80 | ((rune >> 12) & 0x3F));
    bytes.add(0x80 | ((rune >> 6) & 0x3F));
    bytes.add(0x80 | (rune & 0x3F));
  }
}

List<int> _encodeUtf32(List<int> codeUnits) {
  final bytes = <int>[];
  var i = 0;
  while (i < codeUnits.length) {
    final unit = codeUnits[i];
    int rune;
    if (unit >= 0xD800 && unit <= 0xDBFF && i + 1 < codeUnits.length) {
      final next = codeUnits[i + 1];
      if (next >= 0xDC00 && next <= 0xDFFF) {
        rune = 0x10000 + ((unit - 0xD800) << 10) + (next - 0xDC00);
        i += 2;
      } else {
        rune = 0xFFFD;
        i++;
      }
    } else if (unit >= 0xD800 && unit <= 0xDFFF) {
      rune = 0xFFFD;
      i++;
    } else {
      rune = unit;
      i++;
    }
    bytes.add(rune & 0xff);
    bytes.add((rune >> 8) & 0xff);
    bytes.add((rune >> 16) & 0xff);
    bytes.add((rune >> 24) & 0xff);
  }
  return bytes;
}

String _decodeUtf32(List<int> bytes) {
  final codeUnits = <int>[];
  var i = 0;
  while (i + 3 < bytes.length) {
    final rune =
        bytes[i] | (bytes[i + 1] << 8) | (bytes[i + 2] << 16) | (bytes[i + 3] << 24);
    if (rune > 0x10FFFF || (rune >= 0xD800 && rune <= 0xDFFF)) {
      codeUnits.add(0xFFFD);
    } else if (rune >= 0x10000) {
      final v = rune - 0x10000;
      codeUnits.add(0xD800 + (v >> 10));
      codeUnits.add(0xDC00 + (v & 0x3FF));
    } else {
      codeUnits.add(rune);
    }
    i += 4;
  }
  if (i < bytes.length) codeUnits.add(0xFFFD);
  return String.fromCharCodes(codeUnits);
}

Encoding get_Unicode() => Encoding.unicodeEncoding;
Encoding get_UTF8() => Encoding.utf8Encoding;
Encoding get_UTF32() => Encoding.utf32Encoding;
