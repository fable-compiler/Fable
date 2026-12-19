import 'dart:convert';

import 'Types.dart' as types;

class Encoding {
  final bool unicode;
  const Encoding._(this.unicode);

  static const unicodeEncoding = Encoding._(true);
  static const utf8Encoding = Encoding._(false);

  List<int> getBytes(dynamic value, [int? startIndex, int? length]) {
    if (value is String) {
      var chars = value.codeUnits;
      if (startIndex != null && length != null) {
        chars = chars.sublist(startIndex, startIndex + length);
      }
      if (unicode) {
        final bytes = <int>[];
        for (final codeUnit in chars) {
          bytes.add(codeUnit & 0xff);
          bytes.add((codeUnit >> 8) & 0xff);
        }
        return bytes;
      }
      return utf8.encode(String.fromCharCodes(chars));
    }

    if (value is Iterable<int>) {
      final chars = value.toList(growable: false);
      final offset = startIndex ?? 0;
      final count = length ?? (chars.length - offset);
      final sub = chars.sublist(offset, offset + count);
      if (unicode) {
        final bytes = <int>[];
        for (final codeUnit in sub) {
          bytes.add(codeUnit & 0xff);
          bytes.add((codeUnit >> 8) & 0xff);
        }
        return bytes;
      }
      return utf8.encode(String.fromCharCodes(sub));
    }

    throw ArgumentError.value(value, 'value');
  }

  String getString(List<int> bytes, [int? startIndex, int? length]) {
    final offset = startIndex ?? 0;
    final count = length ?? (bytes.length - offset);
    final sub = bytes.sublist(offset, offset + count);
    if (unicode) {
      final codeUnits = <int>[];
      for (var i = 0; i + 1 < sub.length; i += 2) {
        codeUnits.add(sub[i] | (sub[i + 1] << 8));
      }
      return String.fromCharCodes(codeUnits);
    }
    return utf8.decode(sub, allowMalformed: true);
  }
}

Encoding get_Unicode() => Encoding.unicodeEncoding;
Encoding get_UTF8() => Encoding.utf8Encoding;
