import 'dart:math' as math;

import 'System.dart' as system;
import 'Types.dart' as types;

typedef Guid = String;

String _normalize(String value) {
  var text = value.trim();
  if (text.startsWith('{0x') || text.startsWith('{0X')) {
    // X format: {0xHHHHHHHH,0xHHHH,0xHHHH,{0xHH,0xHH,0xHH,0xHH,0xHH,0xHH,0xHH,0xHH}}
    final xMatch = RegExp(
      r'^\{0[xX]([0-9A-Fa-f]{8}),0[xX]([0-9A-Fa-f]{4}),0[xX]([0-9A-Fa-f]{4}),\{(?:0[xX][0-9A-Fa-f]{2},){7}0[xX]([0-9A-Fa-f]{2})\}\}$',
    ).firstMatch(text);
    if (xMatch == null) {
      throw system.FormatException_$ctor_Z721C83C5(
        'Guid string was not in the correct format.',
      );
    }
    final values = RegExp(r'0[xX]([0-9A-Fa-f]+)').allMatches(text).map((match) => match.group(1)!).toList();
    return values.join().toLowerCase();
  }
  if (text.startsWith('{') && text.endsWith('}')) {
    text = text.substring(1, text.length - 1);
  } else if (text.startsWith('(') && text.endsWith(')')) {
    text = text.substring(1, text.length - 1);
  }
  if (text.startsWith('{0x') || text.startsWith('{0X')) {
    throw FormatException('X format GUID form is not supported for parsing.');
  }
  text = text.replaceAll('-', '');
  if (!RegExp(r'^([0-9A-Fa-f]{32})$').hasMatch(text)) {
    throw system.FormatException_$ctor_Z721C83C5(
      'Guid string was not in the correct format.',
    );
  }
  return text.toLowerCase();
}

String parse(String? value) {
  if (value == null) {
    throw system.ArgumentNullException_$ctor_Z721C83C5('value');
  }
  final text = _normalize(value);
  return '${text.substring(0, 8)}-${text.substring(8, 12)}-${text.substring(12, 16)}-${text.substring(16, 20)}-${text.substring(20)}';
}

bool tryParse(String? value, types.FSharpRef<String> result) {
  final fallback = '00000000-0000-0000-0000-000000000000';
  result.contents = fallback;
  if (value == null) return false;
  try {
    result.contents = parse(value);
    return true;
  } on FormatException {
    return false;
  } on system.FormatException {
    return false;
  } on system.ArgumentNullException {
    return false;
  }
}

String newGuid() {
  final random = math.Random.secure();
  final bytes = List<int>.generate(16, (_) => random.nextInt(256));
  return arrayToGuid(bytes);
}

List<int> guidToArray(String value) {
  final text = _normalize(value);
  final bytes = List<int>.generate(
    16,
    (i) => int.parse(text.substring(i * 2, i * 2 + 2), radix: 16),
  );
  return [
    bytes[3],
    bytes[2],
    bytes[1],
    bytes[0],
    bytes[5],
    bytes[4],
    bytes[7],
    bytes[6],
    bytes[8],
    bytes[9],
    bytes[10],
    bytes[11],
    bytes[12],
    bytes[13],
    bytes[14],
    bytes[15],
  ];
}

String arrayToGuid(List<int> bytes) {
  if (bytes.length != 16) {
    throw system.ArgumentException_$ctor_Z384F8060(
      'Byte array must contain 16 bytes.',
      'bytes',
    );
  }
  final ordered = [
    bytes[3],
    bytes[2],
    bytes[1],
    bytes[0],
    bytes[5],
    bytes[4],
    bytes[7],
    bytes[6],
    bytes[8],
    bytes[9],
    bytes[10],
    bytes[11],
    bytes[12],
    bytes[13],
    bytes[14],
    bytes[15],
  ];
  final text = ordered
      .map((b) => b.toUnsigned(8).toRadixString(16).padLeft(2, '0'))
      .join();
  return parse(text);
}

String toString(String value, [String? format]) {
  final text = _normalize(value).toLowerCase();
  switch (format?.toUpperCase()) {
    case null:
    case '':
    case 'D':
      return '${text.substring(0, 8)}-${text.substring(8, 12)}-${text.substring(12, 16)}-${text.substring(16, 20)}-${text.substring(20)}';
    case 'N':
      return text;
    case 'B':
      return '{${text.substring(0, 8)}-${text.substring(8, 12)}-${text.substring(12, 16)}-${text.substring(16, 20)}-${text.substring(20)}}';
    case 'P':
      return '(${text.substring(0, 8)}-${text.substring(8, 12)}-${text.substring(12, 16)}-${text.substring(16, 20)}-${text.substring(20)})';
    case 'X':
      final data4 = List<String>.generate(
        8,
        (index) => '0x${text.substring(16 + index * 2, 18 + index * 2)}',
      ).join(',');
      return '{0x${text.substring(0, 8)},0x${text.substring(8, 12)},0x${text.substring(12, 16)},{$data4}}';
    default:
      throw system.FormatException_$ctor_Z721C83C5(
        'Format string was invalid.',
      );
  }
}
