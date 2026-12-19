import 'System.dart' as system;
import 'Types.dart' as types;

bool parse(String value) {
  final normalized = value.trim().toLowerCase();
  if (normalized == 'true') return true;
  if (normalized == 'false') return false;
  throw system.FormatException_$ctor_Z721C83C5('Invalid boolean value.');
}

bool tryParse(String? value, types.FSharpRef<bool> result) {
  result.contents = false;
  if (value == null) return false;
  final normalized = value.trim().toLowerCase();
  if (normalized == 'true') {
    result.contents = true;
    return true;
  }
  if (normalized == 'false') return true;
  return false;
}
