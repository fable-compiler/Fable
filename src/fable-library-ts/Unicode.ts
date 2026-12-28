export const UnicodeCategory = {
  UppercaseLetter: 0,
  LowercaseLetter: 1,
  TitlecaseLetter: 2,
  ModifierLetter: 3,
  OtherLetter: 4,
  NonSpacingMark: 5,
  SpacingCombiningMark: 6,
  EnclosingMark: 7,
  DecimalDigitNumber: 8,
  LetterNumber: 9,
  OtherNumber: 10,
  SpaceSeparator: 11,
  LineSeparator: 12,
  ParagraphSeparator: 13,
  Control: 14,
  Format: 15,
  Surrogate: 16,
  PrivateUse: 17,
  ConnectorPunctuation: 18,
  DashPunctuation: 19,
  OpenPunctuation: 20,
  ClosePunctuation: 21,
  InitialQuotePunctuation: 22,
  FinalQuotePunctuation: 23,
  OtherPunctuation: 24,
  MathSymbol: 25,
  CurrencySymbol: 26,
  ModifierSymbol: 27,
  OtherSymbol: 28,
  OtherNotAssigned: 29,
} as const;

export type UnicodeCategory = (typeof UnicodeCategory)[keyof typeof UnicodeCategory];

const CATEGORY_BITS = 8;
const RANGE_CATEGORY_MASK = (1 << CATEGORY_BITS) - 1; // 0xFF

// Packed byte layout for Latin-1 and BMP tables:
// - 0x80 bit: whitespace
// - 0x40 bit: uppercase letter
// - 0x20 bit: lowercase letter
// - bottom 5 bits: UnicodeCategory (0..29)
const CATEGORY_MASK = 0x1f;
const FLAG_WHITESPACE = 0x80;
const FLAG_UPPERCASE = 0x40;
const FLAG_LOWERCASE = 0x20;

// Precomputed Latin-1 (0x00..0xFF) categories and flags, so ASCII and
// Latin-1 fast paths never trigger full Unicode table construction.
const latin1Categories = new Uint8Array([
  // 0     1     2     3     4     5     6     7     8     9     A     B     C     D     E     F
  0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x8e, 0x8e, 0x8e, 0x8e, 0x8e, 0x0e, 0x0e, // U+0000..U+000F
  0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, // U+0010..U+001F
  0x8b, 0x18, 0x18, 0x18, 0x1a, 0x18, 0x18, 0x18, 0x14, 0x15, 0x18, 0x19, 0x18, 0x13, 0x18, 0x18, // U+0020..U+002F
  0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x08, 0x18, 0x18, 0x19, 0x19, 0x19, 0x18, // U+0030..U+003F
  0x18, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, // U+0040..U+004F
  0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x14, 0x18, 0x15, 0x1b, 0x12, // U+0050..U+005F
  0x1b, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, // U+0060..U+006F
  0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x14, 0x19, 0x15, 0x19, 0x0e, // U+0070..U+007F
  0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x8e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, // U+0080..U+008F
  0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, 0x0e, // U+0090..U+009F
  0x8b, 0x18, 0x1a, 0x1a, 0x1a, 0x1a, 0x1c, 0x18, 0x1b, 0x1c, 0x04, 0x16, 0x19, 0x0f, 0x1c, 0x1b, // U+00A0..U+00AF
  0x1c, 0x19, 0x0a, 0x0a, 0x1b, 0x21, 0x18, 0x18, 0x1b, 0x0a, 0x04, 0x17, 0x0a, 0x0a, 0x0a, 0x18, // U+00B0..U+00BF
  0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, // U+00C0..U+00CF
  0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x19, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x21, // U+00D0..U+00DF
  0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, // U+00E0..U+00EF
  0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x19, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, 0x21, // U+00F0..U+00FF
]);

let bmpIndex: Uint16Array | undefined;   // 256-entry block index for U+0000..U+FFFF
let bmpData: Uint8Array | undefined;     // Deduplicated 256-byte BMP blocks (~32 KB)
let astralRanges: Uint32Array | undefined; // Sorted range table for U+10000+ (~4 KB)

// Build non-Latin-1 lookup tables lazily on first non-Latin-1 lookup.
function buildTables(): void {
  // Ordered by descending frequency across U+0100..U+10FFFF
  const CATEGORY_GROUPS: ReadonlyArray<readonly [string, number]> = [
    ["Cn", UnicodeCategory.OtherNotAssigned],
    ["Lo", UnicodeCategory.OtherLetter],
    ["Ll", UnicodeCategory.LowercaseLetter | FLAG_LOWERCASE],
    ["Lu", UnicodeCategory.UppercaseLetter | FLAG_UPPERCASE],
    ["Mn", UnicodeCategory.NonSpacingMark],
    ["Po", UnicodeCategory.OtherPunctuation],
    ["So", UnicodeCategory.OtherSymbol],
    ["Nd", UnicodeCategory.DecimalDigitNumber],
    ["Mc", UnicodeCategory.SpacingCombiningMark],
    ["No", UnicodeCategory.OtherNumber],
    ["Sm", UnicodeCategory.MathSymbol],
    ["Lm", UnicodeCategory.ModifierLetter],
    ["Sk", UnicodeCategory.ModifierSymbol],
    ["Ps", UnicodeCategory.OpenPunctuation],
    ["Pe", UnicodeCategory.ClosePunctuation],
    ["Cf", UnicodeCategory.Format],
    ["Sc", UnicodeCategory.CurrencySymbol],
    ["Pd", UnicodeCategory.DashPunctuation],
    ["Nl", UnicodeCategory.LetterNumber],
    ["Lt", UnicodeCategory.TitlecaseLetter],
    ["Pi", UnicodeCategory.InitialQuotePunctuation],
    ["Pf", UnicodeCategory.FinalQuotePunctuation],
    ["Pc", UnicodeCategory.ConnectorPunctuation],
    ["Me", UnicodeCategory.EnclosingMark],
    ["Co", UnicodeCategory.PrivateUse],
    ["Cc", UnicodeCategory.Control],
    ["Zs", UnicodeCategory.SpaceSeparator | FLAG_WHITESPACE],
    ["Zl", UnicodeCategory.LineSeparator | FLAG_WHITESPACE],
    ["Zp", UnicodeCategory.ParagraphSeparator | FLAG_WHITESPACE],
    ["Cs", UnicodeCategory.Surrogate],
  ];

  // Index 0 is unused; indices 1..30 map directly to the 30 indexed capture groups
  const GROUP_IDX_TO_PACKED = new Uint8Array(CATEGORY_GROUPS.length + 1);
  const patternParts = new Array<string>(CATEGORY_GROUPS.length);

  for (let i = 0; i < CATEGORY_GROUPS.length; i++) {
    const [code, packed] = CATEGORY_GROUPS[i];
    GROUP_IDX_TO_PACKED[i + 1] = packed;
    patternParts[i] = `(\\p{${code}}+)`;
  }

  const combinedRegex = new RegExp(patternParts.join("|"), "uy");

  const MAX_CODE_POINT = 0x10ffff;
  const CHUNK_SIZE = 4096;
  // 8192 code units fits astral surrogate pairs for a full 4096-cp chunk in one apply() call
  const codeUnitBuf = new Uint16Array(CHUNK_SIZE * 2);

  // Pre-fill with OtherNotAssigned (29) so unassigned runs require zero writes
  const flatBmp = new Uint8Array(0x10000);
  flatBmp.fill(UnicodeCategory.OtherNotAssigned);
  flatBmp.set(latin1Categories);

  // Dynamically grows if Unicode versions exceed initial capacity
  let astralBuf = new Uint32Array(2048);
  let astralCount = 0;
  let currentAstralCat = -1;

  const pushAstralRange = (cp: number, category: UnicodeCategory): void => {
    if (category !== currentAstralCat) {
      if (astralCount === astralBuf.length) {
        const grown = new Uint32Array(astralBuf.length * 2);
        grown.set(astralBuf);
        astralBuf = grown;
      }
      astralBuf[astralCount++] = ((cp << CATEGORY_BITS) | category) >>> 0;
      currentAstralCat = category;
    }
  };

  let cp = 0x100;
  while (cp <= MAX_CODE_POINT) {
    // Fast-fill UTF-16 surrogates (U+D800..U+DFFF), which /u regexes do not match as \p{Cs}
    if (cp === 0xd800) {
      flatBmp.fill(UnicodeCategory.Surrogate, 0xd800, 0xe000);
      cp = 0xe000;
      continue;
    }

    const isBmp = cp < 0x10000;
    const stopBoundary = cp < 0xd800 ? 0xd800 : isBmp ? 0x10000 : MAX_CODE_POINT + 1;
    const chunkEnd = Math.min(cp + CHUNK_SIZE, stopBoundary);
    const len = chunkEnd - cp;

    let chunkStr: string;
    if (isBmp) {
      for (let i = 0; i < len; i++) {
        codeUnitBuf[i] = cp + i;
      }
      chunkStr = String.fromCharCode.apply(null, codeUnitBuf.subarray(0, len) as unknown as number[]);
    } else {
      for (let i = 0; i < len; i++) {
        const offset = cp + i - 0x10000;
        codeUnitBuf[i * 2] = 0xd800 + (offset >> 10);
        codeUnitBuf[i * 2 + 1] = 0xdc00 + (offset & 0x3ff);
      }
      chunkStr = String.fromCharCode.apply(null, codeUnitBuf.subarray(0, len * 2) as unknown as number[]);
    }

    let strIdx = 0;
    let chunkCp = cp;
    const strLen = chunkStr.length;

    while (strIdx < strLen) {
      combinedRegex.lastIndex = strIdx;
      const match = combinedRegex.exec(chunkStr)!;
      let packed = 0;
      for (let g = 1; g <= CATEGORY_GROUPS.length; g++) {
        if (match[g] !== undefined) {
          packed = GROUP_IDX_TO_PACKED[g];
          break;
        }
      }

      const nextIdx = combinedRegex.lastIndex;
      const matchedChars = nextIdx - strIdx;
      const cat = (packed & CATEGORY_MASK) as UnicodeCategory;
      const cpCount = isBmp ? matchedChars : matchedChars >> 1;

      if (isBmp) {
        if (cat !== UnicodeCategory.OtherNotAssigned) {
          flatBmp.fill(packed, chunkCp, chunkCp + cpCount);
        }
      } else {
        pushAstralRange(chunkCp, cat);
      }

      strIdx = nextIdx;
      chunkCp += cpCount;
    }

    cp = chunkEnd;
  }

  // Deduplicate 256-byte BMP blocks into a 2-stage O(1) lookup table (64 KB -> ~32 KB)
  const index = new Uint16Array(256);
  const blockMap = new Map<string, number>();
  const uniqueBlocks: Uint8Array[] = [];

  for (let block = 0; block < 256; block++) {
    const slice = flatBmp.subarray(block << 8, (block + 1) << 8);
    const key = String.fromCharCode.apply(null, slice as unknown as number[]);
    let blockId = blockMap.get(key);
    if (blockId === undefined) {
      blockId = uniqueBlocks.length;
      blockMap.set(key, blockId);
      uniqueBlocks.push(slice);
    }
    index[block] = blockId;
  }

  const packedData = new Uint8Array(uniqueBlocks.length * 256);
  for (let i = 0; i < uniqueBlocks.length; i++) {
    packedData.set(uniqueBlocks[i], i << 8);
  }

  bmpIndex = index;
  bmpData = packedData;
  astralRanges = astralBuf.slice(0, astralCount);
}

function getBmpPacked(cp: number): number {
  if (bmpIndex === undefined) {
    buildTables();
  }
  return bmpData![(bmpIndex![cp >> 8] << 8) | (cp & 0xff)];
}

function getAstralCategoryUnchecked(cp: number): UnicodeCategory {
  if (bmpIndex === undefined) {
    buildTables();
  }

  const ranges = astralRanges!;
  const target = (cp << CATEGORY_BITS) | RANGE_CATEGORY_MASK;
  let low = 0;
  let high = ranges.length - 1;

  while (low <= high) {
    const mid = (low + high) >>> 1;
    if (ranges[mid] <= target) {
      low = mid + 1;
    } else {
      high = mid - 1;
    }
  }

  return (ranges[high] & RANGE_CATEGORY_MASK) as UnicodeCategory;
}

export function getCodePointCategory(cp: number): UnicodeCategory {
  const u = cp >>> 0;
  if (u !== cp) return UnicodeCategory.OtherNotAssigned;
  if (u < 256) return (latin1Categories[u] & CATEGORY_MASK) as UnicodeCategory;
  if (u < 0x10000) return (getBmpPacked(u) & CATEGORY_MASK) as UnicodeCategory;
  if (u > 0x10ffff) return UnicodeCategory.OtherNotAssigned;
  return getAstralCategoryUnchecked(u);
}

export function isUppercaseCodePoint(cp: number): boolean {
  const u = cp >>> 0;
  if (u !== cp) return false;
  if (u < 256) return (latin1Categories[u] & FLAG_UPPERCASE) !== 0;
  if (u < 0x10000) return (getBmpPacked(u) & FLAG_UPPERCASE) !== 0;
  if (u > 0x10ffff) return false;
  const cat = getAstralCategoryUnchecked(u);
  return cat === UnicodeCategory.UppercaseLetter;
}

export function isLowercaseCodePoint(cp: number): boolean {
  const u = cp >>> 0;
  if (u !== cp) return false;
  if (u < 256) return (latin1Categories[u] & FLAG_LOWERCASE) !== 0;
  if (u < 0x10000) return (getBmpPacked(u) & FLAG_LOWERCASE) !== 0;
  if (u > 0x10ffff) return false;
  const cat = getAstralCategoryUnchecked(u);
  return cat === UnicodeCategory.LowercaseLetter;
}

export function isWhitespaceCodePoint(cp: number): boolean {
  const u = cp >>> 0;
  if (u !== cp) return false;
  if (u < 256) return (latin1Categories[u] & FLAG_WHITESPACE) !== 0;
  if (u < 0x10000) return (getBmpPacked(u) & FLAG_WHITESPACE) !== 0;
  if (u > 0x10ffff) return false;
  const cat = getAstralCategoryUnchecked(u);
  return (
    cat === UnicodeCategory.SpaceSeparator ||
    cat === UnicodeCategory.LineSeparator ||
    cat === UnicodeCategory.ParagraphSeparator
  );
}
