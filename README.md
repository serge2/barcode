# barcode

Barcode image generator for Erlang/OTP. Each symbology has an encoder module and a decorator module: the encoder turns text into a module bitmap, the decorator paints it at the size and colors you need, and `png` writes the result to a file. Check digits, error correction and code-set selection are computed automatically.

## Supported codes

| Code | Encoder | Decorator | Input |
|---|---|---|---|
| QR Code | `qrcode` | `qr_decor` | any binary or list of typed segments; 40 versions |
| Micro QR Code | `micro_qr` | `micro_qr_decor` | any non-empty binary; versions M1..M4, one mode per symbol |
| PDF417 / Macro PDF417 | `pdf417` | `pdf417_decor` | any binary or list of typed segments; up to 925 data codewords per symbol |
| Code 128 | `code128` | `code128_decor` | any non-empty binary, ISO/IEC 8859-1 bytes `0..255`; plain, GS1 or AIM |
| EAN-13 | `ean_13` | `ean_13_decor` | 12 digits; check digit added |
| EAN-8 | `ean_8` | `ean_8_decor` | 7 digits; check digit added |
| UPC-A | `upc_a` | `upc_a_decor` | 11 digits; check digit added |
| UPC-E | `upc_e` | `upc_e_decor` | 12 digits (GTIN-12) with a valid check digit; compressed form |
| EAN-2 / EAN-5 | `ean_2`, `ean_5` | `ean_2_decor`, `ean_5_decor` | 2 / 5 digits; add-on for EAN/UPC |
| Standard 2 of 5 | `std_2_of_5` | `std_2_of_5_decor` | digits, any length ≥ 1 |
| Standard 2 of 5 + check digit | `std_2_of_5_crc` | `std_2_of_5_crc_decor` | digits; check digit added |
| Interleaved 2 of 5 | `interl_2_of_5` | `interl_2_of_5_decor` | digits; odd length padded with a leading `0` |
| Interleaved 2 of 5 + check digit | `interl_2_of_5_crc` | `interl_2_of_5_crc_decor` | digits; check digit added |
| ITF-14 | `itf_14` | `itf_14_decor` | 14 digits with a valid check digit; the decorator closes the bearer frame |

## How to use

Add the dependency to `rebar.config`:

```erlang
{deps, [{barcode, {git, "https://github.com/serge2/barcode.git", {branch, "redesign-api"}}}]}.
```

The usual call is three steps:

```erlang
1> Symbol = code128:encode(<<"Order 12345">>).
#{width => 165,height => 1,bitmap => <<0,52,...>>,
  info => #{text => <<"Order 12345">>,symbology_identifier => "]C0"}}
2> {W, H, RGB} = code128_decor:paint(Symbol, #{scale => 4, hri => true}).
{660,181,<<...>>}
3> png:save_rgb("code128.png", W, H, RGB).
ok
```

- `encode/1` uses all defaults; `encode/2` takes an options map. `qrcode` and `pdf417` return a **list** of symbols (one per symbol of a set); all other encoders return one symbol.
- A symbol is a map `#{width, height, bitmap, info}`: dimensions in modules, `bitmap` is a bitstring with `1` = dark module, `info` is a map of what the encoder settled on. Decorators read `info` (for example `text` for human-readable text); they never change the module pattern. A symbol without these four keys is refused with `{invalid_symbol, ...}`.
- `Decorator:paint(Symbol, Options)` returns `{PixelWidth, PixelHeight, Samples}` — 3 RGB bytes per pixel, rows in order. Write it with `png:save_rgb/4`, or get the PNG binary with `png:rgb_to_png/3`. To write the raw module bitmap as a 1-bit PNG, use `png:save/6` (`png:save("qr.png", W, H, B, grayscale, 1)`).
- Unknown or out-of-range option keys and values **raise errors** instead of falling back to defaults; see [Errors](#errors).

## Codes

### QRCode

Encoder `qrcode`, decorator `qr_decor`. `info` contains `version`, `ecc_level`, `mask`, `size` (with quiet zone), `modules` (without), `quiet_zone`, `ecc_spec`, and `recovery` — the number of modules the error correction can restore, i.e. the budget for a logo.

#### Encoder Options

| Option | Values | Default | Notes |
|---|---|---|---|
| `ecc_level` | `l` (~7%), `m` (~15%), `q` (~25%), `h` (~30%) | `h` | Smallest version that fits the chosen level |
| `version` | `1..40` | smallest that fits | Never enlarged silently; explicit size + level must fit |
| `quiet_zone` | `0..` modules | `4` | Standard minimum is 4 |
| `structured` | `true`, `false` | `false` | Splits a long message into a set; requires `version` |
| `format` | `none`, `gs1`, `{aim, Indicator}` | `none` | `Indicator` is `0..99` or an ASCII letter code (`$A`); GS1/AIM input uses GS (`29`) between fields |
| `eci` | `0..16777215` | `3` (ISO/IEC 8859-1) | Use `26` for UTF-8; bytes must already be in that encoding |

Message input is either a binary (one `auto` segment) or a list of requests: `{numeric, Bin}`, `{alphanumeric, Bin}`, `{byte, Bin}`, `{byte, Eci, Bin}` (per-segment ECI), `{auto, Bin}` (coder chooses and switches modes). With `format => gs1` or `{aim, Ind}`, a binary is split on GS into fields; empty fields are refused. The coder writes the FNC1 format marker and folds separators into the data, but does not validate your GS1/AIM field table. With `structured => true` a single-symbol set still carries the structured-append header (20 bits). Print **every** symbol of a set: each part names the total in its header, and a reader that has fewer parts than that keeps waiting for the rest. Kanji mode is not implemented; Micro QR has its own encoder, `micro_qr`.

#### Decorator Options

| Option | Values | Default | Notes |
|---|---|---|---|
| `scale` | `1..64` px/module | `8` | |
| `shape` | `square`, `circle`, `rounded`, `squircle` | `square` | `rounded` joins dark modules into tracks with rounded ends and bends |
| `gap` | `0..0.5` of a module | `0.0` | Ignored by `rounded` tracks |
| `eye` | `square`, `rounded`, `circle` | `square` | Finder patterns drawn as single figures; independent of `shape`/`gap` |
| `antialias` | `true`, `false` | `true` | |
| `background` | `{R, G, B}` | `{255,255,255}` | |
| `foreground` | `{R, G, B}` | `{0,0,0}` | |
| `logo_modules` | `Side` or `{W, H}`, in modules | `undefined` | Centered, grid-aligned empty box; must fit `recovery`. The decorator does not draw the logo — composite your image afterwards at `Side * scale` px |

#### Examples

```erlang
%% Rounded tracks, rounded eyes, 8 px per module
1> [S] = qrcode:encode(<<"https://example.com">>, #{ecc_level => h}).
2> {W, H, RGB} = qr_decor:paint(S, #{shape => rounded, eye => rounded}).
3> png:save_rgb("qr.png", W, H, RGB).
ok

%% GS1 message: fields separated by GS (29)
4> qrcode:encode(<<"0104012345600003", 29, "21XY7">>, #{format => gs1}).

%% AIM application specification with indicator 37
5> qrcode:encode(<<"AB12", 29, "CD34">>, #{format => {aim, 37}}).

%% Mixed modes and UTF-8
6> qrcode:encode([{numeric, <<"4006381333931">>},
                  {alphanumeric, <<"ABC-123">>},
                  {byte, 26, <<"Привет"/utf8>>}], #{ecc_level => m}).

%% Structured append (400 bytes -> 6 symbols of version 4 at level h)
7> Symbols = qrcode:encode(LongText, #{structured => true, version => 4}).

%% Leave a centered logo area (modules, not pixels)
8> qr_decor:paint(S, #{shape => squircle, eye => rounded, logo_modules => 9}).
```

Module shapes (`scale => 16`):

| `square` | `circle` | `rounded` (tracks) | `squircle` |
|---|---|---|---|
| ![square](docs/decor_square_big.png) | ![circle](docs/decor_circle_big.png) | ![rounded](docs/decor_rounded_big.png) | ![squircle](docs/decor_squircle_big.png) |

Finder eyes, gap, colors and logo hole:

| `eye => square` | `eye => rounded` | `eye => circle` |
|---|---|---|
| ![eye square](docs/decor_eye_square.png) | ![eye rounded](docs/decor_eye_rounded.png) | ![eye circle](docs/decor_eye_circle.png) |

| `gap => 0.15` | custom colors | logo hole (`logo_modules => 9`) |
|---|---|---|
| ![gap](docs/decor_gap.png) | ![colors](docs/qr_decor_colors.png) | ![logo](docs/qr_decor_logo.png) |

Real message/ECC cases (module bitmaps, upscaled for visibility):

| same text at `ecc_level => l` | same text at `ecc_level => h` | GS1 payload |
|---|---|---|
| ![L](docs/preview_qr_level_l.png) | ![H](docs/preview_qr_level_h.png) | ![GS1](docs/preview_qr_gs1.png) |

| structured append, part 1/3 of a 200-byte message | part 2/3 | part 3/3 |
|---|---|---|
| ![set1](docs/preview_qr_set_1.png) | ![set2](docs/preview_qr_set_2.png) | ![set3](docs/preview_qr_set_3.png) |

### Micro QR Code

Encoder `micro_qr`, decorator `micro_qr_decor`. The small brother of a QR Code symbol: one finder pattern in the upper left corner, timing patterns along the top row and the left column, a single copy of the format information, and a quiet zone of two modules. `info` contains `version` (`m1..m4`), `ecc_level` (`none`, `l`, `m`, `q`), `mask` (`0..3`), `size` (with quiet zone), `modules` (without), `quiet_zone`, and `recovery` — the number of modules the error correction can restore.

#### Encoder Options

| Option | Values | Default | Notes |
|---|---|---|---|
| `version` | `m1`, `m2`, `m3`, `m4` | smallest that fits | A text that does not fit the pinned version raises `{too_much_data, Version, Level}` |
| `ecc_level` | `auto`, `l`, `m`, `q` | `auto` | `auto` takes the strongest level the chosen version offers; M1 has none (`none`), only M4 reaches `q` |
| `quiet_zone` | `2..` modules | `2` | The symbology gives two, half of a QR Code symbol |

The mode is picked from the text — the narrowest one that covers all of its characters — and one mode serves the whole symbol. Version M1 is numeric only, M2 adds alphanumeric, M3 and M4 add the byte mode; Kanji is not implemented.

The stream follows 7.4.9 and 7.4.10 to the letter: the terminator is left out when the room left is shorter than it, and a room left of a whole codeword then takes the pad pattern `11101100`. Note that some readers — ZXing among them — stop reading data only when they see zeros, so they refuse a symbol where the terminator is missing and a pad word stands in its place (M4-Q with eight bytes of text is such a case). The symbol is the one the standard asks for; the readers are the ones that give.

#### Decorator Options

The decoration is the one of `qr_decor` (`scale`, `shape`, `gap`, `eye`, `antialias`, `background`, `foreground`); the painter finds the eyes at the corners of the symbol, so the single finder pattern of a Micro QR symbol is the only one it decorates.

| Option | Values | Default | Notes |
|---|---|---|---|
| `gap` | `0..0.2` of a module | `0.0` | Wider raises `{invalid_option, gap, Value}`; ignored by `shape => rounded` tracks |
| `eye` | `square`, `rounded` | `square` | `circle` raises `{invalid_option, eye, circle}` |
| `logo_modules` | any | — | Refused: `{invalid_option, logo_modules, Modules}` |

A reader finds the finder pattern by the ratio of the dark and light runs along the line it scans, and a round eye cuts the outer rows of that pattern short — the top row loses a module and a half on each hand, and that row is where the timing pattern begins. `eye => rounded` takes less than a module off those rows and is read without trouble.

A gap between the modules is read up to a fifth of a module, and the readers we tried already took that size with a second attempt; a quarter of a module and more was not read at all, whether the modules were squares, discs, tracks or squircles.

A place left for a logo is refused whatever the level: a symbol of 11 to 17 modules surrounded by two modules of nothing has no margin left for a hole in the middle, and a box of three modules by three in an M3 symbol — well inside what its recovery coding promises to bring back — was not read by either of the readers we tried.

#### Examples

```erlang
1> S = micro_qr:encode(<<"01234567">>).
#{width => 17,height => 17,bitmap => <<0,0,0,0,15,234,...>,
  info => #{version => m2,ecc_level => m,mask => 1,size => 17,
            modules => 13,quiet_zone => 2,recovery => 24}}

2> {Width, Height, Samples} = micro_qr_decor:paint(S, #{scale => 8, shape => rounded}).
3> file:write_file("micro_qr.png", png:rgb_to_png(Width, Height, Samples)).
```

| plain | `shape => rounded`, `gap => 0.15` | `eye => rounded` |
|---|---|---|
| ![plain](docs/micro_qr_plain.png) | ![rounded](docs/micro_qr_rounded.png) | ![eye](docs/micro_qr_eye.png) |

### PDF417

Encoder `pdf417`, decorator `pdf417_decor`. Returns a list of one or more symbols. `info` contains `rows`, `columns`, `ecc_level`, `row_height`, `quiet_zone`, `data`, `ecc`, and `recovery` (codewords the error correction can restore).

#### Encoder Options

| Option | Values | Default | Notes |
|---|---|---|---|
| `ecc_level` | `0..8` | automatic | Explicit level is always kept; otherwise from annex E.1 or strongest fit |
| `rows` | `3..90` | smallest that fits | |
| `columns` | `1..30` | smallest that fits | |
| `row_height` | `3..100` modules | `5` | Image geometry only; standard minimum is 3 |
| `quiet_zone` | `2..100` modules | `10` | Image geometry only |
| `compact` | `true`, `false` | `false` | Compact PDF417 (5.12, annex G): the right row indicator is left out of every row and the stop sign is cut to its first module — 34 modules shorter per row |
| `structured` | `true`, `false` | `false` | Macro PDF417 set; requires both `rows` and `columns` |
| `macro_file_name` | binary | not written | Macro control-block field (designator 0) |
| `macro_sender` | binary | not written | Macro field (3) |
| `macro_addressee` | binary | not written | Macro field (4) |
| `macro_timestamp` | integer ≥ 0 | not written | Macro field (2) |
| `macro_checksum` | `true`, `false` | `false` | Adds CRC-16 of the whole file (6) |

Message input is a binary (one `auto` segment) or a list of `{text, Bin}`, `{digit, Bin}`, `{byte, Bin}`, `{byte, Eci, Bin}` (`Eci` in `0..811799`), `{auto, Bin}`. One symbol holds at most 925 data codewords; a pinned matrix is never enlarged (`{too_small_matrix, ...}`, `{too_much_ecc, ...}`, `no_matrix/3`). In a Macro set every symbol has the same matrix and one level for all its symbols: the level asked for, or the strongest one that fits the pinned matrix. Macro fields are written once in the first symbol. Generalized interpretation (GLI), the composite component and the reader initialization codeword 921 are not implemented.

With `compact => true` the symbol is a Compact PDF417 of annex G: every row keeps its left indicator and its data, but loses the right indicator, and the stop sign is cut to the bar of one module that opens it. The matrix, the level and the codewords stay as they were, so an ordinary reader reads the symbol; each row is 34 modules narrower. Annex G itself warns that a compact symbol of fewer than six rows carries the number of columns in a single codeword that the error correction does not cover — the coder does not forbid such a symbol, but it is the most fragile one there is.

#### Decorator Options

| Option | Values | Default |
|---|---|---|
| `scale` | `1..64` px/module | `8` |
| `background` | `{R, G, B}` | `{255,255,255}` |
| `foreground` | `{R, G, B}` | `{0,0,0}` |

Modules are scaled as solid squares; no shapes, gaps or eyes.

#### Examples

```erlang
%% Single symbol, scaled and colored
1> [S] = pdf417:encode(<<"Hello, world!">>).
2> {W, H, RGB} = pdf417_decor:paint(S, #{scale => 6,
                                         foreground => {16,76,128},
                                         background => {247,243,235}}).
3> png:save_rgb("pdf417.png", W, H, RGB).
ok

%% Macro PDF417 set with optional header fields
4> Parts = pdf417:encode(<<"Hello, world!">>,
                         #{structured => true, rows => 10, columns => 10,
                           macro_file_name => <<"HELLO.TXT">>,
                           macro_sender => <<"CEN BE">>,
                           macro_checksum => true}).
```

| default colors | custom colors | Macro PDF417 (one symbol of a set) |
|---|---|---|
| ![default](docs/pdf417_decor_default.png) | ![colors](docs/pdf417_decor_colors.png) | ![macro](docs/pdf417_macro.png) |

### Code128

Encoder `code128`, decorator `code128_decor`. `info` contains `text` (the decoded payload, without the check character) and `symbology_identifier` (`"]C0"`, `"]C1"` or `"]C2"`). Code sets A/B/C, SHIFT, FNC4 (single-character lift and two-FNC4 latch) and the mod-103 check character are selected automatically; runs of ≥4 digits use Code C.

#### Encoder Options

| Option | Values | Default | Notes |
|---|---|---|---|
| `format` | `none`, `gs1`, `{aim, Indicator}` | `none` | `Indicator` is two digits or one Latin letter, e.g. `<<"37">>` or `<<"A">>` |
| `quiet_zone` | `10..` modules | `10` | Standard minimum is 10; smaller values are refused |

Input is a non-empty binary interpreted as ISO/IEC 8859-1: byte `0` is valid, and bytes `128..255` are encoded via FNC4. With `format => gs1` only bytes `0..127` are allowed (GS `29` separates fields and is encoded as FNC1); higher bytes raise `{invalid_character, Byte}`. With `{aim, Indicator}` FNC1 takes the second position and Latin-1 bytes remain available; an invalid indicator raises `{invalid_indicator, Ind}`. Empty input or a non-binary raises `incorrect_text`, empty GS1 fields raise `{invalid_message, empty_field}`.

#### Decorator Options

Uses the same painting engine as the 2-of-5 decorators (`itf_decor`):

| Option | Values | Default | Notes |
|---|---|---|---|
| `scale` | `1..64` px/module | `4` | |
| `bar_height` | `1..` modules | `30` | Bar body height |
| `hri` | `true`, `false` | `false` | Human-readable text under the bars |
| `hri_size` | `1..bar_height/2` modules, `auto` | `auto` | Bounds the auto size of the letters |
| `bearer` | refused | — | Code 128 has no bearer bars; any bearer setting raises an error |
| `background` | `{R, G, B}` | `{255,255,255}` | Must be lighter than `foreground` |
| `foreground` | `{R, G, B}` | `{0,0,0}` | Must be darker than `background` |

HRI is OCR-B text of the payload, printable Latin-1 only (control bytes are omitted). It is centered under the bars and is not stretched to their width: the space between the letters follows their size. The size follows the room the characters have but never exceeds three tenths of the bar height; `hri_size` bounds it further, and the width of the symbol always guards the text from overflowing it.

#### Examples

```erlang
%% Plain Code 128 with human-readable text
1> Symbol = code128:encode(<<"Order 12345">>).
2> {W, H, RGB} = code128_decor:paint(Symbol, #{scale => 4, hri => true}).
3> png:save_rgb("code128.png", W, H, RGB).
ok

%% GS1-128 (]C1) and AIM (]C2)
4> code128:encode(<<"010950600013476", 29, "21ABC123">>, #{format => gs1}).
5> code128:encode(<<"DATA">>, #{format => {aim, <<"A">>}}).

%% Latin-1 bytes 128..255 via FNC4
6> code128:encode(<<"Preis: 12,95 ", 252>>).
```

| bars only | digits + HRI | full text + HRI |
|---|---|---|
| ![plain](docs/code128_decor_default.png) | ![digits](docs/code128_decor_digits.png) | ![text](docs/code128_decor_text.png) |

| GS1-128 (FNC1 + GS field separator) | Latin-1 via FNC4 |
|---|---|
| ![gs1](docs/code128_decor_gs1.png) | ![latin1](docs/code128_decor_latin1.png) |

### EAN and UPC

#### Encoder Options

None: `ean_13`, `ean_8`, `upc_a`, `upc_e`, `ean_2`, `ean_5` take `encode/1` only. Each takes a binary of digits and returns a symbol with `height => 2` and `info => #{text => FullDigits}` for the main codes (two rows: body + guard columns), or `height => 1` and `info => #{text => Digits}` for the add-ons. Invalid length or a non-digit raises `incorrect_text`.

| Code | Input | Check digit |
|---|---|---|
| `ean_13` | 12 digits | Appended (13 digits in `text`) |
| `ean_8` | 7 digits | Appended (8 digits in `text`) |
| `upc_a` | 11 digits | Appended (12 digits in `text`) |
| `upc_e` | 12 digits, checked | Already in the input; `info` also carries `number` and `rule` |
| `ean_2` | 2 digits | No check digit |
| `ean_5` | 5 digits | No check digit |

#### Decorator Options

`ean_13_decor`, `ean_8_decor`, `upc_a_decor`, `upc_e_decor`, `ean_2_decor`, `ean_5_decor` share `ean_decor`. The add-on decorators place their digits above the bars; the others place them below.

| Option | Values | Default |
|---|---|---|
| `scale` | `1..64` px/module | `4` |
| `bar_height` | `1..` modules | `60` |
| `guard_extension` | `0..` modules | `5` |
| `hri` | `true`, `false` | `true` |
| `background` | `{R, G, B}` | `{255,255,255}` |
| `foreground` | `{R, G, B}` | `{0,0,0}` |

HRI digits are drawn in OCR-B and auto-sized to the available width; the gap between bars and digits is fixed at one module.

#### Examples

```erlang
1> S = ean_13:encode(<<"400638133393">>).
{113,2,<<0,0,...>>,#{text => <<"4006381333931">>}}
2> {W, H, RGB} = ean_13_decor:paint(S, #{scale => 6,
                                         foreground => {16,76,128},
                                         background => {247,243,235}}).
3> png:save_rgb("ean13.png", W, H, RGB).
ok

%% UPC-E takes the full 12-digit number, validates it and compresses it
6> upc_e:encode(<<"012345000058">>).
#{width => 69,height => 2,bitmap => <<0,86,...>>,
  info => #{number => <<"012345000058">>,rule => rule_a,
            text => <<"01234558">>}}

%% A number the compression rules of 4.2.3.4.2 do not reach has no UPC-E
%% symbol: upc_e:encode(<<"012345678905">>) raises not_compressible.
7> upc_e_decor:paint(upc_e:encode(<<"012345000058">>), #{scale => 6}).

%% Add-ons (EAN-2 / EAN-5) share the same decorator options
4> ean_2_decor:paint(ean_2:encode(<<"34">>), #{scale => 6}).
5> ean_5_decor:paint(ean_5:encode(<<"52495">>), #{scale => 6}).
```

| EAN-13 | EAN-8 | UPC-A | UPC-E |
|---|---|---|---|
| ![EAN-13](docs/ean_decor_default.png) | ![EAN-8](docs/ean_8_decor_default.png) | ![UPC-A](docs/upc_a_decor_default.png) | ![UPC-E](docs/upc_e_decor_default.png) |

| EAN-13, custom colors | EAN-2 add-on | EAN-5 add-on |
|---|---|---|
| ![EAN-13 colors](docs/ean_decor_colors.png) | ![EAN-2](docs/ean_2_decor_default.png) | ![EAN-5](docs/ean_5_decor_default.png) |

### 2 of 5 and ITF-14

#### Encoder Options

None: all five encoders take `encode/1` only, return a symbol with `height => 1` (one row of modules), and accept a non-empty binary of digits; other input raises `incorrect_text`. Narrow bar = 1 module, wide bar = 3 modules throughout.

| Code | Input rules | `info` |
|---|---|---|
| `std_2_of_5` | digits, any length | `text` |
| `std_2_of_5_crc` | digits; appends mod-10 check digit | `text` (with check digit) |
| `interl_2_of_5` | digits; odd length padded with a leading `0` | `text` (padded) |
| `interl_2_of_5_crc` | digits; check digit computed before padding | `text` (padded, with check digit) |
| `itf_14` | exactly 14 digits, valid mod-10 check digit (else `{invalid_check_digit, Text}`) | `text` |

#### Decorator Options

`std_2_of_5_decor`, `std_2_of_5_crc_decor`, `interl_2_of_5_decor`, `interl_2_of_5_crc_decor`, `itf_14_decor` share `itf_decor`:

| Option | Values | Default | Notes |
|---|---|---|---|
| `scale` | `1..64` px/module | `4` | |
| `bar_height` | `1..` modules | `30` | Bar body height |
| `bearer` | `full`, `horizontal` | `full` | ITF-14 only: the frame of vertical and horizontal bars, or the bands alone. Refused for the other symbols |
| `bearer_thickness` | `0..64` modules | `5` | Thickness of the bearer bars; ITF-14 only |
| `hri` | `true`, `false` | `false` | OCR-B digits centered under the bars, not stretched to their width |
| `hri_size` | `1..bar_height/2` modules, `auto` | `auto` | Bounds the auto size of the digits |
| `background` | `{R, G, B}` | `{255,255,255}` | Must be lighter than `foreground` |
| `foreground` | `{R, G, B}` | `{0,0,0}` | Must be darker than `background` |

#### Examples

```erlang
1> S = itf_14:encode(<<"00000000000000">>).
2> {W, H, RGB} = itf_14_decor:paint(S, #{scale => 4, hri => true}).
3> png:save_rgb("itf14.png", W, H, RGB).
ok

4> std_2_of_5_decor:paint(std_2_of_5:encode(<<"123456">>), #{hri => true}).
5> interl_2_of_5_decor:paint(interl_2_of_5:encode(<<"1234567890">>), #{hri => true}).
```

| Standard 2 of 5 | Interleaved 2 of 5 | ITF-14 (bearer bars) |
|---|---|---|
| ![std](docs/std_2_of_5_decor_default.png) | ![interl](docs/interl_2_of_5_decor_default.png) | ![ITF-14](docs/itf_14_decor_default.png) |

| Standard 2 of 5 + HRI | Interleaved 2 of 5 + HRI | ITF-14 + HRI |
|---|---|---|
| ![std hri](docs/std_2_of_5_hri.png) | ![interl hri](docs/interl_2_of_5_hri.png) | ![itf14 hri](docs/itf_14_hri.png) |

## Common reference tables

### Images and PNG helpers

| Function | Input | Output |
|---|---|---|
| `png:save/6` | `File, W, H, Bitmap, grayscale \| rgb, 1 \| 2 \| 4 \| 8 \| 16` | writes a 1-bit-per-module PNG; `1` in `Bitmap` is a dark pixel |
| `png:bitmap_to_png/5` | `W, H, Bitmap, ColorType, BitDepth` | same as PNG binary |
| `png:save_rgb/4` | `File, W, H, RGBSamples` | writes an 8-bit RGB PNG from a decorator |
| `png:rgb_to_png/3` | `W, H, RGBSamples` | same as PNG binary |
| `png:load/1` | `File` | `{W, H, ColorType, BitDepth, Data}` (8-bit, non-interlaced grayscale/RGB) |

All decorators return `{W, H, Samples}` with `byte_size(Samples) = W * H * 3`.

### Errors

Invalid options fail fast with `{invalid_option, Key, Value}` — the same shape in every encoder and decorator; `itf_decor` names the pair of colors `contrast`, and an options argument which is not a map gives `{invalid_options, Options}`. A symbol which is not the map described above gives `{invalid_symbol, ...}`.

| Error | Meaning |
|---|---|
| `incorrect_text` | Wrong input type, wrong digit count, non-digit or empty text |
| `{invalid_check_digit, Text}` | ITF-14 check digit does not match |
| `{invalid_character, Byte}` | Byte ≥ 128 in a `format => gs1` Code 128 message |
| `{invalid_message, empty_field}` | Empty GS1 field in Code 128 |
| `{invalid_indicator, Indicator}` | Invalid AIM indicator in Code 128 |
| `{invalid_request, Request}` / `{invalid_data_for_mode, Mode, Pos}` | Invalid QR segment or data for its mode |
| `{invalid_request, empty_gs1_field}` | Empty GS1/AIM field in QR Code |
| `{too_much_data, Version, Level}` / `{too_much_data, Level}` | QR text does not fit the pinned version/level |
| `{missing_option, rows \| columns}` | Macro PDF417 set without both matrix dimensions |
| `{too_small_matrix, {Rows, Columns}}` / `{too_much_ecc, ...}` / `no_matrix/3` | Pinned PDF417 matrix cannot hold the message and ECC |
| `{too_many_symbols, Count}` | Macro PDF417 set exceeds 99999 symbols |
| `{incorrect_segment, Segment}` | Invalid PDF417 segment |
| `{invalid_symbol, Symbol}` | Decorator given something which is not a symbol map |

### ECI numbers

Default for QR Code and PDF417 byte segments is **3** (ISO/IEC 8859-1); no ECI header is written for it. Use **26** for UTF-8. The bytes must already be encoded in the named set — the library writes the ECI number, it does not transcode.

| ECI | Character set | ECI | Character set |
|---|---|---|---|
| 0 | Encoder's default (old GLI 0) | 20 | Shift JIS |
| 1 | Old GLI 1 | 21 | Windows-1250 |
| 2 | CP437 | 22 | Windows-1251 |
| 3 | ISO/IEC 8859-1 (Latin-1, default) | 23 | Windows-1252 |
| 4 | ISO/IEC 8859-2 (Latin-2) | 24 | Windows-1256 |
| 5 | ISO/IEC 8859-3 (Latin-3) | 25 | UTF-16 BE |
| 6 | ISO/IEC 8859-4 (Latin-4) | 26 | UTF-8 |
| 7 | ISO/IEC 8859-5 (Cyrillic) | 27 | ISO/IEC 646 (US-ASCII) |
| 8 | ISO/IEC 8859-6 (Arabic) | 28 | Big5 |
| 9 | ISO/IEC 8859-7 (Greek) | 29 | GB/T 2312 |
| 10 | ISO/IEC 8859-8 (Hebrew) | 30 | KS X 1001 |
| 11 | ISO/IEC 8859-9 (Latin-5) | 31 | GBK |
| 12 | ISO/IEC 8859-10 (Latin-6) | 32 | GB 18030 |
| 13 | ISO/IEC 8859-11 (Thai) | 33 | UTF-16 LE |
| 15 | ISO/IEC 8859-13 (Latin-7) | 34 | UTF-32 BE |
| 16 | ISO/IEC 8859-14 (Latin-8) | 35 | UTF-32 |
| 17 | ISO/IEC 8859-15 (Latin-9) | | |
| 18 | ISO/IEC 8859-16 (Latin-10) | | |

QR Code accepts `0..16777215`; PDF417 accepts `0..811799`.

## Building

`rebar.config` pulls the `rs` application (Reed–Solomon ECC, tag `v1.0.0.2`) automatically. No other dependencies.

```sh
rebar3 compile                      # compile all modules (debug_info, warnings on)
rebar3 xref                         # call graph / unused local checks
rebar3 dialyzer                     # type warnings
```

## Testing

```sh
rebar3 ct                           # 237 Common Test cases across all modules
rebar3 cover                        # run the suites and report coverage (min 80%)
rebar3 ct --suite=code128_SUITE     # one suite; add --suite=code128_decor_SUITE for another
```

When dependencies are already cached, prefix with `REBAR_OFFLINE=1`.

## Fonts

The human-readable text is drawn from a PNG strip of glyph images, `priv/ocrb_font.png`, not from a system font — so a symbol looks the same on every machine. The strip is generated from the OCR-B font and is part of the repository, nothing has to be generated to build or run the library.

The official font ("OCR-B" by Raisty, SIL OFL 1.1, see [LICENSE-OCR-B](LICENSE-OCR-B)) is kept in `font/OCR-B.zip`, and `scripts/ocrb_font.py` renders the strip from it — Python 3 and Pillow:

```sh
python3 scripts/ocrb_font.py                     # font/OCR-B.zip -> priv/ocrb_font.png
```

## License

MIT — see [LICENSE](LICENSE). Human-readable text uses embedded OCR-B glyphs from "OCR-B" by Raisty, licensed under the SIL Open Font License 1.1 — see [LICENSE-OCR-B](LICENSE-OCR-B); the font files are in [font/OCR-B.zip](font/OCR-B.zip).
