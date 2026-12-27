# barcode

A barcode image generator for Erlang and OTP applications.

You give the library a text and tell it which kind of code you need — a
product EAN-13, a QR code for a link, an ITF-14 for a shipping carton —
and it gives you back a picture of that code: a PNG file, or its bytes
ready to be sent over a network or stored in a database.  The digits a
standard requires to be computed (the check digit of EAN, UPC and the
2-of-5 codes) are computed for you; where a code has choices, such as
the error correction level of a QR code, they are set for you sensibly
and can be set by you explicitly.

## Supported codes

| code            | what it accepts                        |
|-----------------|----------------------------------------|
| `code128`       | ASCII text, controls included, plus the upper half of Latin-1 128..255 |
| `upc_a`         | 11 digits, the check digit is added    |
| `ean13`         | 12 digits, the check digit is added    |
| `ean8`          | 7 digits, the check digit is added     |
| `ean_2`         | 2 digits, an add-on of an EAN/UPC code |
| `ean_5`         | 5 digits, an add-on of an EAN/UPC code |
| `code25std`     | digits, any number                     |
| `code25std_crc` | digits, the check digit is added       |
| `code25i`       | digits, any number                     |
| `code25icrc`    | digits, the check digit is added       |
| `itf14`         | 14 digits, drawn with a bearer zone    |
| `pdf417`        | long text, up to 925 codewords         |
| `qrcode`        | digits, letters and any byte text      |

## How to use

The library is a set of coders, one per kind of code, plus a writer of
PNG files.  A coder is asked for a code and answers with its shape, the
picture itself, and a map of what the picture says; a decorator turns that
into a picture of the size and the colors a caller asks for, and the writer
puts it into a file.

```erlang
%% one row of 198 modules, and the text the bars spell
1> code128:encode(<<"Hello, world!">>).
{198,1,<<0,52,...>>,#{text => <<"Hello, world!">>}}

%% painted into a png file
3> {W,H,S} = code128_decor:paint(code128:encode(<<"Hello, world!">>), #{scale => 4}),
3> png:save_rgb("code128.png", W, H, S).
ok
```

A code that has settings takes them in a map; asked without the map, it
takes every setting at its default.  A QR code answers with
the list of the symbols its text is carried by — one symbol when the text
fits into one, more than one when it is carried by a set:

```erlang
1> qrcode:encode(<<"123456">>, #{ecc_level => l}).
[{29,29,<<0,12,...>>,#{version => 2,ecc_level => l,mask => 5,
                       size => 29,modules => 25,quiet_zone => 2,
                       ecc_spec => [...],recovery => 96}}]

%% the same coder with every setting at its default
2> qrcode:encode(<<"123456">>).
[{29,29,<<0,12,...>>,#{version => 2,ecc_level => h,...}}]
```

The last element is what the coder settled on: the version and the level
the text was fitted into, the mask it chose, the size of the symbol with
and without its quiet zone, the blocks of its error correction, and
`recovery` — the number of modules that coding brings back.  A symbol is
still a symbol without it, and every reader of the bitmap works with the
three first elements alone.

## Working with a QR code

A QR code is the one code of this library that has a life of its own: the
symbol it carries is chosen from forty versions and four levels of
protection, its message is built of segments in four modes, and its
picture is plain squares unless you ask for something else.  This section
is about the two halves of that work — the coder of `qrcode`, which
settles what the symbol says, and the decorator of `qr_decor`, which
draws the same symbol in another way.

### The coder

| setting           | values                        | default of the library  |
|-------------------|-------------------------------|-------------------------|
| `ecc_level`       | `l`, `m`, `q`, `h`            | `h`                     |
| `version`         | 1..40                         | the smallest that fits  |
| `quiet_zone_size` | modules, 0 and up             | 4                       |
| `structured`      | `true`, `false`               | `false`                 |
| `format`          | `none`, `gs1`, `{aim, Ind}`   | `none`                  |
| `eci`             | 0..16777215                   | 3, Latin-1              |

Each of them is described where it works, below.

### The version and the level

The version of a symbol and its level of protection are chosen together,
and what you name decides how much of the choice is left to the library:

- you name neither — the strongest protection, in the smallest code that
  still fits the text;
- you name the protection only — the smallest code that fits it;
- you name the size only — the best protection that still fits the text
  into that size;
- you name both — both are used.  The size is never quietly increased:
  when the text does not fit into it, the coder says so instead of
  making the symbol bigger.

The level is what protects the message, and it is paid for in modules:

| level | the part of the symbol spent on protection | where it belongs |
|-------|--------------------------------------------|------------------|
| `l`   | about 7%                                   | a screen, a clean print |
| `m`   | about 15%                                  | a good default |
| `q`   | about 25%                                  | packaging, handling |
| `h`   | about 30%                                  | a symbol that may get damaged |

The same text of 20 bytes asked for at the weakest and at the strongest
level gives two symbols of a different size:

```erlang
1> [{_, _, _, Info1}] = qrcode:encode(<<"https://example.com/">>,
                                      #{ecc_level => l, quiet_zone_size => 2}).
2> Info1.
#{size => 29, version => 2, mask => 1, modules => 25, ecc_level => l,
  ecc_spec => [{1,44,34}], quiet_zone => 2, recovery => 40}

3> [{_, _, _, Info2}] = qrcode:encode(<<"https://example.com/">>,
                                      #{ecc_level => h, quiet_zone_size => 2}).
4> Info2.
#{size => 33, version => 3, mask => 4, modules => 29, ecc_level => h,
  ecc_spec => [{2,35,13}], quiet_zone => 2, recovery => 176}
```

| the same text at `l` | the same text at `h` |
|----------------------|----------------------|
| ![at l](docs/qr_level_l.png) | ![at h](docs/qr_level_h.png) |

`recovery` is the number of modules the coding of that version and level
brings back, and it is the number a logo placed over the middle of the
symbol has to stay within.

### The quiet zone

`quiet_zone_size` frames the symbol with that many modules of the light
color on every side.  The standard asks for four and the library gives
four; a symbol printed on a colored background is safer with more, and a
symbol that has to fit a small place on a screen can do with two, which
is what the pictures above are drawn with — `#{quiet_zone_size => 2}`.

### A set of symbols

A single QR symbol holds at most a few hundred characters.  A longer text
is carried by a set of symbols instead: ask for it with
`structured => true` and name the `version`, and the library cuts the
text into the parts a symbol of that size carries and returns them in
their order.  The version has to be named, because otherwise the number
of the symbols would follow from the tables of the library rather than
from what you asked for.

```erlang
%% four hundred bytes as a set of symbols of 41 by 41 modules
1> Symbols = qrcode:encode(LongText, #{structured => true, version => 4}).
[_, _, _, ...]

2> [png:save("qr" ++ integer_to_list(N) ++ ".png", W, H, B, grayscale, 1)
     || {N, {W, H, B, _}} <- lists:zip(lists:seq(1, length(Symbols)), Symbols)].
```

| the first of the set | the second | the last |
|----------------------|------------|----------|
| ![part 1](docs/qr_set_1.png) | ![part 2](docs/qr_set_2.png) | ![part 3](docs/qr_set_3.png) |

A reader shown one of these alone reads a symbol whose data begins with
the header of a set, and asks for the rest of it.

### The message of a QR code

A QR code carries a message.  A message whose modes you want to control is
given as a list of segments: `{Mode, Data}` with the mode `numeric`,
`alphanumeric`, `byte` or `auto` — the last one asks the coder to choose
the mode itself, switching it inside the segment where that pays.  A byte
segment may also name the interpretation of its bytes —
`{byte, Eci, Data}`.  A GS1 or AIM message is given the way a reader hands
it back: as the text of the message, its data elements divided by the GS
character.  The coder folds every separator into the data itself, the way
the standard says field separators are folded — as the `%` character of the
alphanumeric mode or the GS byte of the byte mode — so that the plan you
can look at holds segments only.  A plain binary is one `auto` segment,
the simplest way to give a text.

The whole way of the message, from what you give to what you get.

What you give is a message — a list of segments — and the settings that
shape it.  The two are chosen apart: any segment may carry any setting.

| the message, as segments                | the settings you name           |
|-----------------------------------------|---------------------------------|
| `{numeric, Bin}`                        | `format => none`                |
| `{alphanumeric, Bin}`                   | `eci => N` — the interpretation |
| `{byte, Bin}`                           | of the bytes                    |
| `{byte, Eci, Bin}`                      | `structured => true`            |
| `{auto, Bin}`, or a blob divided at the | `version`, `ecc_level`          |
| GS character                            |                                 |

The coder then walks it through three stages:

```
            what you give
                  │
                  ▼
  ┌───────────────────────────────────────────────────────────┐
  │  1. the plan                                              │
  │     the modes settled — auto is optimized over the        │
  │     character classes; the separators folded into the %   │
  │     and GS data of the segments; the interpretation of    │
  │     every byte segment settled                            │
  └───────────────────────────────────────────────────────────┘
                  │
                  ▼   cut, when asked, into what one symbol carries
  ┌───────────────────────────────────────────────────────────┐
  │  2. the bits of one symbol, in order                      │
  │                                                           │
  │     [set header]    20 bits, only for a set               │
  │     [format marker] 0101 for GS1, 1001 + byte for AIM     │
  │     [segments]      each: [ECI header?] + mode + count    │
  │                   + data                                  │
  │     [term]          at most 4 bits                        │
  │     [pad]           0xEC, 0x11                            │
  └───────────────────────────────────────────────────────────┘
                  │
                  ▼
  ┌───────────────────────────────────────────────────────────┐
  │  3. the symbol                                            │
  │     the recovery codes, the matrix of modules, the best   │
  │     of the eight masks, the quiet zone                    │
  └───────────────────────────────────────────────────────────┘
                  │
                  ▼
     [{Width, Height, Bitmap}] — one symbol, or the parts of
     a set in their order
```

Examples of the modes and their combinations:

```erlang
%% a plain text: one auto segment, the coder chooses the modes
[{W, H, B, _Info}] = qrcode:encode(<<"Order 42, ship by Dec 31">>).

%% the modes you name yourself, mixed in one message
qrcode:encode([{numeric,      <<"4006381333931">>},
               {alphanumeric, <<"ABC-123">>},
               {byte,         <<0, 255>>}],
               #{ecc_level => m}).

%% auto, where the coder switches the mode at a boundary of the classes
qrcode:encode([{auto, <<"AB1234567890AB">>}]).

%% GS1 (11.3): the message itself — the data elements divided by the GS
%% character, the way a reader hands them back, and the 0101 header at the
%% head of the data.  GS1 asks for a separator after a field of variable
%% length when more fields follow: after the batch, not after the GTIN or
%% after the serial that ends the message.  Adjacent fields of one
%% character class are merged, so the symbol stays small
Gtin   = <<"0104012345600003">>,
Date   = <<"17261231">>,
Batch  = <<"10ABC123">>,
Serial = <<"21XY7">>,
qrcode:encode(<<Gtin/binary, Date/binary, Batch/binary, 16#1D, Serial/binary>>,
              #{format => gs1}).

%% AIM application specifications: the second position, the mode 1001 and
%% the application indicator — a number 0..99 or a letter of the Latin
%% alphabet, the latter coded as its ASCII value plus 100.  The separators
%% of an AIM message are folded into the data as in GS1
qrcode:encode(<<"AB12", 16#1D, "CD34">>, #{format => {aim, 37}}).

%% the interpretation of the byte data: the default of QR is ECI 3,
%% ISO/IEC 8859-1, and needs no header; a set of the registry is named by
%% its number — ECI 7, for instance, is the Cyrillic set of annex DA of
%% the standard, and the bytes have to be in that set already
qrcode:encode([{byte, CyrillicIn8859_5}], #{eci => 7}).

%% a long GS1 message as a set: every symbol of the set carries the format
%% marker, and the parts agree on the parity byte of the set
qrcode:encode(LongGs1Message, #{format => gs1, structured => true,
                                version => 4}).
```

`format` names the format of the whole message — the FNC1 header of
7.4.8: `gs1` is the first position, the header 0101 that tells a reader
to read the data as GS1 data elements; `{aim, Indicator}` is the second
position, the header 1001 with the application indicator byte of the AIM
international application specifications.  The two are one state of a
symbol and cannot be combined; a set carries the marker in every one of
its symbols, not only in the first one, and the marker costs bits of the
data of every symbol.  The library writes the marker only: it does not
know the table of application identifiers and does not check your text
against it.  While a format is on, a percent in the alphanumeric data is
doubled, because a reader reads a percent there as a separator; without
a format it is an ordinary character.

The details of the message — where each capability of the standard lives,
how the separators are folded, what the parity byte of a set counts — follow
the standard, ISO/IEC 18004, and are named by their clause wherever the
code says them.

### What the coder does, and does not do

- A set of one symbol is still a set.  With `structured => true` you always
get the set header, even when the text fits into one symbol: the field of
8.2 counts the symbols of a set from one, so a single symbol of a set is a
legal code, and it is not quietly turned into a plain symbol.  The header
costs 20 bits of the data of that symbol, so ask for a set only when you
mean one; without the setting the same text gives a plain symbol.
- A set needs the `version` named.  The library will not choose it for you,
because the size of a symbol is what says how many symbols the set has.
- An empty message is a symbol: its data is the terminator alone, and a
reader reads it back as an empty text.  An empty *list* of segments is not
an empty message but no message, and is refused.
- A byte of zero is ordinary data.  It stands in the codewords of the symbol
like any other byte; readers that cut the text at the first zero read
their own way, not the standard's.
- No interpretation of the bytes is named unless you name it.  Byte data
under the default interpretation of the standard — ISO/IEC 8859-1 — is
written without an ECI header, which is what the standard asks for and
keeps the symbol small.  To be read as UTF-8 or as a Cyrillic set, name
the interpretation: `#{eci => 26}`, or `{byte, Eci, Data}` for one
segment; the numbers are listed in The ECI numbers.
- The modes of an `auto` segment are chosen by a search over the boundaries
of the character classes, which is a heuristic: the result is a valid and
small symbol, but it is not promised to be the smallest one possible.  A
`version` and an `ecc_level` you name are always kept; when the text does
not fit into them, the coder reports it rather than making the symbol
bigger.
- The library knows the *format* of GS1 and AIM messages, not the table of
application identifiers: it puts the format marker and the separators you
gave it into the data, and neither checks your fields nor inserts a
separator your message needs between them.
- Not implemented: Micro QR codes and the Kanji mode.
- Only `encode/1` and `encode/2` are a stable interface.  The other
exported names exist for the test suite, which checks the plan, the bits
and the tables of the coder one stage at a time, and they may change
without notice.

### The decorator

The picture a QR code answers with is a bitmap of squares.  `qr_decor`
draws the same symbol with the squares replaced by other figures, in other
colors, and with a place left free over its middle for a logo.  It takes
the symbol as `qrcode` reports it and changes nothing of the symbol
itself: every module keeps its place, and the quiet zone the coder put
around it stays the background.  The decorator only paints — it answers
with the picture, and the writer of PNG puts it into a file, as it does
for every other code of this library.

```erlang
%% the symbol of a text, drawn of rounded squares with rounded eyes
1> [Symbol] = qrcode:encode(<<"https://example.com">>, #{ecc_level => h}).
2> {W, H, Samples} = qr_decor:paint(Symbol, #{shape => rounded, radius => 0.35,
                                              gap => 0.08, eye => rounded,
                                              eye_radius => 2.5}).
3> png:save_rgb("qr.png", W, H, Samples).
ok

%% the same in circles, with a place of 9 by 9 modules left for a logo
4> {W2, H2, Samples2} = qr_decor:paint(Symbol, #{shape => circle, gap => 0.1,
                                                 eye => circle,
                                                 logo_modules => 9}).
5> png:save_rgb("qr2.png", W2, H2, Samples2).
ok
```

| setting        | values                                      | default       |
|----------------|---------------------------------------------|---------------|
| `scale`        | pixels per module                           | 8             |
| `shape`        | `square`, `circle`, `rounded`, `squircle`   | `square` |
| `gap`          | 0..0.5 of a module left free around it      | 0.0 |
| `radius`       | 0..0.5 of a module, the rounded corners     | 0.25 |
| `eye`          | `square`, `rounded`, `circle`               | `square` |
| `eye_radius`   | 0..3.5 modules, the rounding of an eye      | 2.0 |
| `eye_overlap`  | 0..1 modules, the ring of an eye thickened  | 0.0 |
| `antialias`    | the edges drawn in shades, or in two colors | true |
| `background`   | `{R, G, B}`                                 | `{255,255,255}` |
| `foreground`   | `{R, G, B}`                                 | `{0, 0, 0}` |
| `logo_modules` | a number of modules, or `{W, H}`            | undefined |

The shape of a module is a matter of taste, the shape of an eye is not.  A
reader finds a QR symbol by the finder patterns of 7.3.2 and measures the
runs of dark and light modules along a row through their middle, so those
runs have to stay continuous.  The eyes therefore have their own settings
and are always drawn as one figure each, never as a mosaic of modules:
`shape`, `gap` and `radius` reach the eyes as little as the eyes reach the
modules around them.  A client who wants the same look everywhere writes
the two settings alike — `shape => circle, eye => circle`.  `eye_overlap`
thickens the ring of an eye from both sides at once, which is what a small
picture of the symbol loses first.

The middle of a symbol is where the codewords of the error correction
live: ask for the level you need before leaving a place there, or keep the
place small.  `logo_modules` names it — a number for a square box, or the
two sides of a rectangular one — and the painter switches off every module
under that box whole, so the box stands on the grid of the symbol and no
edge of a logo ever cuts a module in two.  The box is centered: its corner
sits at `(Modules - Width) div 2` from the edge, in modules.

The size is the caller's decision, and there is no default and no guess:
how much of the symbol a logo may take is a decision about the message,
not about the picture.  What the decision weighs is `recovery` in the map
the coder reports — the number of modules the error correction of this
version and level brings back.  A box of `Side` by `Side` modules covers
that many of them, and a symbol dressed within that number stays readable.

The painter only leaves the place empty; it does not draw an image into
it.  Scaling a picture into a box of modules needs a resampler, and a
resampler belongs to whoever draws the picture, not to a library of
symbologies.  Lay the image in afterwards, at the size of the box times
`scale`.

```erlang
%% the picture of a symbol, and the file built from it
1> {W, H, Samples} = qr_decor:paint(Symbol, Options).
2> png:save_rgb("qr.png", W, H, Samples).
ok
```

`paint/2` answers with the width, the height and the samples of the
picture — three bytes per pixel, the rows in order; the writer of PNG
turns them into a file, as it does for every other code.

### The shapes of a module

| `square` | `rounded` | `circle` | `squircle` |
|----------|-----------|----------|------------|
| ![square](docs/decor_square.png) | ![rounded](docs/decor_rounded.png) | ![circle](docs/decor_circle.png) | ![squircle](docs/decor_squircle.png) |

The same three at `scale => 16`, where the cut of the corners is seen:

| `square` | `squircle` | `circle` |
|----------|------------|----------|
| ![square](docs/decor_square_big.png) | ![squircle](docs/decor_squircle_big.png) | ![circle](docs/decor_circle_big.png) |

`shape` names the figure a module is drawn as.  `radius` says how far the
corners of `rounded` are cut, as a part of a module; the other three
figures take the whole module and do not ask for it.

`rounded` and `squircle` cut the same corners in two different ways.  A
`rounded` module is a square with four quarter-discs of `radius` cut out
of its corners: its edge is a straight side, then an arc, then a straight
side again, and the arc begins where the side ends.  A `squircle` is the
superellipse |x|⁴ + |y|⁴ = r⁴ inscribed in the module: its edge is one
curve, bending away from the square as soon as it leaves the middle of a
side and flattening back into it.  The two keep almost the same area —
at `radius => 0.25` they keep the same 96% of the module — and differ
where the corner is: along the diagonal a `rounded` module of 0.25 keeps
0.603 of a module from the center, a squircle 0.595, a square 0.707 and a
disc 0.5.  What the superellipse buys is the look: no seam where the arc
meets the side.  What `rounded` buys is the knob — `radius => 0` is a
square, `radius => 0.5` is a disc, and the squircle has no such setting.

| `rounded`, `radius => 0.1` | `rounded`, `radius => 0.4` | `squircle` |
|----------------------------|----------------------------|------------|
| ![r01](docs/decor_rounded_r01_big.png) | ![r04](docs/decor_rounded_r04_big.png) | ![squircle](docs/decor_squircle_big.png) |

Between a square and a disc a disc keeps 86% of the area of a square, a
squircle 95%.  `gap` cuts the background between the figures, also as a
part of a module, and past 0.5 the figures stop touching one another at
all.

| `gap => 0.0` | `gap => 0.15` |
|--------------|---------------|
| ![circle](docs/decor_circle.png) | ![gap](docs/decor_gap.png) |

### The eyes

| `eye => square` | `eye => rounded` | `eye => circle` | `eye => circle`, `eye_overlap => 0.35` |
|-----------------|------------------|-----------------|----------------------------------------|
| ![square](docs/decor_eye_square.png) | ![rounded](docs/decor_eye_rounded.png) | ![circle](docs/decor_eye_circle.png) | ![thick](docs/decor_eye_thick.png) |

All four are the same symbol with the same `shape => circle` and
`gap => 0.1` over its modules: only the three eyes change.  The last one
is the same symbol printed small, where the ring of an eye is what a
reader loses first, and `eye_overlap` is what gives it back.

### The colors and the edges

| `background => {247, 243, 235}`, `foreground => {21, 58, 85}` | `antialias => false` | `antialias => true` |
|---------------------------------------------------------------|----------------------|---------------------|
| ![colors](docs/decor_colors.png) | ![hard](docs/decor_hard_edges.png) | ![soft](docs/decor_soft_edges.png) |

The two last pictures are drawn at `scale => 4`, four pixels to a module,
which is where the choice of `antialias` is seen: with it the edges of a
circle are drawn in shades, without it they are staircases.  At
`scale => 8` and above the difference is small, and a symbol meant to be
printed may be drawn without it, in two colors only.

### A place for a logo

| `logo_modules => 9` | all the settings together |
|---------------------|---------------------------|
| ![hole](docs/decor_logo_hole.png) | ![all](docs/decor_all.png) |

The last picture names the settings of both halves at once, from a
symbol asked for at level `h` so that the place of 11 by 11 modules is
covered by its recovery:

```erlang
1> [Symbol] = qrcode:encode(<<"https://example.com/">>, #{ecc_level => h}).
2> {W, H, Samples} = qr_decor:paint(Symbol,
                                    #{scale => 10, shape => squircle,
                                      radius => 0.4, gap => 0.1,
                                      eye => rounded, eye_radius => 2.0,
                                      eye_overlap => 0.25,
                                      logo_modules => 11,
                                      background => {250, 250, 250},
                                      foreground => {18, 33, 66}}).
3> png:save_rgb("qr.png", W, H, Samples).
ok
```

## Settings of the PDF417 code

A PDF417 symbol is a rectangle of rows and columns of codewords; the
coder answers with a list of symbols here too, one per symbol of a set.

```erlang
1> pdf417:encode(<<"Hello, world!">>).
[{191,35,<<0,0,0,...>>,
  #{rows => 3, columns => 6, ecc_level => 2, row_height => 5, quiet_zone => 10,
    data => 10, ecc => 8, recovery => 4}}]
```

The fourth element is what the coder settled on: the matrix the symbol was cut
to (`rows`, `columns`), the level of protection (`ecc_level`), the geometry of
the picture (`row_height`, `quiet_zone`), and how much of it the error
correction can bring back — `data` and `ecc` codewords, and `recovery`, the
number of codewords a damaged symbol can still lose and be read.

| setting             | values                                          | default                                                    |
|---------------------|-------------------------------------------------|------------------------------------------------------------|
| `ecc_level`         | 0..8                                            | E.1 for a free matrix, the strongest fit for a pinned one  |
| `rows`              | 3..90                                           | the smallest that fits                                     |
| `columns`           | 1..30                                           | the smallest that fits                                     |
| `row_height`        | modules, 3..100                                 | 5                                                          |
| `quiet_zone`        | modules, 2..100                                 | 10                                                         |
| `structured`        | `true`, `false`                                 | `false`                                                    |
| `macro_file_name`   | binary                                          | not written                                                |
| `macro_sender`      | binary                                          | not written                                                |
| `macro_addressee`   | binary                                          | not written                                                |
| `macro_timestamp`   | integer                                         | not written                                                |
| `macro_checksum`    | `true`, `false`                                 | `false`                                                    |

An explicitly named `ecc_level` is always kept.  If both `rows` and
`columns` are given, the matrix is known and automatic error correction
uses the strongest level that fits together with the data.  If either side
is left free, the level is chosen from annex E.1, table E.1, according to
the original data codewords: 1–40 gives level 2, 41–160 level 3, 161–320
level 4, and 321–863 level 5.  The matrix is then chosen as the smallest
and squarest one that holds the data, descriptor, control block and ECC.
Above 863 data codewords E.1 gives no recommendation, so the strongest
level that fits is used.  A matrix you pinned is never quietly enlarged:
when the data does not fit into it, the coder says so instead of making
the symbol bigger: `{too_small_matrix, {Rows, Columns}}` when the matrix
is too small for the data at all, `{too_much_ecc, {Level, {Rows, Columns}}}`
when the data would fit but the protection you named does not, and
`{too_much_data, Count}` when no matrix can hold the message at the
selected level.

`row_height` and `quiet_zone` change the picture, not the code: a row of
modules is drawn that many times, and the symbol is framed by that many
modules of the light zone on every side.  The standard asks for ten
modules of the quiet zone and for a row at least three times as high as
it is wide.

## The message of a PDF417 code

A PDF417 message is a list of pieces, each piece carried in one of the
three compaction modes of 5.4.1.1: `text`, `digit` or `byte`.  A bare
binary is one `auto` piece, whose mode the coder chooses itself and
switches inside the piece where that pays; `auto` named explicitly means
the same.

```erlang
%% digits packed three into a codeword, the latch 902 in front of them
pdf417:encode([{digit, <<"1234567890">>}]).

%% bytes under an interpretation: the latch 901, the ECI header of 5.5.3
%% (927 for a number below 1000, 926 and 925 for longer ones), then the
%% bytes themselves
pdf417:encode([{byte, 26, <<"a">>}]).

%% text, the four submodes of 5.4.2 with their latches and shifts
pdf417:encode([{text, <<"Order 42, ship by Dec 31">>}], #{ecc_level => 4}).
```

A piece may name the interpretation of its bytes — `{byte, Eci, Data}`,
where `Eci` is a number of the registry, 0..811799.  The coder writes the
ECI header of table 8 right after the latch of the byte mode; without a
number the bytes are written without any header, which is what the
standard asks for and keeps the symbol small.  The numbers of the common
character sets are listed in The ECI numbers.

## A set of symbols: Macro PDF417

A text longer than one symbol carries is divided between the symbols of
a set: ask for it with `structured => true` and name the matrix — both
`rows` and `columns`, because every symbol of a set is cut to that one
matrix.  The coder returns the symbols in their order.

In a set the matrix is yours, so the number of symbols is the thing the
coder chooses — and the error correction level is not traded against it.
A single symbol left free takes the strongest level its matrix can carry,
since those codewords would else go unused; a set takes **level 5**
instead, the same in every one of its symbols, because the strongest
level a matrix could carry would only enlarge the set.  A level you name
is kept.  1000 bytes cut to a 10×10 matrix give 6 symbols at level 0, 21
at the level of a set, and a matrix too small for that level is cut to
the strongest it does carry.

```erlang
%% several symbols, in the order of the set
Symbols = pdf417:encode(LongText, #{structured => true,
                                    rows => 10, columns => 10}),
[lists:foreach(fun({N, {W, H, B, _}}) ->
    png:save("part" ++ integer_to_list(N) ++ ".png", W, H, B, grayscale, 1)
 end, lists:zip(lists:seq(1, length(Symbols)), Symbols))].
```

Every symbol of a set carries a control block (5.2.3 d) before its data:
the marker 928, the index of the segment, the flag of the last segment,
the identity of the file, and the number of segments the set has.  The
block of the last symbol is closed by the terminator 922.  A reader that
has lost one of the symbols sees it from these numbers.

The block may carry more — the optional fields of annex H, each of them
introduced by the designator 923 and its own designator from table H.1.
The library writes the ones you name:

| option            | field                     | designator |
|-------------------|---------------------------|------------|
| `macro_file_name` | name of the file          | 0          |
| `macro_sender`    | sender                    | 3          |
| `macro_addressee` | addressee                 | 4          |
| `macro_timestamp` | moment of creation        | 2          |
| `macro_checksum`  | CRC-16 of the whole file  | 6          |

```erlang
%% a set whose symbols say what file they belong to and who sent it
pdf417:encode([{text, <<"Hello, world!">>}],
              #{structured => true, rows => 10, columns => 10,
                macro_file_name => <<"HELLO.TXT">>,
                macro_sender    => <<"CEN BE">>,
                macro_checksum  => true}).
```

The name, the sender and the addressee are written in text mode, the
timestamp and the checksum as digits.  A set without any of these options
is encoded exactly as it was before they existed: the fields go between
the number of segments and the terminator, and there is nothing between
them when none was asked for.

## What the PDF417 coder does, and does not do

- A PDF417 symbol holds at most 925 codewords of data; the size of the
matrix and the level of protection trade against each other, and the
coder chooses between them as described above.
- A set needs both `rows` and `columns`.  The library will not choose
them: the size of a symbol says how many symbols the set has, and a
set whose parts have different sizes cannot be put back together.
- The macro fields are written into the control block, but the library
does not check them: it does not know whether the sender you named is
a real one, and `macro_checksum => true` means "compute the CRC over
the data you gave me", not "this file is intact".
- The fields of annex H ride in the **first** symbol of the set, one copy
each.  The standard leaves their place to the encoder (H.4 shows them in
the first symbol, H.6.1 lets a decoder gather them from any symbol of the
set), and only the number of segments is repeated, since H.2.3 asks for
that in every segment once it is used at all.  A decoder that reads one
symbol of a set on its own sees the fields only in the first of them.
- The library writes an ECI number, it does not know the character set
behind it: it neither recodes a text from one set to another nor checks
that the bytes are legal in the set the number names.  A number outside
0..811799 is refused, a number inside it is written as table 8 says.
- Not implemented: the generalized interpretation (GLI, 5.5 and annex M),
the compact form of 5.12, the composite component of 5.13, and the
codeword 921 of the reader initialization.
- Only `encode/1` and `encode/2` are a stable interface.  The other
exported names exist for the test suite, which checks the codewords, the
row indicators and the control block against the tables of the standard,
and they may change without notice.

## The decoration of a PDF417 code

The picture a PDF417 code answers with is a bitmap of bars.  `pdf417_decor`
paints the same symbol again, larger and in the colors a caller asks for.
It takes the symbol as `pdf417` reports it and changes nothing of the
symbol itself: every module keeps its place, and the quiet zone the coder
put around it stays the background.  The decorator only paints — it answers
with the picture, and the writer of PNG puts it into a file, as it does for
every other code of this library.

The decoration is deliberately plain.  A PDF417 symbol is a stack of rows of
bars, and the reader measures the runs of dark and light along a row, so the
modules are left exactly as the coder made them: a dark module is a solid
square of the foreground, the background is everything else, and the whole
symbol is scaled by one factor.  There are no shapes, no gaps and no eyes to
draw here, unlike the QR decorator.

```erlang
%% the symbol of a text, scaled and colored
1> [Symbol] = pdf417:encode(<<"Hello, world!">>).
2> {W, H, Samples} = pdf417_decor:paint(Symbol, #{scale => 6,
                                                  foreground => {16, 76, 128},
                                                  background => {247, 243, 235}}).
3> png:save_rgb("pdf417.png", W, H, Samples).
ok
```

| setting      | values                | default         |
|--------------|-----------------------|-----------------|
| `scale`      | pixels per module     | 8               |
| `background` | `{R, G, B}`           | `{255,255,255}` |
| `foreground` | `{R, G, B}`           | `{0, 0, 0}`     |

| the default colors | the colors named above |
|--------------------|------------------------|
| ![default](docs/pdf417_decor_default.png) | ![colors](docs/pdf417_decor_colors.png) |

## The decoration of an EAN code

The EAN and UPC coders answer with a two-row bitmap: the first row is the
body of the symbol, the second marks the guard columns, which the standard
draws longer than the data bars.  The fourth element carries the encoded
digits, the check digit included, so that a decorator can write them under
the bars.

Each symbology has its own decorator, because the standard places the
digits of the human readable text differently in each of them:

- `ean_13_decor` — the first digit sits outside the symbol, to the left of
  the start guard; the six digits of the left half sit between the start
  and the center guards, the six of the right half — the check digit
  included — between the center and the stop guards.
- `ean_8_decor` — all eight digits sit under the bars, four in each half.
- `upc_a_decor` — the first digit sits outside on the left and the check
  digit outside on the right, each of them five module widths away from the
  guard it stands next to; the five digits of each half sit under it.

The two add-on coders have their decorators as well, `ean_2_decor` and
`ean_5_decor`.  The standard writes the digits of an add-on above its bars,
one over each symbol character (GS1 5.2.5), so these pictures are the other
way round: the text on top, the band that keeps it off the bars, the body
below.  The add-on itself answers with one row of modules rather than two,
since nothing in it reaches below its body.

The decorators paint the symbol again, larger and in the colors a caller
asks for, with the guards reaching below the body and the digits written
under the body, inside the band the guards reach into, each group in its
segment and never over a guard column.  They change nothing of the
symbology: every module keeps its place.

The digits are drawn in OCR-B, the monospace face the standard asks for
the human readable text.  Erlang has no way to rasterise a .ttf or .otf, so
the ten digits were rendered once, offline, from the OCR-B font into
grayscale cells and kept as a PNG image, which the library reads back when
it loads; at paint time each cell is shrunk to the size the symbol needs by
area averaging and the foreground is blended over the background by the ink
coverage, so the digits come out smooth at any scale.  The font is by Raisty, licensed under the SIL Open
Font License 1.1; see LICENSE-OCR-B in the repository root.

The size of the digits is the decorator's own business.  It picks the
largest size at which every group of digits still fits its segment, keeping
a margin to the guards and to the bars the standard extends down, so the
text grows with `scale` on its own and there is no option to set it.  One
size serves every digit of the symbol: the group with the least room sets
it, the others are spread across the room they have.  In a UPC-A symbol that
group is the pair of outside digits: standing five modules from the guards
leaves them four modules of quiet zone each, so four modules is the width of
every digit of the symbol — which is also the most the standard asks those
two digits not to exceed.

The band between the bottom of the bars and the top of the digits is not a
setting either.  The standard asks for at least half a module and says that
normally the minimum is one module; the decorator keeps it at one module, so
it grows with the symbol and no caller can ask for a distance that would
break the rule.

```erlang
1> Symbol = ean_13:encode(<<"400638133393">>).
{113,2,<<0,0,...>>,#{text => <<"4006381333931">>}}
2> {W, H, Samples} = ean_13_decor:paint(Symbol, #{scale => 6,
                                                  foreground => {16, 76, 128},
                                                  background => {247, 243, 235}}).
3> png:save_rgb("ean.png", W, H, Samples).
ok
```

| setting           | values                              | default         |
|-------------------|-------------------------------------|-----------------|
| `scale`           | pixels per module                   | 4               |
| `bar_height`      | the body of the bars, in modules    | 60              |
| `guard_extension` | the guards below the body           | 5               |
| `background`      | `{R, G, B}`                         | `{255,255,255}` |
| `foreground`      | `{R, G, B}`                         | `{0, 0, 0}`     |
| `hri`             | the digits under the bars           | true            |

| the EAN-13, default colors | the EAN-13, colors named above |
|----------------------------|--------------------------------|
| ![default](docs/ean_decor_default.png) | ![colors](docs/ean_decor_colors.png) |

| the EAN-8 | the UPC-A |
|-----------|-----------|
| ![ean_8](docs/ean_8_decor_default.png) | ![upc_a](docs/upc_a_decor_default.png) |

## The decoration of a 2 of 5 code

The five 2 of 5 coders — `std_2_of_5`, `std_2_of_5_crc`, `interl_2_of_5`,
`interl_2_of_5_crc` and `itf_14` — answer with a single row of modules and a
map: the symbology has no guard columns reaching below its body, so one row
says everything, and the map carries the digits the bars spell, the check
digit of the `crc` coders included.  `itf_14` adds the thickness of its
bearer bars to the map; the two vertical bars are already modules of the row.

Three rules the coders keep.  A text is a binary of digits, at least one of
them; a charlist is refused, since the map would carry a list instead of
text.  An interleaved symbol needs an even number of digits, so an odd text
is padded with a leading `0`, and the `crc` coders draw their check digit
from the digits as they were given, before the padding: `<<"1">>` becomes
`17`, `<<"12">>` becomes `0123`.  `itf_14` takes a GTIN-14 and checks its
last digit, the modulo 10 of GS1 7.9 that closes an EAN or a UPC as well; a
number that does not close answers with `{invalid_check_digit, Text}`.  The
arithmetic of GS1 7.9 lives in `check_digit` once, and every coder that needs
it — EAN-13, EAN-8, UPC-A and the two `crc` members of the 2 of 5 family —
calls `check_digit:compute/1` for the digit a number is missing.  The check
character of a code 128 is another arithmetic, modulo 103, and the check
digits of the supplementary EAN-2 and EAN-5 a third one; those stay in their
own coders.

Both members of the family keep one ratio of wide to narrow through the whole
symbol — a narrow element is one module, a wide one three, the start and the
stop included.  A reader calibrates the two widths over the whole row, so a
symbol that mixes a 2:1 start with 3:1 data is unreadable.

Each coder has its decorator, and all five hand the work to one engine,
`itf_decor`: it scales the row, writes the digits under the bars in the same
OCR-B face as the EAN decorators, and for a symbol that asks for it closes
the bearer frame — a band above the body and a band below it.  The digits of
such a symbol go under the frame and never over its vertical bars: they are
spread across the room between them.  Otherwise the digits are spread edge to
edge across the width the bars occupy, the quiet zone left clean, and one
size serves all of them.  The human readable text of this symbology is left
to the application, so it comes only when `hri` is asked for.

```erlang
1> Symbol = itf_14:encode(<<"00000000000000">>).
{165,1,<<1,1,1,1,1,0,...>>,#{text => <<"00000000000000">>, bearer_zone => 5}}
2> {W, H, Samples} = itf_14_decor:paint(Symbol, #{scale => 4, hri => true}).
3> png:save_rgb("itf14.png", W, H, Samples).
ok
```

| setting      | values                              | default         |
|--------------|-------------------------------------|-----------------|
| `scale`      | pixels per module                   | 4               |
| `bar_height` | the body of the bars, in modules    | 30              |
| `bearer`     | modules in the horizontal bands, or `auto` | `auto`   |
| `background` | `{R, G, B}`                         | `{255,255,255}` |
| `foreground` | `{R, G, B}`                         | `{0, 0, 0}`     |
| `hri`        | the digits under the bars           | false           |

`bearer` names the thickness of the two horizontal bands, the frame GS1
5.3.2.4 asks for: 4.83 millimetre for a printing plate, at least twice the
narrow bar where there is no plate.  `auto` takes the thickness from the map
of the symbol, which is five modules for an ITF-14.  The vertical bars come
from the row of the coder and keep their own width.

| the standard 2 of 5 | the interleaved 2 of 5 | the ITF-14 with its bearer bars |
|---------------------|------------------------|---------------------------------|
| ![std](docs/std_2_of_5_decor_default.png) | ![interl](docs/interl_2_of_5_decor_default.png) | ![itf_14](docs/itf_14_decor_default.png) |

## The decoration of a code 128

`code128` answers with one row of modules and a map carrying the text the
bars spell; the check character closes the bars and is not part of that text.
`code128_decor` hands the row to the same engine the 2 of 5 decorators use,
`itf_decor`, with the same settings and the same defaults — except `bearer`,
which a code 128 refuses: the bands belong to a symbol with a bearer zone, and
a code 128 has none.  The bars are the dark of the picture, so a foreground
lighter than the background is refused too.

The human readable text of a code 128 is its text, letters included, and the
OCR-B face of the engine carries the printable characters of Latin-1 — the
digits, letters, punctuation and accents — on one baseline.  A character the
face has no glyph for, a control character of the code, is left out, and a
text made only of them leaves the bars alone.  The height of the text follows
the band its glyphs cover, so a `p` or a comma grows the line downward and
nothing else; the text never grows past half the height of the bars, which a
symbol of one or two characters would otherwise ask for.

The coder also picks the code set on its own, and a run of digits is taken by
set C, which carries two of them in one character: four digits in a row or more
open set C, the switch standing before the first digit of an even run and after
the first digit of an odd one, as the rules of minimization of the symbology
say.  A character which only the other set of the two reads, with the text of
this set on both sides of it, is moved by Shift instead of a switch of the set,
which would have to be paid back.  The text below the bars is the text itself,
never the switches.

```erlang
1> Symbol = code128:encode(<<"Order 12345">>).
{165,1,<<0,52,...>>,#{text => <<"Order 12345">>}}
2> {W, H, Samples} = code128_decor:paint(Symbol, #{scale => 4, hri => true}).
3> png:save_rgb("code128.png", W, H, Samples).
ok
```

| a code 128, bars only | the same with its digits | the whole text it carries |
|-----------------------|--------------------------|---------------------------|
| ![plain](docs/code128_decor_default.png) | ![digits](docs/code128_decor_digits.png) | ![text](docs/code128_decor_text.png) |

The text of a code 128 is read as ISO/IEC 8859-1, one byte per character, which
is what the symbology reaches: its code sets carry the 128 characters of ASCII,
DEL included, and the extension symbol FNC4 lifts the character which follows it
into the upper half of Latin-1 — the whole of it, 128..255.  The coder inserts
that symbol itself, and chooses the code set which reaches the character: set B
reads the 160..255 of it, set A the 128..223.  A single FNC4 lifts the one
character after it; two of them in a row lift every character which follows,
until the next pair of them, and the coder takes that way for a run of three
high characters at the end of the text or five anywhere else, where the pair
pays for itself.  Only
a text which is not a binary, or an empty one, has no symbol of its own; the
coder answers with `incorrect_text` for those.  The face of the decorator draws
the characters of the upper half as well; the controls 128..159 have no glyph
and are left out of the text below the bars.

```erlang
1> code128:encode(<<"Preis: 12,95 ", 252>>).
{220,1,<<0,52,...>>,#{text => <<"Preis: 12,95 ", 252>>}}
```

| a code 128 of Latin-1 text |
|----------------------------|
| ![latin-1](docs/code128_decor_latin1.png) |

The second argument says which format the message follows.  `gs1' is the format
of GS1, where the reserved character FNC1 takes the first position of the
message; `{aim, Indicator}' is the format of AIM Global, where FNC1 takes the
second one and the indicator before it — two digits or one letter — names the
application.  A message of a format may carry GS, byte 29, between its fields:
the coder puts FNC1 in its place, and the text the map reports keeps the GS,
which is what a decoder gives back for that character.  A message of GS1 is
made of the characters of ISO/IEC 646 — the format reserves the extension
symbol which lifts a character into the upper half of Latin-1, and does not
let an application use it; the coder answers with `{invalid_character, Byte}'
for a byte of 128 and above.  A message of the AIM format stays a plain code
128 and reaches the whole of Latin-1 as any other one.  The map also carries the
identifier of the symbology, `]C0', `]C1' or `]C2', whose modifier tells the
three apart.  `quiet_zone_size' is the width of the free band on each hand, ten
modules by default and never less, which is what the symbology asks for.

```erlang
1> code128:encode(<<"010950600013476", 29, "21ABC123">>, #{format => gs1}).
{264,1,<<0,52,...>>,#{text => <<"010950600013476", 29, "21ABC123">>,
                      symbology_identifier => "]C1"}}
```

## The ECI numbers

| ECI  | the bytes mean               | note                                        |
|------|------------------------------|---------------------------------------------|
| 0    | the encoder's default set    | the old GLI 0, not for new applications     |
| 1    | the old GLI 1 set            | the same, kept for old readers              |
| 2    | CP437                        | the preferred form of the old GLI 0         |
| 3    | ISO/IEC 8859-1 (Latin-1)     | the default of both coders, needs no header |
| 4    | ISO/IEC 8859-2 (Latin-2)     |                                             |
| 5    | ISO/IEC 8859-3 (Latin-3)     |                                             |
| 6    | ISO/IEC 8859-4 (Latin-4)     |                                             |
| 7    | ISO/IEC 8859-5 (Cyrillic)    |                                             |
| 8    | ISO/IEC 8859-6 (Arabic)      |                                             |
| 9    | ISO/IEC 8859-7 (Greek)       |                                             |
| 10   | ISO/IEC 8859-8 (Hebrew)      |                                             |
| 11   | ISO/IEC 8859-9 (Latin-5)     |                                             |
| 12   | ISO/IEC 8859-10 (Latin-6)    |                                             |
| 13   | ISO/IEC 8859-11 (Thai)       |                                             |
| 15   | ISO/IEC 8859-13 (Latin-7)    |                                             |
| 16   | ISO/IEC 8859-14 (Latin-8)    |                                             |
| 17   | ISO/IEC 8859-15 (Latin-9)    |                                             |
| 18   | ISO/IEC 8859-16 (Latin-10)   |                                             |
| 20   | Shift JIS                    |                                             |
| 21   | Windows-1250                 |                                             |
| 22   | Windows-1251                 | the Cyrillic a Windows reader expects       |
| 23   | Windows-1252                 |                                             |
| 24   | Windows-1256 (Arabic)        |                                             |
| 25   | UTF-16, big endian           |                                             |
| 26   | UTF-8                        | the number to name for a UTF-8 text         |
| 27   | ISO/IEC 646 (US-ASCII)       |                                             |
| 28   | Big5                         |                                             |
| 29   | GB/T 2312                    |                                             |
| 30   | KS X 1001                    |                                             |
| 31   | GBK                          |                                             |
| 32   | GB 18030                     |                                             |
| 33   | UTF-16, little endian        |                                             |
| 34   | UTF-32, big endian           |                                             |
| 35   | UTF-32                       |                                             |

## Tests

```bash
rebar3 ct        # run the test suites
rebar3 cover     # run them and report the coverage
```

One suite checks what every code promises: the size of the picture it
produces, the file built from it, and the answer it gives to a text it
cannot encode.  The details of each code — its tables, its error
correction, its masks — are checked in the suites of that code itself.

## License

This project is licensed under the MIT License — see the
[LICENSE](LICENSE) file for details.

