barcode
=======

A barcode image generator for Erlang and OTP applications.

You give the library a text and tell it which kind of code you need — a
product EAN-13, a QR code for a link, an ITF-14 for a shipping carton —
and it gives you back a picture of that code: a PNG file, or its bytes
ready to be sent over a network or stored in a database.  The digits a
standard requires to be computed (the check digit of EAN, UPC and the
2-of-5 codes) are computed for you; where a code has choices, such as
the error correction level of a QR code, they are set for you sensibly
and can be set by you explicitly.

Supported codes
---------------

| code            | what it accepts                        |
|-----------------|----------------------------------------|
| `code128`       | any ASCII text, control chars included |
| `upc_a`         | 11 digits, the check digit is added    |
| `ean13`         | 12 digits, the check digit is added    |
| `ean8`          | 7 digits, the check digit is added     |
| `code25std`     | digits, any number                     |
| `code25std_crc` | digits, the check digit is added       |
| `code25i`       | digits, any number                     |
| `code25icrc`    | digits, the check digit is added       |
| `itf14`         | 14 digits, drawn with a bearer zone    |
| `pdf417`        | long text, up to 925 codewords         |
| `qrcode`        | digits, letters and any byte text      |

How to use
----------

The library is a set of coders, one per kind of code, plus a writer of
PNG files.  A coder is asked for a picture of the code and answers with
its size and with the picture itself; the writer turns that into a file.

```erlang
%% a code128 symbol of a text, as a bitmap of 198 by 30 modules
1> bar_code128:encode(<<"Hello, world!">>, #{}).
{198,30,<<0,52,...>>}

%% painted into a png file
3> {W,H,B} = bar_code128:encode(<<"Hello, world!">>, #{}),
3> png:save("code128.png", W, H, B, grayscale, 1).
ok
```

A code that has settings takes them in the map.  A QR code answers with
the list of the symbols its text is carried by — one symbol when the text
fits into one, more than one when it is carried by a set:

```erlang
1> bar_qrcode:encode(<<"123456">>, #{ecc_level => l}).
[{29,29,<<0,12,...>>}]
```

Settings of the QR code
-----------------------

| setting           | values                      | default                        |
|-------------------|-----------------------------|--------------------------------|
| `ecc_level`       | `l`, `m`, `q`, `h`          | `h`                            |
| `version`         | 1..40                       | the smallest version that fits |
| `quiet_zone_size` | modules, 0 and up           | 4                              |
| `structured`      | `true`, `false`             | `false`                        |
| `format`          | `none`, `gs1`, `{aim, Ind}` | `none`                         |
| `eci`             | 0..16777215                 | 3, the interpretation of QR    |

The version of a QR code and its error correction level are chosen as
follows:

- you name neither — the strongest protection, in the smallest code that
  still fits the text;
- you name the protection only — the smallest code that fits it;
- you name the size only — the best protection that still fits the text
  into that size;
- you name both — both are used.  The size is never quietly increased:
  if the text does not fit, that is reported instead.

A single QR symbol holds at most a few hundred characters.  A longer text
is carried by a set of symbols instead: ask for it with
`structured => true` and name the `version`, and the library cuts the
text into the parts a symbol of that size carries and returns them in
their order.  The version has to be named, because otherwise the number
of the symbols would follow from the tables of the library rather than
from what you asked for.

```erlang
%% several symbols of 41 by 41 modules, in the order of the set
Symbols = bar_qrcode:encode(LongText, #{structured => true, version => 4}),
[list(png:save("qr" ++ integer_to_list(N) ++ ".png", W, H, B, grayscale, 1))
 || {N, {W,H,B}} <- lists:zip(lists:seq(1, length(Symbols)), Symbols)].
```

The message of a QR code
------------------------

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

The whole way of the message, from what you give to what you get:

```
what you give                            the settings you name
──────────────────────────────────────    ─────────────────────────────────
{numeric, Bin} | {alphanumeric, Bin} |   format => none | gs1 | {aim, Ind}
{byte, Bin} | {byte, Eci, Bin} |         eci => N        (the interpretation
{auto, Bin}, or a blob divided           of the bytes)   structured => true
at the GS character
                                         version         ecc_level
                 │
                 ▼
  ┌────────────────────────────────────────────────────────────────────┐
  │ the plan: the modes settled (auto is optimized over the character  │
  │ classes), the separators folded into the % and GS data of the      │
  │ segments, the interpretation of every byte segment settled         │
  └────────────────────────────────────────────────────────────────────┘
                 │
                 ▼   cut, when asked, into what one symbol carries
  ┌────────────────────────────────────────────────────────────────────┐
  │ the bits of one symbol:                                            │
  │                                                                    │
  │ [set header] [format marker] [segments]              [term] [pad]  │
  │  20 bits, a   0101 for GS1,    each segment:          ≤ 4   0xEC,  │
  │  set only     1001 + byte      [ECI header?] +        bits  0x11   │
  │               for AIM          mode + count + data                 │
  └────────────────────────────────────────────────────────────────────┘
                 │
                 ▼
  the recovery codes, the matrix of modules, the best of the eight
  masks, the quiet zone
                 │
                 ▼
[{Width, Height, Bitmap}] — one symbol, or the parts of a set
in their order
```

Examples of the modes and their combinations:

```erlang
%% a plain text: one auto segment, the coder chooses the modes
[{W, H, B}] = bar_qrcode:encode(<<"Order 42, ship by Dec 31">>, #{}).

%% the modes you name yourself, mixed in one message
bar_qrcode:encode([{numeric,      <<"4006381333931">>},
                   {alphanumeric, <<"ABC-123">>},
                   {byte,         <<0, 255>>}],
                  #{ecc_level => m}).

%% auto, where the coder switches the mode at a boundary of the classes
bar_qrcode:encode([{auto, <<"AB1234567890AB">>}], #{}).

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
bar_qrcode:encode(<<Gtin/binary, Date/binary, Batch/binary, 16#1D, Serial/binary>>,
                  #{format => gs1}).

%% AIM application specifications: the second position, the mode 1001 and
%% the application indicator — a number 0..99 or a letter of the Latin
%% alphabet, the latter coded as its ASCII value plus 100.  The separators
%% of an AIM message are folded into the data as in GS1
bar_qrcode:encode(<<"AB12", 16#1D, "CD34">>, #{format => {aim, 37}}).

%% the interpretation of the byte data: the default of QR is ECI 3,
%% ISO/IEC 8859-1, and needs no header; a set of the registry is named by
%% its number — ECI 7, for instance, is the Cyrillic set of annex DA of
%% the standard, and the bytes have to be in that set already
bar_qrcode:encode([{byte, CyrillicIn8859_5}], #{eci => 7}).

%% a long GS1 message as a set: every symbol of the set carries the format
%% marker, and the parts agree on the parity byte of the set
bar_qrcode:encode(LongGs1Message, #{format => gs1, structured => true,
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

What the QR coder does, and does not do
---------------------------------------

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
  the interpretation: `#{eci => 26}`, or `{byte, Eci, Data}` for one segment.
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
- Only `encode/2` is a stable interface.  The other exported names exist for
  the test suite, which checks the plan, the bits and the tables of the
  coder one stage at a time, and they may change without notice.

Settings of the PDF417 code
---------------------------

A PDF417 symbol is a rectangle of rows and columns of codewords; the
coder answers with a list of symbols here too, one per symbol of a set.

```erlang
1> bar_pdf417:encode(<<"Hello, world!">>, #{}).
[{191,35,<<0,0,0,...>>}]
```

| setting           | values        | default                              |
|-------------------|---------------|--------------------------------------|
| `ecc_level`       | 0..8          | E.1 for a free matrix; strongest fit for a pinned matrix |
| `rows`            | 3..90         | the smallest that fits               |
| `columns`         | 1..30         | the smallest that fits               |
| `row_height`      | modules, 3..100 | 5                                  |
| `quiet_zone`      | modules, 2..100 | 10                                 |
| `structured`      | `true`, `false` | `false`                            |
| `macro_file_name` | binary        | not written                          |
| `macro_sender`    | binary        | not written                          |
| `macro_addressee` | binary        | not written                          |
| `macro_timestamp` | integer       | not written                          |
| `macro_checksum`  | `true`, `false` | `false`                            |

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

The message of a PDF417 code
----------------------------

A PDF417 message is a list of pieces, each piece carried in one of the
three compaction modes of 5.4.1.1: `text`, `digit` or `byte`.  A bare
binary is one `auto` piece, whose mode the coder chooses itself and
switches inside the piece where that pays; `auto` named explicitly means
the same.

```erlang
%% digits packed three into a codeword, the latch 902 in front of them
bar_pdf417:encode([{digit, <<"1234567890">>}], #{}).

%% bytes under an interpretation: the latch 901, the ECI header of 5.5.3
%% (927 for a number below 1000, 926 and 925 for longer ones), then the
%% bytes themselves
bar_pdf417:encode([{byte, 26, <<"a">>}], #{}).

%% text, the four submodes of 5.4.2 with their latches and shifts
bar_pdf417:encode([{text, <<"Order 42, ship by Dec 31">>}], #{ecc_level => 4}).
```

A piece may name the interpretation of its bytes — `{byte, Eci, Data}`,
where `Eci` is a number of the registry, 0..811799.  The coder writes the
ECI header of table 8 right after the latch of the byte mode; without a
number the bytes are written without any header, which is what the
standard asks for and keeps the symbol small.

A piece may name the interpretation of its bytes — `{byte, Eci, Data}`,
where `Eci` is a number of the registry, 0..811799.  The coder writes the
ECI header of table 8 right after the latch of the byte mode; without a
number the bytes are written without any header, which is what the
standard asks for and keeps the symbol small.

The ECI numbers of the common character sets
--------------------------------------------

The registry is long, and the coder reads no part of it: it writes the
number you gave it as the three sequences of table 8 — `927` followed by
the number for 0..899, `926` and two codewords for 900..810899, `925` and
one more for 810900..811799.  These are the numbers a reader expects for
the sets a document is usually written in:

| ECI  | the bytes mean                | note                                   |
|------|-------------------------------|----------------------------------------|
| 0    | the encoder's default set     | the old GLI 0, not for new applications |
| 1    | the old GLI 1 set             | the same, kept for old readers          |
| 2    | CP437                         | the preferred form of the old GLI 0     |
| 3    | ISO/IEC 8859-1 (Latin-1)      | the default of PDF417, needs no header  |
| 4    | ISO/IEC 8859-2 (Latin-2)     |                                       |
| 5    | ISO/IEC 8859-3 (Latin-3)     |                                       |
| 6    | ISO/IEC 8859-4 (Latin-4)     |                                       |
| 7    | ISO/IEC 8859-5 (Cyrillic)    | annex ДБ.3 of the standard             |
| 8    | ISO/IEC 8859-6 (Arabic)      |                                       |
| 9    | ISO/IEC 8859-7 (Greek)       |                                       |
| 10   | ISO/IEC 8859-8 (Hebrew)      |                                       |
| 11   | ISO/IEC 8859-9 (Latin-5)     |                                       |
| 12   | ISO/IEC 8859-10 (Latin-6)    |                                       |
| 13   | ISO/IEC 8859-11 (Thai)       |                                       |
| 15   | ISO/IEC 8859-13 (Latin-7)    |                                       |
| 16   | ISO/IEC 8859-14 (Latin-8)    |                                       |
| 17   | ISO/IEC 8859-15 (Latin-9)    |                                       |
| 18   | ISO/IEC 8859-16 (Latin-10)   |                                       |
| 20   | Shift JIS                     |                                       |
| 21   | Windows-1250                  |                                       |
| 22   | Windows-1251                  | the Cyrillic a Windows reader expects   |
| 23   | Windows-1252                  |                                       |
| 24   | Windows-1256 (Arabic)         |                                       |
| 25   | UTF-16, big endian            |                                       |
| 26   | UTF-8                         | the number to name for a UTF-8 text     |
| 27   | ISO/IEC 646 (US-ASCII)        |                                       |
| 28   | Big5                          |                                       |
| 29   | GB/T 2312                     |                                       |
| 30   | KS X 1001                     |                                       |
| 31   | GBK                           |                                       |
| 32   | GB 18030                      |                                       |
| 33   | UTF-16, little endian         |                                       |
| 34   | UTF-32, big endian            |                                       |
| 35   | UTF-32                        |                                       |

The bytes themselves are the coder's concern only as bytes: it does not
convert a text from one set to another, and it does not check that the
bytes you gave are legal in the set you named.  A text in UTF-8 is
therefore given as it stands, with the number named:

```erlang
%% a Cyrillic text, read back as UTF-8
bar_pdf417:encode([{byte, 26, unicode:characters_to_binary("Штрих-код")}], #{}).

%% the same text in the Cyrillic of ISO/IEC 8859-5, whose bytes the caller
%% has to provide — the coder does not recode
bar_pdf417:encode([{byte, 7, <<16#C8, 16#E2, 16#E0, 16#D8, 16#E5,
                               16#2D, 16#DA, 16#DE, 16#D4>>}], #{}).
```

A number outside 0..899 costs one codeword more than the short form: the
ECI of UTF-8, 26, is written as the two codewords `927, 26`, while a
number of the upper ranges, 13579 for instance, is written as the three
`926, 14, 79`.

A set of symbols: Macro PDF417
------------------------------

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
Symbols = bar_pdf417:encode(LongText, #{structured => true,
                                        rows => 10, columns => 10}),
[lists:foreach(fun({N, {W,H,B}}) ->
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

| option            | field            | designator |
|-------------------|------------------|------------|
| `macro_file_name` | name of the file | 0          |
| `macro_sender`    | sender           | 3          |
| `macro_addressee` | addressee        | 4          |
| `macro_timestamp` | moment of creation | 2        |
| `macro_checksum`  | CRC-16 of the whole file | 6  |

```erlang
%% a set whose symbols say what file they belong to and who sent it
bar_pdf417:encode([{text, <<"Hello, world!">>}],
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

What the PDF417 coder does, and does not do
-------------------------------------------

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
- Only `encode/2` is a stable interface.  The other exported names exist
  for the test suite, which checks the codewords, the row indicators and
  the control block against the tables of the standard, and they may
  change without notice.

Other codes have no settings yet.

Tests
-----

```bash
rebar3 ct        # run the test suites
rebar3 cover     # run them and report the coverage
```

One suite checks what every code promises: the size of the picture it
produces, the file built from it, and the answer it gives to a text it
cannot encode.  The details of each code — its tables, its error
correction, its masks — are checked in the suites of that code itself.

License
-------

This project is licensed under the MIT License — see the
[LICENSE](LICENSE) file for details.
