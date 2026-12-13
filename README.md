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

```bash
rebar3 shell
```

```erlang
%% a code128 symbol of a text, as a bitmap of 198 by 30 modules
1> bar_code128:encode(<<"Hello, world!">>, #{}).
{198,30,<<0,52,...>>}

%% painted into a png file
3> {W,H,B} = bar_code128:encode(<<"Hello, world!">>, #{}),
3> png:save("code128.png", W, H, B, grayscale, 1).
ok
```

A code that has settings takes them in the map:

```erlang
{W,H,B} = bar_qrcode:encode(<<"123456">>, #{ecc_level => l}).
```

Settings of the QR code
-----------------------

| setting           | values                 | default                        |
|-------------------|------------------------|--------------------------------|
| `ecc_level`       | `l`, `m`, `q`, `h`     | `h`                            |
| `version`         | 1..40                  | the smallest version that fits |
| `quiet_zone_size` | modules, 0 and up      | 4                              |

The version of a QR code and its error correction level are chosen as
follows:

- you name neither — the strongest protection, in the smallest code that
  still fits the text;
- you name the protection only — the smallest code that fits it;
- you name the size only — the best protection that still fits the text
  into that size;
- you name both — both are used.  The size is never quietly increased:
  if the text does not fit, that is reported instead.

Other codes have no settings yet.

When the text does not fit or cannot be encoded
-----------------------------------------------

A code reports the problem as an error.  The linear codes answer with
`incorrect_text`.  The QR code names itself and the reason:

```erlang
{qrcode, {invalid_option, ecc_level, x}}   % a setting has a bad value
{qrcode, {too_much_data, 2, l}}            % the text is longer than the
                                           % chosen code can carry
```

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
