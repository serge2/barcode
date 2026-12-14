-module(barcode_SUITE).

%% The shared part of every coder: what it reports about the symbol it made,
%% and what it does with a text it cannot encode.  The content of the symbols
%% is checked in the suites of the coders themselves (bar_qrcode_SUITE,
%% bar_interl_2_of_5_SUITE, ...), here it is the contract of a coder that is
%% under test.

-include_lib("stdlib/include/assert.hrl").

-export([all/0,
         symbol_shape/1,
         png_of_every_coder/1,
         incorrect_text/1]).

-type barcoder() :: module().

%% A text each coder accepts, and the shape of the symbol it produces.  The
%% widths and the heights are the numbers of the symbology, not the numbers
%% read back from the encoder, so a change of a module table shows up here as
%% a failure.
-spec accepted() -> [{barcoder(), binary(), pos_integer(), pos_integer()}].
accepted() ->
    [{bar_code128,           <<"Hello, world!">>,  198, 30},
     {bar_upc_a,             <<"00012345678">>,     115, 30},
     {bar_ean_13,            <<"000000000000">>,    115, 30},
     {bar_ean_8,             <<"0000000">>,          87, 30},
     {bar_std_2_of_5,        <<"1234">>,             92, 30},
     {bar_std_2_of_5_crc,    <<"1234">>,            106, 30},
     {bar_interl_2_of_5,     <<"1234">>,             65, 30},
     {bar_interl_2_of_5_crc, <<"1234">>,             83, 30},
     {bar_itf_14,            <<"00000000000000">>,  165, 40},
     {bar_pdf417,            <<"Hello">>,           140, 20},
     {bar_qrcode,            <<"123">>,              29, 29}].

%% A text each coder refuses, and the reason it answers with: too short, too
%% long, outside the charset, or out of the capacity of the symbology.
-spec rejected() -> [{barcoder(), binary(), term()}].
rejected() ->
    [{bar_code128,           cyrillic(),            incorrect_text},
     {bar_upc_a,             <<"0001234567">>,      incorrect_text},
     {bar_ean_13,            <<"0000000000000">>,   incorrect_text},
     {bar_ean_8,             <<"000000">>,          incorrect_text},
     {bar_std_2_of_5,        <<"12A4">>,            incorrect_text},
     {bar_std_2_of_5_crc,    <<"12A4">>,            incorrect_text},
     {bar_interl_2_of_5,     <<"12A4">>,            incorrect_text},
     {bar_interl_2_of_5_crc, <<"12A4">>,            incorrect_text},
     {bar_itf_14,            <<"0000000000000">>,   incorrect_text},
     {bar_pdf417,            long_text(),          incorrect_text},
     {bar_qrcode,            binary:copy(<<"1">>, 8000),
                             {too_much_data, h}}].

%% Outside the 0..127 charset of Code 128, built rather than written: the
%% point is its codepoint, not the encoding of this source file.
-spec cyrillic() -> binary().
cyrillic() -> unicode:characters_to_binary([1060]).


-spec long_text() -> binary().
long_text() -> binary:copy(<<"Hello, world! ">>, 200).

-spec all() -> [atom()].
all() -> [symbol_shape, png_of_every_coder, incorrect_text].

%% A coder answers with one symbol, or with the list of the symbols a
%% message is carried by: the QR coder already answers that way, the others
%% will when they learn to split a message.  The contract cases below look at
%% the first symbol of whatever a coder answers.
-spec first(module(), binary()) -> {pos_integer(), pos_integer(), bitstring()}.
first(Coder, Text) ->
    case Coder:encode(Text, #{}) of
        {W, H, Bitmap} -> {W, H, Bitmap};
        [Symbol|_] -> Symbol
    end.


-spec symbol_shape(list()) -> ok.
symbol_shape(_Config) ->
    lists:foreach(
      fun({Coder, Text, Width, Height}) ->
              {ReportedWidth, ReportedHeight, Bitmap} = first(Coder, Text),
              ?assertEqual({Width, Height}, {ReportedWidth, ReportedHeight}),
              %% The bitmap has to be exactly what the reported shape says:
              %% anything else makes the image writer cut rows or invent them.
              ?assertEqual(Width * Height, bit_size(Bitmap))
      end,
      accepted()).

-spec png_of_every_coder(list()) -> ok.
png_of_every_coder(_Config) ->
    lists:foreach(
      fun({Coder, Text, Width, Height}) ->
              {W, H, Bitmap} = first(Coder, Text),
              Png = png:bitmap_to_png(W, H, Bitmap, grayscale, 1),
              ?assertEqual(<<137, 80, 78, 71, 13, 10, 26, 10>>,
                           binary:part(Png, 0, 8)),
              ?assertEqual(<<"IHDR">>, binary:part(Png, 12, 4)),
              ?assertMatch(<<Width:32, Height:32, 1:8, 0:8>>,
                           binary:part(Png, 16, 10))
      end,
      accepted()).

-spec incorrect_text(list()) -> ok.
incorrect_text(_Config) ->
    lists:foreach(
      fun({Coder, Text, Reason}) ->
              ?assertException(error, Reason, Coder:encode(Text, #{}))
      end,
      rejected()).

