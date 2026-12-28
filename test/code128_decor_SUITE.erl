-module(code128_decor_SUITE).

%% The painting of a code 128 symbol: the size of the picture a scale and a
%% bar height give, the bars themselves, and the text under them — which the
%% OCR-B face draws only when the text has digits to draw.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         the_bars_are_the_symbol/1,
         the_digits_stand_under_the_bars/1,
         the_text_is_never_taller_than_the_bars/1,
         the_size_of_the_text_can_be_named/1,
         the_settings_of_a_symbol_it_has_not_are_refused/1,
         a_text_of_letters_is_drawn/1,
         a_text_of_control_characters_leaves_the_bars_alone/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_text_is_never_taller_than_the_bars,
          the_size_of_the_text_can_be_named,
          the_settings_of_a_symbol_it_has_not_are_refused,
          the_bars_are_the_symbol,
          the_digits_stand_under_the_bars,
          a_text_of_letters_is_drawn,
          a_text_of_control_characters_leaves_the_bars_alone].

-spec suite() -> [[]].
suite() -> [].

-spec init_per_suite([tuple()]) -> [tuple()].
init_per_suite(Config) -> Config.

-spec end_per_suite([tuple()]) -> term().
end_per_suite(_Config) -> ok.

-spec init_per_testcase(atom(), [tuple()]) -> [tuple()].
init_per_testcase(_Case, Config) -> Config.

-spec end_per_testcase(atom(), [tuple()]) -> term().
end_per_testcase(_Case, _Config) -> ok.

%%%===================================================================
%%% Test cases
%%%===================================================================

%% Without the text the picture is the row of the symbol, scaled: as wide as
%% its modules say, as tall as the bar height asks.
picture_size(_Config) ->
    #{width := Width, height := _, bitmap := _, info := _} = code128:encode(<<"12345">>),
    Scale = 3,
    {ImageWidth, ImageHeight, Samples} = paint(<<"12345">>, #{scale => Scale, bar_height => 20}),
    ?assertEqual(Width * Scale, ImageWidth),
    ?assertEqual(20 * Scale, ImageHeight),
    ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples)).

%% Every module of the row becomes a block of `Scale' pixels of its color, and
%% the body repeats that row as many times as the bar height asks.
the_bars_are_the_symbol(_Config) ->
    #{width := _, height := _, bitmap := Bitmap, info := _} = code128:encode(<<"Hello, world!">>),
    Scale = 3,
    {_, ImageHeight, Samples} =
        paint(<<"Hello, world!">>, #{scale => Scale, bar_height => 20,
                                     foreground => {10, 20, 30}, background => {200, 210, 220}}),
    One = iolist_to_binary(
            [lists:duplicate(Scale, if Bit =:= 1 -> <<10, 20, 30>>;
                                      true -> <<200, 210, 220>>
                                   end)
             || <<Bit:1>> <= Bitmap]),
    ?assertEqual(binary:copy(One, ImageHeight), Samples).

%% With the text asked for the picture grows by the digits and the band that
%% keeps them off the bars.
the_digits_stand_under_the_bars(_Config) ->
    Scale = 4,
    {ImageWidth, PlainHeight, Plain} = paint(<<"12345">>, #{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} = paint(<<"12345">>, #{scale => Scale, bar_height => 20,
                                                    hri => true}),
    ?assert(TextHeight > PlainHeight),
    ?assertEqual(Plain, binary:part(Samples, 0, PlainHeight * ImageWidth * 3)),
    ?assertEqual(binary:copy(<<255, 255, 255>>, ImageWidth),
                 binary:part(Samples, PlainHeight * ImageWidth * 3, ImageWidth * 3)),
    Ink = [X || Y <- lists:seq(PlainHeight + Scale, TextHeight - 1),
                X <- lists:seq(0, ImageWidth - 1),
                binary:at(Samples, (Y * ImageWidth + X) * 3) < 128],
    ?assert(Ink =/=[]).

%% The face of the engine carries the printable characters of Latin-1, so the
%% text of a code 128 is drawn as it reads; a control character has no glyph
%% and is left out, and a text made only of them leaves the bars alone.
a_text_of_letters_is_drawn(_Config) ->
    Scale = 4,
    {_, PlainHeight, Plain} = paint(<<"Hello, world!">>, #{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} = paint(<<"Hello, world!">>, #{scale => Scale, bar_height => 20,
                                                            hri => true}),
    ?assert(TextHeight > PlainHeight),
    {ImageWidth, _, _} = paint(<<"Hello, world!">>, #{scale => Scale, bar_height => 20}),
    ?assertEqual(Plain, binary:part(Samples, 0, PlainHeight * ImageWidth * 3)),
    Ink = [X || Y <- lists:seq(PlainHeight, TextHeight - 1),
                X <- lists:seq(0, ImageWidth - 1),
                binary:at(Samples, (Y * ImageWidth + X) * 3) < 128],
    ?assert(Ink =/=[]).

%% The size of the text follows the room its characters have, but a symbol of
%% one or two of them has a wide room and no right to a giant glyph: the band
%% of the text stays under three tenths of the height of the bars.
the_text_is_never_taller_than_the_bars(_Config) ->
    Scale = 4,
    BarHeight = 20 * Scale,
    lists:foreach(fun(Text) ->
        {_, Plain, _} = paint(Text, #{scale => Scale, bar_height => 20}),
        {_, WithText, _} = paint(Text, #{scale => Scale, bar_height => 20, hri => true}),
        ?assert(WithText - Plain =< BarHeight * 3 div 10 + Scale)
    end, [<<"A">>, <<128, 159, 160, 255>>, <<"0123456789">>]).

%% The caller may name the height of the letters, in modules, to bound the
%% auto size: the band of the text stays under the named height, and the
%% width of the symbol guards the text from overflowing it even then.  A size
%% which eats the room a scanner needs — more than half the height of the
%% bars — is refused.
the_size_of_the_text_can_be_named(_Config) ->
    Scale = 4,
    {_, Plain, _} = paint(<<"12">>, #{scale => Scale, bar_height => 20}),
    {_, Auto, _} = paint(<<"12">>, #{scale => Scale, bar_height => 20, hri => true}),
    {_, Small, _} = paint(<<"12">>, #{scale => Scale, bar_height => 20,
                                      hri => true, hri_size => 3}),
    ?assert(Small > Plain),
    ?assert(Small - Plain =< 3 * Scale + Scale),
    %% the auto band of a two-character symbol is taller than the named one
    ?assert(Auto - Plain > Small - Plain),
    %% the width guards a generous size too: ten modules on a symbol of
    %% twenty digits give a band below the named height
    {_, PlainLong, _} = paint(<<"01234567890123456789">>, #{scale => Scale, bar_height => 20}),
    {_, Long, _} = paint(<<"01234567890123456789">>, #{scale => Scale, bar_height => 20,
                                                       hri => true, hri_size => 10}),
    ?assert(Long - PlainLong < 10 * Scale + Scale),
    ?assertException(error, {invalid_option, hri_size, 11},
                     paint(<<"12">>, #{bar_height => 20, hri => true, hri_size => 11})),
    ?assertException(error, {invalid_option, hri_size, 0},
                     paint(<<"12">>, #{hri => true, hri_size => 0})).

%% A setting which asks for something the symbol does not have is refused, not
%% quietly painted over: the bearer bands belong to a symbol with a bearer
%% zone, and the bars are the dark of the picture, never its light.
the_settings_of_a_symbol_it_has_not_are_refused(_Config) ->
    ?assertException(error, {invalid_option, bearer, 3},
                     paint(<<"12345">>, #{bearer => 3})),
    ?assertException(error, {invalid_option, contrast, _},
                     paint(<<"12345">>, #{foreground => {255, 255, 255},
                                          background => {0, 0, 0}})),
    ?assertException(error, {invalid_option, contrast, _},
                     paint(<<"12345">>, #{foreground => {128, 128, 128},
                                          background => {128, 128, 128}})),
    %% a dark gray on a light one is a symbol
    {_W, _H, Samples} = paint(<<"12345">>, #{foreground => {60, 60, 60},
                                             background => {200, 200, 200}}),
    ?assert(lists:member(60, binary_to_list(Samples))).

a_text_of_control_characters_leaves_the_bars_alone(_Config) ->
    Scale = 4,
    {_, PlainHeight, Plain} = paint(<<1, 2, 3>>, #{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} = paint(<<1, 2, 3>>, #{scale => Scale, bar_height => 20,
                                                    hri => true}),
    ?assertEqual(PlainHeight, TextHeight),
    ?assertEqual(Plain, Samples).

%%%===================================================================
%%% The helpers
%%%===================================================================

-spec paint(binary(), map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Text, Options) ->
    code128_decor:paint(code128:encode(Text), Options).
