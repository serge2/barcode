-module(interl_2_of_5_crc_decor_SUITE).

%% The painting of an interleaved 2 of 5 symbol that carries a check digit:
%% the picture is the one the symbology gives, and the text written under the
%% bars repeats the digits the bars carry, the check digit among them.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_text_carries_the_check_digit/1,
         picture_size/1]).

-spec all() -> [atom()].
all() -> [the_text_carries_the_check_digit,
          picture_size].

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

%% The digits written under the bars are the digits of the bars: for a text of
%% four digits the symbol pads the pair with a leading zero and closes with
%% the check digit, and the text says the same six.
the_text_carries_the_check_digit(_Config) ->
    #{width := _Width, height := 1, bitmap := _Bitmap, info := Info} = interl_2_of_5_crc:encode(<<"0123">>),
    ?assertEqual(6, byte_size(maps:get(text, Info))),
    Scale = 4,
    {ImageWidth, PlainHeight, _} = paint(<<"0123">>, #{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} = paint(<<"0123">>, #{scale => Scale, bar_height => 20,
                                                   hri => true}),
    %% the band one module below the body keeps the digits off the bars, and
    %% below it the six digits of the text carry their ink
    ?assertEqual(binary:copy(<<255, 255, 255>>, ImageWidth),
                 binary:part(Samples, PlainHeight * ImageWidth * 3,
                             ImageWidth * 3)),
    ?assert(TextHeight > PlainHeight + Scale),
    Ink = lists:append(
            [[X || X <- lists:seq(0, ImageWidth - 1),
                   binary:at(Samples, (Y * ImageWidth + X) * 3) < 128]
             || Y <- lists:seq(PlainHeight + 2 * Scale, TextHeight - 1)]),
    ?assert(Ink =/= []).

%% The picture is the row of the symbol scaled, and the text only adds to it.
picture_size(_Config) ->
    #{width := Width, height := _, bitmap := _, info := _} = interl_2_of_5_crc:encode(<<"0123">>),
    Scale = 3,
    {ImageWidth, ImageHeight, Samples} =
        paint(<<"0123">>, #{scale => Scale, bar_height => 20}),
    ?assertEqual(Width * Scale, ImageWidth),
    ?assertEqual(20 * Scale, ImageHeight),
    ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples)).

%%%===================================================================
%%% The helpers
%%%===================================================================

-spec paint(binary(), map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Text, Options) ->
    interl_2_of_5_crc_decor:paint(interl_2_of_5_crc:encode(Text), Options).
