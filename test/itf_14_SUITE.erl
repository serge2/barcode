-module(itf_14_SUITE).

%% The contract of one coder, ITF-14: the row of modules it answers with for a
%% text it takes, and the reason it answers with for a text it does not take.
%% How the bars of the symbol are laid out is the business of the tables of
%% the symbology and is not repeated here.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([symbol_shape/1,
         the_row_of_the_symbol/1,
         the_check_digit_of_the_gtin/1,
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          the_row_of_the_symbol,
          the_check_digit_of_the_gtin,
          incorrect_text].

-spec suite() -> [[]].
suite() -> [].

-spec init_per_suite([tuple()]) -> [tuple()].
init_per_suite(Config) ->
    Config.

-spec end_per_suite([tuple()]) -> term().
end_per_suite(_Config) ->
    ok.

-spec init_per_testcase(atom(), [tuple()]) -> [tuple()].
init_per_testcase(_Case, Config) ->
    Config.

-spec end_per_testcase(atom(), [tuple()]) -> [tuple()].
end_per_testcase(_Case, _Config) ->
    ok.

%%%===================================================================
%%% Test cases
%%%===================================================================

%% The shape the coder reports is the shape of the row it made: fourteen
%% digits make seven pairs of fifteen modules, the start and the stop pattern
%% add nine, the quiet zone ten on each hand, and the bearer bars five on each
%% hand as well.  The numbers below are the ones the symbology gives, not the
%% ones read back from the coder, so a change of a module table shows up here
%% as a failure.
symbol_shape(_Config) ->
    lists:foreach(
      fun({Text, Width}) ->
              {ReportedWidth, ReportedHeight, Bitmap, _} = itf_14:encode(Text),
              ?assertEqual({Width, 1}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width, bit_size(Bitmap))
      end,
      accepted()).

%% The row carries the bearer bars the coder is asked for: five dark modules
%% at each end of it.  Its map names the text the bars spell and the
%% thickness of those bars, which is what the decorator needs to close the
%% frame around the symbol.
the_row_of_the_symbol(_Config) ->
    {Width, 1, Bitmap, Info} = itf_14:encode(<<"00000000000000">>),
    Bits = [Bit || <<Bit:1>> <= Bitmap],
    ?assertEqual(lists:duplicate(5, 1), lists:sublist(Bits, 5)),
    ?assertEqual(lists:duplicate(5, 1), lists:reverse(lists:sublist(lists:reverse(Bits), 5))),
    ?assertEqual(<<"00000000000000">>, maps:get(text, Info)),
    ?assertEqual(5, maps:get(bearer_zone, Info)),
    ?assertEqual(165, Width).

%% The text is a GTIN-14, and the fourteenth digit closes it: the modulo 10
%% of GS1 7.9, weight 3 on the digit next to the check digit.  A number whose
%% check digit does not close is refused, so that no carton leaves the printer
%% with a code a reader rejects.
the_check_digit_of_the_gtin(_Config) ->
    lists:foreach(
      fun({Text, Check}) ->
              {_, _, _, Info} = itf_14:encode(Text),
              ?assertEqual(Text, maps:get(text, Info)),
              ?assertEqual(Check, binary:part(Text, 13, 1))
      end,
      [{<<"00000000000000">>, <<"0">>},
       {<<"12345678901231">>, <<"1">>},
       {<<"98765432109879">>, <<"9">>}]),
    ?assertException(error, {invalid_check_digit, <<"12345678901230">>},
                     itf_14:encode(<<"12345678901230">>)),
    ?assertException(error, {invalid_check_digit, <<"00000000000001">>},
                     itf_14:encode(<<"00000000000001">>)).

%% A text the symbology does not take is refused: the coder does not quietly
%% encode something that looks like the code but says something else.  Here
%% fourteen digits are expected, thirteen were given; a charlist is refused as
%% well, since the map would carry a list instead of text.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, itf_14:encode(<<"0000000000000">>)),
    ?assertException(error, incorrect_text, itf_14:encode("12345678901231")).

%%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Width}.
accepted() ->
    [{<<"00000000000000">>, 165}].
