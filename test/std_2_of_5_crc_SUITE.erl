-module(std_2_of_5_crc_SUITE).

%% The contract of one coder, standard 2 of 5 with a check digit: the shape of the symbol it reports for
%% a text it takes, the picture its bitmap can be turned into, and the reason
%% it answers with for a text it does not take.  How the bars of the symbol
%% are laid out is the business of the tables of the symbology and is not
%% repeated here.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([symbol_shape/1,
         the_text_of_the_symbol/1,
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          the_text_of_the_symbol,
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

%% The shape the coder reports is the shape of the symbol it made, and the
%% bitmap is exactly as wide and as tall as that shape says.  The numbers
%% below are the ones the symbology gives, not the ones read back from the
%% coder, so a change of a module table shows up here as a failure.
symbol_shape(_Config) ->
    lists:foreach(
      fun({Text, _Check, Width}) ->
              {ReportedWidth, ReportedHeight, Bitmap, _} = std_2_of_5_crc:encode(Text),
              ?assertEqual({Width, 1}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width, bit_size(Bitmap))
      end,
      accepted()).

%% The map carries the text the bars spell: the digits of the input and the
%% check digit drawn from them.
the_text_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, Check, _Width}) ->
              {_, _, _, Info} = std_2_of_5_crc:encode(Text),
              ?assertEqual(<<Text/bits, Check/bits>>, maps:get(text, Info))
      end,
      accepted()).

%% A text the symbology does not take is refused: the coder does not quietly
%% encode something that looks like the code but says something else.  Here
%% the code takes digits only.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, std_2_of_5_crc:encode(<<"12A4">>)).

%%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Check, Width}: the digits, the check digit drawn from them, and the
%% width — eight modules of the start pattern, fourteen for every digit the
%% bars carry, eight of the stop pattern, and the quiet zone of ten modules on
%% each hand of them.
accepted() ->
    [{<<"1234">>, <<"8">>, 106}].
