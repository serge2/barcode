-module(code128_SUITE).

%% The contract of one coder, Code 128: the shape of the symbol it reports for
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

%% The shape the coder reports is the shape of the row it made: one row of
%% modules, the height being the business of the decorator.  The number below
%% is the one the symbology gives — a start, thirteen characters, the check
%% character and a stop of eleven modules each, thirteen for the stop pattern,
%% and the quiet zone of ten modules on each hand — not the one read back from
%% the coder, so a change of a module table shows up here as a failure.
symbol_shape(_Config) ->
    lists:foreach(
      fun({Text, Width}) ->
              {ReportedWidth, ReportedHeight, Bitmap, _} = code128:encode(Text),
              ?assertEqual({Width, 1}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width, bit_size(Bitmap))
      end,
      accepted()).

%% The map of the symbol carries the text the bars spell, character for
%% character; the check character closes the bars and is not part of the text.
the_text_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, _Width}) ->
              {_, _, _, Info} = code128:encode(Text),
              ?assertEqual(Text, maps:get(text, Info))
      end,
      accepted()).

%% A text the symbology does not take is refused: the coder does not quietly
%% encode something that looks like the code but says something else.  Here
%% the codepoint is outside the 0..127 charset of the code, and a charlist is
%% refused as well, since the map would carry a list instead of text.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, code128:encode(unicode:characters_to_binary([1060]))),
    ?assertException(error, incorrect_text, code128:encode("Hello, world!")).

%%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Width}.
accepted() ->
    [{<<"Hello, world!">>, 198}].
