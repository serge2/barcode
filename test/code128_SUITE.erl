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
         incorrect_text/1,
         the_latin_1_of_the_symbol/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          the_text_of_the_symbol,
          incorrect_text,
          the_latin_1_of_the_symbol].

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

%% The only text the coder refuses is one it cannot read at all: a charlist,
%% since the map would carry a list instead of text.  Every byte of Latin-1 is
%% a character of the symbology, the upper half through FNC4.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, code128:encode("Hello, world!")).

%% The upper half of Latin-1 is reached with FNC4, which costs one symbol per
%% character: the width of a symbol of high characters grows by the eleven
%% modules of that symbol over the width of the same text in ASCII.  The start,
%% the check character and the stop are counted once, as the symbology gives
%% them.  The text
%% of the map comes back byte for byte, the coder having read the binary as
%% Latin-1 and not as UTF-8.
the_latin_1_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, Width}) ->
              {ReportedWidth, 1, Bitmap, Info} = code128:encode(Text),
              ?assertEqual({Width, bit_size(Bitmap)}, {ReportedWidth, ReportedWidth}),
              ?assertEqual(Text, maps:get(text, Info))
      end,
      latin_1()),
    %% the same letters as ASCII, plus one FNC4 per high character
    {AsciiWidth, _, _, _} = code128:encode(<<"AOu">>),
    {HighWidth, _, _, _} = code128:encode(<<196,214,220>>),
    ?assertEqual(AsciiWidth + 3 * 11, HighWidth).

%%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Width}.
accepted() ->
    [{<<"Hello, world!">>, 198}].

%% Texts of the upper half of Latin-1 and their widths: a start, the FNC4 and
%% the character of every letter, the check character and a stop of eleven
%% modules each, thirteen for the stop pattern, and the quiet zone of ten
%% modules on each hand.
latin_1() ->
    [{<<196,214,220>>, 11 * (1 + 6 + 1) + 13 + 20},
     {<<"Preis: 12,95 ", 252>>, 11 * (1 + 15 + 1) + 13 + 20},
     {<<160,161,162,163,164,165>>, 11 * (1 + 12 + 1) + 13 + 20}].
