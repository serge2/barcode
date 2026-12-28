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
         the_latin_1_of_the_symbol/1,
         the_high_characters_are_lifted_by_fnc4/1,
         the_digits_are_taken_by_set_c/1,
         the_long_run_of_high_characters_is_lifted_once/1,
         the_single_character_is_moved_by_shift/1,
         the_format_of_the_symbol/1,
         the_format_refuses/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          the_text_of_the_symbol,
          incorrect_text,
          the_latin_1_of_the_symbol,
          the_high_characters_are_lifted_by_fnc4,
          the_digits_are_taken_by_set_c,
          the_long_run_of_high_characters_is_lifted_once,
          the_single_character_is_moved_by_shift,
          the_format_of_the_symbol,
          the_format_refuses].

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
              #{width := ReportedWidth, height := ReportedHeight, bitmap := Bitmap, info := _} = code128:encode(Text),
              ?assertEqual({Width, 1}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width, bit_size(Bitmap))
      end,
      accepted()).

%% The map of the symbol carries the text the bars spell, character for
%% character; the check character closes the bars and is not part of the text.
the_text_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, _Width}) ->
              #{width := _, height := _, bitmap := _, info := Info} = code128:encode(Text),
              ?assertEqual(Text, maps:get(text, Info))
      end,
      accepted()).

%% The coder refuses a text it cannot read at all — a charlist, since the map
%% would carry a list instead of text — and an empty one, the symbology having
%% no symbol for a text of no characters (4.2 c).  Nothing else is refused: the
%% symbology carries the 128 characters of ASCII and, through FNC4, the whole
%% upper half of Latin-1, 128..255 (4.1 a) 2), 4.3.4.2 d), appendix F), so
%% every byte of a binary is a character of it.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, code128:encode("Hello, world!")),
    ?assertException(error, incorrect_text, code128:encode(<<>>)),
    lists:foreach(
      fun(Byte) ->
              #{width := _, height := _, bitmap := _, info := Info} = code128:encode(<<Byte>>),
              ?assertEqual(<<Byte>>, maps:get(text, Info))
      end,
      lists:seq(0, 255)).

%% The upper half of Latin-1 is reached with FNC4: one symbol per character,
%% or a pair of them opening a latch over a run of three at the end of the
%% text.  The width of a symbol of high characters grows accordingly over the
%% width of the same text in ASCII.  The start,
%% the check character and the stop are counted once, as the symbology gives
%% them.  The text
%% of the map comes back byte for byte, the coder having read the binary as
%% Latin-1 and not as UTF-8.
the_latin_1_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, Width}) ->
              #{width := ReportedWidth, height := 1, bitmap := Bitmap, info := Info} = code128:encode(Text),
              ?assertEqual({Width, bit_size(Bitmap)}, {ReportedWidth, ReportedWidth}),
              ?assertEqual(Text, maps:get(text, Info))
      end,
      latin_1()),
    %% the same letters as ASCII, a pair of FNC4 lifting the last three of them
    #{width := AsciiWidth, height := _, bitmap := _, info := _} = code128:encode(<<"AOu">>),
    #{width := HighWidth, height := _, bitmap := _, info := _} = code128:encode(<<196,214,220>>),
    ?assertEqual(AsciiWidth + 2 * 11, HighWidth).

%% The pair of symbols which lifts a character into the upper half of Latin-1,
%% read straight off the bars.  The patterns are the ones the table of the
%% symbology gives: value 104 is Start Code B, 100 in set B is FNC4 — the value
%% 101 there would be the switch to set A, and the symbol of that switch,
%% 11101011110, must not appear — 36 is the character the set reads 128 lower,
%% and 70 is the check character the weighted sum gives, FNC4 counting as the
%% first symbol, like any other one.
%% A run of characters of the upper half is lifted once for all of them when
%% the run is long enough to pay for the pair of FNC4 which opens it and, when
%% the text goes on, the pair which closes it (4.3.4.2 d)).  Three characters
%% at the end of the text and five in the middle are the shortest runs worth
%% the latch; a shorter one pays FNC4 for every character, as before.
the_long_run_of_high_characters_is_lifted_once(_Config) ->
    lists:foreach(
      fun({Text, Symbols}) ->
              #{width := Width, height := _, bitmap := _, info := _} = code128:encode(Text),
              ?assertEqual(11 * Symbols + 13 + 20, Width)
      end,
      [{list_to_binary(lists:duplicate(3, 200)), 1 + 2 + 3 + 1},
       {list_to_binary(lists:duplicate(2, 200)), 1 + 4 + 1},
       {list_to_binary(lists:duplicate(40, 200)), 1 + 2 + 40 + 1},
       %% in the middle of an ASCII text the closing pair has to stand too
       {<<"abc", (list_to_binary(lists:duplicate(4, 200)))/binary, "abc">>, 1 + 8 + 6 + 1},
       {<<"abc", (list_to_binary(lists:duplicate(5, 200)))/binary, "abc">>, 1 + 3 + 2 + 5 + 2 + 3 + 1}]).

the_high_characters_are_lifted_by_fnc4(_Config) ->
    #{width := _, height := _, bitmap := Bitmap, info := _} = code128:encode(<<196>>),
    ?assertEqual(<<0:10, 2#11010010000:11, 2#10111101110:11, 2#10110001000:11,
                   2#10110000100:11, 2#1100011101011:13, 0:10>>,
                 Bitmap).

%% The rules of minimization of the symbology (appendix E): a run of four
%% digits or more is taken by set C, which carries two digits in one character.
%% The widths are the ones the symbology gives — a start, the characters of the
%% text with the switches, the check character and a stop of thirteen modules,
%% with the quiet zone of ten on each hand — so a change of the rules of the
%% coder shows up here as a failure.
the_digits_are_taken_by_set_c(_Config) ->
    lists:foreach(
      fun({Text, Characters}) ->
              #{width := ReportedWidth, height := 1, bitmap := Bitmap, info := _} = code128:encode(Text),
              ?assertEqual(11 * Characters + 13 + 20, ReportedWidth),
              ?assertEqual(ReportedWidth, bit_size(Bitmap))
      end,
      [{<<"123456">>, 5},        % Start C and three pairs, no switch at all
       {<<"12345">>, 6},         % an odd run: Start C, then a switch before the last digit
       {<<"abc1234def">>, 12},   % Code C before the run, Code B after it
       {<<"abc12345def">>, 13},  % the first digit stays in set B, Code C follows it
       {<<"Order 12345">>, 12}]),% the run closes the text, nothing switches back
    %% three digits are not worth the switch into set C and the one out of it
    #{width := Width, height := _, bitmap := _, info := _} = code128:encode(<<"abc123def">>),
    ?assertEqual(11 * 11 + 13 + 20, Width).

%% The patterns of Shift, of the switch to set A and of the switch to set B,
%% as the table of the symbology gives them.
%% The pattern of FNC1, value 102, and of Start C, value 105.
-define(FNC1, 2#11110101110).
-define(START_C, 2#11010011100).
-define(SHIFT, 2#11110100010).
-define(CODE_A, 2#11101011110).
-define(CODE_B, 2#10111101110).

%% The rules of minimization of the symbology, appendix E, 4 a) and 5 a): a
%% character which only the other set reads, surrounded by characters of this
%% one, is moved by Shift — the symbol of value 98, 11110100010 — and the
%% switch of the set, 11101011110 for set A, is not paid for.  Two such
%% characters in a row are more than Shift moves, and there the set does
%% switch.
the_single_character_is_moved_by_shift(_Config) ->
    lists:foreach(
      fun({Text, Characters, Shift, Switch, Back}) ->
              #{width := ReportedWidth, height := _, bitmap := Bitmap, info := _} = code128:encode(Text),
              ?assertEqual(11 * Characters + 13 + 20, ReportedWidth),
              ?assertEqual(Shift, carries(Bitmap, ?SHIFT)),
              ?assertEqual(Switch, carries(Bitmap, ?CODE_A)),
              ?assertEqual(Back, carries(Bitmap, ?CODE_B))
      end,
      [{<<"abc", 1, "def">>, 10, true, false, false},
       {<<"abc", 1, 2, "def">>, 12, false, true, true},
       %% the text opens in set A, the switch to set B stands in the middle,
       %% and Shift carries the single control character back to set A
       {<<"ABC", 1, "abc", 2, "ABC">>, 15, true, false, true}]).

%% The formats of appendix B: the first position after the start is reserved
%% for GS1, the second one for AIM, and the GS between the fields of a message
%% of a format stands in the symbol as FNC1, the symbol of value 102.  The
%% identifier of the symbology of appendix C tells the two apart by its
%% modifier, and the text of the symbol keeps the GS, which is what a decoder
%% reports for that FNC1 (B.3).
the_format_of_the_symbol(_Config) ->
    #{width := Width, height := _, bitmap := Bitmap, info := Info} =
        code128:encode(<<"010950600013476", 29, "21ABC123">>, #{format => gs1}),
    ?assertEqual(11 * 21 + 13 + 20, Width),
    ?assertEqual("]C1", maps:get(symbology_identifier, Info)),
    ?assertEqual(<<"010950600013476", 29, "21ABC123">>, maps:get(text, Info)),
    ?assert(carries(Bitmap, ?FNC1)),
    %% the indicator of AIM stands before FNC1, and two digits of it are one
    %% symbol of set C, which the symbol therefore starts in
    #{width := AimWidth, height := _, bitmap := AimBitmap, info := AimInfo} = code128:encode(<<"serial">>, #{format => {aim, <<"42">>}}),
    ?assertEqual(11 * 11 + 13 + 20, AimWidth),
    ?assertEqual("]C2", maps:get(symbology_identifier, AimInfo)),
    ?assertEqual(<<"42serial">>, maps:get(text, AimInfo)),
    ?assert(carries(AimBitmap, ?START_C)),
    ?assert(carries(AimBitmap, ?FNC1)),
    %% the message of GS1 speaks the characters of ISO/IEC 646, the format
    %% having reserved the extension symbol; a message of AIM is a plain code
    %% 128 and reaches the whole of Latin-1
    ?assertMatch(#{width := _, height := 1, bitmap := _, info := _}, code128:encode(<<"serial ", 228>>, #{format => {aim, <<"42">>}})),
    %% the free band is a setting, the symbology only gives its minimum
    #{width := QuietWidth, height := _, bitmap := _, info := _} = code128:encode(<<"Hello">>, #{quiet_zone => 12}),
    ?assertEqual(11 * 7 + 13 + 24, QuietWidth).

%% A format has no empty field, and its indicator is what B.2 names: two
%% digits or one letter.
the_format_refuses(_Config) ->
    ?assertException(error, {invalid_message, empty_field},
                     code128:encode(<<>>, #{format => gs1})),
    ?assertException(error, {invalid_message, empty_field},
                     code128:encode(<<29, "010950600013476">>, #{format => gs1})),
    ?assertException(error, {invalid_character, 252},
                     code128:encode(<<"01095060001347", 252>>, #{format => gs1})),
    ?assertException(error, {invalid_indicator, <<"!">>},
                     code128:encode(<<"x">>, #{format => {aim, <<"!">>}})),
    ?assertException(error, {invalid_indicator, <<"423">>},
                     code128:encode(<<"x">>, #{format => {aim, <<"423">>}})),
    ?assertException(error, {invalid_option, quiet_zone, 4},
                     code128:encode(<<"x">>, #{quiet_zone => 4})),
    ?assertException(error, {invalid_option, size, _},
                     code128:encode(<<"x">>, #{size => 1})).

%% Whether a symbol of the given value stands among the symbols of the row:
%% the row is cut into the symbols of eleven modules it is made of, the quiet
%% zones and the stop being left out, and a value is looked for among them.
carries(Bitmap, Value) -> lists:member(Value, symbols(Bitmap)).

symbols(Bitmap) ->
    Bits = lists:nthtail(10, [X || <<X:1>> <= Bitmap]),
    split(lists:sublist(Bits, length(Bits) - 13 - 10)).

split([]) -> [];
split(Bits) -> {Eleven, Rest} = lists:split(11, Bits),
               [value_of(Eleven) | split(Rest)].

value_of(Bits) -> lists:foldl(fun(Bit, Acc) -> Acc * 2 + Bit end, 0, Bits).

%%%===================================================================
%%% The texts of this coder
%%%===================================================================
%% {Text, Width}.  DEL of 127 belongs to set B, which the coder opens for it.
accepted() ->
    [{<<"Hello, world!">>, 198},
     {<<127>>, 11 * (1 + 1 + 1) + 13 + 20}].

%% Texts of the upper half of Latin-1 and their widths: a start, the FNC4 and
%% the character of every letter, the check character and a stop of eleven
%% modules each, thirteen for the stop pattern, and the quiet zone of ten
%% modules on each hand.
latin_1() ->
    [{<<196,214,220>>, 11 * (1 + 5 + 1) + 13 + 20},
     {<<"Preis: 12,95 ", 252>>, 11 * (1 + 15 + 1) + 13 + 20},
     {<<160,161,162,163,164,165>>, 11 * (1 + 8 + 1) + 13 + 20},
     %% the characters 128..223, which set A reaches too: the coder opens
     %% there and does not pay for a switch of the set
     {<<128,159>>, 11 * (1 + 4 + 1) + 13 + 20},
     %% the last character of the half, ÿ of 255, lifted by FNC4 to the value
     %% of DEL in set B — the half ends at 255, not at 254
     {<<255>>, 11 * (1 + 2 + 1) + 13 + 20},
     %% the lower case letters of the upper half, 224..255, which only set B
     %% reads: the coder opens there and stays there
     {<<224,255>>, 11 * (1 + 4 + 1) + 13 + 20}].
