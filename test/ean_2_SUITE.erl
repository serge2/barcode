-module(ean_2_SUITE).

%% The contract of one coder, the two-digit add-on symbol: the shape of the
%% symbol it reports, the bars it draws for the digits it takes, and the
%% reason it answers with for a text it does not take.  The bars and the mix
%% of number sets are written out here from the tables of the standard, not
%% read back from the coder.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([symbol_shape/1,
         the_bars_of_the_number_54/1,
         the_bars_of_the_four_rows_of_table_5_8/1,
         the_number_sets_follow_table_5_8/1,
         the_number_sets_tell_apart_by_parity/1,
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          the_bars_of_the_number_54,
          the_bars_of_the_four_rows_of_table_5_8,
          the_number_sets_follow_table_5_8,
          the_number_sets_tell_apart_by_parity,
          incorrect_text].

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

%% The symbol is 32 modules wide and one row tall: seven modules of quiet
%% zone, the four of the add-on guard, the two digits of seven with the two of
%% the delineator between them, and five modules of quiet zone (GS1 tables
%% 5-4, 5-11 and 5-12).
symbol_shape(_Config) ->
    lists:foreach(
      fun(Text) ->
              #{width := Width, height := Height, bitmap := Bitmap, info := #{text := Text}} = ean_2:encode(Text),
              ?assertEqual({32, 1}, {Width, Height}),
              ?assertEqual(32, bit_size(Bitmap))
      end, [<<"00">>, <<"54">>, <<"99">>]).

%% The bars of one number, written out module by module.  54 leaves a
%% remainder of 2 upon division by four, so table 5-8 puts its left digit in
%% set B and its right one in set A.  The five of set B is 0111001, the mirror
%% of the 0110001 set A gives it; the four of set A is 0100011.
the_bars_of_the_number_54(_Config) ->
    #{width := _, height := _, bitmap := Bitmap, info := _} = ean_2:encode(<<"54">>),
    ?assertEqual(<<0:7, 2#1011:4, 2#0111001:7, 2#01:2, 2#0100011:7, 0:5>>,
                 Bitmap).

%% The bars of the numbers that step through all four rows of table 5-8, one
%% for each remainder upon four, so that both sets are seen on both hands.
the_bars_of_the_four_rows_of_table_5_8(_Config) ->
    Expected = [{<<"00">>, 2#0001101, 2#0001101},   % A 0, A 0
                {<<"01">>, 2#0001101, 2#0110011},   % A 0, B 1
                {<<"02">>, 2#0100111, 2#0010011},   % B 0, A 2
                {<<"03">>, 2#0100111, 2#0100001}],  % B 0, B 3
    [begin
         #{width := _, height := _, bitmap := Bitmap, info := _} = ean_2:encode(Text),
         <<0:7, 2#1011:4, Left:7, 2#01:2, Right:7, 0:5>> = Bitmap,
         ?assertEqual({ExpectedLeft, ExpectedRight}, {Left, Right})
     end || {Text, ExpectedLeft, ExpectedRight} <- Expected].

%% Every two-digit number takes the mix of number sets table 5-8 gives: the
%% two sevens of the bitmap are the code of the digit in the set the
%% remainder of the number upon four names.
the_number_sets_follow_table_5_8(_Config) ->
    [begin
         Text = list_to_binary(string:pad(integer_to_list(N), 2, leading, $0)),
         #{width := _, height := _, bitmap := Bitmap, info := _} = ean_2:encode(Text),
         <<_:7, _:4, Left:7, _:2, Right:7, _:5>> = Bitmap,
         Digits = [N div 10, N rem 10],
         ?assertEqual(sets(N), [set_of(Left, hd(Digits)), set_of(Right, lists:nth(2, Digits))])
     end || N <- lists:seq(0, 99)].

%% Set A is the odd parity code and set B its mirror, so the count of dark
%% modules separates them: odd in A, even in B.  The complement of A — set C,
%% the code of the right half of an EAN/UPC symbol, which an add-on never uses
%% — keeps the odd parity of A, so a coder that reaches for set C in place of
%% set B falls here even when it names the sets correctly.
the_number_sets_tell_apart_by_parity(_Config) ->
    [begin
         Text = list_to_binary(string:pad(integer_to_list(N), 2, leading, $0)),
         #{width := _, height := _, bitmap := Bitmap, info := _} = ean_2:encode(Text),
         <<_:7, _:4, Left:7, _:2, Right:7, _:5>> = Bitmap,
         ?assertEqual([true, true],
                      [parity_ok(Set, Code) || {Code, Set} <- lists:zip([Left, Right], sets(N))],
                      Text)
     end || N <- lists:seq(0, 99)].

%% A text the symbology does not take is refused.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, ean_2:encode(<<"5">>)),
    ?assertException(error, incorrect_text, ean_2:encode(<<"543">>)),
    ?assertException(error, incorrect_text, ean_2:encode(<<"5X">>)).

%%%===================================================================
%%% The helpers
%%%===================================================================

%% The sets table 5-8 names for a number, as the standard states them.
-spec sets(non_neg_integer()) -> [a | b].
sets(N) ->
    case N rem 4 of
        0 -> [a, a];
        1 -> [a, b];
        2 -> [b, a];
        3 -> [b, b]
    end.

%% The set a seven of bars is.  Both tables are written out here, so that a
%% seven which is neither of them — the complement of set A, for one — is an
%% answer of its own rather than a quiet guess of set B.
-spec set_of(non_neg_integer(), non_neg_integer()) -> a | b.
set_of(Code, Digit) ->
    A = element(Digit + 1, {2#0001101, 2#0011001, 2#0010011, 2#0111101,
                            2#0100011, 2#0110001, 2#0101111, 2#0111011,
                            2#0110111, 2#0001011}),
    B = element(Digit + 1, {2#0100111, 2#0110011, 2#0011011, 2#0100001,
                            2#0011101, 2#0111001, 2#0000101, 2#0010001,
                            2#0001001, 2#0010111}),
    case Code of
        A -> a;
        B -> b;
        Other -> exit({not_a_nor_b, Digit, Other})
    end.

%% Set A carries an odd number of dark modules, set B its mirror an even one.
-spec parity_ok(a | b, non_neg_integer()) -> boolean().
parity_ok(a, Code) ->
    count_dark(Code) rem 2 == 1;

parity_ok(b, Code) ->
    count_dark(Code) rem 2 == 0.

-spec count_dark(non_neg_integer()) -> non_neg_integer().
count_dark(Code) ->
    lists:sum([Code band 1, (Code bsr 1) band 1, (Code bsr 2) band 1,
               (Code bsr 3) band 1, (Code bsr 4) band 1, (Code bsr 5) band 1,
               (Code bsr 6) band 1]).
