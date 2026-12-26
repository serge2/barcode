-module(ean_5_SUITE).

%% The contract of one coder, the five-digit add-on symbol: the shape of the
%% symbol it reports, the bars it draws for the digits it takes, and the
%% reason it answers with for a text it does not take.  The bars and the mix
%% of number sets are written out here from the tables of the standard, not
%% read back from the coder.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([symbol_shape/1,
         the_bars_of_the_number_86104/1,
         the_number_sets_follow_table_5_9/1,
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          the_bars_of_the_number_86104,
          the_number_sets_follow_table_5_9,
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

%% The symbol is 59 modules wide and one row tall: seven modules of quiet
%% zone, the four of the add-on guard, the five digits of seven with the two
%% of the delineator between every pair, and five modules of quiet zone (GS1
%% tables 5-4, 5-11 and 5-12).
symbol_shape(_Config) ->
    lists:foreach(
      fun(Text) ->
              {Width, Height, Bitmap, #{text := Text}} = ean_5:encode(Text),
              ?assertEqual({59, 1}, {Width, Height}),
              ?assertEqual(59, bit_size(Bitmap))
      end, [<<"00000">>, <<"86104">>, <<"99999">>]).

%% The bars of the number the standard itself works out in 5.2.2.5.2.  For
%% 86104 the value V is 3, and the row of table 5-9 for V = 3 reads B A A A B.
the_bars_of_the_number_86104(_Config) ->
    {_, _, Bitmap, _} = ean_5:encode(<<"86104">>),
    ?assertEqual(<<0:7, 2#1011:4,
                   2#1001000:7, 2#01:2,
                   2#0101111:7, 2#01:2,
                   2#0011001:7, 2#01:2,
                   2#0001101:7, 2#01:2,
                   2#1011100:7, 0:5>>,
                 Bitmap).

%% Every five-digit number takes the mix of number sets table 5-9 names for
%% its value V, and V is the units digit of three times the sum of the digits
%% in positions one, three and five plus nine times the sum of the other two.
the_number_sets_follow_table_5_9(_Config) ->
    [begin
         Text = list_to_binary(string:pad(integer_to_list(N), 5, leading, $0)),
         {_, _, Bitmap, _} = ean_5:encode(Text),
         <<_:7, _:4, D1:7, _:2, D2:7, _:2, D3:7, _:2, D4:7, _:2, D5:7, _:5>> = Bitmap,
         Digits = digits_of(N),
         ?assertEqual(sets(Digits),
                      [set_of(D, Digit) || {D, Digit} <- lists:zip([D1, D2, D3, D4, D5], Digits)])
     end || N <- lists:seq(0, 999)].

%% A text the symbology does not take is refused.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, ean_5:encode(<<"8610">>)),
    ?assertException(error, incorrect_text, ean_5:encode(<<"861045">>)),
    ?assertException(error, incorrect_text, ean_5:encode(<<"8610X">>)).

%%%===================================================================
%%% The helpers
%%%===================================================================

%% The value V of 5.2.2.5.2 and the row of table 5-9 it names.
-spec sets([non_neg_integer(), ...]) -> [a | b].
sets([D1, D2, D3, D4, D5]) ->
    V = (3 * (D1 + D3 + D5) + 9 * (D2 + D4)) rem 10,
    lists:nth(V + 1, [[b, b, a, a, a], [b, a, b, a, a], [b, a, a, b, a],
                      [b, a, a, a, b], [a, b, b, a, a], [a, a, b, b, a],
                      [a, a, a, b, b], [a, b, a, b, a], [a, b, a, a, b],
                      [a, a, b, a, b]]).

%% The five digits of a number, the leading zeros kept.
-spec digits_of(non_neg_integer()) -> [non_neg_integer(), ...].
digits_of(N) ->
    [N div 10000 rem 10, N div 1000 rem 10, N div 100 rem 10,
     N div 10 rem 10, N rem 10].

%% The set a seven of bars is: set A is the odd parity code of the digit, set
%% B its mirror.
-spec set_of(non_neg_integer(), non_neg_integer()) -> a | b.
set_of(Code, Digit) ->
    A = element(Digit + 1, {2#0001101, 2#0011001, 2#0010011, 2#0111101,
                            2#0100011, 2#0110001, 2#0101111, 2#0111011,
                            2#0110111, 2#0001011}),
    case Code of
        A -> a;
        _ -> b
    end.
