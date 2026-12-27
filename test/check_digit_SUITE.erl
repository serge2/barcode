-module(check_digit_SUITE).

%% The modulo 10 check digit of GS1 7.9, the one that closes an EAN-13, a
%% UPC-A and an ITF-14 alike.  The numbers below are the ones the
%% specification carries, not the ones read back from the coder.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_check_digit_of_a_gtin/1,
         the_weight_of_the_last_digit/1,
         a_number_is_valid_or_not/1]).

-spec all() -> [atom()].
all() -> [the_check_digit_of_a_gtin,
          the_weight_of_the_last_digit,
          a_number_is_valid_or_not].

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

%% The check digit of the numbers the specification carries: an EAN-8, an
%% EAN-13, a UPC-A and a GTIN-14, all closed by the same arithmetic.
the_check_digit_of_a_gtin(_Config) ->
    lists:foreach(
      fun({Digits, Check}) ->
              ?assertEqual(Check, check_digit:compute(digits(Digits)))
      end,
      [{"9638507", 4},
       {"400638133393", 1},
       {"03600029145", 2},
       {"0001234567890", 5},
       {"1234567890123", 1}]).

%% The weight 3 falls on the digit next to the check digit, whatever the
%% length of the number: with one digit it is that digit, with two it is the
%% second one.
the_weight_of_the_last_digit(_Config) ->
    ?assertEqual(5, check_digit:compute([5])),
    ?assertEqual(3, check_digit:compute([1, 2])),
    ?assertEqual(0, check_digit:compute([0])).

%% A number is valid when its last digit is the check digit of the ones
%% before it, and invalid when that digit is off by one.
a_number_is_valid_or_not(_Config) ->
    ?assert(check_digit:valid(digits("4006381333931"))),
    ?assertNot(check_digit:valid(digits("4006381333930"))),
    ?assert(check_digit:valid(digits("00000000000000"))),
    ?assertNot(check_digit:valid(digits("00000000000001"))).

%%%===================================================================
%%% The helpers
%%%===================================================================

-spec digits(string()) -> [0 .. 9].
digits(S) -> [C - $0 || C <- S].
