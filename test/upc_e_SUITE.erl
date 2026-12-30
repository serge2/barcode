-module(upc_e_SUITE).

%% The contract of the UPC-E coder: a whole GTIN-12 goes in, the six digits
%% the symbology keeps come out, and the number of the rule that dropped the
%% zeros is reported with them.  The four numbers of the examples of 4.2.3.4.2
%% are the heart of the suite: the standard itself says which digits survive
%% and which rule did it.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_four_examples_of_the_standard/1,
         the_text_of_the_symbol/1,
         the_symbol_is_51_modules_wide_between_quiet_zones/1,
         the_number_system_of_a_upc_e_symbol_is_zero/1,
         a_wrong_check_digit_is_refused/1,
         a_number_the_rules_do_not_reach_is_refused/1,
         a_number_of_the_wrong_shape_is_refused/1]).

-spec all() -> [atom()].
all() -> [the_four_examples_of_the_standard,
          the_text_of_the_symbol,
          the_symbol_is_51_modules_wide_between_quiet_zones,
          the_number_system_of_a_upc_e_symbol_is_zero,
          a_wrong_check_digit_is_refused,
          a_number_the_rules_do_not_reach_is_refused,
          a_number_of_the_wrong_shape_is_refused].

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

%%% ===================================================================
%%% The dropping of the zeros
%%% ===================================================================

%% The four examples of 4.2.3.4.2: the number in, the six digits the standard
%% prints for it, and the rule it names.
the_four_examples_of_the_standard(_Config) ->
    [?assertEqual({<<"123455">>, rule_a}, kept(upc_e:encode(<<"012345000058">>))),
     ?assertEqual({<<"456784">>, rule_b}, kept(upc_e:encode(<<"045670000080">>))),
     ?assertEqual({<<"345670">>, rule_c}, kept(upc_e:encode(<<"034000005673">>))),
     ?assertEqual({<<"984753">>, rule_d}, kept(upc_e:encode(<<"098400000751">>)))].

%% The human readable text of the symbology: the zero of the number system,
%% the six digits of the symbol and the check digit.  The whole number is
%% reported beside it, so a caller can see what was dropped.
the_text_of_the_symbol(_Config) ->
    #{info := #{text := Text, number := Number}} = upc_e:encode(<<"045670000080">>),
    ?assertEqual(<<"04567840">>, Text),
    ?assertEqual(<<"045670000080">>, Number).

%% The bars of a UPC-E symbol are 51 modules: the start guard of three, six
%% digits of seven and the special guard of six.  With the quiet zone of nine
%% modules on each hand the symbol is 69 modules wide (4.3.4).
the_symbol_is_51_modules_wide_between_quiet_zones(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap} =
        upc_e:encode(<<"012345000058">>),
    ?assertEqual({69, 2}, {Width, Height}),
    ?assertEqual(69 * 2, bit_size(Bitmap)),
    <<Body:69/bitstring, Guards:69/bitstring>> = Bitmap,
    %% The bars fill the 51 modules between the quiet zones, and nothing else
    %% of the row is dark.
    Bits = [B || <<B:1>> <= Body],
    Dark = [M || {M, B} <- lists:zip(lists:seq(0, 68), Bits), B =:= 1],
    ?assertEqual({9, 59}, {hd(Dark), lists:last(Dark)}),
    ?assertEqual(51, lists:last(Dark) - hd(Dark) + 1),
    %% Only the two guards reach below the body: the start of three modules
    %% and the special guard of six, with nothing between them.
    ?assertEqual([lists:seq(9, 11), lists:seq(54, 59)],
                 runs_of(Guards)).

%%% ===================================================================
%%% The refusals
%%% ===================================================================

%% A UPC-E symbol carries the zero of the number system in implicit form, so
%% a number that begins with anything else cannot be written in it at all.
the_number_system_of_a_upc_e_symbol_is_zero(_Config) ->
    ?assertError({invalid_number_system, 4}, upc_e:encode(<<"401234500005">>)).

%% The check digit closes the number and is carried by the choice of the
%% number sets; a number whose check digit does not follow its digits is
%% refused rather than written with the wrong sets.
a_wrong_check_digit_is_refused(_Config) ->
    ?assertError({invalid_check_digit, <<"012345000059">>},
                 upc_e:encode(<<"012345000059">>)).

%% The rules of 4.2.3.4.2 reach only the numbers with a run of four or five
%% zeros at the places they name.  A number without such a run has no UPC-E
%% symbol, and the coder says so instead of writing something the reader
%% would unfold into a different number.
a_number_the_rules_do_not_reach_is_refused(_Config) ->
    ?assertError(not_compressible, upc_e:encode(<<"012345678905">>)),
    ?assertError(not_compressible, upc_e:encode(<<"001234567802">>)).

%% The number is twelve digits of data, no more and no less, and nothing but
%% digits.
a_number_of_the_wrong_shape_is_refused(_Config) ->
    ?assertError(incorrect_text, upc_e:encode(<<"01234500005">>)),
    ?assertError(incorrect_text, upc_e:encode(<<"0123450000588">>)),
    ?assertError(incorrect_text, upc_e:encode(<<"0123450000A8">>)),
    ?assertError(incorrect_text, upc_e:encode(<<>>)).

%%% ===================================================================
%%% The helpers
%%% ===================================================================

%% The six digits of the symbol and the rule that gave them.
kept(#{info := #{text := Text, rule := Rule}}) ->
    {binary:part(Text, 1, 6), Rule}.

%% The runs of 1s of a row of modules, each as the list of the modules it
%% covers.
runs_of(Row) ->
    runs_of([B || <<B:1>> <= Row], 0, [], []).

runs_of([1 | Rest], I, Cur, Acc) ->
    runs_of(Rest, I + 1, [I | Cur], Acc);
runs_of([0 | Rest], I, [], Acc) ->
    runs_of(Rest, I + 1, [], Acc);
runs_of([0 | Rest], I, Cur, Acc) ->
    runs_of(Rest, I + 1, [], [lists:reverse(Cur) | Acc]);
runs_of([], _I, [], Acc) ->
    lists:reverse(Acc);
runs_of([], _I, Cur, Acc) ->
    lists:reverse([lists:reverse(Cur) | Acc]).
