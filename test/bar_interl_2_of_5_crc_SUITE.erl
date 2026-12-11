-module(bar_interl_2_of_5_crc_SUITE).
-compile(export_all).

%% Test server callbacks
-export([
    suite/0,
    all/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).


-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-define(HEIGHT, 30).
-define(QUIET_ZONE, 10).

-spec suite() -> [tuple()].
suite() ->
    [{timetrap, {minutes, 1}}].

-spec init_per_suite(Config::[tuple()]) -> NewConfig::[tuple()].
init_per_suite(Config) ->
    Config.

-spec end_per_suite(Config::[tuple()]) -> term().
end_per_suite(_Config) ->
    ok.

-spec init_per_testcase(Case::atom(), Config::[tuple()]) -> NewConfig::[tuple()].
init_per_testcase(_Case, Config) ->
    Config.

-spec end_per_testcase(Case::atom(), Config::[tuple()]) -> term().
end_per_testcase(_Case, _Config) ->
    ok.

-spec all() -> [{group, GroupName::atom()} | TestCase] when TestCase::atom().
all() ->
    [
     test_odd_length_value,
     test_even_length_value,
     test_incorrect_text
    ].

%%--------------------------------------------------------------------
%% TEST CASES
%%--------------------------------------------------------------------

-spec test_odd_length_value(Config::[tuple()]) -> term().
test_odd_length_value(_Config) ->
    %% For odd-length values only the checksum digit is appended to the end
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"0">>, #{}),
                     <<2#101010101110001110001011101:27>>),
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"012">>, #{}),
                     <<2#101010001011101110100010001110001010111011101:45>>),
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"01234">>, #{}),
                     <<2#101010001011101110100010001110001010111010001011101000111011101:63>>),
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"01234567890">>, #{}),
                     <<2#101010001011101110100010001110001010111010001011100010111010111011101000100011101000101110001010001011100011101011101:117>>).


-spec test_even_length_value(Config::[tuple()]) -> term().
test_even_length_value(_Config) ->
    %% Even length gets a leading zero and a trailing checksum digit
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"01">>, #{}),
                     <<2#101010101110001110001011101010100011100011101:45>>),
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"0123">>, #{}),
                     <<2#101010101110001110001011101000101011100011101110001000101011101:63>>),
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"012345">>, #{}),
                     <<2#101010101110001110001011101000101011100011101110100010100011101011101000100011101:81>>),
    assert_pattern(bar_interl_2_of_5_crc:encode(<<"0123456789">>, #{}),
                     <<2#101010101110001110001011101000101011100011101110100010100011101000111000101010001010111000111010001110100011101011101:117>>).

-spec test_incorrect_text(Config::[tuple()]) -> term().
test_incorrect_text(_Config) ->
    % Zero-length text
    ?assertError(incorrect_text, bar_interl_2_of_5_crc:encode(<<>>, #{})),
    % Out of the charset
    ?assertError(incorrect_text, bar_interl_2_of_5_crc:encode(<<"A0123">>, #{})).

%%%===================================================================
%%% Helpers
%%%===================================================================

%% Quiet zone of these coders is 10 modules of zeros on both sides of the
%% bars, and the bitmap is ?HEIGHT copies of a single row.
assert_pattern({Width, Height, Bitmap}, Pattern) ->
    N = bit_size(Pattern),
    ?assertEqual(N + 20, Width),
    ?assertEqual(?HEIGHT, Height),
    ?assertEqual(Height * Width, bit_size(Bitmap)),
    Expected = lists:duplicate(?QUIET_ZONE, 0) ++ bits(Pattern)
               ++ lists:duplicate(?QUIET_ZONE, 0),
    ?assertEqual(lists:duplicate(Height, Expected),
                 [row_bits(Row, Width) || <<Row:Width>> <= Bitmap]).

%% List of the 0/1 values of a bitstring.
bits(Binary) ->
    [Bit || <<Bit:1>> <= Binary].

%% List of the Width most significant bits of an integer.
row_bits(Row, Width) ->
    [ (Row bsr (Width - 1 - I)) band 1 || I <- lists:seq(0, Width - 1)].
