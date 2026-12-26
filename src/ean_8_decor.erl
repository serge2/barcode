-module(ean_8_decor).

%% The decorator of an EAN-8 symbol.  All eight digits sit under the bars:
%% the four of the left half between the start and the center guards, the
%% four of the right half — the check digit included — between the center
%% and the stop guards.  Nothing is written outside the guards.
%% (https://en.wikipedia.org/wiki/EAN-8)

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    ean_decor:paint(Symbol, Options, #{left_out => 0, left => 4, right => 4, right_out => 0}).