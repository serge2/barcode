-module(ean_13_decor).

%% The decorator of an EAN-13 symbol.  The standard places the first digit of
%% the human readable text outside the symbol, to the left of the start
%% guard; the six digits of the left half sit under the left half, between
%% the start and the center guards, and the six digits of the right half —
%% the check digit included, for it is encoded in the right half — under the
%% right half, between the center and the stop guards.  Nothing is written to
%% the right of the stop guard.
%% (https://en.wikipedia.org/wiki/International_Article_Number)

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    ean_decor:paint(Symbol, Options, #{left_out => 1, left => 6, right => 6, right_out => 0}).