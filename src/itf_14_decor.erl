-module(itf_14_decor).

%% The decorator of an ITF-14 carton symbol.  The coder answers with a single
%% row of modules — the body of the symbol between its quiet zones; this
%% module hands it to `itf_decor', which closes the bearer frame around the
%% row — the two vertical bars at its ends and the horizontal band above the
%% body and the one below it — and writes the human readable digits under the
%% frame, between the vertical bars.  ITF-14 is the symbology that carries
%% bearer bars, so this decorator is the one that tells the engine so.

-export([
         paint/2
        ]).


-spec paint(itf_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    itf_decor:paint(Symbol, Options, true).
