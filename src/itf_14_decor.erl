-module(itf_14_decor).

%% The decorator of an ITF-14 carton symbol.  The coder answers with a single
%% row of modules that already carries the two vertical bearer bars at its
%% ends; this module hands it to `itf_decor', which adds the horizontal bearer
%% band above the body and the one below it and writes the human readable
%% digits under the frame, between the vertical bars.

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    itf_decor:paint(Symbol, Options).
