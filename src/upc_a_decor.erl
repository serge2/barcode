-module(upc_a_decor).

%% The decorator of a UPC-A symbol.  The standard places the first digit of
%% the human readable text outside the symbol, to the left of the start
%% guard, and the check digit, the twelfth, outside on the right, to the
%% right of the stop guard; the five digits of the left half sit under the
%% left half, between the start and the center guards, and the five of the
%% right half under the right half, between the center and the stop guards.
%% The two outside digits stand five module widths away from the guard they
%% are next to, and their width is asked not to exceed four modules
%% (GS1 5.2.5).  The decorator keeps both, and since one size serves every
%% digit of the symbol, those four modules set the size of all of them.
%% (https://en.wikipedia.org/wiki/Universal_Product_Code)

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    ean_decor:paint(Symbol, Options,
                    #{left_out => 1, left => 5, right => 5, right_out => 1,
                      left_out_offset => 5, right_out_offset => 5}).