% nvim: set syntax=prolog

% AoC 2026 Day 4

:- use_module(library(clpfd)).
:- consult('../helper.pl').
:- ['input_04_1.pl'].
:- ['input_04_2.pl'].

match([], []).
match(S, []) :- is_list(S), !.
match([S|L1], [S|L2]) :- match(L1, L2), !.
match([_|L1], [m|L2]) :- match(L1, L2), !.
match([m|L1], [_|L2]) :- match(L1, L2), !.

replace(L, [], L).
replace([A|L1], [m|L2], [A|L4]) :- replace(L1, L2, L4), !.
replace([m|L1], [A|L2], [A|L4]) :- replace(L1, L2, L4), !.
replace([A|L1], [A|L2], [A|L4]) :- replace(L1, L2, L4), !.

aux(P, L) :- match(P, L), !.
aux(P, L) :-
    length(P, LenP),
    append(P2, P3, L),
    length(P2, LenP), !,
    match(P, P2), !,
    replace(P, P2, NewP), !,
    aux(NewP, P3), !.

task_(L, N) :-
    N #> 0, !,
    append(P, R, L),
    length(P, N),
    aux(P, R), !.

task_1_([], 0).
task_1_([S|L], Res) :-
    task_(S, N),
    task_1_(L, Res2),
    Res #= Res2 + N.

task_1(Res) :-
    input_1(Input),
    task_1_(Input, Res).
task_2(Res) :-
    input_2(Input),
    task_(Input, Res).
