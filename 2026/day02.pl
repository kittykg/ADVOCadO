% nvim: set syntax=prolog

% AoC 2026 Day 2

:- use_module(library(clpfd)).
:- consult('../helper.pl').
:- ['input_02.pl'].

distance(A, B, D) :-
    nth0(IA, [r, o, y, g, b, v], A),
    nth0(IB, [r, o, y, g, b, v], B),
    IA < IB, !,
    D #= IB - IA.
distance(A, B, D) :-
    nth0(IA, [r, o, y, g, b, v], A),
    nth0(IB, [r, o, y, g, b, v], B),
    D #= 6 + IB - IA, !.

task_1_([_], 0).
task_1_([A, B|L], AccD) :-
    distance(A, B, D),
    task_1_([B|L], X), !,
    AccD #= D + X.

task_1(D) :-
    task_input(Input),
    task_1_([r|Input], D).

task_2_([_], _, _, 0).
task_2_([A, B|L], Keys, Trie, D) :-
    \+ member(B, Keys), !,
    task_2_([A|L], Keys, Trie, D).
task_2_([A, B|L], Keys, Trie, AccD) :-
    distance(A, B, D),
    trie_lookup(Trie, B, V),
    task_2_([B|L], Keys, Trie, X), !,
    AccD #= 6 * (V - 1) + D + X.

task_2(D) :-
    task_input(Input),
    get_counter_trie(Input, CT),
    get_trie_keys(CT, Keys),
    task_2_([r, r, v, b, g, y, o], Keys, CT, D).
