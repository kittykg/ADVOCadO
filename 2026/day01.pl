% nvim: set syntax=prolog

% AoC 2026 Day 1

:- use_module(library(clpfd)).
:- consult('../helper.pl').

task_(Order, K) :-
    open('input_01', read, Stream),
    read_number_file(Stream, L),
    get_counter_trie(L, CT),
    get_trie_vals(CT, Vals),
    sort(0, Order, Vals, [V1, V2, V3|_]), !,
    get_trie_items(CT, Items),
    member((K1, V1), Items),
    member((K2, V2), Items),
    member((K3, V3), Items),
    K1 =\= K2, K1 =\= K3, K2 =\= K3, !,
    K #= K1 * K2 * K3.

task_1(K) :- task_(@>=, K).
task_2(K) :- task_(@=<, K).