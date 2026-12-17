:- module(normalizer,
    [ normalize_string/2        % +Raw:string, -Tokens:list(atom)
    , strip_fillers/2           % +Tokens, -Core
    , detokenize/2              % +Tokens, -String
    , is_filler/1               % +Token
    ]).

:- use_module(library(lists)).

% ============================================================
% KNOWLEDGE BASE: Stop words / Fillers
% ============================================================
:- dynamic filler/1.
:- discontiguous normalizer:slang_map/2.
filler(please).
filler(could).
filler(would).
filler(kindly).
filler(just).
filler(yo).
filler(hey).
filler(hi).
% filler(hello).
filler(uh).
filler(um).
filler(like).
filler(actually).
filler(basically).
filler(you).
filler(ya).
filler(u).
filler(me).
filler(for).
filler(to).
filler(the).
filler(a).
filler(an).
filler(that).
filler(pls).
filler(plz).
filler(rn).
filler(now).
filler(kinda).
filler(sorta).

% ============================================================
% KNOWLEDGE BASE: Slang/Contraction mappings
% ============================================================
:- dynamic slang_map/2.

filler(please).
filler(could).
filler(would).
filler(kindly).
filler(just).
filler(yo).
filler(hey).
filler(hi).
% filler(hello).
filler(uh).
filler(um).
filler(like).
filler(actually).
filler(basically).
filler(you).
filler(ya).
filler(u).
filler(me).
filler(for).
filler(to).
filler(the).
filler(a).
filler(an).
filler(that).
filler(pls).
filler(plz).
filler(rn).
filler(now).
filler(kinda).
filler(sorta).

filler(hmm).
filler(hey).
filler(yo).
filler(so).
filler(well).
filler(ok).
filler(okay).
filler(ay).
filler(alright).
filler(anyway).
filler(literally).
filler(seriously).
filler(really).
filler(omg).
filler(uhh).
filler(umm).
filler(uhhh).
filler(probably).
filler(maybe).
filler(perhaps).
filler(guess).
filler(sortof).
filler(kindof).
filler(technically).
filler(fr).
filler(lowkey).
filler(highkey).
filler(tbh).
filler(honestly).
filler(obviously).
filler(lmao).
filler(lmfao).
filler(rofl).
filler(tho).
filler(though).
filler(also).
filler(eh).
filler(ah).
filler(oh).
filler(oof).
filler(bruh).
filler(bro).
filler(dude).
filler(man).
filler(girl).
filler(lady).
filler(sir).
filler(madam).

% ============================================================
% KNOWLEDGE BASE: Slang/Contraction mappings (Expanded)
% ============================================================

:- dynamic slang_map/2.

slang_map("can't", "can not").
slang_map("won't", "will not").
slang_map("don't", "do not").
slang_map("i'm", "i am").
slang_map("you're", "you are").
slang_map("pls", "please").
slang_map("plz", "please").
slang_map(" gonna ", " going to ").
slang_map(" wanna ", " want to ").
slang_map(" gimme ", " give me ").
slang_map(" rn ", " now ").

% Dictation / voice mode phrases (collapsed to tokens our intent KB already knows)
% NOTE: include both "with spaces" and bare phrase forms so it matches
% at string boundaries too (start/end of input).
slang_map(" voice mode ", " voicemode ").
slang_map("voice mode", "voicemode").
slang_map(" mic mode ", " micmode ").
slang_map("mic mode", "micmode").

% Start
slang_map(" start voice mode ", " dictate ").
slang_map("start voice mode", "dictate").
slang_map(" start voice ", " dictate ").
slang_map("start voice", "dictate").
slang_map(" start dictation ", " dictate ").
slang_map("start dictation", "dictate").
slang_map(" start voice input ", " dictate ").
slang_map("start voice input", "dictate").

slang_map(" enable voice mode ", " dictate ").
slang_map("enable voice mode", "dictate").
slang_map(" enable voice ", " dictate ").
slang_map("enable voice", "dictate").
slang_map(" enable dictation ", " dictate ").
slang_map("enable dictation", "dictate").
slang_map(" turn on voice mode ", " dictate ").
slang_map("turn on voice mode", "dictate").
slang_map(" turn on voice ", " dictate ").
slang_map("turn on voice", "dictate").
slang_map(" turn on dictation ", " dictate ").
slang_map("turn on dictation", "dictate").

% Stop
slang_map(" stop voice mode ", " stopvoice ").
slang_map("stop voice mode", "stopvoice").
slang_map(" stop dictation ", " stopdictation ").
slang_map("stop dictation", "stopdictation").
slang_map(" stop voice ", " stopvoice ").
slang_map("stop voice", "stopvoice").
slang_map(" disable dictation ", " stopdictation ").
slang_map("disable dictation", "stopdictation").
slang_map(" disable voice ", " stopvoice ").
slang_map("disable voice", "stopvoice").
slang_map(" turn off voice mode ", " stopvoice ").
slang_map("turn off voice mode", "stopvoice").
slang_map(" turn off dictation ", " stopdictation ").
slang_map("turn off dictation", "stopdictation").

% Voice profile switches (game mode uses the low-latency Edge voice)
slang_map(" game mode ", " gamemode ").
slang_map("game mode", "gamemode").
slang_map(" normal mode ", " normalmode ").
slang_map("normal mode", "normalmode").




% ============================================================
% PUBLIC API
% ============================================================

% Public: normalize_string/2
% - lowercase
% - expand common slang/contractions
% - keep double-quoted spans as single opaque tokens (payload, never
%   command material: "\"timer 5 minutes\" is the format" must not set
%   a timer)
% - strip punctuation except intra-word apostrophes
% - tokenize into atoms
%
% Quote splitting works on character codes with plain list recursion:
% Trealla's split_string/4 treats an empty pad differently and its
% atom_string/2 does not exist, and this file ships to the Android
% parity run.
normalize_string(Raw, Tokens) :-
    string_lower(Raw, Lwr),
    map_all_slang(Lwr, SlangFixed),
    string_codes(SlangFixed, SlangCodes),
    quote_pieces(SlangCodes, Pieces),
    piece_tokens(Pieces, Tokens).

% Split on double quotes (code 34); even segments are plain, odd
% segments were quoted. An unterminated quote degrades its remainder
% to plain text.
quote_pieces([], []).
quote_pieces(Codes, [plain(Plain)|Rest]) :-
    quote_take_plain(Codes, Plain, Tail),
    !,
    (   Tail = [34|Inside]
    ->  quote_take_quoted(Inside, Quoted, Tail2),
        (   Tail2 = [34|Tail3]
        ->  quote_pieces(Tail3, RestPieces),
            ( Quoted == [] -> Rest = RestPieces ; Rest = [quoted(Quoted)|RestPieces] )
        ;   % Unterminated quote: the rest degrades to its own plain piece.
            append([34|Quoted], Tail2, RemainderCodes),
            Rest = [plain(RemainderCodes)]
        )
    ;   Rest = []
    ).

quote_take_plain([], [], []) :- !.
quote_take_plain([34|Tail], [], [34|Tail]) :- !.
quote_take_plain([Code|Tail], [Code|Plain], Tail2) :-
    quote_take_plain(Tail, Plain, Tail2).

quote_take_quoted([], [], []) :- !.
quote_take_quoted([34|Tail], [], [34|Tail]) :- !.
quote_take_quoted([Code|Tail], [Code|Quoted], Tail2) :-
    quote_take_quoted(Tail, Quoted, Tail2).

piece_tokens([], []).
piece_tokens([plain(PlainCodes)|Rest], Tokens) :-
    plain_tokens(PlainCodes, Toks),
    piece_tokens(Rest, RestTokens),
    append(Toks, RestTokens, Tokens).
piece_tokens([quoted(QuotedCodes)|Rest], Tokens) :-
    quoted_span_atom(QuotedCodes, Span),
    piece_tokens(Rest, RestTokens),
    ( Span == ''
    ->  Tokens = RestTokens
    ;   Tokens = [Span|RestTokens]
    ).

plain_tokens(PlainCodes, Toks) :-
    filter_keep_codes(PlainCodes, CleanCodes),
    words_from_codes(CleanCodes, Atoms0),
    maplist(normalize_token, Atoms0, Atoms1),
    exclude(==(''), Atoms1, Toks).

quoted_span_atom(QuotedCodes, SpanAtom) :-
    filter_keep_codes(QuotedCodes, CleanCodes),
    words_from_codes(CleanCodes, Words),
    (   Words == []
    ->  SpanAtom = ''
    ;   atomic_list_concat(Words, ' ', SpanAtom)
    ).

filter_keep_codes([], []).
filter_keep_codes([Code|Rest], [Code|Clean]) :-
    keep_code(Code),
    !,
    filter_keep_codes(Rest, Clean).
filter_keep_codes([_|Rest], Clean) :-
    filter_keep_codes(Rest, Clean).

words_from_codes([], []).
words_from_codes([Code|Codes], Toks) :-
    (   Code =:= 32
    ->  words_from_codes(Codes, Toks)
    ;   take_word([Code|Codes], WordCodes, RestCodes),
        atom_codes(Atom, WordCodes),
        words_from_codes(RestCodes, RestToks),
        Toks = [Atom|RestToks]
    ).

take_word([32|Codes], [], Codes) :- !.
take_word([Code|Codes], [Code|WordCodes], RestCodes) :-
    take_word(Codes, WordCodes, RestCodes).
take_word([], [], []).

% Expand token aliases only after tokenization so a standalone `u` cannot
% corrupt ordinary words such as `you` or project names beginning with `u`.
normalize_token(u, you) :- !.
normalize_token(Token, Token).

% Remove soft fillers using KB
strip_fillers(Toks, Core) :-
    exclude(is_filler, Toks, Core).

detokenize(Toks, S) :-
    atomic_list_concat(Toks, ' ', S).

% ============================================================
% HELPERS
% ============================================================

% Check if token is a filler
is_filler(Token) :- filler(Token).

% Apply all slang mappings from KB
map_all_slang(S, Out) :-
    findall([A,B], slang_map(A,B), Repls),
    foldl(repl, Repls, S, Out).

repl([A,B], In, Out) :-
    string_codes(In, In_codes),
    atom_codes(In_atom, In_codes),
    string_codes(A, A_codes),
    atom_codes(A_atom, A_codes),
    string_codes(B, B_codes),
    atom_codes(B_atom, B_codes),
    atomic_list_concat(Parts, A_atom, In_atom),
    atomic_list_concat(Parts, B_atom, Out_atom),
    atom_codes(Out_atom, Out_codes),
    string_codes(Out, Out_codes).

% Keep letters, digits and spaces; drop other punctuation.
keep_code(C) :-
    ( C >= 0'a, C =< 0'z
    ; C >= 0'0, C =< 0'9
    ; C =:= 0'  % space
    ; C =:= 0'\' % keep apostrophe for contractions already expanded
    ).
