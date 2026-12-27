/*  Part of SWI-Prolog

    WWW:           http://www.swi-prolog.org
*/

:- module(test_wiki_table,
          [ test_wiki_table/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(pldoc/doc_wiki)).

/** <module> Test wiki table cells

A cell of a wiki table may contain an embedded face such as a code
fragment that itself contains the cell separator.  Recognising these must
not take time that is exponential in the length of the row.  See
SWI-Prolog/packages-pldoc#41.
*/

test_wiki_table :-
    run_tests([ wiki_table
              ]).

%   table_rows(+Text, -Rows) is det.
%
%   Translate Text, a table, into a DOM and unify Rows with the rows.  The
%   inference limit fails the test rather than hanging if the parser is
%   not linear in the size of the input.

table_rows(Text, Rows) :-
    string_concat(Text, "\n", Line),
    string_codes(Line, Codes),
    call_with_inference_limit(wiki_codes_to_dom(Codes, [], DOM),
                              1 000 000, Result),
    assertion(Result \== inference_limit_exceeded),
    DOM = [table(class=wiki, Rows)].

:- begin_tests(wiki_table).

test(cells) :-
    table_rows("| a | b |", Rows),
    assertion(Rows == [tr([td([a]), td([b])])]).
test(face_with_separator) :-
    table_rows("| =|a|b|= | *|x|y|* | _|i|j|_ |", Rows),
    assertion(Rows == [ tr([ td([code([a,'|',b])]),
                             td([b([x,'|',y])]),
                             td([i([i,'|',j])])
                           ])
                      ]).
test(face_token_in_face) :-
    table_rows("| =|*|= | =|_|= | =|=|= |", Rows),
    assertion(Rows == [ tr([ td([code([*])]),
                             td([code(['_'])]),
                             td([code([=])])
                           ])
                      ]).
test(many_faces_in_cell) :-
    table_rows("| =|?|= =|!|= =|*|= =|a|= |", Rows),
    assertion(Rows == [ tr([ td([ code([?]), ' ', code([!]), ' ',
                                  code([*]), ' ', code([a])
                                ])
                           ])
                      ]).
test(faces_in_rows) :-
    table_rows("| a | b |\n| =|*|= | =|?|= =|!|= =|*|= =|*|= =|*|= |", Rows),
    assertion(Rows == [ tr([td([a]), td([b])]),
                        tr([ td([code([*])]),
                             td([ code([?]), ' ', code([!]), ' ',
                                  code([*]), ' ', code([*]), ' ',
                                  code([*])
                                ])
                           ])
                      ]).
test(issue_41) :-
    table_rows("| =|*|= | only for non-leaf types: subtypes exist which are \c
                =|?|= and others which are =|!|=.  |", Rows),
    assertion(Rows == [ tr([ td([code([*])]),
                             td([ only, ' ', for, ' ', non, -, leaf, ' ',
                                  types, :, ' ', subtypes, ' ', exist, ' ',
                                  which, ' ', are, ' ', code([?]), ' ',
                                  and, ' ', others, ' ', which, ' ', are,
                                  ' ', code([!]), '.'
                                ])
                           ])
                      ]).

:- end_tests(wiki_table).
