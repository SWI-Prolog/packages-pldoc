/*  Part of SWI-Prolog

    Author:        Christopher Zerafa
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, Christopher Zerafa
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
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

test(cells, Rows == [tr([td([a]), td([b])])]) :-
    table_rows("| a | b |", Rows).
test(face_with_separator, Rows == [ tr([ td([code([a,'|',b])]),
                                         td([b([x,'|',y])]),
                                         td([i([i,'|',j])])
                                       ])
                                  ]) :-
    table_rows("| =|a|b|= | *|x|y|* | _|i|j|_ |", Rows).
test(face_token_in_face, Rows == [ tr([ td([code([*])]),
                                        td([code(['_'])]),
                                        td([code([=])])
                                      ])
                                 ]) :-
    table_rows("| =|*|= | =|_|= | =|=|= |", Rows).
test(many_faces_in_cell, Rows == [ tr([ td([ code([?]), ' ', code([!]), ' ',
                                             code([*]), ' ', code([a])
                                           ])
                                      ])
                                 ]) :-
    table_rows("| =|?|= =|!|= =|*|= =|a|= |", Rows).
test(faces_in_rows, Rows == [ tr([td([a]), td([b])]),
                              tr([ td([code([*])]),
                                   td([ code([?]), ' ', code([!]), ' ',
                                        code([*]), ' ', code([*]), ' ',
                                        code([*])
                                      ])
                                 ])
                            ]) :-
    table_rows("| a | b |\n| =|*|= | =|?|= =|!|= =|*|= =|*|= =|*|= |", Rows).
test(issue_41, Rows == [ tr([ td([code([*])]),
                              td([ only, ' ', for, ' ', non, -, leaf, ' ',
                                   types, :, ' ', subtypes, ' ', exist, ' ',
                                   which, ' ', are, ' ', code([?]), ' ',
                                   and, ' ', others, ' ', which, ' ', are,
                                   ' ', code([!]), '.'
                                 ])
                            ])
                       ]) :-
    table_rows("| =|*|= | only for non-leaf types: subtypes exist which are \c
                =|?|= and others which are =|!|=.  |", Rows).

:- end_tests(wiki_table).
