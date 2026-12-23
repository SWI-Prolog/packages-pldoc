/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2006-2017, University of Amsterdam
                              VU University Amsterdam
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

:- module(pldoc_htmlsrc,
          [ source_to_html/3,           % +Source, +Out, +Options
            colour_code_blocks/3        % +Blocks, -Coloured, +Options
          ]).
:- use_module(library(apply)).
:- use_module(library(option)).
:- use_module(library(debug)).
:- use_module(library(lists)).
:- use_module(library(prolog_colour)).
:- use_module(doc_colour).
:- use_module(doc_html).
:- use_module(doc_wiki).
:- use_module(doc_modes).
:- use_module(doc_process).
:- use_module(library(http/html_write)).
:- use_module(library(http/http_path)).
:- use_module(library(prolog_xref)).
:- use_module(library(uri)).
:- use_module(library(sgml)).

:- meta_predicate
    source_to_html(+, +, :).

:- multifile
    prolog:doc_object_summary/4,
    prolog:doc_source_head//1,
    prolog:xref_source_identifier/2,
    prolog:xref_open_source/2.


/** <module> HTML source pretty-printer

This module colourises Prolog  source  using   HTML+CSS  using  the same
cross-reference based technology as used by PceEmacs.  Besides files, it
colours code blocks of documentation: see colour_code_blocks/3.

Goals are linked to the definition of the predicate if it is defined in
the same source, and otherwise to its documentation.

@author Jan Wielemaker
*/

:- predicate_options(source_to_html/3, 3,
                     [ format_comments(boolean),
                       header(boolean),
                       line_numbers(boolean),
                       links(boolean),
                       id_prefix(atom),
                       fragments(list),
                       range(any),
                       skin(callable),
                       stylesheets(list),
                       title(atom)
                     ]).


:- thread_local
    id/1,                           % Emitted ids
    head_anchor/2,                  % Offset, Id: anchor of first head
    pi_href_cache/3,                % Name, Arity, HREF (or `-`)
    htmlsrc_option/1.               % Options for this conversion

%   The flags below are tested or changed for (almost) every character
%   or line.  They are global variables rather than dynamic predicates
%   because calling a dynamic predicate must skip the erased clauses that
%   are not yet garbage collected.
%
%     - pldoc_lineno
%       If `true`, print the line number on the next output
%     - pldoc_nonl
%       If `true`, the previous tag implies a newline (block level)

set_output_flag(Name, Value) :-
    nb_setval(Name, Value).

output_flag(Name) :-
    nb_current(Name, true).

%!  source_to_html(+In:filename, +Out, :Options) is det.
%
%   Colourise Prolog source as HTML. The idea   is to first create a
%   sequence of fragments and  then  to   apply  these  to the code.
%   Options are:
%
%     * format_comments(+Boolean)
%     If =true= (default), use PlDoc formatting for structured
%     comments.
%
%     * line_numbers(+Boolean)
%     If =true= (default), start each line with its line number.
%
%     * links(+Boolean)
%     If =true= (default), the name of a goal links to the first
%     clause of the predicate if it is defined in Src and otherwise
%     to its documentation, if there is any.
%
%     * id_prefix(+Prefix)
%     Prefix the `id` attributes of the anchors, as well as the
%     links to them, with Prefix.  This keeps the ids unique if a
%     page holds multiple sources.  Default is no prefix.
%
%     * fragments(+Fragments)
%     Colour using Fragments rather than the result of
%     colour_fragments/2 on Src.  This allows colouring the
%     source using a different text with the same layout, for
%     example a text in which parts that are not Prolog are
%     replaced by white space.
%
%     * range(+Start-End)
%     Only emit the part of Src between the character offsets
%     Start and End.  Fragments in this range must not start
%     before Start or end after End.  Anchors are only created
%     for the first clause of a predicate in Src, also if it is
%     not in the range.
%
%   Other options are passed to the following predicates:
%
%     * print_html_head/2
%     * print_html_footer/2.
%     * html_fragments/6
%
%   @arg In         A filename.  Can also be an abstract name,
%                   which is subject to library(prolog_source)
%                   abstract file handling. See
%                   prolog_open_source/2.  Note that this cannot
%                   be a stream as we need to read the file three
%                   times: (1) xref, (2) assign colours and (3)
%                   generate HTML.
%   @arg Out        Term stream(Stream) or filename specification

source_to_html(Src, stream(Out), MOptions) :-
    !,
    meta_options(is_meta, MOptions, Options),
    (   option(title(_), Options)
    ->  HeadOptions = Options
    ;   file_base_name(Src, Title),
        HeadOptions = [title(Title)|Options]
    ),
    set_output_flag(pldoc_lineno, false),  % play safe
    set_output_flag(pldoc_nonl, false),    % play safe
    retractall(id(_)),
    (   option(fragments(Fragments), Options)
    ->  true
    ;   colour_fragments(Src, Fragments)
    ),
    setup_call_cleanup(
        ( open_source(Src, In),
          asserta(user:thread_message_hook(_,_,_), Ref),
          init_settings(Fragments, Options)
        ),
        ( print_html_head(Out, HeadOptions),
          html_range(Fragments, In, Out, Options)
        ),
        ( erase(Ref),
          close(In),
          retractall(htmlsrc_option(_)),
          retractall(head_anchor(_,_)),
          retractall(pi_href_cache(_,_,_))
        )),
    print_html_footer(Out, Options).
source_to_html(Src, FileSpec, Options) :-
    absolute_file_name(FileSpec, OutFile, [access(write)]),
    setup_call_cleanup(
        open(OutFile, write, Out, [encoding(utf8)]),
        source_to_html(Src, stream(Out), Options),
        close(Out)).

%   html_range(+Fragments, +In, +Out, +Options) is det.
%
%   Emit In, or the part of it selected by the option range(Start-End),
%   as HTML.

html_range(Fragments0, In, Out, Options) :-
    option(range(Start-End), Options),
    !,
    read_to(In, Start, _),
    include(fragment_in(Start, End), Fragments0, Fragments),
    html_fragments(Fragments, In, Out, [], State, Options),
    copy_to(In, End, Out, State, State1),
    pop_state(State1, Out, In).
html_range(Fragments, In, Out, Options) :-
    html_fragments(Fragments, In, Out, [], State, Options),
    copy_rest(In, Out, State, State1),
    pop_state(State1, Out, In).

fragment_in(Start, End, fragment(S, E, _, _)) :-
    S >= Start,
    E =< End.

%   init_settings(+Fragments, +Options) is det.
%
%   Record the options that affect the HTML of fragments and the
%   anchors for the first head of each predicate in Fragments.

init_settings(Fragments, Options) :-
    retractall(htmlsrc_option(_)),
    retractall(head_anchor(_,_)),
    retractall(pi_href_cache(_,_,_)),
    option(id_prefix(Prefix), Options, ''),
    assertz(htmlsrc_option(id_prefix(Prefix))),
    (   option(line_numbers(false), Options)
    ->  true
    ;   assertz(htmlsrc_option(line_numbers))
    ),
    (   option(links(false), Options)
    ->  true
    ;   assertz(htmlsrc_option(links))
    ),
    findall(Start-PI, head_fragment(Fragments, Start, PI), Pairs),
    keysort(Pairs, ByStart),
    sort(2, @<, ByStart, First),        % first head for each PI
    forall(member(Start-PI, First),
           ( pi_id(PI, Id),
             assertz(head_anchor(Start, Id))
           )).

head_fragment(Fragments, Start, Name/Arity) :-
    sub_term(fragment(Start, _, head(_, Head), _), Fragments),
    callable(Head),
    functor(Head, Name, Arity, _).

pi_id(Name/Arity, Id) :-
    htmlsrc_option(id_prefix(Prefix)),
    format(atom(Id), '~w~w/~w', [Prefix, Name, Arity]).

open_source(Id, Stream) :-
    prolog:xref_open_source(Id, Stream),
    !.
open_source(File, Stream) :-
    open(File, read, Stream).

is_meta(skin).

%!  print_html_head(+Out:stream, +Options) is det.
%
%   Print the =DOCTYPE= line and HTML header.  Options:
%
%           * header(Bool)
%           Only print the header if Bool is not =false=
%
%           * title(Title)
%           Title of the HTML document
%
%           * stylesheets(List)
%           Reference to the CSS style-sheets.
%
%           * format_comments(Bool)
%           If =true= (default), format structured comments.
%
%           * skin(Closure)
%           Called using call(Closure, Where, Out), where Where
%           is one of =header= or =footer=.  These calls are made
%           just after opening =body= and before closing =body=.
%
%   If the page has a header, the  hook prolog:doc_source_head//1 is
%   called with Options to add elements   to  the HTML =head=, e.g.,
%   stylesheets and scripts that make the page follow the site's
%   colour theme.

print_html_head(Out, Options) :-
    option(header(true), Options, true),
    !,
    option(title(Title), Options, 'Prolog source'),
    http_absolute_location(pldoc_resource('pldoc.css'), PlDocCSS, []),
    http_absolute_location(pldoc_resource('pllisting.css'), PlListingCSS, []),
    option(stylesheets(Sheets), Options, [PlListingCSS, PlDocCSS]),
    format(Out, '<!DOCTYPE html>~n', []),
    format(Out, '<html>~n', []),
    format(Out, '  <head>~n', []),
    format(Out, '    <title>~w</title>~n', [Title]),
    forall(member(Sheet, Sheets),
           format(Out, '    <link rel="stylesheet" type="text/css" href="~w">~n', [Sheet])),
    source_head_hook(Out, Options),
    format(Out, '  </head>~n', []),
    format(Out, '<body>~n', []),
    skin_hook(Out, header, Options).
print_html_head(Out, Options) :-
    skin_hook(Out, header, Options).

source_head_hook(Out, Options) :-
    phrase(prolog:doc_source_head(Options), Tokens),
    !,
    print_html(Out, Tokens).
source_head_hook(_, _).

print_html_footer(Out, Options) :-
    option(header(true), Options, true),
    !,
    skin_hook(Out, footer, Options),
    format(Out, '~N</body>~n', []),
    format(Out, '</html>', []).
print_html_footer(Out, Options) :-
    skin_hook(Out, footer, Options).

skin_hook(Out, Where, Options) :-
    option(skin(Skin), Options),
    call(Skin, Where, Out),
    !.
skin_hook(_, _, _).


%!  html_fragments(+Fragments, +In, +Out, +State, +Options) is det.
%
%   Copy In to Out, inserting HTML elements using Fragments.

html_fragments([], _, _, State, State, _).
html_fragments([H|T], In, Out, State0, State, Options) :-
    html_fragment(H, In, Out, State0, State1, Options),
    html_fragments(T, In, Out, State1, State, Options).

%!  html_fragment(+Fragment, +In, +Out,
%!                +StateIn, -StateOut, +Options) is det.
%
%   Print from current position upto the end of Fragment.  First
%   clause deals with structured comments.

html_fragment(fragment(Start, End, comment(structured), []),
              In, Out, State0, State, Options) :-
    option(format_comments(true), Options, true),
    !,
    copy_without_trailing_white_lines(In, Start, Out, State0, State1),
    pop_state(State1, Out, In),
    line_count(In, StartLine),
    Len is End - Start,
    read_n_codes(In, Len, Comment),
    (   is_structured_comment(Comment, Prefix),
        format_structured_comment(Comment, Prefix, In, Out)
    ->  State = []
    ;   start_fragment(comment(block), In, Out, [], State2),
        copy_codes(Comment, StartLine, Out, State2, State3),
        end_fragment(Out, In, State3, State)
    ).
html_fragment(fragment(Start, End, structured_comment, []),
              In, Out, State0, State, _Options) :-
    !,
    copy_to(In, Start, Out, State0, State1),
    line_count(In, StartLine),
    Len is End - Start,
    read_n_codes(In, Len, Comment),
    is_structured_comment(Comment, Prefix),
    indented_lines(Comment, Prefix, Lines),
    (   section_comment_header(Lines, _Header, _RestSectionLines)
    ->  true
    ;   stream_property(In, file_name(File)),
        line_count(In, Line),
        (   xref_module(File, Module)
        ->  true
        ;   Module = user
        ),
        process_modes(Lines, Module, File:Line, Modes, _Args, _Lines1),
        maplist(mode_anchor(Out), Modes)
    ),
    start_fragment(structured_comment, In, Out, State1, State2),
    copy_codes(Comment, StartLine, Out, State2, State3),
    end_fragment(Out, In, State3, State).
html_fragment(fragment(Start, End, Class, Sub),
              In, Out, State0, State, Options) :-
    copy_to(In, Start, Out, State0, State1),
    start_fragment(Class, In, Out, State1, State2),
    html_fragments(Sub, In, Out, State2, State3, Options),
    copy_to(In, End, Out, State3, State4),  % TBD: pop-to?
    end_fragment(Out, In, State4, State).

%   format_structured_comment(+Comment, +Prefix, +In, +Out) is semidet.
%
%   Emit the structured comment Comment as HTML.  Fails without
%   output if Comment cannot be processed, e.g., a comment inside a
%   term that starts with `%%`.

format_structured_comment(Comment, Prefix, In, Out) :-
    indented_lines(Comment, Prefix, Lines0),
    (   section_comment_header(Lines0, Header, Lines1)
    ->  wiki_lines_to_dom(Lines1, [], DOM),
        phrase(pldoc_html:html(div(class(comment),
                                   [Header|DOM])), Tokens),
        print_html(Out, Tokens)
    ;   stream_property(In, file_name(File)),
        line_count(In, Line),
        (   xref_module(File, Module)
        ->  true
        ;   Module = user
        ),
        process_modes(Lines0, Module, File:Line, Modes, Args, Lines1),
        maplist(assert_seen_mode, Modes),
        DOM = [\pred_dt(Modes, pubdef, []), dd(class=defbody, DOM1)],
        wiki_lines_to_dom(Lines1, Args, DOM0),
        strip_leading_par(DOM0, DOM1),
        phrase(pldoc_html:html(DOM), Tokens),               % HACK
        format(Out, '<dl class="comment">~n', []),
        print_html(Out, Tokens),
        format(Out, '</dl>~n', [])
    ).

start_fragment(atom, In, Out, State0, State) :-
    !,
    (   peek_code(In, C),
        C == 39
    ->  start_fragment(quoted_atom, In, Out, State0, State)
    ;   State = [nop|State0]
    ).
start_fragment(Class, _, Out, State, [goal_link(Tag)|State]) :-
    Class = goal(_, Goal),
    element(Class, Tag, CSSClass),
    goal_href(Goal, HREF),
    !,
    format(Out, '<~w class="~w"><a href="', [Tag, CSSClass]),
    html_quoted_attribute(Out, HREF),
    format(Out, '">', []).
start_fragment(Class, In, Out, State, [Push|State]) :-
    element(Class, Tag, CSSClass),
    !,
    Push =.. [Tag,class(CSSClass)],
    (   anchor(Class, In, ID)
    ->  format(Out, '<~w id="', [Tag]),
        html_quoted_attribute(Out, ID),
        format(Out, '" class="~w">', [CSSClass])
    ;   format(Out, '<~w class="~w">', [Tag, CSSClass])
    ).
start_fragment(Class, _, Out, State, [span(class(SpanClass))|State]) :-
    functor(Class, SpanClass, _),
    format(Out, '<span class="~w">', [SpanClass]).

end_fragment(_, _, [nop|State], State) :- !.
end_fragment(Out, _, [goal_link(Tag)|State], State) :-
    !,
    set_output_flag(pldoc_nonl, false),
    format(Out, '</a></~w>', [Tag]).
end_fragment(Out, In, [span(class(directive))|State], State) :-
    !,
    copy_full_stop(In, Out),
    format(Out, '</span>', []),
    (   peek_code(In, 10),
        \+ output_flag(pldoc_nonl)
    ->  set_output_flag(pldoc_nonl, true)
    ;   true
    ).
end_fragment(Out, _, [Open|State], State) :-
    set_output_flag(pldoc_nonl, false),
    functor(Open, Element, _),
    format(Out, '</~w>', [Element]).

pop_state([], _, _) :- !.
pop_state(State, Out, In) :-
    end_fragment(Out, In, State, State1),
    pop_state(State1, Out, In).


%!  anchor(+Class, +In, -Label) is semidet.
%
%   True when Label is the =id= we must  assign to the fragment of class
%   Class that starts at the current position  of In. This provides the
%   first definition of a head with the id _name/arity_.

anchor(head(_, _), In, Id) :-
    character_count(In, Here),
    head_anchor(Here, Id),
    (   id(Id)
    ->  fail
    ;   assertz(id(Id))
    ).

mode_anchor(Out, Mode) :-
    mode_id(Mode, Id),
    (   id(Id)
    ->  true
    ;   format(Out, '<span id="~w"><span>', [Id]),
        assertz(id(Id))
    ).

%   The HTML for a structured comment holds an anchor for each mode,
%   but without our id_prefix.  If there is a prefix, the head gets
%   the anchor.

assert_seen_mode(Mode) :-
    htmlsrc_option(id_prefix('')),
    !,
    mode_anchor_name(Mode, Id),
    (   id(Id)
    ->  true
    ;   assertz(id(Id))
    ).
assert_seen_mode(_).

mode_id(Mode, Id) :-
    mode_anchor_name(Mode, Id0),
    htmlsrc_option(id_prefix(Prefix)),
    atom_concat(Prefix, Id0, Id).

%!  goal_href(+Goal, -HREF) is semidet.
%
%   HREF links to the definition of the predicate of Goal.  This is
%   the first clause if the predicate is defined in the source and
%   otherwise its documentation.  As finding the documentation is slow
%   and most predicates are called many times, the result is cached for
%   the duration of the conversion.

goal_href(Goal, HREF) :-
    htmlsrc_option(links),
    callable(Goal),
    functor(Goal, Name, Arity, _),
    (   pi_href_cache(Name, Arity, Cached)
    ->  true
    ;   catch(pi_href(Name/Arity, Cached), _, fail)
    ->  assertz(pi_href_cache(Name, Arity, Cached))
    ;   Cached = (-),
        assertz(pi_href_cache(Name, Arity, Cached))
    ),
    Cached \== (-),
    HREF = Cached.

pi_href(PI, HREF) :-
    pi_id(PI, Id),
    head_anchor(_, Id),
    !,
    uri_encoded(fragment, Id, Encoded),
    atom_concat(#, Encoded, HREF).
pi_href(PI, HREF) :-
    documented_pi(PI, DocPI),
    !,
    pldoc_html:manref(DocPI, HREF, []).

%   documented_pi(+PI, -DocPI) is semidet.
%
%   DocPI is how PI appears in the manual.  A non-terminal is
%   documented as Name//Arity.

documented_pi(Name/Arity, Name/Arity) :-
    prolog:doc_object_summary(Name/Arity, _, _, _),
    !.
documented_pi(Name/Arity, Name//DCGArity) :-
    Arity >= 2,
    DCGArity is Arity - 2,
    prolog:doc_object_summary(Name//DCGArity, _, _, _),
    !.

%   html_quoted_attribute(+Out, +Text) is det.
%
%   Write Text to Out, escaped for use in a double-quoted attribute.

html_quoted_attribute(Out, Text) :-
    phrase(html_write:html_quoted_attribute(Text), Tokens),
    print_html(Out, Tokens).

%!  copy_to(+In:stream, +End:int, +Out:stream, +State) is det.
%
%   Copy data from In to Out   upto  character-position End. Inserts
%   HTML entities for HTML the reserved characters =|<&>|=. If State
%   does not include a =pre= environment,   create  one and skip all
%   leading blank lines.

copy_to(In, End, Out, State, State) :-
    member(pre(_), State),
    !,
    copy_to(In, End, Out).
copy_to(In, End, Out, State, [pre(class(listing))|State]) :-
    format(Out, '<pre class="listing">~n', []),
    line_count(In, Line0),
    read_to(In, End, Codes0),
    delete_leading_white_lines(Codes0, Codes, Line0, Line),
    set_output_flag(pldoc_lineno, true),
    write_codes(Codes, Line, Out).

copy_codes(Codes, Line, Out, State, State) :-
    member(pre(_), State),
    !,
    write_codes(Codes, Line, Out).
copy_codes(Codes0, Line0, Out, State, State) :-
    format(Out, '<pre class="listing">~n', []),
    delete_leading_white_lines(Codes0, Codes, Line0, Line),
    set_output_flag(pldoc_lineno, true),
    write_codes(Codes, Line, Out).


%!  copy_full_stop(+In, +Out) is det.
%
%   Copy upto and including the .

copy_full_stop(In, Out) :-
    get_code(In, C0),
    copy_full_stop(C0, In, Out).

copy_full_stop(0'., _, Out) :-
    !,
    put_code(Out, 0'.).
copy_full_stop(C, In, Out) :-
    put_code(Out, C),
    get_code(In, C2),
    copy_full_stop(C2, In, Out).


%!  delete_leading_white_lines(+CodesIn, -CodesOut, +LineIn, -Line) is det.
%
%   Delete leading white lines. Used  after structured comments. The
%   last two arguments update the  start-line   number  of the <pre>
%   block that is normally created.

delete_leading_white_lines(Codes0, Codes, Line0, Line) :-
    append(LineCodes, [10|Rest], Codes0),
    all_spaces(LineCodes),
    !,
    Line1 is Line0 + 1,
    delete_leading_white_lines(Rest, Codes, Line1, Line).
delete_leading_white_lines(Codes, Codes, Line, Line).

%!  copy_without_trailing_white_lines(+In, +End, +StateIn, -StateOut) is det.
%
%   Copy input, but skip trailing white-lines. Used to copy the text
%   leading to a structured comment.

copy_without_trailing_white_lines(In, End, Out, State, State) :-
    member(pre(_), State),
    !,
    line_count(In, Line),
    read_to(In, End, Codes0),
    delete_trailing_white_lines(Codes0, Codes),
    write_codes(Codes, Line, Out).
copy_without_trailing_white_lines(In, End, Out, State0, State) :-
    copy_to(In, End, Out, State0, State).

delete_trailing_white_lines(Codes0, []) :-
    all_spaces(Codes0),
    !.
delete_trailing_white_lines(Codes0, Codes) :-
    append(Codes, Tail, [10|Rest], Codes0),
    !,
    delete_trailing_white_lines(Rest, Tail).
delete_trailing_white_lines(Codes, Codes).

%!  append(-First, -FirstTail, ?Rest, +List) is nondet.
%
%   Split List.  First part is the difference-list First-FirstTail.

append(T, T, L, L).
append([H|T0], Tail, L, [H|T]) :-
    append(T0, Tail, L, T).

all_spaces([]).
all_spaces([H|T]) :-
    code_type(H, space),
    all_spaces(T).

copy_to(In, End, Out) :-
    line_count(In, Line),
    read_to(In, End, Codes),
    (   debugging(htmlsrc)
    ->  length(Codes, Count),
        debug(htmlsrc, 'Copy ~D chars: ~s', [Count, Codes])
    ;   true
    ),
    write_codes(Codes, Line, Out).

read_to(In, End, Codes) :-
    character_count(In, Here),
    Len is End - Here,
    read_n_codes(In, Len, Codes).

%!  write_codes(+Codes, +Line, +Out) is det.
%
%   Write codes that have been read starting at Line.

write_codes([], _, _).
write_codes([H|T], L0, Out) :-
    content_escape(H, Out, L0, L1),
    write_codes(T, L1, Out).

%!  content_escape(+Code, +Out, +Line0, -Line) is det
%
%   Write Code to Out, while taking care of.
%
%           * Use HTML entities for =|<&>|=
%           * If a line-no-tag is requested, write it
%           * On \n, post a line-no request.  If pldoc_nonl is set,
%             do _not_ emit a newline as it is implied by the
%             closed environment.

content_escape(_, Out, L, _) :-
    (   output_flag(pldoc_lineno)
    ->  set_output_flag(pldoc_lineno, false),
        (   htmlsrc_option(line_numbers)
        ->  write_line_no(L, Out)
        ;   true
        ),
        fail
    ;   fail
    ).
content_escape(0'\n, Out, L0, L) :-
    !,
    L is L0 + 1,
    (   output_flag(pldoc_nonl)
    ->  set_output_flag(pldoc_nonl, false)
    ;   nl(Out)
    ),
    set_output_flag(pldoc_lineno, true).
content_escape(0'<, Out, L, L) :-
    !,
    format(Out, '&lt;', []).
content_escape(0'>, Out, L, L) :-
    !,
    format(Out, '&gt;', []).
content_escape(0'&, Out, L, L) :-
    !,
    format(Out, '&amp;', []).
content_escape(C, Out, L, L) :-
    put_code(Out, C).

write_line_no(LineNo, Out) :-
    format(Out, '<span class="line-no">~|~t~d~5+</span>', [LineNo]).

%!  copy_rest(+In, +Out, +StateIn, -StateOut) is det.
%
%   Copy upto the end of the input In.

copy_rest(In, Out, State0, State) :-
    copy_to(In, -1, Out, State0, State).

%!  read_n_codes(+In, +N, -Codes)
%
%   Read the next N codes from In as a list of codes. If N < 0, read
%   upto the end of stream In.

read_n_codes(_, N, Codes) :-
    N =< 0,
    !,
    Codes = [].
read_n_codes(In, N, Codes) :-
    get_code(In, C0),
    read_n_codes(N, C0, In, Codes).

read_n_codes(_, -1, _, []) :- !.
read_n_codes(1, C, _, [C]) :- !.
read_n_codes(N, C, In, [C|T]) :-
    get_code(In, C2),
    N2 is N - 1,
    read_n_codes(N2, C2, In, T).


%!  element(+Class, -HTMLElement, -CSSClass) is nondet.
%
%   Map classified objects to an  HTML   element  and CSS class. The
%   actual  clauses  are  created   from    the   1st   argument  of
%   prolog_src_style/2.

term_expansion(element(_,_,_), Clauses) :-
    findall(C, element_clause(C), Clauses).

%element_tag(directive, div) :- !.
element_tag(_, span).

element_clause(element(Term, Tag, CSS)) :-
    span_term(Term, CSS),
    element_tag(Term, Tag).

span_term(Classification, Class) :-
    syntax_colour(Classification, _Attributes),
    css_class(Classification, Class).

css_class(Class, Class) :-
    atom(Class),
    !.
css_class(Term, Class) :-
    Term =.. [P1,A|_],
    (   var(A)
    ->  Class = P1
    ;   css_class(A, P2),
        atomic_list_concat([P1, -, P2], Class)
    ).

element(_,_,_).                         % term expanded




                 /*******************************
                 *          CODE BLOCKS         *
                 *******************************/

:- thread_local
    code_text/3.                        % Id, Kind, Text

prolog:xref_source_identifier(code_blocks(Id, Kind), code_blocks(Id, Kind)).
prolog:xref_open_source(code_blocks(Id, Kind), Stream) :-
    code_text(Id, Kind, Text),
    open_string(Text, Stream).

%!  colour_code_blocks(+Blocks:list(text), -Coloured:list, +Options) is det.
%
%   Colour  the  code  blocks  of  a  document,  for  example  the  `pre`
%   elements of a manual page.  The  blocks   are  coloured  as  one
%   source, so a query can refer to   a  predicate defined in an earlier
%   block. Coloured is a list with an element  for each block of Blocks:
%   either a list of element/3 terms (see load_html/3) that is the
%   content of the `pre` element, or `-` if the block is not Prolog.
%
%   A block that has a line starting   with  `?-` holds queries. A query
%   starts at such a line and ends at   the first line that ends in `.`.
%   The other lines are answers. These are  not coloured and appear in a
%   `span` of class `answer`.  Other blocks are programs.
%
%   Options:
%
%     - classify(+Boolean)
%       If `true` (default), blocks that are not Prolog are recognised:
%       a program with a syntax error or a block with a query that has
%       a syntax error.  If `false`, all blocks are Prolog.
%     - prelude(+Text)
%       Program text that precedes the blocks, but is not shown.  For
%       example, `:- use_module(library(clpfd)).` makes the operators
%       of library(clpfd) known.
%     - highlight(+PIs)
%       Wrap the name of calls to a predicate in the list PIs
%       (Name/Arity) in a `span` of class `highlight`, or the class
%       given by the option highlight_class(+Class).
%
%   The options id_prefix(+Prefix) and links(+Boolean) are passed to
%   source_to_html/3.

colour_code_blocks(Blocks0, Coloured, Options) :-
    maplist(text_to_string, Blocks0, Blocks),
    maplist(block_kind, Blocks, Kinds0),
    colour_blocks(Blocks, Kinds0, Coloured, Options).

block_kind(Block, Kind) :-
    split_string(Block, "\n", "", Lines),
    (   member(L, Lines),
        string_concat("?-", _, L)
    ->  Kind = query
    ;   Kind = program
    ).

colour_blocks(Blocks, Kinds, Coloured, _Options) :-
    \+ memberchk(program, Kinds),
    \+ memberchk(query, Kinds),
    !,
    maplist(not_prolog, Blocks, Coloured).
colour_blocks(Blocks, Kinds0, Coloured, Options) :-
    flag(pldoc_code_blocks, Id, Id+1),
    option(prelude(Prelude0), Options, ""),
    text_to_string(Prelude0, Prelude),
    string_length(Prelude, PreludeLen),
    Start is PreludeLen+1,
    foldl(block_range, Blocks, Ranges, Start, _),
    atomic_list_concat([Prelude|Blocks], '\n', Text0),
    string_concat(Text0, "\n", Text),
    setup_call_cleanup(
        asserta(code_text(Id, text, Text), Ref),
        colour_blocks(Id, Text, Prelude, Blocks, Ranges, Kinds0, Coloured,
                      Options),
        erase(Ref)).

colour_blocks(Id, Text, Prelude, Blocks, Ranges, Kinds0, Coloured, Options) :-
    maplist(block_code, Blocks, Kinds0, Codes),
    atomic_list_concat([Prelude|Codes], '\n', Code0),
    string_concat(Code0, "\n", Code),
    setup_call_cleanup(
        asserta(code_text(Id, code, Code), Ref),
        colour_fragments(code_blocks(Id, code), Fragments0),
        ( erase(Ref),
          xref_clean(code_blocks(Id, code))
        )),
    (   option(classify(false), Options)
    ->  Kinds = Kinds0
    ;   maplist(checked_kind(Fragments0), Kinds0, Ranges, Kinds)
    ),
    (   Kinds == Kinds0
    ->  answer_fragments(Text, Code, Kinds, Ranges, Answers),
        append(Fragments0, Answers, Fragments1),
        sort(1, @=<, Fragments1, Fragments2),
        maplist(top_fragment(Code), Fragments2, Fragments3),
        option(highlight(PIs), Options, []),
        option(highlight_class(Class), Options, highlight),
        maplist(highlight_fragment(PIs, Class), Fragments3, Fragments),
        maplist(block_html(code_blocks(Id, text), Fragments, Options),
                Kinds, Ranges, Coloured)
    ;   colour_blocks(Id, Text, Prelude, Blocks, Ranges, Kinds, Coloured,
                      Options)
    ).

not_prolog(_, -).

block_range(Block, Start-End, Start, Next) :-
    string_length(Block, Len),
    End is Start+Len,
    Next is End+1.

%   checked_kind(+Fragments, +Kind0, +Range, -Kind)
%
%   A block with a syntax error is not Prolog.  In a block with
%   queries, the answers are blanked and only the queries are checked.

checked_kind(Fragments, Kind, Start-End, text) :-
    Kind \== text,
    sub_term(F, Fragments),
    nonvar(F),
    F = fragment(S, _, Class, _),
    nonvar(Class),
    Class = syntax_error(_, _),
    S >= Start,
    S < End,
    !.
checked_kind(_, Kind, _, Kind).

%   block_code(+Block, +Kind, -Code) is det.
%
%   Code is Block with all text that is not Prolog replaced by white
%   space: all of a text block and the answers of a query block.

block_code(Block, program, Block) :-
    !.
block_code(Block, query, Code) :-
    !,
    split_string(Block, "\n", "", Lines0),
    query_lines(Lines0, out, Lines),
    atomic_list_concat(Lines, '\n', Code).
block_code(Block, text, Code) :-
    blank(Block, Code).

query_lines([], _, []).
query_lines([H|T0], State0, [L|T]) :-
    (   string_concat("?-", _, H)
    ->  State1 = in
    ;   State1 = State0
    ),
    (   State1 == in
    ->  L = H,
        (   query_end(H)
        ->  State = out
        ;   State = in
        )
    ;   blank(H, L),
        State = out
    ),
    query_lines(T0, State, T).

query_end(Line) :-
    split_string(Line, "", " \t", [L0]),
    (   sub_string(L0, B, _, _, "%")
    ->  sub_string(L0, 0, B, _, L1),
        split_string(L1, "", " \t", [L])
    ;   L = L0
    ),
    string_concat(_, ".", L).

blank(Text, Blank) :-
    string_codes(Text, Codes),
    maplist(blank_code, Codes, Blanks),
    string_codes(Blank, Blanks).

blank_code(0'\n, 0'\n) :- !.
blank_code(_, 0' ).

%   answer_fragments(+Text, +Code, +Kinds, +Ranges, -Fragments) is det.
%
%   Fragments are fragment(Start, End, answer, []) terms for the lines of
%   query blocks that hold text in Text and are blank in Code.

answer_fragments(Text, Code, Kinds, Ranges, Fragments) :-
    split_string(Text, "\n", "", TLines),
    split_string(Code, "\n", "", CLines),
    foldl(answer_line, TLines, CLines, Fragments0, 0, _),
    include(in_query_block(Kinds, Ranges), Fragments0, Fragments).

answer_line(TLine, CLine, Fragment, Start, Next) :-
    string_length(TLine, Len),
    Next is Start+Len+1,
    (   TLine \== CLine,
        split_string(TLine, "", " \t", [Content]),
        Content \== ""
    ->  End is Start+Len,
        Fragment = fragment(Start, End, answer, [])
    ;   Fragment = none
    ).

in_query_block(Kinds, Ranges, fragment(S, _, _, _)) :-
    nth1(I, Ranges, Start-End),
    S >= Start,
    S < End,
    !,
    nth1(I, Kinds, query).

%   top_fragment(+Code, +Fragment0, -Fragment)
%
%   source_to_html/3 renders a directive as a block element and omits
%   the newline after it.  Code blocks render queries and directives
%   as normal text, using the classes `query` and `decl`.

top_fragment(Code, fragment(S,E,directive,Sub), fragment(S,E,Class,Sub)) :-
    !,
    (   sub_string(Code, S, 2, _, "?-")
    ->  Class = query
    ;   Class = decl
    ).
top_fragment(_, Fragment, Fragment).

%   highlight_fragment(+PIs, +Class, +Fragment0, -Fragment)
%
%   Wrap the name of calls to PIs in a fragment of class Class.

highlight_fragment([], _, Fragment, Fragment) :-
    !.
highlight_fragment(PIs, Class, fragment(S,E,C,Sub0), Fragment) :-
    maplist(highlight_fragment(PIs, Class), Sub0, Sub),
    (   C = goal(_, Goal),
        highlight_goal(Goal, PIs)
    ->  Fragment = fragment(S,E,Class,[fragment(S,E,C,Sub)])
    ;   Fragment = fragment(S,E,C,Sub)
    ).

highlight_goal(Goal, PIs) :-
    callable(Goal),
    functor(Goal, Name, Arity, _),
    (   memberchk(Name/Arity, PIs)
    ->  true
    ;   Name == (>>)                    % yall lambda
    ->  memberchk((>>)/_, PIs)
    ).

%   block_html(+Src, +Fragments, +Options, +Kind, +Range, -Content)

block_html(_, _, _, text, _, -) :-
    !.
block_html(Src, Fragments, Options, _, Range, Content) :-
    option(id_prefix(Prefix), Options, ''),
    option(links(Links), Options, true),
    with_output_to(
        string(HTML),
        source_to_html(Src, stream(current_output),
                       [ header(false),
                         title(code),
                         line_numbers(false),
                         format_comments(false),
                         links(Links),
                         fragments(Fragments),
                         range(Range),
                         id_prefix(Prefix)
                       ])),
    load_html(string(HTML), DOM, [space(preserve)]),
    DOM = [element(pre, _, Content0)],
    strip_leading_newline(Content0, Content).

strip_leading_newline([H0|T], Content) :-
    atom(H0),
    sub_atom(H0, 0, 1, _, '\n'),
    !,
    sub_atom(H0, 1, _, 0, H),
    (   H == ''
    ->  Content = T
    ;   Content = [H|T]
    ).
strip_leading_newline(Content, Content).
