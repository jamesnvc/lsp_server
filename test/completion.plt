:- module(completion_t, []).

:- use_module(library(plunit)).

:- include('../prolog/_lsp_path_add.pl').
:- use_module(lsp(lsp_completion)).

:- use_module(library(filesex), [relative_file_name/3]).

:- begin_tests(completion_t).

test('Completion candidates',
     [ true( Candidates =@= [#{insertText:"sub_atom(${1:+Atom}, ${2:?Before}, ${3:?Length}, ${4:?After}, ${5:?SubAtom})$0",
                               insertTextFormat:2,
                               label:"sub_atom/5"},
                             #{insertText:"sub_atom_icasechk(${1:+Haystack}, ${2:?Start}, ${3:+Needle})$0",
                               insertTextFormat:2,
                               label:"sub_atom_icasechk/3"},
                             #{insertText:"sub_string(${1:+String}, ${2:?Before}, ${3:?Length}, ${4:?After}, ${5:?SubString})$0",
                               insertTextFormat:2,
                               label:"sub_string/5"},
                             #{insertText:"subsumes_term(${1:@Generic}, ${2:@Specific})$0",
                               insertTextFormat:2,
                               label:"subsumes_term/2"},
                             #{insertText:"succ(${1:?Int1}, ${2:?Int2})$0",
                               insertTextFormat:2,
                               label:"succ/2"}
                             ] ) ]) :-
    context_module(ThisModule),
    module_property(ThisModule, file(ThisFile)),
    relative_file_name(InputFile, ThisFile, './completion_input.pl'),
    completions_at(InputFile, line_char(4, 6), Candidates0),
    sort(label, @=<, Candidates0, Candidates).


:- end_tests(completion_t).
