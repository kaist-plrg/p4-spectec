" Vim syntax file for the P4-SpecTec DSL
" Syntax reference: p4spectec/core/src/frontend/lexer.rs

if exists("b:current_syntax")
  finish
endif

" Identifiers may contain primes: x', C'', typedExp_out'*
syn iskeyword @,48-57,_,39

" Plain identifiers; consuming them keeps a prime from opening an operator
syn match spectecIdent "\<\h\k*" contains=NONE

" Module qualifier of a name: M#x, $M#f, M#t<...>
syn match spectecQualifier "\<\u\k*#\ze\h"

" Keywords
syn keyword spectecKeyword extern tbl builtin if otherwise debug
syn keyword spectecKeyword syntax                             nextgroup=spectecTypeName    skipwhite
syn keyword spectecKeyword relation                           nextgroup=spectecRelName     skipwhite
syn keyword spectecKeyword var                                nextgroup=spectecName        skipwhite
syn keyword spectecKeyword dec def                            nextgroup=spectecFunction    skipwhite
syn keyword spectecKeyword rule rulegroup                     nextgroup=spectecRuleName    skipwhite
syn keyword spectecKeyword mod use                            nextgroup=spectecModule      skipwhite

" Built-in types
syn keyword spectecType bool nat int text

" Constants / literals
syn keyword spectecConstant eps true false

" Hint clause: hint( ... )
syn match spectecHint "\<hint\ze("

" Names after declaration keywords
syn match spectecTypeName "\<\h\k*"        display contained
syn match spectecRelName  "\<\h\k*"        display contained
syn match spectecName     "\<\h\k*"        display contained
syn match spectecFunction "\$\?\<\h\k*"    display contained
syn match spectecModule   "\<\u\k*"        display contained

" Rule names after rule/rulegroup, with optional /variant suffix
syn match spectecRuleName "\<\h\k*" display contained nextgroup=spectecRuleVariant
syn match spectecRuleVariant "/\k*" display contained

" Delimiters
syn match spectecDelimiter "[(){}[\]]"

" Single-character operators first, so longer spellings below win
syn match spectecOperator "[:;,.|=<>~?^$@*/\\+%-]"

" Notational / turnstile operators
syn match spectecOperator "==>"
syn match spectecOperator "<=>"
syn match spectecOperator "=>_\?"
syn match spectecOperator "->_\?"
syn match spectecOperator "\~>\*\?"
syn match spectecOperator "|-"
syn match spectecOperator "-|"

" Logical
syn match spectecOperator "/\\"
syn match spectecOperator "\\/"

" Comparison / assignment / list
syn match spectecOperator "=/="
syn match spectecOperator "<="
syn match spectecOperator ">="
syn match spectecOperator ":="
syn match spectecOperator "::"
syn match spectecOperator ":/"
syn match spectecOperator "<:"
syn match spectecOperator "<-"
syn match spectecOperator ">("
syn match spectecOperator "\~\~"
syn match spectecOperator "++"
syn match spectecOperator "\.\.\.\?"

" Silent tag: _UPID, unless a ( or < follows (then it is a call)
syn match spectecTag "\<_\u\k*\>[(<]\@!"

" Dot-prefixed field id: .id
syn match spectecField "\.\h\k*"

" Strings
syn region spectecString start='"' skip='\\\\\|\\"' end='"' oneline contains=spectecEscape
syn match  spectecEscape contained '\\\(u{\x\+}\|[0-9A-F]\{2}\|[nrt\\''"]\)'

" Numbers: decimal and uppercase hex, with single _ separators
syn match spectecNumber '\<0x[0-9A-F]\+\(_[0-9A-F]\+\)*\>'
syn match spectecNumber '\<\d\+\(_\d\+\)*\>'

" Backtick target brackets: `( `) `[ `] `{ `} `< `>
syn match spectecTickBracket "`[()[\]{}<>]"

" Premise marker, naming the relation for -- Rel: premises
syn match spectecOperator "--" nextgroup=spectecPremiseRel skipwhite
syn match spectecPremiseRel "\<\(\u\k*#\)\?\h\k*\ze\s*:[:=/]\@!" display contained

" Function call: $name, $M#name
syn match spectecCall "\$\(\u\k*#\)\?\h\k*"

" Holes: % %N %% !%
syn match spectecHole "%\d\+\(_\d\+\)*"
syn match spectecHole "%%"
syn match spectecHole "!%"

" %latex directive (after holes, so % does not split it)
syn match spectecDirective "%latex\>"

" Type arguments fused to a name: $f<X>(...), map<K, V>
syn region spectecTypeArgs matchgroup=spectecOperator start="\k\@1<=<" end=">" oneline
      \ contains=spectecTypeArg,spectecType,spectecTypeArgs,spectecOperator,spectecDelimiter
syn match spectecTypeArg "\<\h\k*" display contained

" Concrete operator literal: '...', closed on the same line, no escapes
syn region spectecOperatorLit start="'" end="'" oneline

" Comments last, so ; and ( never claim their start
"   ;; line comment
"   (; ... ;) block comment (nestable)
syn match  spectecLineComment ";;.*$" contains=@Spell
syn region spectecBlockComment start="(;" end=";)" contains=spectecBlockComment,@Spell

syn sync ccomment spectecBlockComment minlines=50

" Highlighting links
hi def link spectecLineComment    Comment
hi def link spectecBlockComment   Comment
hi def link spectecKeyword        Keyword
hi def link spectecType           Type
hi def link spectecTypeName       Type
hi def link spectecTypeArg        Type
hi def link spectecConstant       Constant
hi def link spectecDirective      PreProc
hi def link spectecHint           PreProc
hi def link spectecString         String
hi def link spectecEscape         SpecialChar
hi def link spectecOperatorLit    String
hi def link spectecNumber         Number
hi def link spectecName           Identifier
hi def link spectecFunction       Function
hi def link spectecCall           Function
hi def link spectecRelName        Function
hi def link spectecModule         Include
hi def link spectecQualifier      Include
hi def link spectecRuleName       Function
hi def link spectecPremiseRel     Function
hi def link spectecRuleVariant    Identifier
hi def link spectecTag            Special
hi def link spectecField          Identifier
hi def link spectecTickBracket    Delimiter
hi def link spectecHole           Special
hi def link spectecOperator       Operator
hi def link spectecDelimiter      Delimiter

let b:current_syntax = "spectec"
