%glr-parser
%expect-rr 1
%token <s> ROUTE
%token END CLI
%precedence LOW
%initial-action { prepare(); }
%start config
%%
#line 20 "proto/static/config.Y"
config: conf_entries END | CLI;
conf_entries: ROUTE { a(); } END %prec LOW { finish(); }
#line 4 "proto/bgp/config.Y"
            | ROUTE { b(); } END %prec LOW { close(); }
;
%%
