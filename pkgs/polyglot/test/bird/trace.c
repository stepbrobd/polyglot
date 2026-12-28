/* compiled in the Flex scanner, where the complete quoted lexeme is available */
void trace_shift(int token)
{
  switch (token) {
    case TEXT:
      printf("s\"%s\"\n", quoted_buffer_data);
      break;
    case CF_SYM_KNOWN: case CF_SYM_UNDEFINED:
    case CF_SYM_METHOD_BARE: case CF_SYM_METHOD_ARGS:
    case ENUM_TOKEN:
      if (*yytext == '\'')
        printf("s'%s'\n", quoted_buffer_data);
      else
        printf("s%s\n", yytext);
      break;
    case VPN_RD:
      /* the scanner splits an IPv4 route distinguisher in place */
      if (memchr(yytext, 0, yyleng)) {
        printf("s%s:%s\n", yytext, yytext + strlen(yytext) + 1);
        break;
      }
      /* fall through */
    case NUM: case IP4: case IP6: case MAC_: case BYTETEXT:
      printf("s%s\n", yytext);
      break;
    default:
      puts("s");
  }
}
