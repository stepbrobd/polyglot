#include <err.h>
#include <stdio.h>
#include <string.h>

#include <isccfg/grammar.h>
#include <isccfg/namedconf.h>

/* clause flags share a word with the zone applicability mask */
static const unsigned zones =
    CFG_ZONE_PRIMARY | CFG_ZONE_SECONDARY | CFG_ZONE_STUB | CFG_ZONE_HINT |
    CFG_ZONE_FORWARD | CFG_ZONE_STATICSTUB | CFG_ZONE_REDIRECT |
    CFG_ZONE_DELEGATION | CFG_ZONE_INVIEW | CFG_ZONE_MIRROR;

static const struct {
  unsigned bit;
  const char *name;
} flags[] = {
    {CFG_CLAUSEFLAG_MULTI, "multi"},
    {CFG_CLAUSEFLAG_OBSOLETE, "obsolete"},
    {CFG_CLAUSEFLAG_CALLBACK, "callback"},
    {CFG_CLAUSEFLAG_TESTONLY, "testonly"},
    {CFG_CLAUSEFLAG_NOTCONFIGURED, "notconfigured"},
    {CFG_CLAUSEFLAG_EXPERIMENTAL, "experimental"},
    {CFG_CLAUSEFLAG_NODOC, "nodoc"},
    {CFG_CLAUSEFLAG_DEPRECATED, "deprecated"},
    {CFG_CLAUSEFLAG_ANCIENT, "ancient"},
};

static void print_flags(const cfg_clausedef_t *clause) {
  unsigned bits = clause->flags & ~zones;
  const char *sep = "";
  putchar('\t');
  for (size_t i = 0; i < sizeof flags / sizeof flags[0]; i++) {
    if (bits & flags[i].bit) {
      printf("%s%s", sep, flags[i].name);
      sep = ",";
      bits &= ~flags[i].bit;
    }
  }
  if (bits)
    errx(1, "%s has unknown clause flags %#x", clause->name, bits);
}

/* the probe writes tab-separated fields, jq handles JSON escaping */
static void field(const char *text) {
  if (strpbrk(text, "\t\r\n"))
    errx(1, "unexpected separator in BIND descriptor");
  printf("\t%s", text);
}

static void print_clause(const char *scope, const cfg_clausedef_t *c) {
  const cfg_type_t *type = c->type;
  if (!type && !(c->flags & CFG_CLAUSEFLAG_ANCIENT))
    errx(1, "missing type for %s.%s", scope, c->name);

  /* identify codecs by descriptor or parser, names are diagnostic */
  fputs(scope, stdout);
  field(c->name);
  field(type && type->name ? type->name : "");
  const char *const *choices = NULL;
  if (type == &cfg_type_boolean)
    field("boolean");
  else if (type == &cfg_type_uint32)
    field("uint32");
  else if (type && type->parse == cfg_parse_enum) {
    field("enum");
    choices = type->of;
    if (!choices || !*choices)
      errx(1, "empty enum for %s.%s", scope, c->name);
  } else
    field("other");
  print_flags(c);
  if (choices)
    for (; *choices; choices++)
      field(*choices);
  putchar('\n');
}

static void describe(const char *scope, const cfg_type_t *map, unsigned zone) {
  if (!map || !map->of || map->rep != &cfg_rep_map ||
      (map->parse != cfg_parse_mapbody && map->parse != cfg_parse_map))
    errx(1, "expected a BIND clause map for %s", scope);

  for (const cfg_clausedef_t *const *sets = map->of; *sets; sets++) {
    for (const cfg_clausedef_t *c = *sets; c->name; c++) {
      if (zone && !(c->flags & zone))
        continue;
      print_clause(scope, c);

      if (map == &cfg_type_namedconf && !strcmp(c->name, "options"))
        describe("options", c->type, 0);
    }
  }
}

int main(void) {
  describe("named", &cfg_type_namedconf, 0);
  describe("zone.primary", &cfg_type_zoneopts, CFG_ZONE_PRIMARY);
  if (fflush(stdout) || ferror(stdout))
    err(1, "writing BIND descriptors");
  return 0;
}
