#include <err.h>
#include <stdio.h>
#include <string.h>

#include <isccfg/grammar.h>
#include <isccfg/namedconf.h>

struct flag {
  unsigned bit;
  const char *name;
};

static const struct flag zones[] = {
    {CFG_ZONE_PRIMARY, "zone.primary"},
    {CFG_ZONE_SECONDARY, "zone.secondary"},
    {CFG_ZONE_MIRROR, "zone.mirror"},
    {CFG_ZONE_FORWARD, "zone.forward"},
    {CFG_ZONE_HINT, "zone.hint"},
    {CFG_ZONE_STUB, "zone.stub"},
    {CFG_ZONE_STATICSTUB, "zone.static-stub"},
    {CFG_ZONE_REDIRECT, "zone.redirect"},
    {CFG_ZONE_INVIEW, "zone.in-view"},
};

static const struct flag flags[] = {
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

static void print_flags(unsigned bits) {
  const char *sep = "";
  putchar('\t');
  for (size_t i = 0; i < sizeof flags / sizeof flags[0]; i++) {
    if (bits & flags[i].bit) {
      printf("%s%s", sep, flags[i].name);
      sep = ",";
    }
  }
}

/* the probe writes tab-separated fields, jq handles JSON escaping */
static void field(const char *text) {
  if (strpbrk(text, "\t\r\n"))
    errx(1, "unexpected separator in BIND descriptor");
  printf("\t%s", text);
}

static void syntax(void *arg, const char *text, int len) {
  if (memchr(text, '\t', len) || memchr(text, '\n', len) ||
      memchr(text, '\r', len))
    errx(1, "%s has multiline grammar outside a map", (char *)arg);
  fwrite(text, 1, len, stdout);
}

struct ancestor {
  const cfg_type_t *type;
  const struct ancestor *parent;
};

/* positional fields follow their parent in order, maps start a new scope */
static const cfg_type_t *descriptor(const char *path, const cfg_type_t *type,
                                    const struct ancestor *parent) {
  const cfg_type_t *map = NULL, *item = NULL;
  const cfg_tuplefielddef_t *fields = NULL;
  const char *const *choices = NULL;
  const char *codec = "other";
  size_t count = 0;
  const struct ancestor here = {type, parent};
  for (const struct ancestor *p = parent; p; p = p->parent)
    if (p->type == type)
      errx(1, "%s has a recursive descriptor", path);

  field(type && type->name ? type->name : "");
  if (type == &cfg_type_boolean)
    codec = "boolean";
  else if (type == &cfg_type_uint32)
    codec = "uint32";
  else if (type == &cfg_type_qstring)
    codec = "quoted";
  else if (type == &cfg_type_astring)
    codec = "string";
  else if (type && type->parse == cfg_parse_enum) {
    codec = "enum";
    choices = type->of;
    if (type->rep != &cfg_rep_string || !choices || !*choices)
      errx(1, "%s has an invalid enum", path);
  } else if (type && type->parse == cfg_parse_tuple) {
    codec = "tuple";
    fields = type->of;
    if (type->rep != &cfg_rep_tuple || !fields || !fields->name)
      errx(1, "%s has an invalid tuple", path);
    while (fields[count].name)
      count++;
  } else if (type && type->parse == cfg_parse_bracketed_list) {
    codec = type == &cfg_type_bracketed_aml ? "aml" : "list";
    item = type->of;
    if (type->rep != &cfg_rep_list || !item)
      errx(1, "%s has an invalid list", path);
    count = 1;
  } else if (type && (type->parse == cfg_parse_map ||
                      type->parse == cfg_parse_named_map ||
                      type->parse == cfg_parse_netprefix_map)) {
    codec = type->parse == cfg_parse_named_map       ? "named-map"
            : type->parse == cfg_parse_netprefix_map ? "netprefix-map"
                                                     : "map";
    if (type == &cfg_type_zoneopts)
      codec = "zone-map";
    else
      map = type;
  }
  field(codec);
  printf("\t%zu\t", count);
  if (type && !strcmp(codec, "other") && type->doc)
    cfg_print_grammar(type, 0, syntax, (void *)path);
  if (choices)
    for (; *choices; choices++)
      field(*choices);
  putchar('\n');

  for (size_t i = 0; i < count; i++) {
    const char *name = item ? "item" : fields[i].name;
    const cfg_type_t *child = item ? item : fields[i].type;
    char nested[strlen(path) + strlen(name) + 2];
    snprintf(nested, sizeof nested, "%s.%s", path, name);
    if (!child)
      errx(1, "%s has no type", nested);
    if (fields && fields[i].flags)
      errx(1, "%s has unknown field flags %#x", nested, fields[i].flags);
    field(name);
    putchar('\t');
    map = descriptor(nested, child, &here);
    if (map && (item || i + 1 != count))
      errx(1, "%s has a map outside the last tuple field", nested);
  }
  return map;
}

static void describe(const char *scope, const cfg_type_t *map, unsigned zone,
                     const struct ancestor *parent) {
  if (!map->of || map->rep != &cfg_rep_map)
    errx(1, "expected a BIND clause map for %s", scope);

  /* the zone mask shares the flag word. Delegation has no cfg_test export */
  unsigned known = CFG_ZONE_DELEGATION;
  for (size_t i = 0; i < sizeof zones / sizeof zones[0]; i++)
    known |= zones[i].bit;
  for (size_t i = 0; i < sizeof flags / sizeof flags[0]; i++)
    known |= flags[i].bit;
  const struct ancestor here = {map, parent};
  for (const cfg_clausedef_t *const *sets = map->of; *sets; sets++) {
    for (const cfg_clausedef_t *c = *sets; c->name; c++) {
      if (c->flags & ~known)
        errx(1, "%s.%s has unknown clause flags %#x", scope, c->name,
             c->flags & ~known);
      if (zone && !(c->flags & zone))
        continue;
      char path[strlen(scope) + strlen(c->name) + 2];
      snprintf(path, sizeof path, "%s.%s", scope, c->name);
      if (!c->type && !(c->flags & CFG_CLAUSEFLAG_ANCIENT))
        errx(1, "%s has no type", path);
      fputs(scope, stdout);
      field(c->name);
      print_flags(c->flags);
      const cfg_type_t *child = descriptor(path, c->type, &here);
      if (child) {
        int root = map == &cfg_type_namedconf &&
                   (!strcmp(c->name, "options") || !strcmp(c->name, "view"));
        describe(root ? c->name : path, child, 0, &here);
      }
    }
  }
}

int main(void) {
  if (cfg_type_namedconf.parse != cfg_parse_mapbody ||
      cfg_type_zoneopts.parse != cfg_parse_map)
    errx(1, "expected BIND named.conf and zone maps");
  describe("named", &cfg_type_namedconf, 0, NULL);
  for (size_t i = 0; i < sizeof zones / sizeof zones[0]; i++)
    describe(zones[i].name, &cfg_type_zoneopts, zones[i].bit, NULL);
  if (fflush(stdout) || ferror(stdout))
    err(1, "writing BIND descriptors");
  return 0;
}
