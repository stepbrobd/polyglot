#define _GNU_SOURCE
#include <fcntl.h>
#include <sys/un.h>
#include <unistd.h>
#include "test/birdtest.h"
#include "test/bt-utils.h"
#include "nest/protocol.h"
#include "filter/filter.h"
#include "proto/bgp/bgp.h"
#include "sysdep/unix/unix.h"

_Static_assert(sizeof(((struct sockaddr_un *)0)->sun_path) == 108, "unexpected CLI path limit");

static int read_config(byte *buf, uint max, int fd)
{
  int n = read(fd, buf, max);
  if (n < 0)
    cf_error("Cannot read configuration");
  return n;
}

static const char *policy(const struct filter *filter)
{
  if (filter == FILTER_ACCEPT)
    return "all";
  if (filter == FILTER_REJECT)
    return "none";
  if (filter == FILTER_UNDEF)
    return "unset";
  return "filter";
}

static void channel(struct proto_config *proto, uint family)
{
  struct channel_config *ch = proto_cf_find_channel(proto, family);
  if (ch)
    printf(" %s/%s", policy(ch->in_filter), policy(ch->out_filter));
  else
    printf(" -");
}

static void observe_med(const struct filter *filter, int input)
{
  /* BIRD 2 passes a route by reference for copy-on-write */
#ifdef REF_COW
  rta attrs = {0};
  rte route = { .attrs = &attrs }, *r = &route;
  if (input >= 0)
    bgp_set_attr_u32(&attrs.eattrs, tmp_linpool, BA_MULTI_EXIT_DISC, BAF_OPTIONAL, input);
  enum filter_return action = f_run(filter, &r, tmp_linpool, FF_SILENT);
  eattr *med = bgp_find_attr(r->attrs->eattrs, BA_MULTI_EXIT_DISC);
#else
  rte route = {0};
  if (input >= 0)
    bgp_set_attr_u32(&route.attrs, BA_MULTI_EXIT_DISC, BAF_OPTIONAL, input);
  enum filter_return action = f_run(filter, &route, FF_SILENT);
  eattr *med = bgp_find_attr(route.attrs, BA_MULTI_EXIT_DISC);
#endif
  if (input < 0)
    printf("- ");
  else
    printf("%d ", input);
  printf("%s ", filter_return_str(action));
  if (med)
    printf("%u\n", (uint) med->u.data);
  else
    puts("-");
}

static void peers(const struct config *cfg)
{
  const struct proto_config *proto;
  WALK_LIST(proto, cfg->protos) {
    if (proto->protocol != &proto_bgp)
      continue;

    const struct bgp_config *p = (const struct bgp_config *) proto;
    char source[128], remote[128];
    bsprintf(source, "%I", p->local_ip);
    bsprintf(remote, "%I", p->remote_ip);
    const char *mode = p->peer_type == BGP_PT_EXTERNAL ? "external" :
                       p->peer_type == BGP_PT_INTERNAL ? "internal" : "-";
    printf("%s %s %s %u %u %s %u %u %s %u %d %u\n", proto->name,
           proto->disabled ? "true" : "false", ipa_zero(p->local_ip) ? "-" : source,
           p->local_as, (uint) p->local_port, remote, p->remote_as, (uint) p->remote_port,
           mode, p->hold_time, p->multihop, p->connect_delay_time);
  }
}

int trace;

int main(int argc, char **argv)
{
  if (argc < 2 || argc > 4)
    return 2;

  bt_init(1, argv);
  bt_bird_init();
  trace = argc == 3 && !strcmp(argv[2], "--trace");

  /* observe parser state before any configuration commit or protocol startup */
  struct config *cfg = config_alloc(argv[1]);
  /* birdtest stubs sysdep_preconfig, which normally initializes logfiles */
  init_list(&cfg->logfiles);
  parse_and_exit = 1;
  cfg->file_fd = open(argv[1], O_RDONLY);
  if (cfg->file_fd < 0)
    return 2;
  cf_read_hook = read_config;
  int ok = config_parse(cfg);
  close(cfg->file_fd);
  if (!ok) {
    fprintf(stderr, "line %d %s\n", cfg->err_lino, cfg->err_msg);
    return 1;
  }

  if (trace)
    return 0;
  if (argc == 2) {
    peers(cfg);
    return 0;
  }

  struct symbol *sym = cf_find_symbol(cfg, argv[2]);
  if (sym && sym->class == SYM_FILTER) {
    observe_med(sym->filter, -1);
    observe_med(sym->filter, 0);
    observe_med(sym->filter, 7);
    observe_med(sym->filter, 8);
    return 0;
  }

  if (!sym || sym->class != SYM_PROTO || sym->proto->protocol != &proto_bgp) {
    fprintf(stderr, "No BGP protocol or filter named %s\n", argv[2]);
    return 1;
  }

  if (argc == 4) {
    if (!strcmp(argv[3], "--timers")) {
      printf("%u %u %u\n", cfg->watchdog_warning, cfg->watchdog_timeout, cfg->latency_limit);
      return 0;
    }
    if (!strcmp(argv[3], "--defaults")) {
      printf("%s %u %d\n", cfg->hostname ? cfg->hostname : "-", (uint) cfg->gr_wait,
             sym->proto->debug != 0);
      return 0;
    }
    struct bgp_channel_config *ch = (struct bgp_channel_config *) proto_cf_find_channel(sym->proto, NET_IP4);
    if (!ch)
      return 1;
#ifdef RIK_PREFILTER
    if (!strcmp(argv[3], "--policy")) {
      char net[128];
      if (ch->c.out_subprefix)
        bsprintf(net, "%N", ch->c.out_subprefix);
      printf("%s %s %d %u\n", policy(ch->c.out_filter), ch->c.out_subprefix ? net : "-",
             ch->import_table, ch->c.in_keep);
      return 0;
    }
#endif
    if (strcmp(argv[3], "--channel"))
      return 2;
    printf("%u %d %d %u %d %s %s\n", (uint) ch->c.preference,
           ch->next_hop_self == NH_IBGP, ch->add_path == BGP_ADD_PATH_RX,
           ch->c.rx_limit.limit, ch->c.rx_limit.action == PLA_DISABLE,
           ch->igp_table_ip4 ? ch->igp_table_ip4->name : "-",
           ch->igp_table_ip6 ? ch->igp_table_ip6->name : "-");
    return 0;
  }
  struct bgp_config *p = (struct bgp_config *) sym->proto;
  char source[128], remote[128];
  bsprintf(source, "%I", p->local_ip);
  bsprintf(remote, "%I", p->remote_ip);
  printf("%s %u %s %u %u %d %u", ipa_zero(p->local_ip) ? "-" : source,
         p->local_as, remote, p->remote_as, p->hold_time, p->multihop,
         p->connect_delay_time);
  channel(sym->proto, NET_IP4);
  channel(sym->proto, NET_IP6);
  putchar('\n');
  return 0;
}
