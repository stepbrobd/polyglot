#include <err.h>
#include <stdint.h>
#include <stdio.h>

#include <isc/buffer.h>
#include <isc/log.h>
#include <isc/mem.h>
#include <isc/sockaddr.h>
#include <isccfg/check.h>
#include <isccfg/grammar.h>
#include <isccfg/log.h>
#include <isccfg/namedconf.h>

/* record every rejection and the number of exact decimal conversions */
int main(int argc, char **argv) {
  isc_mem_t *mem = NULL;
  isc_log_t *log = NULL;
  isc_logconfig_t *channels = NULL;
  cfg_parser_t *parser = NULL;
  isc_mem_create(&mem);
  isc_log_create(mem, &log, &channels);
  cfg_log_init(log);
  if (isc_log_usechannel(channels, "default_stderr", NULL, NULL) != ISC_R_SUCCESS ||
      cfg_parser_create(mem, log, &parser) != ISC_R_SUCCESS)
    errx(1, "failed to initialize BIND parser");
  /* cfg_parse_rawport reads a different token type from the global options */
  for (int i = 0; i < argc; ++i) {
    unsigned exact = 0, rejected = 0;
    const cfg_type_t *root = i ? &cfg_type_namedconf : &cfg_type_sockaddr;
    fputs(i ? argv[i] : "socket", stdout);
    for (unsigned j = 0; j <= UINT16_MAX + 2U; ++j) {
      unsigned n = j == UINT16_MAX + 2U ? UINT32_MAX : j;
      char text[128];
      isc_buffer_t b;
      cfg_obj_t *config = NULL;
      const cfg_obj_t *opts = NULL, *value = NULL;
      int len = i ? snprintf(text, sizeof(text), "options { %s %u; };", argv[i], n)
                  : snprintf(text, sizeof(text), "192.0.2.1 port %u", n);
      if (len < 0 || (size_t)len >= sizeof(text))
        errx(1, "invalid port sample");
      isc_buffer_constinit(&b, text, len);
      isc_buffer_add(&b, len);
      isc_result_t parsed =
          cfg_parse_buffer(parser, &b, "ports", 1, root, 0, &config);
      if (!i) {
        if (parsed == ISC_R_SUCCESS && cfg_obj_issockaddr(config) &&
            isc_sockaddr_getport(cfg_obj_assockaddr(config)) == n) {
          exact++;
        } else if (parsed == ISC_R_UNEXPECTEDTOKEN) {
          printf("\t%u", n);
          rejected++;
        }
      } else if (parsed == ISC_R_SUCCESS &&
                 cfg_map_get(config, "options", &opts) == ISC_R_SUCCESS &&
                 cfg_map_get(opts, argv[i], &value) == ISC_R_SUCCESS &&
                 cfg_obj_isuint32(value) && cfg_obj_asuint32(value) == n) {
        isc_result_t result = isccfg_check_namedconf(config, 0, log, mem);
        if (result == ISC_R_FAILURE)
          printf("\t%u", n);
        if (result == ISC_R_SUCCESS || result == ISC_R_FAILURE)
          exact++;
      }
      if (config)
        cfg_obj_destroy(parser, &config);
      cfg_parser_reset(parser);
      if (exact + rejected != j + 1U) {
        warnx("unexpected port conversion or result for %s", text);
        break;
      }
    }
    printf("\t%u\n", exact);
  }
  cfg_parser_destroy(&parser);
  isc_log_destroy(&log);
  isc_mem_detach(&mem);
  if (fflush(stdout) || ferror(stdout))
    err(1, "writing BIND port observations");
  return 0;
}
