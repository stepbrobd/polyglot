
/* appended to nginx.c, where it replaces main. prints the units that the shared parsers read
   and the directives that this build knows, in the order in which nginx looks them up */

typedef struct {
    const char  *name;
    char       *(*set)(ngx_conf_t *cf, ngx_command_t *cmd, void *conf);
} probe_slot_t;

/* the setters that read cmd->post as a table */
#define PROBE_ENUM     ngx_conf_set_enum_slot
#define PROBE_BITMASK  ngx_conf_set_bitmask_slot

/* the setters that read it as a handler, by the middle of their names */
static probe_slot_t  probe_slots[] = {
    { "flag", ngx_conf_set_flag_slot },
    { "str", ngx_conf_set_str_slot },
    { "str_array", ngx_conf_set_str_array_slot },
    { "keyval", ngx_conf_set_keyval_slot },
    { "num", ngx_conf_set_num_slot },
    { "size", ngx_conf_set_size_slot },
    { "off", ngx_conf_set_off_slot },
    { "msec", ngx_conf_set_msec_slot },
    { "sec", ngx_conf_set_sec_slot },
    { NULL, NULL }
};


/* the first directive of the module that writes the same field. a directive without a field
   has the offset 0 as well */
static ngx_command_t *
probe_field(ngx_command_t *first, ngx_command_t *cmd)
{
    while (first->conf != cmd->conf || first->offset != cmd->offset
           || (cmd->offset == 0 && first->set != cmd->set))
    {
        first++;
    }

    return first;
}


static void
probe_command(ngx_command_t *first, ngx_command_t *cmd)
{
    probe_slot_t           *slot;
    ngx_conf_enum_t        *e;
    ngx_conf_post_t        *post;
    ngx_conf_bitmask_t     *mask;
    ngx_conf_deprecated_t  *old;
    ngx_conf_num_bounds_t  *bounds;

    printf("{\"name\":\"%s\",\"type\":%lu,\"field\":\"%s\"",
           cmd->name.data, (unsigned long) cmd->type,
           probe_field(first, cmd)->name.data);

    if (cmd->set == PROBE_ENUM) {
        printf(",\"slot\":\"enum\",\"tokens\":[");
        for (e = cmd->post; e->name.len; e++) {
            printf("%s\"%s\"", e == cmd->post ? "" : ",", e->name.data);
        }
        printf("]");

    } else if (cmd->set == PROBE_BITMASK) {
        printf(",\"slot\":\"bitmask\",\"tokens\":[");
        for (mask = cmd->post; mask->name.len; mask++) {
            printf("%s\"%s\"", mask == cmd->post ? "" : ",", mask->name.data);
        }
        printf("]");

    } else {
        for (slot = probe_slots; slot->name; slot++) {
            if (cmd->set != slot->set) {
                continue;
            }

            printf(",\"slot\":\"%s\"", slot->name);
            post = cmd->post;

            if (post && post->post_handler == ngx_conf_check_num_bounds) {
                bounds = cmd->post;
                printf(",\"bounds\":[%ld,%ld]", (long) bounds->low,
                       (long) bounds->high);

            } else if (post && post->post_handler == ngx_conf_deprecated) {
                old = cmd->post;
                printf(",\"successor\":\"%s\"", old->new_name);

            } else if (post) {
                printf(",\"handler\":true");
            }
        }
    }

    printf("}");
}


static off_t
probe_size(ngx_str_t *text)
{
    return ngx_parse_size(text);
}


static off_t
probe_msec(ngx_str_t *text)
{
    return ngx_parse_time(text, 0);
}


static off_t
probe_sec(ngx_str_t *text)
{
    return ngx_parse_time(text, 1);
}


/* each unit of one or two letters after a number, with what it multiplies the number by.
   ngx_parse_time also reads a second unit without a number, which adds nothing */
static void
probe_units(const char *name, off_t (*parse)(ngx_str_t *text))
{
    off_t        one, two;
    u_char       word[] = "1xx";
    ngx_str_t    text;
    const char  *a, *b, *next;
    const char  *letters = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";

    printf("\"%s\":[", name);
    next = "";
    text.data = word;

    for (a = letters; *a; a++) {
        word[1] = *a;
        text.len = 2;
        one = parse(&text);

        if (one != NGX_ERROR) {
            printf("%s[\"%c\",%lld]", next, *a, (long long) one);
            next = ",";
        }

        text.len = 3;

        for (b = letters; *b; b++) {
            word[2] = *b;
            two = parse(&text);

            if (two != NGX_ERROR && two != one) {
                printf("%s[\"%c%c\",%lld]", next, *a, *b, (long long) two);
                next = ",";
            }
        }
    }

    printf("]");
}


int
main(void)
{
    ngx_uint_t      i;
    ngx_command_t  *cmd;

    printf("\"units\":{");
    probe_units("size", probe_size);
    printf(",");
    probe_units("off", ngx_parse_offset);
    printf(",");
    probe_units("msec", probe_msec);
    printf(",");
    probe_units("sec", probe_sec);
    printf("},\"modules\":[");

    for (i = 0; ngx_modules[i]; i++) {
        printf("%s\n{\"name\":\"%s\",\"type\":%lu,\"directives\":[",
               i ? "," : "", ngx_module_names[i],
               (unsigned long) ngx_modules[i]->type);

        for (cmd = ngx_modules[i]->commands; cmd && cmd->name.len; cmd++) {
            printf("%s\n", cmd == ngx_modules[i]->commands ? "" : ",");
            probe_command(ngx_modules[i]->commands, cmd);
        }

        printf("]}");
    }

    printf("]\n");

    return 0;
}
