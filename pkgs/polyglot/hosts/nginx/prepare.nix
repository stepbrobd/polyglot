{ nginx, nginx-doc }:
nginx.overrideAttrs (old: {
  pname = "nginx-registry";
  outputs = [ "out" ];
  # keep the source without the changes of the package
  prePatch = ''
    cp -R . "$TMPDIR/upstream"
  '';
  postPatch = old.postPatch + ''
    substituteInPlace src/core/nginx.c --replace-fail \
      'main(int argc, char *const *argv)' 'ngx_main(int argc, char *const *argv)'
    cat ${./probe.c} >> src/core/nginx.c
  '';
  installPhase = ''
    mkdir -p "$out/auto" "$out/xml/en/docs"
    cp "$TMPDIR/upstream/auto/options" "$out/auto/"
    cp -R "$TMPDIR/upstream/src" "$out/"
    cp -R ${nginx-doc.src}/xml/en/docs/{ngx_core_module.xml,http,mail,stream} "$out/xml/en/docs/"
    echo ${old.version} > "$out/VERSION"
    list() {
      (cd "$out" && "$@" | LC_ALL=C sort | sed 's/.*/"&"/' | paste -sd,)
    }
    {
      echo '{"sources":['
      list grep -rl --include='*.c' ngx_command_t src
      echo '],"manuals":['
      list find xml -name 'ngx_*_module.xml'
      echo '],"modules":'
      objs/nginx
      echo '}'
    } > "$out/registry.json"
  '';
  disallowedReferences = [ ];
  doInstallCheck = false;
})
