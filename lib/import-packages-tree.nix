{ lib }:

{ dir
, currentFinal
, currentPrev
, inheritedArgs ? { }
}:

let
  inherit (lib)
    callPackageWith
    childDirsWithDefault
    importPackagesTree
    isAttrs
    isDerivation
    isFunction
    length
    makeScope
    mkDynamicAttrs
    pathExists
    tryEval
    ;

  callArgs = (inheritedArgs.pkgsFinal or currentFinal) // currentFinal // inheritedArgs;
in
mkDynamicAttrs {
  inherit dir;
  fun =
    name:
    let
      pkg = dir + "/${name}";
      hasDefaultNix = pathExists (pkg + "/default.nix");
      childScopeNames = if !hasDefaultNix then childDirsWithDefault pkg else [ ];
      hasChildScopes = length childScopeNames > 0;

      hasScopeAttr = !hasDefaultNix && currentPrev ? ${name};
      scopeEval =
        if hasScopeAttr then
          tryEval currentPrev.${name}
        else
          {
            success = false;
            value = null;
          };
      hasScopeValue = scopeEval.success;
      scopeValue = if hasScopeValue then scopeEval.value else null;
      hasOverrideScope = hasScopeValue && isAttrs scopeValue && scopeValue ? overrideScope;
      hasExtend = hasScopeValue && isAttrs scopeValue && scopeValue ? extend;

      isScope = hasScopeValue && isAttrs scopeValue && !isDerivation scopeValue && (hasOverrideScope || hasExtend);
      scopeOverride =
        if hasOverrideScope then
          scopeValue.overrideScope
        else
          scopeValue.extend;

      isPlainSet = hasScopeValue && isAttrs scopeValue && !isDerivation scopeValue && !isScope;
    in
    if hasDefaultNix then
      let
        imported = import pkg;
      in
      if !isFunction imported then
        imported
      else
        callPackageWith callArgs pkg { }
    else if isScope then
      scopeOverride
        (
          scopeFinal: scopePrev:
          importPackagesTree {
            dir = pkg;
            currentFinal = scopeFinal;
            currentPrev = scopePrev;
            inheritedArgs = inheritedArgs // {
              "${name}Final" = scopeFinal;
              "${name}Prev" = scopePrev;
            };
          }
        )
    else if isPlainSet && hasChildScopes then
      scopeValue
      // importPackagesTree {
        dir = pkg;
        currentFinal = currentFinal.${name};
        currentPrev = scopeValue;
        inheritedArgs = inheritedArgs // {
          "${name}Final" = currentFinal.${name};
          "${name}Prev" = scopeValue;
        };
      }
    else if hasChildScopes then
      makeScope callPackageWith
        (
          localScopeFinal:
          importPackagesTree {
            dir = pkg;
            currentFinal = localScopeFinal;
            currentPrev = { };
            inheritedArgs = inheritedArgs // {
              "${name}Final" = localScopeFinal;
              "${name}Prev" = localScopeFinal;
            };
          }
        )
    else
      throw "path ${toString pkg} has no default.nix and is not a scope";
}
