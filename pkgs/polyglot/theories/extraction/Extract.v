From Corelib Require Import Extraction ExtrOcamlBasic.
From Stdlib Require Import ExtrOcamlZBigInt.
From Polyglot Require Import Bounds Derivation Pruning Resolution Template.

Set Extraction Output Directory ".".
Extraction "bounds.ml" Bounds.bounds.
Extraction "derivation.ml" Derivation.render Pruning.trim.
Extraction "resolution.ml" Resolution.analyze Resolution.members.
Extraction "template.ml" Template.complete.
