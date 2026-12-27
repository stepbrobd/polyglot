From Corelib Require Import Extraction ExtrOcamlBasic.
From Polyglot Require Import Grouping Template.

Set Extraction Output Directory ".".
Extraction "grouping.ml" Grouping.group.
Extraction "template.ml" Template.complete.
