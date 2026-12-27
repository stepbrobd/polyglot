From Corelib Require Import Extraction ExtrOcamlBasic.
From Polyglot Require Import Grouping Observer Template.

Set Extraction Output Directory ".".
Extraction "grouping.ml" Grouping.group.
Extraction "observer.ml" Observer.check Observer.observe.
Extraction "template.ml" Template.complete.
