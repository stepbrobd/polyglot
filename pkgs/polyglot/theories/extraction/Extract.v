From Corelib Require Import Extraction ExtrOcamlBasic.
From Polyglot Require Import Derivation Flow Grouping Observer Pruning Resolution Schedule Template.

Set Extraction Output Directory ".".
Extraction "derivation.ml" Derivation.render Pruning.trim.
Extraction "flow.ml" Flow.check.
Extraction "grouping.ml" Grouping.group.
Extraction "observer.ml" Observer.check Observer.observe.
Extraction "resolution.ml" Resolution.analyze Resolution.members.
Extraction "schedule.ml" Schedule.check.
Extraction "template.ml" Template.complete.
