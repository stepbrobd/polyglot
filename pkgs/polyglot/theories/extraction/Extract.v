From Corelib Require Import Extraction ExtrOcamlBasic.
From Polyglot Require Import Flow Grouping Observer Schedule Template.

Set Extraction Output Directory ".".
Extraction "flow.ml" Flow.check.
Extraction "grouping.ml" Grouping.group.
Extraction "observer.ml" Observer.check Observer.observe.
Extraction "schedule.ml" Schedule.check.
Extraction "template.ml" Template.complete.
