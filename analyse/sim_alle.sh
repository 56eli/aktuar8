#!/bin/sh
# Alle Einstellungen aus analyse/plan.md nacheinander, die wichtigsten zuerst. Neustart macht bei der ersten fehlenden weiter.
for m in 20 10 40; do for s in 13 17; do for w in A B C D; do Rscript analyse/sim_haupt.R $w $m $s || exit 1; echo "$(date -u +%H:%M:%S) $w $m $s"; done; done; done
for w in A7 A_lang; do for s in 13 17; do Rscript analyse/sim_haupt.R $w 20 $s || exit 1; echo "$(date -u +%H:%M:%S) $w 20 $s"; done; done
Rscript analyse/sim_haupt.R A 80 13 && echo fertig
