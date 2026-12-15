The first loop has a one-sided bound. The second has an equality, which
should appear only when exact witnesses are enabled.

  $ witness() {
  >   goblint --set 'ana.activated[+]' sparseOctagons --enable ana.sv-comp.functions \
  >     --disable ana.base.invariant.enabled --enable witness.yaml.enabled \
  >     --set witness.yaml.invariant-types '["loop_invariant"]' "$1" witness.invariant.exact \
  >     11-witness-equalities.c > /dev/null
  > }
  $ witness --enable
  $ sed -n 's/^ *value: //p' witness.yml | sort
  x == y
  y >= x
  $ witness --disable
  $ sed -n 's/^ *value: //p' witness.yml | sort
  y >= x
