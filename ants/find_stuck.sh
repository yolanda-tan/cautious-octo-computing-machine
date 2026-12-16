# run in directory that contains output

for d in output/firstlevel/*/nlin/*; do
  [ -d "$d/transforms" ] || continue
  for a in "$d"/transforms/*_0GenericAffine.mat; do
    b=$(basename "$a" _0GenericAffine.mat)
    [ -s "$d/transforms/${b}_1Warp.nii.gz" ] || echo "$d $b"
  done
done | tee stuck_scans.txt
wc -l stuck_scans.txt
