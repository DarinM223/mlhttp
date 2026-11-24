cat > smlnj-lib.mlb <<EOL
stubs.mlkit.sml
\$(SML_LIB)/smlnj-lib/Util/smlnj-lib.mlb
EOL

cat > smlnj-lib2.mlb <<EOL
\$(SML_LIB)/basis/basis.mlb
EOL

mlton -stop f smlnj-lib.mlb \
    | grep -v ".mlb" \
    | grep -v "/usr/local/lib/mlton/sml/basis/" \
    | grep -v "/usr/local/lib/mlton/targets/" \
    >> smlnj-lib2.mlb
rm smlnj-lib.mlb
mv smlnj-lib2.mlb smlnj-lib.mlb