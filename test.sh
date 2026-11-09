mlton -const 'Exn.keepHistory true' tests/tests.mlb
if [ $? -ne 0 ]; then
    echo "compilation failed"
    exit 1
fi
./tests/tests