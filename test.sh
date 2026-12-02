mlton -const 'Exn.keepHistory true' \
    -link-opt -lssl \
    -link-opt -lcrypto \
    tests/tests.mlb
if [ $? -ne 0 ]; then
    echo "compilation failed"
    exit 1
fi
./tests/tests

if command -v poly >/dev/null 2>&1; then
    ./test_polyml.sh
fi

if command -v mlkit >/dev/null 2>&1; then
    ./test_mlkit.sh
fi
