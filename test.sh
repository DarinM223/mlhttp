mlton -const 'Exn.keepHistory true' \
    -link-opt -lssl \
    -link-opt -lcrypto \
    tests/tests.mlb
if [ $? -ne 0 ]; then
    echo "compilation failed"
    exit 1
fi
./tests/tests