if (helperThreadCount() === 0)
    quit();

// Copying from a view on growable shared memory must not write past the end of
// the copy when another thread makes the memory bigger on the way, and making a
// view must not fail then.

const ROUNDS = 300, SMALL = 8, BIG = 100000;

evalInWorker(`
    while (!getSharedArrayBuffer())
        ;
    var turn = new Int32Array(getSharedArrayBuffer());
    Atomics.store(turn, 1, -1);
    for (var round = 1; round <= ${ROUNDS}; round++) {
        while (Atomics.load(turn, 0) !== round)
            ;
        var buffer = getSharedArrayBuffer();
        Atomics.store(turn, 1, round);
        for (var i = round * 7 % 50; i > 0; i--)
            ;
        buffer.grow(${BIG});
    }
`);

var turn = new Int32Array(new SharedArrayBuffer(8));
setSharedArrayBuffer(turn.buffer);
while (Atomics.load(turn, 1) !== -1)
    ;

function count() { return arguments.length; }

var sameType = new Uint8Array(SMALL), otherType = new Uint16Array(SMALL);
function set(target, source) {
    try {
        target.set(source);
    } catch (e) {
        // The source was already longer when |set| looked at it.
        assertEq(e instanceof RangeError, true);
    }
}

var uses = [
    source => count.apply(null, source),
    source => new Uint8Array(source).length,
    source => new Uint16Array(source).length,
    source => new Uint16Array(source.buffer).length * 2,
    source => { set(sameType, source); return SMALL; },
    source => { set(otherType, source); return SMALL; },
];

for (var round = 1; round <= ROUNDS; round++) {
    var buffer = new SharedArrayBuffer(SMALL, {maxByteLength: BIG});
    var source = new Uint8Array(buffer);
    var use = uses[round % uses.length];
    setSharedArrayBuffer(buffer);
    Atomics.store(turn, 0, round);
    while (Atomics.load(turn, 1) !== round)
        ;
    do {
        var length = use(source);
        assertEq(length === SMALL || length === BIG, true);
    } while (source.length === SMALL);
}

setSharedArrayBuffer(null);
