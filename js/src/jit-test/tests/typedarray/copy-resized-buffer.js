// Writing elements into a typed array must not write past its end when the
// length of the source or of the target changes on the way.

load(libdir + "asserts.js");

const SMALL = 8, BIG = 100000;

function withSpecies(buffer, action) {
    buffer.constructor = {
        get [Symbol.species]() {
            action();
            return ArrayBuffer;
        }
    };
    return buffer;
}

// new TypedArray(typedArray), when getting the species constructor resizes the
// buffer of the source.
for (let Target of [Uint8Array, Uint8ClampedArray, Int8Array, Uint16Array, Float64Array]) {
    let grown = withSpecies(new ArrayBuffer(SMALL, {maxByteLength: BIG}), () => grown.resize(BIG));
    let source = new Uint8Array(grown);
    source.fill(3);
    let copy = new Target(source);
    assertEq(source.length, BIG);
    assertEq(copy.length, SMALL);
    assertEq(copy.join(), "3,3,3,3,3,3,3,3");

    let shrunk = withSpecies(new ArrayBuffer(BIG, {maxByteLength: BIG}), () => shrunk.resize(SMALL));
    source = new Uint8Array(shrunk);
    source.fill(3);
    copy = new Target(source);
    assertEq(source.length, SMALL);
    assertEq(copy.length, BIG);
    assertEq(copy.slice(0, SMALL + 2).join(), "3,3,3,3,3,3,3,3,0,0");
    assertEq(copy.every((value, i) => value === (i < SMALL ? 3 : 0)), true);
}

// typedArray.set(arrayLike), when getting the length shrinks the target.
{
    let buffer = new ArrayBuffer(BIG, {maxByteLength: BIG});
    let target = new Uint8Array(buffer);
    let source = {};
    for (let i = 0; i < BIG; i++)
        source[i] = 7;
    Object.defineProperty(source, "length", {get() { buffer.resize(SMALL); return BIG; }});
    target.set(source);
    assertEq(target.join(), "7,7,7,7,7,7,7,7");
}

// The same with an offset which is outside of the target afterwards.
{
    let buffer = new ArrayBuffer(BIG, {maxByteLength: BIG});
    let target = new Uint8Array(buffer);
    let source = {0: 7, 1: 7};
    Object.defineProperty(source, "length", {get() { buffer.resize(SMALL); return 2; }});
    target.set(source, 5000);
    assertEq(target.join(), "0,0,0,0,0,0,0,0");
}

// typedArray.set(array, offset), when converting an element shrinks the target.
// All the elements are still converted.
for (let offset of [0, 4, 5000]) {
    let buffer = new ArrayBuffer(BIG, {maxByteLength: BIG});
    let target = new Uint8Array(buffer);
    let converted = 0;
    let source = new Array(1000).fill(null).map((_, i) => ({
        valueOf() {
            converted++;
            if (i === 0)
                buffer.resize(SMALL);
            return 7;
        }
    }));
    target.set(source, offset);
    assertEq(converted, 1000);
    assertEq(target.join(), offset === 0 ? "7,7,7,7,7,7,7,7" : offset === 4 ? "0,0,0,0,7,7,7,7" : "0,0,0,0,0,0,0,0");
}

// Object.defineProperty(typedArray, index, descriptor), when converting the
// value shrinks the target.
for (let index of [0, SMALL - 1, SMALL, 5000, BIG - 1]) {
    let buffer = new ArrayBuffer(BIG, {maxByteLength: BIG});
    let target = new Uint8Array(buffer);
    let value = {valueOf() { buffer.resize(SMALL); return 7; }};
    let expected = new Array(SMALL).fill(0);
    if (index < SMALL)
        expected[index] = 7;
    assertEq(Reflect.defineProperty(target, index, {value}), true);
    assertEq(target.join(), expected.join());
}

// The normal cases still work, and too long sources are still refused.
{
    let buffer = new ArrayBuffer(16, {maxByteLength: 32});
    let tracking = new Uint8Array(buffer);
    tracking.set([1, 2, 3, 4]);
    tracking.set(new Uint8Array(buffer, 0, 4), 2);
    assertEq(tracking.join(), "1,2,1,2,3,4,0,0,0,0,0,0,0,0,0,0");
    new Uint16Array(buffer, 0, 4).set(new Uint8Array(buffer, 0, 4));
    assertEq(new Uint16Array(buffer, 0, 4).join(), "1,2,1,2");
    buffer.resize(32);
    assertThrowsInstanceOf(() => new Uint8Array(16).set(tracking), RangeError);
    assertThrowsInstanceOf(() => tracking.set(new Uint8Array(4), 29), RangeError);
    tracking.set(new Uint8Array([9, 9, 9, 9]), 28);
    assertEq(tracking.slice(26).join(), "0,0,9,9,9,9");
}
