/* -*- Mode: C++; tab-width: 8; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/. */

#ifndef builtin_Stream_h
#define builtin_Stream_h

#include "builtin/Promise.h"
#include "vm/NativeObject.h"


namespace js {

class AutoSetNewObjectMetadata;

class ReadableStream : public NativeObject
{
  public:
    static ReadableStream* createDefaultStream(JSContext* cx, HandleValue underlyingSource,
                                               HandleValue size, HandleValue highWaterMark,
                                               HandleObject proto = nullptr);
    static ReadableStream* createByteStream(JSContext* cx, HandleValue underlyingSource,
                                            HandleValue highWaterMark,
                                            HandleObject proto = nullptr);
    static ReadableStream* createExternalSourceStream(JSContext* cx, void* underlyingSource,
                                                      uint8_t flags, HandleObject proto = nullptr);

    bool readable() const;
    bool closed() const;
    bool errored() const;
    bool disturbed() const;

    bool locked() const;

    void desiredSize(bool* hasSize, double* size) const;

    JS::ReadableStreamMode mode() const;

    [[nodiscard]] static bool close(JSContext* cx, Handle<ReadableStream*> stream);
    [[nodiscard]] static JSObject* cancel(JSContext* cx, Handle<ReadableStream*> stream,
                                          HandleValue reason);
    [[nodiscard]] static bool error(JSContext* cx, Handle<ReadableStream*> stream,
                                    HandleValue error);

    [[nodiscard]] static NativeObject* getReader(JSContext* cx, Handle<ReadableStream*> stream,
                                                 JS::ReadableStreamReaderMode mode);

    [[nodiscard]] static bool tee(JSContext* cx,
                                  Handle<ReadableStream*> stream, bool cloneForBranch2,
                                  MutableHandle<ReadableStream*> branch1Stream,
                                  MutableHandle<ReadableStream*> branch2Stream);

    [[nodiscard]] static bool enqueue(JSContext* cx, Handle<ReadableStream*> stream,
                                      HandleValue chunk);
    [[nodiscard]] static bool enqueueBuffer(JSContext* cx, Handle<ReadableStream*> stream,
                                            Handle<ArrayBufferObject*> chunk);
    [[nodiscard]] static bool getExternalSource(JSContext* cx, Handle<ReadableStream*> stream,
                                                void** source);
    void releaseExternalSource();
    uint8_t embeddingFlags() const;
    [[nodiscard]] static bool updateDataAvailableFromSource(JSContext* cx,
                                                            Handle<ReadableStream*> stream,
                                                            uint32_t availableData);

    enum State {
         Readable  = 1 << 0,
         Closed    = 1 << 1,
         Errored   = 1 << 2,
         Disturbed = 1 << 3
    };

  private:
    [[nodiscard]] static ReadableStream* createStream(JSContext* cx, HandleObject proto = nullptr);

  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class ReadableStreamDefaultReader : public NativeObject
{
  public:
    [[nodiscard]] static JSObject* read(JSContext* cx, Handle<ReadableStreamDefaultReader*> reader);

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class ReadableStreamBYOBReader : public NativeObject
{
  public:
    [[nodiscard]] static JSObject* read(JSContext* cx, Handle<ReadableStreamBYOBReader*> reader,
                                        Handle<ArrayBufferViewObject*> view);

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

bool ReadableStreamReaderIsClosed(const JSObject* reader);

[[nodiscard]] bool ReadableStreamReaderCancel(JSContext* cx, HandleObject reader,
                                             HandleValue reason);

[[nodiscard]] bool ReadableStreamReaderReleaseLock(JSContext* cx, HandleObject reader);

class ReadableStreamDefaultController : public NativeObject
{
  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class ReadableByteStreamController : public NativeObject
{
  public:
    bool hasExternalSource();

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class ReadableStreamBYOBRequest : public NativeObject
{
  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class WritableStream : public NativeObject
{
  public:
    bool writable() const;
    bool closed() const;
    bool erroring() const;
    bool errored() const;
    bool locked() const;

    [[nodiscard]] static WritableStream* create(JSContext* cx, HandleValue underlyingSink,
                                                HandleValue size, HandleValue highWaterMark,
                                                HandleObject proto = nullptr);

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class WritableStreamDefaultWriter : public NativeObject
{
  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class WritableStreamDefaultController : public NativeObject
{
  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class TransformStreamDefaultController;

class TransformStream : public NativeObject
{
  public:
    enum Slots {
        Slot_Flags,
        Slot_Readable,
        Slot_Writable,
        Slot_Controller,
        Slot_BackpressureChangePromise,
        Slot_StartPromise,
        SlotCount
    };

  private:
    enum Flags {
        Flag_Backpressure = 1 << 0,
    };

  public:
    static TransformStream* create(JSContext* cx, HandleObject proto);

    uint32_t flags() const { return getFixedSlot(Slot_Flags).toInt32(); }
    void setFlags(uint32_t flags) { setFixedSlot(Slot_Flags, Int32Value(flags)); }
    bool backpressure() const { return flags() & Flag_Backpressure; }
    void setBackpressure() { setFlags(flags() | Flag_Backpressure); }
    void clearBackpressure() { setFlags(flags() & ~Flag_Backpressure); }

    ReadableStream* readable() {
        return &getFixedSlot(Slot_Readable).toObject().as<ReadableStream>();
    }
    WritableStream* writable() {
        return &getFixedSlot(Slot_Writable).toObject().as<WritableStream>();
    }
    TransformStreamDefaultController* controller();
    PromiseObject* backpressureChangePromise() {
        return &getFixedSlot(Slot_BackpressureChangePromise).toObject().as<PromiseObject>();
    }
    bool hasBackpressureChangePromise() {
        return !getFixedSlot(Slot_BackpressureChangePromise).isUndefined();
    }
    bool hasStartPromise() { return !getFixedSlot(Slot_StartPromise).isUndefined(); }
    PromiseObject* startPromise() {
        return &getFixedSlot(Slot_StartPromise).toObject().as<PromiseObject>();
    }
    void setStartPromise(HandleValue promise) { setFixedSlot(Slot_StartPromise, promise); }
    void clearStartPromise() { setFixedSlot(Slot_StartPromise, UndefinedValue()); }

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class TransformStreamDefaultController : public NativeObject
{
  public:
    enum Slots {
        Slot_Stream,
        Slot_Transformer,
        Slot_TransformAlgorithm,
        Slot_FlushAlgorithm,
        Slot_CancelAlgorithm,
        Slot_SizeAlgorithm,
        Slot_PendingChunk,
        Slot_FinishPromise,
        SlotCount
    };

  public:
    TransformStream* stream() {
        return &getFixedSlot(Slot_Stream).toObject().as<TransformStream>();
    }
    Value transformAlgorithm() const { return getFixedSlot(Slot_TransformAlgorithm); }
    Value flushAlgorithm() const { return getFixedSlot(Slot_FlushAlgorithm); }
    Value cancelAlgorithm() const { return getFixedSlot(Slot_CancelAlgorithm); }
    Value transformer() const { return getFixedSlot(Slot_Transformer); }
    void setPendingChunk(HandleValue chunk) { setFixedSlot(Slot_PendingChunk, chunk); }
    Value pendingChunk() const { return getFixedSlot(Slot_PendingChunk); }
    bool hasFinishPromise() { return !getFixedSlot(Slot_FinishPromise).isUndefined(); }
    PromiseObject* finishPromise() {
        return &getFixedSlot(Slot_FinishPromise).toObject().as<PromiseObject>();
    }
    void setFinishPromise(HandleValue promise) { setFixedSlot(Slot_FinishPromise, promise); }

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class CompressionStream : public NativeObject
{
  public:
    TransformStream* transformStream() const;

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class DecompressionStream : public NativeObject
{
  public:
    TransformStream* transformStream() const;

    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class ByteLengthQueuingStrategy : public NativeObject
{
  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

class CountQueuingStrategy : public NativeObject
{
  public:
    static bool constructor(JSContext* cx, unsigned argc, Value* vp);
    static const ClassSpec classSpec_;
    static const Class class_;
    static const ClassSpec protoClassSpec_;
    static const Class protoClass_;
};

} // namespace js

#endif /* builtin_Stream_h */
