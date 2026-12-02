// RUN: %target-swift-emit-silgen -module-name sy -enable-experimental-feature SingleYieldFunctions %s | %FileCheck %s

// REQUIRES: swift_feature_SingleYieldFunctions

struct Holder {
  var text: String
  var count: Int

  // CHECK-LABEL: sil hidden [ossa] @$s2sy6HolderV9ownedTextySSnXyyF : $@yield_once_2 @convention(method) (@guaranteed Holder) -> @yields @owned String {
  // CHECK:       bb0([[SELF:%.*]] : @guaranteed $Holder):
  // CHECK-NEXT:    debug_value [[SELF]]
  // CHECK-NEXT:    [[TEXT:%.*]] = struct_extract [[SELF]], #Holder.text
  // CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
  // CHECK-NEXT:    yield [[COPY]], resume bb1, unwind bb2
  // CHECK:       bb1:
  // CHECK-NEXT:    end_formal_scope [[SELF]]
  // CHECK-NEXT:    tuple ()
  // CHECK-NEXT:    return
  // CHECK:       bb2:
  // CHECK-NEXT:    end_formal_scope [[SELF]]
  // CHECK-NEXT:    unwind
  // CHECK-LABEL: } // end sil function '$s2sy6HolderV9ownedTextySSnXyyF'
  func ownedText() -> yield String {
    yield text
  }

  // CHECK-LABEL: sil hidden [ossa] @$s2sy6HolderV12borrowedTextySSXyyF : $@yield_once_2 @convention(method) (@guaranteed Holder) -> @yields @guaranteed String {
  // CHECK:       bb0([[SELF:%.*]] : @guaranteed $Holder):
  // CHECK-NEXT:    debug_value [[SELF]]
  // CHECK-NEXT:    [[TEXT:%.*]] = struct_extract [[SELF]], #Holder.text
  // CHECK-NEXT:    yield [[TEXT]], resume bb1, unwind bb2
  // CHECK-LABEL: } // end sil function '$s2sy6HolderV12borrowedTextySSXyyF'
  func borrowedText() -> yield borrow String {
    yield text
  }

  // CHECK-LABEL: sil hidden [ossa] @$s2sy6HolderV10ownedCountySinXyyF : $@yield_once_2 @convention(method) (@guaranteed Holder) -> @yields Int {
  func ownedCount() -> yield Int {
    yield count
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy12ownedGenericyyxnXyxlF : $@yield_once_2 @convention(thin) <T> (@in_guaranteed T) -> @yields @in T {
// CHECK:       bb0([[T:%.*]] : $*T):
// CHECK-NEXT:    debug_value [[T]]
// CHECK-NEXT:    [[TMP:%.*]] = alloc_stack $T
// CHECK-NEXT:    copy_addr [[T]] to [init] [[TMP]]
// CHECK-NEXT:    yield [[TMP]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK-NEXT:    dealloc_stack [[TMP]]
// CHECK-NEXT:    end_formal_scope [[T]]
// CHECK-NEXT:    tuple ()
// CHECK-NEXT:    return
// CHECK:       bb2:
// CHECK-NEXT:    dealloc_stack [[TMP]]
// CHECK-NEXT:    end_formal_scope [[T]]
// CHECK-NEXT:    unwind
// CHECK-LABEL: } // end sil function '$s2sy12ownedGenericyyxnXyxlF'
func ownedGeneric<T>(_ t: T) -> yield T {
  yield t
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy15borrowedGenericyyxXyxlF : $@yield_once_2 @convention(thin) <T> (@in_guaranteed T) -> @yields @in_guaranteed T {
func borrowedGeneric<T>(_ t: T) -> yield borrow T {
  yield t
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy13yieldConsumedyySSnXySSnF : $@yield_once_2 @convention(thin) (@owned String) -> @yields @owned String {
// CHECK:         [[VALUE:%.*]] = load [take] {{%.*}}
// CHECK-NEXT:    [[COPYABLE:%.*]] = moveonlywrapper_to_copyable [owned] [[VALUE]]
// CHECK-NEXT:    yield [[COPYABLE]], resume bb1, unwind bb2
// CHECK-LABEL: } // end sil function '$s2sy13yieldConsumedyySSnXySSnF'
func yieldConsumed(_ x: consuming String) -> yield String {
  yield x
}

struct Resource: ~Copyable {
  var name: String
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy12makeResourceyyAA0C0VnXySSF : $@yield_once_2 @convention(thin) (@guaranteed String) -> @yields @owned Resource {
// CHECK:         [[RESOURCE:%.*]] = apply {{%.*}}({{%.*}}, {{%.*}}) : $@convention(method) (@owned String, @thin Resource.Type) -> @owned Resource
// CHECK-NEXT:    yield [[RESOURCE]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK-NEXT:    end_formal_scope
// CHECK-NEXT:    tuple ()
// CHECK-NEXT:    return
// CHECK:       bb2:
// CHECK-NEXT:    end_formal_scope
// CHECK-NEXT:    unwind
// CHECK-LABEL: } // end sil function '$s2sy12makeResourceyyAA0C0VnXySSF'
func makeResource(_ name: String) -> yield Resource {
  yield Resource(name: name)
}

func useString(_ s: String) {}
func consumeString(_ s: consuming String) {}
func increment(_ x: inout Int) {}

struct Counter {
  var text: String
  var value: Int

  func ownedText() -> yield String {
    yield text
  }

  func borrowedText() -> yield borrow String {
    yield text
  }

  mutating func mutableValue() -> yield inout Int {
    yield &value
  }
}

// A copyable borrowed value is copied, so the coroutine resumes before the
// callee runs.
// CHECK-LABEL: sil hidden [ossa] @$s2sy20testBorrowedArgumentyyAA7CounterVF : $@convention(thin) (@guaranteed Counter) -> () {
// CHECK:       bb0([[C:%.*]] : @guaranteed $Counter):
// CHECK-NEXT:    debug_value [[C]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy7CounterV12borrowedTextySSXyyF
// CHECK-NEXT:    ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[C]])
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy9useStringyySSF
// CHECK-NEXT:    apply [[USE]]([[COPY]])
// CHECK-NEXT:    destroy_value [[COPY]]
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy20testBorrowedArgumentyyAA7CounterVF'
func testBorrowedArgument(_ c: Counter) {
  useString(c.borrowedText())
}

// The caller owns an owned yield, so it's forwarded without a copy.
// CHECK-LABEL: sil hidden [ossa] @$s2sy17testOwnedArgumentyyAA7CounterVF : $@convention(thin) (@guaranteed Counter) -> () {
// CHECK:       bb0([[C:%.*]] : @guaranteed $Counter):
// CHECK-NEXT:    debug_value [[C]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy7CounterV9ownedTextySSnXyyF
// CHECK-NEXT:    ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[C]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[CONSUME:%.*]] = function_ref @$s2sy13consumeStringyySSnF
// CHECK-NEXT:    apply [[CONSUME]]([[TEXT]])
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy17testOwnedArgumentyyAA7CounterVF'
func testOwnedArgument(_ c: Counter) {
  consumeString(c.ownedText())
}

// The access to `c` and the coroutine last across the inout call.
// CHECK-LABEL: sil hidden [ossa] @$s2sy17testInOutArgumentyyAA7CounterVzF : $@convention(thin) (@inout Counter) -> () {
// CHECK:       bb0([[C:%.*]] : $*Counter):
// CHECK-NEXT:    debug_value [[C]]
// CHECK-NEXT:    [[ACCESS:%.*]] = begin_access [modify] [unknown] [[C]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy7CounterV12mutableValueySizXyyF
// CHECK-NEXT:    ([[VALUE:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[ACCESS]])
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[INCREMENT:%.*]] = function_ref @$s2sy9incrementyySizF
// CHECK-NEXT:    apply [[INCREMENT]]([[VALUE]])
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy17testInOutArgumentyyAA7CounterVzF'
func testInOutArgument(_ c: inout Counter) {
  increment(&c.mutableValue())
}

struct Row: ~Copyable {
  var count: Int
}

struct Table: ~Copyable {
  var row: Row

  borrowing func borrowedRow() -> yield borrow Row {
    yield row
  }
}

func useRow(_ r: borrowing Row) {}

// A noncopyable borrowed value stays borrowed across the call.
// CHECK-LABEL: sil hidden [ossa] @$s2sy21testNoncopyableBorrowyyAA5TableVF : $@convention(thin) (@guaranteed Table) -> () {
// CHECK:         ([[ROW:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}({{%.*}}) : $@yield_once_2 @convention(method) (@guaranteed Table) -> @yields @guaranteed Row
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[ROW]]
// CHECK-NEXT:    [[MARK:%.*]] = mark_unresolved_non_copyable_value [no_consume_or_assign] [[COPY]]
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[MARK]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy6useRowyyAA0C0VF
// CHECK-NEXT:    apply [[USE]]([[BORROW]])
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    destroy_value [[MARK]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-LABEL: } // end sil function '$s2sy21testNoncopyableBorrowyyAA5TableVF'
func testNoncopyableBorrow(_ t: borrowing Table) {
  useRow(t.borrowedRow())
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy11testGenericyySSF : $@convention(thin) (@guaranteed String) -> () {
// CHECK:         [[FN:%.*]] = function_ref @$s2sy12ownedGenericyyxnXyxlF
// CHECK-NEXT:    ([[ADDR:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]<String>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [take] [[ADDR]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy9useStringyySSF
// CHECK-NEXT:    apply [[USE]]([[VALUE]])
// CHECK-NEXT:    destroy_value [[VALUE]]
// CHECK-LABEL: } // end sil function '$s2sy11testGenericyySSF'
func testGeneric(_ s: String) {
  useString(ownedGeneric(s))
}

// A local function passes its captures.
// CHECK-LABEL: sil hidden [ossa] @$s2sy9testLocalyySSF : $@convention(thin) (@guaranteed String) -> () {
// CHECK:       bb0([[S:%.*]] : @guaranteed $String):
// CHECK-NEXT:    debug_value [[S]]
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[FN:%.*]] = function_ref @$s2sy9testLocalyySSF5localL_ySSXyyF
// CHECK-NEXT:    ([[VALUE:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply [[FN]]([[S]])
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[VALUE]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-LABEL: } // end sil function '$s2sy9testLocalyySSF'
func testLocal(_ s: String) {
  func local() -> yield borrow String {
    yield s
  }
  useString(local())
}

// The coroutine resumes before the conditional's scope ends.
// CHECK-LABEL: sil hidden [ossa] @$s2sy11testTernaryySSAA7CounterV_SbtF : $@convention(thin) (@guaranteed Counter, Bool) -> @owned String {
// CHECK:         ([[TEXT:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}({{%.*}}) : $@yield_once_2 @convention(method) (@guaranteed Counter) -> @yields @guaranteed String
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK-NEXT:    br [[JOIN:bb[0-9]+]]([[COPY]])
// CHECK-LABEL: } // end sil function '$s2sy11testTernaryySSAA7CounterV_SbtF'
func testTernary(_ c: Counter, _ flag: Bool) -> String {
  return flag ? c.borrowedText() : ""
}

struct Failure: Error {}

extension Counter {
  // A throwing single-yield function throws only before it yields.
  // CHECK-LABEL: sil hidden [ossa] @$s2sy7CounterV20throwingBorrowedTextyySSXySbKF : $@yield_once_2 @convention(method) (Bool, @guaranteed Counter) -> (@yields @guaranteed String, @error any Error) {
  // CHECK:         cond_br {{%.*}}, [[THROW:bb[0-9]+]], [[YIELD:bb[0-9]+]]
  // CHECK:       [[THROW]]:
  // CHECK:         throw
  // CHECK:       [[YIELD]]:
  // CHECK-NEXT:    [[TEXT:%.*]] = struct_extract {{%.*}}, #Counter.text
  // CHECK-NEXT:    yield [[TEXT]], resume
  // CHECK-LABEL: } // end sil function '$s2sy7CounterV20throwingBorrowedTextyySSXySbKF'
  func throwingBorrowedText(_ fail: Bool) throws -> yield borrow String {
    if fail {
      throw Failure()
    }
    yield text
  }
}

// A call to a throwing single-yield function is a try_begin_apply. Its error
// edge has no coroutine to end.
// CHECK-LABEL: sil hidden [ossa] @$s2sy16testThrowingCallyyAA7CounterVKF : $@convention(thin) (@guaranteed Counter) -> @error any Error {
// CHECK:         [[FN:%.*]] = function_ref @$s2sy7CounterV20throwingBorrowedTextyySSXySbKF
// CHECK-NEXT:    try_begin_apply [[FN]]({{%.*}}, {{%.*}}) : {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK:       [[NORMAL]]([[TEXT:%.*]] : @guaranteed $String, [[TOKEN:%.*]] : @guaranteed $Builtin.SILToken, [[ALLOC:%.*]] : $*Builtin.SILToken):
// CHECK-NEXT:    [[COPY:%.*]] = copy_value [[TEXT]]
// CHECK-NEXT:    end_apply [[TOKEN]] as $()
// CHECK-NEXT:    // function_ref
// CHECK-NEXT:    [[USE:%.*]] = function_ref @$s2sy9useStringyySSF
// CHECK-NEXT:    apply [[USE]]([[COPY]])
// CHECK-NEXT:    destroy_value [[COPY]]
// CHECK-NEXT:    dealloc_stack [[ALLOC]]
// CHECK:       [[ERROR]]([[E:%.*]] : @owned $any Error):
// CHECK-NEXT:    end_formal_scope
// CHECK-NEXT:    throw [[E]]
// CHECK-LABEL: } // end sil function '$s2sy16testThrowingCallyyAA7CounterVKF'
func testThrowingCall(_ c: Counter) throws {
  useString(try c.throwingBorrowedText(false))
}
