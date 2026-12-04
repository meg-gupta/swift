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

// MARK: - Variations of yielded type, call site and nesting

final class VKlass {}
struct VNC: ~Copyable { var x = 0 }
struct VPair { var k = VKlass(); var n = 0 }

struct VStore {
  var n = 0
  var k = VKlass()
  var pair = VPair()

  func ownedK() -> yield VKlass { yield k }
  func borrowK() -> yield borrow VKlass { yield k }
  func borrowPair() -> yield borrow VPair { yield pair }
  mutating func inoutN() -> yield inout Int { yield &n }
  mutating func inoutK() -> yield inout VKlass { yield &k }
  mutating func inoutPair() -> yield inout VPair { yield &pair }
  static func ownedStatic() -> yield Int { yield 0 }
}

struct VNCStore: ~Copyable {
  var nc = VNC()
  borrowing func borrowNC() -> yield borrow VNC { yield nc }
  mutating func inoutNC() -> yield inout VNC { yield &nc }
}

struct VBox<T> {
  var t: T
  func ownedT() -> yield T { yield t }
  func borrowT() -> yield borrow T { yield t }
  mutating func inoutT() -> yield inout T { yield &t }
}

struct VNCBox<T: ~Copyable>: ~Copyable {
  var t: T
  borrowing func borrowT() -> yield borrow T { yield t }
  mutating func inoutT() -> yield inout T { yield &t }
}

final class VFinal {
  var n = 0
  func borrowN() -> yield borrow Int { yield n }
  func inoutN() -> yield inout Int { yield &n }
}

struct VOuter {
  var store = VStore()
  mutating func inoutStore() -> yield inout VStore { yield &store }
}

func vPassInout(_ x: inout Int) -> yield inout Int { yield &x }
func vPassBorrowNC(_ x: borrowing VNC) -> yield borrow VNC { yield x }
func vMakeNC() -> yield VNC { yield VNC() }

func vMakeK() -> VKlass { VKlass() }
func vMakeStore() -> VStore { VStore() }
func vMakeNCValue() -> VNC { VNC() }
func vOther() -> Int { 0 }
func vUseK(_ k: VKlass) {}
func vBorrowK(_ k: borrowing VKlass, _ y: Int) {}
func vBorrowNC(_ x: borrowing VNC, _ y: Int) {}
func vConsumeNC(_ x: consuming VNC) {}
func vInout(_ x: inout Int, _ y: Int) {}
func vInoutK(_ x: inout VKlass) {}
func vUseT<T>(_ t: T) {}
func vBorrowT<T: ~Copyable>(_ t: borrowing T) {}

// Owned yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy12vOwnedRValueyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[OWNEDK:%.*]] = function_ref @$s2sy6VStoreV6ownedKyAA6VKlassCnXyyF :
// CHECK:         ([[OWNEDK_YIELD:%.*]], [[OWNEDK_TOKEN:%.*]], [[OWNEDK_ALLOC:%.*]]) = begin_apply [[OWNEDK]]([[ARG0]])
// CHECK:         end_apply [[OWNEDK_TOKEN]]
// CHECK:         [[VUSEK:%.*]] = function_ref @$s2sy5vUseKyyAA6VKlassCF :
// CHECK:         [[VUSEK_RESULT:%.*]] = apply [[VUSEK]]([[OWNEDK_YIELD]])
// CHECK-LABEL: } // end sil function '$s2sy12vOwnedRValueyyAA6VStoreVF'
func vOwnedRValue(_ s: VStore) { vUseK(s.ownedK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy13vOwnedDiscardyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[OWNEDK:%.*]] = function_ref @$s2sy6VStoreV6ownedKyAA6VKlassCnXyyF :
// CHECK:         ([[OWNEDK_YIELD:%.*]], [[OWNEDK_TOKEN:%.*]], [[OWNEDK_ALLOC:%.*]]) = begin_apply [[OWNEDK]]([[ARG0]])
// CHECK:         end_apply [[OWNEDK_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy13vOwnedDiscardyyAA6VStoreVF'
func vOwnedDiscard(_ s: VStore) { _ = s.ownedK() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy12vOwnedStaticSiyF : $@convention(thin) () -> Int {
// CHECK:       bb0:
// CHECK:         [[OWNEDSTATIC:%.*]] = function_ref @$s2sy6VStoreV11ownedStaticySinXyyFZ :
// CHECK:         ([[OWNEDSTATIC_YIELD:%.*]], [[OWNEDSTATIC_TOKEN:%.*]], [[OWNEDSTATIC_ALLOC:%.*]]) = begin_apply [[OWNEDSTATIC]]({{%[0-9]+}})
// CHECK:         end_apply [[OWNEDSTATIC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy12vOwnedStaticSiyF'
func vOwnedStatic() -> Int { VStore.ownedStatic() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy15vOwnedNCConsumeyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[VMAKENC:%.*]] = function_ref @$s2sy7vMakeNCyAA3VNCVnXyyF :
// CHECK:         ([[VMAKENC_YIELD:%.*]], [[VMAKENC_TOKEN:%.*]], [[VMAKENC_ALLOC:%.*]]) = begin_apply [[VMAKENC]]()
// CHECK:         end_apply [[VMAKENC_TOKEN]]
// CHECK:         [[VCONSUMENC:%.*]] = function_ref @$s2sy10vConsumeNCyyAA3VNCVnF :
// CHECK:         [[VCONSUMENC_RESULT:%.*]] = apply [[VCONSUMENC]]({{%[0-9]+}})
// CHECK-LABEL: } // end sil function '$s2sy15vOwnedNCConsumeyyF'
func vOwnedNCConsume() { vConsumeNC(vMakeNC()) }

// Borrowed yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy13vBorrowRValueyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[BORROWK:%.*]] = function_ref @$s2sy6VStoreV7borrowKyAA6VKlassCXyyF :
// CHECK:         ([[BORROWK_YIELD:%.*]], [[BORROWK_TOKEN:%.*]], [[BORROWK_ALLOC:%.*]]) = begin_apply [[BORROWK]]([[ARG0]])
// CHECK:         [[COPY:%.*]] = copy_value [[BORROWK_YIELD]]
// CHECK:         end_apply [[BORROWK_TOKEN]]
// CHECK:         [[VUSEK:%.*]] = function_ref @$s2sy5vUseKyyAA6VKlassCF :
// CHECK:         [[VUSEK_RESULT:%.*]] = apply [[VUSEK]]([[COPY]])
// CHECK-LABEL: } // end sil function '$s2sy13vBorrowRValueyyAA6VStoreVF'
func vBorrowRValue(_ s: VStore) { vUseK(s.borrowK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy10vBorrowArgyyAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[BORROWK:%.*]] = function_ref @$s2sy6VStoreV7borrowKyAA6VKlassCXyyF :
// CHECK:         ([[BORROWK_YIELD:%.*]], [[BORROWK_TOKEN:%.*]], [[BORROWK_ALLOC:%.*]]) = begin_apply [[BORROWK]]([[ARG0]])
// CHECK:         [[COPY:%.*]] = copy_value [[BORROWK_YIELD]]
// CHECK:         end_apply [[BORROWK_TOKEN]]
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[VBORROWK:%.*]] = function_ref @$s2sy8vBorrowKyyAA6VKlassC_SitF :
// CHECK:         [[VBORROWK_RESULT:%.*]] = apply [[VBORROWK]]([[COPY]], [[VOTHER_RESULT]])
// CHECK-LABEL: } // end sil function '$s2sy10vBorrowArgyyAA6VStoreVF'
func vBorrowArg(_ s: VStore) { vBorrowK(s.borrowK(), vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy13vBorrowMemberySiAA6VStoreVF : $@convention(thin) (@guaranteed VStore) -> Int {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[BORROWPAIR:%.*]] = function_ref @$s2sy6VStoreV10borrowPairyAA5VPairVXyyF :
// CHECK:         ([[BORROWPAIR_YIELD:%.*]], [[BORROWPAIR_TOKEN:%.*]], [[BORROWPAIR_ALLOC:%.*]]) = begin_apply [[BORROWPAIR]]([[ARG0]])
// CHECK:         end_apply [[BORROWPAIR_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy13vBorrowMemberySiAA6VStoreVF'
func vBorrowMember(_ s: VStore) -> Int { s.borrowPair().n }

// CHECK-LABEL: sil hidden [ossa] @$s2sy12vBorrowNCArgyyAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK:         [[VBORROWNC_RESULT:%.*]] = apply [[VBORROWNC]]({{%[0-9]+}}, [[VOTHER_RESULT]])
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy12vBorrowNCArgyyAA8VNCStoreVF'
func vBorrowNCArg(_ t: borrowing VNCStore) { vBorrowNC(t.borrowNC(), vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy15vBorrowNCMemberySiAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> Int {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy15vBorrowNCMemberySiAA8VNCStoreVF'
func vBorrowNCMember(_ t: borrowing VNCStore) -> Int { t.borrowNC().x }

// Inout yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy12vInoutAssignyyAA6VStoreVzF : $@convention(thin) (@inout VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[INIT:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC :
// CHECK:         [[INIT_RESULT:%.*]] = apply [[INIT]]({{%[0-9]+}}, {{%[0-9]+}})
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VStoreV6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[ACCESS]])
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy12vInoutAssignyyAA6VStoreVzF'
func vInoutAssign(_ s: inout VStore) { s.inoutN() = 5 }

// CHECK-LABEL: sil hidden [ossa] @$s2sy14vInoutCompoundyyAA6VStoreVzF : $@convention(thin) (@inout VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VStoreV6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[ACCESS]])
// CHECK:         [[___INFIX:%.*]] = function_ref @$sSi2peoiyySiz_SitFZ :
// CHECK:         [[___INFIX_RESULT:%.*]] = apply [[___INFIX]]([[INOUTN_YIELD]], [[VOTHER_RESULT]], {{%[0-9]+}})
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy14vInoutCompoundyyAA6VStoreVzF'
func vInoutCompound(_ s: inout VStore) { s.inoutN() += vOther() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy9vInoutArgyyAA6VStoreVzF : $@convention(thin) (@inout VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VStoreV6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[ACCESS]])
// CHECK:         [[VINOUT:%.*]] = function_ref @$s2sy6vInoutyySiz_SitF :
// CHECK:         [[VINOUT_RESULT:%.*]] = apply [[VINOUT]]([[INOUTN_YIELD]], [[VOTHER_RESULT]])
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy9vInoutArgyyAA6VStoreVzF'
func vInoutArg(_ s: inout VStore) { vInout(&s.inoutN(), vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy12vInoutMemberyyAA6VStoreVzF : $@convention(thin) (@inout VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[VMAKEK:%.*]] = function_ref @$s2sy6vMakeKAA6VKlassCyF :
// CHECK:         [[VMAKEK_RESULT:%.*]] = apply [[VMAKEK]]()
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTPAIR:%.*]] = function_ref @$s2sy6VStoreV9inoutPairyAA5VPairVzXyyF :
// CHECK:         ([[INOUTPAIR_YIELD:%.*]], [[INOUTPAIR_TOKEN:%.*]], [[INOUTPAIR_ALLOC:%.*]]) = begin_apply [[INOUTPAIR]]([[ACCESS]])
// CHECK:         end_apply [[INOUTPAIR_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy12vInoutMemberyyAA6VStoreVzF'
func vInoutMember(_ s: inout VStore) { s.inoutPair().k = vMakeK() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy11vInoutClassyyAA6VStoreVzF : $@convention(thin) (@inout VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTK:%.*]] = function_ref @$s2sy6VStoreV6inoutKyAA6VKlassCzXyyF :
// CHECK:         ([[INOUTK_YIELD:%.*]], [[INOUTK_TOKEN:%.*]], [[INOUTK_ALLOC:%.*]]) = begin_apply [[INOUTK]]([[ACCESS]])
// CHECK:         [[VINOUTK:%.*]] = function_ref @$s2sy7vInoutKyyAA6VKlassCzF :
// CHECK:         [[VINOUTK_RESULT:%.*]] = apply [[VINOUTK]]([[INOUTK_YIELD]])
// CHECK:         end_apply [[INOUTK_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy11vInoutClassyyAA6VStoreVzF'
func vInoutClass(_ s: inout VStore) { vInoutK(&s.inoutK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy8vInoutNCyyAA8VNCStoreVzF : $@convention(thin) (@inout VNCStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VNCStore):
// CHECK:         [[INIT:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC :
// CHECK:         [[INIT_RESULT:%.*]] = apply [[INIT]]({{%[0-9]+}}, {{%[0-9]+}})
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] {{%[0-9]+}}
// CHECK:         [[INOUTNC:%.*]] = function_ref @$s2sy8VNCStoreV7inoutNCyAA3VNCVzXyyF :
// CHECK:         ([[INOUTNC_YIELD:%.*]], [[INOUTNC_TOKEN:%.*]], [[INOUTNC_ALLOC:%.*]]) = begin_apply [[INOUTNC]]([[ACCESS]])
// CHECK:         [[___INFIX:%.*]] = function_ref @$sSi2peoiyySiz_SitFZ :
// CHECK:         [[___INFIX_RESULT:%.*]] = apply [[___INFIX]]({{%[0-9]+}}, [[INIT_RESULT]], {{%[0-9]+}})
// CHECK:         end_apply [[INOUTNC_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy8vInoutNCyyAA8VNCStoreVzF'
func vInoutNC(_ t: inout VNCStore) { t.inoutNC().x += 1 }

// Generic and noncopyable generic yields.
// CHECK-LABEL: sil hidden [ossa] @$s2sy8vGenericyyAA4VBoxVyxGz_xtlF : $@convention(thin) <T> (@inout VBox<T>, @in_guaranteed T) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VBox<T>, [[ARG1:%.*]] : $*T):
// CHECK:         [[ACCESS:%.*]] = begin_access [read] [unknown] [[ARG0]]
// CHECK:         end_access [[ACCESS]]
// CHECK:         [[OWNEDT:%.*]] = function_ref @$s2sy4VBoxV6ownedTyxnXyyF :
// CHECK:         ([[OWNEDT_YIELD:%.*]], [[OWNEDT_TOKEN:%.*]], [[OWNEDT_ALLOC:%.*]]) = begin_apply [[OWNEDT]]<T>({{%[0-9]+}})
// CHECK:         end_apply [[OWNEDT_TOKEN]]
// CHECK:         [[VUSET:%.*]] = function_ref @$s2sy5vUseTyyxlF :
// CHECK:         [[VUSET_RESULT:%.*]] = apply [[VUSET]]<T>({{%[0-9]+}})
// CHECK:         [[ACCESS2:%.*]] = begin_access [read] [unknown] [[ARG0]]
// CHECK:         end_access [[ACCESS2]]
// CHECK:         [[BORROWT:%.*]] = function_ref @$s2sy4VBoxV7borrowTyxXyyF :
// CHECK:         ([[BORROWT_YIELD:%.*]], [[BORROWT_TOKEN:%.*]], [[BORROWT_ALLOC:%.*]]) = begin_apply [[BORROWT]]<T>({{%[0-9]+}})
// CHECK:         end_apply [[BORROWT_TOKEN]]
// CHECK:         [[VUSET2:%.*]] = function_ref @$s2sy5vUseTyyxlF :
// CHECK:         [[VUSET2_RESULT:%.*]] = apply [[VUSET2]]<T>({{%[0-9]+}})
// CHECK:         [[ACCESS3:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTT:%.*]] = function_ref @$s2sy4VBoxV6inoutTyxzXyyF :
// CHECK:         ([[INOUTT_YIELD:%.*]], [[INOUTT_TOKEN:%.*]], [[INOUTT_ALLOC:%.*]]) = begin_apply [[INOUTT]]<T>([[ACCESS3]])
// CHECK:         end_apply [[INOUTT_TOKEN]]
// CHECK:         end_access [[ACCESS3]]
// CHECK-LABEL: } // end sil function '$s2sy8vGenericyyAA4VBoxVyxGz_xtlF'
func vGeneric<T>(_ b: inout VBox<T>, _ t: T) {
  vUseT(b.ownedT())
  vUseT(b.borrowT())
  b.inoutT() = t
}

// CHECK-LABEL: sil hidden [ossa] @$s2sy10vGenericNCyyAA6VNCBoxVyxGRi_zlF : $@convention(thin) <T where T : ~Copyable> (@in_guaranteed VNCBox<T>) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VNCBox<T>):
// CHECK:         [[BORROWT:%.*]] = function_ref @$s2sy6VNCBoxVAARi_zrlE7borrowTyxXyyF :
// CHECK:         ([[BORROWT_YIELD:%.*]], [[BORROWT_TOKEN:%.*]], [[BORROWT_ALLOC:%.*]]) = begin_apply [[BORROWT]]<T>({{%[0-9]+}})
// CHECK:         [[VBORROWT:%.*]] = function_ref @$s2sy8vBorrowTyyxRi_zlF :
// CHECK:         [[VBORROWT_RESULT:%.*]] = apply [[VBORROWT]]<T>({{%[0-9]+}})
// CHECK:         end_apply [[BORROWT_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy10vGenericNCyyAA6VNCBoxVyxGRi_zlF'
func vGenericNC<T: ~Copyable>(_ b: borrowing VNCBox<T>) { vBorrowT(b.borrowT()) }

// The owned yield of a generic T is @in. It is moved out of the coroutine before
// the coroutine resumes, even when the call is the base of a member access.
// CHECK-LABEL: sil hidden [ossa] @$s2sy19vOwnedGenericMemberySiAA4VBoxVyAA5VPairVGF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<VPair>({{%.*}})
// CHECK-NEXT:    [[VALUE:%.*]] = load [take] [[YIELD]]
// CHECK-NEXT:    [[BORROW:%.*]] = begin_borrow [[VALUE]]
// CHECK-NEXT:    [[N:%.*]] = struct_extract [[BORROW]], #VPair.n
// CHECK-NEXT:    end_borrow [[BORROW]]
// CHECK-NEXT:    end_apply [[TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy19vOwnedGenericMemberySiAA4VBoxVyAA5VPairVGF'
func vOwnedGenericMember(_ b: VBox<VPair>) -> Int { b.ownedT().n }

// CHECK-LABEL: sil hidden [ossa] @$s2sy21vOwnedGenericMemberAOyxAA4VBoxVyADyxGGlF :
// CHECK:         ([[YIELD:%.*]], [[TOKEN:%.*]], [[ALLOC:%.*]]) = begin_apply {{%.*}}<VBox<T>>({{%.*}})
// CHECK-NEXT:    [[TEMP:%.*]] = alloc_stack $VBox<T>
// CHECK-NEXT:    copy_addr [take] [[YIELD]] to [init] [[TEMP]]
// CHECK-NEXT:    [[FIELD:%.*]] = struct_element_addr [[TEMP]], #VBox.t
// CHECK-NEXT:    copy_addr [[FIELD]] to [init] {{%.*}}
// CHECK-NEXT:    end_apply [[TOKEN]]
// CHECK-NEXT:    destroy_addr [[TEMP]]
// CHECK-LABEL: } // end sil function '$s2sy21vOwnedGenericMemberAOyxAA4VBoxVyADyxGGlF'
func vOwnedGenericMemberAO<T>(_ b: VBox<VBox<T>>) -> T { b.ownedT().t }

// Final class methods.
// CHECK-LABEL: sil hidden [ossa] @$s2sy11vFinalClassyyAA6VFinalCF : $@convention(thin) (@guaranteed VFinal) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VFinal):
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VFinalC6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[ARG0]])
// CHECK:         [[VINOUT:%.*]] = function_ref @$s2sy6vInoutyySiz_SitF :
// CHECK:         [[VINOUT_RESULT:%.*]] = apply [[VINOUT]]([[INOUTN_YIELD]], [[VOTHER_RESULT]])
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         [[BORROWN:%.*]] = function_ref @$s2sy6VFinalC7borrowNySiXyyF :
// CHECK:         ([[BORROWN_YIELD:%.*]], [[BORROWN_TOKEN:%.*]], [[BORROWN_ALLOC:%.*]]) = begin_apply [[BORROWN]]([[ARG0]])
// CHECK:         end_apply [[BORROWN_TOKEN]]
// CHECK:         [[VUSET:%.*]] = function_ref @$s2sy5vUseTyyxlF :
// CHECK:         [[VUSET_RESULT:%.*]] = apply [[VUSET]]<Int>({{%[0-9]+}})
// CHECK-LABEL: } // end sil function '$s2sy11vFinalClassyyAA6VFinalCF'
func vFinalClass(_ c: VFinal) {
  vInout(&c.inoutN(), vOther())
  vUseT(c.borrowN())
}

// Nesting at the call site.
// FIXME: vPassInout's inout argument starts its access when the outer l-value is
// formed, before the right-hand side is evaluated. It should start just before
// vPassInout's begin_apply, like any other inout argument.
// CHECK-LABEL: sil hidden [ossa] @$s2sy15vNestedInoutArgyyAA6VStoreVzF : $@convention(thin) (@inout VStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VStoreV6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[ACCESS]])
// CHECK:         [[INIT:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC :
// CHECK:         [[INIT_RESULT:%.*]] = apply [[INIT]]({{%[0-9]+}}, {{%[0-9]+}})
// CHECK:         [[VPASSINOUT:%.*]] = function_ref @$s2sy10vPassInoutyySizXySizF :
// CHECK:         ([[VPASSINOUT_YIELD:%.*]], [[VPASSINOUT_TOKEN:%.*]], [[VPASSINOUT_ALLOC:%.*]]) = begin_apply [[VPASSINOUT]]([[INOUTN_YIELD]])
// CHECK:         [[___INFIX:%.*]] = function_ref @$sSi2peoiyySiz_SitFZ :
// CHECK:         [[___INFIX_RESULT:%.*]] = apply [[___INFIX]]([[VPASSINOUT_YIELD]], [[INIT_RESULT]], {{%[0-9]+}})
// CHECK:         end_apply [[VPASSINOUT_TOKEN]]
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy15vNestedInoutArgyyAA6VStoreVzF'
func vNestedInoutArg(_ s: inout VStore) { vPassInout(&s.inoutN()) += 1 }

// CHECK-LABEL: sil hidden [ossa] @$s2sy11vNestedBaseyyAA6VOuterVzF : $@convention(thin) (@inout VOuter) -> () {
// CHECK:       bb0([[ARG0:%.*]] : $*VOuter):
// CHECK:         [[INIT:%.*]] = function_ref @$sSi22_builtinIntegerLiteralSiBI_tcfC :
// CHECK:         [[INIT_RESULT:%.*]] = apply [[INIT]]({{%[0-9]+}}, {{%[0-9]+}})
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTSTORE:%.*]] = function_ref @$s2sy6VOuterV10inoutStoreyAA6VStoreVzXyyF :
// CHECK:         ([[INOUTSTORE_YIELD:%.*]], [[INOUTSTORE_TOKEN:%.*]], [[INOUTSTORE_ALLOC:%.*]]) = begin_apply [[INOUTSTORE]]([[ACCESS]])
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VStoreV6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[INOUTSTORE_YIELD]])
// CHECK:         [[___INFIX:%.*]] = function_ref @$sSi2peoiyySiz_SitFZ :
// CHECK:         [[___INFIX_RESULT:%.*]] = apply [[___INFIX]]([[INOUTN_YIELD]], [[INIT_RESULT]], {{%[0-9]+}})
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_apply [[INOUTSTORE_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy11vNestedBaseyyAA6VOuterVzF'
func vNestedBase(_ o: inout VOuter) { o.inoutStore().inoutN() += 1 }

// FIXME: vPassBorrowNC's borrowed argument starts its access when the outer
// l-value is formed, before vOther() is evaluated. It should start just before
// vPassBorrowNC's begin_apply, like any other borrowed noncopyable argument.
// CHECK-LABEL: sil hidden [ossa] @$s2sy15vNestedBorrowNCyyAA8VNCStoreVF : $@convention(thin) (@guaranteed VNCStore) -> () {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[VPASSBORROWNC:%.*]] = function_ref @$s2sy13vPassBorrowNCyyAA3VNCVXyADF :
// CHECK:         ([[VPASSBORROWNC_YIELD:%.*]], [[VPASSBORROWNC_TOKEN:%.*]], [[VPASSBORROWNC_ALLOC:%.*]]) = begin_apply [[VPASSBORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY3:%.*]] = copy_value [[VPASSBORROWNC_YIELD]]
// CHECK:         [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK:         [[VBORROWNC_RESULT:%.*]] = apply [[VBORROWNC]]({{%[0-9]+}}, [[VOTHER_RESULT]])
// CHECK:         end_apply [[VPASSBORROWNC_TOKEN]]
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy15vNestedBorrowNCyyAA8VNCStoreVF'
func vNestedBorrowNC(_ t: borrowing VNCStore) { vBorrowNC(vPassBorrowNC(t.borrowNC()), vOther()) }

// Nesting in the callee: yield another single-yield function's yield.
// CHECK-LABEL: sil hidden [ossa] @$s2sy13vYieldInoutOfyySizXyAA6VStoreVzF : $@yield_once_2 @convention(thin) (@inout VStore) -> @yields @inout Int {
// CHECK:       bb0([[ARG0:%.*]] : $*VStore):
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ARG0]]
// CHECK:         [[INOUTN:%.*]] = function_ref @$s2sy6VStoreV6inoutNySizXyyF :
// CHECK:         ([[INOUTN_YIELD:%.*]], [[INOUTN_TOKEN:%.*]], [[INOUTN_ALLOC:%.*]]) = begin_apply [[INOUTN]]([[ACCESS]])
// CHECK:         yield [[INOUTN_YIELD]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK:       bb2:
// CHECK:         end_apply [[INOUTN_TOKEN]]
// CHECK:         end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s2sy13vYieldInoutOfyySizXyAA6VStoreVzF'
func vYieldInoutOf(_ s: inout VStore) -> yield inout Int { yield &s.inoutN() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy16vYieldBorrowNCOfyyAA3VNCVXyAA8VNCStoreVF : $@yield_once_2 @convention(thin) (@guaranteed VNCStore) -> @yields @guaranteed VNC {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VNCStore):
// CHECK:         [[COPY:%.*]] = copy_value [[ARG0]]
// CHECK:         [[BORROWNC:%.*]] = function_ref @$s2sy8VNCStoreV8borrowNCyAA3VNCVXyyF :
// CHECK:         ([[BORROWNC_YIELD:%.*]], [[BORROWNC_TOKEN:%.*]], [[BORROWNC_ALLOC:%.*]]) = begin_apply [[BORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY2:%.*]] = copy_value [[BORROWNC_YIELD]]
// CHECK:         yield {{%[0-9]+}}, resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK:       bb2:
// CHECK:         end_apply [[BORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy16vYieldBorrowNCOfyyAA3VNCVXyAA8VNCStoreVF'
func vYieldBorrowNCOf(_ t: borrowing VNCStore) -> yield borrow VNC { yield t.borrowNC() }

// CHECK-LABEL: sil hidden [ossa] @$s2sy13vYieldOwnedOfyyAA6VKlassCnXyAA6VStoreVF : $@yield_once_2 @convention(thin) (@guaranteed VStore) -> @yields @owned VKlass {
// CHECK:       bb0([[ARG0:%.*]] : @guaranteed $VStore):
// CHECK:         [[OWNEDK:%.*]] = function_ref @$s2sy6VStoreV6ownedKyAA6VKlassCnXyyF :
// CHECK:         ([[OWNEDK_YIELD:%.*]], [[OWNEDK_TOKEN:%.*]], [[OWNEDK_ALLOC:%.*]]) = begin_apply [[OWNEDK]]([[ARG0]])
// CHECK:         end_apply [[OWNEDK_TOKEN]]
// CHECK:         yield [[OWNEDK_YIELD]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:       bb2:
// CHECK-LABEL: } // end sil function '$s2sy13vYieldOwnedOfyyAA6VKlassCnXyAA6VStoreVF'
func vYieldOwnedOf(_ s: VStore) -> yield VKlass { yield s.ownedK() }

// Temporaries.
// CHECK-LABEL: sil hidden [ossa] @$s2sy9vTempBaseyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[VMAKESTORE:%.*]] = function_ref @$s2sy10vMakeStoreAA6VStoreVyF :
// CHECK:         [[VMAKESTORE_RESULT:%.*]] = apply [[VMAKESTORE]]()
// CHECK:         [[BORROWK:%.*]] = function_ref @$s2sy6VStoreV7borrowKyAA6VKlassCXyyF :
// CHECK:         ([[BORROWK_YIELD:%.*]], [[BORROWK_TOKEN:%.*]], [[BORROWK_ALLOC:%.*]]) = begin_apply [[BORROWK]]({{%[0-9]+}})
// CHECK:         [[COPY:%.*]] = copy_value [[BORROWK_YIELD]]
// CHECK:         end_apply [[BORROWK_TOKEN]]
// CHECK:         [[VUSEK:%.*]] = function_ref @$s2sy5vUseKyyAA6VKlassCF :
// CHECK:         [[VUSEK_RESULT:%.*]] = apply [[VUSEK]]([[COPY]])
// CHECK-LABEL: } // end sil function '$s2sy9vTempBaseyyF'
func vTempBase() { vUseK(vMakeStore().borrowK()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy8vTempArgyyF : $@convention(thin) () -> () {
// CHECK:       bb0:
// CHECK:         [[VMAKENCVALUE:%.*]] = function_ref @$s2sy12vMakeNCValueAA3VNCVyF :
// CHECK:         [[VMAKENCVALUE_RESULT:%.*]] = apply [[VMAKENCVALUE]]()
// CHECK:         [[VOTHER:%.*]] = function_ref @$s2sy6vOtherSiyF :
// CHECK:         [[VOTHER_RESULT:%.*]] = apply [[VOTHER]]()
// CHECK:         [[VPASSBORROWNC:%.*]] = function_ref @$s2sy13vPassBorrowNCyyAA3VNCVXyADF :
// CHECK:         ([[VPASSBORROWNC_YIELD:%.*]], [[VPASSBORROWNC_TOKEN:%.*]], [[VPASSBORROWNC_ALLOC:%.*]]) = begin_apply [[VPASSBORROWNC]]({{%[0-9]+}})
// CHECK:         [[COPY:%.*]] = copy_value [[VPASSBORROWNC_YIELD]]
// CHECK:         [[VBORROWNC:%.*]] = function_ref @$s2sy9vBorrowNCyyAA3VNCV_SitF :
// CHECK:         [[VBORROWNC_RESULT:%.*]] = apply [[VBORROWNC]]({{%[0-9]+}}, [[VOTHER_RESULT]])
// CHECK:         end_apply [[VPASSBORROWNC_TOKEN]]
// CHECK-LABEL: } // end sil function '$s2sy8vTempArgyyF'
func vTempArg() { vBorrowNC(vPassBorrowNC(vMakeNCValue()), vOther()) }

// CHECK-LABEL: sil hidden [ossa] @$s2sy10vYieldTempyAA6VKlassCXyyF : $@yield_once_2 @convention(thin) () -> @yields @guaranteed VKlass {
// CHECK:       bb0:
// CHECK:         [[VMAKEK:%.*]] = function_ref @$s2sy6vMakeKAA6VKlassCyF :
// CHECK:         [[VMAKEK_RESULT:%.*]] = apply [[VMAKEK]]()
// CHECK:         yield [[VMAKEK_RESULT]], resume bb1, unwind bb2
// CHECK:       bb1:
// CHECK:       bb2:
// CHECK-LABEL: } // end sil function '$s2sy10vYieldTempyAA6VKlassCXyyF'
func vYieldTemp() -> yield borrow VKlass { yield vMakeK() }
