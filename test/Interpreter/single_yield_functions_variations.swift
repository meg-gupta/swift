// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions

// Single-yield functions with copyable, class, generic and noncopyable yields,
// called from every kind of call site, nested and with temporaries. The
// coroutines print when they begin and end, so the output shows when each one
// runs relative to the other arguments of the call.

final class Tracked {
  let name: String
  init(_ name: String) { self.name = name }
  deinit { print("deinit \(name)") }
}

struct Resource: ~Copyable {
  var name: String
  var count = 0
  init(_ name: String) { self.name = name }
  deinit { print("deinit \(name)") }
}

struct Store {
  var n = 0
  var tracked: Tracked

  init(_ name: String) { tracked = Tracked(name) }

  func owned() -> yield Tracked {
    print("owned: begin")
    yield tracked
    print("owned: end")
  }

  func borrowed() -> yield borrow Tracked {
    print("borrowed: begin")
    yield tracked
    print("borrowed: end")
  }

  mutating func mutable() -> yield inout Int {
    print("mutable: begin")
    yield &n
    print("mutable: end")
  }

  static func answer() -> yield Int {
    yield 42
  }
}

struct Table: ~Copyable {
  var row = Resource("row")

  borrowing func borrowedRow() -> yield borrow Resource {
    print("row: begin")
    yield row
    print("row: end")
  }

  mutating func mutableRow() -> yield inout Resource {
    print("mutableRow: begin")
    yield &row
    print("mutableRow: end")
  }
}

struct Box<T> {
  var value: T

  func owned() -> yield T {
    print("box owned: begin")
    yield value
    print("box owned: end")
  }

  func borrowed() -> yield borrow T {
    print("box borrowed: begin")
    yield value
    print("box borrowed: end")
  }

  mutating func mutable() -> yield inout T {
    print("box mutable: begin")
    yield &value
    print("box mutable: end")
  }
}

struct NCBox<T: ~Copyable>: ~Copyable {
  var value: T

  borrowing func borrowed() -> yield borrow T {
    print("ncbox borrowed: begin")
    yield value
    print("ncbox borrowed: end")
  }
}

final class Counter {
  var n = 0

  func mutable() -> yield inout Int {
    print("counter: begin")
    yield &n
    print("counter: end")
  }
}

struct Outer {
  var store = Store("outer")

  mutating func inner() -> yield inout Store {
    print("inner: begin")
    yield &store
    print("inner: end")
  }
}

func passInout(_ x: inout Int) -> yield inout Int {
  print("pass: begin")
  yield &x
  print("pass: end")
}

func passBorrow(_ r: borrowing Resource) -> yield borrow Resource {
  print("passBorrow: begin")
  yield r
  print("passBorrow: end")
}

func makeResource(_ name: String) -> yield Resource {
  print("make: begin")
  yield Resource(name)
  print("make: end")
}

func forward(_ s: inout Store) -> yield inout Int {
  print("forward: begin")
  yield &s.mutable()
  print("forward: end")
}

func forwardRow(_ t: borrowing Table) -> yield borrow Resource {
  print("forwardRow: begin")
  yield t.borrowedRow()
  print("forwardRow: end")
}

func yieldTemporary() -> yield borrow Tracked {
  print("temporary: begin")
  yield Tracked("yielded")
  print("temporary: end")
}

func other(_ label: String) -> Int {
  print(label)
  return 1
}

func show(_ t: Tracked, _ x: Int) { print("show \(t.name) \(x)") }
func showBorrowing(_ t: borrowing Tracked, _ x: Int) { print("showBorrowing \(t.name) \(x)") }
func showResource(_ r: borrowing Resource, _ x: Int) { print("showResource \(r.name) \(x)") }
func consume(_ r: consuming Resource) { print("consume \(r.name)") }
func addInout(_ x: inout Int, _ y: Int) {
  print("addInout")
  x += y
}
func showValue<T>(_ t: T) { print("showValue \(t)") }
func showNC<T: ~Copyable>(_ t: borrowing T) { print("showNC") }

@inline(never)
func testOwned() {
  print("-- owned")
  let s = Store("store")
  // An owned yield is taken and the coroutine resumes before the next argument.
  show(s.owned(), other("other"))
  _ = s.owned()
  print(Store.answer())
  consume(makeResource("made"))
  print("-- owned done")
}
// CHECK-LABEL: -- owned
// CHECK-NEXT: owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: other
// CHECK-NEXT: show store 1
// CHECK-NEXT: owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: 42
// CHECK-NEXT: make: begin
// CHECK-NEXT: make: end
// CHECK-NEXT: consume made
// CHECK-NEXT: deinit made
// CHECK-NEXT: -- owned done
// CHECK-NEXT: deinit store

@inline(never)
func testBorrowed() {
  print("-- borrowed")
  let s = Store("store")
  // A copyable borrowed yield is copied, so the coroutine resumes in order.
  show(s.borrowed(), other("other"))
  showBorrowing(s.borrowed(), other("other"))
  print(s.borrowed().name)
  print("-- borrowed done")
}
// CHECK-LABEL: -- borrowed
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: other
// CHECK-NEXT: show store 1
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: other
// CHECK-NEXT: showBorrowing store 1
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: store
// CHECK-NEXT: -- borrowed done
// CHECK-NEXT: deinit store

@inline(never)
func testInout() {
  print("-- inout")
  var s = Store("store")
  // An inout yield is accessed like an inout argument: after the other
  // arguments, and the coroutine resumes after the call.
  addInout(&s.mutable(), other("other"))
  s.mutable() += 5
  s.mutable() = s.n * 2
  print(s.n)
  print("-- inout done")
}
// CHECK-LABEL: -- inout
// CHECK-NEXT: other
// CHECK-NEXT: mutable: begin
// CHECK-NEXT: addInout
// CHECK-NEXT: mutable: end
// CHECK-NEXT: mutable: begin
// CHECK-NEXT: mutable: end
// CHECK-NEXT: mutable: begin
// CHECK-NEXT: mutable: end
// CHECK-NEXT: 12
// CHECK-NEXT: -- inout done
// CHECK-NEXT: deinit store

@inline(never)
func testNoncopyable() {
  print("-- noncopyable")
  var t = Table()
  // A noncopyable borrowed yield stays borrowed for the call, like any
  // borrowed noncopyable argument: after the other arguments.
  showResource(t.borrowedRow(), other("other"))
  t.mutableRow().count += 3
  print(t.borrowedRow().count)
  print("-- noncopyable done")
}
// CHECK-LABEL: -- noncopyable
// CHECK-NEXT: other
// CHECK-NEXT: row: begin
// CHECK-NEXT: showResource row 1
// CHECK-NEXT: row: end
// CHECK-NEXT: mutableRow: begin
// CHECK-NEXT: mutableRow: end
// CHECK-NEXT: row: begin
// CHECK-NEXT: row: end
// CHECK-NEXT: 3
// CHECK-NEXT: -- noncopyable done
// CHECK-NEXT: deinit row

@inline(never)
func testGeneric() {
  print("-- generic")
  var b = Box(value: Tracked("boxed"))
  // The owned yield of a generic T is @in, and the call is the base of `.name`.
  showValue(b.owned().name)
  showValue(b.borrowed().name)
  b.mutable() = Tracked("replaced")
  showValue(b.value.name)
  var ints = Box(value: 1)
  ints.mutable() += 1
  showValue(ints.value)
  let nc = NCBox(value: Resource("ncboxed"))
  showNC(nc.borrowed())
  print("-- generic done")
}
// CHECK-LABEL: -- generic
// CHECK-NEXT: box owned: begin
// CHECK-NEXT: box owned: end
// CHECK-NEXT: showValue boxed
// CHECK-NEXT: box borrowed: begin
// CHECK-NEXT: box borrowed: end
// CHECK-NEXT: showValue boxed
// CHECK-NEXT: box mutable: begin
// CHECK-NEXT: deinit boxed
// CHECK-NEXT: box mutable: end
// CHECK-NEXT: showValue replaced
// CHECK-NEXT: box mutable: begin
// CHECK-NEXT: box mutable: end
// CHECK-NEXT: showValue 2
// CHECK-NEXT: ncbox borrowed: begin
// CHECK-NEXT: showNC
// CHECK-NEXT: ncbox borrowed: end
// CHECK-NEXT: -- generic done
// The order in which locals are destroyed at the end of a function isn't specified.
// CHECK-DAG: deinit ncboxed
// CHECK-DAG: deinit replaced

@inline(never)
func testClass() {
  print("-- class")
  let c = Counter()
  addInout(&c.mutable(), other("other"))
  print(c.n)
  print("-- class done")
}
// CHECK-LABEL: -- class
// CHECK-NEXT: other
// CHECK-NEXT: counter: begin
// CHECK-NEXT: addInout
// CHECK-NEXT: counter: end
// CHECK-NEXT: 1
// CHECK-NEXT: -- class done

@inline(never)
func testNested() {
  print("-- nested")
  var s = Store("store")
  // A single-yield call as the inout argument of another.
  passInout(&s.mutable()) += 1
  // A single-yield call as the base of another.
  var o = Outer()
  o.inner().mutable() += 1
  // A noncopyable borrowed yield passed to another single-yield function.
  let t = Table()
  showResource(passBorrow(t.borrowedRow()), 7)
  // The callee yields another single-yield function's yield.
  forward(&s) += 1
  showResource(forwardRow(t), 8)
  print(s.n, o.store.n)
  print("-- nested done")
}
// CHECK-LABEL: -- nested
// CHECK-NEXT: mutable: begin
// CHECK-NEXT: pass: begin
// CHECK-NEXT: pass: end
// CHECK-NEXT: mutable: end
// CHECK-NEXT: inner: begin
// CHECK-NEXT: mutable: begin
// CHECK-NEXT: mutable: end
// CHECK-NEXT: inner: end
// CHECK-NEXT: row: begin
// CHECK-NEXT: passBorrow: begin
// CHECK-NEXT: showResource row 7
// CHECK-NEXT: passBorrow: end
// CHECK-NEXT: row: end
// CHECK-NEXT: forward: begin
// CHECK-NEXT: mutable: begin
// CHECK-NEXT: mutable: end
// CHECK-NEXT: forward: end
// CHECK-NEXT: forwardRow: begin
// CHECK-NEXT: row: begin
// CHECK-NEXT: showResource row 8
// CHECK-NEXT: row: end
// CHECK-NEXT: forwardRow: end
// CHECK-NEXT: 2 1
// CHECK-NEXT: -- nested done
// CHECK-DAG: deinit row
// CHECK-DAG: deinit outer
// CHECK-DAG: deinit store

@inline(never)
func testTemporaries() {
  print("-- temporaries")
  // A temporary base lives until its coroutine resumes. The copied yield
  // outlives it.
  show(Store("temporary base").borrowed(), 1)
  // A temporary argument lives until the coroutine that borrows it resumes.
  showResource(passBorrow(Resource("temporary argument")), 2)
  // A temporary yielded by the callee lives until the callee resumes.
  show(yieldTemporary(), 3)
  print("-- temporaries done")
}
// CHECK-LABEL: -- temporaries
// CHECK-NEXT: borrowed: begin
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: show temporary base 1
// CHECK-NEXT: deinit temporary base
// CHECK-NEXT: passBorrow: begin
// CHECK-NEXT: showResource temporary argument 2
// CHECK-NEXT: passBorrow: end
// CHECK-NEXT: deinit temporary argument
// CHECK-NEXT: temporary: begin
// CHECK-NEXT: temporary: end
// CHECK-NEXT: show yielded 3
// CHECK-NEXT: deinit yielded
// CHECK-NEXT: -- temporaries done

testOwned()
testBorrowed()
testInout()
testNoncopyable()
testGeneric()
testClass()
testNested()
testTemporaries()
print("done")
// CHECK-NEXT: done
