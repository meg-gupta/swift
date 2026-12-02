// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions -enable-experimental-feature Lifetimes) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions
// REQUIRES: swift_feature_Lifetimes

struct Holder {
  var value = "a string too long to be small"

  func owned() -> yield String {
    yield value
  }

  func borrowed() -> yield borrow String {
    yield value
  }

  mutating func mutable() -> yield inout String {
    print("mutable: begin")
    yield &value
    print("mutable: end")
  }
}

func append(_ s: inout String) {
  print("append")
  s += ", now longer"
}

var h = Holder()

// CHECK: owned: a string too long to be small
print("owned:", h.owned())

// CHECK-NEXT: borrowed: a string too long to be small
let b: String = h.borrowed()
print("borrowed:", b)

// CHECK-NEXT: mutable: begin
// CHECK-NEXT: append
// CHECK-NEXT: mutable: end
append(&h.mutable())

// CHECK-NEXT: value: a string too long to be small, now longer
print("value:", h.value)

struct Resource: ~Copyable {
  var name: String
}

struct Owner: ~Copyable {
  var resource: Resource

  borrowing func borrowed() -> yield borrow Resource {
    yield resource
  }

  mutating func mutable() -> yield inout Resource {
    print("noncopyable mutable: begin")
    yield &resource
    print("noncopyable mutable: end")
  }
}

func show(_ r: borrowing Resource) {
  print("noncopyable borrowed:", r.name)
}

func rename(_ r: inout Resource) {
  print("rename")
  r.name += ", renamed"
}

func makeResource(_ name: String) -> yield Resource {
  yield Resource(name: name)
}

func consumeResource(_ r: consuming Resource) {
  print("noncopyable owned:", r.name)
}

func testOwnedNoncopyable() {
  let fresh = makeResource("a freshly made resource name")
  consumeResource(fresh)
}

// CHECK-NEXT: noncopyable owned: a freshly made resource name
testOwnedNoncopyable()

var o = Owner(resource: Resource(name: "a noncopyable resource name"))

// CHECK-NEXT: noncopyable borrowed: a noncopyable resource name
show(o.borrowed())

// CHECK-NEXT: noncopyable mutable: begin
// CHECK-NEXT: rename
// CHECK-NEXT: noncopyable mutable: end
rename(&o.mutable())

// CHECK-NEXT: noncopyable value: a noncopyable resource name, renamed
print("noncopyable value:", o.resource.name)

struct Box<T> {
  var value: T

  func owned() -> yield T {
    yield value
  }

  func borrowed() -> yield borrow T {
    yield value
  }

  mutating func mutable() -> yield inout T {
    print("generic mutable: begin")
    yield &value
    print("generic mutable: end")
  }
}

func borrowedValue<T>(_ box: Box<T>) -> T {
  return box.borrowed()
}

func replace<T>(_ box: inout Box<T>, with newValue: T) -> T {
  let old: T = box.owned()
  box.mutable() = newValue
  return old
}

var g = Box(value: "a generic string too long to be small")

// CHECK-NEXT: generic owned: a generic string too long to be small
print("generic owned:", g.owned())

// CHECK-NEXT: generic borrowed: a generic string too long to be small
print("generic borrowed:", borrowedValue(g))

// CHECK-NEXT: generic mutable: begin
// CHECK-NEXT: append
// CHECK-NEXT: generic mutable: end
append(&g.mutable())

// CHECK-NEXT: generic mutable: begin
// CHECK-NEXT: generic mutable: end
// CHECK-NEXT: generic replaced: a generic string too long to be small, now longer
// CHECK-NEXT: generic value: a replacement string too long to be small
let replaced = replace(&g, with: "a replacement string too long to be small")
print("generic replaced:", replaced)
print("generic value:", g.value)

struct NCBox<T: ~Copyable>: ~Copyable {
  var value: T

  borrowing func borrowed() -> yield borrow T {
    yield value
  }

  mutating func mutable() -> yield inout T {
    print("generic noncopyable mutable: begin")
    yield &value
    print("generic noncopyable mutable: end")
  }
}

func pass<T: ~Copyable>(_ value: consuming T) -> yield T {
  yield value
}

func withBorrowed<T: ~Copyable>(_ box: borrowing NCBox<T>,
                                _ body: (borrowing T) -> Void) {
  body(box.borrowed())
}

func withMutable<T: ~Copyable>(_ box: inout NCBox<T>,
                               _ body: (inout T) -> Void) {
  body(&box.mutable())
}

func testOwnedGenericNoncopyable() {
  let passed: Resource = pass(Resource(name: "a passed resource name"))
  consumeResource(passed)
}

var ncb = NCBox(value: Resource(name: "a generic noncopyable resource name"))

// CHECK-NEXT: noncopyable borrowed: a generic noncopyable resource name
show(ncb.borrowed())

// CHECK-NEXT: noncopyable borrowed: a generic noncopyable resource name
withBorrowed(ncb) { show($0) }

// CHECK-NEXT: generic noncopyable mutable: begin
// CHECK-NEXT: rename
// CHECK-NEXT: generic noncopyable mutable: end
rename(&ncb.mutable())

// CHECK-NEXT: generic noncopyable mutable: begin
// CHECK-NEXT: rename
// CHECK-NEXT: generic noncopyable mutable: end
withMutable(&ncb) { rename(&$0) }

// CHECK-NEXT: generic noncopyable value: a generic noncopyable resource name, renamed, renamed
print("generic noncopyable value:", ncb.value.name)

// CHECK-NEXT: noncopyable owned: a passed resource name
testOwnedGenericNoncopyable()

struct Label: ~Escapable {
  var text: String

  @_lifetime(immortal)
  init(_ text: String) {
    self.text = text
  }
}

struct Labeler {
  var prefix: String

  func label() -> yield Label {
    yield Label(prefix + " label")
  }
}

struct LabelBox: ~Escapable {
  var label: Label

  @_lifetime(copy label)
  init(_ label: consuming Label) {
    self.label = label
  }

  @_lifetime(copy self)
  borrowing func borrowedLabel() -> yield borrow Label {
    yield label
  }

  @_lifetime(&self)
  mutating func mutableLabel() -> yield inout Label {
    print("nonescapable mutable: begin")
    yield &label
    print("nonescapable mutable: end")
  }
}

func printLabel(_ label: borrowing Label) {
  print("nonescapable:", label.text)
}

func relabel(_ label: inout Label) {
  print("relabel")
  label.text += ", relabeled"
}

func passThrough<T: ~Escapable>(_ t: borrowing T) -> yield borrow T {
  yield t
}

func testNonescapable() {
  let labeler = Labeler(prefix: "an owned nonescapable")
  printLabel(labeler.label())

  var box = LabelBox(Label("a borrowed nonescapable label"))
  printLabel(box.borrowedLabel())

  relabel(&box.mutableLabel())
  printLabel(passThrough(box.label))
}

// CHECK-NEXT: nonescapable: an owned nonescapable label
// CHECK-NEXT: nonescapable: a borrowed nonescapable label
// CHECK-NEXT: nonescapable mutable: begin
// CHECK-NEXT: relabel
// CHECK-NEXT: nonescapable mutable: end
// CHECK-NEXT: nonescapable: a borrowed nonescapable label, relabeled
testNonescapable()
