// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions

struct Failure: Error {
  var reason: String
}

func check(_ fail: Bool, _ reason: String) throws {
  if fail {
    throw Failure(reason: reason)
  }
}

struct Holder {
  var value = "a string too long to be small"

  func owned(failing fail: Bool) throws -> yield String {
    print("owned: ramp")
    defer { print("owned: cleanup") }
    if fail {
      throw Failure(reason: "owned")
    }
    yield value
    print("owned: end")
  }

  func borrowed(failing fail: Bool) throws -> yield borrow String {
    print("borrowed: ramp")
    try check(fail, "borrowed")
    yield value
    print("borrowed: end")
  }

  mutating func mutable(failing fail: Bool) throws -> yield inout String {
    print("mutable: ramp")
    try check(fail, "mutable")
    yield &value
    print("mutable: end")
  }
}

func append(_ s: inout String) {
  print("append")
  s += ", now longer"
}

func report(_ body: () throws -> Void) {
  do {
    try body()
  } catch let error as Failure {
    print("caught:", error.reason)
  } catch {
    print("caught unexpected:", error)
  }
}

var h = Holder()

// CHECK:      owned: ramp
// CHECK-NEXT: owned: end
// CHECK-NEXT: owned: cleanup
// CHECK-NEXT: owned: a string too long to be small
report { print("owned:", try h.owned(failing: false)) }

// CHECK-NEXT: owned: ramp
// CHECK-NEXT: owned: cleanup
// CHECK-NEXT: caught: owned
report { print("owned:", try h.owned(failing: true)) }

// CHECK-NEXT: borrowed: ramp
// CHECK-NEXT: borrowed: end
// CHECK-NEXT: borrowed: a string too long to be small
report {
  let b: String = try h.borrowed(failing: false)
  print("borrowed:", b)
}

// CHECK-NEXT: borrowed: ramp
// CHECK-NEXT: caught: borrowed
report {
  let b: String = try h.borrowed(failing: true)
  print("borrowed:", b)
}

// CHECK-NEXT: mutable: ramp
// CHECK-NEXT: append
// CHECK-NEXT: mutable: end
report { append(&(try h.mutable(failing: false))) }

// CHECK-NEXT: mutable: ramp
// CHECK-NEXT: caught: mutable
report { append(&(try h.mutable(failing: true))) }

// The failed access left the value alone.
// CHECK-NEXT: value: a string too long to be small, now longer
print("value:", h.value)

// CHECK-NEXT: borrowed: ramp
// CHECK-NEXT: try?: nil
print("try?:", (try? h.borrowed(failing: true)) as String? ?? "nil")

func propagate(_ fail: Bool) throws -> String {
  return try h.owned(failing: fail) + "!"
}

// CHECK-NEXT: owned: ramp
// CHECK-NEXT: owned: end
// CHECK-NEXT: owned: cleanup
// CHECK-NEXT: propagated: a string too long to be small, now longer!
// CHECK-NEXT: owned: ramp
// CHECK-NEXT: owned: cleanup
// CHECK-NEXT: caught: owned
report { print("propagated:", try propagate(false)) }
report { print("propagated:", try propagate(true)) }

struct Box<T> {
  var value: T

  func owned(failing fail: Bool) throws -> yield T {
    try check(fail, "generic owned")
    yield value
  }

  mutating func mutable(failing fail: Bool) throws -> yield inout T {
    try check(fail, "generic mutable")
    yield &value
    print("generic mutable: end")
  }
}

func replace<T>(_ box: inout Box<T>, with newValue: T,
                failing fail: Bool) throws -> T {
  let old: T = try box.owned(failing: false)
  try box.mutable(failing: fail) = newValue
  return old
}

var g = Box(value: "a generic string too long to be small")

// CHECK-NEXT: generic owned: a generic string too long to be small
report { print("generic owned:", try g.owned(failing: false)) }

// CHECK-NEXT: caught: generic owned
report { print("generic owned:", try g.owned(failing: true)) }

// CHECK-NEXT: caught: generic mutable
// CHECK-NEXT: generic value: a generic string too long to be small
report { _ = try replace(&g, with: "a replacement", failing: true) }
print("generic value:", g.value)

// CHECK-NEXT: generic mutable: end
// CHECK-NEXT: generic value: a replacement string too long to be small
report {
  _ = try replace(&g, with: "a replacement string too long to be small",
                  failing: false)
}
print("generic value:", g.value)

struct Resource: ~Copyable {
  var name: String

  deinit {
    print("deinit:", name)
  }
}

struct Owner: ~Copyable {
  var resource: Resource

  borrowing func borrowed(failing fail: Bool) throws -> yield borrow Resource {
    try check(fail, "noncopyable borrowed")
    yield resource
  }

  mutating func mutable(failing fail: Bool) throws -> yield inout Resource {
    try check(fail, "noncopyable mutable")
    yield &resource
    print("noncopyable mutable: end")
  }
}

func makeResource(_ name: String, failing fail: Bool) throws -> yield Resource {
  let resource = Resource(name: name)
  try check(fail, "noncopyable owned")
  yield resource
}

func show(_ r: borrowing Resource) {
  print("noncopyable borrowed:", r.name)
}

func rename(_ r: inout Resource) {
  print("rename")
  r.name += ", renamed"
}

func consumeResource(_ r: consuming Resource) {
  print("noncopyable owned:", r.name)
}

func testNoncopyable() {
  var o = Owner(resource: Resource(name: "a noncopyable resource name"))

  report { show(try o.borrowed(failing: false)) }
  report { show(try o.borrowed(failing: true)) }
  report { rename(&(try o.mutable(failing: false))) }
  report { rename(&(try o.mutable(failing: true))) }
  print("noncopyable value:", o.resource.name)

  report { consumeResource(try makeResource("a fresh resource", failing: false)) }
  report { consumeResource(try makeResource("a dropped resource", failing: true)) }
}

// CHECK-NEXT: noncopyable borrowed: a noncopyable resource name
// CHECK-NEXT: caught: noncopyable borrowed
// CHECK-NEXT: rename
// CHECK-NEXT: noncopyable mutable: end
// CHECK-NEXT: caught: noncopyable mutable
// CHECK-NEXT: noncopyable value: a noncopyable resource name, renamed
// CHECK-NEXT: noncopyable owned: a fresh resource
// CHECK-NEXT: deinit: a fresh resource
// CHECK-NEXT: deinit: a dropped resource
// CHECK-NEXT: caught: noncopyable owned
// CHECK-NEXT: deinit: a noncopyable resource name, renamed
testNoncopyable()
