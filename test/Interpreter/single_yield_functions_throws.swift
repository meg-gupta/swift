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

// CHECK-NEXT: borrowed: ramp
// CHECK-NEXT: try?: nil
print("try?:", (try? h.borrowed(failing: true)) as String? ?? "nil")

func propagate(_ fail: Bool) throws -> String {
  return try h.owned(failing: fail) + "!"
}

// CHECK-NEXT: owned: ramp
// CHECK-NEXT: owned: end
// CHECK-NEXT: owned: cleanup
// CHECK-NEXT: propagated: a string too long to be small!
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
}

var g = Box(value: "a generic string too long to be small")

// CHECK-NEXT: generic owned: a generic string too long to be small
report { print("generic owned:", try g.owned(failing: false)) }

// CHECK-NEXT: caught: generic owned
report { print("generic owned:", try g.owned(failing: true)) }

struct Resource: ~Copyable {
  var name: String

  deinit {
    print("deinit:", name)
  }
}

func makeResource(_ name: String, failing fail: Bool) throws -> yield Resource {
  let resource = Resource(name: name)
  try check(fail, "noncopyable owned")
  yield resource
}

func consumeResource(_ r: consuming Resource) {
  print("noncopyable owned:", r.name)
}

// CHECK-NEXT: noncopyable owned: a fresh resource
// CHECK-NEXT: deinit: a fresh resource
// CHECK-NEXT: deinit: a dropped resource
// CHECK-NEXT: caught: noncopyable owned
report { consumeResource(try makeResource("a fresh resource", failing: false)) }
report { consumeResource(try makeResource("a dropped resource", failing: true)) }

func rethrowing(_ body: () throws -> String) rethrows -> yield String {
  print("rethrowing: ramp")
  yield try body()
  print("rethrowing: end")
}

// CHECK-NEXT: rethrowing: ramp
// CHECK-NEXT: rethrowing: end
// CHECK-NEXT: rethrowing: not thrown
print("rethrowing:", rethrowing { "not thrown" })

// CHECK-NEXT: rethrowing: ramp
// CHECK-NEXT: caught: rethrowing
report {
  print("rethrowing:", try rethrowing { throw Failure(reason: "rethrowing") })
}

class Base {
  func describe(failing fail: Bool) throws -> yield String {
    try check(fail, "base")
    yield "base"
  }
}

class Derived: Base {
  override func describe(failing fail: Bool) throws -> yield String {
    try check(fail, "derived")
    yield "derived"
  }
}

func describe(_ b: Base, failing fail: Bool) {
  report { print("describe:", try b.describe(failing: fail)) }
}

// CHECK-NEXT: describe: base
// CHECK-NEXT: caught: base
// CHECK-NEXT: describe: derived
// CHECK-NEXT: caught: derived
describe(Base(), failing: false)
describe(Base(), failing: true)
describe(Derived(), failing: false)
describe(Derived(), failing: true)
