// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions

struct Box {
  var n = 0
}

class Base {
  var box = Box()

  func mutableBox() -> yield inout Box {
    print("Base.mutableBox")
    yield &box
  }

  func borrowedBox() -> yield borrow Box {
    print("Base.borrowedBox")
    yield box
  }

  func ownedBox() -> yield Box {
    print("Base.ownedBox")
    yield box
  }
}

class Derived: Base {
  override func mutableBox() -> yield inout Box {
    print("Derived.mutableBox")
    yield &box
  }

  override func borrowedBox() -> yield borrow Box {
    print("Derived.borrowedBox")
    yield box
  }

  override func ownedBox() -> yield Box {
    print("Derived.ownedBox")
    yield box
  }
}

// Each call is the base of a member access.
@inline(never)
func test(_ c: Base) {
  print(c.borrowedBox().n)
  print(c.ownedBox().n)
}

test(Base())
// CHECK:      Base.borrowedBox
// CHECK-NEXT: 0
// CHECK-NEXT: Base.ownedBox
// CHECK-NEXT: 0

test(Derived())
// CHECK-NEXT: Derived.borrowedBox
// CHECK-NEXT: 0
// CHECK-NEXT: Derived.ownedBox
// CHECK-NEXT: 0
