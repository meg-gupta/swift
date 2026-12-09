// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions

struct Inventory {
  var shelves: [[String]] = [["apple"]]
  var total = 0

  mutating func shelf(_ i: Int) -> yield inout [String] {
    print("shelf: begin")
    yield &shelves[i]
    print("shelf: end")
  }

  mutating func count() -> yield inout Int {
    print("count: begin")
    yield &total
    print("count: end")
  }
}

func element(_ a: inout [Int], at i: Int) -> yield inout Int {
  yield &a[i]
}

func double(_ x: inout Int) {
  print("double")
  x *= 2
}

var inv = Inventory()
var a = [1, 2, 3]
var b = [10, 20, 30]

// CHECK: count: begin
// CHECK-NEXT: count: end
&inv.count() = 5
// CHECK-NEXT: count: begin
// CHECK-NEXT: count: end
&inv.count() += 2
// CHECK-NEXT: total: 7
print("total:", inv.total)

// CHECK-NEXT: shelf: begin
// CHECK-NEXT: shelf: end
(&inv.shelf(0)).append("kiwi")
// CHECK-NEXT: shelf: begin
// CHECK-NEXT: shelf: end
&inv.shelf(0)[0] = "pear"
// CHECK-NEXT: shelves: {{\[\["pear", "kiwi"\]\]}}
print("shelves:", inv.shelves)

// CHECK-NEXT: count: begin
// CHECK-NEXT: double
// CHECK-NEXT: count: end
double(&inv.count())
// CHECK-NEXT: total: 14
print("total:", inv.total)

&element(&a, at: 0) = 42
swap(&element(&a, at: 1), &element(&b, at: 2))
// CHECK-NEXT: a: [42, 30, 3] b: [10, 20, 2]
print("a:", a, "b:", b)

// A read takes no `&`, and copies the value out before the coroutine resumes.
// CHECK-NEXT: count: begin
// CHECK-NEXT: count: end
// CHECK-NEXT: read: 14
print("read:", inv.count())
