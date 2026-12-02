// RUN: %target-run-simple-swift(-enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all -enable-experimental-feature SingleYieldFunctions) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_SingleYieldFunctions

struct Resource: ~Copyable {
  var n = 0
}

struct Holder: ~Copyable {
  var resource = Resource()

  borrowing func owned() -> yield Resource {
    print("owned: begin")
    yield Resource(n: resource.n + 1)
    print("owned: end")
  }
}

var holder = Holder()

func useAndModifyHolder(_ r: borrowing Resource) {
  print("use \(r.n)")
  holder.resource.n += 10
}

func showAndModifyHolder(_ n: Int) {
  print("show \(n)")
  holder.resource.n += 10
}

// An owned yield belongs to the caller, so the coroutine and its access to
// `holder` end before the value is used.
@inline(never)
func test() {
  useAndModifyHolder(holder.owned())
  print(holder.resource.n)
  showAndModifyHolder(holder.owned().n)
  print(holder.resource.n)
}

test()
// CHECK:      owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: use 1
// CHECK-NEXT: 10
// CHECK-NEXT: owned: begin
// CHECK-NEXT: owned: end
// CHECK-NEXT: show 11
// CHECK-NEXT: 20
