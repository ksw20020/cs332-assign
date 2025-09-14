package funsets

import org.scalatest.FunSuite
import org.junit.runner.RunWith
import org.scalatest.junit.JUnitRunner

@RunWith(classOf[JUnitRunner])
class FunSetSuite extends FunSuite {

  import FunSets._

  trait TestSets {
    val s1 = singletonSet(1)
    val s2 = singletonSet(2)
    val s3 = singletonSet(3)
    val s4 = singletonSet(4)

    val s12 = union(s1, s2)
    val s123 = union(s12, s3)
  }

  test("singletonSet(1) contains 1") {
    new TestSets {
      assert(contains(s1, 1), "Singleton should contain 1")
      assert(!contains(s1, 2), "Singleton should not contain 2")
    }
  }

  test("union contains all elements from both sets") {
    new TestSets {
      val s = union(s1, s2)
      assert(contains(s, 1), "Union should contain 1")
      assert(contains(s, 2), "Union should contain 2")
      assert(!contains(s, 3), "Union should not contain 3")
    }
  }

  test("intersect returns only common elements") {
    new TestSets {
      val sIntersect = intersect(s12, union(s2, s3))
      assert(contains(sIntersect, 2), "Intersect should contain 2")
      assert(!contains(sIntersect, 1), "Intersect should not contain 1")
      assert(!contains(sIntersect, 3), "Intersect should not contain 3")
    }
  }

  test("diff returns elements in first set but not in second") {
    new TestSets {
      val sDiff = diff(s123, union(s2, s3)) // {1,2,3} - {2,3} = {1}
      assert(contains(sDiff, 1), "Diff should contain 1")
      assert(!contains(sDiff, 2), "Diff should not contain 2")
      assert(!contains(sDiff, 3), "Diff should not contain 3")
    }
  }

  test("filter returns elements matching predicate") {
    new TestSets {
      val sFiltered = filter(s123, x => x % 2 == 1) 
      assert(contains(sFiltered, 1), "Filter should contain 1")
      assert(!contains(sFiltered, 2), "Filter should not contain 2")
      assert(contains(sFiltered, 3), "Filter should contain 3")
    }
  }

  test("forall checks if all elements satisfy predicate") {
    new TestSets {
      assert(forall(s123, x => x > 0), "All elements are positive")
      assert(!forall(s123, x => x < 3), "Not all elements are < 3")
    }
  }

  test("exists checks if any element satisfies predicate") {
    new TestSets {
      assert(exists(s123, x => x == 2), "Element 2 exists")
      assert(!exists(s123, x => x == 4), "Element 4 does not exist")
    }
  }

  test("map transforms elements using given function") {
    new TestSets {
      val sMapped = map(s123, x => x * 2) 
      assert(contains(sMapped, 2), "Mapped set should contain 2")
      assert(contains(sMapped, 4), "Mapped set should contain 4")
      assert(contains(sMapped, 6), "Mapped set should contain 6")
      assert(!contains(sMapped, 1), "Mapped set should not contain 1")
    }
  }

  test("toString displays the set properly") {
    new TestSets {
      assert(FunSets.toString(s123) == "{1,2,3}", "Set string representation")
    }
  }
}
