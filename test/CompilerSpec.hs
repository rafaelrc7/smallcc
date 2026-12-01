module CompilerSpec (spec) where

import           CompilerHarness (assertRejected, compileAndCapture,
                                  compileAndRun, compileMixed, compileStages,
                                  compileWithDefaultOutput,
                                  compileWithLibraries)
import           System.Exit     (ExitCode (ExitFailure, ExitSuccess))
import           Test.Hspec      (Spec, describe, it, shouldReturn)

spec :: Spec
spec = do
  describe "Expressions" $ do
    it "applies complement to a negated operand" $
      compileAndRun "expressions/nested-unary.c" `shouldReturn` ExitFailure 11
    it "evaluates multiplication before addition and subtraction" $
      compileAndRun "expressions/mixed-precedence.c" `shouldReturn` ExitFailure 21
    it "left-associative subtraction and division" $
      compileAndRun "expressions/left-associative.c" `shouldReturn` ExitSuccess
    it "bitwise precedence preserves a selected bit" $
      compileAndRun "expressions/bitwise.c" `shouldReturn` ExitSuccess
    it "right shift uses the signedness of the left operand" $
      compileAndRun "expressions/right-shift.c" `shouldReturn` ExitSuccess
    it "short-circuits a logical expression" $
      compileAndRun "expressions/short-circuit.c" `shouldReturn` ExitSuccess
    it "logical and skips the right operand when the left operand is false" $
      compileAndRun "expressions/logical-and.c" `shouldReturn` ExitSuccess
    it "the conditional operator evaluates only the selected branch" $
      compileAndRun "expressions/conditional.c" `shouldReturn` ExitSuccess
    it "parses chained assignments from right to left" $
      compileAndRun "expressions/assignment-associativity.c" `shouldReturn` ExitSuccess
    it "compound assignment evaluates the destination once" $
      compileAndRun "expressions/compound-lvalue.c" `shouldReturn` ExitSuccess
    it "prefix and postfix updates yield different values" $
      compileAndRun "expressions/increment-values.c" `shouldReturn` ExitSuccess

  describe "Numeric behavior" $ do
    it "sign-extends a negative int to long" $
      compileAndRun "expressions/sign-extension.c" `shouldReturn` ExitSuccess
    it "wraps unsigned int addition at 32 bits" $
      compileAndRun "expressions/unsigned-wrap.c" `shouldReturn` ExitSuccess
    it "signed division and remainder truncate toward zero" $
      compileAndRun "expressions/negative-remainder.c" `shouldReturn` ExitSuccess
    it "unsigned char promotes to int before compound right shift" $
      compileAndRun "expressions/char-promotion.c" `shouldReturn` ExitSuccess
    it "unsigned long division retains the high bit" $
      compileAndRun "expressions/unsigned-long-division.c" `shouldReturn` ExitSuccess
    it "truncates a negative double toward zero" $
      compileAndRun "expressions/double-to-int.c" `shouldReturn` ExitSuccess
    it "unsigned long values at the high end round to double" $
      compileAndRun "expressions/unsigned-to-double.c" `shouldReturn` ExitSuccess
    it "double to unsigned long accepts values above signed long range" $
      compileAndRun "expressions/double-to-unsigned.c" `shouldReturn` ExitSuccess
    it "floating arithmetic uses double precision" $
      compileAndRun "expressions/double-arithmetic.c" `shouldReturn` ExitSuccess
    it "floating negative zero retains its sign in division" $
      compileAndRun "expressions/negative-zero.c" `shouldReturn` ExitSuccess
    it "NaN is unordered and truthy" $
      compileAndRun "expressions/nan.c" `shouldReturn` ExitSuccess
    it "subnormal double literals remain nonzero" $
      compileAndRun "expressions/subnormal.c" `shouldReturn` ExitSuccess
    it "rounds decimal literals halfway between two doubles to even" $
      compileAndRun "expressions/double-rounding.c" `shouldReturn` ExitSuccess
    it "rounds an overflowing double literal to infinity" $
      compileAndRun "expressions/double-overflow.c" `shouldReturn` ExitSuccess

  describe "Control flow" $ do
    it "binds else to the closest if" $
      compileAndRun "control-flow/dangling-else.c" `shouldReturn` ExitSuccess
    it "returns to the condition when a while loop continues" $
      compileAndRun "control-flow/while-continue.c" `shouldReturn` ExitFailure 7
    it "for continue runs the post expression and break leaves the loop" $
      compileAndRun "control-flow/for-break-continue.c" `shouldReturn` ExitSuccess
    it "do-while executes its body with a false condition" $
      compileAndRun "control-flow/do-while.c" `shouldReturn` ExitSuccess
    it "goto jumps to the named label" $
      compileAndRun "control-flow/goto.c" `shouldReturn` ExitSuccess
    it "switch handles fallthrough and default" $
      compileAndRun "control-flow/switch-fallthrough.c" `shouldReturn` ExitSuccess
    it "continue in a switch targets the enclosing loop" $
      compileAndRun "control-flow/switch-in-loop.c" `shouldReturn` ExitSuccess
    it "unsigned long switch cases preserve their high bits" $
      compileAndRun "control-flow/wide-switch.c" `shouldReturn` ExitSuccess

  describe "Functions" $ do
    it "passes arguments in order and returns the result" $
      compileAndRun "functions/argument-order.c" `shouldReturn` ExitFailure 23
    it "recursion preserves the caller's local state" $
      compileAndRun "functions/recursive-call.c" `shouldReturn` ExitSuccess
    it "passes integer arguments that overflow the argument registers" $
      compileAndRun "functions/stack-integers.c" `shouldReturn` ExitSuccess
    it "passes floating arguments that overflow the argument registers" $
      compileAndRun "functions/stack-doubles.c" `shouldReturn` ExitSuccess
    it "void calls and casts preserve side effects" $
      compileAndRun "functions/void-effects.c" `shouldReturn` ExitSuccess

  describe "Variables and linkage" $ do
    it "keeps an outer variable when an inner declaration shadows it" $
      compileAndRun "variables/block-shadowing.c" `shouldReturn` ExitFailure 8
    it "preserves a local static variable across calls" $
      compileAndRun "variables/static-local.c" `shouldReturn` ExitFailure 9
    it "tentative globals are zeroed and visible through a block extern declaration" $
      compileAndRun "objects/tentative-global.c" `shouldReturn` ExitSuccess
    it "block extern can refer to a file-scope static object" $
      compileAndRun "variables/extern-internal.c" `shouldReturn` ExitSuccess

  describe "Pointers and arrays" $ do
    it "updates an object through a pointer" $
      compileAndRun "objects/pointer-store.c" `shouldReturn` ExitFailure 29
    it "scales an array offset by the element size" $
      compileAndRun "objects/array-offset.c" `shouldReturn` ExitFailure 31
    it "pointer subtraction counts elements and can be negative" $
      compileAndRun "objects/pointer-difference.c" `shouldReturn` ExitSuccess
    it "multidimensional arrays scale row offsets and zero omitted elements" $
      compileAndRun "objects/nested-array.c" `shouldReturn` ExitSuccess
    it "parses a pointer-to-array declarator and a parenthesized type name" $
      compileAndRun "objects/pointer-to-row.c" `shouldReturn` ExitSuccess
    it "aligns arrays of at least sixteen bytes at sixteen-byte boundaries" $
      compileAndRun "objects/array-alignment.c" `shouldReturn` ExitSuccess
    it "accepts an integer constant expression as a null pointer constant" $
      compileAndRun "objects/null-expression.c" `shouldReturn` ExitSuccess
    it "static pointer arrays keep full-sized null elements" $
      compileAndRun "objects/static-pointer-array.c" `shouldReturn` ExitSuccess
    it "allocated storage survives conversion through void pointers" $
      compileAndRun "objects/heap.c" `shouldReturn` ExitSuccess

  describe "Strings" $ do
    it "includes a null terminator in a character array initializer" $
      compileAndRun "objects/string-terminator.c" `shouldReturn` ExitSuccess
    it "allows a string initializer that fills the character array exactly" $
      compileAndRun "objects/exact-fit-string.c" `shouldReturn` ExitSuccess
    it "static string pointers reference concatenated literals" $
      compileAndRun "objects/static-string.c" `shouldReturn` ExitSuccess
    it "prints concatenated string literals with their escapes intact" $
      compileAndCapture "objects/string-output.c"
        `shouldReturn` (ExitSuccess, "north\tstar\\end\n", "")

  describe "sizeof" $ do
    it "uses the whole array size" $
      compileAndRun "objects/sizeof-array.c" `shouldReturn` ExitFailure 12
    it "sizeof does not evaluate its operand" $
      compileAndRun "objects/sizeof-unevaluated.c" `shouldReturn` ExitSuccess

  describe "Aggregates" $ do
    it "stores a struct field through a pointer to the struct" $
      compileAndRun "objects/struct-member.c" `shouldReturn` ExitFailure 37
    it "places union members at the same address" $
      compileAndRun "objects/union-layout.c" `shouldReturn` ExitSuccess
    it "struct layout aligns a long member after a char" $
      compileAndRun "objects/struct-padding.c" `shouldReturn` ExitSuccess
    it "struct assignment copies values independently of the source" $
      compileAndRun "objects/struct-copy.c" `shouldReturn` ExitSuccess
    it "static aggregate initialization fills omitted members" $
      compileAndRun "objects/static-struct.c" `shouldReturn` ExitSuccess
    it "resolves a shadowed struct tag within its block" $
      compileAndRun "objects/tag-shadowing.c" `shouldReturn` ExitSuccess
    it "allows an incomplete struct behind a pointer" $
      compileAndRun "objects/forward-struct.c" `shouldReturn` ExitSuccess

  diagnostics

  describe "Compiler driver" $ do
    it "puts a single executable beside its source by default" $
      compileWithDefaultOutput ["integer-return.c"] `shouldReturn` ExitFailure 73

    it "links separate C files, resolves externs and preserves internal linkage" $
      compileWithDefaultOutput ["driver/link-main.c", "driver/link-worker.c"]
        `shouldReturn` ExitFailure 38

    it "accepts preprocessed, assembly and object inputs from separate invocations" $
      compileStages "driver/preprocessor.c" `shouldReturn` ExitFailure 46

    it "links an explicitly requested library" $
      compileWithLibraries ["m"] "driver/math-library.c" `shouldReturn` ExitSuccess

  describe "System V ABI interoperability" $ do
    it "passes and returns mixed integer and floating struct fields to a system caller" $
      compileMixed "abi/aggregate-worker.c" "abi/aggregate-main.c"
        `shouldReturn` ExitSuccess

    it "calls a system function that passes and returns a large struct in memory" $
      compileMixed "abi/large-main.c" "abi/large-worker.c"
        `shouldReturn` ExitSuccess

    checkMixedAbi "spills a mixed struct while keeping the next double in a register"
      "abi/spilled-aggregate-main.c" "abi/spilled-aggregate-worker.c"

    checkMixedAbi "passes and returns a three-byte struct"
      "abi/byte-aggregate-main.c" "abi/byte-aggregate-worker.c"

    checkMixedAbi "keeps spilled integer and floating arguments in stack order"
      "abi/mixed-stack-main.c" "abi/mixed-stack-worker.c"

checkMixedAbi :: String -> FilePath -> FilePath -> Spec
checkMixedAbi description caller callee =
  describe description $ do
    it "with a SmallCC caller" $
      compileMixed caller callee `shouldReturn` ExitSuccess
    it "with a system compiler caller" $
      compileMixed callee caller `shouldReturn` ExitSuccess

diagnostics :: Spec
diagnostics = do
  describe "Lexical diagnostics" $ do
    it "rejects a period after a floating exponent" $
      assertRejected "diagnostics/floating-boundary.c"
        ["Unknown token", "2.25e3"]
    it "rejects a repeated integer suffix" $
      assertRejected "diagnostics/repeated-suffix.c"
        ["Unknown token", "28uU"]
    it "rejects an unsupported string escape" $
      assertRejected "diagnostics/bad-escape.c"
        ["Malformed token"]

  describe "Syntax diagnostics" $ do
    it "rejects a conditional without its colon" $
      assertRejected "diagnostics/conditional-colon.c"
        ["Expected", "':'"]
    it "rejects a subscript without its closing bracket" $
      assertRejected "diagnostics/unclosed-subscript.c"
        ["Expected", "']'"]
    it "rejects a trailing comma in a parameter list" $
      assertRejected "diagnostics/parameter-trailing-comma.c"
        ["Expected"]
    it "requires parentheses around a cast used as a sizeof operand" $
      assertRejected "diagnostics/sizeof-cast.c"
        ["Expected"]
    it "points at the token following a missing semicolon" $
      assertRejected "diagnostics/missing-semicolon.c"
        ["missing-semicolon.c:3:1", "Expected"]
    it "rejects a cast with an empty abstract declarator" $
      assertRejected "diagnostics/empty-abstract-declarator.c"
        ["inside parentheses"]
    it "rejects a function-typed parameter" $
      assertRejected "diagnostics/function-parameter.c"
        ["Invalid declarator"]
    it "rejects a signed floating type specifier" $
      assertRejected "diagnostics/signed-double.c"
        ["Invalid type specifier"]
    it "rejects an integer literal outside the supported range" $
      assertRejected "diagnostics/integer-range.c"
        ["Integer constant is out of range"]
    it "rejects a function returning an array" $
      assertRejected "diagnostics/array-result.c"
        ["Invalid declarator"]

  describe "Semantic diagnostics" $ do
    it "rejects two defaults in one switch" $
      assertRejected "diagnostics/duplicate-default.c"
        ["Duplicate default label"]
    it "rejects a variable as a case label" $
      assertRejected "diagnostics/nonconstant-case.c"
        ["not a constant expression"]
    it "rejects movement through a pointer to an incomplete struct" $
      assertRejected "diagnostics/incomplete-pointer-arithmetic.c"
        ["Incompatible types"]
    it "rejects a string whose characters exceed the array bound" $
      assertRejected "diagnostics/oversized-string.c"
        ["Incompatible types"]
    it "rejects duplicate names in a struct" $
      assertRejected "diagnostics/duplicate-member.c"
        ["duplicate-member.c:3:5", "Incompatible types"]
    it "reports the location of an undeclared name" $
      assertRejected "diagnostics/undefined-name.c"
        ["undefined-name.c:2:12", "Undefined identifier 'unseen'"]
    it "rejects duplicate names in one block" $
      assertRejected "diagnostics/duplicate-local.c"
        ["Duplicate declaration"]
    it "rejects an assignment to an expression" $
      assertRejected "diagnostics/invalid-assignment.c"
        ["not assignable"]
    it "rejects incompatible function redeclarations" $
      assertRejected "diagnostics/incompatible-functions.c"
        ["Incompatible types"]
    it "rejects a call with too few arguments" $
      assertRejected "diagnostics/missing-argument.c"
        ["Incompatible types"]
    it "rejects a jump to an undeclared label" $
      assertRejected "diagnostics/missing-label.c"
        ["Undefined label"]
    it "rejects repeated labels" $
      assertRejected "diagnostics/duplicate-label.c"
        ["Duplicate label"]
    it "rejects break outside a loop or switch" $
      assertRejected "diagnostics/stray-break.c"
        ["break statement is outside"]
    it "rejects continue inside a switch with no loop" $
      assertRejected "diagnostics/stray-continue.c"
        ["continue statement is outside"]
    it "rejects cases that become equal after conversion" $
      assertRejected "diagnostics/duplicate-case.c"
        ["Duplicate case value"]
    it "rejects a nonconstant static initializer" $
      assertRejected "diagnostics/nonconstant-static.c"
        ["not a constant expression"]
    it "rejects assigning an array as a whole" $
      assertRejected "diagnostics/array-assignment.c"
        ["not assignable"]
    it "rejects too many array initializer elements" $
      assertRejected "diagnostics/excess-initializers.c"
        ["Incompatible types"]
    it "rejects incompatible object pointer assignments" $
      assertRejected "diagnostics/incompatible-pointers.c"
        ["Incompatible types"]
    it "rejects pointers to arrays with different bounds" $
      assertRejected "diagnostics/incompatible-array-bounds.c"
        ["Incompatible types"]
    it "rejects a static declaration following one with external linkage" $
      assertRejected "diagnostics/conflicting-linkage.c"
        ["Incompatible types"]
    it "rejects multiplying a pointer by a number" $
      assertRejected "diagnostics/pointer-multiply.c"
        ["Incompatible types"]
    it "rejects arithmetic through void pointers" $
      assertRejected "diagnostics/void-arithmetic.c"
        ["Incompatible types"]
    it "rejects taking sizeof void" $
      assertRejected "diagnostics/sizeof-void.c"
        ["Incompatible types"]
    it "rejects returning a value from a void function" $
      assertRejected "diagnostics/return-from-void.c"
        ["Incompatible types"]
    it "rejects a member access through an incomplete struct" $
      assertRejected "diagnostics/incomplete-member.c"
        ["Incompatible types"]
    it "rejects a struct containing itself by value" $
      assertRejected "diagnostics/recursive-layout.c"
        ["Incompatible types"]
    it "rejects different aggregate types in assignment" $
      assertRejected "diagnostics/incompatible-aggregates.c"
        ["Incompatible types"]
