---
name: test-check-el
description: Write property-based (generative) tests for Emacs Lisp with test-check.el, which has the names and behavior of Clojure's test.check - generators, prop/for-all, shrinking, and tc/checking inside ERT tests and buttercup specs. Use when writing or changing Elisp whose behavior follows a rule worth checking on many inputs (parsers, formatters, encoders, buffer commands, refactors, bug fixes), when a project already uses test-check, or when asked for property-based or generative tests in Elisp.
license: GPL-3.0-or-later
---

# Property tests for Emacs Lisp with test-check

test-check has the names and behavior of Clojure's test.check 1.1.3, so test.check code reads the same through shorthands. This file covers what differs in Elisp and how to run properties in ERT and buttercup. For data specs and function contracts, use the spec-el skill from <https://github.com/agzam/spec.el>.

## Pick the property

| The code | The property |
| --- | --- |
| parses, formats, encodes or serializes | round trip: decoding what was encoded gives back the input |
| is a buffer command | run it in a temporary buffer on generated text, then check a rule that must hold after it |
| is a refactor | the old and new versions agree; keep the old one in the test file |
| fixes a bug | a property that fails before the fix; after the fix, also add the smallest failing input as an example test |
| does what an Emacs built-in does | it agrees with the built-in on generated input |
| must not fail on valid input | it returns without signaling |

Never compute the expected value the way the code does. Such a property passes whatever the code does. Check a rule, a round trip, or agreement with an independent reference.

In a round trip, compare the decoded value with the input. A fixed point, where encoding the decoded text gives the same text again, passes for two inputs that encode alike, such as an empty code block and one that holds a blank line.

After the properties pass, el-mutante.el (<https://github.com/agzam/el-mutante.el>) grades them: each mutant that survives is a change to the code that no property fails on, so strengthen the property or add a case.

## Set up

Install test-check for tests only, next to the other test dependencies, in the Makefile or the CI step:

```elisp
(package-vc-install "https://github.com/agzam/test-check.el")
```

`package-vc-install` records the clone in `projects.eld` in `user-emacs-directory`. In a batch Emacs started with `--init-directory DIR`, create DIR first. Otherwise the install fails after the clone, and `package-initialize` ignores the half-installed package:

```make
$(SANDBOX):
	mkdir -p $(SANDBOX)

$(ELPA_DIR): | $(SANDBOX)
	$(EMACS_BATCH) --eval "(package-vc-install \"https://github.com/agzam/test-check.el\")"
```

In the test file, require it and put the shorthands at the end:

```elisp
(require 'test-check)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
```

Emacs applies the shorthands when it loads the file. Without them, write the full names: `test-check-gen-nat`, `test-check-checking`.

## Run a property in a test

`tc/checking` works in ERT and in buttercup. The body asserts with `should` or `expect`, and its value is ignored:

```elisp
;; ERT
(ert-deftest my-codec-round-trips ()
  (tc/checking "round trip" 100 [s gen/string]
    (should (equal s (my-decode (my-encode s))))))

;; buttercup
(describe "my-codec"
  (it "round-trips any string"
    (tc/checking "round trip" 100 [s gen/string]
      (expect (my-decode (my-encode s)) :to-equal s))))
```

- Put the property in a file that the project's test target already loads, and run that target, such as `make test`. The target knows the load path and any setup the code needs, such as tree-sitter grammars; a hand-written `emacs --batch` line does not.
- The second argument is the trial count, or an unquoted plist such as `(:num-tests 200 :seed 42 :max-size 50)`.
- Bindings pair names with generators: `[s gen/string n gen/nat]`. A later generator does not see earlier values; use `gen/let` or `gen/bind` for that. A vector destructures: `[[a b] (gen/tuple gen/nat gen/nat)]`.
- Do not wrap `tc/checking` in `should`. On Emacs 29, ERT fails the test at the first failed assertion raised inside a `should`'s arguments, so nothing gets shrunk.
- `tc/defspec` defines a standalone ERT test from a `prop/for-all` property; there the body returns non-nil to pass.
- At a REPL, `(tc/quick-check 100 (prop/for-all [x gen/nat] (< x 50)) :seed 42)` returns the result as a plist, with the shrunk failure under `:shrunk`.

## Read a failure

In ERT:

```text
(ert-test-failed
 (:checking "count lines" :smallest [""] :seed 1796514270311 :form (= 1 0)))
```

In buttercup:

```text
FAILED: base64 round trip failed after 3 tests, seed 1796514268389
smallest: ["\u0080"]
Multibyte character in data for base64 encoding
```

- `:smallest` holds one value per binding, shrunk as far as it still fails.
- `:form` is the failed `should` with its arguments evaluated. `:result` is the error when the code signaled one.
- In a batch Emacs, buttercup prints a long backtrace after each failure, the whole suite included. Search the output for the report: `make test 2>&1 | grep -a -A2 '^smallest:'`.

When a property fails:

1. Replay it with the seed from the report: `(:num-tests 100 :seed 1796514270311)`.
2. Fix the code and keep the property.
3. Add the smallest input as an example test next to the property.
4. Run both.

## Generators

- Numbers: `gen/nat`, `gen/small-integer`, `gen/large-integer`, `(gen/choose LO HI)`, `gen/double`.
- Text: `gen/char` and `gen/string` (characters 0-255), `gen/string-ascii` (32-126, so no newlines or tabs), `gen/string-alphanumeric`.
- Other values: `gen/boolean`, `gen/keyword`, `gen/symbol`, `gen/uuid`, `(gen/elements '(a b c))`, `(gen/return x)`, `gen/any`.
- Collections: `(gen/list G)`, `(gen/vector G)`, `(gen/vector G MIN MAX)`, `(gen/tuple G1 G2)`, `(gen/hash-map :k G ...)`, `(gen/map KG VG)`, `(gen/set G)`, `(gen/not-empty G)`.
- Combinators: `(gen/fmap F G)`, `(gen/bind G (lambda (x) G2))`, `(gen/let [x G y (gen/choose 0 x)] BODY)`, `(gen/one-of [G1 G2])`, `(gen/frequency [[9 G1] [1 G2]])`, `(gen/such-that PRED G)`, `(gen/sized (lambda (size) G))`, `(gen/recursive-gen (lambda (inner) (gen/list inner)) gen/nat)`.
- To see values: `(gen/sample G)`, `(gen/generate G SIZE SEED)`.

Build generators from the pieces that matter to the code. Concatenate them inside lines too: a list of whole lines never puts a delimiter in the middle of one. Values built with `gen/fmap`, `gen/bind` and `gen/let` shrink with no extra code:

```elisp
(defconst my-text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements '("a" "b c" " " "\t" "\n")))))
```

Construct valid values instead of filtering them. `gen/such-that` gives up after 10 rejected values in a row, with "Couldn't satisfy such-that predicate after 10 tries."

## Elisp is not Clojure

- `gen/vector` returns a vector, and `(apply #'concat v)` needs a list: use `gen/list`, or `(append v nil)`.
- `gen/hash-map` returns a plist, `gen/map` a hash table with an `equal` test, `gen/set` a list without duplicates.
- Characters are integers. `gen/string` includes characters 128-255, which are multibyte in Emacs. Many Elisp bugs live there; `base64-encode-string`, for one, rejects them.
- An Elisp vector literal is a constant: `(gen/elements [x y])` picks the symbols `x` and `y`. `gen/one-of` and `gen/frequency` evaluate the elements of a vector literal, as in Clojure.
- Options maps are plists: `'(:min 0 :max 10)`.
- In a fresh Emacs, `(require 'test-check)` before calling `gen/` functions.
- Name an unused binding `_x`, or the byte compiler warns.
- A seed reproduces a test-check run, not a test.check run.
