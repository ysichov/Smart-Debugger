# Static value-origin regression tests

The ABAP Unit tests live in `src/zcl_smd_value_origin.clas.testclasses.abap`.
They can run with ABAP Unit on SAP, or locally with:

```text
node tests/run-origin-tests.cjs <node_modules-directory> <open-abap-core-directory>
```

The recording plan (`ZCL_SMD_RECORD_PLAN`) and the stack levels across an RFC (`ZCL_SMD_RFC_STACK`) have their own runner with the same arguments:
`node tests/run-plan-tests.cjs <node_modules-directory> <open-abap-core-directory>`.

The Node modules directory must contain `@abaplint/transpiler-cli` and
`@abaplint/runtime`. The other directory is a checkout of `open-abap-core`.
No VERTEX application or VERTEX tests are used.

The local runner builds in a temporary directory. It executes the production
static traversal, parameter binding, formula rendering and folding, with fixture
tokens, call targets and signatures. SAP source loading and recorded-history
access are replaced at the boundary; the global-signature test executes the
production RTTI lookup against the local ABAP runtime. This does not replace
activation and an integration check in SAP GUI.

Coverage: returned structure components, old CHANGING values, nested input
bindings, call-depth limits, arithmetic around calls, global method signatures,
and conditional implementation alternatives.
