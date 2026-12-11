# Changelog

## 0.1.0 (2026-12-11)


### Features

* **campaign:** measure one representative of proven duplicates ([2ff425e](https://github.com/P4suta/infector/commit/2ff425e5d27cf75d9bc650fd4007184abfef090a))
* **plugin:** certify typed guards and paired switch activations ([e80dc62](https://github.com/P4suta/infector/commit/e80dc6250d6472789f63ff26c988f3978f7a052d))
* **plugin:** support the GHC 9.14.2 toolchain ([7e4a09d](https://github.com/P4suta/infector/commit/7e4a09d7bc4cd7bcf58f5c1ef2283c2e05d45d0d))
* **proof:** verify equivalence along reachable decision paths ([1284194](https://github.com/P4suta/infector/commit/1284194b57635da5bc25b80142e1a1247a54ea63))
* **proof:** verify guarded paths and duplicate representatives ([7f8f2d4](https://github.com/P4suta/infector/commit/7f8f2d4de2189ee791f07339eb771d703a49fb6b))


### Bug Fixes

* **docs:** reuse the packaged renderer across build directories ([99764e6](https://github.com/P4suta/infector/commit/99764e6376003ed404451f6d25a770442b9c05d1))
* **plugin:** exclude caller-supplied scalar dictionaries from proofs ([b142180](https://github.com/P4suta/infector/commit/b142180e772f50fd76cdfe0225a061a026be8a9a))
* **plugin:** resolve the library for the selected compiler ([1fea5dc](https://github.com/P4suta/infector/commit/1fea5dcc46f539e3ad6c123eba4bda96872998f8))


### Performance Improvements

* **campaign:** reuse verified compiler interface headers ([77aa518](https://github.com/P4suta/infector/commit/77aa5187ed11d429d644c20f8fd66db2fdbf0e65))
* **plugin:** select signed offsets for machine arithmetic ([016a837](https://github.com/P4suta/infector/commit/016a837cdd54d1528b7c3aada9d9755bf4b1b9f1))
* **proof:** compare Boolean expressions along reachable paths ([a9fe021](https://github.com/P4suta/infector/commit/a9fe0213520c5c411d846a01639da691894b81f2))
* **proof:** compare opaque branches by their destinations ([a8b4439](https://github.com/P4suta/infector/commit/a8b4439f7022440ee9ebd7dc745fbe829b84adca))
* **proof:** normalize guarded comparisons before enumeration ([b5cfbcc](https://github.com/P4suta/infector/commit/b5cfbcc5ffb7c600f01abded697fbfe4cef2776e))
* **proof:** prune infeasible comparison outcomes in guards ([b4f8250](https://github.com/P4suta/infector/commit/b4f8250aeab350451d549e6bf261b93a89e5ac6c))
