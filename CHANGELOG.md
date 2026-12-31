# Changelog

## [0.2.0](https://github.com/34dipity/infector/compare/v0.1.0...v0.2.0) (2026-12-31)


### ⚠ BREAKING CHANGES

* expose the campaign library through the module Infector ([#52](https://github.com/34dipity/infector/issues/52))

### Features

* check the exact mutation score with --min-score ([#41](https://github.com/34dipity/infector/issues/41)) ([6dc03bc](https://github.com/34dipity/infector/commit/6dc03bca4bcbd811e37ebf394aa003dc56290e2f))
* expose the campaign library through the module Infector ([#52](https://github.com/34dipity/infector/issues/52)) ([e1a53d5](https://github.com/34dipity/infector/commit/e1a53d50df89e6d35391ecd1864c91cb87fe8e85))
* honor mutation ignore directives in Haskell comments ([#40](https://github.com/34dipity/infector/issues/40)) ([6ff10af](https://github.com/34dipity/infector/commit/6ff10af29a52bc1cdb816b622ef86d21f3c7416b))
* **infector:** cap output and configure run deadlines ([#92](https://github.com/34dipity/infector/issues/92)) ([3a2583f](https://github.com/34dipity/infector/commit/3a2583f1cb1190e129e611d3efecd5c755de68d4))
* **infector:** let a user diagnose the failures of a first campaign ([#65](https://github.com/34dipity/infector/issues/65)) ([09d6d98](https://github.com/34dipity/infector/commit/09d6d98d4e90d599673a4dbda48575f1ba92dee7))
* **infector:** select test suites by name and replay the selection ([#95](https://github.com/34dipity/infector/issues/95)) ([13d6eeb](https://github.com/34dipity/infector/commit/13d6eeb51118409f4228102f43108f736a411c64))
* **infector:** warn when a baseline exceeds the output cap ([#94](https://github.com/34dipity/infector/issues/94)) ([f980406](https://github.com/34dipity/infector/commit/f98040691f5656189e12022f1d31fb3b85ec7a00))
* **plugin:** build the bundled plugin with GHC 9.12 ([#31](https://github.com/34dipity/infector/issues/31)) ([4c9e038](https://github.com/34dipity/infector/commit/4c9e0385665716e5600b91164af3d9f9a6a357b2))
* report each mutant decision during a campaign ([#35](https://github.com/34dipity/infector/issues/35)) ([e3a8d3b](https://github.com/34dipity/infector/commit/e3a8d3b4928ca657a77ef19cda5a2019c996af93))
* report pending mutants and stop child processes on interruption ([#37](https://github.com/34dipity/infector/issues/37)) ([61d0e91](https://github.com/34dipity/infector/commit/61d0e91f36bf24db411ce9b163df9cb4fac1ce97))
* resume interrupted campaigns from a run journal ([#36](https://github.com/34dipity/infector/issues/36)) ([3bd506d](https://github.com/34dipity/infector/commit/3bd506d2d26d11555bea65accd1e963bed34fe95))
* run campaigns with GHC 9.12 and both cabal-install series ([#32](https://github.com/34dipity/infector/issues/32)) ([cf1a246](https://github.com/34dipity/infector/commit/cf1a2463e092a6b779a3897fe50b1bc820699941))
* run independent mutants in parallel with --jobs ([#39](https://github.com/34dipity/infector/issues/39)) ([f278954](https://github.com/34dipity/infector/commit/f278954d7ac41eff1a50d7d0f9f1ddefa2d47eef))
* run mutation campaigns with GHC 9.10 ([#33](https://github.com/34dipity/infector/issues/33)) ([9488822](https://github.com/34dipity/infector/commit/9488822b82bc4b539fedc8ae406198c2e3e4406e))


### Bug Fixes

* identify unsupported toolchains in the plugin diagnostic ([#28](https://github.com/34dipity/infector/issues/28)) ([f4e3774](https://github.com/34dipity/infector/commit/f4e37748ab19390d17a3f1348f7dd482687f4ebf))
* name the repository by its reported address ([#68](https://github.com/34dipity/infector/issues/68)) ([88fa8d1](https://github.com/34dipity/infector/commit/88fa8d1f9b080b61ad8fca1cf31b4755fdca2c6c))
* **plugin:** distinguish a failed last guard from a false result ([#86](https://github.com/34dipity/infector/issues/86)) ([261243c](https://github.com/34dipity/infector/commit/261243cddadf7355da1c4a86022d752ebf55f4f4))
* **plugin:** keep manifest records exact and cover proof notations ([#74](https://github.com/34dipity/infector/issues/74)) ([0930b7c](https://github.com/34dipity/infector/commit/0930b7c3db3ea6f9766fb511a0ebf16f00d2d7f9))
* **plugin:** let GHC remove temporary source copies ([#89](https://github.com/34dipity/infector/issues/89)) ([2700057](https://github.com/34dipity/infector/commit/2700057e5ae995ab5feb8636dc3bb9dc0b76e6ea))
* read file dependencies from binary GHC interfaces ([#29](https://github.com/34dipity/infector/issues/29)) ([44f362b](https://github.com/34dipity/infector/commit/44f362bee0d5ef787caeea16623c699b741d5dc4))
* report what the plugin skips and rejects ([#55](https://github.com/34dipity/infector/issues/55)) ([c9cd4f6](https://github.com/34dipity/infector/commit/c9cd4f6bc9db2395941d90b3020196fd61941ecb))
* stop command groups when SIGKILL ends infector ([#38](https://github.com/34dipity/infector/issues/38)) ([53404e3](https://github.com/34dipity/infector/commit/53404e3780ba4e47259f1b0baef33a6f9fb98ae7))
* use the same test wrapper for Cabal build and test ([#34](https://github.com/34dipity/infector/issues/34)) ([3d2f1fb](https://github.com/34dipity/infector/commit/3d2f1fb60f50f97759241a09e6167948fd110f99))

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
