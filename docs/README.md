# TUPÃ documentation

Each kind of information has one home. If you are about to write something
down, this table says where it goes; the other documents link to it instead
of repeating it.

| Kind of information | Document |
| --- | --- |
| **The model** (physics, equations, conventions, validation anchors) | [theory.md](theory.md) — index of the chapters in [theory/](theory/), with a [reader's guide](theory/guide.md) and a [worked example](theory/worked-example.md). Normative |
| **State and plan** (what exists now, what is open, in what order) | [ROADMAP.md](ROADMAP.md) |
| **History and lessons** (what was done, when, with what evidence; lessons `L-nn`; decision register) | [engineering_log.md](engineering_log.md) — the only place for dates |
| **Decisions** (why it was decided that way) | [adr/](adr/), index below |
| **Measured comparisons** (against papers, other codes, closed forms) | [validation/](validation/README.md); status and policy in [BENCHMARKS.md](BENCHMARKS.md) |
| **What changes for users** between releases | [../CHANGELOG.md](../CHANGELOG.md) |
| **Software structure** (components, flows, data, extension points, debts) | [ARCHITECTURE.md](ARCHITECTURE.md); class diagram in [object-model.plantuml](object-model.plantuml); the Fortran run sequence in [fortran_workflow.md](fortran_workflow.md) |
| **Rules** (coding, documentation, testing) | [CONVENTIONS.md](CONVENTIONS.md) |
| **Build, dependencies, release, licensing** | [DISTRIBUTION.md](DISTRIBUTION.md) |
| **Terms and symbols** (and the code identifier of each symbol) | [GLOSSARY.md](GLOSSARY.md) |
| **Bibliography** | [references.md](references.md), numbered as cited in the theory |
| **Input format and cases** (the public contract) | [../common/README.md](../common/README.md) |
| **Per-implementation build, test and conformance status** | [../fortran/README.md](../fortran/README.md), [../rust/README.md](../rust/README.md), [../julia/README.md](../julia/README.md), [../gui/README.md](../gui/README.md) |
| **Impulse-laboratory application** | [marx_generator.md](marx_generator.md), [marx_generator_requirements.md](marx_generator_requirements.md) |
| **GUI design proposal** | [GUI_SDD.md](GUI_SDD.md) (not an ADR; phases G0/G1 implemented in `gui/`) |

Reading order for newcomers: root [README](../README.md) → the theory's
[reader's guide](theory/guide.md) and [worked example](theory/worked-example.md)
→ [GLOSSARY](GLOSSARY.md) → [ARCHITECTURE](ARCHITECTURE.md). Contributors add
[CONVENTIONS](CONVENTIONS.md), the [ROADMAP](ROADMAP.md) and the lessons of
the [engineering log](engineering_log.md).

## ADR index

| # | Title | Status |
| --- | --- | --- |
| [0001](adr/0001-modern-fortran-reference-implementation.md) | Modern Fortran as the reference implementation | Accepted |
| [0002](adr/0002-language-agnostic-object-model.md) | One language-agnostic object model, shared test cases | Accepted |
| [0003](adr/0003-augmented-zeq-system.md) | Solve the full augmented Z_eq system with ZGESV | Accepted |
| [0004](adr/0004-geometry-factor-separation.md) | Frequency-independent geometry factors, mean-distance propagation | Accepted |
| [0005](adr/0005-two-media-image-method.md) | Two half-space media via ideal images; no cross-media coupling | Accepted |
| [0006](adr/0006-json-io.md) | JSON study format with a hand-rolled minimal parser | Accepted |
| [0007](adr/0007-soil-dispersion-model.md) | Soil dispersion models: tPortelaSoil first (Lima–Portela form, ω₀ = 2π·1 MHz) | Accepted |
| [0008](adr/0008-sign-conventions-and-validation.md) | Single sign-convention set, enforced by validation tests | Accepted |
| [0009](adr/0009-impedance-fill-interface.md) | Impedance-fill routines consume raw geometry factors | Accepted |
| [0010](adr/0010-sources-as-current-injections.md) | Excitation sources as nodal current injections | Accepted |
| [0011](adr/0011-gui-module-technology-and-scope.md) | GUI module: Python/PySide6/Qt3D, view-only v1 | Accepted |
| [0012](adr/0012-results-json-schema.md) | Results JSON schema v0 (harmonic sweep) | Accepted |
| [0013](adr/0013-input-schema-sources-frequencies-outputs.md) | Input schema: `sources`/`frequencies`/`outputs` blocks | Accepted |
| [0014](adr/0014-fft-implementation.md) | In-repo double-precision radix-2 FFT | Accepted |
| [0015](adr/0015-time-domain-signal-schema.md) | Input schema: `signal`; transient results schema v0 (amended: Heidler `terms`; Phase 9: `sources`, `window`, `transferFunction`, `transform`/`nltDamping`, `sine`, transient fixtures) | Accepted |
| [0016](adr/0016-voltage-sources-by-superposition.md) | Voltage sources by unit-injection superposition; `voltage` in sources | Accepted |
| [0017](adr/0017-legacy-reinspection-findings.md) | Legacy re-inspection findings | Recorded |
| [0018](adr/0018-author-interview-decisions-2026-07.md) | Author-interview decisions | Accepted |
| [0019](adr/0019-air-medium-hardcoded-vacuum.md) | Air medium hardcoded as vacuum (no JSON `air` block) | Accepted |
| [0020](adr/0020-grid-mesh-element.md) | Grid/mesh element (`"type": "mesh"`) and FIFO element order | Accepted |
| [0021](adr/0021-transient-antialias-filter.md) | Optional anti-aliasing filter for transient synthesis | Accepted |
| [0022](adr/0022-rust-implementation.md) | Rust implementation (`rust/`): design decisions and conformance status | Accepted |
| [0023](adr/0023-legacy-case-import.md) | Legacy case import: `catenary` element, `portela` waveform, legacy `common/` cases | Accepted |
| [0024](adr/0024-phase10-numerics.md) | Phase 10 numerics: single-integral kernel, Γ(ω) images, segment-length target, threaded sweep (`numerics` block) | Accepted |
| [0025](adr/0025-lightning-channel-and-two-node-sources.md) | Lightning channel element (`"type": "channel"`), two-node sources (`returnNode`, transient `quantity`) and speed calibration | Accepted |
| [0026](adr/0026-independent-transient-signals.md) | Independent transient signals (`signal.signals`): one transfer function, one response set per signal; multi-terminal solve | Accepted |
| [0027](adr/0027-observation-potentials-and-safety-outputs.md) | Grounding-safety outputs: the `observation` block (points, surface grid, touch, step) and `<case>_potentials.*` results | Accepted |
| [0028](adr/0028-induced-voltages-and-lumped-branch.md) | Lightning-induced voltages: the lumped `branch` element and the Nucci anchor | Accepted |
| [0029](adr/0029-cross-medium-coupling.md) | Air–soil cross-medium coupling by a transmitted-field term (opt-in) | Accepted |
| [0030](adr/0030-cross-section-internal-impedance.md) | Cross-section internal-impedance entries (`crossSections`, equivalent radius) | Accepted |
| [0031](adr/0031-remove-slatec-native-bessel.md) | Remove SLATEC: native I₀/I₁ ratio for the internal impedance | Accepted |
| [0032](adr/0032-excitation-rise-time.md) | Optional excitation rise time (`signal.riseTime`) against the NLT record-end artefact | Accepted |
| [0033](adr/0033-nlt-record-end-in-fixture-comparison.md) | The last 10 % of an NLT record is left out of the fixture comparison | Accepted |

FORD API documentation is generated from the Fortran sources
(`fortran/Tupa.md`).
