# Tutorials

These tutorials build and run computerized adaptive tests (CATs) with
`mirtCAT`, step by step. Each one ships with the package as a vignette,
simulates its own item bank with
[`generate.mirt_object()`](https://philchalmers.github.io/mirtCAT/reference/generate.mirt_object.md),
and runs on its own once `mirtCAT` is installed; the code can be copied
from each page into an R session, or the tutorials can be listed from R
with `vignette(package = 'mirtCAT')`.

| Tutorial | What it covers |
|----|----|
| [1. Getting started with mirtCAT](https://philchalmers.github.io/mirtCAT/articles/getting-started.md) | The three ingredients (`mo`, `df` and `design`); non-adaptive questionnaires, fixed-order tests and adaptive tests in the interface; running a CAT off-line; inspecting the results |
| [2. Item selection and ability estimation](https://philchalmers.github.io/mirtCAT/articles/selection-estimation.md) | Item selection criteria; ability estimation methods; choosing the first item(s); stepping through a CAT by hand; polytomous items |
| [3. Stopping rules and classification](https://philchalmers.github.io/mirtCAT/articles/stopping-rules.md) | How the built-in rules combine; stopping on precision and test length; classification tests; custom stopping rules; item groups and stopping |
| [4. Monte Carlo simulations](https://philchalmers.github.io/mirtCAT/articles/simulations.md) | The basic simulation recipe; summarising the results; item exposure; comparing designs; per-simulee inputs; parallel processing for larger studies |
| [5. Content balancing, exposure control, and constraints](https://philchalmers.github.io/mirtCAT/articles/constraints-exposure.md) | Content balancing; item exposure control; heuristic constraints and testlets; optimal test assembly and shadow testing |
| [6. Customizing the CAT algorithm](https://philchalmers.github.io/mirtCAT/articles/custom-algorithms.md) | Accessing the internal objects; custom item selection; custom ability estimation |
| [7. Multidimensional CATs](https://philchalmers.github.io/mirtCAT/articles/multidimensional.md) | A two-dimensional item bank; selection criteria for MCATs; weighting the dimensions; multi-unidimensional (blocked) MCATs; inspecting multidimensional criteria |
| [8. Customizing the graphical user interface](https://philchalmers.github.io/mirtCAT/articles/gui-customization.md) | Item formats through `df`; the surrounding pages and text with `shinyGUI`; look and feel; Designing Original Graphical Stimuli (DOGS); a completely custom layout; hosting the interface |
| [9. Shadow testing](https://philchalmers.github.io/mirtCAT/articles/shadow-testing.md) | How a shadow test is assembled and updated; content, enemy item and testlet constraints; custom constraints; limiting item exposure; running it in the interface |

Older examples, workshop materials and instructions for hosting
`mirtCAT` applications are listed on the [mirtCAT
wiki](https://github.com/philchalmers/mirtCAT/wiki).
