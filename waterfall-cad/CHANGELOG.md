# Changelog for `waterfall-cad`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

## 0.9.0.0

### Added 

- Added conversions between `Waterfall.Colour.Colour` and the `Colour` type from [the colour package](https://hackage.haskell.org/package/colour) (`toDataColour` and `fromDataColour`)
- Added `mixPaints` and `mixPaintsWithColours` to `Waterfall.Paint` and `mixColours` to `Waterfall.Colour`
- Added `sRGBComponents` to `Waterfall.Colour`
- Added `Waterfall.Solid.looseParts` and `Waterfall.TwoD.Shape.looseShapes`
- Added `Waterfall.TwoD.Shape.section` and `Waterfall.TwoD.Shape.silhouette`
- Added `Waterfall.TwoD.Shape.area` and `Waterfall.TwoD.Shape.centroid`
- `.stp` is now a supported extension for STEP files in `Waterfall.IO.readSolid` and `Waterfall.IO.writeSolid`
- Added `offsetShape` and `tryOffsetShape` in `Waterfall.TwoD.Offset`
- Added `revolutionByAngle` and `tryRevolutionByAngle` to `Waterfall.Revolution`
- Added `Waterfall.TwoD.BoundingBox.AxisAligned` and `Waterfall.TwoD.BoundingBox.Oriented`

### Fixed

- Boolean operations on `Shape` now correctly merge neighbouring faces (Github issue #52)
- Nearly uniform arguments to `scale` and `scale2D` no longer produce invalid geometry (Github issue #55)
- Arguments to `matTransform` and `matTransform2D` which consist of an orthogonal matrix plus a uniform scale no longer produce invalid geometry (Github issue #33)
- `Waterfall.Sweep` now uses `MakePipeShell` rather than `MakePipe` which is more modern, and has fewer bugs, (Github issue #25)
- Colour components are clamped to the range [0..1] on write; out of range components would previously have raised an exception.
- `volume`, `centerOfMass` and `momentOfInertia` now use a different kernel function and should be more accurate
- Diagrams of objects with an outline consisting of a single edge were computed without a fill
- A "Noop Fillet" (with a function that matches no edges) no longer fails
- Fixed an issue where `intersections`/`intersections3D`/`intersections2D` would give the wrong result on lists with more than two items
- Fixed an issue where `unions`/`unions3D` and `mconcat @Solid` would give the wrong result on lists with more than two items which also contain `mempty`
- Fixed an issue where functions on the `Path2D`s returned by `shapePaths` could give incorrect results (for instance, on a mirrored shape)
- Methods in `Waterfall.Fillet` now ignore edges that are degenerate, or have greater than C0 continuity, this should make them less prone to fail
- Improved error handling in `readSTEP` so that this throws where it used to segfault 
- `Sweep` now uses OpenCascade's "Right Corner" transition mode to handle sweeping paths with corners
- `fontFromSystem` now loads the correct FontAspect
- Lowered the threshold used when creating line segments when appending paths, as previously a gap between 1e-6 and 1e-7 could cause this to fail
- Allow a slight tolerance in `Waterfall.TwoD.Path2D.arc` as some exact semicircles were previously incorrectly rejected, arc now accepts negative radii (but ignores the sign)
- Prevent `takePathFraction` from crashing when the output path would have been very small
- Fixed a bug in `repeatLooping` when the path straddled the negative y axis
- `arcVia`, `arcViaTo` and `arcViaRelative` no longer crash when the points are collinear, and the midpoint lies between the two endpoints
- Fixed a bug where a `Diagram` fill could be incorrectly created for a hole if the centroid of the hole's outline overlapped with a solid face, or a small part of the hole's area overlapped with the object
- Fixed a number of issues where passing specific arguments to methods of `Transformable` and `Transformable2D` would result in exceptions or bad geometry
- Offset now supports objects with internal cavities
- Offset now supports objects with faces that are not C1 continuous, by splitting on their discontinuities before processing. Such faces include the faces of a (non-uniformly) scaled cylinder, so offsets can be computed on these when they couldn't previously.
- Fixed an issue where Boolean operations could modify their arguments
- Fixed an issue where glTF node transforms were ignored by `readGLTF`/`readGLB`
- Stopped using mesh data to compute bounding boxes, as this led to a different result for Solids that had/had not been written using a mesh format, breaking referential transparency
- Mesh data is now cleared after writing a mesh format. Prior to this, writing a solid at a high resolution, then at a low one would reuse the high resolution mesh

### Removed
- `Waterfall.Diagram.diagramBoundingBox` (in favour of `Waterfall.TwoD.BoundingBox.AxisAligned.axisAlignedBoundingBox2D`)

### Changed 

- `Waterfall.TwoD.Shape.makeShape` now closes the path if it was open (Github issue #57)
    - This fixes shape construction from SVG files with endpoints that were previously processed as "not quite closed" due to rounding errors.
- The `Show` instance on `Colour` now displays values in terms of `Waterfall.Colour.rgb24` when this is possible.
- Emissive Colour is now converted to linear RGB when written
- In `Waterfall.Revolution`, `revolution` and `tryRevolution` now take a `Shape` rather than a `Path2D`
- `writeGLTF`, `writeGLB` and `writeOBJ` now throw on error
- Changes to `Shape` and `makeShape` may impact the order and direction in which paths are returned by `shapePaths`
- The `Waterfall.Solids` module has moved to `Waterfall.Solid` to match the `Solid` type, `Waterfall.Solids` exists but is marked as deprecated
- Functions in `Waterfall.BoundingBox.*` now accept either a `Solid` or a `Path` via a typeclass, rather than just a `Solid`

## 0.8.0.0

### Added

- Add support for OpenCASCADE-8.x.x
- Added `Waterfall.Colour`
- Added `Waterfall.Paint`
- Added `Waterfall.Solids.paintSolid` and `Waterfall.Solids.colourSolid`
- Added functions to `Waterfall.Fillet`
    - `roundFilletWithPaint`
    - `roundConditionalFilletWithPaint`
    - `roundIndexedConditionalFilletWithPaint`
    - `tryRoundFilletWithPaint`
    - `tryRoundConditionalFilletWithPaint`
    - `tryRoundIndexedConditionalFilletWithPaint`
    - `chamferWithPaint`
    - `conditionalChamferWithPaint`
    - `indexedConditionalChamferWithPaint`
    - `tryChamferWithPaint`
    - `tryConditionalChamferWithPaint`
    - `tryIndexedConditionalChamferWithPaint`
- Added functions to `Waterfall.Offset`
    - `offsetWithPaint`
    - `offsetWithToleranceWithPaint`
    - `tryOffsetWithPaint`
    - `tryOffsetWithToleranceWithPaint`
- Added `Waterfall.Diagram.getDiagramLines` and `Waterfall.Diagram.getDiagramFills`
- Added `Waterfall.Diagram.shapeDiagram`
- Added `Waterfall.Fillet.whenEndpointsNearlyEqual` (replacement for `whenNearlyEqual`)
- Added [`NFData`](https://hackage-content.haskell.org/package/deepseq/docs/Control-DeepSeq.html#t:NFData) instances for the following
  - `Waterfall.Solids.Solid`
  - `Waterfall.Path.Path`
  - `Waterfall.TwoD.Path2D.Path2D`
  - `Waterfall.TwoD.Path2D.Sense`
  - `Waterfall.TwoD.Shape.Shape`
  - `Waterfall.TwoD.Text.Font`
  - `Waterfall.BoundingBox.Oriented.OrientedBoundingBox`
  - `Waterfall.Diagram.Diagram`
  - `Waterfall.Diagram.LineType`
  - `Waterfall.Diagram.Visibility`
  - `Waterfall.Paint.Paint`
  - `Waterfall.Paint.DoubleSidedness`
  - `Waterfall.Colour.Colour`
  - `Waterfall.Error.WaterfallError`
- Added `Generic` instances for the following
  - `Waterfall.Diagram.Diagram`
  - `Waterfall.Colour.Colour`

### Changed

- `writeGLTF`/`writeGLB`/`writeOBJ` produce files with colours and material data
- `writeSTEP` produces files with colours
- Models may render differently based on this new colour and material data, even when they have not had a paint applied
- Functions in `Waterfall.Fillet` that used to take a predicate over endpoints (as a `(V3 Double, V3 Double) -> Maybe Double`) now take a `Path` (in the form `Path -> Maybe Double`)

### Removed
- `Waterfall.Fillet.whenNearlyEqual`

### Fixed 
- Fixed a "use after free" bug, where OpenCascade objects could be destructed while still in use.
  - Specifically, the code that links OpenCascade destructors into the Haskell Garbage Collector no longer allows destructors to be associated to any object: they now must be associated to a `ForeignPtr`. This should eliminate a category of bugs.


## 0.6.3.2

- Fix an issue when the `offset` functions were applied to `Solid`s with multiple separate parts ("Compounds" in OpenCascade terms)

## 0.6.3.1

- Fix potential segfault in `shapePaths`

## 0.6.3.0

- Fixed an issue in `Waterfall.Transforms` where negative coefficients to `scale` would produce a broken `Solid`
- Added optics derived from the `Transformable` typeclass, `_translated`, `_scaled`, `_uScaled`, `_rotated`, `_mirrored` and their 2D equivalents.
- Operations that can fail (`roundFillet`, `chamfer`, `offset`, `loft`, `sweep`, `revolution` and their relatives) now fall back to an empty `Solid` rather than throwing. Added `try*` variants (`tryRoundFillet`, `tryOffset`, `tryLoft`, `trySweep`, `tryRevolution`, etc) that return `Either WaterfallError`, along with a new `Waterfall.Error` module.

## 0.6.2.1

- Fixed an off by one error in `Waterfall.TwoD.repeatLooping` that would produce overlapping wire segments in `repeatLooping`

## 0.6.2.0

- Added `Waterfall.Path.Common.pathLength`, `Waterfall.Path.pathLength3D` and `Waterfall.TwoD.Path2D.pathLength2D`
- Added `Waterfall.Path.Common.takePathFraction`, `Waterfall.Path.takePathFraction3D` and `Waterfall.TwoD.Path2D.takePathFraction2D`

## 0.6.1.0

### Added 

- Added `Waterfall.Solids.torus`
- Added Platonic Solids:
    - `Waterfall.Solids.tetrahedron`
    - `Waterfall.Solids.octahedron`
    - `Waterfall.Solids.icosahedron`
    - `Waterfall.Solids.dodecahedron`

## 0.6.0.1

### Added

- Added `whenNearlyEqual` to `Waterfall.Fillet` to make writing conditional Fillets easier

### Fixed

- Workaround for an issue where calling `scale` with a uniform scale vector produced invalid geometry

## 0.6.0.0

### Added

- Added `Boolean` typeclass providing boolean operations on both 2D and 3D objects
  - `union`, `intersection`, `difference`, `unions`, `intersections` and operators `(~/\~)`, `(~\/~)`, `(~-~)` are now polymorphic
- Added 2D boolean operations: `union2D`, `difference2D`, `intersection2D`, `unions2D`, `intersections2D`
- Added `emptyShape` for 2D shapes
- Added `Waterfall.TwoD.Booleans` module
- Added `chamfer`, `conditionalChamfer` and `indexedConditionalChamfer` to `Waterfall.Fillet`

### Changed

- Renamed `union` to `union3D`, `difference` to `difference3D`, `intersection` to `intersection3D` for 3D operations
- Renamed `unions` to `unions3D`, `intersections` to `intersections3D` for 3D batch operations  
- Renamed `nowhere3D` to `emptySolid`

## 0.5.1.1

### Added 

- Added `unitPolygon`

## 0.5.1.0

### Added

- Added `unions`, `intersections`, and specialized mconcat for `Solid` to improve performance

## 0.5.0.1

### Fixed

- direction of internal `edgeValue` function, used by waterfall-cad-svg package

## 0.5.0.0

### Added

- Add `splice`/`splice2D`/`splice3D` functions
- Add `splitPath`/`splitPath3D`/`splitPath2D` functions
- Add Epsilon constraint to `closeLoop` fixing behaviour when endpoints are _very close_ together 
- Add `matTransform` and `matTransform2D` methods to the `Transformable` and `Transformable2D` typeclasses, respectively
- Add `shapePaths` to `Waterfall.TwoD.Shape`

### Changed

- Most functions in `Waterfall.Path.Common` now have an `Epsilon` constraint
- `pathEndpoints`/`pathEndpoints3D`/`pathEndpoints2D` now returns a `Maybe` (in case of an empty path)
- `offset` now no longer takes a tolerance
    - `offsetWithTolerance` is available if this is required
- `pointedLoft` and `loft` now no longer takes a precision argument
    - `pointedLoftWithPrecision` is available if this is required
- Rename `fromPath` to `makeShape` as I think this will result in more readable code

### Fixed

- fixed behaviour when scaling with a unit vector (no scaling)
- fixed `Path`/`Path2D` representation, so that the `Monoid` instance `mempty` value no longer generates crashes

## 0.4.0.0

- Add `Waterfall.Loft` containing `loft` and `pointedLoft`
- Change the `Monoid` instance for `Path` and `Path2D`, so that in the expression `a <> b` a line is added between the end of `a` and the start of `b`, unless these points are coincident.
- Reverse the order in which Path.pathFrom adds path segments; required by the new Monoid behaviour.
- Add `Waterfall.Path.Common.reversePath`, reversing the direction of a `Path` or `Path2D`, along with monomorphised versions `reversePath3D` and `reversePath2D`
- Fix order of rotation of `Waterfall.TwoD.Path2D.repeatLooping`

## 0.3.0.1

### Added

- Add `pathEndpoints`, `pathEndpoints2D` and `pathEndpoints3D`

## 0.3.0.0

### Changed

- The project now depends on (and supports) OpenCascade `7.8.0` or later

## 0.2.2.1

### Fixed

- Importing files that contain multiple separate solids should no longer error

## 0.2.2.0

### Added 
- New functions in `Waterfall.IO`
    - Support for reading (as well as writing) all file formats
        - `readSTL`, `readSTEP`, `readGLTF`, `readGLB`, `readOBJ`
    - (Wavefront) OBJ support (`writeOBJ`)
    - Convenience methods `readSolid` and `writeSolid` inferring the format from the file extension

### Changed

- Make error handling for actions in `Waterfall.Text` throw a `WaterfallIOException` on failure
## 0.2.1.0

### Added

- GLTF (graphics library transmission format) support: `writeGLTF` and `writeGLB` in `Waterfall.IO`
- obj file format support `writeOBJ` in `Waterfall.IO`

## 0.2.0.0

### Added 

- the following `volume`, `momentOfInertia` and `centerOfMass` queries in `Waterfall.Solids`
    - `volume`
    - `momentOfInertia`
    - `centerOfMass`
- `aabbToSolid` to `Waterfall.Solids` (converts the output of `axisAlignedBoundingBox` into a solid)
- `Waterfall.BoundingBox.AxisAligned`, for calculating (and reifying) an (axis aligned) bounding box of a solid 
- `Waterfall.BoundingBox.Oriented`, for calculating (and reifying) an (oriented) bounding box of a solid 

### Changed 

- Changed the representation of `Solid` (and other Waterfall values) from a newtype wrapper to `Data.Acquire` to a naked `Ptr`, with destructors called using Finalizers.
    - This means it's possible to support "queries", like calculating the volume of a Solid
    - It also means there's some risk of exceptions being thrown when working with plain values, which wasn't present before
- `Waterfall.Text.fontFromPath` and `Waterfall.Text.fontFromSystem` now return `IO` actions rather than embedding the action into the underlying `Shape`

### Fixed

- Typo in documentation for `Waterfall.Solids.unitCone` 

## 0.1.2.2 - 2024-01-09 

### Fixed

- Fixed dependency versions

## 0.1.2.1 - 2024-01-09 

### Added

- Added `mirror` to `Transformable` typeclass, and `mirror2D` to `Transformable2D`
- Added `fromPath2D` to `Waterfall.Path` to make 2D paths into 3D ones.
- Added `centeredCylinder` and `unitCone` to `Waterfall.Solids`

### Fixed

- Handle offsetting by zero (return the unmodified shape)
- Fix rotation of endcaps in a `sweep`

## 0.1.1.1 - 2023-12-12 

## 0.1.1.0 - 2023-12-12 

### Added 

- Add Waterfall.Offset, offsetting an object by a certain amount
- Add `unitCircle`, `unitSquare` and `centeredSquare` to `Waterfall.TwoD.Shape`

### Fixed

- Correctly rotate and translate endcaps to the `Path` in a `sweep`

## 0.1.0.0 - 2023-12-05 

### Added

- Reexported all modules under top level `Waterfall` module
- Refactored common code in `Path` and `Path2D` into the `AnyPath` typeclass
- Added Waterfall.Text, containing text rendering functions

### Fixed

- Fix build on MacOS (tested with the homebrew install of OpenCASCADE)


## 0.0.0.1 - YYYY-MM-DD
