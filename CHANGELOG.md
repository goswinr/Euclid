# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]
### Changed
- **Breaking:** Points in plural are now always named `Points` in 2D and 3D, never `Pts` or `Pnts`. The old names have been removed. Singular names keep `Pt` and `Pnt`, and the unions `XLine2D.ClPts` and `XLine3D.ClPnts` keep their names.
- **Breaking:** `createFrom3Pts` of `Rect2D` and `createFrom3Pnts` of `Rect3D`, `PPlane` and `NPlane` are now `createFrom3Points`. `Rect2D.tryCreateFrom3Pts` and `Rect3D.tryCreateFrom3Pnts` are now `tryCreateFrom3Points`.
- **Breaking:** `Polyline2D.createFromPts` and `Polyline3D.createFromPnts` are now `createFromPoints`. `Rect2D.createFromPtsAndVc`, `Box.createFromPntsAndPlane` and `Box.createFromPntsAndVecs` are now `createFromPointsAndVc`, `createFromPointsAndPlane` and `createFromPointsAndVecs`.
- **Breaking:** `FreeBox.createFrom4Pts`, `createFrom4PtArray` and `createFrom8PntArray` are now `createFrom4Points`, `createFrom4PointArray` and `createFrom8PointArray`.
- **Breaking:** `anglePiPts` and `angle180Pts` of `Pt`, and `anglePiPnts` and `angle180Pnts` of `Pnt`, are now `anglePiPoints` and `angle180Points`. `Pt.projectedParameterBetweenPts` and `Pnt.projectedParameterBetweenPnts` are now `projectedParameterBetweenPoints`, and `Pnt.normalOf3Pnts` is now `normalOf3Points`.
- **Breaking:** An instance property that returns a changed copy or a decomposition now always uses the passive form, like `Unitized`. The old names have been removed. The static counterparts keep the verb, like `Vc.unitize` and `Vc.rotate90CCW`.
- **Breaking:** `Rotate90CCW` and `Rotate90CW` of `Vc`, `UnitVc` and `Pt` are now `Rotated90CCW` and `Rotated90CW`. `Rotate2Dby90CCW` and `Rotate2Dby90CW` of `Vec`, `UnitVec` and `Pnt` are now `Rotated2Dby90CCW` and `Rotated2Dby90CW`.
- **Breaking:** `RotateOrientation90CCW`, `RotateOrientation90CW` and `RotateOrientation180` of `Rect2D` and `Rect3D` are now `RotatedOrientation90CCW`, `RotatedOrientation90CW` and `RotatedOrientation180`.
- **Breaking:** `Rect3D.FlipOnDiagonal02`, `FlipOnDiagonal13`, `FlipOnLocalX` and `FlipOnLocalY` are now `FlippedOnDiagonal02`, `FlippedOnDiagonal13`, `FlippedOnLocalX` and `FlippedOnLocalY`.
- **Breaking:** The method `Quaternion.Normalize()` is now the property `Quaternion.Normalized`.
- **Breaking:** The methods `Matrix.Decompose()`, `Matrix.TryDecompose()` and `RigidMatrix.Decompose()` are now the properties `Matrix.Decomposed`, `Matrix.TryDecomposed` and `RigidMatrix.Decomposed`.
- **Breaking:** The static `Line2D.reversed` and `Line3D.reversed` are now `Line2D.reverse` and `Line3D.reverse`, like `Vc.reverse` and `Polyline2D.reverse`.
- `slerp` on `Vc`, `Vec`, `UnitVc` and `UnitVec` no longer fails for vectors that are more than 179.95 degrees apart. They take the shortest way, and only vectors within 1e-12 radians of opposite take a default way: counter-clockwise in 2D, and in 3D through the horizontal vector 90 degrees counter-clockwise from `start` in the XY plane, or through the world X-axis for a vertical `start`.
- `slerp` on `Vc`, `Vec`, `UnitVc` and `UnitVec` now fails if the factor is NaN or infinite, like on `Rotation2D` and `Quaternion`.
- `Vc.slerp` and `Vec.slerp` now flip the result to the opposite of the interpolated direction when the extrapolated length is negative, as `lerp` does. Before, they returned a zero length vector, except for vectors less than 0.05 degrees apart, which used `lerp`.

### Fixed
- `Polyline3D.AsFSharpCode` now generates `Polyline3D.createFromPoints [| ... |]`. Before, it called `Polyline3D.create`, which does not exist, so the generated code did not compile.
- `slerp` on `Vc`, `Vec`, `UnitVc` and `UnitVec` returned a wrong direction for negative factors that rotate backwards by more than 360 degrees.
- `slerp` on `Vc`, `Vec`, `UnitVc` and `UnitVec` now also interpolates the angle between vectors that are less than 0.05 degrees apart. Before, `UnitVc` and `UnitVec` returned `start` for every factor, and `Vc` and `Vec` used `lerp`.
- `slerp` on `Vc`, `Vec`, `UnitVc` and `UnitVec` is now precise for results that are very close to `start` or to its opposite.

## [1.0.0-alpha4] - 2026-11-21
### Added
- The docstrings of an instance member and its static counterpart now name each other when their names differ, like `Vc.IsParallelTo` and `Vc.areParallel`. The API tables list such a static member below its instance counterpart.

### Changed
- A static member that tests a symmetric relation between two geometries of the same type now starts with `are` and has no `To`. The instance members keep their names, like `a.IsParallelTo b`.
  - `isParallelTo`, `isParallelAndOrientedTo` and `isPerpendicularTo` of `Vc`, `Vec`, `UnitVc`, `UnitVec`, `Line2D` and `Line3D` are now `areParallel`, `areParallelAndOriented` and `arePerpendicular`.
  - On `Line2D` and `Line3D`, `isNotParallelTo`, `isCoincidentTo`, `isParallelToFast`, `isParallelAndOrientedToFast`, `isParallelAndOpposingToFast`, `isCoincidentToFast`, `isCoincidentAndOrientedToFast` and `isCoincidentAndOpposingToFast` are now `areNotParallel`, `areCoincident`, `areParallelFast`, `areParallelAndOrientedFast`, `areParallelAndOpposingFast`, `areCoincidentFast`, `areCoincidentAndOrientedFast` and `areCoincidentAndOpposingFast`. Their line arguments are all named `lnA` and `lnB`.
  - In 3D, these `…Fast` predicates now call the instance member on `lnA`, as in 2D. For `Line3D.areCoincidentFast` and `Line3D.areCoincidentAndOrientedFast`, the start-point test now scales with the length of `lnB` instead of `lnA`, so the result can change for lines of different length.
  - `PPlane.isCoincidentTo` and `NPlane.isCoincidentTo` are now `areCoincident`.
  - `Box.areBoxesAligned` is now `Box.areAligned`, with the argument `minCosine`, and `Box.failIfBoxesNotAlignedTo` is now `Box.failIfNotAlignedTo`.
- A static member with only one setting, a tolerance, no longer has a tupled `…Custom` form. Its `…Within` form is curried and takes the tolerance first, like `equalsWithin`, while the plain name keeps the default. On `Tria2D` and `Tria3D`, `isLinearCustom` and `isLinearFastCustom` are now `isLinearWithin` and `isLinearFastWithin`, as in `Tria2D.isLinearWithin distanceTolerance a b c`. On `XLine2D` and `XLine3D`, `doOverlapCustom` and `classifyEndsTouchingCustom` are now `doOverlapWithin` and `classifyEndsTouchingWithin`. `XLine2D.tryIntersectRaysCustom` is now `XLine2D.tryIntersectRaysWithin tangent lineA lineB`, while `XLine3D.tryIntersectRaysCustom` keeps its three optional settings. `XLine3D.doRaysIntersectCustom` is now `doRaysIntersectWithin maxSkewDistance lineA lineB`. `Polyline3D.tryFindSelfIntersectionCustom` and `findAllSelfIntersectionsCustom` are now `tryFindSelfIntersectionWithin maxSkewDistance pl` and `findAllSelfIntersectionsWithin maxSkewDistance pl`.
- `Pt.distanceTo` and `Pnt.distanceTo` are now `distance a b`, and `distanceToSq` is now `distanceSq a b`.
- The directions between two points are named `direction`, as in `Vc.direction2Pi`, and their static members say `FromTo`:
  - `Pt.angle2PiTo`, `Pt.angle360To` and `Pt.directionDiamondTo` are now `direction2PiFromTo`, `direction360FromTo` and `directionDiamondFromTo`. The instance members `Angle2PiTo` and `Angle360To` are now `Direction2PiTo` and `Direction360To`.
  - `Pnt.angle2PiInXYTo`, `Pnt.angle360InXYTo` and `Pnt.directionDiamondInXYTo` are now `direction2PiInXYFromTo`, `direction360InXYFromTo` and `directionDiamondInXYFromTo`. The instance members `Angle2PiInXYTo` and `Angle360InXYTo` are now `Direction2PiInXYTo` and `Direction360InXYTo`.
- The polyline distances name the point type, as on `Line2D` and `Line3D`. `Polyline2D.distanceTo` and `DistanceTo` are now `distanceToPt` and `DistanceToPt`, and `Polyline3D.distanceTo` and `DistanceTo` are now `distanceToPnt` and `DistanceToPnt`. `Signed` comes last, as in `PPlane.distanceToPntSigned`: `Polyline2D.signedDistanceTo`, `signedDistanceToXY`, `SignedDistanceTo` and `SignedDistanceToXY` are now `distanceToPtSigned`, `distanceToXYSigned`, `DistanceToPtSigned` and `DistanceToXYSigned`.

### Fixed
- `Pt.directionDiamondFromTo fromPt toPt`, formerly `Pt.directionDiamondTo o p`, now measures from its first argument to its second, like `Pt.direction2PiFromTo` and `Pnt.directionDiamondInXYFromTo`. Before, it measured from the second argument to the first.

## [1.0.0-alpha3] - 2026-11-15
### Added
- Added an agent skill to the NuGet package, in `skills/euclid/`, in the [Agent Skills](https://agentskills.io) format. Its `SKILL.md` tells coding agents which type to pick, how names are composed, and the failure, tolerance, equality and mutability contracts. Its `references/` folder holds the API tables `ApiTable2D.md`, `ApiTable3D.md` and the new `ApiTableGeneral.md`, with the signature of every public member. Tools like `dotnet-package-skills` copy it into the `.agents/skills/` folder of a repository. `API-Table/ApiTable.fsx` now also writes `ApiTableGeneral.md` with the general utilities, and lists `MatrixDecomposition` with the 3D types.
- Filled the selected 2D/3D API gaps: `Vc.isParallelAndOrientedToUnitVc`, `Vc.isPerpendicularToUnitVc`, unsigned-angle `UnitVec.sine` and `tangent`, `Quaternion.Half`, static `half` wrappers on both rotation types, and `Rotation2D.identity`.
- Added 3D finite-segment `closestParameters` and skew-aware `isWithinRanges` queries to `XLineXYZ` and `XLine3D`. Parallel closest-parameter tie-breaking matches 2D.
- Added `Rect3D.fitToPointsXYZ`, `BRect.GetPoint`, `GetEdge`, `GetLine` and their static wrappers, `BRect.asRect2D`, and `BBox.createXYZ`. XYZ rectangle fitting rejects empty, malformed and collapsed bounds.
- Added `Polyline3D.tryFindSelfIntersection`, with an optional skew-distance tolerance `maxSkewDistance`. `Polyline2D.tryFindSelfIntersection` now returns a `voption`.
- Added `Polyline2D.findAllSelfIntersections` and `Polyline3D.findAllSelfIntersections` (with the same optional `maxSkewDistance`). They return every intersection between non-adjacent segments as a `ResizeArray` of point and segment indices, sorted by segment index, with the same rules as `tryFindSelfIntersection`.
- Added `Rotation2D.ScaleAngle` and `Quaternion.ScaleAngle` (and the static `scaleAngle`), which scale the rotation angle by a factor. Regenerated the API tables with explicit pairings and reasons for intentional dimensional differences.
- Added `Quaternion.Slerp` and `Quaternion.SlerpEncoded` (and the static `slerp start finish factor` and `slerpEncoded start finish factor`), spherical linear interpolation between two rotations. `slerp` takes the shortest path, so `q` and `-q` as finish give the same orientations. `slerpEncoded` keeps the encoded path, so from the identity it equals `scaleAngle`, and it fails if finish is exactly the negation of start.
- Added matrix decomposition and interpolation for 3D animation. The new struct `MatrixDecomposition` holds a translation, a rotation `Quaternion`, three scale factors and three shear factors (`ShearYX`, `ShearZX`, `ShearZY`, as in `Matrix.createShear`). Applied to a point, they act in this order: scale, shear, rotation, translation. `Matrix.decompose` and `Matrix.tryDecompose` split any affine matrix with this Gram-Schmidt method, putting mirroring into a negative X scale. They fail, or return `ValueNone`, for projecting or singular matrices. `d.ToMatrix` and `Matrix.createFromDecomposition` recompose the matrix. `RigidMatrix.decompose` returns a `Quaternion * Vec` tuple of rotation and translation, and the new `RigidMatrix.createFromTranslationAndQuaternion` recomposes it. `Matrix.interpolate start finish factor`, `RigidMatrix.interpolate` and `MatrixDecomposition.interpolate`, and their instance members `Interpolate(finish, factor)`, interpolate the translation, scale and shear linearly and the rotation with `Quaternion.slerp`, along the shortest rotation. Factors 0 and 1 return the exact start and finish matrices.
- Added a `Radians` factory next to every `Degrees` factory: `Matrix` and `RigidMatrix` get `createRotationXRadians`, `createRotationYRadians`, `createRotationZRadians`, `createRotationFromRadiansVec`, `createRotationFromRadiansUnitVec`, `createRotationFromRadiansVecAround` and `createRotationFromRadiansUnitVecAround`, and `Quaternion` gets `createFromEulerXYZRadians` and the five other Euler orders. Each gives the same result as its `Degrees` partner for the same angle.
- Added the static `andThen` to `Quaternion`, `Matrix` and `RigidMatrix`, next to their `Then`: `a |> Matrix.andThen b` first applies `a` and then `b`, like `a.Then b`.
- Added `Line2D.create start finish` and `Line3D.create start finish`, and restored `Pt.create x y` and `Pnt.create x y z` as curried factories.
- Added curried default forms for the polyline offsets that had none: `Polyline2D.offsetVariable`, `Polyline3D.offsetVariable`, `Polyline3D.offsetByNormal` and `Polyline3D.offsetVariableByNormal`, and `Offset3D.offsetVariableByNormal`.
- Added `Offset3D.offsetByNormalCustom`, `Offset3D.offsetCustom` and `Offset3D.offsetVariableCustom`, so that every 3D offset of a coordinate buffer can take all settings explicitly, like the `Custom` forms of `Polyline3D` and `Offset2D`.
- Added `Box.offset distBottom distFront distRight distBack distLeft distTop box`, which offsets each of the six faces of a `Box` by its own distance, in the face order of `Box.Faces`. Positive distances offset inwards and negative distances offset outwards, like `Rect3D.offsetVariable`. It fails if the box would get inverted.
- Added `FreeBox.XYZs` (and the static `xyzs`) to access the flat array of 24 floats a `FreeBox` is now made of, `FreeBox.AsPoints` (and the static `asPoints`) to convert it to the 8 corner points, `FreeBox.createFromXYZs` to build one from an existing array of 24 floats, `FreeBox.GetX/GetY/GetZ` to read single coordinates, `FreeBox.SetXYZ` (and the static `setXYZ`) to set a corner from x, y and z, and `FreeBox.Duplicate` to copy one.
- Added the settable single coordinate properties `FreeBox.Pnt0X`, `FreeBox.Pnt0Y`, `FreeBox.Pnt0Z` ... up to `FreeBox.Pnt7Z`, one for each of the 24 floats of a `FreeBox`, plus the static getters `FreeBox.pnt0X` ... `FreeBox.pnt7Z`.
- Added `Box.GetLine`, `BBox.GetLine` and `FreeBox.GetLine` (and the static `getLine`), which return the `Line3D` between any two different corner points by their indices 0 to 7. Besides the 12 edges this also gives face and space diagonals.
- Added members that move a single point in place by its index: `Polyline2D.MovePoint` (by a `Vc`) and `Polyline2D.MoveXY` (by x and y), `Polyline3D.MovePoint` (by a `Vec`) and `Polyline3D.MoveXYZ` (by x, y and z), and `FreeBox.MovePoint` and `FreeBox.MoveXYZ`, plus the static `movePoint`, `moveXY` and `moveXYZ`, which take the point index first. Like `SetXY` and `SetXYZ`, moving the first or last point of a closed polyline opens it. To keep it closed, use `MovePointPreservingClosure`, `MoveXYPreservingClosure` and `MoveXYZPreservingClosure` (and the static `movePointPreservingClosure`, `moveXYPreservingClosure` and `moveXYZPreservingClosure`), which move both the first and the last point.
- Added `Polyline2D.SetPointPreservingClosure` and `Polyline3D.SetPointPreservingClosure` (and the static `setPointPreservingClosure`). They set a point like `SetPoint`, but on a closed polyline, setting the first or last point sets both, like `SetXYPreservingClosure` and `SetXYZPreservingClosure`.
- Added `Matrix.Then`, `RigidMatrix.Then` and `Quaternion.Then`, which combine two transformations with the same application order everywhere: `a.Then b` first does `a` and then `b`. `Matrix.multiply` and `RigidMatrix.multiply` (and `***`) already worked this way, but `Quaternion.multiply` (and `***`) is the Hamilton product and applies the right operand first, so `q1 *** q2` equals `q2.Then q1`. Their behavior is unchanged, but their docs now state the application order. Be aware that `***` is right-associative in F#, so a chain like `p *** q1 *** q2` is `p *** (q1 *** q2)`: this applies `q2` first for quaternions, but `m1` first for matrices. Use `p *** q1.Then q2`, or `(p *** q1) *** q2`, to be explicit.
- Added the missing members of the rotation and scale grammar (see Changed). `Line2D`, `Polyline2D` and `Rect2D` now have `rotateDegrees` and `rotateRadians`. `Pt`, `Line2D`, `Polyline2D` and `Rect2D` now have `rotateDegreesAround` and `rotateRadiansAround`. Each comes with its instance member, e.g. `RotateDegrees` and `RotateDegreesAround`. `Pt` also gets the instance members `RotateAround`, `RotateDegreesAround` and `RotateRadiansAround`. `Pt.scaleOn` and `Pnt.scaleOn` scale a point around a center point.
- Added in-place instance members for the clean up functions of `Polyline2D` and `Polyline3D`: `RemoveDuplicatePoints`, `RemoveDuplicatePointsAndReport`, `RemoveDuplicatePointsFaithfully`, `RemoveDuplicateAndCollinearPoints`, `RemoveUTurns` and `RemoveUTurnsDeeply` on both, plus `EnsureClockwise` and `EnsureCounterClockwise` on `Polyline2D`, and `EnsureClockwiseIn2D` and `EnsureCounterClockwiseIn2D` on `Polyline3D`. They change the polyline in place and return `unit`, except `RemoveDuplicatePointsAndReport`, which returns the removed points. If one of them raises an error, the polyline is not changed.
- Added `Vc.tryUnitize` and `Vec.tryUnitize`, which return `ValueNone` instead of failing for vectors shorter than 1e-12 or with NaN components, next to `unitize` (fails) and `unitizeOrDefault` (takes a fallback).
- Added `equalsExact` to `Pt`, `Pnt`, `Vc`, `Vec`, `UnitVc`, `UnitVec`, `Line2D`, `Line3D`, `PPlane`, `NPlane`, `BRect`, `BBox`, `Rect2D`, `Rect3D`, `Box`, `Matrix`, `RigidMatrix`, `Quaternion` and `Rotation2D`. It compares each field with `=`, so a NaN value is never equal.
- Added a throwing member under the old name of every member that was renamed with a `try` prefix (see Changed). For example `PPlane.intersectLine` now returns a `Pnt` and raises an `EuclidException` if the line does not reach the plane, while `PPlane.tryIntersectLine` returns `ValueNone`.
- Documented the failure and tolerance contracts in the Readme: `operation` fails, `tryOperation` returns a `voption`, `classify…` returns a discriminated union, `operationOrDefault` takes a fallback and `operationUnchecked` skips the checks. `equalsExact` compares exactly, and `equalsWithin` applies its tolerance to each coordinate separately, not to the Euclidean distance.
- Added the members that were missing on one side of the 2D/3D symmetry. `Pnt` gets the instance members `Rotate`, `RotateAround`, `Rotate2Dby90CCW`, `Rotate2Dby90CW` and `RotateByQuarterCircle`, and the static `rotate2Dby90CCW`, `rotate2Dby90CW` and `rotateByQuarterCircle`, like `Pt` and `Vec`. `Vec` and `UnitVec` get the instance member `Rotate`, like `Vc` and `UnitVc`. `Vc.isParallelToUnitVc` matches `Vec.isParallelToUnitVec`. `Rect2D` gets `ClosestParameters` and `ClosestPoint` (and the static `closestParameters` and `closestPoint`), like `Rect3D`.
- Added `BBox.ExpandXYZ` and `BBox.ExpandClampedXYZ`, to match `BRect.ExpandXY` and `BRect.ExpandClampedXY` and the static `BBox.expandXYZ` and `BBox.expandClampedXYZ`.
- Added the transformation members that `PPlane` and `NPlane` were missing. Both get the instance members `Move`, `MoveX`, `MoveY`, `MoveZ`, `Scale`, `ScaleOn`, `Rotate`, `RotateAround` and `TransformRigid`, and the static `rotate`, `rotateAround` and `scaleOn`. `NPlane` also gets the static `moveX`, `moveY`, `moveZ` and `transformRigid`. A rotation turns the origin and the axes or the normal, scaling only moves the origin.
- Added `PPlane.rotateOnLocalZRadians`, next to `rotateOnLocalZDegrees`.
- Added `NPlane.isCoincidentTo distanceTolerance minCosine a b`, like `PPlane.isCoincidentTo`.
- Added `Vec.Transform` and `Vec.transform matrix vec`, `Matrix.transformVecXYZ` and the operator `vec *** matrix`, which apply a 4x4 `Matrix` to a vector. The vector is rotated, scaled and sheared. The translation and the projection part of the matrix are ignored.
- Added `Rotation2D.Slerp` and `Rotation2D.slerp start finish factor`, like on `Quaternion`. The angle changes at a constant rate along the shortest way.
- Added the throwing `intersectRays` for two 3D rays, next to `tryIntersectRays`: `Line3D.intersectRays`, `XLine3D.intersectRays` and `XLineXYZ.intersectRays`. They fail if the rays are skew, parallel or too short.
- Added the static `Matrix.isOnlyTranslating`.
- Added the curried `Polyline3D.tryFindSelfIntersection polyline` and `Polyline3D.findAllSelfIntersections polyline`, which use the default `maxSkewDistance` (see Changed).

### Changed
- **Breaking:** `Box.offset` rejects degenerate input boxes and offsets that collapse an axis. Input and resulting axis lengths must be finite and greater than 1e-6. Unchecked box construction still permits flat, line and point boxes.
- **Breaking:** The public API follows one shape now. Most old calls fail to compile, and the compiler points to each one. The main changes:
  - Static members with more than one argument are curried, so they work with `|>` and partial application: `Vec.create 1.0 2.0 3.0`, `BBox.create a b`, `Pnt.lerp start finish factor`, `Vec.dot a b`. Functions with more than three arguments of the same type stay tupled, like `Quaternion.create` and `FreeBox.createFrom4Pts` (formerly `createFromFour2DPointsArgs`), unless the last argument, the geometry, has another type, as in `Box.offset`. So do `create...Unchecked`, `cross` and `multiply`. `Line2D.cross` is tupled now, its alias `Line2D.det` is removed.
  - Overloads got explicit names, because a curried member can have only one signature: `Vc.createFromTo` and `UnitVec.createFromTo` (from a start and an end point), `Quaternion.createFromDegreesVec` and `createFromDegreesUnitVec`, `Matrix.createRotationFromDegreesVec`, `PPlane.createFromNormal` and `createFromUnitNormal`, `Vec.dotUnitVec` and `UnitVec.dotVec`, and `Pt.projectedParameterOnVc`.
  - Configuration comes first and the geometry last: `PPlane.createFromNormal normal origin`, `Rect3D.createFromPlane sizeX sizeY plane`, `Rect2D.grid xCount yCount rect`, `BRect.createCentered sizeX sizeY center`, `Points3D.closestPoint pt points`, `Tria2D.offsetPt distance prev next pt`, `XLine3D.classifyConeIntersection coneRadius coneBaseZ coneTipZ ray`. Arguments of the same type that changed their order: `Points2D.mostDistantPoint checkAgainst findPointFrom` (also in 3D and for `mostDistantPointIndices`) and the point to offset in `Tria2D` / `Tria3D`.
  - A static member with optional parameters is now a curried default under its plain name and a tupled `...Custom` form that keeps the optional parameters: `XLine2D.tryIntersectRay lineA lineB` and `XLine2D.tryIntersectRayCustom(lineA, lineB, tangent = t)`, `Polyline2D.offset 5.0 pl` and `Polyline2D.offsetCustom(pl, 5.0, loop = true)`, `Tria2D.isLinear a b c` and `Tria2D.isLinearCustom(a, b, c, distanceTolerance = d)`. The reference-normal offsets are `offsetByNormal` and `offsetVariableByNormal`. In `Offset2D`, `offset''` becomes `offsetCustom(xys, distance, uTurnBehavior, useUTurnBehaviorAbove)` and `offsetVariable''` becomes `offsetVariableCustom(xys, distances, varDistParallelBehavior, uTurnBehavior, useVarDistParallelBehaviorBelow, useUTurnBehaviorAbove)`, note that the two cosine thresholds swapped places. `offset'` and `offsetVariable'` are removed. The direction kernels are `offsetWithDirections` and `offsetVariableWithDirections`.
  - Factory names describe their inputs: `PPlane.createFrom3Pnts`, `PPlane.createFromAxesUnchecked`, `Rect2D.createFromVc`, `createFromUnitVc`, `createCenteredFromVc`, `createCenteredFromUnitVc`, `Box.createFromPntsAndVecs`, `FreeBox.createFrom8PntArray`, `Polyline2D.createFromMembersXY` and the share-the-buffer factories `createFromXYs` / `createFromXYZs`, formerly `createDirectly`.
  - The name parts of curried arguments come in reverse argument order, so the last argument is named first: `Matrix.createRotationFromDegreesVecAround center axis degrees` and `Matrix.createRotationFromDegreesVec axis degrees` (formerly `createRotationAxisCenter` and `createRotationAxis`, likewise on `RigidMatrix`), `Quaternion.createFromDegreesVec axis degrees` and `createFromRadiansUnitVec` (formerly `createFromDegrees` and `createFromRadians`), `Rect2D.createFromPtsAndVc dirX points` (formerly `createFromDirAndPoints`), `Box.createFromPntsAndPlane plane points` (formerly `createFromPlaneAndPoints`), `Box.createFromPntsAndVecs dirX dirY points` (formerly `createFromDirsAndPoints`) and `PPlane.createFromXAxisAndNormal normal xAxis origin` and `createFromUnitXAxisAndNormal` (formerly `createOriginNormalXaxis`). Names keep a point before a vector and the X axis before the Y axis, as in `Line2D.createFromPtAndVc point vector` and `PPlane.createFromXAxisAndYAxis xAxis yAxis origin`.
  - Names are spelled out and `Sq` goes last: `distanceToSq`, `distanceToLineSq`, `lengthInXYSq`, `evaluateDistance`, `offsetVariable`, `rotateOnZDegrees`, `rotateOnZAround`, `unitizeWithErrorMessage`, `closestPointIndex`, `minDistanceBetweenPointSets`, `Rotation2D.AngleInDegrees`. `XLine2D.getSqDistance` is now `distanceSq`.
  - Axes are capitalized: `XAxis`, `XAxisUnit`, `XAxisX`, `expandXAxis`, and the static world axes are `Vec.xAxis`, `UnitVec.zAxis` and so on. The JSON property names follow, see below.
  - `move` is the only translation verb: the static `translate` functions, `Pt.addVc` and `Pnt.addVec` are removed, `translateLocalX` is now `moveAlongLocalX`. `flip` is removed where it was the same as `reverse`, and `dist` / `sqDist` where they were the same as `distanceTo` / `distanceToSq`.
  - `Polyline2D.XYs` and `Polyline3D.XYZs` keep their names. Their static getters `getXYs` and `getXYZs` are now `xys` and `xyzs`.
  - The indexed point accessors say `Point` in 2D and 3D, like `GetPoint` of `Box` and `BBox` already did: `GetPt` and `getPt` of `Polyline2D`, `Polyline3D` and `FreeBox` are now `GetPoint` and `getPoint`, and `SetPt`, `setPt`, `SetPnt` and `setPnt` are now `SetPoint` and `setPoint`. `SetPointXY` and `SetPointXYClosed` of `Polyline2D` are now `SetXY` and `SetXYPreservingClosure`, and `SetPointXYZ` and `SetPointXYZClosed` of `Polyline3D` are now `SetXYZ` and `SetXYZPreservingClosure`. The static `setXY`, `setXYPreservingClosure`, `setXYZ` and `setXYZPreservingClosure` take the point index first, before the coordinates. The append functions `addPoint`, `addXY` and `addXYZ` keep their names.
  - `ExpandSafe` and `ExpandSafeXY` of `BRect`, and `ExpandSafe` of `BBox`, are now `ExpandClamped` and `ExpandClampedXY`, and so are their static members `expandClamped` and `expandClampedXY`. `BBox.expandSafeXYZ` is now `BBox.expandClampedXYZ`.
  - `rotateOnZ90CCW` and `rotateOnZ90CW` of `Vec` and `UnitVec` are now `rotate2Dby90CCW` and `rotate2Dby90CW`, and so are their instance members `Rotate2Dby90CCW` and `Rotate2Dby90CW`.
  - `Rotation2D.Add` and `add` are now `Then` and `andThen`.
- **Breaking:** Rotations and scaling now share one curried naming grammar, with the geometry last: `rotate rotation geometry`, `rotateDegrees degrees geometry`, `rotateRadians radians geometry`, `rotateAround center rotation geometry`, `rotateDegreesAround center degrees geometry`, `rotateRadiansAround center radians geometry`, `scale factor geometry` and `scaleOn center factor geometry`. The instance members use the same names in PascalCase, and are all curried. A raw angle argument now always names its unit. As a result, `Pt.rotate`, `Vc.rotate` and `UnitVc.rotate` and their instance member `Rotate` now take a `Rotation2D`, like `Line2D.rotate` already did, instead of an angle in degrees. Use `rotateDegrees` or `RotateDegrees` for the old behavior. Old calls with a float fail to compile. The 3D rotations around the world axes (`rotateOnX`, `rotateOnZDeg`, `rotateOnZWithCenter` and so on) keep their names.
- **Breaking:** `Polyline2D`, `Polyline3D` and `FreeBox` now follow one rule: instance members mutate the object in place and return `unit`, and static functions return a new object and leave the input unchanged. The point setters, like `setPoint`, `movePoint`, `addPoint` or `FreeBox.setPoint`, are the only static functions that still mutate in place.
- **Breaking:** The transformation instance members of `Polyline2D`, `Polyline3D` and `FreeBox` now mutate the object in place and return `unit`, instead of returning a new object. This covers `Scale`, `ScaleOn`, `Move`, `MoveX`, `MoveY`, `MoveZ`, `Transform`, `TransformRigid`, `Rotate`, `RotateWithCenter`, `RotateOnZ` and `RotateOnZWithCenter`, as far as each type has them. They no longer allocate a new coordinate buffer. Their static counterparts `scale`, `scaleOn`, `move`, `translate`, `moveX`, `moveY`, `moveZ`, `transform`, `transformRigid`, `rotate`, `rotateWithCenter`, `rotateOnZ` and `rotateOnZWithCenter` still return a new object.
- **Breaking:** `Reverse()` of `Polyline2D` and `Polyline3D` now reverses in place and returns `unit`, instead of returning a new polyline. The member `CloseInPlace` is renamed to `Close`. The static `reverse` and `close` still return a new polyline.
- The static `ensureClockwise`, `ensureCounterClockwise`, `ensureClockwiseIn2D`, `ensureCounterClockwiseIn2D`, `removeDuplicatePoints`, `removeDuplicatePointsFaithfully`, `removeDuplicateAndCollinearPoints`, `removeUTurns` and `removeUTurnsDeeply` of `Polyline2D` and `Polyline3D` now always return a new polyline with its own coordinate buffer. Before, some of them returned the input itself, or shared its buffer, when there was nothing to change. The resulting points are bit-identical to before.
- **Breaking:** `Polyline2D.checkForDuplicatePoints` and `Polyline3D.checkForDuplicatePoints` are renamed to `removeDuplicatePointsAndReport`. They now return a tuple of the cleaned new polyline and the removed points as a `ResizeArray`, which is empty if there were none, instead of a `Result`.
- The map functions, `subPolyline` and all offset functions of `Polyline2D` and `Polyline3D` still return a new polyline and leave the input unchanged.
- **Breaking (named arguments only):** Parameters and union fields that hold a 3D point are renamed from `Pt` to `Pnt`, to match the `Pnt` type. For example, `fromPt` and `toPt` are now `fromPnt` and `toPnt` in the `Line3D` constructor, `UnitVec.create`, `Pnt.lerp` and `Pnt.projectedParameter`. `testPt` is now `testPnt`, and `xPt` and `yPt` are now `xPnt` and `yPnt` in `PPlane.createThreePoints`, `Rect3D.createFrom3Points` and `Rect3D.tryCreateFrom3Points`. The fields of `XLine3D.XRay` are now `Intersect of xPnt` and `Skew of closestPntA * closestPntB * squareDist`. Every parameter named `pt` of type `Pnt` is now `pnt`, for example in `Pnt.scale`, `Line3D.withStart`, `NPlane.closestPoint` and `PPlane.distanceToPnt`, and so is the field of `XLine3D.ClPnts.Intersect`. Names of type `Pnt` that start with `pt` now start with `pnt`, e.g. `pntPrev`, `pntThis` and `pntNext` in `Pnt.anglePiPnts` and `Pnt.bisector`, `pnt1` and `pnt2` in `closestOfTwo`, `pntToOffset` in `Tria3D.tryOffsetPntVar`, and the fields `pntA` and `pntB` of `XLine3D.ClPnts`. Only code that passes these arguments by name, or matches these fields by name, needs to change.
- **Breaking:** The corner points of the 3D boxes and rectangles are renamed from `Pt` to `Pnt`, without obsolete aliases: `Pt0`-`Pt7` and the static `pt0`-`pt7` of `Box`, `BBox` and `FreeBox` are now `Pnt0`-`Pnt7` and `pnt0`-`pnt7`, and `Pt0`-`Pt3` and `pt0`-`pt3` of `Rect3D` are now `Pnt0`-`Pnt3` and `pnt0`-`pnt3`. The single coordinate properties `Pt0X` ... `Pt7Z` of `Box` are now `Pnt0X` ... `Pnt7Z`. The 2D corners of `Rect2D` and `BRect` keep their `Pt` names.
- **Breaking:** `XLine3D.ClPts` is renamed to `XLine3D.ClPnts`, without an obsolete alias. `XLine2D.ClPts` keeps its name.
- **Breaking:** all curried static members now follow one argument order: configuration, then operation arguments, then the geometry they act on last, so they work with `|>` and match the order of the instance members. These members put the geometry first and have been reordered:
  - `Polyline2D.closestParameter`, `closestParameterXY`, `closestPoint`, `closestPointIndex`, `distanceTo` and `distanceToXY` now take the point (or its coordinates) first and the polyline last, e.g. `Polyline2D.distanceTo pt pl`, like `Polyline2D.signedDistanceTo` and `Polyline2D.contains` already did. The same applies to `Polyline3D.closestParameter`, `closestParameterXYZ`, `closestPoint`, `closestPointIndex`, `distanceTo` and `distanceToXYZ`.
  - `Line2D.lengthToPtOnLine` and `Line3D.lengthToPntOnLine` now take the point first and the line last, like `Line2D.distanceToPt` and `Line2D.closestParameter`.

  Old calls fail to compile.
- **Breaking:** all `FreeBox` members that take more than one argument are now curried, like `FreeBox.SetPoint` already was: `b.ScaleOn cen factor` and `b.RotateAround cen q` instead of `b.ScaleOn(cen, factor)` and `b.RotateWithCenter(cen, q)`. The new `SetXYZ`, `MovePoint`, `MoveXYZ` and `GetLine` are curried too: `b.SetXYZ index x y z`, `b.MovePoint index v`, `b.MoveXYZ index x y z` and `b.GetLine startIndex endIndex`. `FreeBox.createFromFour2DPointsArgs`, now the tupled `FreeBox.createFrom4Pts`, takes `zMin` and `zMax` first, like `FreeBox.createFrom4PtArray`: `FreeBox.createFrom4Pts(zMin, zMax, a, b, c, d)`. Old calls fail to compile.
- `FreeBox` now stores its 8 corners as a flat array of 24 interleaved floats (`x0, y0, z0, x1, y1, z1, ... x7, y7, z7`), instead of an array of 8 `Pnt`. This matches how `Polyline2D` and `Polyline3D` store their points, and lets all transformations run on the raw floats without allocating intermediate points. The corner accessors `Pnt0`-`Pnt7`, `GetPoint`, `SetPoint` and all edges work as before. JSON serialization of a `FreeBox` now writes the `XYZs` array of 24 floats instead of a `Points` array of 8 points.
- The point index of `GetX`, `GetY`, `GetPoint`, `SetPoint`, `SetXY` and `SetXYPreservingClosure` of `Polyline2D`, and of `GetX`, `GetY`, `GetZ`, `GetPoint`, `SetPoint`, `SetXYZ` and `SetXYZPreservingClosure` of `Polyline3D`, is now always checked, not only in DEBUG builds, just like on `FreeBox`. An index out of range now raises an `EuclidException` that names the method, the index and the point count, instead of the generic index error of the underlying `ResizeArray`.
- **Breaking:** Every member with a `try` prefix now returns a `voption` instead of an `option`, so that absent results do not allocate. This changes `Line2D` and `Line3D` `tryProjectOntoLineParam`, `tryProjectOntoLine`, `tryIntersectOrOverlap` and `tryGetOverlap`, `Polyline2D` and `Polyline3D` `tryFind`, `tryFindLast`, `tryFindIndex` and `tryFindLastIndex`, `Polyline2D.tryFindSelfIntersection`, `tryFindSelfIntersectionWithBRect` and `tryFindSelfIntersectionWithPtObjects`, `Polyline3D.TryAverageNormal`, `TryAveragePlane` and `TryPlane` (and their static members), `Rect2D.tryCreateFrom3Points`, `Rect3D.tryCreateFrom3Points`, `Box.tryGetBoxBetween`, `RigidMatrix.tryCreateFromMatrix`, `Quaternion.tryCreateFromMatrix`, `ResizeArr.tryFindIndex` and `ResizeArr.tryFindBack`. Old calls that match on `Some` and `None` fail to compile. Match on `ValueSome` and `ValueNone` instead.
- **Breaking:** Members that returned a `voption` or `option` without a `try` prefix now have one, and return a `voption`. Their old names now return the plain result and raise an `EuclidException` when there is none:
  - `PPlane.intersect`, `intersectRay`, `intersectRayAllParameters` and `intersectLine` are now `PPlane.tryIntersect`, `tryIntersectRay`, `tryIntersectRayAllParameters` and `tryIntersectLine`.
  - `NPlane.intersect`, `intersectRay` and `intersectLine` are now `NPlane.tryIntersect`, `tryIntersectRay` and `tryIntersectLine`. `tryIntersect` and `tryIntersectLine` return a `voption`, where `intersect` and `intersectLine` returned an `option`.
  - `Intersection` and `IntersectRay` of `BBox` and `BRect`, and `IntersectRay` of `Box`, are now `TryIntersection` and `TryIntersectRay`, and so are their static members `tryIntersection` and `tryIntersectRay`.
  - `Rect2D.intersectRay`, `intersectLine` and `clipLine` are now `Rect2D.tryIntersectRay`, `tryIntersectLine` and `tryClipLine`. `Rect2D.tryIntersectLine` and `intersectLine` now return the clamped entry and exit parameters `(float * float)` on the line instead of the clipped `Line2D`. Use `Rect2D.tryClipLine` and `clipLine` to get the clipped line. `Rect3D.intersectRay` and `intersectLine` are now `Rect3D.tryIntersectRay` and `tryIntersectLine`.
  - `Tria2D.offsetPtVar` and `offsetPtVarByNormals` are now `Tria2D.tryOffsetPtVar` and `tryOffsetPtVarByNormals`. `Tria3D.offsetVar` is now `Tria3D.tryOffsetPntVar`, to match `Tria2D.tryOffsetPtVar`. Its throwing member is `Tria3D.offsetPntVar`, and the name `offsetVar` is gone. `Tria3D.intersectRay`, `intersectLine`, `intersectRayXYZ` and `intersectTriaVectorsWithRay` are now `Tria3D.tryIntersectRay`, `tryIntersectLine`, `tryIntersectRayXYZ` and `tryIntersectTriaVectorsWithRay`.
  - `Line3D.RayClosestParameters` and `RayClosestPoints` are now `TryRayClosestParameters` and `TryRayClosestPoints`, and so are their static members. `Line3D.intersectCone` is now `Line3D.tryIntersectCone`. All three returned an `option` before.

  Old calls fail to compile, because the result type changed. Use the `try` name for the old behavior.
- `Box.getBoxBetween` now raises an `EuclidException` instead of a generic `Exception` when the boxes overlap or are too far apart.
- **Breaking:** The `System.Text.Json` converters now read the properties of an object only in the order they write them. JSON with properties in another order, or with extra or missing properties, raises a `JsonException`. Before, the order did not matter, extra properties were skipped, and missing ones became 0.0. JSON written by Euclid reads as before. In return, each converter reads its properties one after the other without any lookup.
- The `System.Text.Json` converters of all struct types, from `Pt` to `Matrix`, no longer allocate on the heap. They used to allocate temporary arrays on every read and write, and a string for each property name on every read. With a `PropertyNamingPolicy`, reads and writes still allocate the converted names, and with `PropertyNameCaseInsensitive`, a read allocates a string for a name whose case differs from the written one. The JSON is unchanged.
- The `System.Text.Json` converters of `FreeBox`, `Polyline2D` and `Polyline3D` now write without allocating, and read their coordinates directly into a buffer of exactly the needed length, without the temporary arrays of a growing list. As a result, these converters ignore `JsonSerializerOptions.NumberHandling`: they always write plain JSON numbers and only read plain JSON numbers, like the converters of the struct types already did.
- **Breaking:** The JSON property names of `PPlane`, `Rect2D`, `Rect3D` and `Box` now match the names of their fields: `XAxisX`, `XAxisY`, `XAxisZ`, `YAxisX` ... `ZAxisZ` instead of `XaxisX`, `XaxisY`, `XaxisZ`, `YaxisX` ... `ZaxisZ`. This applies to the `System.Text.Json` converters and to the `DataMember` names used by serializers like Newtonsoft.Json. JSON with the old names raises a `JsonException`. The `XYs` and `XYZs` arrays of `Polyline2D`, `Polyline3D` and `FreeBox` keep their names.
- **Breaking:** `Polyline3D.offset`, `offsetCustom`, `offsetByNormal` and `offsetByNormalCustom` now fail at U-turns sharper than 175 degrees instead of 179 degrees, like `Offset3D.offset`, the variable 3D offsets and `Polyline2D.offset`. `Polyline3D.offsetCustom` and `offsetByNormalCustom` take the optional `considerCollinearBelow` and `failAtUTurnAbove`, like `offsetVariableCustom`, so finely sampled curves can use a smaller collinear threshold and sharper U-turns can be allowed again.
- **Breaking:** `Offset3D.offsetVariableWithDirections` takes `considerCollinearBelow` as its last argument, to find the collinear points where `varDistParallelBehavior` applies. `Offset3D.offsetVariableByNormalCustom` takes `considerCollinearBelow` and `failAtUTurnAbove` after `varDistParallelBehavior`, so it gives every setting explicitly, like `Offset2D.offsetVariableCustom`.
- `Offset3D.VarDistParallel.Project` now places a collinear point where the line between the neighboring offset corners crosses the plane through the input point perpendicular to the polyline. For planar polylines this gives the same points as `Offset2D.VarDistParallel.Project`. Before, it took the closest point on that line.
- `Polyline3D.offsetVariable` and `offsetVariableCustom` take their distances as `IList<float>` instead of `ResizeArray<float>`, like `Polyline3D.offsetVariableByNormal` and `Polyline2D.offsetVariable`, so arrays work too.
- **Breaking:** The variable 3D offsets `Polyline3D.offsetVariable`, `offsetVariableByNormal`, `Offset3D.offsetVariable`, `offsetVariableByNormal`, their `Custom` forms and `Offset3D.offsetVariableWithDirections` take one perpendicular distance per point, and for a closed polyline one less, because its last point is its first point. The in-plane distances stay one per segment. Each point is offset perpendicularly by its own distance, also a collinear point. Before, the count was not checked, an open polyline with one distance per segment gave its last point the distance of the last segment, and a collinear point took the perpendicular offset of the line between the neighboring corners.
- **Breaking:** In the 3D offsets, every point gets its own offset direction, like in 2D. A point is a corner, with the plane of its two segments, if it turns by at least `considerCollinearBelow`, by default 2.5 degrees, or if the angle from the first segment after the previous corner to its next segment reaches that. So a finely sampled arc gets a corner at least every few points, while a straight run with small deviations takes the plane of its corners. Every other point takes the plane interpolated between its neighboring corners, and is offset by its own distances, in-plane and perpendicular. Before, these points were placed on the line between the neighboring offset corners. `Offset3D.getOffsetDirections` now takes the points as its first argument instead of the `isOpen` flag, detects a closed polyline itself, and returns one `OffsetDirection` per point, without `voption`. `Offset3D.offsetVariableWithDirections` detects a closed polyline itself too, like the `Offset2D` kernels, instead of taking `isClosed`. The fields of `Offset3D.OffsetDirection` are now `PreviousInPlane`, `NextInPlane` and `Perpendicular`.
- **Breaking:** The 3D offsets orient the corner normals starting at the corner that is most aligned with the reference normal, the first one if several are equally aligned, instead of the first corner. From there each corner is matched to its neighbor corner, or, if their planes are within half a degree of perpendicular, to the in-plane direction of the neighbor corner. So the result no longer depends on the start point of a closed polyline or on rounding. They fail with a clear message if the reference normal is within half a degree of perpendicular to every corner normal, instead of picking a side by chance.
- **Breaking:** In the variable offsets in 2D and 3D, a collinear point with different distances, where `varDistParallelBehavior` applies, must also turn by less than the collinear threshold from the segment after the last point that was offset exactly. Otherwise it is offset where its two offset lines meet. So `Proportional`, `Project` and `Skip` no longer turn a finely sampled arc with a different distance on every segment into a straight line, in 2D neither. A closed polyline where every point is collinear with different distances, like a finely sampled circle, now starts at the point that turns the most instead of failing.
- **Breaking:** `Offset2D.offset` fails at U-turns sharper than 175 degrees instead of 177.5 degrees, and `Polyline2D.offsetVariableCustom` and `Polyline2D.offsetVariable` consider points collinear below 2.5 degrees instead of 5 degrees by default, like all other 2D and 3D offsets.
- `Offset2D.offsetVariable`, `Offset2D.offsetVariableCustom`, `Offset3D.offsetVariable`, `Offset3D.offsetVariableByNormal` and `Offset3D.offsetVariableByNormalCustom` take their distances as `IList<float>` instead of `ResizeArray<float>`, like the `Polyline2D` and `Polyline3D` offsets, so arrays work too.
- `Offset3D` reads its coordinates, segment vectors and offset directions with `ResizeArr.getIdx` and writes coordinates with `ResizeArr.setIdx`, like most of `Offset2D` already did. `Offset2D.makeOffsetDirections` and the `VarDistParallel` corrections of both modules now read with `getIdx` too. The variable offsets of both modules read their distances with the new `IList.getIdx`, next to `ResizeArr.getIdx`. In Fable Release this replaces the bounds-checked indexer with plain array access, which makes the 3D offsets, and so the `Polyline3D` offsets, about twice as fast, and `Offset3D.offsetVariableWithDirections` about four times as fast. Nothing changes in .NET or in Fable Debug. The benchmark in `Test/Benchmarks/Offset3DDirections` shows this, and why `Offset3D.OffsetDirection` stays a record instead of a flat buffer.
- **Breaking:** More names follow the naming rules now. The old names are removed, without obsolete aliases:
  - Static constant values are PascalCase: `Vc.XAxis`, `Vc.YAxis`, `Vec.XAxis`, `Vec.YAxis`, `Vec.ZAxis` and the same on `UnitVc` and `UnitVec` (formerly `xAxis`, `yAxis`, `zAxis`), `Rotation2D.Identity`, `Quaternion.Identity`, `Matrix.Identity`, `RigidMatrix.Identity` and `MatrixDecomposition.Identity` (formerly `identity`), and `NPlane.WorldXY` (formerly `xyPlane`). `Pnt.Origin`, `Vec.Zero` and `PPlane.WorldXY` already were.
  - A function that intersects two rays says `Rays`: `tryIntersectRay` is now `tryIntersectRays` on `Line2D`, `Line3D`, `XLine2D`, `XLine3D`, `XLineXY` and `XLineXYZ`, and so is `tryIntersectRaysCustom`. The members that take one ray and another geometry, like `PPlane.tryIntersectRay` and `BBox.TryIntersectRay`, keep their names.
  - A point containment test says `Pt` or `Pnt`, like `BRect.ContainsPt` and `BBox.ContainsPnt` already did: `Rect2D.Contains` and `Polyline2D.Contains` are now `ContainsPt`, `Box.Contains` is now `ContainsPnt`, and so are their static members `containsPt` and `containsPnt`.
  - Abbreviations are spelled out: `Line2D` and `Line3D` `LengthFromParam` and `LengthTillParam` are now `LengthFromParameter` and `LengthTillParameter`, `projectOntoRayParam` and `tryProjectOntoLineParam` are now `projectOntoRayParameters` and `tryProjectOntoLineParameters`, `ExtendRel`, `ExtendStartRel` and `ExtendEndRel` are now `ExtendRelative`, `ExtendStartRelative` and `ExtendEndRelative`. `expandRel`, `expandRelXY` and `expandRelXYZ` of `Rect2D`, `Rect3D`, `Box`, `BRect` and `BBox` are now `expandRelative`, `expandRelativeXY` and `expandRelativeXYZ`. `classifyIntersectionParam`, `classifyRayIntersectionParam` and `classifyRayClosestParam` of `XLine2D`, `XLine3D`, `XLineXY` and `XLineXYZ` are now `classifyIntersectionParameters`, `classifyRayIntersectionParameters` and `classifyRayClosestParameters`, also in their `Custom` forms. `PlaneAtClPnt` of `PPlane` and `NPlane` is now `PlaneAtClosestPnt`, `NPlane.offsetInDir` is now `offsetInDirection`, and `Pt.distPt` and `Pnt.distPnt` are now `Pt.pointAtDistance` and `Pnt.pointAtDistance`. The type and union names `XParam`, `XRayParam`, `ClParams`, `ClPts`, `ClPnts` and `VarDistParallel` keep their names.
  - `PPlane.translateByWorldX`, `translateByWorldY` and `translateByWorldZ` are now `PPlane.moveX`, `moveY` and `moveZ`. `PPlane.rotateZ`, `rotateOnZ180` and `rotateZ180IfYNegative` rotate on the Z-axis of the plane itself and are now `rotateOnLocalZDegrees`, `rotateOnLocalZ180` and `rotateOnLocalZ180IfYNegative`. `PPlane.flipOnX` and `flipOnY` rotate on the axes of the plane itself too and are now `flipOnLocalX` and `flipOnLocalY`.
  - `Rect3D` gets one name for each of its four flips. Each rotates the rectangle by 180 degrees, so the corners stay in place and the normal is reversed. `Rect3D.Flipped`, `Rect3D.flipped` and `Rect3D.flip`, which were the same flip, are now `FlipOnDiagonal13` and `flipOnDiagonal13`: the rotation axis is the diagonal from point 1 to 3, so the origin moves to point 2 and SizeX and SizeY swap. New are `FlipOnDiagonal02`, which keeps the origin and swaps the X- and Y-axis, `FlipOnLocalX`, which keeps the direction of the X-axis and reverses the Y-axis, and `FlipOnLocalY`, which keeps the direction of the Y-axis and reverses the X-axis, each with its static member.
  - `Rect2D` `PointsXY_CCW`, `PointsXY_CW`, `PointsXYLooped_CCW` and `PointsXYLooped_CW` and their static members lose the underscore: `PointsXYCCW`, `PointsXYCW`, `PointsXYLoopedCCW` and `PointsXYLoopedCW`.
  - `Matrix.transformXYZ` is now `Matrix.transformPntXYZ`, like on `RigidMatrix`. `Matrix.createFromColumnMajorArray` and `createFromRowMajorArray` are now `createFromArrayByColumns` and `createFromArrayByRows`, to match `ToArrayByColumns` and `ToArrayByRows`.
  - The record fields of `Similarity2D.ObjectToCheck` and `Similarity2D.GroupInsideObjectToCheck` are PascalCase: `Extent` (formerly `extend`), `Groups`, `Category`, `BRect` and `Points`.
- **Breaking:** `XLine2D.isWithinRanges` and `tryIntersectInRanges` take the four range parameters first and the lines last, like `XLine3D.isWithinRanges` and the curried `XLine2D.tryIntersectInRangeA`. The raw kernel `XLineXYZ.isWithinRanges` takes the coordinates first and `maxSkewDistance` and the ranges last, like the other kernels.
- **Breaking:** `closestParameters` of `XLine2D`, `XLine3D`, `XLineXY` and `XLineXYZ` return a plain tuple `float * float` instead of a struct tuple, like all other public members.
- **Breaking:** `Polyline3D.tryFindSelfIntersection` and `Polyline3D.findAllSelfIntersections` are now curried and take only the polyline. Their tupled forms with the optional `maxSkewDistance` are now `tryFindSelfIntersectionCustom` and `findAllSelfIntersectionsCustom`.
- The helpers that are public only because inline members call them are now hidden from IntelliSense with `[<EditorBrowsable(EditorBrowsableState.Never)>]`, and from the API tables. They still work as before. This covers the modules `EuclidCollectionUtilities.Arr`, `ResizeArr` and `IList`, the `ResizeArray` extension members `First`, `Second`, `Third`, `Last`, `SecondLast`, `ThirdLast`, `LastIndex`, `IsEmpty`, `Pop`, `PopAt`, `GetLooped` and `SetIdx`, and the `EuclidErrors` helpers `failRarr`, `failQuat`, `failRot`, `failRect2DOffsetEdge`, `failRect3DOffsetEdge`, `failTooFewPoly2D` and `failTooFewPoly3D`. `API-Table/ApiTable.fsx` now skips every member and module marked like this.

### Fixed
- `Box.createFromPlaneAndPoints` and `Box.createFromDirsAndPoints` skipped the first point, so the resulting box did not always contain it.
- `Tria3D.offsetVar`, now `tryOffsetPntVar`, returned a wrong point: it moved along the offset normal instead of along the previous segment to reach the intersection of the two offset lines.
- `Polyline2D.equalsTol` and `Polyline3D.equalsTol`, now `equalsWithin`, considered a NaN coordinate equal to any value. Now a NaN coordinate is never equal, like in `Pnt.equalsWithin` and all other `equalsWithin` members. The same instance is still always equal to itself.
- The exceptions of `XLine3D.intersectCone`, now `classifyConeIntersection`, showed `%g` and `%O` placeholders instead of the actual values.
- The 3D polyline offsets failed on closed polylines where no point turns by more than the collinear threshold of 2.5 degrees, like a finely sampled circle, and offset finely sampled open arcs along a single direction. A teardrop, with just one sharp corner, failed too. Now such curves get corners at least every 2.5 degrees of turning, see Changed, and `Offset3D.getOffsetDirections` derives every direction from the reference normal only if no point is a corner, like on a straight polyline. On a straight polyline the perpendicular offset went along the reference normal instead of perpendicular to the line, and a reference normal parallel to the line failed in `Vec.unitize`; it now fails with a clear message. The end points of an open polyline are now offset perpendicular to their own segment, not to the segment before the first corner.
- The variable 3D offsets `Polyline3D.offsetVariable`, `offsetVariableByNormal`, `Offset3D.offsetVariable`, `offsetVariableByNormal` and their `Custom` forms treated open polylines as closed and closed ones as open, and returned NaN or infinite points at the end points of open polylines and at the seam of closed ones. The seam now takes the in-plane distances of the first and last segment and the perpendicular distance of the first point. The count of the perpendicular distances was not checked: too few failed with an index error, and extra ones were ignored. `Offset3D.offsetVariableWithDirections` now also checks the count of the offset directions.
- `Offset3D.offset` and `Offset3D.offsetVariable` failed in `Vec.unitize` or with an index error if they could not compute the average normal, for example of collinear points or of an empty buffer. Now they fail with a clear message, like `Polyline3D.offset`. The messages of all four now say that the polygon through the points has no area, which also happens on an open S-curve, and point to the `ByNormal` forms.
- In the 3D offsets, a finely sampled arc between two sharp corners, like a half circle closed by its diameter, became a straight line, because each of its points turned by less than 2.5 degrees. A finely sampled planar curve with an approximate reference normal was offset out of its plane.
- The side of a 3D offset at bends in perpendicular planes, like on a route along X, then Y, then Z, depended on rounding, so rotating the polyline by a tiny angle could flip it.
- The constant 3D offset and the variable one with equal distances gave different points at a collinear point between corners in different planes, and neither kept the offset distances there.
- In the variable 3D offsets, a collinear point between two segments of the same distance, next to collinear points with different distances, was not at that distance, and `Proportional` and `Project` gave other points than in 2D. A teardrop with a different distance on every segment of its arc failed with an error about a line that is too short.
- The constant 3D offsets of an almost closed polyline, with a gap below 1e-6 between its first and last point, were not exactly closed. Now the last point is the first point, like in 2D and in the variable 3D offsets.
- The 3D offsets that compute the average normal failed on small polylines, like a square of 0.005 units, as having no area. They now fail if the average normal is shorter than 1e-6, like `Polyline3D.AverageNormal`, instead of 1e-4.
- In the variable 3D offsets, `VarDistParallel.Fail`, the default, failed at every collinear point, even where both segments have the same in-plane distance, and `VarDistParallel.Skip` removed all collinear points. Now such points are placed on the offset line, and `varDistParallelBehavior` only applies where the two distances differ, like in 2D. A straight polyline with different distances returned infinite points. `Skip` at the seam of a closed polyline left it open.

### Removed
- **Breaking:** Removed all obsolete API members, operators and compatibility types/modules (`Points`, `Loop` and `Topology`), except unsafe public constructors required for inlining. Use the documented replacements. Removed their compatibility tests and updated manual test scripts.
- **Breaking:** Removed the in-place variants of `Polyline2D` and `Polyline3D`, since the instance members without the suffix now mutate in place: `ReverseInPlace` (now `Reverse`), `reverseInPlace`, `CloseInPlace` (now `Close`), `closeInPlace`, `Polyline2D.ensureClockwiseInPlace` (now `EnsureClockwise`), `Polyline2D.ensureCounterClockwiseInPlace` (now `EnsureCounterClockwise`), `Polyline3D.ensureClockwiseInPlaceIn2D` (now `EnsureClockwiseIn2D`) and `Polyline3D.ensureCounterClockwiseInPlaceIn2D` (now `EnsureCounterClockwiseIn2D`). Also removed the obsolete `CloseIfOpen` and `Polyline3D.closeIfOpen`.
- **Breaking:** Removed `Offset3D.getCollinearNeighbors` and `Offset3D.CollinearPoint`, since every point now has its own offset direction. `Offset3D.setOffCornerVar` is now internal, like `Offset2D.setOffCornerVar3`.
- **Breaking:** `Offset2D.toStringXYs` is now internal. It only formats coordinate buffers for error messages: `Offset2D.makeOffsetDirections` and now also `Offset3D.getSegmentUnitVectors` print the whole polyline when they fail on duplicate points.
- **Breaking:** Removed the point-and-vector forms of `XLine2D` and `XLine3D`: every `…FromPtsAndVcs` and `…FromPntsAndVecs` member, and the `…Custom` overloads that take two points and two vectors. Pass two `Line2D` or `Line3D` instead, built with `Line2D.createFromPtAndVc` or `Line3D.createFromPntAndVec`, or call the raw kernels in `XLineXY` and `XLineXYZ`.
- **Breaking:** Removed the aliases that gave a second name to the same result. Use the remaining name:
  - `Line2D` and `Line3D`: `Direction`, `direction`, `Tangent` and `tangent` are removed, use `Vector` and `vector`. All of them return the full-length vector. The unit vector is `UnitTangent`.
  - `Line2D` and `Line3D`: `Segment` and `segment` are removed, use `SubLine` and `subLine`. The static `reverse` is removed, use `reversed` or the instance member `Reversed`.
  - `Line2D` and `Line3D`: the `IsNormalTo` family is removed, use the `IsPerpendicularTo` family, as on the vector types. `IsNormalTo` (three overloads) and `isNormalTo` become `IsPerpendicularTo` and `isPerpendicularTo`, `isNormalToVc` and `isNormalToVec` become `isPerpendicularToVc` and `isPerpendicularToVec`, and `isNormalToUnitVc` and `isNormalToUnitVec` become `isPerpendicularToUnitVc` and `isPerpendicularToUnitVec`.
  - `Line2D` and `Line3D`: `isParallelTo'`, `isNotParallelTo'`, `isPerpendicularTo'` and `isNormalTo'` are removed. They had a fixed tolerance and returned FALSE on zero-length lines. Use `isParallelTo Tangent.``0.25```, `isNotParallelTo` and `isPerpendicularTo Tangent.``89.75```, which fail on lines shorter than 1e-12, or the `…Fast` members.
  - `Pt.angleInCorner` and `Pnt.angleInCorner` are removed, use `Pt.angle180Pts` and `Pnt.angle180Pnts`.
  - `Points2D.closestOfTwo` and `Points3D.closestOfTwo` are removed, use `Pt.closestOfTwo` and `Pnt.closestOfTwo`.
  - `Vec.flipToPointUp` and `UnitVec.flipToPointUp` are removed, use `orientUp`.
  - `UnitVc.withLength` and `UnitVec.withLength` are removed, use `scale`. `Vc.withLength` and `Vec.withLength` stay.
  - `isParallelWithin`, `isNotParallelWithin`, `isAngleBelow` and `isAngleAbove` of `Vc`, `Vec`, `UnitVc` and `UnitVec` are removed. Use `isParallelTo` instead of `isParallelWithin` and `isParallelAndOrientedTo` instead of `isAngleBelow`, they give the same results. Use `not (isParallelTo …)` instead of `isNotParallelWithin` and `not (isParallelAndOrientedTo …)` instead of `isAngleAbove`. These only differ for a cosine exactly at the threshold, or a NaN.
  - `PPlane.translateBy` is removed, use `PPlane.move`.
  - `NPlane.areCoincident a b` is removed, use `a.IsCoincidentTo b` or `NPlane.isCoincidentTo 1e-6 Cosine.``0.25`` a b`. `NPlane.angleTo` is removed, use `NPlane.angle90ToPlane`.
- **Breaking:** Removed `EuclidErrors.failObsoleteV20`, which nothing used.

- `BBox.Expand(x, y, z)` and `BBox.ExpandSafe(x, y, z)` have been removed. Use `BBox.ExpandXYZ` and `BBox.ExpandClampedXYZ`, which match `BRect.ExpandXY` and `BRect.ExpandClampedXY`. `BBox.Expand(dist)` keeps its name, and `BBox.ExpandSafe(dist)` is now `BBox.ExpandClamped(dist)`.
- `FreeBox.Points` and the static `FreeBox.points` have been removed. Since `FreeBox` stores a flat array of 24 floats, these point accessors returned a copy. Use `FreeBox.AsPoints` for the 8 corner points, or `FreeBox.XYZs` for the live buffer.
- Functions that take or return a 3D point are renamed from `Pt` to `Pnt`, to match the `Pnt` type. The old names have been removed: `Pnt.midPt` is now `Pnt.midPnt`, `Pnt.anglePiPts` is now `Pnt.anglePiPnts`, `Pnt.angle180Pts` is now `Pnt.angle180Pnts`, `Pnt.normalOf3Pts` is now `Pnt.normalOf3Pnts`, `Pnt.distPt` is now `Pnt.distPnt`, `Pnt.divPt` is now `Pnt.divPnt`, `Line3D.lengthToPtOnLine` is now `Line3D.lengthToPntOnLine` and `Polyline3D.createFromPts` is now `Polyline3D.createFromPnts`. The 2D functions on `Pt` keep their names. The indexed point accessors of polylines and boxes say `Point` in 2D and 3D, see Changed.
- The rotate members are renamed to the new grammar. The old names have been removed: `rotateBy` and `RotateBy` of `Pt`, `Vc` and `UnitVc` are now `rotate` and `Rotate`. `Pt.rotateWithCenterBy` is now `Pt.rotateAround`, and `Pt.rotateWithCenter`, which takes degrees, is now `Pt.rotateDegreesAround`. `rotateWithCenter` and `RotateWithCenter` are now `rotateAround` and `RotateAround` on `Pnt`, `Line2D`, `Line3D`, `Rect2D`, `Rect3D`, `Box`, `FreeBox`, `Polyline2D` and `Polyline3D`. The new `RotateAround` is curried: `ln.RotateAround cen r` instead of `ln.RotateWithCenter(cen, r)`.
- The equality members are renamed, so that each name says if it uses a tolerance. The old names have been removed: `equals tol` is now `equalsWithin tol` and `notEquals tol` is now `notEqualsWithin tol` on `Pt`, `Pnt`, `Vc`, `Vec`, `UnitVc`, `UnitVec`, `Line2D`, `Line3D`, `PPlane`, `NPlane`, `BRect`, `BBox`, `Rect2D`, `Rect3D`, `Box`, `Matrix`, `RigidMatrix`, `Quaternion` and `Rotation2D`, as far as each type has them. `Polyline2D.equalsTol` and `Polyline3D.equalsTol` are now `equalsWithin`, and their exact `equals` is now `equalsExact`. `Quaternion.equalsRotation` is now `Quaternion.equalsRotationWithin`. The tolerance still applies to each coordinate separately, not to the Euclidean distance. Use `equalsExact` instead of a tolerance of 0.0.
- The members of `XLine2D`, `XLine3D`, `XLineXY` and `XLineXYZ` that return a discriminated union are renamed from `get…` to `classify…`. The old names have been removed: `getIntersection`, `getIntersectionParam`, `getRayIntersection`, `getRayIntersectionParam`, `getRayClosestParam`, `getClosestParameters`, `getClosestPoints` and `getEndsTouching` are now `classifyIntersection`, `classifyIntersectionParam`, `classifyRayIntersection`, `classifyRayIntersectionParam`, `classifyRayClosestParam`, `classifyClosestParameters`, `classifyClosestPoints` and `classifyEndsTouching`. `XLine3D.intersectCone` is now `XLine3D.classifyConeIntersection`.

## [0.52.0] - 2026-10-10
### Added
- Added `with`-prefixed replacements for all members that had a `set` prefix but returned a new value instead of mutating: `Line2D.withStart/withFrom/withEnd/withTo`, `Line3D.withStart/withFrom/withEnd/withTo`, `PPlane.withOrigin/withOriginX/withOriginY/withOriginZ`, and `Quaternion.WithAngleInRadians/WithAngleInDegrees` (plus the static `withAngleInRadians`/`withAngleInDegrees`).
- Added `Box.DoesIntersectPlane` and `Box.IntersectPlane`, plus `BBox.DoesIntersectPlane` and `BBox.IntersectPlane`, and their static counterparts, to test for and get the intersection polygon points of a box with an `NPlane`.
- Added `Box.tryGetBoxBetween` and `Box.getBoxBetween` to get the box filling the gap between two aligned boxes.
- Added `Box.areBoxesAligned`, `Box.getBoxesAlignment`, and `Box.failIfBoxesNotAlignedTo` to check if the axes of two boxes are parallel and equally oriented.
- Added `Box.withSizeX`, `Box.withSizeY`, `Box.withSizeZ`, and `Box.withOrigin`.
- Added `Matrix.createPerspectiveAlongNegZ` and `Matrix.createPerspectiveAlongPosY` for perspective cameras looking along -Z with +Y up, or +Y with +Z up, respectively.
- Added `Matrix.createLookAt` and `Matrix.createPerspectiveLookAt` for cameras with an arbitrary position, target, and preferred up vector.
- Added `Matrix.createLookAtZUp` and `Matrix.createPerspectiveLookAtZUp` to keep world +Z up without camera roll while pitching toward the target. Vertical and nearly vertical views use world +Y as the fallback up direction.
- `Rect2D`, `Rect3D`, `BRect`, `Box`, `BBox`, and `FreeBox` now have a reverse-direction instance and static member for every named edge (e.g. `Edge10` next to `Edge01`, `Edge23` next to `Edge32`), so every edge can be addressed in either direction.
- Added `Line2D.pointAtDistanceFromEnd` and `Line3D.pointAtDistanceFromEnd`, finding a point at a given distance from the line end, going towards the start.
- Added `Polyline2D.checkForDuplicatePoints` and `Polyline3D.checkForDuplicatePoints`, which return the original polyline when unchanged or a cleaned polyline and reported duplicate points.
- Added `Polyline3D.TryPlane` and `Polyline3D.IsPlanar`, plus the static `tryPlane` and `isPlanar`, to get the `NPlane` of a planar Polyline3D within a tolerance.
- Added `Polyline3D.AveragePlane` and `Polyline3D.TryAveragePlane`, plus the static `averagePlane` and `tryAveragePlane`, to get the average `NPlane` of a Polyline3D even when its points are not planar.
- Added `Polyline3D.TryAverageNormal` and the static `tryAverageNormal`, returning `None` instead of failing where `AverageNormal` finds no normal.
- The unsafe internal constructors of `NPlane`, `PPlane`, `Box`, `BRect`, and `BBox`, and therefore all their `createUnchecked` members, now verify their input when compiled in DEBUG mode or with the `CHECKED_EUCLID` symbol defined. This covers unitized normals and axes, perpendicular and right-handed frames, `NaN` and `Infinity` values, and min values not being bigger than max values. The other unsafe constructors already did this.
- Documented the `CHECKED_EUCLID` compiler flag in the Readme.
- Added `Rect3D.translateLocalZ`, an alias of `Rect3D.offsetZ`, for naming consistency with `Box.translateLocalX/Y/Z` and `Rect3D.translateLocalX/Y`.

### Removed
- The obsolete numeric `Edge0`-`Edge11` instance members on `Box` and `FreeBox` (deprecated aliases for the endpoint-named edges) have been removed; `Edge10` is now used for the reverse of `Edge01` instead.
- `Polyline2D.iterSkipLast`, `Polyline2D.iterPtSkipLast`, `Polyline3D.iterSkipLast`, and `Polyline3D.iterPtSkipLast` have been removed.

### Changed
- The `System.Text.Json` converter types (e.g. `BBoxJsonConverter`) are now internal. Serialization with `System.Text.Json` works as before, since the types still reference their converters via attributes.
- Builds use the .NET SDK's built-in SourceLink instead of the `Microsoft.SourceLink.GitHub` package.
- `Polyline3D.AverageNormal` now fails if no normal can be found, instead of silently returning an almost zero length vector. This is the case if the Polyline3D has less than 3 points, if all points are in one line, if the cross products cancel each other out on a self intersecting shape, or if the Polyline3D is very small. Use `Polyline3D.TryAverageNormal` to get `None` instead of an exception.
- The `CHECK_EUCLID` compiler symbol was renamed to `CHECKED_EUCLID`.
- Pinned the `System.Text.Json` package reference (net472 only) to the lowest version providing the required APIs, `4.6.0`, instead of tracking latest, and excluded it from Dependabot version updates.
- Clarified the docstrings of `Box.MoveX/Y/Z`, `Rect2D.MoveX/Y`, and `Rect3D.MoveX/Y/Z` (instance and static) to state that they move along the **world** X/Y/Z axes, not the shape's own (possibly rotated) local axes. Use `translateLocalX/Y/Z` for local-axis moves.

### Deprecated
- All members with a `set` prefix that return a new value instead of mutating are obsolete, use the `with`-prefixed member of the same name instead. The `set` prefix suggested in-place mutation, which these never did. This affects `Pt.setX/setY`, `Pnt.setX/setY/setZ`, `Vc.setX/setY`, `Vec.setX/setY/setZ`, `Line2D.setStart/setFrom/setEnd/setTo`, `Line3D.setStart/setFrom/setEnd/setTo`, `PPlane.setOrigin/setOriginX/setOriginY/setOriginZ`, and `Quaternion.SetAngleInRadians/SetAngleInDegrees` (plus the static `setAngleInRadians`/`setAngleInDegrees`). The genuinely mutating `Set` members on `Polyline2D`, `Polyline3D`, `FreeBox`, and `ResizeArr` are unchanged.
- `Matrix.createPerspective` is obsolete. Use `Matrix.createPerspectiveAlongNegZ` instead; the old name remains a compatibility alias with the same projection behavior.
- `Box.translate`, `Rect2D.translate`, `Rect3D.translate`, and `PPlane.translate` are obsolete. They were plain aliases for `.move` (a world-space vector translation), which is ambiguous alongside the local-axis `translateLocalX/Y/Z` members on the same types. Use `.move` (or `PPlane.translateBy`) for a world-space vector, or `.translateLocalX/Y/Z` to move along the shape's own axes.

### Fixed
- Packaging: the Fable source files are now packed from the Src folder instead of the repository root, so the package no longer ships test sources or generated obj files.
- `XLineXY.sqDistance` and `XLineXYZ.sqDistance` (and the 2D and 3D line distance functions built on them) now return the correct squared distance for nearly parallel segments, where numeric cancellation could give a wrong result.
- `AsFSharpCode` of all types now formats floats with the invariant culture and round-trip precision, so the generated code compiles and recreates the exact values on any system locale.

## [0.51.0] - 2026-07-28
### Added
- Native `System.Text.Json` support for every Euclid type. (Newtonsoft.Json is already supported.)
- Checked `create` functions for `Rotation2D`, `PPlane`, and `Box`.
- JSON tests for deserialization and serialization.

### Changed
- `JsonConverter.Read` implementations use checked constructors and reject invalid unit vectors, rotations, quaternions, planes, rectangles, boxes, bounds, and matrices instead of constructing them unchecked.

## [0.50.0] - 2026-07-12
### Added
- Axis-aligned bounds are now first-class conversion and intersection types:
  - `BBox` has `AsBox`, `GetPoint`, `GetEdge`, `GetFace`, named faces, `Faces`, `IntersectRay`/`intersectRay`, `createFromRect3D`, and `createFromBox`.
  - `BRect` has `AsRect2D`, `IntersectRay`, `intersectRay`, `createFromRect2D`, and `createFromRect3D`.
  - `Box` has `createFromBounds`, `GetPoint`, `GetEdge`, and `GetFace`; `Rect2D` has `createFromBounds`, ray intersection, and finite-line clipping.
- `Box` and `FreeBox` edges can be addressed by endpoint names (`Edge01`, `Edge12`, ... `Edge37`), with matching static members. The old numeric `Edge0`-`Edge11` instance members remain as obsolete aliases.
- `Rect3D.ClosestParameters` and `ClosestPoint`, plus static counterparts.
- `Line2D` and `Line3D` now expose `Start`/`End` aliases and static `setFrom`/`setTo` helpers. `Line2D.intersectRays` returns the unchecked intersection of two non-parallel infinite rays.
- `Tria3D.intersectRay`, `intersectRayXYZ`, and the allocation-free `intersectTriaVectorsWithRay` return the intersection parameter of an infinite line with a triangle.
- Curried `setX`/`setY`/`setZ` helpers for points and vectors, and optimized `ResizeArr.getIdx`/`setIdx` helpers for Fable.
- Missing 2D/3D conversion members: `Vec.AsPt`, `UnitVec.AsPt`, `UnitVec.AsUnitVc` and `Pnt.AsVc`.
- `Points2D.center`, mirroring `Points3D.center`.
- `Rect2D` instance members `Move`, `MoveX`, `MoveY`, `Rotate` and `RotateWithCenter`, plus static `moveX` and `moveY`, mirroring `Rect3D`.
- `Line3D.isCoincidentAndOpposingToFast` static, mirroring `Line2D`.
- `BRect.Edges` and `BRect.edges` returning all 4 edges, mirroring `BBox.Edges`.
- Added `PPlane.asFSharpCode`, `FreeBox.edges`, `RigidMatrix.isIdentity`, and `Rect3D.pointsXYZLooped` static counterparts.

### Changed
- Intersection APIs now consistently use `voption` where absence is expected. This includes the `XLine2D`/`XLine3D` `try*` APIs, line extension intersections, plane intersections, `Box.IntersectRay`, `Rect3D.intersectRay`/`intersectLine`, and `Tria3D.intersectLine`.
- `XLine2D` and `XLine3D` were reorganized: raw coordinate implementations live in the `XLineXY` and `XLineXYZ` modules, while the public types provide point/vector and `Line2D`/`Line3D` overloads. `XLine2D.closestParameters` now returns a struct tuple.
- Plane naming and intersection results were harmonized:
  - `DistanceToPt*` and `PlaneAtClPt` are now `DistanceToPnt*` and `PlaneAtClPnt` on `NPlane` and `PPlane`.
  - `PPlane.EvaluateAt` now takes two in-plane coordinates; the three-coordinate form is `EvaluateAtXYZ`.
  - `NPlane.intersectRay`, `PPlane.intersectRay`, and `Rect3D.intersectRay` return a line parameter. Finite `intersectLine` methods return the intersection point.
- Bounds conversions now live on the target type: use `BBox.createFromBox`/`createFromRect3D` and `BRect.createFromRect2D`/`createFromRect3D`. The old source-type members remain only as obsolete tuple-returning compatibility helpers.
- `RigidMatrix.Matrix` was renamed to `ToMatrix`. `Quaternion.createFromDegree` was renamed to `createFromDegrees`; the singular form remains obsolete.
- Corrected the public spelling `Colinear` to `Collinear`, including `Polyline2D.removeDuplicateAndCollinearPoints`, `Polyline3D.removeDuplicateAndCollinearPoints`, and offset internals.
- `Line3D.createFromLine2DwithZ` was renamed to `createFromLine2DWithZ`.
- Standardized invalid-point checks and squared-distance naming with `Pt.IsInvalid`/`Pt.isInvalid`, `Pnt.IsInvalid`/`Pnt.isInvalid`, and `Pnt.SqDistanceInXYFromOrigin`/`Pnt.sqDistanceInXYFromOrigin`. The previous misspelled or inconsistent names remain as obsolete aliases.
- Corrected the public spelling `Matrix.createFromColumMajorArray` to `createFromColumnMajorArray`; the misspelled name remains as an obsolete alias.
- `BBox.Union(Pnt)` is now `BBox.UnionPnt` and static `BBox.unionPt` is now `unionPnt`, matching `BRect.UnionPt`/`unionPt`; the old names remain as obsolete aliases.
- `Line2D` and `Line3D` squared point distances now use To-naming: `SqDistanceToPt`/`SqDistanceToXY` and `SqDistanceToPnt`/`SqDistanceToXYZ` replace the `SqDistanceFrom*` forms, which remain as obsolete aliases.
- `Rect2D.PointsXYLoopedCCW`/`PointsXYLoopedCW` are now `PointsXYLooped_CCW`/`PointsXYLooped_CW` (with matching statics), consistent with `PointsXY_CCW`; the old names remain as obsolete aliases.
- Removed duplicate static members that were defined on both the `Line2D`/`Line3D` types and their extension modules; the extension-module versions remain. `Line2D.Direction`, `Tangent` and `UnitTangent` are now extension members, like on `Line3D`.
- Unified the spelling of the optional `varDistParallelBehavior` parameter of `Polyline3D` offsets to match `Polyline2D`.
- Renamed the misleading `Rect3D.PointsXY`/`pointsXY` and `PointsLoopedXY` coordinate-buffer APIs to `PointsXYZ`/`pointsXYZ` and `PointsXYZLooped`/`pointsXYZLooped`; the old names remain as obsolete aliases.
- `Format.rarr` and `Format.iList` are now internal implementation helpers.
- Basic `Line3D` static helpers are declared in `AutoOpenLine3D`, consistently with `AutoOpenLine2D`.

### Fixed
- Reworked 2D and 3D line relationships so intersection, closest-point, closest-parameter, overlap, and squared-distance results are invariant under line order and direction. This also fixes near-parallel, anti-parallel, perpendicular, overlapping, and zero-length cases.
- Corrected the 3D closest-line Lagrange numerators for oblique coplanar and skew lines.
- `Tria3D.intersectLine` now uses a two-sided Moller-Trumbore test, is independent of triangle vertex order, and correctly distinguishes a finite segment from its infinite ray.
- `Polyline2D` and `Polyline3D` offsetting now handles straight runs and intermediate collinear points without losing points or changing round-trip geometry.
- Rectangle and box ray intersections now handle rays on faces or edges, corner grazing, rays starting inside, parallel slabs, and zero-length rays consistently.
- `Line2D.lengthToPtOnLine` and `Line3D.lengthToPtOnLine` now return the signed projected distance from the line start, including points before or beyond the segment.
- Audited and corrected the generated API documentation: counterpart summaries consistently describe their shared behavior without requiring explicit “Same as ...” wording, value-option results use `ValueSome`/`ValueNone`, orientation wording consistently uses “counter-clockwise”, and stale type names, parameter names, grammar, and spelling were corrected.
- Corrected copy-paste doc comments: `Rect3D.Yaxis` and `Rect3D.xAxis` described the wrong axis; `Rect3D.isValid`/`hasArea` statics now cross-reference each other; removed doubled words in `Polyline2D.mapiPt`/`iteriPt` docs.
- Corrected and completed API documentation for matrix fields, record fields, containment behavior, box faces, scaling, axes, coordinate buffers, and assorted spelling and grammar issues.

### Removed
- The obsolete `Intersect` module and its `lineTriangle`/`lineCone` helpers.
- Obsolete `Vc.intersection` and `UnitVc.intersection` helpers, redundant `NPlane.distToPt*` aliases, obsolete infinite `Rect3D` intersection aliases, and static `toString` helpers on bounds/box/rectangle types.

## [0.42.0] - 2026-06-20
### Added
- XY/XYZ coordinate overloads for point-taking members that return a `float` or `bool`, each with a curried static counterpart. The original `Pt`/`Pnt` members now delegate to these:
  - `Box.ContainsXYZ`, `Rect2D.ContainsXY`, `Rect3D.ContainsXY`/`ContainsXYZ`, `BBox.ContainsXYZ`, `BRect.ContainsXY`.
  - `Line2D`: `ClosestParameterXY`, `RayClosestParameterXY`, `DistanceToXY`, `SqDistanceFromXY`, `DistanceRayXY`, `SqDistanceRayXY`, `IsXYOnLeft`, `IsXYOnRight`.
  - `Line3D`: `ClosestParameterXYZ`, `RayClosestParameterXYZ`, `DistanceToXYZ`, `SqDistanceFromXYZ`, `DistanceRayXYZ`, `SqDistanceRayXYZ`.
  - `Polyline2D`: `ClosestParameterXY`, `DistanceToXY`, `ContainsXY`, `SignedDistanceToXY`.
  - `Polyline3D`: `ClosestParameterXYZ`, `DistanceToXYZ`.
  - `NPlane` and `PPlane`: `DistanceToXYZ` and `DistanceToXYZSigned`.
- `FreeBox` now has `Points`, the corner accessors `Pt0`–`Pt7`, `SetPt`, the `Edges` array and `Edge0`–`Edge11`, and a `ToString` with ASCII art.
- `Rect3D.PointsXY` and `Rect3D.PointsLoopedXY` returning the corner coordinates as interlaced float `ResizeArray`s.
### Changed
- `Box`, `NPlane` and `PPlane` now store their components as individual floats internally (like `Rect2D`/`Rect3D` since 0.30.0). The float fields (e.g. `OriginX`, `XaxisX`, `NormalX`) are public, and `Origin`, `Xaxis`/`Normal` etc. are now computed members.
- `Box.createUnchecked` now takes 12 floats instead of point/vector tuples; the point/vector form is now `Box.createUncheckedVec`. Likewise `NPlane.createUnchecked` takes 6 floats with the point/vector form moved to `NPlane.createUncheckedVec`, and `PPlane.createUncheckedXYZ` was renamed to `PPlane.createUnchecked` (floats) with the point/vector form now `PPlane.createUncheckedVec`.
- `Box.yaxisUnit` / `zaxisUnit` static accessors renamed to `yAxisUnit` / `zAxisUnit` for naming consistency. New `Box.origin`, `xAxis`, `yAxis`, `zAxis` static accessors were added.
- `Rect3D.xaxis` / `yaxis` static accessors renamed to `xAxis` / `yAxis`; the parameter name in the `Rect3D` line/ray intersection members is now `r` instead of `pl`.

## [0.41.0] - 2026-06-16
### Added
- `Polyline2D` and `Polyline3D` now have `tryFind`, `tryFindLast`, `tryFindIndex`, and `tryFindLastIndex` point-search helpers.
`iterSkipLast` and `iterPtSkipLast` point iteration helpers.
`iterSegments` and `iterLineSegments` segment iteration helpers.
- `Rect2D` and `Rect3D` now has `iterPointsCCW`, `iterPointsLoopedCCW`, `iterPointsCW`, and `iterPointsLoopedCW` corner iteration helpers.
- `distanceToXY` and `distanceToXYZ` functions on `Pt` and `Pnt`

## [0.40.0] - 2026-01-13
### Fixed
- `Polyline2D.SegmentVectorsXY` and `Polyline3D.SegmentVectorsXYZ` no longer throw on an empty polyline (negative ResizeArray capacity).
- `Polyline2D.close`, `Polyline3D.close`, `Polyline2D.IsAlmostClosed` and `Polyline3D.IsAlmostClosed` now work with 0.0 tolerance on exactly closed polylines (tolerance comparison was strict less-than).
- `removeDuplicatePoints` on `Polyline2D` and `Polyline3D` keeps the first point when all points collapse into one duplicate cluster, instead of replacing it with the last point.
- The angle tolerance range error messages of `removeDuplicateAndColinearPoints` now report degrees (previously printed radians labeled as degrees).
- `Polyline2D.offsetVar` error messages now name offsetVar instead of offset.
- `Polyline3D.offsetVar` now checks for at least 2 points before computing the average normal, like `Polyline3D.offset`; the colinear-points error messages of `offset` and `offsetVar` now include the polyline (previously ended in a dangling colon).
- Several `Polyline2D` and `Polyline3D` docstring corrections: `SetPoint` no longer claims to keep closed polylines closed (it never did, use `SetPointXYClosed`), the parameter domain of the static `evaluateAt`/`closestParameter` ends at points.Count - 1.0 (not point count), `subPolyline` documents its actual snapping behavior, stale `Offset2D.UTurnBehavior`/`VarDistParallelBehavior` type names, and typos.
- `Polyline2D.tryFindSelfIntersection` now returns segment indices instead of flat ResizeArray indices.
- `Polyline3D.SignedAreaIn2D` now returns the actual projected signed area instead of double the area.
- `Polyline3D` helper and tolerance inconsistencies: `setPointXYZ` is curried like the 2D setter, `CloseInPlace` works with 0.0 tolerance, XY member creation uses Z=0, XYZ member creation helpers were added, and duplicate-point removal now uses distance tolerance while preserving the endpoint.
- `Rect2D` and `Rect3D`: the perpendicularity check in `createFromVectors` and the internal constructor now scales with the axis lengths, so large but valid rectangles are no longer falsely rejected.
- `Rect2D.fitToPoints`: corrected the misleading "Vc.Unitized" text in the too-short-axis exception messages.
- corrected several `Rect3D` docstrings that mentioned "2D rectangle" and wrong grid/subdivision rounding factors.
### Changed
- `Polyline3D.removeColinearAndDuplicatePoints` renamed to `removeDuplicateAndColinearPoints` for naming consistency with `Polyline2D`. The old name was removed.
- `Polyline2D.close` and `Polyline3D.close` now require at least 3 points (was 2), matching `CloseInPlace`.
- `removeDuplicateAndColinearPoints` on `Polyline2D` and `Polyline3D` now raises a clear error when all points are within the distance tolerance of the first point (previously failed with an unhelpful zero-length-vector error or returned inconsistent results).
- `Polyline2D.SignedArea` now raises a named error on an empty polyline (previously an obscure index error).
- `Polyline2D.FindLabelPoint` now validates that the precision parameter is a positive number.
- `Polyline3D.equals` now compares points by Euclidean distance, matching `Polyline2D.equals`. Previously each axis was compared separately, which accepted point pairs up to sqrt(3) times the tolerance apart.
- `Polyline3D.ToString` now distinguishes open and closed polylines, like `Polyline2D.ToString`.
- `Polyline3D.SignedAreaIn2D` now raises a named error on an empty polyline instead of returning 0.0, matching `Polyline2D.SignedArea`.
- `Polyline3D.addXYZ` is now fully curried like `Polyline2D.addXY`. Previously the coordinates were a tuple: use `Polyline3D.addXYZ x y z pl` instead of `Polyline3D.addXYZ (x, y, z) pl`.
- `Polyline3D.offset'` now takes the in-plane offset distance first and the perpendicular offset distance second, matching the parameter order of `Polyline3D.offset`. The order was previously reversed; since both are floats, existing callers must swap their arguments.
- `Polyline3D.offsetVar` and `offsetVarWithRef`: the list parameter `inPlaneOffsetDistance` is renamed to `inPlaneOffsetDistances`, it was always a list with one distance per segment.
- `Rect3D.xaxisUnit` / `yAxisUnit` renamed to `Rect3D.xAxisUnit` / `yAxisUnit` for naming consistency with `Rect2D`. The old names remain as obsolete aliases.
- `Pnt.normalOf3Pts` now follows the library orientation convention (counter-clockwise points give a normal towards the viewer, e.g. +Z in the XY plane), matching `NPlane.createFrom3Points` and `Points3D.normalOfPoints`.
Previously it returned the negated normal. Callers relying on the old direction must negate the result.
- Angle helpers with a static (from, to) signature now take the arguments in natural order (first = from, second = to),
matching `angle2Pi`: `Vc.angleDiamond`, `UnitVc.angleDiamond`, `Vec.angleDiamondInXY`, `UnitVec.angleDiamondInXY`, `Pt.angle2PiTo`, `Pt.angle360To`, `Pnt.directionDiamondInXYTo`, `Pnt.angle2PiInXYTo` and `Pnt.angle360InXYTo`. The arguments were previously reversed; callers that compensated for the old order must swap their arguments.
- `Polyline2D.FindLablePoint` / `findLablePoint` renamed to `FindLabelPoint` / `findLabelPoint` (corrected spelling). The misspelled names remain as obsolete aliases.
- `moveX`/`moveY`/`moveZ` on `Vc`, `Vec`, `UnitVc` and `UnitVec` renamed to `addX`/`addY`/`addZ`: these are vector additions (a vector has no location to "move"), so the name now matches the "Points vs Vectors" semantic.
The move* names remain as obsolete aliases. The move* members on location types (`Pt`, `Pnt`, `Line`, `Rect`, `Box`, `Polyline`, ...) are unchanged.
- `Line2D.tryGetOverlap` now uses the same coincidence tolerance as `Line2D.tryIntersectOrOverlap`: parallel lines count as coincident when their perpendicular distance is below 1e-6 (1e-12 squared). Previously `tryGetOverlap` used a looser ~3.16e-5 (1e-9 squared).
- `XLine3D.intersectCone` more result cases and better docstring.

### Removed
- Vec.rotateWithCenter and UnitVec.rotateWithCenter: rotating a vector (which is only a direction with magnitude, not a location) around a center point is not a valid operation. Both members were unused. See the "Points vs Vectors" section in README.md.
- Points.cullDuplicatePointsInSeq, use Polyline.removeDuplicatePoints instead

### Added
- Polyline2D.tryFindSelfIntersection optimized

## [0.30.1] - 2026-03-24
### Fixed
- Polyline2D.area doesn't fail on open polylines anymore.
- wrong point count when offset distance is 0.0
- fix close in place with 0.0 tolerance.
- Polyline2D.tryFindSelfIntersection no longer reports adjacent segments as a self intersection: the shared closure vertex of a closed Polyline2D and the corner of an open 3-point Polyline2D are no longer false positives. It also returns None instead of throwing for Polylines with fewer than 3 points.

## [0.30.0] - 2026-03-23
### Added
- add a static member for every instance member
### Changed
- naming consistency , some members marked obsolete and renamed to have more consistent naming
- Polyline2D and 3D use a ResizeArray<float>  of interlaced x0, y0, z0, x1, y1, z1, ... internally , instead of ResizeArray<Pnt>
- Rect2D and 3D use just 6 (or 9) floats instead of 3  points or vectors internally.

## [0.20.0] - 2026-02-08
### Added
- improved docstring
- XLine2D.tryIntersectRay
- RayClosestPoints

## [0.20.0-beta3] - 2026-01-24
### Changed
- renamed lineLineClosedParameters to closestParameters

## [0.20.0-beta2] - 2026-01-23
### Changed
- Deprecate Loop module,
- Make sure all renamed modules and functions have proper deprecation messages
### Added
- Tests for deprecated functions and modules to ensure they still work
- Add more Tests


## [0.20.0-beta1] - 2026-01-17
### Changed
- Reimplement Polyline2D and 3D offsetting more efficiently and with error correction in Offset2D and Offset3D modules
- New XLine2D and XLine3D modules for Line to Line intersections and relationships. deprecate LineIntersectionTypes
- Split Topology module into Topology2D and Topology3D
- Deprecate Points module, use new Tria2D, Tria3D, and Points2D and Points3D for PointClouds instead
### Added
- Polylabel algorithm for finding pole of inaccessibility in polygons.

## [0.16.0] - 2025-06-29
### Added
- more methods for Polyline
### Changed
- Polyline is no longer a struct
### Fixed
- edge case bug in BBox.Contains

## [0.15.0] - 2025-06-14
### Added
- FreeBox type
- Matrix tests
- add Polyline.Segment
- add Scale and ScaleOn methods
### Changed
- args for Box.createFromRect2D are curried now
- Matrix rewrite

## [0.14.0] - 2025-05-24
### Added
- expand relative for Boxes and Rects
- line on line projection
- close Polylines
- add move and translate where missing
- add scale functions
- zero length edge queries for Boxes and Rects
- getting edges of Box
### Fixed
- fix Line3D.ExtendRel error cases

## [0.13.0] - 2024-03-15
### Fixed
- bug in finite line intersection
### Changed
- Rename Plane to NPlane
### Added
- don't offset on zero distance
- lines touching check functions
- more precomputed Cosine values
- more ways to do Dot and Cross products
- add notEquals functions
- docs generation via FsFormatting library

## [0.12.0] - 2024-11-27
### Added
- add AreaSquared on Rects and Boxes
- allow negative offsets in Rect.Offset
- add BoundingBox for Rects and Boxes

## [0.11.1] - 2024-10-01
### Fixed
- fix Polyline2D.Area

## [0.11.0] - 2024-09-25
### Added
- add Box and Rect.contains Pt
### Fixed
- fix bad tolerance in Rect2D.tryCreateFrom3Points

## [0.10.0] - 2024-09-15
### Added
- add Line.divideEvery
- add Rect.createFromDirAndPoints
### Changed
- rename Width and Height to SizeX and SizeY for Rect and Box
- check TS build via Fable

## [0.9.0] - 2024-07-06
### Changed
- add suffix '90' to angle functions in Plane module
- improve precision of Pi literals
### Added
- include NaN check in isTiny functions

## [0.8.0] - 2024-05-02
### Fixed
- fix line splitting
### Changed
- rename Rect.create functions

## [0.7.0] - 2024-04-28
### Changed
- refactor offset
### Added
- add Topology sorting

## [0.6.1] - 2024-02-17
### Changed
- remove reflection form error messages for nicer Fable output
- rename Rect.Rotate to Rect.RotateOrientation
### Added
- add Rect.grid
### Fixed
- fix Rect.subdivide

## [0.5.0] - 2024-01-07
### Added
- allow equality checks to use zero tolerance
- better docstring
- add more angle calculation functions
- add rotateByQuarterCircle
- add ExtendRel functions for Lines
### Changed
- rename distanceFromPoint to distanceToPt
- use *** as operator for dot product, and matrix multiplication
- add splitting with gap to Lines and Rects

## [0.4.1] - 2023-12-02
### Fixed
- fix bug in rect.Edge23
### Added
- add BBox.createFromIList

## [0.4.0] - 2023-11-25
### Added
- add Line.withLengthFromMid
- add spherical interpolation (slerp) for vectors
### Changed
- rename isAngleLessThan functions
- rename Length to Width on Boxes and Rects
- rename Width to Height2D on Rects
- rename Width to Depth on Boxes
- add EdgeMethods on Rects and Boxes

## [0.3.0] - 2023-10-22
### Changed
- renamed OrthoMatrix to RigidMatrix
- ofXZY functions renamed to createFromMembersXYZ
### Added
- add DataMember Attributes for serialization
- add DivideByInt static members for Array.average and Array.sum for functions
### Fixed
- fixed typos, improve documentation

## [0.2.1] - 2023-02-26
### Fixed
- fix fable support

## [0.2.0] - 2023-02-04
### Added
- fable support
- improved xml documentation

## [0.1.0] - 2023-02-04
### Added
- first public release

[Unreleased]: https://github.com/goswinr/Euclid/compare/1.0.0-alpha4...HEAD
[1.0.0-alpha4]: https://github.com/goswinr/Euclid/compare/1.0.0-alpha3...1.0.0-alpha4
[1.0.0-alpha3]: https://github.com/goswinr/Euclid/compare/0.52.0...1.0.0-alpha3
[0.52.0]: https://github.com/goswinr/Euclid/compare/0.51.0...0.52.0
[0.51.0]: https://github.com/goswinr/Euclid/compare/0.50.0...0.51.0
[0.50.0]: https://github.com/goswinr/Euclid/compare/0.42.0...0.50.0
[0.42.0]: https://github.com/goswinr/Euclid/compare/0.41.0...0.42.0
[0.41.0]: https://github.com/goswinr/Euclid/compare/0.40.0...0.41.0
[0.40.0]: https://github.com/goswinr/Euclid/compare/0.30.1...0.40.0
[0.30.1]: https://github.com/goswinr/Euclid/compare/0.30.0...0.30.1
[0.30.0]: https://github.com/goswinr/Euclid/compare/0.20.0...0.30.0
[0.20.0]: https://github.com/goswinr/Euclid/compare/0.20.0-beta3...0.20.0
[0.20.0-beta3]: https://github.com/goswinr/Euclid/compare/0.20.0-beta2...0.20.0-beta3
[0.20.0-beta2]: https://github.com/goswinr/Euclid/compare/0.20.0-beta1...0.20.0-beta2
[0.20.0-beta1]: https://github.com/goswinr/Euclid/compare/0.16.0...0.20.0-beta1
[0.16.0]: https://github.com/goswinr/Euclid/compare/0.15.0...0.16.0
[0.15.0]: https://github.com/goswinr/Euclid/compare/0.14.0...0.15.0
[0.14.0]: https://github.com/goswinr/Euclid/compare/0.13.0...0.14.0
[0.13.0]: https://github.com/goswinr/Euclid/compare/0.12.0...0.13.0
[0.12.0]: https://github.com/goswinr/Euclid/compare/0.11.1...0.12.0
[0.11.1]: https://github.com/goswinr/Euclid/compare/0.11.0...0.11.1
[0.11.0]: https://github.com/goswinr/Euclid/compare/0.10.0...0.11.0
[0.10.0]: https://github.com/goswinr/Euclid/compare/0.9.0...0.10.0
[0.9.0]: https://github.com/goswinr/Euclid/compare/0.8.0...0.9.0
[0.8.0]: https://github.com/goswinr/Euclid/compare/0.7.0...0.8.0
[0.7.0]: https://github.com/goswinr/Euclid/compare/0.6.1...0.7.0
[0.6.1]: https://github.com/goswinr/Euclid/compare/0.5.0...0.6.1
[0.5.0]: https://github.com/goswinr/Euclid/compare/0.4.1...0.5.0
[0.4.1]: https://github.com/goswinr/Euclid/compare/0.4.0...0.4.1
[0.4.0]: https://github.com/goswinr/Euclid/compare/0.3.0...0.4.0
[0.3.0]: https://github.com/goswinr/Euclid/compare/0.2.1...0.3.0
[0.2.1]: https://github.com/goswinr/Euclid/compare/0.2.0...0.2.1
<!-- [0.2.0]: https://github.com/goswinr/Euclid/compare/0.1.0...0.2.0
[0.1.0]: https://github.com/goswinr/Euclid/releases/tag/0.1.0 -->
