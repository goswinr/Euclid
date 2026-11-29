# Euclid 2D and 3D API compared

All public 2D and 3D geometry types of Euclid, with their members and functions. Corresponding 2D and 3D types share one table.
The general utilities and helper types are in [ApiTableGeneral.md](ApiTableGeneral.md).

- Corresponding members share a row, also when their names differ, like `Pt.midPt` and `Pnt.midPnt`.
- `—` and a reason in italics mark a member that exists in one dimension only on purpose.
- There are no unexplained gaps: every member is paired or has a reason for its dimensional difference.
- Instance members and fields start with `_.`, e.g. `_.DistanceTo`.
- Static members are qualified with their type name. They are listed right below their instance counterpart,
  also when its name differs, like `Vc.areParallel` below `_.IsParallelTo`.
  The static members without an instance counterpart follow at the end of each table.
- A property shows only its type. `with get, set` marks a property that can be set. `?name` marks an optional parameter.

Generated from the sources by `API-Table/ApiTable.fsx`. Do not edit by hand.

## Contents

- [Vc / Vec](#vc--vec), 0 gaps
- [UnitVc / UnitVec](#unitvc--unitvec), 0 gaps
- [Pt / Pnt](#pt--pnt), 0 gaps
- [Rotation2D / Quaternion](#rotation2d--quaternion), 0 gaps
- [PPlane](#pplane)
- [Matrix](#matrix)
- [RigidMatrix](#rigidmatrix)
- [Line2D / Line3D](#line2d--line3d), 0 gaps
- [XLine2D.XRayParam / XLine3D.XRayParam](#xline2dxrayparam--xline3dxrayparam), 0 gaps
- [XLine2D.XRay / XLine3D.XRay](#xline2dxray--xline3dxray), 0 gaps
- [XLine2D.XParam / XLine3D.XParam](#xline2dxparam--xline3dxparam), 0 gaps
- [XLine2D.XPt / XLine3D.XPnt](#xline2dxpt--xline3dxpnt), 0 gaps
- [XLine2D.ClParams / XLine3D.ClParams](#xline2dclparams--xline3dclparams), 0 gaps
- [XLine2D.ClPts / XLine3D.ClPnts](#xline2dclpts--xline3dclpnts), 0 gaps
- [XLine2D.XEnds / XLine3D.XEnds](#xline2dxends--xline3dxends), 0 gaps
- [module XLineXY / module XLineXYZ](#module-xlinexy--module-xlinexyz), 0 gaps
- [XLine2D / XLine3D](#xline2d--xline3d), 0 gaps
- [XLine3D.XCone](#xline3dxcone)
- [MatrixDecomposition](#matrixdecomposition)
- [NPlane](#nplane)
- [Rect2D / Rect3D](#rect2d--rect3d), 0 gaps
- [Box](#box)
- [FreeBox](#freebox)
- [BRect / BBox](#brect--bbox), 0 gaps
- [Tria2D / Tria3D](#tria2d--tria3d), 0 gaps
- [Points2D / Points3D](#points2d--points3d), 0 gaps
- [module Offset2D / module Offset3D](#module-offset2d--module-offset3d), 0 gaps
- [Offset2D.UTurn](#offset2duturn)
- [Offset2D.VarDistParallel / Offset3D.VarDistParallel](#offset2dvardistparallel--offset3dvardistparallel), 0 gaps
- [Offset3D.OffsetDirection](#offset3doffsetdirection)
- [Polyline2D / Polyline3D](#polyline2d--polyline3d), 0 gaps
- [Topology2D / Topology3D](#topology2d--topology3d), 0 gaps
- [module Similarity2D](#module-similarity2d)
- [Similarity2D.GroupInsideObjectToCheck](#similarity2dgroupinsideobjecttocheck)
- [Similarity2D.ObjectToCheck](#similarity2dobjecttocheck)

## Vc / Vec

| Vc | Signature | Vec | Signature |
|:--|:--|:--|:--|
| `new` | `x: float * y: float -> Vc` | `new` | `x: float * y: float * z: float -> Vec` |
| `_.X` | `float` | `_.X` | `float` |
| `_.Y` | `float` | `_.Y` | `float` |
| — | *Z axis* | `_.Z` | `float` |
| `_.AngleDiamondTo` | `b: Vc -> float` | `_.AngleDiamondInXYTo` | `b: Vec -> float` |
| `Vc.angleDiamond` | `a: Vc -> b: Vc -> float` | `Vec.angleDiamondInXY` | `a: Vec -> b: Vec -> float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `_.AsPt` | `Pt` | `_.AsPnt` | `Pnt` |
| `Vc.asPt` | `v: Vc -> Pt` | `Vec.asPnt` | `v: Vec -> Pnt` |
| `_.AsPnt` | `Pnt` | `_.AsPt` | `Pt` |
| `Vc.asPnt` | `v: Vc -> Pnt` | `Vec.asPt` | `v: Vec -> Pt` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `_.AsVec` | `Vec` | `_.AsVc` | `Vc` |
| `Vc.asVec` | `v: Vc -> Vec` | `Vec.asVc` | `v: Vec -> Vc` |
| `_.Cross` | `b: Vc -> float` | `_.Cross` | `b: UnitVec -> Vec` |
| `_.Cross` | `b: UnitVc -> float` | `_.Cross` | `b: Vec -> Vec` |
| `Vc.cross` | `a: Vc * b: Vc -> float` | `Vec.cross` | `a: Vec * b: Vec -> Vec` |
| `Vc.cross` | `a: UnitVc * b: Vc -> float` | `Vec.cross` | `a: Vec * b: UnitVec -> Vec` |
| `Vc.cross` | `a: Vc * b: UnitVc -> float` | `Vec.cross` | `a: UnitVec * b: Vec -> Vec` |
| `_.Direction180` | `float` | `_.Direction180InXY` | `float` |
| `Vc.direction180` | `v: Vc -> float` | `Vec.direction180InXY` | `v: Vec -> float` |
| `_.Direction2Pi` | `float` | `_.Direction2PiInXY` | `float` |
| `Vc.direction2Pi` | `v: Vc -> float` | `Vec.direction2PiInXY` | `v: Vec -> float` |
| `_.Direction360` | `float` | `_.Direction360InXY` | `float` |
| `Vc.direction360` | `v: Vc -> float` | `Vec.direction360InXY` | `v: Vec -> float` |
| `_.DirectionDiamond` | `float` | `_.DirectionDiamondInXY` | `float` |
| `Vc.directionDiamond` | `a: Vc -> float` | `Vec.directionDiamondInXY` | `v: Vec -> float` |
| `_.DirectionPi` | `float` | `_.DirectionPiInXY` | `float` |
| `Vc.directionPi` | `v: Vc -> float` | `Vec.directionPiInXY` | `v: Vec -> float` |
| `_.Dot` | `b: Vc -> float` | `_.Dot` | `b: Vec -> float` |
| `_.Dot` | `b: UnitVc -> float` | `_.Dot` | `b: UnitVec -> float` |
| `Vc.dot` | `a: Vc -> b: Vc -> float` | `Vec.dot` | `a: Vec -> b: Vec -> float` |
| `_.Half` | `Vc` | `_.Half` | `Vec` |
| `Vc.half` | `v: Vc -> Vc` | `Vec.half` | `v: Vec -> Vec` |
| — | *vertical direction* | `_.IsHorizontal` | `bool` |
| — | *vertical direction* | `Vec.isHorizontal` | `v: Vec -> bool` |
| `_.IsNotZero` | `bool` | `_.IsNotZero` | `bool` |
| `Vc.isNotZero` | `v: Vc -> bool` | `Vec.isNotZero` | `v: Vec -> bool` |
| `_.IsOppositeOrientation` | `other: Vc -> bool` | `_.IsOppositeOrientation` | `other: Vec -> bool` |
| `_.IsOppositeOrientation` | `other: UnitVc -> bool` | `_.IsOppositeOrientation` | `other: UnitVec -> bool` |
| `Vc.isOppositeOrientation` | `v: Vc -> other: Vc -> bool` | `Vec.isOppositeOrientation` | `v: Vec -> other: Vec -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vc * ?minCosine: float<cosine> -> bool` | `_.IsParallelAndOrientedTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` | `_.IsParallelAndOrientedTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `Vc.areParallelAndOriented` | `minCosine: float<cosine> -> a: Vc -> b: Vc -> bool` | `Vec.areParallelAndOriented` | `minCosine: float<cosine> -> a: Vec -> b: Vec -> bool` |
| `Vc.isParallelAndOrientedToUnitVc` | `minCosine: float<cosine> -> other: UnitVc -> vector: Vc -> bool` | `Vec.isParallelAndOrientedToUnitVec` | `minCosine: float<cosine> -> b: UnitVec -> a: Vec -> bool` |
| `_.IsParallelTo` | `other: Vc * ?minCosine: float<cosine> -> bool` | `_.IsParallelTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` | `_.IsParallelTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `Vc.areParallel` | `minCosine: float<cosine> -> a: Vc -> b: Vc -> bool` | `Vec.areParallel` | `minCosine: float<cosine> -> a: Vec -> b: Vec -> bool` |
| `Vc.isParallelToUnitVc` | `minCosine: float<cosine> -> b: UnitVc -> a: Vc -> bool` | `Vec.isParallelToUnitVec` | `minCosine: float<cosine> -> b: UnitVec -> a: Vec -> bool` |
| `_.IsPerpendicularTo` | `other: Vc * ?maxCosine: float<cosine> -> bool` | `_.IsPerpendicularTo` | `other: Vec * ?maxCosine: float<cosine> -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVc * ?maxCosine: float<cosine> -> bool` | `_.IsPerpendicularTo` | `other: UnitVec * ?maxCosine: float<cosine> -> bool` |
| `Vc.arePerpendicular` | `maxCosine: float<cosine> -> a: Vc -> b: Vc -> bool` | `Vec.arePerpendicular` | `maxCosine: float<cosine> -> a: Vec -> b: Vec -> bool` |
| `Vc.isPerpendicularToUnitVc` | `maxCosine: float<cosine> -> other: UnitVc -> vector: Vc -> bool` | `Vec.isPerpendicularToUnitVec` | `maxCosine: float<cosine> -> b: UnitVec -> a: Vec -> bool` |
| `_.IsTiny` | `tol: float -> bool` | `_.IsTiny` | `tol: float -> bool` |
| `Vc.isTiny` | `tol: float -> v: Vc -> bool` | `Vec.isTiny` | `tol: float -> v: Vec -> bool` |
| `_.IsTinySq` | `tol: float -> bool` | `_.IsTinySq` | `tol: float -> bool` |
| `Vc.isTinySq` | `tol: float -> v: Vc -> bool` | `Vec.isTinySq` | `tol: float -> v: Vec -> bool` |
| `_.IsUnit` | `bool` | `_.IsUnit` | `bool` |
| `Vc.isUnit` | `v: Vc -> bool` | `Vec.isUnit` | `v: Vec -> bool` |
| — | *vertical direction* | `_.IsVertical` | `bool` |
| — | *vertical direction* | `Vec.isVertical` | `v: Vec -> bool` |
| `_.IsXAligned` | `bool` | `_.IsXAligned` | `bool` |
| `Vc.isXAligned` | `v: Vc -> bool` | `Vec.isXAligned` | `v: Vec -> bool` |
| `_.IsYAligned` | `bool` | `_.IsYAligned` | `bool` |
| `Vc.isYAligned` | `v: Vc -> bool` | `Vec.isYAligned` | `v: Vec -> bool` |
| — | *Z axis* | `_.IsZAligned` | `bool` |
| — | *Z axis* | `Vec.isZAligned` | `v: Vec -> bool` |
| `_.IsZero` | `bool` | `_.IsZero` | `bool` |
| `Vc.isZero` | `v: Vc -> bool` | `Vec.isZero` | `v: Vec -> bool` |
| `_.Length` | `float` | `_.Length` | `float` |
| `Vc.length` | `v: Vc -> float` | `Vec.length` | `v: Vec -> float` |
| — | *projection to the XY plane* | `_.LengthInXY` | `float` |
| — | *projection to the XY plane* | `Vec.lengthInXY` | `v: Vec -> float` |
| — | *projection to the XY plane* | `_.LengthInXYSq` | `float` |
| — | *projection to the XY plane* | `Vec.lengthInXYSq` | `v: Vec -> float` |
| `_.LengthSq` | `float` | `_.LengthSq` | `float` |
| `Vc.lengthSq` | `v: Vc -> float` | `Vec.lengthSq` | `v: Vec -> float` |
| `_.MatchesOrientation` | `other: Vc -> bool` | `_.MatchesOrientation` | `other: Vec -> bool` |
| `_.MatchesOrientation` | `other: UnitVc -> bool` | `_.MatchesOrientation` | `other: UnitVec -> bool` |
| `Vc.matchesOrientation` | `v: Vc -> other: Vc -> bool` | `Vec.matchesOrientation` | `v: Vec -> other: Vec -> bool` |
| — | *projection to the XY plane* | `_.PerpendicularInXY` | `Vec` |
| — | *projection to the XY plane* | `Vec.perpendicularInXY` | `v: Vec -> Vec` |
| `_.Rotate` | `r: Rotation2D -> Vc` | `_.Rotate` | `q: Quaternion -> Vec` |
| `Vc.rotate` | `r: Rotation2D -> v: Vc -> Vc` | `Vec.rotate` | `q: Quaternion -> vec: Vec -> Vec` |
| `_.Rotate90CCW` | `Vc` | `_.Rotate2Dby90CCW` | `Vec` |
| `Vc.rotate90CCW` | `v: Vc -> Vc` | `Vec.rotate2Dby90CCW` | `v: Vec -> Vec` |
| `_.Rotate90CW` | `Vc` | `_.Rotate2Dby90CW` | `Vec` |
| `Vc.rotate90CW` | `v: Vc -> Vc` | `Vec.rotate2Dby90CW` | `v: Vec -> Vec` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Vc` | `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Vec` |
| `Vc.rotateByQuarterCircle` | `numberOfQuarters: int -> v: Vc -> Vc` | `Vec.rotateByQuarterCircle` | `numberOfQuarters: int -> v: Vec -> Vec` |
| `_.RotateDegrees` | `angDegree: float -> Vc` | — | *a 3D rotation also needs an axis* |
| `Vc.rotateDegrees` | `angDegree: float -> v: Vc -> Vc` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadians` | `angRadians: float -> Vc` | — | *a 3D rotation also needs an axis* |
| `Vc.rotateRadians` | `angRadians: float -> v: Vc -> Vc` | — | *a 3D rotation also needs an axis* |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *transformation matrix* | `_.Transform` | `m: Matrix -> Vec` |
| — | *transformation matrix* | `Vec.transform` | `m: Matrix -> v: Vec -> Vec` |
| — | *transformation matrix* | `_.TransformRigid` | `m: RigidMatrix -> Vec` |
| — | *transformation matrix* | `Vec.transformRigid` | `m: RigidMatrix -> v: Vec -> Vec` |
| `_.Unitized` | `UnitVc` | `_.Unitized` | `UnitVec` |
| `_.WithLength` | `desiredLength: float -> Vc` | `_.WithLength` | `desiredLength: float -> Vec` |
| `Vc.withLength` | `desiredLength: float -> v: Vc -> Vc` | `Vec.withLength` | `desiredLength: float -> v: Vec -> Vec` |
| `_.WithX` | `x: float -> Vc` | `_.WithX` | `x: float -> Vec` |
| `Vc.withX` | `x: float -> v: Vc -> Vc` | `Vec.withX` | `x: float -> v: Vec -> Vec` |
| `_.WithY` | `y: float -> Vc` | `_.WithY` | `y: float -> Vec` |
| `Vc.withY` | `y: float -> v: Vc -> Vc` | `Vec.withY` | `y: float -> v: Vec -> Vec` |
| `_.WithZ` | `z: float -> Vec` | `_.WithZ` | `z: float -> Vec` |
| `Vc.withZ` | `z: float -> v: Vc -> Vec` | `Vec.withZ` | `z: float -> v: Vec -> Vec` |
| **Other static members** | | | |
| `Vc.add` | `a: Vc -> b: Vc -> Vc` | `Vec.add` | `a: Vec -> b: Vec -> Vec` |
| `Vc.addX` | `x: float -> v: Vc -> Vc` | `Vec.addX` | `x: float -> v: Vec -> Vec` |
| `Vc.addY` | `y: float -> v: Vc -> Vc` | `Vec.addY` | `y: float -> v: Vec -> Vec` |
| — | *Z axis* | `Vec.addZ` | `z: float -> v: Vec -> Vec` |
| `Vc.angle180` | `a: Vc -> b: Vc -> float` | `Vec.angle180` | `a: Vec -> b: Vec -> float` |
| `Vc.angle2Pi` | `a: Vc -> b: Vc -> float` | `Vec.angle2PiInXY` | `a: Vec -> b: Vec -> float` |
| `Vc.angle360` | `a: Vc -> b: Vc -> float` | `Vec.angle360InXY` | `a: Vec -> b: Vec -> float` |
| `Vc.angle90` | `a: Vc -> b: Vc -> float` | `Vec.angle90` | `a: Vec -> b: Vec -> float` |
| `Vc.angleHalfPi` | `a: Vc -> b: Vc -> float` | `Vec.angleHalfPi` | `a: Vec -> b: Vec -> float` |
| `Vc.anglePi` | `a: Vc -> b: Vc -> float` | `Vec.anglePi` | `a: Vec -> b: Vec -> float` |
| `Vc.angleToX180` | `v: Vc -> float` | — | *signed angle in a fixed 2D plane* |
| `Vc.angleToXPi` | `vc: Vc -> float` | — | *signed angle in a fixed 2D plane* |
| `Vc.bisector` | `a: Vc -> b: Vc -> Vc` | `Vec.bisector` | `a: Vec -> b: Vec -> Vec` |
| `Vc.create` | `x: float -> y: float -> Vc` | `Vec.create` | `x: float -> y: float -> z: float -> Vec` |
| `Vc.createFromMembersXY` | `vec: ^T -> Vc` | `Vec.createFromMembersXYZ` | `vec: ^T -> Vec` |
| `Vc.createFromMembersxy` | `vec: ^T -> Vc` | `Vec.createFromMembersxyz` | `vec: ^T -> Vec` |
| `Vc.createFromPnt` | `pnt: Pnt -> Vc` | `Vec.createFromPnt` | `pnt: Pnt -> Vec` |
| `Vc.createFromTo` | `start: Pt -> endValue: Pt -> Vc` | `Vec.createFromTo` | `start: Pnt -> endValue: Pnt -> Vec` |
| `Vc.createFromUnitVc` | `v: UnitVc -> Vc` | `Vec.createFromUnitVec` | `v: UnitVec -> Vec` |
| — | *Z axis* | `Vec.createFromVcWithZ` | `z: float -> v: Vc -> Vec` |
| — | *triple product* | `Vec.determinant3` | `u: Vec * v: Vec * w: Vec -> float` |
| `Vc.difference` | `a: Vc -> b: Vc -> float` | `Vec.difference` | `a: Vec -> b: Vec -> float` |
| `Vc.differenceSq` | `a: Vc -> b: Vc -> float` | `Vec.differenceSq` | `a: Vec -> b: Vec -> float` |
| `Vc.DivideByInt` | `v: Vc * i: int -> Vc` | `Vec.DivideByInt` | `v: Vec * i: int -> Vec` |
| `Vc.dotUnitVc` | `a: Vc -> b: UnitVc -> float` | `Vec.dotUnitVec` | `a: Vec -> b: UnitVec -> float` |
| `Vc.equalsExact` | `a: Vc -> b: Vc -> bool` | `Vec.equalsExact` | `a: Vec -> b: Vec -> bool` |
| `Vc.equalsWithin` | `tol: float -> a: Vc -> b: Vc -> bool` | `Vec.equalsWithin` | `tol: float -> a: Vec -> b: Vec -> bool` |
| `Vc.getX` | `v: Vc -> float` | `Vec.getX` | `v: Vec -> float` |
| `Vc.getY` | `v: Vc -> float` | `Vec.getY` | `v: Vec -> float` |
| — | *Z axis* | `Vec.getZ` | `v: Vec -> float` |
| `Vc.lerp` | `start: Vc -> endValue: Vc -> rel: float -> Vc` | `Vec.lerp` | `start: Vec -> endValue: Vec -> rel: float -> Vec` |
| `Vc.matchOrientation` | `orientationToMatch: Vc -> vecToFlip: Vc -> Vc` | `Vec.matchOrientation` | `orientationToMatch: Vec -> vecToFlip: Vec -> Vec` |
| `Vc.matchUnitVcOrientation` | `orientationToMatch: UnitVc -> vecToFlip: Vc -> Vc` | `Vec.matchUnitVecOrientation` | `orientationToMatch: UnitVec -> vecToFlip: Vec -> Vec` |
| `Vc.notEqualsWithin` | `tol: float -> a: Vc -> b: Vc -> bool` | `Vec.notEqualsWithin` | `tol: float -> a: Vec -> b: Vec -> bool` |
| — | *vertical direction* | `Vec.orientDown` | `v: Vec -> Vec` |
| — | *vertical direction* | `Vec.orientUp` | `v: Vec -> Vec` |
| — | *vertical direction* | `Vec.perpendicularInVerticalPlane` | `v: Vec -> Vec` |
| — | *projection to the XY plane* | `Vec.projectToXYPlane` | `v: Vec -> Vec` |
| `Vc.reverse` | `v: Vc -> Vc` | `Vec.reverse` | `v: Vec -> Vec` |
| — | *rotation about a world axis* | `Vec.rotateOnX` | `r: Rotation2D -> v: Vec -> Vec` |
| — | *rotation about a world axis* | `Vec.rotateOnXDegrees` | `angDegree: float -> v: Vec -> Vec` |
| — | *rotation about a world axis* | `Vec.rotateOnY` | `r: Rotation2D -> v: Vec -> Vec` |
| — | *rotation about a world axis* | `Vec.rotateOnYDegrees` | `angDegree: float -> v: Vec -> Vec` |
| — | *rotation about a world axis* | `Vec.rotateOnZ` | `r: Rotation2D -> v: Vec -> Vec` |
| — | *rotation about a world axis* | `Vec.rotateOnZDegrees` | `angDegree: float -> v: Vec -> Vec` |
| `Vc.scale` | `f: float -> v: Vc -> Vc` | `Vec.scale` | `f: float -> v: Vec -> Vec` |
| `Vc.slerp` | `start: Vc -> endValue: Vc -> rel: float -> Vc` | `Vec.slerp` | `start: Vec -> endValue: Vec -> rel: float -> Vec` |
| `Vc.slopeDegrees` | `v: Vc -> float` | `Vec.slopeDegrees` | `v: Vec -> float` |
| `Vc.slopePercent` | `v: Vc -> float` | `Vec.slopePercent` | `v: Vec -> float` |
| `Vc.slopeRadians` | `v: Vc -> float` | `Vec.slopeRadians` | `v: Vec -> float` |
| `Vc.tryUnitize` | `v: Vc -> UnitVc voption` | `Vec.tryUnitize` | `v: Vec -> UnitVec voption` |
| `Vc.unitize` | `v: Vc -> UnitVc` | `Vec.unitize` | `v: Vec -> UnitVec` |
| `Vc.unitizeAsVc` | `v: Vc -> Vc` | `Vec.unitizeAsVec` | `v: Vec -> Vec` |
| `Vc.unitizeOrDefault` | `defaultUnitVector: UnitVc -> v: Vc -> UnitVc` | `Vec.unitizeOrDefault` | `defaultUnitVector: UnitVec -> v: Vec -> UnitVec` |
| `Vc.unitizeUnchecked` | `v: Vc -> UnitVc` | `Vec.unitizeUnchecked` | `v: Vec -> UnitVec` |
| `Vc.unitizeWithErrorMessage` | `errMsg: string -> v: Vc -> UnitVc` | `Vec.unitizeWithErrorMessage` | `errMsg: string -> v: Vec -> UnitVec` |
| `Vc.XAxis` | `Vc` | `Vec.XAxis` | `Vec` |
| `Vc.YAxis` | `Vc` | `Vec.YAxis` | `Vec` |
| — | *Z axis* | `Vec.ZAxis` | `Vec` |
| `Vc.Zero` | `Vc` | `Vec.Zero` | `Vec` |
| `( *** )` | `a: Vc * b: Vc -> float` | `( *** )` | `a: Vec * b: Vec -> float` |
| `( * )` | `v: Vc * f: float -> Vc` | `( * )` | `a: Vec * f: float -> Vec` |
| `( * )` | `f: float * v: Vc -> Vc` | `( * )` | `f: float * a: Vec -> Vec` |
| `( + )` | `a: Vc * b: Vc -> Vc` | `( + )` | `a: Vec * b: Vec -> Vec` |
| `( - )` | `a: Vc * b: Vc -> Vc` | `( - )` | `a: Vec * b: Vec -> Vec` |
| `( / )` | `v: Vc * f: float -> Vc` | `( / )` | `v: Vec * f: float -> Vec` |
| `( ~- )` | `v: Vc -> Vc` | `( ~- )` | `v: Vec -> Vec` |

## UnitVc / UnitVec

| UnitVc | Signature | UnitVec | Signature |
|:--|:--|:--|:--|
| `_.X` | `float` | `_.X` | `float` |
| `_.Y` | `float` | `_.Y` | `float` |
| — | *Z axis* | `_.Z` | `float` |
| `_.AngleDiamondTo` | `b: UnitVc -> float` | `_.AngleDiamondInXYTo` | `b: UnitVec -> float` |
| `UnitVc.angleDiamond` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.angleDiamondInXY` | `a: UnitVec -> b: UnitVec -> float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `_.AsPt` | `Pt` | `_.AsPnt` | `Pnt` |
| `UnitVc.asPt` | `v: UnitVc -> Pt` | `UnitVec.asPnt` | `v: UnitVec -> Pnt` |
| `_.AsPnt` | `Pnt` | `_.AsPt` | `Pt` |
| `UnitVc.asPnt` | `v: UnitVc -> Pnt` | `UnitVec.asPt` | `v: UnitVec -> Pt` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `_.AsUnitVec` | `UnitVec` | `_.AsUnitVc` | `UnitVc` |
| `UnitVc.asUnitVec` | `v: UnitVc -> UnitVec` | `UnitVec.asUnitVc` | `v: UnitVec -> UnitVc` |
| `_.AsVec` | `Vec` | `_.AsVc` | `Vc` |
| `UnitVc.asVec` | `v: UnitVc -> Vec` | `UnitVec.asVc` | `v: UnitVec -> Vc` |
| `_.AsVc` | `Vc` | `_.AsVec` | `Vec` |
| `UnitVc.asVc` | `v: UnitVc -> Vc` | `UnitVec.asVec` | `v: UnitVec -> Vec` |
| `_.Cross` | `b: Vc -> float` | `_.Cross` | `b: UnitVec -> Vec` |
| `_.Cross` | `b: UnitVc -> float` | `_.Cross` | `b: Vec -> Vec` |
| `UnitVc.cross` | `a: UnitVc * b: UnitVc -> float` | `UnitVec.cross` | `a: UnitVec * b: UnitVec -> Vec` |
| `UnitVc.cross` | `a: UnitVc * b: Vc -> float` | `UnitVec.cross` | `a: UnitVec * b: Vec -> Vec` |
| `UnitVc.cross` | `a: Vc * b: UnitVc -> float` | `UnitVec.cross` | `a: Vec * b: UnitVec -> Vec` |
| `_.Direction180` | `float` | `_.Direction180InXY` | `float` |
| `UnitVc.direction180` | `v: UnitVc -> float` | `UnitVec.direction180InXY` | `v: UnitVec -> float` |
| `_.Direction2Pi` | `float` | `_.Direction2PiInXY` | `float` |
| `UnitVc.direction2Pi` | `v: UnitVc -> float` | `UnitVec.direction2PiInXY` | `v: UnitVec -> float` |
| `_.Direction360` | `float` | `_.Direction360InXY` | `float` |
| `UnitVc.direction360` | `v: UnitVc -> float` | `UnitVec.direction360InXY` | `v: UnitVec -> float` |
| `_.DirectionDiamond` | `float` | `_.DirectionDiamondInXY` | `float` |
| `UnitVc.directionDiamond` | `a: UnitVc -> float` | `UnitVec.directionDiamondInXY` | `v: UnitVec -> float` |
| `_.DirectionPi` | `float` | `_.DirectionPiInXY` | `float` |
| `UnitVc.directionPi` | `v: UnitVc -> float` | `UnitVec.directionPiInXY` | `v: UnitVec -> float` |
| `_.Dot` | `b: UnitVc -> float` | `_.Dot` | `b: UnitVec -> float` |
| `_.Dot` | `b: Vc -> float` | `_.Dot` | `b: Vec -> float` |
| `UnitVc.dot` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.dot` | `a: UnitVec -> b: UnitVec -> float` |
| `_.DotCosine` | `b: UnitVc -> float<cosine>` | `_.DotCosine` | `b: UnitVec -> float<cosine>` |
| `UnitVc.dotCosine` | `a: UnitVc -> b: UnitVc -> float<cosine>` | `UnitVec.dotCosine` | `a: UnitVec -> b: UnitVec -> float<cosine>` |
| — | *vertical direction* | `_.IsHorizontal` | `bool` |
| — | *vertical direction* | `UnitVec.isHorizontal` | `v: UnitVec -> bool` |
| `_.IsOppositeOrientation` | `other: UnitVc -> bool` | `_.IsOppositeOrientation` | `other: UnitVec -> bool` |
| `_.IsOppositeOrientation` | `other: Vc -> bool` | `_.IsOppositeOrientation` | `other: Vec -> bool` |
| `UnitVc.isOppositeOrientation` | `other: UnitVc -> v: UnitVc -> bool` | `UnitVec.isOppositeOrientation` | `other: UnitVec -> v: UnitVec -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` | `_.IsParallelAndOrientedTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vc * ?minCosine: float<cosine> -> bool` | `_.IsParallelAndOrientedTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `UnitVc.areParallelAndOriented` | `minCosine: float<cosine> -> a: UnitVc -> b: UnitVc -> bool` | `UnitVec.areParallelAndOriented` | `minCosine: float<cosine> -> a: UnitVec -> b: UnitVec -> bool` |
| `_.IsParallelTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` | `_.IsParallelTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelTo` | `other: Vc * ?minCosine: float<cosine> -> bool` | `_.IsParallelTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `UnitVc.areParallel` | `minCosine: float<cosine> -> a: UnitVc -> b: UnitVc -> bool` | `UnitVec.areParallel` | `minCosine: float<cosine> -> a: UnitVec -> b: UnitVec -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVc * ?maxCosine: float<cosine> -> bool` | `_.IsPerpendicularTo` | `other: UnitVec * ?maxCosine: float<cosine> -> bool` |
| `_.IsPerpendicularTo` | `other: Vc * ?maxCosine: float<cosine> -> bool` | `_.IsPerpendicularTo` | `other: Vec * ?maxCosine: float<cosine> -> bool` |
| `UnitVc.arePerpendicular` | `maxCosine: float<cosine> -> a: UnitVc -> b: UnitVc -> bool` | `UnitVec.arePerpendicular` | `maxCosine: float<cosine> -> a: UnitVec -> b: UnitVec -> bool` |
| — | *vertical direction* | `_.IsVertical` | `bool` |
| — | *vertical direction* | `UnitVec.isVertical` | `v: UnitVec -> bool` |
| `_.IsXAligned` | `bool` | `_.IsXAligned` | `bool` |
| `UnitVc.isXAligned` | `v: UnitVc -> bool` | `UnitVec.isXAligned` | `v: UnitVec -> bool` |
| `_.IsYAligned` | `bool` | `_.IsYAligned` | `bool` |
| `UnitVc.isYAligned` | `v: UnitVc -> bool` | `UnitVec.isYAligned` | `v: UnitVec -> bool` |
| — | *Z axis* | `_.IsZAligned` | `bool` |
| — | *Z axis* | `UnitVec.isZAligned` | `v: UnitVec -> bool` |
| — | *projection to the XY plane* | `_.LengthInXY` | `float` |
| — | *projection to the XY plane* | `UnitVec.lengthInXY` | `v: UnitVec -> float` |
| — | *projection to the XY plane* | `_.LengthInXYSq` | `float` |
| — | *projection to the XY plane* | `UnitVec.lengthInXYSq` | `v: UnitVec -> float` |
| `_.MatchesOrientation` | `other: UnitVc -> bool` | `_.MatchesOrientation` | `other: UnitVec -> bool` |
| `_.MatchesOrientation` | `other: Vc -> bool` | `_.MatchesOrientation` | `other: Vec -> bool` |
| `UnitVc.matchesOrientation` | `other: UnitVc -> v: UnitVc -> bool` | `UnitVec.matchesOrientation` | `other: UnitVec -> v: UnitVec -> bool` |
| — | *projection to the XY plane* | `_.PerpendicularInXY` | `Vec` |
| — | *projection to the XY plane* | `UnitVec.perpendicularInXY` | `v: UnitVec -> Vec` |
| `_.Rotate` | `r: Rotation2D -> UnitVc` | `_.Rotate` | `q: Quaternion -> UnitVec` |
| `UnitVc.rotate` | `r: Rotation2D -> v: UnitVc -> UnitVc` | `UnitVec.rotate` | `q: Quaternion -> uVec: UnitVec -> UnitVec` |
| `_.Rotate90CCW` | `UnitVc` | `_.Rotate2Dby90CCW` | `UnitVec` |
| `UnitVc.rotate90CCW` | `v: UnitVc -> UnitVc` | `UnitVec.rotate2Dby90CCW` | `v: UnitVec -> UnitVec` |
| `_.Rotate90CW` | `UnitVc` | `_.Rotate2Dby90CW` | `UnitVec` |
| `UnitVc.rotate90CW` | `v: UnitVc -> UnitVc` | `UnitVec.rotate2Dby90CW` | `v: UnitVec -> UnitVec` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> UnitVc` | `_.RotateByQuarterCircle` | `numberOfQuarters: int -> UnitVec` |
| `UnitVc.rotateByQuarterCircle` | `numberOfQuarters: int -> v: UnitVc -> UnitVc` | `UnitVec.rotateByQuarterCircle` | `numberOfQuarters: int -> v: UnitVec -> UnitVec` |
| `_.RotateDegrees` | `angDegree: float -> UnitVc` | — | *a 3D rotation also needs an axis* |
| `UnitVc.rotateDegrees` | `angDegree: float -> v: UnitVc -> UnitVc` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadians` | `angRadians: float -> UnitVc` | — | *a 3D rotation also needs an axis* |
| `UnitVc.rotateRadians` | `angRadians: float -> v: UnitVc -> UnitVc` | — | *a 3D rotation also needs an axis* |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *transformation matrix* | `_.TransformRigid` | `m: RigidMatrix -> UnitVec` |
| — | *transformation matrix* | `UnitVec.transformRigid` | `m: RigidMatrix -> v: UnitVec -> UnitVec` |
| `_.WithX` | `x: float -> Vc` | `_.WithX` | `x: float -> Vec` |
| `UnitVc.withX` | `x: float -> v: UnitVc -> Vc` | `UnitVec.withX` | `x: float -> v: UnitVec -> Vec` |
| `_.WithY` | `y: float -> Vc` | `_.WithY` | `y: float -> Vec` |
| `UnitVc.withY` | `y: float -> v: UnitVc -> Vc` | `UnitVec.withY` | `y: float -> v: UnitVec -> Vec` |
| `_.WithZ` | `z: float -> Vec` | `_.WithZ` | `z: float -> Vec` |
| `UnitVc.withZ` | `z: float -> v: UnitVc -> Vec` | `UnitVec.withZ` | `z: float -> v: UnitVec -> Vec` |
| **Other static members** | | | |
| `UnitVc.add` | `a: UnitVc -> b: UnitVc -> Vc` | `UnitVec.add` | `a: UnitVec -> b: UnitVec -> Vec` |
| `UnitVc.addX` | `x: float -> v: UnitVc -> Vc` | `UnitVec.addX` | `x: float -> v: UnitVec -> Vec` |
| `UnitVc.addY` | `y: float -> v: UnitVc -> Vc` | `UnitVec.addY` | `y: float -> v: UnitVec -> Vec` |
| — | *Z axis* | `UnitVec.addZ` | `z: float -> v: UnitVec -> Vec` |
| `UnitVc.angle180` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.angle180` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.angle2Pi` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.angle2PiInXY` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.angle360` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.angle360InXY` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.angle90` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.angle90` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.angleHalfPi` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.angleHalfPi` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.anglePi` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.anglePi` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.angleToX180` | `v: UnitVc -> float` | — | *signed angle in a fixed 2D plane* |
| `UnitVc.angleToXPi` | `v: UnitVc -> float` | — | *signed angle in a fixed 2D plane* |
| `UnitVc.create` | `x: float -> y: float -> UnitVc` | `UnitVec.create` | `x: float -> y: float -> z: float -> UnitVec` |
| `UnitVc.createFromMembersXY` | `vec: ^T -> UnitVc` | `UnitVec.createFromMembersXYZ` | `vec: ^T -> UnitVec` |
| `UnitVc.createFromMembersxy` | `vec: ^T -> UnitVc` | `UnitVec.createFromMembersxyz` | `vec: ^T -> UnitVec` |
| `UnitVc.createFromPt` | `pt: Pt -> UnitVc` | `UnitVec.createFromPnt` | `pnt: Pnt -> UnitVec` |
| `UnitVc.createFromTo` | `fromPt: Pt -> toPt: Pt -> UnitVc` | `UnitVec.createFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> UnitVec` |
| `UnitVc.createFromVc` | `v: Vc -> UnitVc` | `UnitVec.createFromVec` | `v: Vec -> UnitVec` |
| `UnitVc.createUnchecked` | `x: float * y: float -> UnitVc` | `UnitVec.createUnchecked` | `x: float * y: float * z: float -> UnitVec` |
| `UnitVc.createWithErrorMessage` | `msg: string -> x: float -> y: float -> UnitVc` | `UnitVec.createWithErrorMessage` | `msg: string -> x: float -> y: float -> z: float -> UnitVec` |
| — | *triple product* | `UnitVec.determinant3` | `u: UnitVec * v: UnitVec * w: UnitVec -> float` |
| `UnitVc.difference` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.difference` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.differenceSq` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.differenceSq` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.dotVc` | `a: UnitVc -> b: Vc -> float` | `UnitVec.dotVec` | `a: UnitVec -> b: Vec -> float` |
| `UnitVc.equalsExact` | `a: UnitVc -> b: UnitVc -> bool` | `UnitVec.equalsExact` | `a: UnitVec -> b: UnitVec -> bool` |
| `UnitVc.equalsWithin` | `tol: float -> a: UnitVc -> b: UnitVc -> bool` | `UnitVec.equalsWithin` | `tol: float -> a: UnitVec -> b: UnitVec -> bool` |
| `UnitVc.getX` | `v: UnitVc -> float` | `UnitVec.getX` | `v: UnitVec -> float` |
| `UnitVc.getY` | `v: UnitVc -> float` | `UnitVec.getY` | `v: UnitVec -> float` |
| — | *Z axis* | `UnitVec.getZ` | `v: UnitVec -> float` |
| `UnitVc.lerp` | `start: UnitVc -> endValue: UnitVc -> rel: float -> Vc` | `UnitVec.lerp` | `start: UnitVec -> endValue: UnitVec -> rel: float -> Vec` |
| `UnitVc.matchOrientation` | `orientationToMatch: UnitVc -> vecToFlip: UnitVc -> UnitVc` | `UnitVec.matchOrientation` | `orientationToMatch: UnitVec -> vecToFlip: UnitVec -> UnitVec` |
| `UnitVc.matchVcOrientation` | `orientationToMatch: Vc -> vecToFlip: UnitVc -> UnitVc` | `UnitVec.matchVecOrientation` | `orientationToMatch: Vec -> vecToFlip: UnitVec -> UnitVec` |
| `UnitVc.notEqualsWithin` | `tol: float -> a: UnitVc -> b: UnitVc -> bool` | `UnitVec.notEqualsWithin` | `tol: float -> a: UnitVec -> b: UnitVec -> bool` |
| — | *vertical direction* | `UnitVec.orientDown` | `v: UnitVec -> UnitVec` |
| — | *vertical direction* | `UnitVec.orientUp` | `v: UnitVec -> UnitVec` |
| — | *vertical direction* | `UnitVec.perpendicularInVerticalPlane` | `v: UnitVec -> Vec` |
| — | *projection to the XY plane* | `UnitVec.projectToXYPlane` | `v: UnitVec -> Vec` |
| `UnitVc.reverse` | `v: UnitVc -> UnitVc` | `UnitVec.reverse` | `v: UnitVec -> UnitVec` |
| — | *rotation about a world axis* | `UnitVec.rotateOnX` | `r: Rotation2D -> v: UnitVec -> UnitVec` |
| — | *rotation about a world axis* | `UnitVec.rotateOnXDegrees` | `angDegree: float -> v: UnitVec -> UnitVec` |
| — | *rotation about a world axis* | `UnitVec.rotateOnY` | `r: Rotation2D -> v: UnitVec -> UnitVec` |
| — | *rotation about a world axis* | `UnitVec.rotateOnYDegrees` | `angDegree: float -> v: UnitVec -> UnitVec` |
| — | *rotation about a world axis* | `UnitVec.rotateOnZ` | `r: Rotation2D -> v: UnitVec -> UnitVec` |
| — | *rotation about a world axis* | `UnitVec.rotateOnZDegrees` | `angDegree: float -> v: UnitVec -> UnitVec` |
| `UnitVc.scale` | `scale: float -> v: UnitVc -> Vc` | `UnitVec.scale` | `f: float -> v: UnitVec -> Vec` |
| `UnitVc.sine` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.sine` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.slerp` | `start: UnitVc -> endValue: UnitVc -> rel: float -> UnitVc` | `UnitVec.slerp` | `start: UnitVec -> endValue: UnitVec -> rel: float -> UnitVec` |
| `UnitVc.slopeDegrees` | `v: UnitVc -> float` | `UnitVec.slopeDegrees` | `v: UnitVec -> float` |
| `UnitVc.slopePercent` | `v: UnitVc -> float` | `UnitVec.slopePercent` | `v: UnitVec -> float` |
| `UnitVc.slopeRadians` | `v: UnitVc -> float` | `UnitVec.slopeRadians` | `v: UnitVec -> float` |
| `UnitVc.tangent` | `a: UnitVc -> b: UnitVc -> float` | `UnitVec.tangent` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVc.XAxis` | `UnitVc` | `UnitVec.XAxis` | `UnitVec` |
| `UnitVc.YAxis` | `UnitVc` | `UnitVec.YAxis` | `UnitVec` |
| — | *Z axis* | `UnitVec.ZAxis` | `UnitVec` |
| `( *** )` | `a: UnitVc * b: UnitVc -> float` | `( *** )` | `a: UnitVec * b: UnitVec -> float` |
| `( *** )` | `a: UnitVc * b: Vc -> float` | `( *** )` | `a: UnitVec * b: Vec -> float` |
| `( *** )` | `a: Vc * b: UnitVc -> float` | `( *** )` | `a: Vec * b: UnitVec -> float` |
| `( * )` | `a: UnitVc * f: float -> Vc` | `( * )` | `a: UnitVec * f: float -> Vec` |
| `( * )` | `f: float * a: UnitVc -> Vc` | `( * )` | `f: float * a: UnitVec -> Vec` |
| `( + )` | `a: UnitVc * b: UnitVc -> Vc` | `( + )` | `a: UnitVec * b: UnitVec -> Vec` |
| `( + )` | `a: Vc * b: UnitVc -> Vc` | `( + )` | `a: Vec * b: UnitVec -> Vec` |
| `( + )` | `a: UnitVc * b: Vc -> Vc` | `( + )` | `a: UnitVec * b: Vec -> Vec` |
| `( - )` | `a: UnitVc * b: UnitVc -> Vc` | `( - )` | `a: UnitVec * b: UnitVec -> Vec` |
| `( - )` | `a: Vc * b: UnitVc -> Vc` | `( - )` | `a: Vec * b: UnitVec -> Vec` |
| `( - )` | `a: UnitVc * b: Vc -> Vc` | `( - )` | `a: UnitVec * b: Vec -> Vec` |
| `( / )` | `v: UnitVc * f: float -> Vc` | `( / )` | `v: UnitVec * f: float -> Vec` |
| `( ~- )` | `v: UnitVc -> UnitVc` | `( ~- )` | `v: UnitVec -> UnitVec` |

## Pt / Pnt

| Pt | Signature | Pnt | Signature |
|:--|:--|:--|:--|
| `new` | `x: float * y: float -> Pt` | `new` | `x: float * y: float * z: float -> Pnt` |
| `_.X` | `float` | `_.X` | `float` |
| `_.Y` | `float` | `_.Y` | `float` |
| — | *Z axis* | `_.Z` | `float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `_.AsPnt` | `Pnt` | `_.AsPt` | `Pt` |
| `Pt.asPnt` | `pt: Pt -> Pnt` | `Pnt.asPt` | `pnt: Pnt -> Pt` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `_.AsVec` | `Vec` | `_.AsVc` | `Vc` |
| `Pt.asVec` | `pt: Pt -> Vec` | `Pnt.asVc` | `pnt: Pnt -> Vc` |
| `_.AsVc` | `Vc` | `_.AsVec` | `Vec` |
| `Pt.asVc` | `pt: Pt -> Vc` | `Pnt.asVec` | `pnt: Pnt -> Vec` |
| `_.ClosestPointOnLine` | `ln: Line2D -> Pt` | `_.ClosestPointOnLine` | `ln: Line3D -> Pnt` |
| `Pt.closestPointOnLine` | `ln: Line2D -> testPt: Pt -> Pt` | `Pnt.closestPointOnLine` | `ln: Line3D -> testPnt: Pnt -> Pnt` |
| `_.Direction2PiTo` | `o: Pt -> float` | `_.Direction2PiInXYTo` | `o: Pnt -> float` |
| `Pt.direction2PiFromTo` | `fromPt: Pt -> toPt: Pt -> float` | `Pnt.direction2PiInXYFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> float` |
| `_.Direction360To` | `o: Pt -> float` | `_.Direction360InXYTo` | `o: Pnt -> float` |
| `Pt.direction360FromTo` | `fromPt: Pt -> toPt: Pt -> float` | `Pnt.direction360InXYFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> float` |
| `_.DirectionDiamondTo` | `o: Pt -> float` | `_.DirectionDiamondInXYTo` | `o: Pnt -> float` |
| `Pt.directionDiamondFromTo` | `fromPt: Pt -> toPt: Pt -> float` | `Pnt.directionDiamondInXYFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> float` |
| `_.DistanceFromOrigin` | `float` | `_.DistanceFromOrigin` | `float` |
| `Pt.distanceFromOrigin` | `pt: Pt -> float` | `Pnt.distanceFromOrigin` | `pnt: Pnt -> float` |
| `_.DistanceFromOriginSq` | `float` | `_.DistanceFromOriginSq` | `float` |
| `Pt.distanceFromOriginSq` | `pt: Pt -> float` | `Pnt.distanceFromOriginSq` | `pnt: Pnt -> float` |
| — | *projection to the XY plane* | `_.DistanceInXYFromOrigin` | `float` |
| — | *projection to the XY plane* | `Pnt.distanceInXYFromOrigin` | `pnt: Pnt -> float` |
| — | *projection to the XY plane* | `_.DistanceInXYFromOriginSq` | `float` |
| — | *projection to the XY plane* | `Pnt.distanceInXYFromOriginSq` | `pnt: Pnt -> float` |
| `_.DistanceTo` | `b: Pt -> float` | `_.DistanceTo` | `b: Pnt -> float` |
| `Pt.distance` | `a: Pt -> b: Pt -> float` | `Pnt.distance` | `a: Pnt -> b: Pnt -> float` |
| `_.DistanceToLine` | `ln: Line2D -> float` | `_.DistanceToLine` | `ln: Line3D -> float` |
| `Pt.distanceToLine` | `ln: Line2D -> testPt: Pt -> float` | `Pnt.distanceToLine` | `ln: Line3D -> testPnt: Pnt -> float` |
| `_.DistanceToLineSq` | `ln: Line2D -> float` | `_.DistanceToLineSq` | `ln: Line3D -> float` |
| `Pt.distanceToLineSq` | `ln: Line2D -> testPt: Pt -> float` | `Pnt.distanceToLineSq` | `ln: Line3D -> testPnt: Pnt -> float` |
| `_.DistanceToSq` | `b: Pt -> float` | `_.DistanceToSq` | `b: Pnt -> float` |
| `Pt.distanceSq` | `a: Pt -> b: Pt -> float` | `Pnt.distanceSq` | `a: Pnt -> b: Pnt -> float` |
| `_.DistanceToXY` | `x: float * y: float -> float` | `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `Pt.distanceToXY` | `x: float -> y: float -> p: Pt -> float` | `Pnt.distanceToXYZ` | `x: float -> y: float -> z: float -> p: Pnt -> float` |
| `_.DistanceToXYSq` | `x: float * y: float -> float` | `_.DistanceToXYZSq` | `x: float * y: float * z: float -> float` |
| `Pt.distanceToXYSq` | `x: float -> y: float -> p: Pt -> float` | `Pnt.distanceToXYZSq` | `x: float -> y: float -> z: float -> p: Pnt -> float` |
| `_.IsAlmostOrigin` | `tol: float -> bool` | `_.IsAlmostOrigin` | `tol: float -> bool` |
| `Pt.isAlmostOrigin` | `tol: float -> pt: Pt -> bool` | `Pnt.isAlmostOrigin` | `tol: float -> pnt: Pnt -> bool` |
| `_.IsInvalid` | `bool` | `_.IsInvalid` | `bool` |
| `Pt.isInvalid` | `pt: Pt -> bool` | `Pnt.isInvalid` | `pnt: Pnt -> bool` |
| `_.IsNotOrigin` | `bool` | `_.IsNotOrigin` | `bool` |
| `Pt.isNotOrigin` | `pt: Pt -> bool` | `Pnt.isNotOrigin` | `pnt: Pnt -> bool` |
| `_.IsOrigin` | `bool` | `_.IsOrigin` | `bool` |
| `Pt.isOrigin` | `pt: Pt -> bool` | `Pnt.isOrigin` | `pnt: Pnt -> bool` |
| `_.IsValid` | `bool` | `_.IsValid` | `bool` |
| `Pt.isValid` | `pt: Pt -> bool` | `Pnt.isValid` | `pnt: Pnt -> bool` |
| `_.Rotate` | `r: Rotation2D -> Pt` | `_.Rotate` | `q: Quaternion -> Pnt` |
| `Pt.rotate` | `r: Rotation2D -> p: Pt -> Pt` | `Pnt.rotate` | `q: Quaternion -> pnt: Pnt -> Pnt` |
| `_.Rotate90CCW` | `Pt` | `_.Rotate2Dby90CCW` | `Pnt` |
| `Pt.rotate90CCW` | `pt: Pt -> Pt` | `Pnt.rotate2Dby90CCW` | `pnt: Pnt -> Pnt` |
| `_.Rotate90CW` | `Pt` | `_.Rotate2Dby90CW` | `Pnt` |
| `Pt.rotate90CW` | `pt: Pt -> Pt` | `Pnt.rotate2Dby90CW` | `pnt: Pnt -> Pnt` |
| `_.RotateAround` | `cen: Pt -> r: Rotation2D -> Pt` | `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Pnt` |
| `Pt.rotateAround` | `cen: Pt -> r: Rotation2D -> pt: Pt -> Pt` | `Pnt.rotateAround` | `cen: Pnt -> q: Quaternion -> pnt: Pnt -> Pnt` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Pt` | `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Pnt` |
| `Pt.rotateByQuarterCircle` | `numberOfQuarters: int -> v: Pt -> Pt` | `Pnt.rotateByQuarterCircle` | `numberOfQuarters: int -> pnt: Pnt -> Pnt` |
| `_.RotateDegrees` | `angDegree: float -> Pt` | — | *a 3D rotation also needs an axis* |
| `Pt.rotateDegrees` | `angDegree: float -> pt: Pt -> Pt` | — | *a 3D rotation also needs an axis* |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> Pt` | — | *a 3D rotation also needs an axis* |
| `Pt.rotateDegreesAround` | `cen: Pt -> angDegree: float -> pt: Pt -> Pt` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadians` | `angRadians: float -> Pt` | — | *a 3D rotation also needs an axis* |
| `Pt.rotateRadians` | `angRadians: float -> pt: Pt -> Pt` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> Pt` | — | *a 3D rotation also needs an axis* |
| `Pt.rotateRadiansAround` | `cen: Pt -> angRadians: float -> pt: Pt -> Pt` | — | *a 3D rotation also needs an axis* |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *transformation matrix* | `_.Transform` | `m: Matrix -> Pnt` |
| — | *transformation matrix* | `Pnt.transform` | `m: Matrix -> p: Pnt -> Pnt` |
| — | *transformation matrix* | `_.TransformRigid` | `m: RigidMatrix -> Pnt` |
| — | *transformation matrix* | `Pnt.transformRigid` | `m: RigidMatrix -> p: Pnt -> Pnt` |
| — | *transformation matrix* | `_.TransformRigidRotateOnly` | `m: RigidMatrix -> Pnt` |
| — | *transformation matrix* | `Pnt.transformRigidRotateOnly` | `m: RigidMatrix -> p: Pnt -> Pnt` |
| `_.WithDistanceFromOrigin` | `l: float -> Pt` | `_.WithDistanceFromOrigin` | `l: float -> Pnt` |
| `Pt.withDistanceFromOrigin` | `l: float -> pt: Pt -> Pt` | `Pnt.withDistanceFromOrigin` | `l: float -> pnt: Pnt -> Pnt` |
| `_.WithX` | `x: float -> Pt` | `_.WithX` | `x: float -> Pnt` |
| `Pt.withX` | `x: float -> pt: Pt -> Pt` | `Pnt.withX` | `x: float -> pnt: Pnt -> Pnt` |
| `_.WithY` | `y: float -> Pt` | `_.WithY` | `y: float -> Pnt` |
| `Pt.withY` | `y: float -> pt: Pt -> Pt` | `Pnt.withY` | `y: float -> pnt: Pnt -> Pnt` |
| `_.WithZ` | `z: float -> Pnt` | `_.WithZ` | `z: float -> Pnt` |
| `Pt.withZ` | `z: float -> pt: Pt -> Pnt` | `Pnt.withZ` | `z: float -> pnt: Pnt -> Pnt` |
| **Other static members** | | | |
| `Pt.add` | `a: Pt -> b: Pt -> Pt` | `Pnt.add` | `a: Pnt -> b: Pnt -> Pnt` |
| `Pt.angle180Points` | `ptPrev: Pt -> ptThis: Pt -> ptNext: Pt -> float` | `Pnt.angle180Points` | `pntPrev: Pnt -> pntThis: Pnt -> pntNext: Pnt -> float` |
| `Pt.anglePiPoints` | `ptPrev: Pt -> ptThis: Pt -> ptNext: Pt -> float` | `Pnt.anglePiPoints` | `pntPrev: Pnt -> pntThis: Pnt -> pntNext: Pnt -> float` |
| `Pt.bisector` | `ptPrev: Pt -> ptThis: Pt -> ptNext: Pt -> Vc` | `Pnt.bisector` | `pntPrev: Pnt -> pntThis: Pnt -> pntNext: Pnt -> Vec` |
| `Pt.closestOfTwo` | `pt1: Pt -> pt2: Pt -> referencePoint: Pt -> Pt` | `Pnt.closestOfTwo` | `pnt1: Pnt -> pnt2: Pnt -> referencePoint: Pnt -> Pnt` |
| `Pt.create` | `x: float -> y: float -> Pt` | `Pnt.create` | `x: float -> y: float -> z: float -> Pnt` |
| `Pt.createFromMembersXY` | `pt: ^T -> Pt` | `Pnt.createFromMembersXYZ` | `pt: ^T -> Pnt` |
| `Pt.createFromMembersxy` | `pt: ^T -> Pt` | `Pnt.createFromMembersxyz` | `pt: ^T -> Pnt` |
| `Pt.createFromPnt` | `p: Pnt -> Pt` | `Pnt.createFromPt` | `p: Pt -> Pnt` |
| — | *Z axis* | `Pnt.createFromPtWithZ` | `z: float -> p: Pt -> Pnt` |
| `Pt.createFromUnitVc` | `v: UnitVc -> Pt` | `Pnt.createFromUnitVec` | `v: UnitVec -> Pnt` |
| `Pt.createFromVc` | `v: Vc -> Pt` | `Pnt.createFromVec` | `v: Vec -> Pnt` |
| — | *projection to the XY plane* | `Pnt.distanceInXY` | `a: Pnt -> b: Pnt -> float` |
| `Pt.DivideByInt` | `pt: Pt * i: int -> Pt` | `Pnt.DivideByInt` | `pnt: Pnt * i: int -> Pnt` |
| `Pt.divPt` | `fromPt: Pt -> toPt: Pt -> rel: float -> Pt` | `Pnt.divPnt` | `fromPnt: Pnt -> toPnt: Pnt -> rel: float -> Pnt` |
| `Pt.equalsExact` | `a: Pt -> b: Pt -> bool` | `Pnt.equalsExact` | `a: Pnt -> b: Pnt -> bool` |
| `Pt.equalsWithin` | `tol: float -> a: Pt -> b: Pt -> bool` | `Pnt.equalsWithin` | `tol: float -> a: Pnt -> b: Pnt -> bool` |
| — | *Z axis* | `Pnt.extendToZLevel` | `fromPnt: Pnt -> toPnt: Pnt -> z: float -> Pnt` |
| `Pt.getX` | `pt: Pt -> float` | `Pnt.getX` | `pnt: Pnt -> float` |
| `Pt.getY` | `pt: Pt -> float` | `Pnt.getY` | `pnt: Pnt -> float` |
| — | *Z axis* | `Pnt.getZ` | `pnt: Pnt -> float` |
| `Pt.lerp` | `fromPt: Pt -> toPt: Pt -> rel: float -> Pt` | `Pnt.lerp` | `fromPnt: Pnt -> toPnt: Pnt -> rel: float -> Pnt` |
| `Pt.midPt` | `a: Pt -> b: Pt -> Pt` | `Pnt.midPnt` | `a: Pnt -> b: Pnt -> Pnt` |
| `Pt.move` | `shift: Vc -> pt: Pt -> Pt` | `Pnt.move` | `shift: Vec -> pnt: Pnt -> Pnt` |
| `Pt.moveX` | `x: float -> pt: Pt -> Pt` | `Pnt.moveX` | `x: float -> pnt: Pnt -> Pnt` |
| `Pt.moveY` | `y: float -> pt: Pt -> Pt` | `Pnt.moveY` | `y: float -> pnt: Pnt -> Pnt` |
| — | *Z axis* | `Pnt.moveZ` | `z: float -> pnt: Pnt -> Pnt` |
| — | *plane or normal* | `Pnt.normalOf3Points` | `a: Pnt -> b: Pnt -> c: Pnt -> Vec` |
| — | *projection to the XY plane* | `Pnt.normalOfTwoPointsInXY` | `fromPnt: Pnt -> toPnt: Pnt -> Vec` |
| `Pt.notEqualsWithin` | `tol: float -> a: Pt -> b: Pt -> bool` | `Pnt.notEqualsWithin` | `tol: float -> a: Pnt -> b: Pnt -> bool` |
| `Pt.Origin` | `Pt` | `Pnt.Origin` | `Pnt` |
| `Pt.pointAtDistance` | `fromPt: Pt -> dirPt: Pt -> distance: float -> Pt` | `Pnt.pointAtDistance` | `fromPnt: Pnt -> dirPnt: Pnt -> distance: float -> Pnt` |
| `Pt.projectedParameterBetweenPoints` | `fromPt: Pt -> toPt: Pt -> testPt: Pt -> float` | `Pnt.projectedParameterBetweenPoints` | `fromPnt: Pnt -> toPnt: Pnt -> testPnt: Pnt -> float` |
| `Pt.projectedParameterOnUnitVc` | `fromPt: Pt -> uv: UnitVc -> testPt: Pt -> float` | `Pnt.projectedParameterOnUnitVec` | `fromPnt: Pnt -> uv: UnitVec -> testPnt: Pnt -> float` |
| `Pt.projectedParameterOnVc` | `fromPt: Pt -> v: Vc -> testPt: Pt -> float` | `Pnt.projectedParameterOnVec` | `fromPnt: Pnt -> v: Vec -> testPnt: Pnt -> float` |
| — | *projection to the XY plane* | `Pnt.projectToXYPlane` | `pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnX` | `r: Rotation2D -> p: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnXAround` | `cen: Pnt -> r: Rotation2D -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnXDegrees` | `angDegree: float -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnXDegreesAround` | `cen: Pnt -> angDegree: float -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnY` | `r: Rotation2D -> p: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnYAround` | `cen: Pnt -> r: Rotation2D -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnYDegrees` | `angDegree: float -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnYDegreesAround` | `cen: Pnt -> angDegree: float -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnZ` | `r: Rotation2D -> p: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnZAround` | `cen: Pnt -> r: Rotation2D -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnZDegrees` | `angDegree: float -> pnt: Pnt -> Pnt` |
| — | *rotation about a world axis* | `Pnt.rotateOnZDegreesAround` | `cen: Pnt -> angDegree: float -> pnt: Pnt -> Pnt` |
| `Pt.scale` | `f: float -> pt: Pt -> Pt` | `Pnt.scale` | `f: float -> pnt: Pnt -> Pnt` |
| `Pt.scaleOn` | `cen: Pt -> factor: float -> pt: Pt -> Pt` | `Pnt.scaleOn` | `cen: Pnt -> factor: float -> pnt: Pnt -> Pnt` |
| `Pt.snap` | `precision: float -> pt: Pt -> Pt` | `Pnt.snap` | `precision: float -> pnt: Pnt -> Pnt` |
| `Pt.snapIfClose` | `snapDistance: float -> snapTo: Pt -> pt: Pt -> Pt` | `Pnt.snapIfClose` | `snapDistance: float -> snapTo: Pnt -> pnt: Pnt -> Pnt` |
| `Pt.Zero` | `Pt` | `Pnt.Zero` | `Pnt` |
| `( * )` | `a: Pt * f: float -> Pt` | `( * )` | `a: Pnt * f: float -> Pnt` |
| `( * )` | `f: float * a: Pt -> Pt` | `( * )` | `f: float * a: Pnt -> Pnt` |
| `( + )` | `p: Pt * v: Vc -> Pt` | `( + )` | `p: Pnt * v: Vec -> Pnt` |
| `( + )` | `p: Pt * v: UnitVc -> Pt` | `( + )` | `p: Pnt * v: UnitVec -> Pnt` |
| `( + )` | `a: Pt * b: Pt -> Pt` | `( + )` | `a: Pnt * b: Pnt -> Pnt` |
| `( - )` | `a: Pt * b: Pt -> Vc` | `( - )` | `a: Pnt * b: Pnt -> Vec` |
| `( - )` | `a: Pt * b: Vc -> Pt` | `( - )` | `p: Pnt * v: Vec -> Pnt` |
| `( - )` | `a: Pt * b: UnitVc -> Pt` | `( - )` | `p: Pnt * v: UnitVec -> Pnt` |
| `( / )` | `p: Pt * f: float -> Pt` | `( / )` | `p: Pnt * f: float -> Pnt` |

## Rotation2D / Quaternion

| Rotation2D | Signature | Quaternion | Signature |
|:--|:--|:--|:--|
| `_.Sin` | `float` | — | *sine and cosine* |
| `_.Cos` | `float` | — | *sine and cosine* |
| — | *quaternion components* | `_.X` | `float` |
| — | *quaternion components* | `_.Y` | `float` |
| — | *quaternion components* | `_.Z` | `float` |
| — | *quaternion components* | `_.W` | `float` |
| `_.AddDegrees` | `deg: float -> Rotation2D` | — | *a 3D rotation also needs an axis* |
| `Rotation2D.addDegrees` | `deg: float -> r: Rotation2D -> Rotation2D` | — | *a 3D rotation also needs an axis* |
| `_.AddRadians` | `rad: float -> Rotation2D` | — | *a 3D rotation also needs an axis* |
| `Rotation2D.addRadians` | `rad: float -> r: Rotation2D -> Rotation2D` | — | *a 3D rotation also needs an axis* |
| `_.AngleInDegrees` | `float` | `_.AngleInDegrees` | `float` |
| `Rotation2D.angleInDegrees` | `r: Rotation2D -> float` | `Quaternion.angleInDegrees` | `q: Quaternion -> float` |
| `_.AngleInRadians` | `float` | `_.AngleInRadians` | `float` |
| `Rotation2D.angleInRadians` | `r: Rotation2D -> float` | `Quaternion.angleInRadians` | `q: Quaternion -> float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `Rotation2D.asFSharpCode` | `r: Rotation2D -> string` | `Quaternion.asFSharpCode` | `q: Quaternion -> string` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `Rotation2D.asString` | `r: Rotation2D -> string` | `Quaternion.asString` | `q: Quaternion -> string` |
| — | *quaternion components* | `_.Axis` | `Vec` |
| — | *quaternion components* | `Quaternion.axis` | `q: Quaternion -> Vec` |
| — | *quaternion components* | `_.Conjugate` | `Quaternion` |
| — | *quaternion components* | `Quaternion.conjugate` | `q: Quaternion -> Quaternion` |
| `_.Half` | `Rotation2D` | `_.Half` | `Quaternion` |
| `Rotation2D.half` | `rotation: Rotation2D -> Rotation2D` | `Quaternion.half` | `rotation: Quaternion -> Quaternion` |
| `_.Inverse` | `Rotation2D` | `_.Inverse` | `Quaternion` |
| `Rotation2D.inverse` | `r: Rotation2D -> Rotation2D` | `Quaternion.inverse` | `q: Quaternion -> Quaternion` |
| — | *quaternion renormalization API* | `_.Normalize` | `unit -> Quaternion` |
| — | *quaternion renormalization API* | `Quaternion.normalize` | `q: Quaternion -> Quaternion` |
| `_.ScaleAngle` | `factor: float -> Rotation2D` | `_.ScaleAngle` | `factor: float -> Quaternion` |
| `Rotation2D.scaleAngle` | `factor: float -> rotation: Rotation2D -> Rotation2D` | `Quaternion.scaleAngle` | `factor: float -> rotation: Quaternion -> Quaternion` |
| `_.Slerp` | `finish: Rotation2D * factor: float -> Rotation2D` | `_.Slerp` | `finish: Quaternion * factor: float -> Quaternion` |
| `Rotation2D.slerp` | `start: Rotation2D -> finish: Rotation2D -> factor: float -> Rotation2D` | `Quaternion.slerp` | `start: Quaternion -> finish: Quaternion -> factor: float -> Quaternion` |
| — | *quaternions q and -q represent the same rotation* | `_.SlerpEncoded` | `finish: Quaternion * factor: float -> Quaternion` |
| — | *quaternions q and -q represent the same rotation* | `Quaternion.slerpEncoded` | `start: Quaternion -> finish: Quaternion -> factor: float -> Quaternion` |
| `_.Then` | `ro: Rotation2D -> Rotation2D` | `_.Then` | `other: Quaternion -> Quaternion` |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *replace angle while retaining the 3D axis* | `_.WithAngleInDegrees` | `angleInDegrees: float -> Quaternion` |
| — | *replace angle while retaining the 3D axis* | `Quaternion.withAngleInDegrees` | `angleInDegrees: float -> q: Quaternion -> Quaternion` |
| — | *replace angle while retaining the 3D axis* | `_.WithAngleInRadians` | `angleInRadians: float -> Quaternion` |
| — | *replace angle while retaining the 3D axis* | `Quaternion.withAngleInRadians` | `angleInRadians: float -> q: Quaternion -> Quaternion` |
| **Other static members** | | | |
| `Rotation2D.andThen` | `ro: Rotation2D -> r: Rotation2D -> Rotation2D` | `Quaternion.andThen` | `next: Quaternion -> q: Quaternion -> Quaternion` |
| `Rotation2D.create` | `sine: float -> cosine: float -> Rotation2D` | `Quaternion.create` | `x: float * y: float * z: float * w: float -> Quaternion` |
| `Rotation2D.createFromCosine` | `cos: float -> Rotation2D` | — | *sine and cosine* |
| `Rotation2D.createFromDegrees` | `deg: float -> Rotation2D` | — | *a 3D rotation also needs an axis* |
| — | *rotation about an axis vector* | `Quaternion.createFromDegreesUnitVec` | `axis: UnitVec -> angleInDegrees: float -> Quaternion` |
| — | *rotation about an axis vector* | `Quaternion.createFromDegreesVec` | `axis: Vec -> angleInDegrees: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerXYZDegrees` | `degreesX: float -> degreesY: float -> degreesZ: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerXYZRadians` | `radiansX: float -> radiansY: float -> radiansZ: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerXZYDegrees` | `degreesX: float -> degreesZ: float -> degreesY: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerXZYRadians` | `radiansX: float -> radiansZ: float -> radiansY: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerYXZDegrees` | `degreesY: float -> degreesX: float -> degreesZ: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerYXZRadians` | `radiansY: float -> radiansX: float -> radiansZ: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerYZXDegrees` | `degreesY: float -> degreesZ: float -> degreesX: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerYZXRadians` | `radiansY: float -> radiansZ: float -> radiansX: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerZXYDegrees` | `degreesZ: float -> degreesX: float -> degreesY: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerZXYRadians` | `radiansZ: float -> radiansX: float -> radiansY: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerZYXDegrees` | `degreesZ: float -> degreesY: float -> degreesX: float -> Quaternion` |
| — | *quaternion components* | `Quaternion.createFromEulerZYXRadians` | `radiansZ: float -> radiansY: float -> radiansX: float -> Quaternion` |
| `Rotation2D.createFromRadians` | `rad: float -> Rotation2D` | — | *a 3D rotation also needs an axis* |
| — | *rotation about an axis vector* | `Quaternion.createFromRadiansUnitVec` | `axis: UnitVec -> angleInRadians: float -> Quaternion` |
| — | *rotation about an axis vector* | `Quaternion.createFromRadiansVec` | `axis: Vec -> angleInRadians: float -> Quaternion` |
| — | *transformation matrix* | `Quaternion.createFromRigidMatrix` | `orthoMatrix: RigidMatrix -> Quaternion` |
| `Rotation2D.createFromSine` | `sin: float -> Rotation2D` | — | *sine and cosine* |
| `Rotation2D.createFromUnitVcs` | `a: UnitVc -> b: UnitVc -> Rotation2D` | `Quaternion.createFromUnitVecs` | `vecFrom: UnitVec -> vecTo: UnitVec -> Quaternion` |
| `Rotation2D.createFromVcs` | `a: Vc -> b: Vc -> Rotation2D` | `Quaternion.createFromVecs` | `vecFrom: Vec -> vecTo: Vec -> Quaternion` |
| `Rotation2D.createUnchecked` | `sine: float * cosine: float -> Rotation2D` | `Quaternion.createUnchecked` | `x: float * y: float * z: float * w: float -> Quaternion` |
| `Rotation2D.equalsExact` | `a: Rotation2D -> b: Rotation2D -> bool` | `Quaternion.equalsExact` | `a: Quaternion -> b: Quaternion -> bool` |
| — | *quaternions q and -q represent the same rotation* | `Quaternion.equalsRotationWithin` | `tolerance: float -> a: Quaternion -> b: Quaternion -> bool` |
| `Rotation2D.equalsWithin` | `tol: float -> a: Rotation2D -> b: Rotation2D -> bool` | `Quaternion.equalsWithin` | `tolerance: float -> a: Quaternion -> b: Quaternion -> bool` |
| `Rotation2D.Identity` | `Rotation2D` | `Quaternion.Identity` | `Quaternion` |
| — | *quaternion composition and application operators* | `Quaternion.multiply` | `l: Quaternion * r: Quaternion -> Quaternion` |
| — | *quaternion components* | `Quaternion.toEulerAnglesZYX` | `q: Quaternion -> float * float * float` |
| — | *transformation matrix* | `Quaternion.tryCreateFromMatrix` | `matrix: Matrix -> Quaternion voption` |
| — | *quaternion composition and application operators* | `( *** )` | `l: Quaternion * r: Quaternion -> Quaternion` |
| — | *quaternion composition and application operators* | `( *** )` | `v: Vec * q: Quaternion -> Vec` |
| — | *quaternion composition and application operators* | `( *** )` | `v: UnitVec * q: Quaternion -> UnitVec` |
| — | *quaternion composition and application operators* | `( *** )` | `p: Pnt * q: Quaternion -> Pnt` |

## PPlane

| PPlane | Signature |
|:--|:--|
| `_.OriginX` | `float` |
| `_.OriginY` | `float` |
| `_.OriginZ` | `float` |
| `_.XAxisX` | `float` |
| `_.XAxisY` | `float` |
| `_.XAxisZ` | `float` |
| `_.YAxisX` | `float` |
| `_.YAxisY` | `float` |
| `_.YAxisZ` | `float` |
| `_.ZAxisX` | `float` |
| `_.ZAxisY` | `float` |
| `_.ZAxisZ` | `float` |
| `_.Angle90ToLine` | `ln: Line3D -> float` |
| `PPlane.angle90ToLine` | `ln: Line3D -> pl: PPlane -> float` |
| `_.Angle90ToPlane` | `pl: PPlane -> float` |
| `PPlane.angle90ToPlane` | `other: PPlane -> pl: PPlane -> float` |
| `_.Angle90ToVec` | `v: Vec -> float` |
| `_.Angle90ToVec` | `v: UnitVec -> float` |
| `PPlane.angle90ToVec` | `v: Vec -> pl: PPlane -> float` |
| `_.AsFSharpCode` | `string` |
| `PPlane.asFSharpCode` | `pl: PPlane -> string` |
| `_.AsString` | `string` |
| `PPlane.asString` | `pl: PPlane -> string` |
| `_.ClosestParameters` | `p: Pnt -> float * float` |
| `PPlane.closestParameters` | `p: Pnt -> pl: PPlane -> float * float` |
| `_.ClosestPoint` | `pnt: Pnt -> Pnt` |
| `PPlane.closestPoint` | `pnt: Pnt -> pl: PPlane -> Pnt` |
| `_.DistanceToPnt` | `pnt: Pnt -> float` |
| `PPlane.distanceToPnt` | `pnt: Pnt -> pl: PPlane -> float` |
| `_.DistanceToPntSigned` | `pnt: Pnt -> float` |
| `PPlane.distanceToPntSigned` | `pnt: Pnt -> pl: PPlane -> float` |
| `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `PPlane.distanceToXYZ` | `x: float -> y: float -> z: float -> pl: PPlane -> float` |
| `_.DistanceToXYZSigned` | `x: float * y: float * z: float -> float` |
| `PPlane.distanceToXYZSigned` | `x: float -> y: float -> z: float -> pl: PPlane -> float` |
| `_.EvaluateAt` | `px: float * py: float -> Pnt` |
| `PPlane.evaluateAt` | `px: float -> py: float -> pl: PPlane -> Pnt` |
| `_.EvaluateAtXYZ` | `px: float * py: float * pz: float -> Pnt` |
| `PPlane.evaluateAtXYZ` | `px: float -> py: float -> pz: float -> pl: PPlane -> Pnt` |
| `_.IsCoincidentTo` | `other: PPlane * ?distanceTolerance: float * ?minCosine: float<cosine> -> bool` |
| `PPlane.areCoincident` | `distanceTolerance: float -> minCosine: float<cosine> -> a: PPlane -> b: PPlane -> bool` |
| `_.Move` | `v: Vec -> PPlane` |
| `PPlane.move` | `translation: Vec -> pl: PPlane -> PPlane` |
| `_.MoveX` | `distance: float -> PPlane` |
| `PPlane.moveX` | `x: float -> pl: PPlane -> PPlane` |
| `_.MoveY` | `distance: float -> PPlane` |
| `PPlane.moveY` | `y: float -> pl: PPlane -> PPlane` |
| `_.MoveZ` | `distance: float -> PPlane` |
| `PPlane.moveZ` | `z: float -> pl: PPlane -> PPlane` |
| `_.Origin` | `Pnt` |
| `_.PlaneAtClosestPnt` | `pnt: Pnt -> PPlane` |
| `PPlane.planeAtClosestPnt` | `pnt: Pnt -> pl: PPlane -> PPlane` |
| `_.PointParameters` | `pnt: Pnt -> float * float * float` |
| `PPlane.pointParameters` | `pnt: Pnt -> pl: PPlane -> float * float * float` |
| `_.Rotate` | `q: Quaternion -> PPlane` |
| `PPlane.rotate` | `q: Quaternion -> pl: PPlane -> PPlane` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> PPlane` |
| `PPlane.rotateAround` | `cen: Pnt -> q: Quaternion -> pl: PPlane -> PPlane` |
| `_.Scale` | `factor: float -> PPlane` |
| `PPlane.scale` | `factor: float -> pl: PPlane -> PPlane` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> PPlane` |
| `PPlane.scaleOn` | `cen: Pnt -> factor: float -> pl: PPlane -> PPlane` |
| `_.ToString` | `unit -> string` |
| `_.TransformRigid` | `m: RigidMatrix -> PPlane` |
| `PPlane.transformRigid` | `m: RigidMatrix -> pl: PPlane -> PPlane` |
| `_.XAxis` | `UnitVec` |
| `_.YAxis` | `UnitVec` |
| `_.ZAxis` | `UnitVec` |
| **Other static members** | |
| `PPlane.angle90ToUnitVec` | `v: UnitVec -> pl: PPlane -> float` |
| `PPlane.create` | `xAxis: UnitVec -> yAxis: UnitVec -> zAxis: UnitVec -> origin: Pnt -> PPlane` |
| `PPlane.createFrom3Points` | `origin: Pnt -> xPnt: Pnt -> yPnt: Pnt -> PPlane` |
| `PPlane.createFromAxesUnchecked` | `origin: Pnt * xAxis: UnitVec * yAxis: UnitVec * zAxis: UnitVec -> PPlane` |
| `PPlane.createFromNormal` | `normal: Vec -> origin: Pnt -> PPlane` |
| `PPlane.createFromUnitNormal` | `normal: UnitVec -> origin: Pnt -> PPlane` |
| `PPlane.createFromUnitXAxisAndNormal` | `normal: UnitVec -> xAxis: UnitVec -> origin: Pnt -> PPlane` |
| `PPlane.createFromUnitXAxisAndYAxis` | `xAxis: UnitVec -> yAxis: UnitVec -> origin: Pnt -> PPlane` |
| `PPlane.createFromXAxisAndNormal` | `normal: Vec -> xAxis: Vec -> origin: Pnt -> PPlane` |
| `PPlane.createFromXAxisAndYAxis` | `xAxis: Vec -> yAxis: Vec -> origin: Pnt -> PPlane` |
| `PPlane.createUnchecked` | `originX: float * originY: float * originZ: float * xAxisX: float * xAxisY: float * xAxisZ: float * yAxisX: float * yAxisY: float * yAxisZ: float * zAxisX: float * zAxisY: float * zAxisZ: float -> PPlane` |
| `PPlane.doLinePlaneIntersect` | `ln: Line3D -> pl: PPlane -> bool` |
| `PPlane.equalsExact` | `a: PPlane -> b: PPlane -> bool` |
| `PPlane.equalsWithin` | `tol: float -> a: PPlane -> b: PPlane -> bool` |
| `PPlane.flipOnLocalX` | `pl: PPlane -> PPlane` |
| `PPlane.flipOnLocalY` | `pl: PPlane -> PPlane` |
| `PPlane.intersect` | `a: PPlane -> b: PPlane -> Line3D` |
| `PPlane.intersectLine` | `ln: Line3D -> pl: PPlane -> Pnt` |
| `PPlane.intersectRay` | `ln: Line3D -> pl: PPlane -> float` |
| `PPlane.intersectRayAllParameters` | `ln: Line3D -> pl: PPlane -> float * float * float` |
| `PPlane.moveAlongLocalX` | `d: float -> pl: PPlane -> PPlane` |
| `PPlane.moveAlongLocalY` | `d: float -> pl: PPlane -> PPlane` |
| `PPlane.moveAlongLocalZ` | `d: float -> pl: PPlane -> PPlane` |
| `PPlane.notEqualsWithin` | `tol: float -> a: PPlane -> b: PPlane -> bool` |
| `PPlane.offset` | `d: float -> pl: PPlane -> PPlane` |
| `PPlane.rotateOnLocalZ180` | `pl: PPlane -> PPlane` |
| `PPlane.rotateOnLocalZ180IfYNegative` | `pl: PPlane -> PPlane` |
| `PPlane.rotateOnLocalZDegrees` | `angDegree: float -> pl: PPlane -> PPlane` |
| `PPlane.rotateOnLocalZRadians` | `angRadians: float -> pl: PPlane -> PPlane` |
| `PPlane.tryIntersect` | `a: PPlane -> b: PPlane -> Line3D voption` |
| `PPlane.tryIntersectLine` | `ln: Line3D -> pl: PPlane -> Pnt voption` |
| `PPlane.tryIntersectRay` | `ln: Line3D -> pl: PPlane -> float voption` |
| `PPlane.tryIntersectRayAllParameters` | `ln: Line3D -> pl: PPlane -> (float * float * float) voption` |
| `PPlane.withOrigin` | `pnt: Pnt -> pl: PPlane -> PPlane` |
| `PPlane.withOriginX` | `x: float -> pl: PPlane -> PPlane` |
| `PPlane.withOriginY` | `y: float -> pl: PPlane -> PPlane` |
| `PPlane.withOriginZ` | `z: float -> pl: PPlane -> PPlane` |
| `PPlane.WorldBack` | `PPlane` |
| `PPlane.WorldBottom` | `PPlane` |
| `PPlane.WorldFront` | `PPlane` |
| `PPlane.WorldLeft` | `PPlane` |
| `PPlane.WorldMinusXMinusY` | `PPlane` |
| `PPlane.WorldMinusYX` | `PPlane` |
| `PPlane.WorldRight` | `PPlane` |
| `PPlane.WorldTop` | `PPlane` |
| `PPlane.WorldXMinusY` | `PPlane` |
| `PPlane.WorldXY` | `PPlane` |
| `PPlane.WorldYMinusX` | `PPlane` |

## Matrix

| Matrix | Signature |
|:--|:--|
| `new` | `m11: float * m21: float * m31: float * x41: float * m12: float * m22: float * m32: float * y42: float * m13: float * m23: float * m33: float * z43: float * m14: float * m24: float * m34: float * m44: float -> Matrix` |
| `_.M11` | `float` |
| `_.M21` | `float` |
| `_.M31` | `float` |
| `_.X41` | `float` |
| `_.M12` | `float` |
| `_.M22` | `float` |
| `_.M32` | `float` |
| `_.Y42` | `float` |
| `_.M13` | `float` |
| `_.M23` | `float` |
| `_.M33` | `float` |
| `_.Z43` | `float` |
| `_.M14` | `float` |
| `_.M24` | `float` |
| `_.M34` | `float` |
| `_.M44` | `float` |
| `_.AsFSharpCode` | `string` |
| `Matrix.asFSharpCode` | `m: Matrix -> string` |
| `_.AsString` | `string` |
| `Matrix.asString` | `m: Matrix -> string` |
| `_.ColumnVector1` | `Vec` |
| `Matrix.columnVector1` | `m: Matrix -> Vec` |
| `_.ColumnVector2` | `Vec` |
| `Matrix.columnVector2` | `m: Matrix -> Vec` |
| `_.ColumnVector3` | `Vec` |
| `Matrix.columnVector3` | `m: Matrix -> Vec` |
| `_.Decompose` | `unit -> MatrixDecomposition` |
| `Matrix.decompose` | `m: Matrix -> MatrixDecomposition` |
| `_.Determinant` | `float` |
| `Matrix.determinant` | `m: Matrix -> float` |
| `_.Interpolate` | `finish: Matrix * factor: float -> Matrix` |
| `Matrix.interpolate` | `start: Matrix -> finish: Matrix -> factor: float -> Matrix` |
| `_.Inverse` | `Matrix` |
| `Matrix.inverse` | `m: Matrix -> Matrix` |
| `_.IsAffine` | `bool` |
| `Matrix.isAffine` | `m: Matrix -> bool` |
| `_.IsIdentity` | `bool` |
| `Matrix.isIdentity` | `m: Matrix -> bool` |
| `_.IsMirroring` | `bool` |
| `Matrix.isMirroring` | `m: Matrix -> bool` |
| `_.IsOnlyTranslating` | `bool` |
| `Matrix.isOnlyTranslating` | `m: Matrix -> bool` |
| `_.IsOrthogonal` | `bool` |
| `Matrix.isOrthogonal` | `m: Matrix -> bool` |
| `_.IsProjecting` | `bool` |
| `Matrix.isProjecting` | `m: Matrix -> bool` |
| `_.IsReflecting` | `bool` |
| `Matrix.isReflecting` | `m: Matrix -> bool` |
| `_.IsScaling` | `bool` |
| `Matrix.isScaling` | `m: Matrix -> bool` |
| `_.IsTranslating` | `bool` |
| `Matrix.isTranslating` | `m: Matrix -> bool` |
| `_.Then` | `other: Matrix -> Matrix` |
| `_.ToArrayByColumns` | `float array` |
| `Matrix.toArrayByColumns` | `m: Matrix -> float array` |
| `_.ToArrayByRows` | `float array` |
| `Matrix.toArrayByRows` | `m: Matrix -> float array` |
| `_.ToString` | `unit -> string` |
| `_.Translation` | `Vec` |
| `Matrix.translation` | `m: Matrix -> Vec` |
| `_.TryDecompose` | `unit -> MatrixDecomposition voption` |
| `Matrix.tryDecompose` | `m: Matrix -> MatrixDecomposition voption` |
| **Other static members** | |
| `Matrix.addTranslation` | `v: Vec -> m: Matrix -> Matrix` |
| `Matrix.addTranslationXYZ` | `x: float -> y: float -> z: float -> m: Matrix -> Matrix` |
| `Matrix.andThen` | `next: Matrix -> m: Matrix -> Matrix` |
| `Matrix.createFromArrayByColumns` | `xs: float array -> Matrix` |
| `Matrix.createFromArrayByRows` | `xs: float array -> Matrix` |
| `Matrix.createFromDecomposition` | `d: MatrixDecomposition -> Matrix` |
| `Matrix.createFromQuaternion` | `quaternion: Quaternion -> Matrix` |
| `Matrix.createFromRigidMatrix` | `m: RigidMatrix -> Matrix` |
| `Matrix.createLookAt` | `up: Vec -> eye: Pnt -> target: Pnt -> Matrix` |
| `Matrix.createLookAtZUp` | `eye: Pnt -> target: Pnt -> Matrix` |
| `Matrix.createMirror` | `p: PPlane -> Matrix` |
| `Matrix.createPerspectiveAlongNegZ` | `width: float * height: float * nearPlaneDistance: float * farPlaneDistance: float -> Matrix` |
| `Matrix.createPerspectiveAlongPosY` | `width: float * height: float * nearPlaneDistance: float * farPlaneDistance: float -> Matrix` |
| `Matrix.createPerspectiveLookAt` | `eye: Pnt * target: Pnt * up: Vec * width: float * height: float * nearPlaneDistance: float * farPlaneDistance: float -> Matrix` |
| `Matrix.createPerspectiveLookAtZUp` | `eye: Pnt * target: Pnt * width: float * height: float * nearPlaneDistance: float * farPlaneDistance: float -> Matrix` |
| `Matrix.createPlaneToPlane` | `fromPlane: PPlane -> toPlane: PPlane -> Matrix` |
| `Matrix.createRotationFromDegreesUnitVec` | `axis: UnitVec -> angleDegrees: float -> Matrix` |
| `Matrix.createRotationFromDegreesUnitVecAround` | `cen: Pnt -> axis: UnitVec -> angleDegrees: float -> Matrix` |
| `Matrix.createRotationFromDegreesVec` | `axis: Vec -> angleDegrees: float -> Matrix` |
| `Matrix.createRotationFromDegreesVecAround` | `cen: Pnt -> axis: Vec -> angleDegrees: float -> Matrix` |
| `Matrix.createRotationFromRadiansUnitVec` | `axis: UnitVec -> angleRadians: float -> Matrix` |
| `Matrix.createRotationFromRadiansUnitVecAround` | `cen: Pnt -> axis: UnitVec -> angleRadians: float -> Matrix` |
| `Matrix.createRotationFromRadiansVec` | `axis: Vec -> angleRadians: float -> Matrix` |
| `Matrix.createRotationFromRadiansVecAround` | `cen: Pnt -> axis: Vec -> angleRadians: float -> Matrix` |
| `Matrix.createRotationFromUnitVecs` | `vecFrom: UnitVec -> vecTo: UnitVec -> Matrix` |
| `Matrix.createRotationFromVecs` | `vecFrom: Vec -> vecTo: Vec -> Matrix` |
| `Matrix.createRotationXDegrees` | `angleDegrees: float -> Matrix` |
| `Matrix.createRotationXRadians` | `angleRadians: float -> Matrix` |
| `Matrix.createRotationYDegrees` | `angleDegrees: float -> Matrix` |
| `Matrix.createRotationYRadians` | `angleRadians: float -> Matrix` |
| `Matrix.createRotationZDegrees` | `angleDegrees: float -> Matrix` |
| `Matrix.createRotationZRadians` | `angleRadians: float -> Matrix` |
| `Matrix.createScale` | `x: float -> y: float -> z: float -> Matrix` |
| `Matrix.createShear` | `xy: float * xz: float * yx: float * yz: float * zx: float * zy: float -> Matrix` |
| `Matrix.createToPlane` | `p: PPlane -> Matrix` |
| `Matrix.createTranslation` | `v: Vec -> Matrix` |
| `Matrix.createTranslationXYZ` | `x: float -> y: float -> z: float -> Matrix` |
| `Matrix.equalsExact` | `a: Matrix -> b: Matrix -> bool` |
| `Matrix.equalsWithin` | `tol: float -> a: Matrix -> b: Matrix -> bool` |
| `Matrix.Identity` | `Matrix` |
| `Matrix.multiply` | `matrixA: Matrix * matrixB: Matrix -> Matrix` |
| `Matrix.transformPntXYZ` | `x: float -> y: float -> z: float -> m: Matrix -> Pnt` |
| `Matrix.transformVecXYZ` | `x: float -> y: float -> z: float -> m: Matrix -> Vec` |
| `Matrix.transpose` | `m: Matrix -> Matrix` |
| `( *** )` | `matrixA: Matrix * matrixB: Matrix -> Matrix` |
| `( *** )` | `v: Vec * m: Matrix -> Vec` |
| `( *** )` | `p: Pnt * m: Matrix -> Pnt` |

## RigidMatrix

| RigidMatrix | Signature |
|:--|:--|
| `_.M11` | `float` |
| `_.M21` | `float` |
| `_.M31` | `float` |
| `_.X41` | `float` |
| `_.M12` | `float` |
| `_.M22` | `float` |
| `_.M32` | `float` |
| `_.Y42` | `float` |
| `_.M13` | `float` |
| `_.M23` | `float` |
| `_.M33` | `float` |
| `_.Z43` | `float` |
| `_.AsFSharpCode` | `string` |
| `RigidMatrix.asFSharpCode` | `m: RigidMatrix -> string` |
| `_.AsString` | `string` |
| `RigidMatrix.asString` | `m: RigidMatrix -> string` |
| `_.ColumnVector1` | `Vec` |
| `RigidMatrix.columnVector1` | `m: RigidMatrix -> Vec` |
| `_.ColumnVector2` | `Vec` |
| `RigidMatrix.columnVector2` | `m: RigidMatrix -> Vec` |
| `_.ColumnVector3` | `Vec` |
| `RigidMatrix.columnVector3` | `m: RigidMatrix -> Vec` |
| `_.Decompose` | `unit -> Quaternion * Vec` |
| `RigidMatrix.decompose` | `m: RigidMatrix -> Quaternion * Vec` |
| `_.Interpolate` | `finish: RigidMatrix * factor: float -> RigidMatrix` |
| `RigidMatrix.interpolate` | `start: RigidMatrix -> finish: RigidMatrix -> factor: float -> RigidMatrix` |
| `_.Inverse` | `RigidMatrix` |
| `RigidMatrix.inverse` | `m: RigidMatrix -> RigidMatrix` |
| `_.IsIdentity` | `bool` |
| `RigidMatrix.isIdentity` | `m: RigidMatrix -> bool` |
| `_.Then` | `other: RigidMatrix -> RigidMatrix` |
| `_.ToArrayByColumns` | `float array` |
| `RigidMatrix.toArrayByColumns` | `m: RigidMatrix -> float array` |
| `_.ToArrayByRows` | `float array` |
| `RigidMatrix.toArrayByRows` | `m: RigidMatrix -> float array` |
| `_.ToMatrix` | `Matrix` |
| `_.ToString` | `unit -> string` |
| `_.Translation` | `Vec` |
| `RigidMatrix.translation` | `m: RigidMatrix -> Vec` |
| **Other static members** | |
| `RigidMatrix.addTranslation` | `v: Vec -> m: RigidMatrix -> RigidMatrix` |
| `RigidMatrix.addTranslationXYZ` | `x: float -> y: float -> z: float -> m: RigidMatrix -> RigidMatrix` |
| `RigidMatrix.andThen` | `next: RigidMatrix -> m: RigidMatrix -> RigidMatrix` |
| `RigidMatrix.create` | `m11: float * m21: float * m31: float * x41: float * m12: float * m22: float * m32: float * y42: float * m13: float * m23: float * m33: float * z43: float -> RigidMatrix` |
| `RigidMatrix.createFromMatrix` | `m: Matrix -> RigidMatrix` |
| `RigidMatrix.createFromQuaternion` | `quaternion: Quaternion -> RigidMatrix` |
| `RigidMatrix.createFromTranslationAndQuaternion` | `rotation: Quaternion -> translation: Vec -> RigidMatrix` |
| `RigidMatrix.createPlaneToPlane` | `fromPlane: PPlane -> toPlane: PPlane -> RigidMatrix` |
| `RigidMatrix.createRotationFromDegreesUnitVec` | `axis: UnitVec -> angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromDegreesUnitVecAround` | `cen: Pnt -> axis: UnitVec -> angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromDegreesVec` | `axis: Vec -> angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromDegreesVecAround` | `cen: Pnt -> axis: Vec -> angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromRadiansUnitVec` | `axis: UnitVec -> angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromRadiansUnitVecAround` | `cen: Pnt -> axis: UnitVec -> angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromRadiansVec` | `axis: Vec -> angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromRadiansVecAround` | `cen: Pnt -> axis: Vec -> angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createRotationFromUnitVecs` | `vecFrom: UnitVec -> vecTo: UnitVec -> RigidMatrix` |
| `RigidMatrix.createRotationFromVecs` | `vecFrom: Vec -> vecTo: Vec -> RigidMatrix` |
| `RigidMatrix.createRotationXDegrees` | `angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationXRadians` | `angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createRotationYDegrees` | `angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationYRadians` | `angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createRotationZDegrees` | `angleDegrees: float -> RigidMatrix` |
| `RigidMatrix.createRotationZRadians` | `angleRadians: float -> RigidMatrix` |
| `RigidMatrix.createToPlane` | `p: PPlane -> RigidMatrix` |
| `RigidMatrix.createTranslation` | `v: Vec -> RigidMatrix` |
| `RigidMatrix.createTranslationX` | `x: float -> RigidMatrix` |
| `RigidMatrix.createTranslationXYZ` | `x: float -> y: float -> z: float -> RigidMatrix` |
| `RigidMatrix.createTranslationY` | `y: float -> RigidMatrix` |
| `RigidMatrix.createTranslationZ` | `z: float -> RigidMatrix` |
| `RigidMatrix.equalsExact` | `a: RigidMatrix -> b: RigidMatrix -> bool` |
| `RigidMatrix.equalsWithin` | `tol: float -> a: RigidMatrix -> b: RigidMatrix -> bool` |
| `RigidMatrix.Identity` | `RigidMatrix` |
| `RigidMatrix.multiply` | `matrixA: RigidMatrix * matrixB: RigidMatrix -> RigidMatrix` |
| `RigidMatrix.removeTranslation` | `m: RigidMatrix -> RigidMatrix` |
| `RigidMatrix.transformPntXYZ` | `x: float -> y: float -> z: float -> m: RigidMatrix -> Pnt` |
| `RigidMatrix.transformVecXYZ` | `x: float -> y: float -> z: float -> m: RigidMatrix -> Vec` |
| `RigidMatrix.tryCreateFromMatrix` | `m: Matrix -> RigidMatrix voption` |
| `( *** )` | `matrixA: RigidMatrix * matrixB: RigidMatrix -> RigidMatrix` |
| `( *** )` | `v: Vec * m: RigidMatrix -> Vec` |
| `( *** )` | `v: UnitVec * m: RigidMatrix -> UnitVec` |
| `( *** )` | `v: Pnt * m: RigidMatrix -> Pnt` |

## Line2D / Line3D

| Line2D | Signature | Line3D | Signature |
|:--|:--|:--|:--|
| `new` | `fromPt: Pt * toPt: Pt -> Line2D` | `new` | `fromPnt: Pnt * toPnt: Pnt -> Line3D` |
| `new` | `fromX: float * fromY: float * toX: float * toY: float -> Line2D` | `new` | `fromX: float * fromY: float * fromZ: float * toX: float * toY: float * toZ: float -> Line3D` |
| `_.FromX` | `float` | `_.FromX` | `float` |
| `_.FromY` | `float` | `_.FromY` | `float` |
| `_.ToX` | `float` | `_.ToX` | `float` |
| `_.ToY` | `float` | `_.ToY` | `float` |
| — | *Z axis* | `_.FromZ` | `float` |
| — | *Z axis* | `_.ToZ` | `float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `Line2D.asFSharpCode` | `l: Line2D -> string` | `Line3D.asFSharpCode` | `ln: Line3D -> string` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `Line2D.asString` | `l: Line2D -> string` | `Line3D.asString` | `ln: Line3D -> string` |
| `_.ClosestParameter` | `p: Pt -> float` | `_.ClosestParameter` | `p: Pnt -> float` |
| `Line2D.closestParameter` | `p: Pt -> ln: Line2D -> float` | `Line3D.closestParameter` | `p: Pnt -> ln: Line3D -> float` |
| `_.ClosestParameters` | `lnB: Line2D -> float * float` | `_.ClosestParameters` | `lnB: Line3D -> float * float` |
| `Line2D.closestParameters` | `lnA: Line2D -> lnB: Line2D -> float * float` | `Line3D.closestParameters` | `lnA: Line3D -> lnB: Line3D -> float * float` |
| `_.ClosestParameterXY` | `x: float * y: float -> float` | `_.ClosestParameterXYZ` | `x: float * y: float * z: float -> float` |
| `Line2D.closestParameterXY` | `x: float -> y: float -> ln: Line2D -> float` | `Line3D.closestParameterXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.ClosestPoint` | `p: Pt -> Pt` | `_.ClosestPoint` | `p: Pnt -> Pnt` |
| `Line2D.closestPoint` | `p: Pt -> ln: Line2D -> Pt` | `Line3D.closestPoint` | `p: Pnt -> ln: Line3D -> Pnt` |
| `_.ClosestPoints` | `lnB: Line2D -> Pt * Pt` | `_.ClosestPoints` | `lnB: Line3D -> Pnt * Pnt` |
| `Line2D.closestPoints` | `lnA: Line2D -> lnB: Line2D -> Pt * Pt` | `Line3D.closestPoints` | `lnA: Line3D -> lnB: Line3D -> Pnt * Pnt` |
| `_.DistanceRayPoint` | `p: Pt -> float` | `_.DistanceRayPoint` | `p: Pnt -> float` |
| `Line2D.distanceRayPoint` | `p: Pt -> ln: Line2D -> float` | `Line3D.distanceRayPoint` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceRayPointSq` | `p: Pt -> float` | `_.DistanceRayPointSq` | `p: Pnt -> float` |
| `Line2D.distanceRayPointSq` | `p: Pt -> ln: Line2D -> float` | `Line3D.distanceRayPointSq` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceRayXY` | `x: float * y: float -> float` | `_.DistanceRayXYZ` | `x: float * y: float * z: float -> float` |
| `Line2D.distanceRayXY` | `x: float -> y: float -> ln: Line2D -> float` | `Line3D.distanceRayXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.DistanceRayXYSq` | `x: float * y: float -> float` | `_.DistanceRayXYZSq` | `x: float * y: float * z: float -> float` |
| `Line2D.distanceRayXYSq` | `x: float -> y: float -> ln: Line2D -> float` | `Line3D.distanceRayXYZSq` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.DistanceToPt` | `p: Pt -> float` | `_.DistanceToPnt` | `p: Pnt -> float` |
| `Line2D.distanceToPt` | `p: Pt -> ln: Line2D -> float` | `Line3D.distanceToPnt` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceToPtSq` | `p: Pt -> float` | `_.DistanceToPntSq` | `p: Pnt -> float` |
| `Line2D.distanceToPtSq` | `p: Pt -> ln: Line2D -> float` | `Line3D.distanceToPntSq` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceToXY` | `x: float * y: float -> float` | `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `Line2D.distanceToXY` | `x: float -> y: float -> ln: Line2D -> float` | `Line3D.distanceToXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.DistanceToXYSq` | `x: float * y: float -> float` | `_.DistanceToXYZSq` | `x: float * y: float * z: float -> float` |
| `Line2D.distanceToXYSq` | `x: float -> y: float -> ln: Line2D -> float` | `Line3D.distanceToXYZSq` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.End` | `Pt` | `_.End` | `Pnt` |
| `_.EvaluateAt` | `p: float -> Pt` | `_.EvaluateAt` | `p: float -> Pnt` |
| `Line2D.evaluateAt` | `t: float -> ln: Line2D -> Pt` | `Line3D.evaluateAt` | `t: float -> ln: Line3D -> Pnt` |
| `_.Extend` | `distAtStart: float * distAtEnd: float -> Line2D` | `_.Extend` | `distAtStart: float * distAtEnd: float -> Line3D` |
| `Line2D.extend` | `distAtStart: float -> distAtEnd: float -> ln: Line2D -> Line2D` | `Line3D.extend` | `distAtStart: float -> distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendEnd` | `distAtEnd: float -> Line2D` | `_.ExtendEnd` | `distAtEnd: float -> Line3D` |
| `Line2D.extendEnd` | `distAtEnd: float -> ln: Line2D -> Line2D` | `Line3D.extendEnd` | `distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendEndRelative` | `relAtEnd: float -> Line2D` | `_.ExtendEndRelative` | `relAtEnd: float -> Line3D` |
| `Line2D.extendEndRelative` | `relAtEnd: float -> ln: Line2D -> Line2D` | `Line3D.extendEndRelative` | `relAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendRelative` | `relAtStart: float * relAtEnd: float -> Line2D` | `_.ExtendRelative` | `relAtStart: float * relAtEnd: float -> Line3D` |
| `Line2D.extendRelative` | `relAtStart: float -> relAtEnd: float -> ln: Line2D -> Line2D` | `Line3D.extendRelative` | `relAtStart: float -> relAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendStart` | `distAtStart: float -> Line2D` | `_.ExtendStart` | `distAtStart: float -> Line3D` |
| `Line2D.extendStart` | `distAtStart: float -> ln: Line2D -> Line2D` | `Line3D.extendStart` | `distAtStart: float -> ln: Line3D -> Line3D` |
| `_.ExtendStartRelative` | `relAtStart: float -> Line2D` | `_.ExtendStartRelative` | `relAtStart: float -> Line3D` |
| `Line2D.extendStartRelative` | `relAtStart: float -> ln: Line2D -> Line2D` | `Line3D.extendStartRelative` | `relAtStart: float -> ln: Line3D -> Line3D` |
| `_.From` | `Pt` | `_.From` | `Pnt` |
| `Line2D.from` | `l: Line2D -> Pt` | `Line3D.from` | `l: Line3D -> Pnt` |
| `_.IsCoincidentAndOpposingToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` | `_.IsCoincidentAndOpposingToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` |
| `Line2D.areCoincidentAndOpposingFast` | `parallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areCoincidentAndOpposingFast` | `squaredParallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsCoincidentAndOrientedToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?minDotProduct: float -> bool` | `_.IsCoincidentAndOrientedToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?minDotProduct: float -> bool` |
| `Line2D.areCoincidentAndOrientedFast` | `parallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areCoincidentAndOrientedFast` | `squaredParallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsCoincidentTo` | `other: Line2D * ?distanceTolerance: float * ?minTangent: float<tangent> -> bool` | `_.IsCoincidentTo` | `other: Line3D * ?distanceTolerance: float * ?minTangent: float<tangent> -> bool` |
| `Line2D.areCoincident` | `distanceTolerance: float -> minTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areCoincident` | `distanceTolerance: float -> minTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsCoincidentToFast` | `other: Line2D * ?parallelogramAreaTolerance: float -> bool` | `_.IsCoincidentToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float -> bool` |
| `Line2D.areCoincidentFast` | `parallelogramAreaTolerance: float -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areCoincidentFast` | `squaredParallelogramAreaTolerance: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| — | *vertical direction* | `_.IsHorizontal` | `bool` |
| — | *vertical direction* | `Line3D.isHorizontal` | `l: Line3D -> bool` |
| `_.IsParallelAndOpposingToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` | `_.IsParallelAndOpposingToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` |
| `Line2D.areParallelAndOpposingFast` | `parallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areParallelAndOpposingFast` | `squaredParallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Line2D * ?minTangent: float<tangent> -> bool` | `_.IsParallelAndOrientedTo` | `other: Line3D * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vc * ?minTangent: float<tangent> -> bool` | `_.IsParallelAndOrientedTo` | `other: Vec * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVc * ?minTangent: float<tangent> -> bool` | `_.IsParallelAndOrientedTo` | `other: UnitVec * ?minTangent: float<tangent> -> bool` |
| `Line2D.areParallelAndOriented` | `minTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areParallelAndOriented` | `minTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `Line2D.isParallelAndOrientedToUnitVc` | `minTangent: float<tangent> -> other: UnitVc -> ln: Line2D -> bool` | `Line3D.isParallelAndOrientedToUnitVec` | `minTangent: float<tangent> -> other: UnitVec -> ln: Line3D -> bool` |
| `Line2D.isParallelAndOrientedToVc` | `minTangent: float<tangent> -> other: Vc -> ln: Line2D -> bool` | `Line3D.isParallelAndOrientedToVec` | `minTangent: float<tangent> -> other: Vec -> ln: Line3D -> bool` |
| `_.IsParallelAndOrientedToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?minDotProduct: float -> bool` | `_.IsParallelAndOrientedToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?minDotProduct: float -> bool` |
| `Line2D.areParallelAndOrientedFast` | `parallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areParallelAndOrientedFast` | `squaredParallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsParallelTo` | `other: Line2D * ?minTangent: float<tangent> -> bool` | `_.IsParallelTo` | `other: Line3D * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelTo` | `other: Vc * ?minTangent: float<tangent> -> bool` | `_.IsParallelTo` | `other: Vec * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelTo` | `other: UnitVc * ?minTangent: float<tangent> -> bool` | `_.IsParallelTo` | `other: UnitVec * ?minTangent: float<tangent> -> bool` |
| `Line2D.areParallel` | `minTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areParallel` | `minTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `Line2D.isParallelToUnitVc` | `minTangent: float<tangent> -> other: UnitVc -> ln: Line2D -> bool` | `Line3D.isParallelToUnitVec` | `minTangent: float<tangent> -> other: UnitVec -> ln: Line3D -> bool` |
| `Line2D.isParallelToVc` | `minTangent: float<tangent> -> other: Vc -> ln: Line2D -> bool` | `Line3D.isParallelToVec` | `minTangent: float<tangent> -> other: Vec -> ln: Line3D -> bool` |
| `_.IsParallelToFast` | `other: Line2D * ?parallelogramAreaTolerance: float -> bool` | `_.IsParallelToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float -> bool` |
| `Line2D.areParallelFast` | `parallelogramAreaTolerance: float -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areParallelFast` | `squaredParallelogramAreaTolerance: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsPerpendicularTo` | `other: Line2D * ?maxTangent: float<tangent> -> bool` | `_.IsPerpendicularTo` | `other: Line3D * ?maxTangent: float<tangent> -> bool` |
| `_.IsPerpendicularTo` | `other: Vc * ?maxTangent: float<tangent> -> bool` | `_.IsPerpendicularTo` | `other: Vec * ?maxTangent: float<tangent> -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVc * ?maxTangent: float<tangent> -> bool` | `_.IsPerpendicularTo` | `other: UnitVec * ?maxTangent: float<tangent> -> bool` |
| `Line2D.arePerpendicular` | `maxTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.arePerpendicular` | `maxTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `Line2D.isPerpendicularToUnitVc` | `maxTangent: float<tangent> -> other: UnitVc -> ln: Line2D -> bool` | `Line3D.isPerpendicularToUnitVec` | `maxTangent: float<tangent> -> other: UnitVec -> ln: Line3D -> bool` |
| `Line2D.isPerpendicularToVc` | `maxTangent: float<tangent> -> other: Vc -> ln: Line2D -> bool` | `Line3D.isPerpendicularToVec` | `maxTangent: float<tangent> -> other: Vec -> ln: Line3D -> bool` |
| `_.IsPointOnLeft` | `pt: Pt -> bool` | — | *side of a line* |
| `Line2D.isPointOnLeft` | `pt: Pt -> ln: Line2D -> bool` | — | *side of a line* |
| `_.IsPointOnRight` | `pt: Pt -> bool` | — | *side of a line* |
| `Line2D.isPointOnRight` | `pt: Pt -> ln: Line2D -> bool` | — | *side of a line* |
| `_.IsTiny` | `tol: float -> bool` | `_.IsTiny` | `tol: float -> bool` |
| `Line2D.isTiny` | `tol: float -> l: Line2D -> bool` | `Line3D.isTiny` | `tol: float -> l: Line3D -> bool` |
| `_.IsTinySq` | `tol: float -> bool` | `_.IsTinySq` | `tol: float -> bool` |
| `Line2D.isTinySq` | `tol: float -> l: Line2D -> bool` | `Line3D.isTinySq` | `tol: float -> l: Line3D -> bool` |
| — | *vertical direction* | `_.IsVertical` | `bool` |
| — | *vertical direction* | `Line3D.isVertical` | `l: Line3D -> bool` |
| `_.IsXAligned` | `bool` | `_.IsXAligned` | `bool` |
| `Line2D.isXAligned` | `l: Line2D -> bool` | `Line3D.isXAligned` | `l: Line3D -> bool` |
| `_.IsXYOnLeft` | `x: float * y: float -> bool` | — | *side of a line* |
| `Line2D.isXYOnLeft` | `x: float -> y: float -> ln: Line2D -> bool` | — | *side of a line* |
| `_.IsXYOnRight` | `x: float * y: float -> bool` | — | *side of a line* |
| `Line2D.isXYOnRight` | `x: float -> y: float -> ln: Line2D -> bool` | — | *side of a line* |
| `_.IsYAligned` | `bool` | `_.IsYAligned` | `bool` |
| `Line2D.isYAligned` | `l: Line2D -> bool` | `Line3D.isYAligned` | `l: Line3D -> bool` |
| — | *Z axis* | `_.IsZAligned` | `bool` |
| — | *Z axis* | `Line3D.isZAligned` | `l: Line3D -> bool` |
| `_.IsZeroLength` | `bool` | `_.IsZeroLength` | `bool` |
| `Line2D.isZeroLength` | `l: Line2D -> bool` | `Line3D.isZeroLength` | `l: Line3D -> bool` |
| `_.Length` | `float` | `_.Length` | `float` |
| `Line2D.length` | `l: Line2D -> float` | `Line3D.length` | `l: Line3D -> float` |
| `_.LengthFromParameter` | `t: float -> float` | `_.LengthFromParameter` | `t: float -> float` |
| `Line2D.lengthFromParameter` | `t: float -> ln: Line2D -> float` | `Line3D.lengthFromParameter` | `t: float -> ln: Line3D -> float` |
| `_.LengthSq` | `float` | `_.LengthSq` | `float` |
| `Line2D.lengthSq` | `l: Line2D -> float` | `Line3D.lengthSq` | `l: Line3D -> float` |
| `_.LengthTillParameter` | `p: float -> float` | `_.LengthTillParameter` | `p: float -> float` |
| `Line2D.lengthTillParameter` | `p: float -> ln: Line2D -> float` | `Line3D.lengthTillParameter` | `p: float -> ln: Line3D -> float` |
| `_.MatchesOrientation` | `otherLn: Line2D -> bool` | `_.MatchesOrientation` | `otherLn: Line3D -> bool` |
| `_.MatchesOrientation` | `v: Vc -> bool` | `_.MatchesOrientation` | `v: Vec -> bool` |
| `_.MatchesOrientation` | `v: UnitVc -> bool` | `_.MatchesOrientation` | `v: UnitVec -> bool` |
| `Line2D.matchesOrientation` | `l: Line2D -> ln: Line2D -> bool` | `Line3D.matchesOrientation` | `l: Line3D -> ln: Line3D -> bool` |
| `_.MatchesOrientation45` | `l: Line2D -> bool` | `_.MatchesOrientation45` | `l: Line3D -> bool` |
| `Line2D.matchesOrientation45` | `l: Line2D -> ln: Line2D -> bool` | `Line3D.matchesOrientation45` | `l: Line3D -> ln: Line3D -> bool` |
| `_.Mid` | `Pt` | `_.Mid` | `Pnt` |
| `Line2D.mid` | `ln: Line2D -> Pt` | `Line3D.mid` | `ln: Line3D -> Pnt` |
| `_.Move` | `v: Vc -> Line2D` | `_.Move` | `v: Vec -> Line3D` |
| `Line2D.move` | `v: Vc -> ln: Line2D -> Line2D` | `Line3D.move` | `v: Vec -> ln: Line3D -> Line3D` |
| `_.MoveX` | `distance: float -> Line2D` | `_.MoveX` | `distance: float -> Line3D` |
| `Line2D.moveX` | `distance: float -> ln: Line2D -> Line2D` | `Line3D.moveX` | `distance: float -> ln: Line3D -> Line3D` |
| `_.MoveY` | `distance: float -> Line2D` | `_.MoveY` | `distance: float -> Line3D` |
| `Line2D.moveY` | `distance: float -> ln: Line2D -> Line2D` | `Line3D.moveY` | `distance: float -> ln: Line3D -> Line3D` |
| — | *Z axis* | `_.MoveZ` | `distance: float -> Line3D` |
| — | *Z axis* | `Line3D.moveZ` | `distance: float -> ln: Line3D -> Line3D` |
| `_.RayClosestParameter` | `pt: Pt -> float` | `_.RayClosestParameter` | `p: Pnt -> float` |
| `Line2D.rayClosestParameter` | `p: Pt -> ln: Line2D -> float` | `Line3D.rayClosestParameter` | `p: Pnt -> ln: Line3D -> float` |
| — | *rays in 3D are mostly skew* | `_.RayClosestParameters` | `lnB: Line3D -> float * float` |
| — | *rays in 3D are mostly skew* | `Line3D.rayClosestParameters` | `lnA: Line3D -> lnB: Line3D -> float * float` |
| `_.RayClosestParameterXY` | `x: float * y: float -> float` | `_.RayClosestParameterXYZ` | `x: float * y: float * z: float -> float` |
| `Line2D.rayClosestParameterXY` | `x: float -> y: float -> ln: Line2D -> float` | `Line3D.rayClosestParameterXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.RayClosestPoint` | `pt: Pt -> Pt` | `_.RayClosestPoint` | `p: Pnt -> Pnt` |
| `Line2D.rayClosestPoint` | `p: Pt -> ln: Line2D -> Pt` | `Line3D.rayClosestPoint` | `p: Pnt -> ln: Line3D -> Pnt` |
| — | *rays in 3D are mostly skew* | `_.RayClosestPoints` | `lnB: Line3D -> Pnt * Pnt` |
| — | *rays in 3D are mostly skew* | `Line3D.rayClosestPoints` | `lnA: Line3D -> lnB: Line3D -> Pnt * Pnt` |
| `_.Reversed` | `Line2D` | `_.Reversed` | `Line3D` |
| `Line2D.reversed` | `ln: Line2D -> Line2D` | `Line3D.reversed` | `ln: Line3D -> Line3D` |
| `_.Rotate` | `r: Rotation2D -> Line2D` | `_.Rotate` | `q: Quaternion -> Line3D` |
| `Line2D.rotate` | `r: Rotation2D -> ln: Line2D -> Line2D` | `Line3D.rotate` | `q: Quaternion -> ln: Line3D -> Line3D` |
| `_.RotateAround` | `cen: Pt -> r: Rotation2D -> Line2D` | `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Line3D` |
| `Line2D.rotateAround` | `cen: Pt -> r: Rotation2D -> ln: Line2D -> Line2D` | `Line3D.rotateAround` | `cen: Pnt -> q: Quaternion -> ln: Line3D -> Line3D` |
| `_.RotateDegrees` | `angDegree: float -> Line2D` | — | *a 3D rotation also needs an axis* |
| `Line2D.rotateDegrees` | `angDegree: float -> ln: Line2D -> Line2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> Line2D` | — | *a 3D rotation also needs an axis* |
| `Line2D.rotateDegreesAround` | `cen: Pt -> angDegree: float -> ln: Line2D -> Line2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadians` | `angRadians: float -> Line2D` | — | *a 3D rotation also needs an axis* |
| `Line2D.rotateRadians` | `angRadians: float -> ln: Line2D -> Line2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> Line2D` | — | *a 3D rotation also needs an axis* |
| `Line2D.rotateRadiansAround` | `cen: Pt -> angRadians: float -> ln: Line2D -> Line2D` | — | *a 3D rotation also needs an axis* |
| `_.Scale` | `factor: float -> Line2D` | `_.Scale` | `factor: float -> Line3D` |
| `Line2D.scale` | `factor: float -> ln: Line2D -> Line2D` | `Line3D.scale` | `factor: float -> ln: Line3D -> Line3D` |
| `_.ScaleOn` | `cen: Pt -> factor: float -> Line2D` | `_.ScaleOn` | `cen: Pnt -> factor: float -> Line3D` |
| `Line2D.scaleOn` | `cen: Pt -> factor: float -> ln: Line2D -> Line2D` | `Line3D.scaleOn` | `cen: Pnt -> factor: float -> ln: Line3D -> Line3D` |
| `_.Shrink` | `distAtStart: float * distAtEnd: float -> Line2D` | `_.Shrink` | `distAtStart: float * distAtEnd: float -> Line3D` |
| `Line2D.shrink` | `distAtStart: float -> distAtEnd: float -> ln: Line2D -> Line2D` | `Line3D.shrink` | `distAtStart: float -> distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ShrinkEnd` | `distAtEnd: float -> Line2D` | `_.ShrinkEnd` | `distAtEnd: float -> Line3D` |
| `Line2D.shrinkEnd` | `distAtEnd: float -> ln: Line2D -> Line2D` | `Line3D.shrinkEnd` | `distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ShrinkStart` | `distAtStart: float -> Line2D` | `_.ShrinkStart` | `distAtStart: float -> Line3D` |
| `Line2D.shrinkStart` | `distAtStart: float -> ln: Line2D -> Line2D` | `Line3D.shrinkStart` | `distAtStart: float -> ln: Line3D -> Line3D` |
| `_.Start` | `Pt` | `_.Start` | `Pnt` |
| `Line2D.start` | `l: Line2D -> Pt` | `Line3D.start` | `l: Line3D -> Pnt` |
| `_.SubLine` | `start: float * endParameter: float -> Line2D` | `_.SubLine` | `start: float * endParameter: float -> Line3D` |
| `Line2D.subLine` | `start: float -> endParameter: float -> ln: Line2D -> Line2D` | `Line3D.subLine` | `start: float -> endParameter: float -> ln: Line3D -> Line3D` |
| `_.To` | `Pt` | `_.To` | `Pnt` |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *transformation matrix* | `_.Transform` | `m: Matrix -> Line3D` |
| — | *transformation matrix* | `Line3D.transform` | `m: Matrix -> ln: Line3D -> Line3D` |
| — | *transformation matrix* | `_.TransformRigid` | `m: RigidMatrix -> Line3D` |
| — | *transformation matrix* | `Line3D.transformRigid` | `m: RigidMatrix -> ln: Line3D -> Line3D` |
| — | *rays in 3D are mostly skew* | `_.TryRayClosestParameters` | `lnB: Line3D -> (float * float) voption` |
| — | *rays in 3D are mostly skew* | `Line3D.tryRayClosestParameters` | `lnA: Line3D -> lnB: Line3D -> (float * float) voption` |
| — | *rays in 3D are mostly skew* | `_.TryRayClosestPoints` | `lnB: Line3D -> (Pnt * Pnt) voption` |
| — | *rays in 3D are mostly skew* | `Line3D.tryRayClosestPoints` | `lnA: Line3D -> lnB: Line3D -> (Pnt * Pnt) voption` |
| `_.UnitTangent` | `UnitVc` | `_.UnitTangent` | `UnitVec` |
| `Line2D.unitTangent` | `ln: Line2D -> UnitVc` | `Line3D.unitTangent` | `ln: Line3D -> UnitVec` |
| `_.Vector` | `Vc` | `_.Vector` | `Vec` |
| `Line2D.vector` | `ln: Line2D -> Vc` | `Line3D.vector` | `ln: Line3D -> Vec` |
| `_.VectorX` | `float` | `_.VectorX` | `float` |
| `Line2D.vectorX` | `l: Line2D -> float` | `Line3D.vectorX` | `ln: Line3D -> float` |
| `_.VectorY` | `float` | `_.VectorY` | `float` |
| `Line2D.vectorY` | `l: Line2D -> float` | `Line3D.vectorY` | `ln: Line3D -> float` |
| — | *Z axis* | `_.VectorZ` | `float` |
| — | *Z axis* | `Line3D.vectorZ` | `ln: Line3D -> float` |
| **Other static members** | | | |
| `Line2D.areNotParallel` | `lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.areNotParallel` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line2D.create` | `start: Pt -> finish: Pt -> Line2D` | `Line3D.create` | `start: Pnt -> finish: Pnt -> Line3D` |
| `Line2D.createFromLine3D` | `ln: Line3D -> Line2D` | `Line3D.createFromLine2D` | `ln: Line2D -> Line3D` |
| — | *Z axis* | `Line3D.createFromLine2DWithZ` | `zLevel: float -> ln: Line2D -> Line3D` |
| `Line2D.createFromPtAndVc` | `p: Pt -> v: Vc -> Line2D` | `Line3D.createFromPntAndVec` | `p: Pnt -> v: Vec -> Line3D` |
| `Line2D.createFromVc` | `v: Vc -> Line2D` | `Line3D.createFromVec` | `v: Vec -> Line3D` |
| `Line2D.cross` | `a: Line2D * b: Line2D -> float` | — | *scalar cross product* |
| `Line2D.distanceToLine` | `lnA: Line2D -> lnB: Line2D -> float` | `Line3D.distanceToLine` | `lnA: Line3D -> lnB: Line3D -> float` |
| `Line2D.distanceToLineSq` | `lnA: Line2D -> lnB: Line2D -> float` | `Line3D.distanceToLineSq` | `lnA: Line3D -> lnB: Line3D -> float` |
| `Line2D.divide` | `segments: int -> ln: Line2D -> Pt array` | `Line3D.divide` | `segments: int -> ln: Line3D -> Pnt array` |
| `Line2D.divideEvery` | `dist: float -> l: Line2D -> ResizeArray<Pt>` | `Line3D.divideEvery` | `dist: float -> l: Line3D -> ResizeArray<Pnt>` |
| `Line2D.divideInsideEvery` | `dist: float -> l: Line2D -> ResizeArray<Pt>` | `Line3D.divideInsideEvery` | `dist: float -> l: Line3D -> ResizeArray<Pnt>` |
| `Line2D.divideMaxLength` | `maxSegmentLength: float -> ln: Line2D -> Pt array` | `Line3D.divideMaxLength` | `maxSegmentLength: float -> ln: Line3D -> Pnt array` |
| `Line2D.divideMinLength` | `minSegmentLength: float -> ln: Line2D -> Pt array` | `Line3D.divideMinLength` | `minSegmentLength: float -> ln: Line3D -> Pnt array` |
| `Line2D.doIntersect` | `lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.doIntersect` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line2D.doIntersectOrOverlap` | `lnA: Line2D -> lnB: Line2D -> bool` | `Line3D.doIntersectOrOverlap` | `lnA: Line3D -> lnB: Line3D -> bool` |
| — | *rays in 3D are mostly skew* | `Line3D.doRaysIntersect` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line2D.end'` | `l: Line2D -> Pt` | `Line3D.end'` | `l: Line3D -> Pnt` |
| `Line2D.equalsExact` | `a: Line2D -> b: Line2D -> bool` | `Line3D.equalsExact` | `a: Line3D -> b: Line3D -> bool` |
| `Line2D.equalsWithin` | `tol: float -> a: Line2D -> b: Line2D -> bool` | `Line3D.equalsWithin` | `tol: float -> a: Line3D -> b: Line3D -> bool` |
| `Line2D.fromX` | `l: Line2D -> float` | `Line3D.fromX` | `l: Line3D -> float` |
| `Line2D.fromY` | `l: Line2D -> float` | `Line3D.fromY` | `l: Line3D -> float` |
| — | *Z axis* | `Line3D.fromZ` | `l: Line3D -> float` |
| — | *cone* | `Line3D.intersectCone` | `coneRadius: float -> coneBaseZ: float -> coneTipZ: float -> ray: Line3D -> float * float` |
| `Line2D.intersectRays` | `lnA: Line2D -> lnB: Line2D -> Pt` | `Line3D.intersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt` |
| `Line2D.isTouchingEndOf` | `squareTolerance: float -> a: Line2D -> b: Line2D -> bool` | `Line3D.isTouchingEndOf` | `squareTolerance: float -> a: Line3D -> b: Line3D -> bool` |
| `Line2D.lengthToPtOnLine` | `pt: Pt -> ln: Line2D -> float` | `Line3D.lengthToPntOnLine` | `pnt: Pnt -> ln: Line3D -> float` |
| `Line2D.matchesOrientationUnitVc` | `v: UnitVc -> ln: Line2D -> bool` | `Line3D.matchesOrientationUnitVec` | `v: UnitVec -> ln: Line3D -> bool` |
| `Line2D.matchesOrientationVc` | `v: Vc -> ln: Line2D -> bool` | `Line3D.matchesOrientationVec` | `v: Vec -> ln: Line3D -> bool` |
| `Line2D.matchOrientation` | `orientationToMatch: Line2D -> lineToFlip: Line2D -> Line2D` | `Line3D.matchOrientation` | `orientationToMatch: Line3D -> lineToFlip: Line3D -> Line3D` |
| `Line2D.matchUnitVcOrientation` | `orientationToMatch: UnitVc -> lineToFlip: Line2D -> Line2D` | `Line3D.matchUnitVecOrientation` | `orientationToMatch: UnitVec -> lineToFlip: Line3D -> Line3D` |
| `Line2D.matchVcOrientation` | `orientationToMatch: Vc -> lineToFlip: Line2D -> Line2D` | `Line3D.matchVecOrientation` | `orientationToMatch: Vec -> lineToFlip: Line3D -> Line3D` |
| `Line2D.notEqualsWithin` | `tol: float -> a: Line2D -> b: Line2D -> bool` | `Line3D.notEqualsWithin` | `tol: float -> a: Line3D -> b: Line3D -> bool` |
| `Line2D.offset` | `distance: float -> ln: Line2D -> Line2D` | `Line3D.offset` | `distHorizontal: float -> distNormal: float -> l: Line3D -> Line3D` |
| — | *projection to the XY plane* | `Line3D.offsetXY` | `amount: float -> ln: Line3D -> Line3D` |
| `Line2D.pointAtDistance` | `dist: float -> ln: Line2D -> Pt` | `Line3D.pointAtDistance` | `dist: float -> ln: Line3D -> Pnt` |
| `Line2D.pointAtDistanceFromEnd` | `dist: float -> ln: Line2D -> Pt` | `Line3D.pointAtDistanceFromEnd` | `dist: float -> ln: Line3D -> Pnt` |
| `Line2D.projectOntoRay` | `rayToProjectOnto: Line2D -> lineToProject: Line2D -> Line2D` | `Line3D.projectOntoRay` | `rayToProjectOnto: Line3D -> lineToProject: Line3D -> Line3D` |
| `Line2D.projectOntoRayParameters` | `rayToProjectOnto: Line2D -> lineToProject: Line2D -> float * float` | `Line3D.projectOntoRayParameters` | `rayToProjectOnto: Line3D -> lineToProject: Line3D -> float * float` |
| — | *rotation about a world axis* | `Line3D.rotateOnZ` | `r: Rotation2D -> ln: Line3D -> Line3D` |
| — | *rotation about a world axis* | `Line3D.rotateOnZAround` | `cen: Pnt -> r: Rotation2D -> ln: Line3D -> Line3D` |
| `Line2D.split` | `gap: float -> segments: int -> ln: Line2D -> Line2D array` | `Line3D.split` | `gap: float -> segments: int -> ln: Line3D -> Line3D array` |
| `Line2D.splitMaxLength` | `gap: float -> maxSegmentLength: float -> ln: Line2D -> Line2D array` | `Line3D.splitMaxLength` | `gap: float -> maxSegmentLength: float -> ln: Line3D -> Line3D array` |
| `Line2D.splitMinLength` | `gap: float -> minSegmentLength: float -> ln: Line2D -> Line2D array` | `Line3D.splitMinLength` | `gap: float -> minSegmentLength: float -> ln: Line3D -> Line3D array` |
| `Line2D.to'` | `l: Line2D -> Pt` | `Line3D.to'` | `l: Line3D -> Pnt` |
| `Line2D.toLine3D` | `zLevel: float -> ln: Line2D -> Line3D` | `Line3D.toLine2D` | `ln: Line3D -> Line2D` |
| `Line2D.toX` | `l: Line2D -> float` | `Line3D.toX` | `l: Line3D -> float` |
| `Line2D.toY` | `l: Line2D -> float` | `Line3D.toY` | `l: Line3D -> float` |
| — | *Z axis* | `Line3D.toZ` | `l: Line3D -> float` |
| `Line2D.tryGetOverlap` | `lnA: Line2D -> lnB: Line2D -> (float * float) voption` | `Line3D.tryGetOverlap` | `lnA: Line3D -> lnB: Line3D -> (float * float) voption` |
| `Line2D.tryIntersect` | `lnA: Line2D -> lnB: Line2D -> Pt voption` | `Line3D.tryIntersect` | `lnA: Line3D -> lnB: Line3D -> Pnt voption` |
| — | *cone* | `Line3D.tryIntersectCone` | `coneRadius: float -> coneBaseZ: float -> coneTipZ: float -> ray: Line3D -> (float * float) voption` |
| `Line2D.tryIntersectOrOverlap` | `lnA: Line2D -> lnB: Line2D -> Pt voption` | `Line3D.tryIntersectOrOverlap` | `lnA: Line3D -> lnB: Line3D -> Pnt voption` |
| `Line2D.tryIntersectRays` | `lineA: Line2D -> lineB: Line2D -> Pt voption` | `Line3D.tryIntersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `Line2D.tryProjectOntoLine` | `onToLine: Line2D -> lineToProject: Line2D -> Line2D voption` | `Line3D.tryProjectOntoLine` | `onToLine: Line3D -> lineToProject: Line3D -> Line3D voption` |
| `Line2D.tryProjectOntoLineParameters` | `onToLine: Line2D -> lineToProject: Line2D -> (float * float) voption` | `Line3D.tryProjectOntoLineParameters` | `onToLine: Line3D -> lineToProject: Line3D -> (float * float) voption` |
| `Line2D.withEnd` | `pt: Pt -> ln: Line2D -> Line2D` | `Line3D.withEnd` | `pnt: Pnt -> ln: Line3D -> Line3D` |
| `Line2D.withFrom` | `pt: Pt -> ln: Line2D -> Line2D` | `Line3D.withFrom` | `pnt: Pnt -> ln: Line3D -> Line3D` |
| `Line2D.withLengthFromMid` | `len: float -> ln: Line2D -> Line2D` | `Line3D.withLengthFromMid` | `len: float -> ln: Line3D -> Line3D` |
| `Line2D.withLengthFromStart` | `len: float -> ln: Line2D -> Line2D` | `Line3D.withLengthFromStart` | `len: float -> ln: Line3D -> Line3D` |
| `Line2D.withLengthToEnd` | `len: float -> ln: Line2D -> Line2D` | `Line3D.withLengthToEnd` | `len: float -> ln: Line3D -> Line3D` |
| `Line2D.withStart` | `pt: Pt -> ln: Line2D -> Line2D` | `Line3D.withStart` | `pnt: Pnt -> ln: Line3D -> Line3D` |
| `Line2D.withTo` | `pt: Pt -> ln: Line2D -> Line2D` | `Line3D.withTo` | `pnt: Pnt -> ln: Line3D -> Line3D` |

## XLine2D.XRayParam / XLine3D.XRayParam

| XRayParam | Signature | XRayParam | Signature |
|:--|:--|:--|:--|
| `Intersect` | `twoParams: float * float -> XRayParam` | `SkewOrX` | `twoParams: float * float -> XRayParam` |
| `Parallel` | `XRayParam` | `Parallel` | `XRayParam` |
| `TooShortA` | `XRayParam` | `TooShortA` | `XRayParam` |
| `TooShortB` | `XRayParam` | `TooShortB` | `XRayParam` |
| `TooShortBoth` | `XRayParam` | `TooShortBoth` | `XRayParam` |

## XLine2D.XRay / XLine3D.XRay

| XRay | Signature | XRay | Signature |
|:--|:--|:--|:--|
| `Intersect` | `xPt: Pt -> XRay` | `Intersect` | `xPnt: Pnt -> XRay` |
| `Parallel` | `XRay` | `Parallel` | `XRay` |
| `TooShortA` | `XRay` | `TooShortA` | `XRay` |
| `TooShortB` | `XRay` | `TooShortB` | `XRay` |
| `TooShortBoth` | `XRay` | `TooShortBoth` | `XRay` |
| — | *rays in 3D are mostly skew* | `Skew` | `closestPntA: Pnt * closestPntB: Pnt * squareDist: float -> XRay` |

## XLine2D.XParam / XLine3D.XParam

| XParam | Signature | XParam | Signature |
|:--|:--|:--|:--|
| `Intersect` | `twoParams: float * float -> XParam` | `Intersect` | `twoParams: float * float -> XParam` |
| `Apart` | `XParam` | `Apart` | `XParam` |
| `Parallel` | `XParam` | `Parallel` | `XParam` |
| `TooShortA` | `XParam` | `TooShortA` | `XParam` |
| `TooShortB` | `XParam` | `TooShortB` | `XParam` |
| `TooShortBoth` | `XParam` | `TooShortBoth` | `XParam` |
| — | *rays in 3D are mostly skew* | `Skew` | `paramA: float * paramB: float * squareDist: float -> XParam` |

## XLine2D.XPt / XLine3D.XPnt

| XPt | Signature | XPnt | Signature |
|:--|:--|:--|:--|
| `Intersect` | `xPt: Pt -> XPt` | `Intersect` | `xPnt: Pnt -> XPnt` |
| `Apart` | `XPt` | `Apart` | `XPnt` |
| `Parallel` | `XPt` | `Parallel` | `XPnt` |
| `TooShortA` | `XPt` | `TooShortA` | `XPnt` |
| `TooShortB` | `XPt` | `TooShortB` | `XPnt` |
| `TooShortBoth` | `XPt` | `TooShortBoth` | `XPnt` |
| — | *rays in 3D are mostly skew* | `Skew` | `closestPntA: Pnt * closestPntB: Pnt * squareDist: float -> XPnt` |

## XLine2D.ClParams / XLine3D.ClParams

| ClParams | Signature | ClParams | Signature |
|:--|:--|:--|:--|
| `Intersect` | `paramA: float * paramB: float -> ClParams` | `Intersect` | `paramA: float * paramB: float -> ClParams` |
| `Parallel` | `paramA: float * paramB: float -> ClParams` | `Parallel` | `paramA: float * paramB: float -> ClParams` |
| `Apart` | `paramA: float * paramB: float -> ClParams` | `Apart` | `paramA: float * paramB: float * squareDist: float -> ClParams` |
| `TooShortA` | `ClParams` | `TooShortA` | `ClParams` |
| `TooShortB` | `ClParams` | `TooShortB` | `ClParams` |
| `TooShortBoth` | `ClParams` | `TooShortBoth` | `ClParams` |
| — | *rays in 3D are mostly skew* | `Skew` | `paramA: float * paramB: float * squareDist: float -> ClParams` |

## XLine2D.ClPts / XLine3D.ClPnts

| ClPts | Signature | ClPnts | Signature |
|:--|:--|:--|:--|
| `Intersect` | `pt: Pt -> ClPts` | `Intersect` | `pnt: Pnt -> ClPnts` |
| `Parallel` | `ptA: Pt * ptB: Pt -> ClPts` | `Parallel` | `pntA: Pnt * pntB: Pnt -> ClPnts` |
| `Apart` | `ptA: Pt * ptB: Pt -> ClPts` | `Apart` | `pntA: Pnt * pntB: Pnt * squareDist: float -> ClPnts` |
| `TooShortA` | `ClPts` | `TooShortA` | `ClPnts` |
| `TooShortB` | `ClPts` | `TooShortB` | `ClPnts` |
| `TooShortBoth` | `ClPts` | `TooShortBoth` | `ClPnts` |
| — | *rays in 3D are mostly skew* | `Skew` | `pntA: Pnt * pntB: Pnt * squareDist: float -> ClPnts` |

## XLine2D.XEnds / XLine3D.XEnds

| XEnds | Signature | XEnds | Signature |
|:--|:--|:--|:--|
| `NotTouching` | `XEnds` | `NotTouching` | `XEnds` |
| `StartA_StartB` | `XEnds` | `StartA_StartB` | `XEnds` |
| `EndA_EndB` | `XEnds` | `EndA_EndB` | `XEnds` |
| `EndA_StartB` | `XEnds` | `EndA_StartB` | `XEnds` |
| `StartA_EndB` | `XEnds` | `StartA_EndB` | `XEnds` |
| `Identical` | `XEnds` | `Identical` | `XEnds` |
| `IdenticalFlipped` | `XEnds` | `IdenticalFlipped` | `XEnds` |

## module XLineXY / module XLineXYZ

| XLineXY | Signature | XLineXYZ | Signature |
|:--|:--|:--|:--|
| `XLineXY.classifyClosestParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> ClParams` | `XLineXYZ.classifyClosestParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tangent: float<tangent> * tooShortTolerance: float -> ClParams` |
| `XLineXY.classifyClosestPoints` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> ClPts` | `XLineXYZ.classifyClosestPoints` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tangent: float<tangent> * tooShortTolerance: float -> ClPnts` |
| `XLineXY.classifyIntersection` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XPt` | `XLineXYZ.classifyIntersection` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> XPnt` |
| `XLineXY.classifyIntersectionParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XParam` | `XLineXYZ.classifyIntersectionParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> XParam` |
| `XLineXY.classifyRayIntersectionParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XRayParam` | `XLineXYZ.classifyRayClosestParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tangent: float<tangent> * tooShortTolerance: float -> XRayParam` |
| `XLineXY.classifyRayIntersection` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XRay` | `XLineXYZ.classifyRayIntersection` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> XRay` |
| `XLineXY.closestParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float * float` | `XLineXYZ.closestParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float * float` |
| `XLineXY.distanceSq` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float` | `XLineXYZ.distanceSq` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float` |
| `XLineXY.doIntersect` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> bool` | `XLineXYZ.doIntersect` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> bool` |
| `XLineXY.doOverlap` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tolerance: float -> bool` | `XLineXYZ.doOverlap` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tolerance: float -> bool` |
| — | *rays in 3D are mostly skew* | `XLineXYZ.doRaysIntersect` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float -> bool` |
| `XLineXY.intersectRays` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> Pt` | `XLineXYZ.intersectRays` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> Pnt` |
| `XLineXY.isWithinRanges` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float -> bool` | `XLineXYZ.isWithinRanges` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float -> bool` |
| `XLineXY.parameterA` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float` | `XLineXYZ.parameterA` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float` |
| `XLineXY.parameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float * float` | `XLineXYZ.parameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float * float` |
| `XLineXY.tryParameterA` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float voption` | `XLineXYZ.tryClosestParameterRayA` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float voption` |
| — | *rays in 3D are mostly skew* | `XLineXYZ.tryClosestPntRayA` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> Pnt voption` |
| `XLineXY.tryIntersect` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> Pt voption` | `XLineXYZ.tryIntersect` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> Pnt voption` |
| `XLineXY.tryIntersectInRangeA` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * minParameterA: float * maxParameterA: float -> Pt voption` | — | *rays in 3D are mostly skew* |
| `XLineXY.tryIntersectInRanges` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float -> Pt voption` | — | *rays in 3D are mostly skew* |
| `XLineXY.tryIntersectRays` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> -> Pt voption` | `XLineXYZ.tryIntersectRays` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> Pnt voption` |

## XLine2D / XLine3D

| XLine2D | Signature | XLine3D | Signature |
|:--|:--|:--|:--|
| `XLine2D.classifyClosestParameters` | `lineA: Line2D -> lineB: Line2D -> ClParams` | `XLine3D.classifyClosestParameters` | `lineA: Line3D -> lineB: Line3D -> ClParams` |
| `XLine2D.classifyClosestParametersCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClParams` | `XLine3D.classifyClosestParametersCustom` | `lineA: Line3D * lineB: Line3D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClParams` |
| `XLine2D.classifyClosestPoints` | `lineA: Line2D -> lineB: Line2D -> ClPts` | `XLine3D.classifyClosestPoints` | `lineA: Line3D -> lineB: Line3D -> ClPnts` |
| `XLine2D.classifyClosestPointsCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClPts` | `XLine3D.classifyClosestPointsCustom` | `lineA: Line3D * lineB: Line3D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClPnts` |
| — | *cone* | `XLine3D.classifyConeIntersection` | `coneRadius: float -> coneBaseZ: float -> coneTipZ: float -> ray: Line3D -> XCone` |
| `XLine2D.classifyEndsTouching` | `a: Line2D -> b: Line2D -> XEnds` | `XLine3D.classifyEndsTouching` | `a: Line3D -> b: Line3D -> XEnds` |
| `XLine2D.classifyEndsTouchingWithin` | `tolerance: float -> a: Line2D -> b: Line2D -> XEnds` | `XLine3D.classifyEndsTouchingWithin` | `tolerance: float -> a: Line3D -> b: Line3D -> XEnds` |
| `XLine2D.classifyIntersection` | `lineA: Line2D -> lineB: Line2D -> XPt` | `XLine3D.classifyIntersection` | `lineA: Line3D -> lineB: Line3D -> XPnt` |
| `XLine2D.classifyIntersectionCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XPt` | `XLine3D.classifyIntersectionCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> XPnt` |
| `XLine2D.classifyIntersectionParameters` | `lnA: Line2D -> lnB: Line2D -> XParam` | `XLine3D.classifyIntersectionParameters` | `lnA: Line3D -> lnB: Line3D -> XParam` |
| `XLine2D.classifyIntersectionParametersCustom` | `lnA: Line2D * lnB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XParam` | `XLine3D.classifyIntersectionParametersCustom` | `lnA: Line3D * lnB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> XParam` |
| `XLine2D.classifyRayIntersectionParameters` | `lineA: Line2D -> lineB: Line2D -> XRayParam` | `XLine3D.classifyRayClosestParameters` | `lineA: Line3D -> lineB: Line3D -> XRayParam` |
| `XLine2D.classifyRayIntersectionParametersCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRayParam` | `XLine3D.classifyRayClosestParametersCustom` | `lineA: Line3D * lineB: Line3D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRayParam` |
| `XLine2D.classifyRayIntersection` | `lineA: Line2D -> lineB: Line2D -> XRay` | `XLine3D.classifyRayIntersection` | `lineA: Line3D -> lineB: Line3D -> XRay` |
| `XLine2D.classifyRayIntersectionCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRay` | `XLine3D.classifyRayIntersectionCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRay` |
| `XLine2D.closestParameters` | `lineA: Line2D -> lineB: Line2D -> float * float` | `XLine3D.closestParameters` | `lineA: Line3D -> lineB: Line3D -> float * float` |
| `XLine2D.distanceSq` | `lineA: Line2D -> lineB: Line2D -> float` | `XLine3D.distanceSq` | `lineA: Line3D -> lineB: Line3D -> float` |
| `XLine2D.doIntersect` | `lineA: Line2D -> lineB: Line2D -> bool` | `XLine3D.doIntersect` | `lineA: Line3D -> lineB: Line3D -> bool` |
| — | *skew tolerance of 3D lines* | `XLine3D.doIntersectCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> bool` |
| `XLine2D.doOverlap` | `lineA: Line2D -> lineB: Line2D -> bool` | `XLine3D.doOverlap` | `lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine2D.doOverlapWithin` | `tolerance: float -> lineA: Line2D -> lineB: Line2D -> bool` | `XLine3D.doOverlapWithin` | `tolerance: float -> lineA: Line3D -> lineB: Line3D -> bool` |
| — | *rays in 3D are mostly skew* | `XLine3D.doRaysIntersect` | `lineA: Line3D -> lineB: Line3D -> bool` |
| — | *rays in 3D are mostly skew* | `XLine3D.doRaysIntersectWithin` | `maxSkewDistance: float -> lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine2D.intersectRays` | `lineA: Line2D -> lineB: Line2D -> Pt` | `XLine3D.intersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt` |
| `XLine2D.isWithinRanges` | `minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float * lineA: Line2D * lineB: Line2D -> bool` | `XLine3D.isWithinRanges` | `maxSkewDistance: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float * lineA: Line3D * lineB: Line3D -> bool` |
| `XLine2D.parameterA` | `lineA: Line2D -> lineB: Line2D -> float` | `XLine3D.parameterA` | `lineA: Line3D -> lineB: Line3D -> float` |
| `XLine2D.parameters` | `lineA: Line2D -> lineB: Line2D -> float * float` | `XLine3D.parameters` | `lineA: Line3D -> lineB: Line3D -> float * float` |
| `XLine2D.tryParameterA` | `lineA: Line2D -> lineB: Line2D -> float voption` | `XLine3D.tryClosestParameterRayA` | `lineA: Line3D -> lineB: Line3D -> float voption` |
| — | *rays in 3D are mostly skew* | `XLine3D.tryClosestPntRayA` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `XLine2D.tryIntersect` | `lineA: Line2D -> lineB: Line2D -> Pt voption` | `XLine3D.tryIntersect` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| — | *skew tolerance of 3D lines* | `XLine3D.tryIntersectCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> Pnt voption` |
| `XLine2D.tryIntersectInRangeA` | `minParameterA: float -> maxParameterA: float -> lineA: Line2D -> lineB: Line2D -> Pt voption` | — | *rays in 3D are mostly skew* |
| `XLine2D.tryIntersectInRanges` | `minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float * lineA: Line2D * lineB: Line2D -> Pt voption` | — | *rays in 3D are mostly skew* |
| `XLine2D.tryIntersectRays` | `lineA: Line2D -> lineB: Line2D -> Pt voption` | `XLine3D.tryIntersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `XLine2D.tryIntersectRaysWithin` | `tangent: float<tangent> -> lineA: Line2D -> lineB: Line2D -> Pt voption` | `XLine3D.tryIntersectRaysCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> Pnt voption` |

## XLine3D.XCone

| XCone | Signature |
|:--|:--|
| `NoIntersection` | `XCone` |
| `Intersecting` | `float * float -> XCone` |
| `IntersectingOne` | `float -> XCone` |
| `Touching` | `float -> XCone` |
| `ThroughTip` | `float -> XCone` |
| `LineOnCone` | `tipParam: float * onConeTowardsPositiveT: bool -> XCone` |

## MatrixDecomposition

| MatrixDecomposition | Signature |
|:--|:--|
| `_.TranslationX` | `float` |
| `_.TranslationY` | `float` |
| `_.TranslationZ` | `float` |
| `_.RotationX` | `float` |
| `_.RotationY` | `float` |
| `_.RotationZ` | `float` |
| `_.RotationW` | `float` |
| `_.ScaleX` | `float` |
| `_.ScaleY` | `float` |
| `_.ScaleZ` | `float` |
| `_.ShearYX` | `float` |
| `_.ShearZX` | `float` |
| `_.ShearZY` | `float` |
| `_.AsFSharpCode` | `string` |
| `MatrixDecomposition.asFSharpCode` | `d: MatrixDecomposition -> string` |
| `_.AsString` | `string` |
| `MatrixDecomposition.asString` | `d: MatrixDecomposition -> string` |
| `_.Interpolate` | `finish: MatrixDecomposition * factor: float -> MatrixDecomposition` |
| `MatrixDecomposition.interpolate` | `start: MatrixDecomposition -> finish: MatrixDecomposition -> factor: float -> MatrixDecomposition` |
| `_.Rotation` | `Quaternion` |
| `_.Scale` | `Vec` |
| `_.ToMatrix` | `Matrix` |
| `MatrixDecomposition.toMatrix` | `d: MatrixDecomposition -> Matrix` |
| `_.ToString` | `unit -> string` |
| `_.Translation` | `Vec` |
| **Other static members** | |
| `MatrixDecomposition.create` | `translation: Vec -> rotation: Quaternion -> scale: Vec -> shearYX: float -> shearZX: float -> shearZY: float -> MatrixDecomposition` |
| `MatrixDecomposition.equalsExact` | `a: MatrixDecomposition -> b: MatrixDecomposition -> bool` |
| `MatrixDecomposition.equalsWithin` | `tol: float -> a: MatrixDecomposition -> b: MatrixDecomposition -> bool` |
| `MatrixDecomposition.Identity` | `MatrixDecomposition` |

## NPlane

| NPlane | Signature |
|:--|:--|
| `new` | `pnt: Pnt * n: UnitVec -> NPlane` |
| `_.OriginX` | `float` |
| `_.OriginY` | `float` |
| `_.OriginZ` | `float` |
| `_.NormalX` | `float` |
| `_.NormalY` | `float` |
| `_.NormalZ` | `float` |
| `_.Angle90ToLine` | `ln: Line3D -> float` |
| `NPlane.angle90ToLine` | `ln: Line3D -> pl: NPlane -> float` |
| `_.Angle90ToPlane` | `pl: NPlane -> float` |
| `NPlane.angle90ToPlane` | `pl: NPlane -> other: NPlane -> float` |
| `_.Angle90ToVec` | `v: Vec -> float` |
| `_.Angle90ToVec` | `v: UnitVec -> float` |
| `NPlane.angle90ToVec` | `v: Vec -> pl: NPlane -> float` |
| `_.AsFSharpCode` | `string` |
| `NPlane.asFSharpCode` | `pl: NPlane -> string` |
| `_.AsString` | `string` |
| `NPlane.asString` | `pl: NPlane -> string` |
| `_.ClosestPoint` | `pnt: Pnt -> Pnt` |
| `NPlane.closestPoint` | `pnt: Pnt -> pl: NPlane -> Pnt` |
| `_.DistanceToPnt` | `pnt: Pnt -> float` |
| `NPlane.distanceToPnt` | `pnt: Pnt -> pl: NPlane -> float` |
| `_.DistanceToPntSigned` | `pnt: Pnt -> float` |
| `NPlane.distanceToPntSigned` | `pnt: Pnt -> pl: NPlane -> float` |
| `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `NPlane.distanceToXYZ` | `x: float -> y: float -> z: float -> pl: NPlane -> float` |
| `_.DistanceToXYZSigned` | `x: float * y: float * z: float -> float` |
| `NPlane.distanceToXYZSigned` | `x: float -> y: float -> z: float -> pl: NPlane -> float` |
| `_.Flipped` | `NPlane` |
| `NPlane.flipped` | `pl: NPlane -> NPlane` |
| `_.IsCoincidentTo` | `other: NPlane * ?distanceTolerance: float * ?minCosine: float<cosine> -> bool` |
| `NPlane.areCoincident` | `distanceTolerance: float -> minCosine: float<cosine> -> a: NPlane -> b: NPlane -> bool` |
| `_.Move` | `v: Vec -> NPlane` |
| `NPlane.move` | `translation: Vec -> pl: NPlane -> NPlane` |
| `_.MoveX` | `distance: float -> NPlane` |
| `NPlane.moveX` | `distance: float -> pl: NPlane -> NPlane` |
| `_.MoveY` | `distance: float -> NPlane` |
| `NPlane.moveY` | `distance: float -> pl: NPlane -> NPlane` |
| `_.MoveZ` | `distance: float -> NPlane` |
| `NPlane.moveZ` | `distance: float -> pl: NPlane -> NPlane` |
| `_.Normal` | `UnitVec` |
| `NPlane.normal` | `p: NPlane -> UnitVec` |
| `_.Origin` | `Pnt` |
| `NPlane.origin` | `a: NPlane -> Pnt` |
| `_.PlaneAtClosestPnt` | `pnt: Pnt -> NPlane` |
| `NPlane.planeAtClosestPnt` | `pnt: Pnt -> pl: NPlane -> NPlane` |
| `_.Rotate` | `q: Quaternion -> NPlane` |
| `NPlane.rotate` | `q: Quaternion -> pl: NPlane -> NPlane` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> NPlane` |
| `NPlane.rotateAround` | `cen: Pnt -> q: Quaternion -> pl: NPlane -> NPlane` |
| `_.Scale` | `factor: float -> NPlane` |
| `NPlane.scale` | `factor: float -> pl: NPlane -> NPlane` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> NPlane` |
| `NPlane.scaleOn` | `cen: Pnt -> factor: float -> pl: NPlane -> NPlane` |
| `_.ToString` | `unit -> string` |
| `_.TransformRigid` | `m: RigidMatrix -> NPlane` |
| `NPlane.transformRigid` | `m: RigidMatrix -> pl: NPlane -> NPlane` |
| **Other static members** | |
| `NPlane.angle90ToUnitVec` | `v: UnitVec -> pl: NPlane -> float` |
| `NPlane.createFrom3Points` | `a: Pnt -> b: Pnt -> c: Pnt -> NPlane` |
| `NPlane.createFromNormal` | `normal: Vec -> pnt: Pnt -> NPlane` |
| `NPlane.createFromPPlane` | `p: PPlane -> NPlane` |
| `NPlane.createFromUnitNormal` | `normal: UnitVec -> pnt: Pnt -> NPlane` |
| `NPlane.createFromUnitNormalUnchecked` | `origin: Pnt * normal: UnitVec -> NPlane` |
| `NPlane.createUnchecked` | `originX: float * originY: float * originZ: float * normalX: float * normalY: float * normalZ: float -> NPlane` |
| `NPlane.doLinePlaneIntersect` | `ln: Line3D -> pl: NPlane -> bool` |
| `NPlane.equalsExact` | `a: NPlane -> b: NPlane -> bool` |
| `NPlane.equalsWithin` | `tol: float -> a: NPlane -> b: NPlane -> bool` |
| `NPlane.intersect` | `a: NPlane -> b: NPlane -> Line3D` |
| `NPlane.intersectLine` | `ln: Line3D -> pl: NPlane -> Pnt` |
| `NPlane.intersectRay` | `ln: Line3D -> pl: NPlane -> float` |
| `NPlane.offset` | `dist: float -> pl: NPlane -> NPlane` |
| `NPlane.offsetInDirection` | `dirPnt: Pnt -> dist: float -> pl: NPlane -> NPlane` |
| `NPlane.tryIntersect` | `a: NPlane -> b: NPlane -> Line3D voption` |
| `NPlane.tryIntersectLine` | `ln: Line3D -> pl: NPlane -> Pnt voption` |
| `NPlane.tryIntersectRay` | `ln: Line3D -> pl: NPlane -> float voption` |
| `NPlane.WorldXY` | `NPlane` |

## Rect2D / Rect3D

| Rect2D | Signature | Rect3D | Signature |
|:--|:--|:--|:--|
| `_.OriginX` | `float` | `_.OriginX` | `float` |
| `_.OriginY` | `float` | `_.OriginY` | `float` |
| `_.XAxisX` | `float` | `_.XAxisX` | `float` |
| `_.XAxisY` | `float` | `_.XAxisY` | `float` |
| `_.YAxisX` | `float` | `_.YAxisX` | `float` |
| `_.YAxisY` | `float` | `_.YAxisY` | `float` |
| — | *Z axis* | `_.OriginZ` | `float` |
| — | *Z axis* | `_.XAxisZ` | `float` |
| — | *Z axis* | `_.YAxisZ` | `float` |
| `_.Area` | `float` | `_.Area` | `float` |
| `Rect2D.area` | `r: Rect2D -> float` | `Rect3D.area` | `r: Rect3D -> float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `Rect2D.asFSharpCode` | `r: Rect2D -> string` | `Rect3D.asFSharpCode` | `r: Rect3D -> string` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `Rect2D.asString` | `r: Rect2D -> string` | `Rect3D.asString` | `r: Rect3D -> string` |
| `_.Center` | `Pt` | `_.Center` | `Pnt` |
| `Rect2D.center` | `r: Rect2D -> Pt` | `Rect3D.center` | `r: Rect3D -> Pnt` |
| `_.ClosestParameters` | `p: Pt -> float * float` | `_.ClosestParameters` | `p: Pnt -> float * float` |
| `Rect2D.closestParameters` | `p: Pt -> r: Rect2D -> float * float` | `Rect3D.closestParameters` | `p: Pnt -> r: Rect3D -> float * float` |
| `_.ClosestPoint` | `p: Pt -> Pt` | `_.ClosestPoint` | `p: Pnt -> Pnt` |
| `Rect2D.closestPoint` | `p: Pt -> r: Rect2D -> Pt` | `Rect3D.closestPoint` | `p: Pnt -> r: Rect3D -> Pnt` |
| `_.ContainsPt` | `p: Pt -> bool` | — | *inside of a planar area* |
| `Rect2D.containsPt` | `p: Pt -> r: Rect2D -> bool` | — | *inside of a planar area* |
| `_.ContainsXY` | `x: float * y: float -> bool` | — | *inside of a planar area* |
| `Rect2D.containsXY` | `x: float -> y: float -> r: Rect2D -> bool` | — | *inside of a planar area* |
| `_.CountZeroSides` | `int` | `_.CountZeroSides` | `int` |
| `Rect2D.countZeroSides` | `r: Rect2D -> int` | `Rect3D.countZeroSides` | `r: Rect3D -> int` |
| `_.Diagonal` | `Vc` | `_.Diagonal` | `Vec` |
| `Rect2D.diagonal` | `r: Rect2D -> Vc` | `Rect3D.diagonal` | `r: Rect3D -> Vec` |
| `_.DiagonalLine` | `Line2D` | `_.DiagonalLine` | `Line3D` |
| `Rect2D.diagonalLine` | `r: Rect2D -> Line2D` | `Rect3D.diagonalLine` | `r: Rect3D -> Line3D` |
| `_.Edge01` | `Line2D` | `_.Edge01` | `Line3D` |
| `Rect2D.edge01` | `r: Rect2D -> Line2D` | `Rect3D.edge01` | `r: Rect3D -> Line3D` |
| `_.Edge03` | `Line2D` | `_.Edge03` | `Line3D` |
| `Rect2D.edge03` | `r: Rect2D -> Line2D` | `Rect3D.edge03` | `r: Rect3D -> Line3D` |
| `_.Edge10` | `Line2D` | `_.Edge10` | `Line3D` |
| `Rect2D.edge10` | `r: Rect2D -> Line2D` | `Rect3D.edge10` | `r: Rect3D -> Line3D` |
| `_.Edge12` | `Line2D` | `_.Edge12` | `Line3D` |
| `Rect2D.edge12` | `r: Rect2D -> Line2D` | `Rect3D.edge12` | `r: Rect3D -> Line3D` |
| `_.Edge21` | `Line2D` | `_.Edge21` | `Line3D` |
| `Rect2D.edge21` | `r: Rect2D -> Line2D` | `Rect3D.edge21` | `r: Rect3D -> Line3D` |
| `_.Edge23` | `Line2D` | `_.Edge23` | `Line3D` |
| `Rect2D.edge23` | `r: Rect2D -> Line2D` | `Rect3D.edge23` | `r: Rect3D -> Line3D` |
| `_.Edge30` | `Line2D` | `_.Edge30` | `Line3D` |
| `Rect2D.edge30` | `r: Rect2D -> Line2D` | `Rect3D.edge30` | `r: Rect3D -> Line3D` |
| `_.Edge32` | `Line2D` | `_.Edge32` | `Line3D` |
| `Rect2D.edge32` | `r: Rect2D -> Line2D` | `Rect3D.edge32` | `r: Rect3D -> Line3D` |
| `_.Edges` | `Line2D array` | `_.Edges` | `Line3D array` |
| `Rect2D.edges` | `r: Rect2D -> Line2D array` | `Rect3D.edges` | `r: Rect3D -> Line3D array` |
| `_.EdgeX` | `Line2D` | `_.EdgeX` | `Line3D` |
| `Rect2D.edgeX` | `r: Rect2D -> Line2D` | `Rect3D.edgeX` | `r: Rect3D -> Line3D` |
| `_.EdgeY` | `Line2D` | `_.EdgeY` | `Line3D` |
| `Rect2D.edgeY` | `r: Rect2D -> Line2D` | `Rect3D.edgeY` | `r: Rect3D -> Line3D` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float -> Pt` | `_.EvaluateAt` | `xParameter: float * yParameter: float -> Pnt` |
| `Rect2D.evaluateAt` | `xParameter: float -> yParameter: float -> r: Rect2D -> Pt` | `Rect3D.evaluateAt` | `xParameter: float -> yParameter: float -> r: Rect3D -> Pnt` |
| `_.EvaluateDistance` | `xDistance: float * yDistance: float -> Pt` | `_.EvaluateDistance` | `xDistance: float * yDistance: float -> Pnt` |
| `Rect2D.evaluateDistance` | `xDistance: float -> yDistance: float -> r: Rect2D -> Pt` | `Rect3D.evaluateDistance` | `xDistance: float -> yDistance: float -> r: Rect3D -> Pnt` |
| `_.FarCorner` | `Pt` | `_.FarCorner` | `Pnt` |
| `Rect2D.farCorner` | `r: Rect2D -> Pt` | `Rect3D.farCorner` | `r: Rect3D -> Pnt` |
| — | *plane or normal* | `_.FlipOnDiagonal02` | `Rect3D` |
| — | *plane or normal* | `Rect3D.flipOnDiagonal02` | `r: Rect3D -> Rect3D` |
| — | *plane or normal* | `_.FlipOnDiagonal13` | `Rect3D` |
| — | *plane or normal* | `Rect3D.flipOnDiagonal13` | `r: Rect3D -> Rect3D` |
| — | *plane or normal* | `_.FlipOnLocalX` | `Rect3D` |
| — | *plane or normal* | `Rect3D.flipOnLocalX` | `r: Rect3D -> Rect3D` |
| — | *plane or normal* | `_.FlipOnLocalY` | `Rect3D` |
| — | *plane or normal* | `Rect3D.flipOnLocalY` | `r: Rect3D -> Rect3D` |
| `_.GetEdge` | `i: int -> Line2D` | `_.GetEdge` | `i: int -> Line3D` |
| `Rect2D.getEdge` | `i: int -> r: Rect2D -> Line2D` | `Rect3D.getEdge` | `i: int -> r: Rect3D -> Line3D` |
| `_.HasArea` | `bool` | `_.HasArea` | `bool` |
| `Rect2D.hasArea` | `r: Rect2D -> bool` | `Rect3D.hasArea` | `r: Rect3D -> bool` |
| `_.IsLine` | `bool` | `_.IsLine` | `bool` |
| `Rect2D.isLine` | `r: Rect2D -> bool` | `Rect3D.isLine` | `r: Rect3D -> bool` |
| `_.IsPoint` | `bool` | `_.IsPoint` | `bool` |
| `Rect2D.isPoint` | `r: Rect2D -> bool` | `Rect3D.isPoint` | `r: Rect3D -> bool` |
| `_.IsValid` | `bool` | `_.IsValid` | `bool` |
| `Rect2D.isValid` | `r: Rect2D -> bool` | `Rect3D.isValid` | `r: Rect3D -> bool` |
| `_.IsZero` | `bool` | `_.IsZero` | `bool` |
| `Rect2D.isZero` | `r: Rect2D -> bool` | `Rect3D.isZero` | `r: Rect3D -> bool` |
| `_.LongestEdge` | `float` | `_.LongestEdge` | `float` |
| `Rect2D.longestEdge` | `r: Rect2D -> float` | `Rect3D.longestEdge` | `r: Rect3D -> float` |
| `_.LongestEdgeSq` | `float` | `_.LongestEdgeSq` | `float` |
| `Rect2D.longestEdgeSq` | `r: Rect2D -> float` | `Rect3D.longestEdgeSq` | `r: Rect3D -> float` |
| `_.Move` | `v: Vc -> Rect2D` | `_.Move` | `v: Vec -> Rect3D` |
| `Rect2D.move` | `v: Vc -> r: Rect2D -> Rect2D` | `Rect3D.move` | `v: Vec -> r: Rect3D -> Rect3D` |
| `_.MoveX` | `distance: float -> Rect2D` | `_.MoveX` | `distance: float -> Rect3D` |
| `Rect2D.moveX` | `distance: float -> r: Rect2D -> Rect2D` | `Rect3D.moveX` | `distance: float -> r: Rect3D -> Rect3D` |
| `_.MoveY` | `distance: float -> Rect2D` | `_.MoveY` | `distance: float -> Rect3D` |
| `Rect2D.moveY` | `distance: float -> r: Rect2D -> Rect2D` | `Rect3D.moveY` | `distance: float -> r: Rect3D -> Rect3D` |
| — | *Z axis* | `_.MoveZ` | `distance: float -> Rect3D` |
| — | *Z axis* | `Rect3D.moveZ` | `distance: float -> r: Rect3D -> Rect3D` |
| — | *plane or normal* | `_.Normal` | `Vec` |
| — | *plane or normal* | `Rect3D.normal` | `r: Rect3D -> Vec` |
| — | *plane or normal* | `_.NormalUnit` | `UnitVec` |
| — | *plane or normal* | `Rect3D.normalUnit` | `r: Rect3D -> UnitVec` |
| `_.Origin` | `Pt` | `_.Origin` | `Pnt` |
| `Rect2D.origin` | `r: Rect2D -> Pt` | `Rect3D.origin` | `r: Rect3D -> Pnt` |
| — | *plane or normal* | `_.Plane` | `PPlane` |
| — | *plane or normal* | `Rect3D.plane` | `r: Rect3D -> PPlane` |
| `_.Pt0` | `Pt` | `_.Pnt0` | `Pnt` |
| `Rect2D.pt0` | `r: Rect2D -> Pt` | `Rect3D.pnt0` | `r: Rect3D -> Pnt` |
| `_.Pt1` | `Pt` | `_.Pnt1` | `Pnt` |
| `Rect2D.pt1` | `r: Rect2D -> Pt` | `Rect3D.pnt1` | `r: Rect3D -> Pnt` |
| `_.Pt2` | `Pt` | `_.Pnt2` | `Pnt` |
| `Rect2D.pt2` | `r: Rect2D -> Pt` | `Rect3D.pnt2` | `r: Rect3D -> Pnt` |
| `_.Pt3` | `Pt` | `_.Pnt3` | `Pnt` |
| `Rect2D.pt3` | `r: Rect2D -> Pt` | `Rect3D.pnt3` | `r: Rect3D -> Pnt` |
| `_.Points` | `Pt array` | `_.Points` | `Pnt array` |
| `Rect2D.points` | `r: Rect2D -> Pt array` | `Rect3D.points` | `r: Rect3D -> Pnt array` |
| `_.PointsLooped` | `Pt array` | `_.PointsLooped` | `Pnt array` |
| `Rect2D.pointsLooped` | `r: Rect2D -> Pt array` | `Rect3D.pointsLooped` | `r: Rect3D -> Pnt array` |
| `_.PointsXYCCW` | `ResizeArray<float>` | `_.PointsXYZ` | `ResizeArray<float>` |
| `Rect2D.pointsXYCCW` | `r: Rect2D -> ResizeArray<float>` | `Rect3D.pointsXYZ` | `r: Rect3D -> ResizeArray<float>` |
| `_.PointsXYCW` | `ResizeArray<float>` | — | *orientation in the plane* |
| `Rect2D.pointsXYCW` | `r: Rect2D -> ResizeArray<float>` | — | *orientation in the plane* |
| `_.PointsXYLoopedCCW` | `ResizeArray<float>` | `_.PointsXYZLooped` | `ResizeArray<float>` |
| `Rect2D.pointsXYLoopedCCW` | `r: Rect2D -> ResizeArray<float>` | `Rect3D.pointsXYZLooped` | `r: Rect3D -> ResizeArray<float>` |
| `_.PointsXYLoopedCW` | `ResizeArray<float>` | — | *orientation in the plane* |
| `Rect2D.pointsXYLoopedCW` | `r: Rect2D -> ResizeArray<float>` | — | *orientation in the plane* |
| `_.Rotate` | `rot: Rotation2D -> Rect2D` | `_.Rotate` | `q: Quaternion -> Rect3D` |
| `Rect2D.rotate` | `rot: Rotation2D -> rect: Rect2D -> Rect2D` | `Rect3D.rotate` | `q: Quaternion -> r: Rect3D -> Rect3D` |
| `_.RotateAround` | `cen: Pt -> rot: Rotation2D -> Rect2D` | `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Rect3D` |
| `Rect2D.rotateAround` | `cen: Pt -> rot: Rotation2D -> rect: Rect2D -> Rect2D` | `Rect3D.rotateAround` | `cen: Pnt -> q: Quaternion -> r: Rect3D -> Rect3D` |
| `_.RotateDegrees` | `angDegree: float -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `Rect2D.rotateDegrees` | `angDegree: float -> r: Rect2D -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `Rect2D.rotateDegreesAround` | `cen: Pt -> angDegree: float -> r: Rect2D -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateOrientation180` | `Rect2D` | `_.RotateOrientation180` | `Rect3D` |
| `Rect2D.rotateOrientation180` | `r: Rect2D -> Rect2D` | `Rect3D.rotateOrientation180` | `r: Rect3D -> Rect3D` |
| `_.RotateOrientation90CCW` | `Rect2D` | `_.RotateOrientation90CCW` | `Rect3D` |
| `Rect2D.rotateOrientation90CCW` | `r: Rect2D -> Rect2D` | `Rect3D.rotateOrientation90CCW` | `r: Rect3D -> Rect3D` |
| `_.RotateOrientation90CW` | `Rect2D` | `_.RotateOrientation90CW` | `Rect3D` |
| `Rect2D.rotateOrientation90CW` | `r: Rect2D -> Rect2D` | `Rect3D.rotateOrientation90CW` | `r: Rect3D -> Rect3D` |
| `_.RotateRadians` | `angRadians: float -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `Rect2D.rotateRadians` | `angRadians: float -> r: Rect2D -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `Rect2D.rotateRadiansAround` | `cen: Pt -> angRadians: float -> r: Rect2D -> Rect2D` | — | *a 3D rotation also needs an axis* |
| `_.Scale` | `factor: float -> Rect2D` | `_.Scale` | `factor: float -> Rect3D` |
| `Rect2D.scale` | `factor: float -> r: Rect2D -> Rect2D` | `Rect3D.scale` | `factor: float -> r: Rect3D -> Rect3D` |
| `_.ScaleOn` | `cen: Pt -> factor: float -> Rect2D` | `_.ScaleOn` | `cen: Pnt -> factor: float -> Rect3D` |
| `Rect2D.scaleOn` | `cen: Pt -> factor: float -> r: Rect2D -> Rect2D` | `Rect3D.scaleOn` | `cen: Pnt -> factor: float -> r: Rect3D -> Rect3D` |
| `_.ShortestEdge` | `float` | `_.ShortestEdge` | `float` |
| `Rect2D.shortestEdge` | `r: Rect2D -> float` | `Rect3D.shortestEdge` | `r: Rect3D -> float` |
| `_.ShortestEdgeSq` | `float` | `_.ShortestEdgeSq` | `float` |
| `Rect2D.shortestEdgeSq` | `r: Rect2D -> float` | `Rect3D.shortestEdgeSq` | `r: Rect3D -> float` |
| `_.SizeX` | `float` | `_.SizeX` | `float` |
| `Rect2D.sizeX` | `r: Rect2D -> float` | `Rect3D.sizeX` | `r: Rect3D -> float` |
| `_.SizeXSq` | `float` | `_.SizeXSq` | `float` |
| `Rect2D.sizeXSq` | `r: Rect2D -> float` | `Rect3D.sizeXSq` | `r: Rect3D -> float` |
| `_.SizeY` | `float` | `_.SizeY` | `float` |
| `Rect2D.sizeY` | `r: Rect2D -> float` | `Rect3D.sizeY` | `r: Rect3D -> float` |
| `_.SizeYSq` | `float` | `_.SizeYSq` | `float` |
| `Rect2D.sizeYSq` | `r: Rect2D -> float` | `Rect3D.sizeYSq` | `r: Rect3D -> float` |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *transformation matrix* | `_.TransformRigid` | `m: RigidMatrix -> Rect3D` |
| — | *transformation matrix* | `Rect3D.transformRigid` | `m: RigidMatrix -> r: Rect3D -> Rect3D` |
| `_.XAxis` | `Vc` | `_.XAxis` | `Vec` |
| `Rect2D.xAxis` | `r: Rect2D -> Vc` | `Rect3D.xAxis` | `r: Rect3D -> Vec` |
| `_.XAxisUnit` | `UnitVc` | `_.XAxisUnit` | `UnitVec` |
| `Rect2D.xAxisUnit` | `r: Rect2D -> UnitVc` | `Rect3D.xAxisUnit` | `r: Rect3D -> UnitVec` |
| `_.XCorner` | `Pt` | `_.XCorner` | `Pnt` |
| `Rect2D.xCorner` | `r: Rect2D -> Pt` | `Rect3D.xCorner` | `r: Rect3D -> Pnt` |
| `_.YAxis` | `Vc` | `_.YAxis` | `Vec` |
| `Rect2D.yAxis` | `r: Rect2D -> Vc` | `Rect3D.yAxis` | `r: Rect3D -> Vec` |
| `_.YAxisUnit` | `UnitVc` | `_.YAxisUnit` | `UnitVec` |
| `Rect2D.yAxisUnit` | `r: Rect2D -> UnitVc` | `Rect3D.yAxisUnit` | `r: Rect3D -> UnitVec` |
| `_.YCorner` | `Pt` | `_.YCorner` | `Pnt` |
| `Rect2D.yCorner` | `r: Rect2D -> Pt` | `Rect3D.yCorner` | `r: Rect3D -> Pnt` |
| **Other static members** | | | |
| `Rect2D.clipLine` | `line: Line2D -> rect: Rect2D -> Line2D` | — | *clipping in a fixed plane* |
| — | *plane or normal* | `Rect3D.createCenteredFromPlane` | `sizeX: float -> sizeY: float -> pl: PPlane -> Rect3D` |
| `Rect2D.createCenteredFromUnitVc` | `sizeX: float -> sizeY: float -> directionX: UnitVc -> center: Pt -> Rect2D` | — | *a 3D rectangle also needs a normal* |
| `Rect2D.createCenteredFromVc` | `sizeY: float -> x: Vc -> center: Pt -> Rect2D` | — | *a 3D rectangle also needs a normal* |
| `Rect2D.createFrom3Points` | `origin: Pt -> xPt: Pt -> yPt: Pt -> Rect2D` | `Rect3D.createFrom3Points` | `origin: Pnt -> xPnt: Pnt -> yPnt: Pnt -> Rect3D` |
| `Rect2D.createFromBounds` | `minX: float * minY: float * maxX: float * maxY: float -> Rect2D` | `Rect3D.createFromBounds2D` | `minX: float * minY: float * maxX: float * maxY: float -> Rect3D` |
| `Rect2D.createFromLine` | `offRight: float -> offLeft: float -> line: Line2D -> Rect2D` | — | *a 3D rectangle also needs a normal* |
| — | *plane or normal* | `Rect3D.createFromPlane` | `sizeX: float -> sizeY: float -> pl: PPlane -> Rect3D` |
| `Rect2D.createFromPointsAndVc` | `dirX: Vc -> pts: IList<Pt> -> Rect2D` | — | *a 3D rectangle also needs a normal* |
| `Rect2D.createFromUnitVc` | `sizeX: float -> sizeY: float -> directionX: UnitVc -> origin: Pt -> Rect2D` | — | *a 3D rectangle also needs a normal* |
| `Rect2D.createFromVc` | `sizeY: float -> x: Vc -> origin: Pt -> Rect2D` | — | *a 3D rectangle also needs a normal* |
| `Rect2D.createFromVcs` | `x: Vc -> y: Vc -> origin: Pt -> Rect2D` | `Rect3D.createFromVecs` | `x: Vec -> y: Vec -> origin: Pnt -> Rect3D` |
| `Rect2D.createFromVcsUnchecked` | `origin: Pt * x: Vc * y: Vc -> Rect2D` | `Rect3D.createFromVecsUnchecked` | `origin: Pnt * x: Vec * y: Vec -> Rect3D` |
| `Rect2D.createUnchecked` | `originX: float * originY: float * xaxisX: float * xaxisY: float * yaxisX: float * yaxisY: float -> Rect2D` | `Rect3D.createUnchecked` | `originX: float * originY: float * originZ: float * xAxisX: float * xAxisY: float * xAxisZ: float * yAxisX: float * yAxisY: float * yAxisZ: float -> Rect3D` |
| `Rect2D.equalsExact` | `a: Rect2D -> b: Rect2D -> bool` | `Rect3D.equalsExact` | `a: Rect3D -> b: Rect3D -> bool` |
| `Rect2D.equalsWithin` | `tol: float -> a: Rect2D -> b: Rect2D -> bool` | `Rect3D.equalsWithin` | `tol: float -> a: Rect3D -> b: Rect3D -> bool` |
| `Rect2D.expand` | `dist: float -> r: Rect2D -> Rect2D` | `Rect3D.expand` | `dist: float -> r: Rect3D -> Rect3D` |
| `Rect2D.expandRelative` | `factor: float -> r: Rect2D -> Rect2D` | `Rect3D.expandRelative` | `factor: float -> r: Rect3D -> Rect3D` |
| `Rect2D.expandRelativeXY` | `factorX: float -> factorY: float -> r: Rect2D -> Rect2D` | `Rect3D.expandRelativeXY` | `factorX: float -> factorY: float -> r: Rect3D -> Rect3D` |
| `Rect2D.expandXY` | `distX: float -> distY: float -> r: Rect2D -> Rect2D` | `Rect3D.expandXY` | `distX: float -> distY: float -> r: Rect3D -> Rect3D` |
| `Rect2D.fitToPoints` | `pts: IList<Pt> -> refRect: Rect2D -> Rect2D` | `Rect3D.fitToPoints` | `pts: IList<Pnt> -> refRect: Rect3D -> Rect3D` |
| `Rect2D.fitToPointsXY` | `xys: IList<float> -> refRect: Rect2D -> Rect2D` | `Rect3D.fitToPointsXYZ` | `xyzs: IList<float> -> refRect: Rect3D -> Rect3D` |
| `Rect2D.grid` | `xCount: int -> yCount: int -> rect: Rect2D -> Pt array array` | `Rect3D.grid` | `xCount: int -> yCount: int -> rect: Rect3D -> Pnt array array` |
| `Rect2D.gridMaxLength` | `xMaxLen: float -> yMaxLen: float -> rect: Rect2D -> Pt array array` | `Rect3D.gridMaxLength` | `xMaxLen: float -> yMaxLen: float -> rect: Rect3D -> Pnt array array` |
| `Rect2D.gridMinLength` | `xMinLen: float -> yMinLen: float -> rect: Rect2D -> Pt array array` | `Rect3D.gridMinLength` | `xMinLen: float -> yMinLen: float -> rect: Rect3D -> Pnt array array` |
| `Rect2D.intersectLine` | `line: Line2D -> rect: Rect2D -> float * float` | `Rect3D.intersectLine` | `ln: Line3D -> r: Rect3D -> Pnt` |
| `Rect2D.intersectRay` | `ray: Line2D -> rect: Rect2D -> float * float` | `Rect3D.intersectRay` | `ln: Line3D -> r: Rect3D -> float` |
| `Rect2D.iterPointsCCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` | `Rect3D.iterPointsCCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect2D.iterPointsCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` | `Rect3D.iterPointsCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect2D.iterPointsLoopedCCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` | `Rect3D.iterPointsLoopedCCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect2D.iterPointsLoopedCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` | `Rect3D.iterPointsLoopedCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect2D.moveAlongLocalX` | `distX: float -> r: Rect2D -> Rect2D` | `Rect3D.moveAlongLocalX` | `distX: float -> r: Rect3D -> Rect3D` |
| `Rect2D.moveAlongLocalY` | `distY: float -> r: Rect2D -> Rect2D` | `Rect3D.moveAlongLocalY` | `distY: float -> r: Rect3D -> Rect3D` |
| — | *Z axis* | `Rect3D.moveAlongLocalZ` | `distZ: float -> r: Rect3D -> Rect3D` |
| `Rect2D.notEqualsWithin` | `tol: float -> a: Rect2D -> b: Rect2D -> bool` | `Rect3D.notEqualsWithin` | `tol: float -> a: Rect3D -> b: Rect3D -> bool` |
| `Rect2D.offset` | `dist: float -> rect: Rect2D -> Rect2D` | `Rect3D.offset` | `dist: float -> rect: Rect3D -> Rect3D` |
| `Rect2D.offsetCorner` | `rect: Rect2D * corner: int * xOffset: float * yOffset: float * xWidth: float * yHeight: float -> Rect2D` | `Rect3D.offsetCorner` | `rect: Rect3D * corner: int * xOffset: float * yOffset: float * xSize: float * ySize: float -> Rect3D` |
| `Rect2D.offsetEdge` | `rect: Rect2D * edgeIdx: int * offEdge: float * width: float * offStart: float * offEnd: float -> Rect2D` | `Rect3D.offsetEdge` | `rect: Rect3D * edgeIdx: int * offEdge: float * width: float * offStart: float * offEnd: float -> Rect3D` |
| `Rect2D.offsetVariable` | `dist: float array -> rect: Rect2D -> Rect2D` | `Rect3D.offsetVariable` | `dist: float array -> rect: Rect3D -> Rect3D` |
| — | *Z axis* | `Rect3D.offsetZ` | `offsetDistance: float -> r: Rect3D -> Rect3D` |
| `Rect2D.subDivide` | `xCount: int -> yCount: int -> xGap: float -> yGap: float -> rect: Rect2D -> Rect2D array array` | `Rect3D.subDivide` | `xCount: int -> yCount: int -> xGap: float -> yGap: float -> rect: Rect3D -> Rect3D array array` |
| `Rect2D.subDivideMaxLength` | `rect: Rect2D * xMaxLen: float * yMaxLen: float * xGap: float * yGap: float -> Rect2D array array` | `Rect3D.subDivideMaxLength` | `rect: Rect3D * xMaxLen: float * yMaxLen: float * xGap: float * yGap: float -> Rect3D array array` |
| `Rect2D.subDivideMinLength` | `rect: Rect2D * xMinLen: float * yMinLen: float * xGap: float * yGap: float -> Rect2D array array` | `Rect3D.subDivideMinLength` | `rect: Rect3D * xMinLen: float * yMinLen: float * xGap: float * yGap: float -> Rect3D array array` |
| `Rect2D.tryClipLine` | `line: Line2D -> rect: Rect2D -> Line2D voption` | — | *clipping in a fixed plane* |
| `Rect2D.tryCreateFrom3Points` | `origin: Pt -> xPt: Pt -> yPt: Pt -> Rect2D voption` | `Rect3D.tryCreateFrom3Points` | `origin: Pnt -> xPnt: Pnt -> yPnt: Pnt -> Rect3D voption` |
| `Rect2D.tryIntersectLine` | `line: Line2D -> rect: Rect2D -> (float * float) voption` | `Rect3D.tryIntersectLine` | `ln: Line3D -> r: Rect3D -> Pnt voption` |
| `Rect2D.tryIntersectRay` | `ray: Line2D -> rect: Rect2D -> (float * float) voption` | `Rect3D.tryIntersectRay` | `ln: Line3D -> r: Rect3D -> float voption` |

## Box

| Box | Signature |
|:--|:--|
| `_.OriginX` | `float` |
| `_.OriginY` | `float` |
| `_.OriginZ` | `float` |
| `_.XAxisX` | `float` |
| `_.XAxisY` | `float` |
| `_.XAxisZ` | `float` |
| `_.YAxisX` | `float` |
| `_.YAxisY` | `float` |
| `_.YAxisZ` | `float` |
| `_.ZAxisX` | `float` |
| `_.ZAxisY` | `float` |
| `_.ZAxisZ` | `float` |
| `_.AreaOfBiggestFace` | `float` |
| `Box.areaOfBiggestFace` | `b: Box -> float` |
| `_.AreaOfSmallestFace` | `float` |
| `Box.areaOfSmallestFace` | `b: Box -> float` |
| `_.AsFSharpCode` | `string` |
| `Box.asFSharpCode` | `b: Box -> string` |
| `_.AsString` | `string` |
| `Box.asString` | `b: Box -> string` |
| `_.BackFace` | `Rect3D` |
| `Box.backFace` | `b: Box -> Rect3D` |
| `_.BottomFace` | `Rect3D` |
| `Box.bottomFace` | `b: Box -> Rect3D` |
| `_.Center` | `Pnt` |
| `Box.center` | `b: Box -> Pnt` |
| `_.ContainsPnt` | `p: Pnt -> bool` |
| `Box.containsPnt` | `p: Pnt -> b: Box -> bool` |
| `_.ContainsXYZ` | `x: float * y: float * z: float -> bool` |
| `Box.containsXYZ` | `x: float -> y: float -> z: float -> b: Box -> bool` |
| `_.CountZeroSides` | `int` |
| `Box.countZeroSides` | `b: Box -> int` |
| `_.Diagonal` | `Vec` |
| `Box.diagonal` | `b: Box -> Vec` |
| `_.DoesIntersectPlane` | `pl: NPlane -> bool` |
| `Box.doesIntersectPlane` | `pl: NPlane -> b: Box -> bool` |
| `_.Edge01` | `Line3D` |
| `Box.edge01` | `b: Box -> Line3D` |
| `_.Edge03` | `Line3D` |
| `Box.edge03` | `b: Box -> Line3D` |
| `_.Edge04` | `Line3D` |
| `Box.edge04` | `b: Box -> Line3D` |
| `_.Edge10` | `Line3D` |
| `Box.edge10` | `b: Box -> Line3D` |
| `_.Edge12` | `Line3D` |
| `Box.edge12` | `b: Box -> Line3D` |
| `_.Edge15` | `Line3D` |
| `Box.edge15` | `b: Box -> Line3D` |
| `_.Edge21` | `Line3D` |
| `Box.edge21` | `b: Box -> Line3D` |
| `_.Edge23` | `Line3D` |
| `Box.edge23` | `b: Box -> Line3D` |
| `_.Edge26` | `Line3D` |
| `Box.edge26` | `b: Box -> Line3D` |
| `_.Edge30` | `Line3D` |
| `Box.edge30` | `b: Box -> Line3D` |
| `_.Edge32` | `Line3D` |
| `Box.edge32` | `b: Box -> Line3D` |
| `_.Edge37` | `Line3D` |
| `Box.edge37` | `b: Box -> Line3D` |
| `_.Edge40` | `Line3D` |
| `Box.edge40` | `b: Box -> Line3D` |
| `_.Edge45` | `Line3D` |
| `Box.edge45` | `b: Box -> Line3D` |
| `_.Edge47` | `Line3D` |
| `Box.edge47` | `b: Box -> Line3D` |
| `_.Edge51` | `Line3D` |
| `Box.edge51` | `b: Box -> Line3D` |
| `_.Edge54` | `Line3D` |
| `Box.edge54` | `b: Box -> Line3D` |
| `_.Edge56` | `Line3D` |
| `Box.edge56` | `b: Box -> Line3D` |
| `_.Edge62` | `Line3D` |
| `Box.edge62` | `b: Box -> Line3D` |
| `_.Edge65` | `Line3D` |
| `Box.edge65` | `b: Box -> Line3D` |
| `_.Edge67` | `Line3D` |
| `Box.edge67` | `b: Box -> Line3D` |
| `_.Edge73` | `Line3D` |
| `Box.edge73` | `b: Box -> Line3D` |
| `_.Edge74` | `Line3D` |
| `Box.edge74` | `b: Box -> Line3D` |
| `_.Edge76` | `Line3D` |
| `Box.edge76` | `b: Box -> Line3D` |
| `_.Edges` | `Line3D array` |
| `Box.edges` | `b: Box -> Line3D array` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float * zParameter: float -> Pnt` |
| `Box.evaluateAt` | `xParameter: float -> yParameter: float -> zParameter: float -> b: Box -> Pnt` |
| `_.Faces` | `Rect3D array` |
| `Box.faces` | `b: Box -> Rect3D array` |
| `_.FarCorner` | `Pnt` |
| `Box.farCorner` | `b: Box -> Pnt` |
| `_.FrontFace` | `Rect3D` |
| `Box.frontFace` | `b: Box -> Rect3D` |
| `_.GetEdge` | `edgeIndex: int -> Line3D` |
| `Box.getEdge` | `edgeIndex: int -> b: Box -> Line3D` |
| `_.GetFace` | `faceIndex: int -> Rect3D` |
| `Box.getFace` | `faceIndex: int -> b: Box -> Rect3D` |
| `_.GetLine` | `startPointIndex: int * endPointIndex: int -> Line3D` |
| `Box.getLine` | `startPointIndex: int -> endPointIndex: int -> b: Box -> Line3D` |
| `_.GetPoint` | `pointIndex: int -> Pnt` |
| `Box.getPoint` | `pointIndex: int -> b: Box -> Pnt` |
| `_.HasVolume` | `bool` |
| `Box.hasVolume` | `b: Box -> bool` |
| `_.IntersectPlane` | `pl: NPlane -> ResizeArray<Pnt>` |
| `Box.intersectPlane` | `pl: NPlane -> b: Box -> ResizeArray<Pnt>` |
| `_.IntersectRay` | `ray: Line3D -> float * float` |
| `Box.intersectRay` | `ray: Line3D -> box: Box -> float * float` |
| `_.IsFlat` | `bool` |
| `Box.isFlat` | `b: Box -> bool` |
| `_.IsLine` | `bool` |
| `Box.isLine` | `b: Box -> bool` |
| `_.IsPoint` | `bool` |
| `Box.isPoint` | `b: Box -> bool` |
| `_.IsValid` | `bool` |
| `Box.isValid` | `b: Box -> bool` |
| `_.IsZero` | `bool` |
| `Box.isZero` | `b: Box -> bool` |
| `_.LeftFace` | `Rect3D` |
| `Box.leftFace` | `b: Box -> Rect3D` |
| `_.LongestEdge` | `float` |
| `Box.longestEdge` | `b: Box -> float` |
| `_.LongestEdgeSq` | `float` |
| `Box.longestEdgeSq` | `b: Box -> float` |
| `_.Move` | `v: Vec -> Box` |
| `Box.move` | `v: Vec -> b: Box -> Box` |
| `_.MoveX` | `distance: float -> Box` |
| `Box.moveX` | `distance: float -> b: Box -> Box` |
| `_.MoveY` | `distance: float -> Box` |
| `Box.moveY` | `distance: float -> b: Box -> Box` |
| `_.MoveZ` | `distance: float -> Box` |
| `Box.moveZ` | `distance: float -> b: Box -> Box` |
| `_.Origin` | `Pnt` |
| `Box.origin` | `b: Box -> Pnt` |
| `_.Plane` | `PPlane` |
| `Box.plane` | `b: Box -> PPlane` |
| `_.Pnt0` | `Pnt` |
| `Box.pnt0` | `b: Box -> Pnt` |
| `_.Pnt0X` | `float` |
| `_.Pnt0Y` | `float` |
| `_.Pnt0Z` | `float` |
| `_.Pnt1` | `Pnt` |
| `Box.pnt1` | `b: Box -> Pnt` |
| `_.Pnt1X` | `float` |
| `_.Pnt1Y` | `float` |
| `_.Pnt1Z` | `float` |
| `_.Pnt2` | `Pnt` |
| `Box.pnt2` | `b: Box -> Pnt` |
| `_.Pnt2X` | `float` |
| `_.Pnt2Y` | `float` |
| `_.Pnt2Z` | `float` |
| `_.Pnt3` | `Pnt` |
| `Box.pnt3` | `b: Box -> Pnt` |
| `_.Pnt3X` | `float` |
| `_.Pnt3Y` | `float` |
| `_.Pnt3Z` | `float` |
| `_.Pnt4` | `Pnt` |
| `Box.pnt4` | `b: Box -> Pnt` |
| `_.Pnt4X` | `float` |
| `_.Pnt4Y` | `float` |
| `_.Pnt4Z` | `float` |
| `_.Pnt5` | `Pnt` |
| `Box.pnt5` | `b: Box -> Pnt` |
| `_.Pnt5X` | `float` |
| `_.Pnt5Y` | `float` |
| `_.Pnt5Z` | `float` |
| `_.Pnt6` | `Pnt` |
| `Box.pnt6` | `b: Box -> Pnt` |
| `_.Pnt6X` | `float` |
| `_.Pnt6Y` | `float` |
| `_.Pnt6Z` | `float` |
| `_.Pnt7` | `Pnt` |
| `Box.pnt7` | `b: Box -> Pnt` |
| `_.Pnt7X` | `float` |
| `_.Pnt7Y` | `float` |
| `_.Pnt7Z` | `float` |
| `_.Points` | `Pnt array` |
| `Box.points` | `b: Box -> Pnt array` |
| `_.RightFace` | `Rect3D` |
| `Box.rightFace` | `b: Box -> Rect3D` |
| `_.Rotate` | `q: Quaternion -> Box` |
| `Box.rotate` | `q: Quaternion -> b: Box -> Box` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Box` |
| `Box.rotateAround` | `cen: Pnt -> q: Quaternion -> b: Box -> Box` |
| `_.Scale` | `factor: float -> Box` |
| `Box.scale` | `factor: float -> b: Box -> Box` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> Box` |
| `Box.scaleOn` | `cen: Pnt -> factor: float -> b: Box -> Box` |
| `_.ShortestEdge` | `float` |
| `Box.shortestEdge` | `b: Box -> float` |
| `_.ShortestEdgeSq` | `float` |
| `Box.shortestEdgeSq` | `b: Box -> float` |
| `_.SizeX` | `float` |
| `Box.sizeX` | `b: Box -> float` |
| `_.SizeXSq` | `float` |
| `Box.sizeXSq` | `b: Box -> float` |
| `_.SizeY` | `float` |
| `Box.sizeY` | `b: Box -> float` |
| `_.SizeYSq` | `float` |
| `Box.sizeYSq` | `b: Box -> float` |
| `_.SizeZ` | `float` |
| `Box.sizeZ` | `b: Box -> float` |
| `_.SizeZSq` | `float` |
| `Box.sizeZSq` | `b: Box -> float` |
| `_.TopFace` | `Rect3D` |
| `Box.topFace` | `b: Box -> Rect3D` |
| `_.ToString` | `unit -> string` |
| `_.TransformRigid` | `m: RigidMatrix -> Box` |
| `Box.transformRigid` | `m: RigidMatrix -> b: Box -> Box` |
| `_.TryIntersectRay` | `ray: Line3D -> (float * float) voption` |
| `Box.tryIntersectRay` | `ray: Line3D -> box: Box -> (float * float) voption` |
| `_.Volume` | `float` |
| `Box.volume` | `b: Box -> float` |
| `_.XAxis` | `Vec` |
| `Box.xAxis` | `b: Box -> Vec` |
| `_.XAxisUnit` | `UnitVec` |
| `Box.xAxisUnit` | `b: Box -> UnitVec` |
| `_.YAxis` | `Vec` |
| `Box.yAxis` | `b: Box -> Vec` |
| `_.YAxisUnit` | `UnitVec` |
| `Box.yAxisUnit` | `b: Box -> UnitVec` |
| `_.ZAxis` | `Vec` |
| `Box.zAxis` | `b: Box -> Vec` |
| `_.ZAxisUnit` | `UnitVec` |
| `Box.zAxisUnit` | `b: Box -> UnitVec` |
| **Other static members** | |
| `Box.areAligned` | `minCosine: float<cosine> -> a: Box -> b: Box -> bool` |
| `Box.create` | `xAxis: Vec -> yAxis: Vec -> zAxis: Vec -> origin: Pnt -> Box` |
| `Box.createFromAxesUnchecked` | `origin: Pnt * xAxis: Vec * yAxis: Vec * zAxis: Vec -> Box` |
| `Box.createFromBounds` | `minX: float * minY: float * minZ: float * maxX: float * maxY: float * maxZ: float -> Box` |
| `Box.createFromPlane` | `sizeX: float -> sizeY: float -> sizeZ: float -> plane: PPlane -> Box` |
| `Box.createFromPointsAndPlane` | `pl: PPlane -> pts: IList<Pnt> -> Box` |
| `Box.createFromPointsAndVecs` | `dirX: Vec -> dirY: Vec -> pts: IList<Pnt> -> Box` |
| `Box.createFromRect2D` | `zLow: float -> zHigh: float -> r: Rect2D -> Box` |
| `Box.createFromRect3D` | `zLow: float -> zHigh: float -> r: Rect3D -> Box` |
| `Box.createUnchecked` | `originX: float * originY: float * originZ: float * xAxisX: float * xAxisY: float * xAxisZ: float * yAxisX: float * yAxisY: float * yAxisZ: float * zAxisX: float * zAxisY: float * zAxisZ: float -> Box` |
| `Box.equalsExact` | `a: Box -> b: Box -> bool` |
| `Box.equalsWithin` | `tol: float -> a: Box -> b: Box -> bool` |
| `Box.expand` | `dist: float -> b: Box -> Box` |
| `Box.expandRelative` | `factor: float -> b: Box -> Box` |
| `Box.expandRelativeXYZ` | `factorX: float -> factorY: float -> factorZ: float -> b: Box -> Box` |
| `Box.expandXYZ` | `distX: float -> distY: float -> distZ: float -> b: Box -> Box` |
| `Box.failIfNotAlignedTo` | `a: Box -> msg: string -> b: Box -> Box` |
| `Box.getBoxBetween` | `a: Box -> b: Box -> Box` |
| `Box.getBoxesAlignment` | `a: Box -> b: Box -> float` |
| `Box.moveAlongLocalX` | `distX: float -> b: Box -> Box` |
| `Box.moveAlongLocalY` | `distY: float -> b: Box -> Box` |
| `Box.moveAlongLocalZ` | `distZ: float -> b: Box -> Box` |
| `Box.notEqualsWithin` | `tol: float -> a: Box -> b: Box -> bool` |
| `Box.offset` | `distBottom: float -> distFront: float -> distRight: float -> distBack: float -> distLeft: float -> distTop: float -> b: Box -> Box` |
| `Box.tryGetBoxBetween` | `a: Box -> b: Box -> Box voption` |
| `Box.withOrigin` | `origin: Pnt -> b: Box -> Box` |
| `Box.withSizeX` | `sizeX: float -> b: Box -> Box` |
| `Box.withSizeY` | `sizeY: float -> b: Box -> Box` |
| `Box.withSizeZ` | `sizeZ: float -> b: Box -> Box` |

## FreeBox

| FreeBox | Signature |
|:--|:--|
| `_.AsFSharpCode` | `string` |
| `FreeBox.asFSharpCode` | `b: FreeBox -> string` |
| `_.AsPoints` | `Pnt array` |
| `FreeBox.asPoints` | `b: FreeBox -> Pnt array` |
| `_.AsString` | `string` |
| `FreeBox.asString` | `b: FreeBox -> string` |
| `_.Clone` | `unit -> FreeBox` |
| `FreeBox.clone` | `b: FreeBox -> FreeBox` |
| `_.Duplicate` | `unit -> FreeBox` |
| `FreeBox.duplicate` | `b: FreeBox -> FreeBox` |
| `_.Edge01` | `Line3D` |
| `FreeBox.edge01` | `b: FreeBox -> Line3D` |
| `_.Edge03` | `Line3D` |
| `FreeBox.edge03` | `b: FreeBox -> Line3D` |
| `_.Edge04` | `Line3D` |
| `FreeBox.edge04` | `b: FreeBox -> Line3D` |
| `_.Edge10` | `Line3D` |
| `FreeBox.edge10` | `b: FreeBox -> Line3D` |
| `_.Edge12` | `Line3D` |
| `FreeBox.edge12` | `b: FreeBox -> Line3D` |
| `_.Edge15` | `Line3D` |
| `FreeBox.edge15` | `b: FreeBox -> Line3D` |
| `_.Edge21` | `Line3D` |
| `FreeBox.edge21` | `b: FreeBox -> Line3D` |
| `_.Edge23` | `Line3D` |
| `FreeBox.edge23` | `b: FreeBox -> Line3D` |
| `_.Edge26` | `Line3D` |
| `FreeBox.edge26` | `b: FreeBox -> Line3D` |
| `_.Edge30` | `Line3D` |
| `FreeBox.edge30` | `b: FreeBox -> Line3D` |
| `_.Edge32` | `Line3D` |
| `FreeBox.edge32` | `b: FreeBox -> Line3D` |
| `_.Edge37` | `Line3D` |
| `FreeBox.edge37` | `b: FreeBox -> Line3D` |
| `_.Edge40` | `Line3D` |
| `FreeBox.edge40` | `b: FreeBox -> Line3D` |
| `_.Edge45` | `Line3D` |
| `FreeBox.edge45` | `b: FreeBox -> Line3D` |
| `_.Edge47` | `Line3D` |
| `FreeBox.edge47` | `b: FreeBox -> Line3D` |
| `_.Edge51` | `Line3D` |
| `FreeBox.edge51` | `b: FreeBox -> Line3D` |
| `_.Edge54` | `Line3D` |
| `FreeBox.edge54` | `b: FreeBox -> Line3D` |
| `_.Edge56` | `Line3D` |
| `FreeBox.edge56` | `b: FreeBox -> Line3D` |
| `_.Edge62` | `Line3D` |
| `FreeBox.edge62` | `b: FreeBox -> Line3D` |
| `_.Edge65` | `Line3D` |
| `FreeBox.edge65` | `b: FreeBox -> Line3D` |
| `_.Edge67` | `Line3D` |
| `FreeBox.edge67` | `b: FreeBox -> Line3D` |
| `_.Edge73` | `Line3D` |
| `FreeBox.edge73` | `b: FreeBox -> Line3D` |
| `_.Edge74` | `Line3D` |
| `FreeBox.edge74` | `b: FreeBox -> Line3D` |
| `_.Edge76` | `Line3D` |
| `FreeBox.edge76` | `b: FreeBox -> Line3D` |
| `_.Edges` | `Line3D array` |
| `FreeBox.edges` | `b: FreeBox -> Line3D array` |
| `_.GetLine` | `startPointIndex: int -> endPointIndex: int -> Line3D` |
| `FreeBox.getLine` | `startPointIndex: int -> endPointIndex: int -> b: FreeBox -> Line3D` |
| `_.GetPoint` | `pointIndex: int -> Pnt` |
| `FreeBox.getPoint` | `pointIndex: int -> b: FreeBox -> Pnt` |
| `_.GetX` | `pointIndex: int -> float` |
| `FreeBox.getX` | `pointIndex: int -> b: FreeBox -> float` |
| `_.GetY` | `pointIndex: int -> float` |
| `FreeBox.getY` | `pointIndex: int -> b: FreeBox -> float` |
| `_.GetZ` | `pointIndex: int -> float` |
| `FreeBox.getZ` | `pointIndex: int -> b: FreeBox -> float` |
| `_.Move` | `v: Vec -> unit` |
| `FreeBox.move` | `v: Vec -> b: FreeBox -> FreeBox` |
| `_.MovePoint` | `pointIndex: int -> v: Vec -> unit` |
| `FreeBox.movePoint` | `pointIndex: int -> v: Vec -> b: FreeBox -> unit` |
| `_.MoveX` | `distance: float -> unit` |
| `FreeBox.moveX` | `distance: float -> b: FreeBox -> FreeBox` |
| `_.MoveXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> unit` |
| `FreeBox.moveXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> b: FreeBox -> unit` |
| `_.MoveY` | `distance: float -> unit` |
| `FreeBox.moveY` | `distance: float -> b: FreeBox -> FreeBox` |
| `_.MoveZ` | `distance: float -> unit` |
| `FreeBox.moveZ` | `distance: float -> b: FreeBox -> FreeBox` |
| `_.Pnt0` | `Pnt with get, set` |
| `FreeBox.pnt0` | `b: FreeBox -> Pnt` |
| `_.Pnt0X` | `float with get, set` |
| `FreeBox.pnt0X` | `b: FreeBox -> float` |
| `_.Pnt0Y` | `float with get, set` |
| `FreeBox.pnt0Y` | `b: FreeBox -> float` |
| `_.Pnt0Z` | `float with get, set` |
| `FreeBox.pnt0Z` | `b: FreeBox -> float` |
| `_.Pnt1` | `Pnt with get, set` |
| `FreeBox.pnt1` | `b: FreeBox -> Pnt` |
| `_.Pnt1X` | `float with get, set` |
| `FreeBox.pnt1X` | `b: FreeBox -> float` |
| `_.Pnt1Y` | `float with get, set` |
| `FreeBox.pnt1Y` | `b: FreeBox -> float` |
| `_.Pnt1Z` | `float with get, set` |
| `FreeBox.pnt1Z` | `b: FreeBox -> float` |
| `_.Pnt2` | `Pnt with get, set` |
| `FreeBox.pnt2` | `b: FreeBox -> Pnt` |
| `_.Pnt2X` | `float with get, set` |
| `FreeBox.pnt2X` | `b: FreeBox -> float` |
| `_.Pnt2Y` | `float with get, set` |
| `FreeBox.pnt2Y` | `b: FreeBox -> float` |
| `_.Pnt2Z` | `float with get, set` |
| `FreeBox.pnt2Z` | `b: FreeBox -> float` |
| `_.Pnt3` | `Pnt with get, set` |
| `FreeBox.pnt3` | `b: FreeBox -> Pnt` |
| `_.Pnt3X` | `float with get, set` |
| `FreeBox.pnt3X` | `b: FreeBox -> float` |
| `_.Pnt3Y` | `float with get, set` |
| `FreeBox.pnt3Y` | `b: FreeBox -> float` |
| `_.Pnt3Z` | `float with get, set` |
| `FreeBox.pnt3Z` | `b: FreeBox -> float` |
| `_.Pnt4` | `Pnt with get, set` |
| `FreeBox.pnt4` | `b: FreeBox -> Pnt` |
| `_.Pnt4X` | `float with get, set` |
| `FreeBox.pnt4X` | `b: FreeBox -> float` |
| `_.Pnt4Y` | `float with get, set` |
| `FreeBox.pnt4Y` | `b: FreeBox -> float` |
| `_.Pnt4Z` | `float with get, set` |
| `FreeBox.pnt4Z` | `b: FreeBox -> float` |
| `_.Pnt5` | `Pnt with get, set` |
| `FreeBox.pnt5` | `b: FreeBox -> Pnt` |
| `_.Pnt5X` | `float with get, set` |
| `FreeBox.pnt5X` | `b: FreeBox -> float` |
| `_.Pnt5Y` | `float with get, set` |
| `FreeBox.pnt5Y` | `b: FreeBox -> float` |
| `_.Pnt5Z` | `float with get, set` |
| `FreeBox.pnt5Z` | `b: FreeBox -> float` |
| `_.Pnt6` | `Pnt with get, set` |
| `FreeBox.pnt6` | `b: FreeBox -> Pnt` |
| `_.Pnt6X` | `float with get, set` |
| `FreeBox.pnt6X` | `b: FreeBox -> float` |
| `_.Pnt6Y` | `float with get, set` |
| `FreeBox.pnt6Y` | `b: FreeBox -> float` |
| `_.Pnt6Z` | `float with get, set` |
| `FreeBox.pnt6Z` | `b: FreeBox -> float` |
| `_.Pnt7` | `Pnt with get, set` |
| `FreeBox.pnt7` | `b: FreeBox -> Pnt` |
| `_.Pnt7X` | `float with get, set` |
| `FreeBox.pnt7X` | `b: FreeBox -> float` |
| `_.Pnt7Y` | `float with get, set` |
| `FreeBox.pnt7Y` | `b: FreeBox -> float` |
| `_.Pnt7Z` | `float with get, set` |
| `FreeBox.pnt7Z` | `b: FreeBox -> float` |
| `_.Rotate` | `q: Quaternion -> unit` |
| `FreeBox.rotate` | `q: Quaternion -> b: FreeBox -> FreeBox` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> unit` |
| `FreeBox.rotateAround` | `cen: Pnt -> q: Quaternion -> b: FreeBox -> FreeBox` |
| `_.Scale` | `factor: float -> unit` |
| `FreeBox.scale` | `factor: float -> b: FreeBox -> FreeBox` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> unit` |
| `FreeBox.scaleOn` | `cen: Pnt -> factor: float -> b: FreeBox -> FreeBox` |
| `_.SetPoint` | `pointIndex: int -> p: Pnt -> unit` |
| `FreeBox.setPoint` | `pointIndex: int -> p: Pnt -> b: FreeBox -> unit` |
| `_.SetXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> unit` |
| `FreeBox.setXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> b: FreeBox -> unit` |
| `_.ToString` | `unit -> string` |
| `_.Transform` | `m: Matrix -> unit` |
| `FreeBox.transform` | `m: Matrix -> b: FreeBox -> FreeBox` |
| `_.TransformRigid` | `m: RigidMatrix -> unit` |
| `FreeBox.transformRigid` | `m: RigidMatrix -> b: FreeBox -> FreeBox` |
| `_.XYZs` | `float array` |
| `FreeBox.xyzs` | `b: FreeBox -> float array` |
| **Other static members** | |
| `FreeBox.createFrom4PointArray` | `zMin: float -> zMax: float -> pts: Pt array -> FreeBox` |
| `FreeBox.createFrom4Points` | `zMin: float * zMax: float * a: Pt * b: Pt * c: Pt * d: Pt -> FreeBox` |
| `FreeBox.createFrom8PointArray` | `pts: Pnt array -> FreeBox` |
| `FreeBox.createFromBox` | `box: Box -> FreeBox` |
| `FreeBox.createFromXYZs` | `xyzs: float array -> FreeBox` |

## BRect / BBox

| BRect | Signature | BBox | Signature |
|:--|:--|:--|:--|
| `_.MinX` | `float` | `_.MinX` | `float` |
| `_.MinY` | `float` | `_.MinY` | `float` |
| `_.MaxX` | `float` | `_.MaxX` | `float` |
| `_.MaxY` | `float` | `_.MaxY` | `float` |
| — | *Z axis* | `_.MinZ` | `float` |
| — | *Z axis* | `_.MaxZ` | `float` |
| `_.AsRect2D` | `Rect2D` | `_.AsBox` | `Box` |
| `BRect.asRect2D` | `r: BRect -> Rect2D` | `BBox.asBox` | `b: BBox -> Box` |
| — | *conversion between 2D and 3D* | `_.AsBRect` | `BRect` |
| — | *conversion between 2D and 3D* | `BBox.asBRect` | `b: BBox -> BRect` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `BRect.asFSharpCode` | `r: BRect -> string` | `BBox.asFSharpCode` | `b: BBox -> string` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `BRect.asString` | `r: BRect -> string` | `BBox.asString` | `b: BBox -> string` |
| — | *corners, edges and faces of a box* | `_.BackFace` | `Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.backFace` | `b: BBox -> Rect3D` |
| — | *corners, edges and faces of a box* | `_.BottomFace` | `Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.bottomFace` | `b: BBox -> Rect3D` |
| — | *corners, edges and faces of a box* | `_.BottomPoints` | `Pnt array` |
| — | *corners, edges and faces of a box* | `BBox.bottomPoints` | `b: BBox -> Pnt array` |
| — | *corners, edges and faces of a box* | `_.BottomPointsLooped` | `Pnt array` |
| — | *corners, edges and faces of a box* | `BBox.bottomPointsLooped` | `b: BBox -> Pnt array` |
| `_.Center` | `Pt` | `_.Center` | `Pnt` |
| `BRect.center` | `r: BRect -> Pt` | `BBox.center` | `b: BBox -> Pnt` |
| `_.Contains` | `o: BRect -> bool` | `_.Contains` | `o: BBox -> bool` |
| `BRect.contains` | `rectInside: BRect -> surroundingRect: BRect -> bool` | `BBox.contains` | `boxInside: BBox -> surroundingBox: BBox -> bool` |
| `_.ContainsPt` | `p: Pt -> bool` | `_.ContainsPnt` | `p: Pnt -> bool` |
| `BRect.containsPt` | `pt: Pt -> rect: BRect -> bool` | `BBox.containsPnt` | `pnt: Pnt -> box: BBox -> bool` |
| `_.ContainsXY` | `x: float * y: float -> bool` | `_.ContainsXYZ` | `x: float * y: float * z: float -> bool` |
| `BRect.containsXY` | `x: float -> y: float -> rect: BRect -> bool` | `BBox.containsXYZ` | `x: float -> y: float -> z: float -> box: BBox -> bool` |
| `_.CountZeroSides` | `int` | `_.CountZeroSides` | `int` |
| `BRect.countZeroSides` | `r: BRect -> int` | `BBox.countZeroSides` | `b: BBox -> int` |
| `_.Diagonal` | `Vc` | `_.Diagonal` | `Vec` |
| `BRect.diagonal` | `r: BRect -> Vc` | `BBox.diagonal` | `b: BBox -> Vec` |
| — | *plane or normal* | `_.DoesIntersectPlane` | `pl: NPlane -> bool` |
| — | *plane or normal* | `BBox.doesIntersectPlane` | `pl: NPlane -> b: BBox -> bool` |
| `_.Edge01` | `Line2D` | `_.Edge01` | `Line3D` |
| `BRect.edge01` | `r: BRect -> Line2D` | `BBox.edge01` | `b: BBox -> Line3D` |
| `_.Edge03` | `Line2D` | `_.Edge03` | `Line3D` |
| `BRect.edge03` | `r: BRect -> Line2D` | `BBox.edge03` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge04` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge04` | `b: BBox -> Line3D` |
| `_.Edge10` | `Line2D` | `_.Edge10` | `Line3D` |
| `BRect.edge10` | `r: BRect -> Line2D` | `BBox.edge10` | `b: BBox -> Line3D` |
| `_.Edge12` | `Line2D` | `_.Edge12` | `Line3D` |
| `BRect.edge12` | `r: BRect -> Line2D` | `BBox.edge12` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge15` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge15` | `b: BBox -> Line3D` |
| `_.Edge21` | `Line2D` | `_.Edge21` | `Line3D` |
| `BRect.edge21` | `r: BRect -> Line2D` | `BBox.edge21` | `b: BBox -> Line3D` |
| `_.Edge23` | `Line2D` | `_.Edge23` | `Line3D` |
| `BRect.edge23` | `r: BRect -> Line2D` | `BBox.edge23` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge26` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge26` | `b: BBox -> Line3D` |
| `_.Edge30` | `Line2D` | `_.Edge30` | `Line3D` |
| `BRect.edge30` | `r: BRect -> Line2D` | `BBox.edge30` | `b: BBox -> Line3D` |
| `_.Edge32` | `Line2D` | `_.Edge32` | `Line3D` |
| `BRect.edge32` | `r: BRect -> Line2D` | `BBox.edge32` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge37` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge37` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge40` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge40` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge45` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge45` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge47` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge47` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge51` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge51` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge54` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge54` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge56` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge56` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge62` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge62` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge65` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge65` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge67` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge67` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge73` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge73` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge74` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge74` | `b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.Edge76` | `Line3D` |
| — | *corners, edges and faces of a box* | `BBox.edge76` | `b: BBox -> Line3D` |
| `_.Edges` | `Line2D array` | `_.Edges` | `Line3D array` |
| `BRect.edges` | `r: BRect -> Line2D array` | `BBox.edges` | `b: BBox -> Line3D array` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float -> Pt` | `_.EvaluateAt` | `xParameter: float * yParameter: float * zParameter: float -> Pnt` |
| `BRect.evaluateAt` | `xParameter: float -> yParameter: float -> r: BRect -> Pt` | `BBox.evaluateAt` | `xParameter: float -> yParameter: float -> zParameter: float -> b: BBox -> Pnt` |
| `_.Expand` | `dist: float -> BRect` | `_.Expand` | `dist: float -> BBox` |
| `BRect.expand` | `dist: float -> r: BRect -> BRect` | `BBox.expand` | `dist: float -> b: BBox -> BBox` |
| `_.ExpandClamped` | `dist: float -> BRect` | `_.ExpandClamped` | `dist: float -> BBox` |
| `BRect.expandClamped` | `dist: float -> r: BRect -> BRect` | `BBox.expandClamped` | `dist: float -> b: BBox -> BBox` |
| `_.ExpandClampedXY` | `xDist: float * yDist: float -> BRect` | `_.ExpandClampedXYZ` | `xDist: float * yDist: float * zDist: float -> BBox` |
| `BRect.expandClampedXY` | `xDist: float -> yDist: float -> r: BRect -> BRect` | `BBox.expandClampedXYZ` | `xDist: float -> yDist: float -> zDist: float -> b: BBox -> BBox` |
| `_.ExpandXAxis` | `startDist: float * endDist: float -> BRect` | `_.ExpandXAxis` | `startDist: float * endDist: float -> BBox` |
| `BRect.expandXAxis` | `startDist: float -> endDist: float -> r: BRect -> BRect` | `BBox.expandXAxis` | `startDist: float -> endDist: float -> b: BBox -> BBox` |
| `_.ExpandXY` | `xDist: float * yDist: float -> BRect` | `_.ExpandXYZ` | `xDist: float * yDist: float * zDist: float -> BBox` |
| `BRect.expandXY` | `xDist: float -> yDist: float -> r: BRect -> BRect` | `BBox.expandXYZ` | `xDist: float -> yDist: float -> zDist: float -> b: BBox -> BBox` |
| `_.ExpandYAxis` | `startDist: float * endDist: float -> BRect` | `_.ExpandYAxis` | `startDist: float * endDist: float -> BBox` |
| `BRect.expandYAxis` | `startDist: float -> endDist: float -> r: BRect -> BRect` | `BBox.expandYAxis` | `startDist: float -> endDist: float -> b: BBox -> BBox` |
| — | *Z axis* | `_.ExpandZAxis` | `startDist: float * endDist: float -> BBox` |
| — | *Z axis* | `BBox.expandZAxis` | `startDist: float -> endDist: float -> b: BBox -> BBox` |
| — | *corners, edges and faces of a box* | `_.Faces` | `Rect3D array` |
| — | *corners, edges and faces of a box* | `BBox.faces` | `b: BBox -> Rect3D array` |
| — | *corners, edges and faces of a box* | `_.FrontFace` | `Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.frontFace` | `b: BBox -> Rect3D` |
| `_.GetEdge` | `edgeIndex: int -> Line2D` | `_.GetEdge` | `edgeIndex: int -> Line3D` |
| `BRect.getEdge` | `edgeIndex: int -> r: BRect -> Line2D` | `BBox.getEdge` | `edgeIndex: int -> b: BBox -> Line3D` |
| — | *corners, edges and faces of a box* | `_.GetFace` | `faceIndex: int -> Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.getFace` | `faceIndex: int -> b: BBox -> Rect3D` |
| `_.GetLine` | `startPointIndex: int * endPointIndex: int -> Line2D` | `_.GetLine` | `startPointIndex: int * endPointIndex: int -> Line3D` |
| `BRect.getLine` | `startPointIndex: int -> endPointIndex: int -> r: BRect -> Line2D` | `BBox.getLine` | `startPointIndex: int -> endPointIndex: int -> b: BBox -> Line3D` |
| `_.GetPoint` | `pointIndex: int -> Pt` | `_.GetPoint` | `pointIndex: int -> Pnt` |
| `BRect.getPoint` | `pointIndex: int -> r: BRect -> Pt` | `BBox.getPoint` | `pointIndex: int -> b: BBox -> Pnt` |
| `_.HasArea` | `bool` | `_.HasVolume` | `bool` |
| `BRect.hasArea` | `r: BRect -> bool` | `BBox.hasVolume` | `b: BBox -> bool` |
| `_.Intersection` | `a: BRect -> BRect` | `_.Intersection` | `a: BBox -> BBox` |
| `BRect.intersection` | `a: BRect -> b: BRect -> BRect` | `BBox.intersection` | `a: BBox -> b: BBox -> BBox` |
| — | *plane or normal* | `_.IntersectPlane` | `pl: NPlane -> ResizeArray<Pnt>` |
| — | *plane or normal* | `BBox.intersectPlane` | `pl: NPlane -> b: BBox -> ResizeArray<Pnt>` |
| `_.IntersectRay` | `ray: Line2D -> float * float` | `_.IntersectRay` | `ray: Line3D -> float * float` |
| `BRect.intersectRay` | `ray: Line2D -> r: BRect -> float * float` | `BBox.intersectRay` | `ray: Line3D -> b: BBox -> float * float` |
| — | *corners, edges and faces of a box* | `_.IsFlat` | `bool` |
| — | *corners, edges and faces of a box* | `BBox.isFlat` | `b: BBox -> bool` |
| `_.IsLine` | `bool` | `_.IsLine` | `bool` |
| `BRect.isLine` | `r: BRect -> bool` | `BBox.isLine` | `b: BBox -> bool` |
| `_.IsOverlapping` | `a: BRect -> bool` | `_.IsOverlapping` | `a: BBox -> bool` |
| `BRect.isOverlapping` | `a: BRect -> b: BRect -> bool` | `BBox.isOverlapping` | `a: BBox -> b: BBox -> bool` |
| `_.IsOverlappingOrClose` | `a: BRect * tolerance: float -> bool` | `_.IsOverlappingOrClose` | `a: BBox * tolerance: float -> bool` |
| `BRect.isOverlappingOrClose` | `tolerance: float -> a: BRect -> b: BRect -> bool` | `BBox.isOverlappingOrClose` | `tolerance: float -> a: BBox -> b: BBox -> bool` |
| `_.IsPoint` | `bool` | `_.IsPoint` | `bool` |
| `BRect.isPoint` | `r: BRect -> bool` | `BBox.isPoint` | `b: BBox -> bool` |
| `_.IsTouching` | `other: BRect * ?tolerance: float -> bool` | `_.IsTouching` | `other: BBox * ?tolerance: float -> bool` |
| `BRect.isTouching` | `tolerance: float -> other: BRect -> this: BRect -> bool` | `BBox.isTouching` | `tolerance: float -> other: BBox -> thisBox: BBox -> bool` |
| `_.IsValid` | `bool` | `_.IsValid` | `bool` |
| `BRect.isValid` | `r: BRect -> bool` | `BBox.isValid` | `b: BBox -> bool` |
| `_.IsZero` | `bool` | `_.IsZero` | `bool` |
| `BRect.isZero` | `r: BRect -> bool` | `BBox.isZero` | `b: BBox -> bool` |
| — | *corners, edges and faces of a box* | `_.LeftFace` | `Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.leftFace` | `b: BBox -> Rect3D` |
| `_.LongestEdge` | `float` | `_.LongestEdge` | `float` |
| `BRect.longestEdge` | `r: BRect -> float` | `BBox.longestEdge` | `b: BBox -> float` |
| `_.MaxPt` | `Pt` | `_.MaxPnt` | `Pnt` |
| `BRect.maxPt` | `r: BRect -> Pt` | `BBox.maxPnt` | `b: BBox -> Pnt` |
| `_.MinPt` | `Pt` | `_.MinPnt` | `Pnt` |
| `BRect.minPt` | `r: BRect -> Pt` | `BBox.minPnt` | `b: BBox -> Pnt` |
| `_.Pt0` | `Pt` | `_.Pnt0` | `Pnt` |
| `BRect.pt0` | `r: BRect -> Pt` | `BBox.pnt0` | `b: BBox -> Pnt` |
| `_.Pt1` | `Pt` | `_.Pnt1` | `Pnt` |
| `BRect.pt1` | `r: BRect -> Pt` | `BBox.pnt1` | `b: BBox -> Pnt` |
| `_.Pt2` | `Pt` | `_.Pnt2` | `Pnt` |
| `BRect.pt2` | `r: BRect -> Pt` | `BBox.pnt2` | `b: BBox -> Pnt` |
| `_.Pt3` | `Pt` | `_.Pnt3` | `Pnt` |
| `BRect.pt3` | `r: BRect -> Pt` | `BBox.pnt3` | `b: BBox -> Pnt` |
| — | *corners, edges and faces of a box* | `_.Pnt4` | `Pnt` |
| — | *corners, edges and faces of a box* | `BBox.pnt4` | `b: BBox -> Pnt` |
| — | *corners, edges and faces of a box* | `_.Pnt5` | `Pnt` |
| — | *corners, edges and faces of a box* | `BBox.pnt5` | `b: BBox -> Pnt` |
| — | *corners, edges and faces of a box* | `_.Pnt6` | `Pnt` |
| — | *corners, edges and faces of a box* | `BBox.pnt6` | `b: BBox -> Pnt` |
| — | *corners, edges and faces of a box* | `_.Pnt7` | `Pnt` |
| — | *corners, edges and faces of a box* | `BBox.pnt7` | `b: BBox -> Pnt` |
| `_.Points` | `Pt array` | `_.Points` | `Pnt array` |
| `BRect.points` | `r: BRect -> Pt array` | `BBox.points` | `b: BBox -> Pnt array` |
| `_.PointsLooped` | `Pt array` | — | *a box has no single perimeter* |
| `BRect.pointsLooped` | `r: BRect -> Pt array` | — | *a box has no single perimeter* |
| — | *corners, edges and faces of a box* | `_.RightFace` | `Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.rightFace` | `b: BBox -> Rect3D` |
| `_.ShortestEdge` | `float` | `_.ShortestEdge` | `float` |
| `BRect.shortestEdge` | `r: BRect -> float` | `BBox.shortestEdge` | `b: BBox -> float` |
| `_.SizeX` | `float` | `_.SizeX` | `float` |
| `BRect.sizeX` | `r: BRect -> float` | `BBox.sizeX` | `b: BBox -> float` |
| `_.SizeY` | `float` | `_.SizeY` | `float` |
| `BRect.sizeY` | `r: BRect -> float` | `BBox.sizeY` | `b: BBox -> float` |
| — | *Z axis* | `_.SizeZ` | `float` |
| — | *Z axis* | `BBox.sizeZ` | `b: BBox -> float` |
| — | *corners, edges and faces of a box* | `_.TopFace` | `Rect3D` |
| — | *corners, edges and faces of a box* | `BBox.topFace` | `b: BBox -> Rect3D` |
| — | *corners, edges and faces of a box* | `_.TopPoints` | `Pnt array` |
| — | *corners, edges and faces of a box* | `BBox.topPoints` | `b: BBox -> Pnt array` |
| — | *corners, edges and faces of a box* | `_.TopPointsLooped` | `Pnt array` |
| — | *corners, edges and faces of a box* | `BBox.topPointsLooped` | `b: BBox -> Pnt array` |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| `_.TouchingSide` | `other: BRect * ?tolerance: float -> int` | `_.TouchingSide` | `other: BBox * ?tolerance: float -> int` |
| `BRect.touchingSide` | `other: BRect -> tolerance: float -> this: BRect -> int` | `BBox.touchingSide` | `tolerance: float -> other: BBox -> thisBox: BBox -> int` |
| `_.TryIntersection` | `a: BRect -> BRect voption` | `_.TryIntersection` | `a: BBox -> BBox voption` |
| `BRect.tryIntersection` | `a: BRect -> b: BRect -> BRect voption` | `BBox.tryIntersection` | `a: BBox -> b: BBox -> BBox voption` |
| `_.TryIntersectRay` | `ray: Line2D -> (float * float) voption` | `_.TryIntersectRay` | `ray: Line3D -> (float * float) voption` |
| `BRect.tryIntersectRay` | `ray: Line2D -> r: BRect -> (float * float) voption` | `BBox.tryIntersectRay` | `ray: Line3D -> b: BBox -> (float * float) voption` |
| `_.Union` | `b: BRect -> BRect` | `_.Union` | `a: BBox -> BBox` |
| `BRect.union` | `a: BRect -> b: BRect -> BRect` | `BBox.union` | `a: BBox -> b: BBox -> BBox` |
| `_.UnionPt` | `p: Pt -> BRect` | `_.UnionPnt` | `p: Pnt -> BBox` |
| `BRect.unionPt` | `p: Pt -> r: BRect -> BRect` | `BBox.unionPnt` | `p: Pnt -> b: BBox -> BBox` |
| `_.Area` | `float` | `_.Volume` | `float` |
| `BRect.area` | `r: BRect -> float` | `BBox.volume` | `b: BBox -> float` |
| **Other static members** | | | |
| `BRect.create` | `a: Pt -> b: Pt -> BRect` | `BBox.create` | `a: Pnt -> b: Pnt -> BBox` |
| `BRect.createCentered` | `sizeX: float -> sizeY: float -> center: Pt -> BRect` | `BBox.createCentered` | `sizeX: float -> sizeY: float -> sizeZ: float -> center: Pnt -> BBox` |
| — | *conversion from an oriented 3D box* | `BBox.createFromBox` | `b: Box -> BBox` |
| — | *conversion between 2D and 3D* | `BBox.createFromBRect` | `minZ: float -> maxZ: float -> r: BRect -> BBox` |
| `BRect.createFromIList` | `ps: IList<Pt> -> BRect` | `BBox.createFromIList` | `ps: IList<Pnt> -> BBox` |
| `BRect.createFromLine` | `l: Line2D -> BRect` | `BBox.createFromLine` | `l: Line3D -> BBox` |
| `BRect.createFromRect3D` | `r: Rect3D -> BRect` | — | *conversion between 2D and 3D* |
| `BRect.createFromRect2D` | `r: Rect2D -> BRect` | `BBox.createFromRect3D` | `r: Rect3D -> BBox` |
| `BRect.createFromSeq` | `ps: Pt seq -> BRect` | `BBox.createFromSeq` | `ps: Pnt seq -> BBox` |
| `BRect.createUnchecked` | `minX: float * minY: float * maxX: float * maxY: float -> BRect` | `BBox.createUnchecked` | `minX: float * minY: float * minZ: float * maxX: float * maxY: float * maxZ: float -> BBox` |
| `BRect.createXY` | `ptAx: float * ptAy: float * ptBx: float * ptBy: float -> BRect` | `BBox.createXYZ` | `ax: float * ay: float * az: float * bx: float * by: float * bz: float -> BBox` |
| `BRect.equalsExact` | `a: BRect -> b: BRect -> bool` | `BBox.equalsExact` | `a: BBox -> b: BBox -> bool` |
| `BRect.equalsWithin` | `tol: float -> a: BRect -> b: BRect -> bool` | `BBox.equalsWithin` | `tol: float -> a: BBox -> b: BBox -> bool` |
| `BRect.expandRelative` | `factor: float -> r: BRect -> BRect` | `BBox.expandRelative` | `factor: float -> b: BBox -> BBox` |
| `BRect.expandRelativeXY` | `factorX: float -> factorY: float -> r: BRect -> BRect` | `BBox.expandRelativeXYZ` | `factorX: float -> factorY: float -> factorZ: float -> b: BBox -> BBox` |
| `BRect.move` | `v: Vc -> r: BRect -> BRect` | `BBox.move` | `v: Vec -> b: BBox -> BBox` |
| `BRect.moveX` | `translation: float -> r: BRect -> BRect` | `BBox.moveX` | `translation: float -> b: BBox -> BBox` |
| `BRect.moveY` | `translation: float -> r: BRect -> BRect` | `BBox.moveY` | `translation: float -> b: BBox -> BBox` |
| — | *Z axis* | `BBox.moveZ` | `translation: float -> b: BBox -> BBox` |
| `BRect.notEqualsWithin` | `tol: float -> a: BRect -> b: BRect -> bool` | `BBox.notEqualsWithin` | `tol: float -> a: BBox -> b: BBox -> bool` |
| `BRect.scale` | `factor: float -> r: BRect -> BRect` | `BBox.scale` | `factor: float -> b: BBox -> BBox` |

## Tria2D / Tria3D

| Tria2D | Signature | Tria3D | Signature |
|:--|:--|:--|:--|
| `Tria2D.area` | `a: Pt -> b: Pt -> c: Pt -> float` | `Tria3D.area` | `a: Pnt -> b: Pnt -> c: Pnt -> float` |
| `Tria2D.areaDouble` | `a: Pt -> b: Pt -> c: Pt -> float` | `Tria3D.areaDouble` | `a: Pnt -> b: Pnt -> c: Pnt -> float` |
| `Tria2D.areaSigned` | `a: Pt -> b: Pt -> c: Pt -> float` | — | *orientation in the plane* |
| `Tria2D.det` | `a: Pt * b: Pt * c: Pt -> float` | — | *scalar cross product* |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.intersectLine` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> Pnt` |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.intersectRay` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> float` |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.intersectRayXYZ` | `lnFromX: float * lnFromY: float * lnFromZ: float * lnToX: float * lnToY: float * lnToZ: float * ptAx: float * ptAy: float * ptAz: float * ptBx: float * ptBy: float * ptBz: float * ptCx: float * ptCy: float * ptCz: float -> float` |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.intersectTriaVectorsWithRay` | `lnFromX: float * lnFromY: float * lnFromZ: float * dirX: float * dirY: float * dirZ: float * ptAx: float * ptAy: float * ptAz: float * e1x: float * e1y: float * e1z: float * e2x: float * e2y: float * e2z: float -> float` |
| `Tria2D.isLinear` | `a: Pt -> b: Pt -> c: Pt -> bool` | `Tria3D.isLinear` | `a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria2D.isLinearFast` | `a: Pt -> b: Pt -> c: Pt -> bool` | `Tria3D.isLinearFast` | `a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria2D.isLinearFastWithin` | `maxAreaParallelogram: float -> a: Pt -> b: Pt -> c: Pt -> bool` | `Tria3D.isLinearFastWithin` | `maxAreaParallelogram: float -> a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria2D.isLinearWithin` | `distanceTolerance: float -> a: Pt -> b: Pt -> c: Pt -> bool` | `Tria3D.isLinearWithin` | `distanceTolerance: float -> a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria2D.offset` | `dist: float -> a: Pt -> b: Pt -> c: Pt -> Pt * Pt * Pt` | `Tria3D.offset` | `dist: float -> a: Pnt -> b: Pnt -> c: Pnt -> Pnt * Pnt * Pnt` |
| `Tria2D.offsetPt` | `dist: float -> prev: Pt -> next: Pt -> ptToOffset: Pt -> Pt` | `Tria3D.offsetPnt` | `dist: float -> prev: Pnt -> next: Pnt -> pntToOffset: Pnt -> Pnt` |
| `Tria2D.offsetPtVariable` | `distPrev: float -> distNext: float -> prev: Pt -> next: Pt -> ptToOffset: Pt -> Pt` | `Tria3D.offsetPntVariable` | `distPrev: float -> distNext: float -> prev: Pnt -> next: Pnt -> pntToOffset: Pnt -> Pnt` |
| `Tria2D.offsetPtVariableByNormals` | `prevDist: float -> nextDist: float -> prevN: UnitVc -> nextN: UnitVc -> ptToOffset: Pt -> Pt` | — | *two normals determine the offset in a fixed 2D plane* |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.tryIntersectLine` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> Pnt voption` |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.tryIntersectRay` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> float voption` |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.tryIntersectRayXYZ` | `lnFromX: float * lnFromY: float * lnFromZ: float * lnToX: float * lnToY: float * lnToZ: float * ptAx: float * ptAy: float * ptAz: float * ptBx: float * ptBy: float * ptBz: float * ptCx: float * ptCy: float * ptCz: float -> float voption` |
| — | *single-point line-triangle intersection in 3D* | `Tria3D.tryIntersectTriaVectorsWithRay` | `lnFromX: float * lnFromY: float * lnFromZ: float * dirX: float * dirY: float * dirZ: float * ptAx: float * ptAy: float * ptAz: float * e1x: float * e1y: float * e1z: float * e2x: float * e2y: float * e2z: float -> float voption` |
| `Tria2D.tryOffsetPtVariable` | `distPrev: float -> distNext: float -> prev: Pt -> next: Pt -> ptToOffset: Pt -> Pt voption` | `Tria3D.tryOffsetPntVariable` | `distPrev: float -> distNext: float -> prev: Pnt -> next: Pnt -> pntToOffset: Pnt -> Pnt voption` |
| `Tria2D.tryOffsetPtVariableByNormals` | `prevDist: float -> nextDist: float -> prevN: UnitVc -> nextN: UnitVc -> ptToOffset: Pt -> Pt voption` | — | *two normals determine the offset in a fixed 2D plane* |

## Points2D / Points3D

| Points2D | Signature | Points3D | Signature |
|:--|:--|:--|:--|
| `Points2D.center` | `pts: IList<Pt> -> Pt` | `Points3D.center` | `pts: IList<Pnt> -> Pnt` |
| `Points2D.closestPoint` | `pt: Pt -> pts: IList<Pt> -> Pt` | `Points3D.closestPoint` | `pnt: Pnt -> pts: IList<Pnt> -> Pnt` |
| `Points2D.closestPointIndex` | `pt: Pt -> pts: IList<Pt> -> int` | `Points3D.closestPointIndex` | `pnt: Pnt -> pts: IList<Pnt> -> int` |
| `Points2D.closestPointsIndices` | `xs: IList<Pt> -> ys: IList<Pt> -> int * int` | `Points3D.closestPointsIndices` | `xs: IList<Pnt> -> ys: IList<Pnt> -> int * int` |
| `Points2D.getSignedArea` | `ps: IList<Pt> -> float` | — | *orientation in the plane* |
| `Points2D.minDistanceBetweenPointSets` | `xs: IList<Pt> -> ys: IList<Pt> -> float` | `Points3D.minDistanceBetweenPointSets` | `xs: IList<Pnt> -> ys: IList<Pnt> -> float` |
| `Points2D.mostDistantPoint` | `checkAgainst: IList<Pt> -> findPointFrom: IList<Pt> -> Pt` | `Points3D.mostDistantPoint` | `checkAgainst: IList<Pnt> -> findPointFrom: IList<Pnt> -> Pnt` |
| `Points2D.mostDistantPointIndices` | `checkAgainst: IList<Pt> -> findPointFrom: IList<Pt> -> int * int` | `Points3D.mostDistantPointIndices` | `checkAgainst: IList<Pnt> -> findPointFrom: IList<Pnt> -> int * int` |
| — | *plane or normal* | `Points3D.normalOfPoints` | `pts: IList<Pnt> -> Vec` |

## module Offset2D / module Offset3D

| Offset2D | Signature | Offset3D | Signature |
|:--|:--|:--|:--|
| — | *algorithm-specific 3D normal and direction representation* | `Offset3D.getOffsetDirections` | `xyzs: ResizeArray<float> * uvs: ResizeArray<float> * refNormal: UnitVec * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<OffsetDirection>` |
| `Offset2D.makeUnitTangents` | `xys: ResizeArray<float> -> ResizeArray<float>` | `Offset3D.getSegmentUnitVectors` | `xyzs: ResizeArray<float> -> ResizeArray<float>` |
| `Offset2D.makeOffsetDirections` | `xys: ResizeArray<float> -> ResizeArray<float>` | — | *algorithm-specific flat 2D direction buffer* |
| `Offset2D.offset` | `dist: float -> xys: ResizeArray<float> -> ResizeArray<float>` | `Offset3D.offset` | `distanceInPlane: float -> distancePerpendicular: float -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| — | *plane or normal* | `Offset3D.offsetByNormal` | `refNormal: UnitVec -> distanceInPlane: float -> distancePerpendicular: float -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| — | *plane or normal* | `Offset3D.offsetByNormalCustom` | `xyzs: ResizeArray<float> * distanceInPlane: float * distancePerpendicular: float * refNormal: UnitVec * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetCustom` | `xys: ResizeArray<float> * distance: float * uTurnBehavior: UTurn * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` | `Offset3D.offsetCustom` | `xyzs: ResizeArray<float> * distanceInPlane: float * distancePerpendicular: float * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetVariable` | `dists: IList<float> -> xys: ResizeArray<float> -> ResizeArray<float>` | `Offset3D.offsetVariable` | `distancesInPlane: IList<float> -> distancesPerpendicular: IList<float> -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| — | *plane or normal* | `Offset3D.offsetVariableByNormal` | `refNormal: UnitVec -> distancesInPlane: IList<float> -> distancesPerpendicular: IList<float> -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| — | *plane or normal* | `Offset3D.offsetVariableByNormalCustom` | `xyzs: ResizeArray<float> * distancesInPlane: IList<float> * distancesPerpendicular: IList<float> * refNormal: UnitVec * varDistParallelBehavior: VarDistParallel * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetVariableCustom` | `xys: ResizeArray<float> * distances: IList<float> * varDistParallelBehavior: VarDistParallel * uTurnBehavior: UTurn * useVarDistParallelBehaviorBelow: float<cosine> * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` | `Offset3D.offsetVariableCustom` | `xyzs: ResizeArray<float> * distancesInPlane: IList<float> * distancesPerpendicular: IList<float> * varDistParallelBehavior: VarDistParallel * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetVariableWithDirections` | `xys: ResizeArray<float> * nDirs: ResizeArray<float> * dists: IList<float> * varDistParallelBehavior: VarDistParallel * uTurnBehavior: UTurn * useVarDistParallelBehaviorBelow: float<cosine> * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` | `Offset3D.offsetVariableWithDirections` | `xyzs: ResizeArray<float> * uvs: ResizeArray<float> * dirs: ResizeArray<OffsetDirection> * distancesInPlane: IList<float> * distancesPerpendicular: IList<float> * varDistParallelBehavior: VarDistParallel * considerCollinearBelow: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetWithDirections` | `xys: ResizeArray<float> * dirs: ResizeArray<float> * dist: float * uTurnBehavior: UTurn * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` | `Offset3D.offsetWithDirections` | `xyzs: ResizeArray<float> * dirs: ResizeArray<OffsetDirection> * distanceInPlane: float * distancePerpendicular: float -> ResizeArray<float>` |
| `Offset2D.removeUTurns` | `xys: ResizeArray<float> * ns: ResizeArray<float> * minCos: float<cosine> -> ResizeArray<float>` | `Offset3D.removeUTurns` | `xyzs: ResizeArray<float> * uvs: ResizeArray<float> * minCos: float<cosine> -> ResizeArray<float>` |
| `Offset2D.setOffCorner` | `res: ResizeArray<float> * x: float * y: float * dist: float * nPrevX: float * nPrevY: float * nNextX: float * nNextY: float * cosine: float -> unit` | `Offset3D.setOffCorner` | `res: ResizeArray<float> * x: float * y: float * z: float * distanceInPlane: float * distancePerpendicular: float * previousInPlane: UnitVec * nextInPlane: UnitVec * perpendicular: UnitVec * cosine: float -> unit` |

## Offset2D.UTurn

| UTurn | Signature |
|:--|:--|
| `Fail` | `UTurn = 1` |
| `Chamfer` | `UTurn = 2` |
| `UseThreshold` | `UTurn = 3` |

## Offset2D.VarDistParallel / Offset3D.VarDistParallel

| VarDistParallel | Signature | VarDistParallel | Signature |
|:--|:--|:--|:--|
| `Fail` | `VarDistParallel = 1` | `Fail` | `VarDistParallel = 1` |
| `Skip` | `VarDistParallel = 2` | `Skip` | `VarDistParallel = 2` |
| `Proportional` | `VarDistParallel = 3` | `Proportional` | `VarDistParallel = 3` |
| `Project` | `VarDistParallel = 4` | `Project` | `VarDistParallel = 4` |
| `StepWithTwoPoints` | `VarDistParallel = 5` | — | *excluded in 3D: a collinear 3D point has no consistent plane for the step* |

## Offset3D.OffsetDirection

| OffsetDirection | Signature |
|:--|:--|
| `_.PreviousInPlane` | `UnitVec` |
| `_.NextInPlane` | `UnitVec` |
| `_.Perpendicular` | `UnitVec` |

## Polyline2D / Polyline3D

| Polyline2D | Signature | Polyline3D | Signature |
|:--|:--|:--|:--|
| `new` | `capacity: int -> Polyline2D` | `new` | `capacity: int -> Polyline3D` |
| `_.AddPoint` | `pt: Pt -> unit` | `_.AddPoint` | `pnt: Pnt -> unit` |
| `Polyline2D.addPoint` | `pt: Pt -> p: Polyline2D -> unit` | `Polyline3D.addPoint` | `pnt: Pnt -> p: Polyline3D -> unit` |
| `_.AddXY` | `x: float * y: float -> unit` | `_.AddXYZ` | `x: float * y: float * z: float -> unit` |
| `Polyline2D.addXY` | `x: float -> y: float -> p: Polyline2D -> unit` | `Polyline3D.addXYZ` | `x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.Area` | `float` | `_.AreaIn2D` | `float` |
| `Polyline2D.area` | `p: Polyline2D -> float` | `Polyline3D.areaIn2D` | `pl: Polyline3D -> float` |
| `_.AsFSharpCode` | `string` | `_.AsFSharpCode` | `string` |
| `Polyline2D.asFSharpCode` | `p: Polyline2D -> string` | `Polyline3D.asFSharpCode` | `pl: Polyline3D -> string` |
| `_.AsPoints` | `ResizeArray<Pt>` | `_.AsPoints` | `ResizeArray<Pnt>` |
| `Polyline2D.asPoints` | `p: Polyline2D -> ResizeArray<Pt>` | `Polyline3D.asPoints` | `p: Polyline3D -> ResizeArray<Pnt>` |
| `_.AsString` | `string` | `_.AsString` | `string` |
| `Polyline2D.asString` | `p: Polyline2D -> string` | `Polyline3D.asString` | `pl: Polyline3D -> string` |
| — | *plane or normal* | `_.AverageNormal` | `Vec` |
| — | *plane or normal* | `Polyline3D.averageNormal` | `pl: Polyline3D -> Vec` |
| — | *plane or normal* | `_.AveragePlane` | `?tolerance: float -> NPlane` |
| — | *plane or normal* | `Polyline3D.averagePlane` | `tolerance: float -> pl: Polyline3D -> NPlane` |
| `_.BoundingRectangle` | `BRect` | `_.BoundingBox` | `BBox` |
| `Polyline2D.boundingRectangle` | `p: Polyline2D -> BRect` | `Polyline3D.boundingBox` | `pl: Polyline3D -> BBox` |
| `_.Center` | `Pt` | `_.Center` | `Pnt` |
| `Polyline2D.center` | `p: Polyline2D -> Pt` | `Polyline3D.center` | `pl: Polyline3D -> Pnt` |
| `_.Clone` | `unit -> Polyline2D` | `_.Clone` | `unit -> Polyline3D` |
| `Polyline2D.clone` | `p: Polyline2D -> Polyline2D` | `Polyline3D.clone` | `pl: Polyline3D -> Polyline3D` |
| `_.Close` | `?toleranceForAddingPoint: float -> unit` | `_.Close` | `?toleranceForAddingPoint: float -> unit` |
| `Polyline2D.close` | `toleranceForAddingPoint: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.close` | `toleranceForAddingPoint: float -> pl: Polyline3D -> Polyline3D` |
| `_.ClosestParameter` | `p: Pt -> float` | `_.ClosestParameter` | `p: Pnt -> float` |
| `Polyline2D.closestParameter` | `pt: Pt -> pl: Polyline2D -> float` | `Polyline3D.closestParameter` | `pnt: Pnt -> pl: Polyline3D -> float` |
| `_.ClosestParameterXY` | `x: float * y: float -> float` | `_.ClosestParameterXYZ` | `x: float * y: float * z: float -> float` |
| `Polyline2D.closestParameterXY` | `x: float -> y: float -> pl: Polyline2D -> float` | `Polyline3D.closestParameterXYZ` | `x: float -> y: float -> z: float -> pl: Polyline3D -> float` |
| `_.ClosestPoint` | `p: Pt -> Pt` | `_.ClosestPoint` | `p: Pnt -> Pnt` |
| `Polyline2D.closestPoint` | `pt: Pt -> pl: Polyline2D -> Pt` | `Polyline3D.closestPoint` | `pnt: Pnt -> pl: Polyline3D -> Pnt` |
| `_.ClosestPointIndex` | `p: Pt -> int` | `_.ClosestPointIndex` | `p: Pnt -> int` |
| `Polyline2D.closestPointIndex` | `pt: Pt -> pl: Polyline2D -> int` | `Polyline3D.closestPointIndex` | `pnt: Pnt -> pl: Polyline3D -> int` |
| `_.ContainsPt` | `pt: Pt -> bool` | — | *inside of a planar area* |
| `Polyline2D.containsPt` | `pt: Pt -> pl: Polyline2D -> bool` | — | *inside of a planar area* |
| `_.ContainsXY` | `x: float * y: float -> bool` | — | *inside of a planar area* |
| `Polyline2D.containsXY` | `x: float -> y: float -> pl: Polyline2D -> bool` | — | *inside of a planar area* |
| `_.DistanceToPt` | `p: Pt -> float` | `_.DistanceToPnt` | `p: Pnt -> float` |
| `Polyline2D.distanceToPt` | `pt: Pt -> pl: Polyline2D -> float` | `Polyline3D.distanceToPnt` | `pnt: Pnt -> pl: Polyline3D -> float` |
| `_.DistanceToPtSigned` | `pt: Pt -> float` | — | *orientation in the plane* |
| `Polyline2D.distanceToPtSigned` | `pt: Pt -> pl: Polyline2D -> float` | — | *orientation in the plane* |
| `_.DistanceToXY` | `x: float * y: float -> float` | `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `Polyline2D.distanceToXY` | `x: float -> y: float -> pl: Polyline2D -> float` | `Polyline3D.distanceToXYZ` | `x: float -> y: float -> z: float -> pl: Polyline3D -> float` |
| `_.DistanceToXYSigned` | `x: float * y: float -> float` | — | *orientation in the plane* |
| `Polyline2D.distanceToXYSigned` | `x: float -> y: float -> pl: Polyline2D -> float` | — | *orientation in the plane* |
| `_.Duplicate` | `unit -> Polyline2D` | `_.Duplicate` | `unit -> Polyline3D` |
| `Polyline2D.duplicate` | `p: Polyline2D -> Polyline2D` | `Polyline3D.duplicate` | `pl: Polyline3D -> Polyline3D` |
| `_.End` | `Pt with get, set` | `_.End` | `Pnt with get, set` |
| `_.EnsureClockwise` | `unit -> unit` | `_.EnsureClockwiseIn2D` | `unit -> unit` |
| `Polyline2D.ensureClockwise` | `pl: Polyline2D -> Polyline2D` | `Polyline3D.ensureClockwiseIn2D` | `pl: Polyline3D -> Polyline3D` |
| `_.EnsureCounterClockwise` | `unit -> unit` | `_.EnsureCounterClockwiseIn2D` | `unit -> unit` |
| `Polyline2D.ensureCounterClockwise` | `pl: Polyline2D -> Polyline2D` | `Polyline3D.ensureCounterClockwiseIn2D` | `pl: Polyline3D -> Polyline3D` |
| `_.EvaluateAt` | `t: float -> Pt` | `_.EvaluateAt` | `t: float -> Pnt` |
| `Polyline2D.evaluateAt` | `t: float -> pl: Polyline2D -> Pt` | `Polyline3D.evaluateAt` | `t: float -> pl: Polyline3D -> Pnt` |
| `_.FindLabelPoint` | `precision: float -> Pt * float` | — | *inside of a planar area* |
| `Polyline2D.findLabelPoint` | `precision: float -> pl: Polyline2D -> Pt * float` | — | *inside of a planar area* |
| `_.FirstPoint` | `Pt with get, set` | `_.FirstPoint` | `Pnt with get, set` |
| `Polyline2D.firstPoint` | `p: Polyline2D -> Pt` | `Polyline3D.firstPoint` | `pl: Polyline3D -> Pnt` |
| `_.FirstSegment` | `Line2D` | `_.FirstSegment` | `Line3D` |
| `Polyline2D.firstSegment` | `p: Polyline2D -> Line2D` | `Polyline3D.firstSegment` | `pl: Polyline3D -> Line3D` |
| `_.GetPoint` | `pointIndex: int -> Pt` | `_.GetPoint` | `pointIndex: int -> Pnt` |
| `Polyline2D.getPoint` | `pointIndex: int -> p: Polyline2D -> Pt` | `Polyline3D.getPoint` | `pointIndex: int -> p: Polyline3D -> Pnt` |
| `_.GetSegment` | `i: int -> Line2D` | `_.GetSegment` | `i: int -> Line3D` |
| `Polyline2D.getSegment` | `i: int -> p: Polyline2D -> Line2D` | `Polyline3D.getSegment` | `i: int -> pl: Polyline3D -> Line3D` |
| `_.GetX` | `pointIndex: int -> float` | `_.GetX` | `pointIndex: int -> float` |
| `Polyline2D.getX` | `pointIndex: int -> p: Polyline2D -> float` | `Polyline3D.getX` | `pointIndex: int -> p: Polyline3D -> float` |
| `_.GetY` | `pointIndex: int -> float` | `_.GetY` | `pointIndex: int -> float` |
| `Polyline2D.getY` | `pointIndex: int -> p: Polyline2D -> float` | `Polyline3D.getY` | `pointIndex: int -> p: Polyline3D -> float` |
| — | *Z axis* | `_.GetZ` | `pointIndex: int -> float` |
| — | *Z axis* | `Polyline3D.getZ` | `pointIndex: int -> p: Polyline3D -> float` |
| `_.IsAlmostClosed` | `tolerance: float -> bool` | `_.IsAlmostClosed` | `tolerance: float -> bool` |
| `Polyline2D.isAlmostClosed` | `tolerance: float -> p: Polyline2D -> bool` | `Polyline3D.isAlmostClosed` | `tolerance: float -> pl: Polyline3D -> bool` |
| `_.IsClockwise` | `bool` | `_.IsClockwiseIn2D` | `bool` |
| `Polyline2D.isClockwise` | `p: Polyline2D -> bool` | `Polyline3D.isClockwiseIn2D` | `pl: Polyline3D -> bool` |
| `_.IsClosed` | `bool` | `_.IsClosed` | `bool` |
| `Polyline2D.isClosed` | `p: Polyline2D -> bool` | `Polyline3D.isClosed` | `pl: Polyline3D -> bool` |
| `_.IsCounterClockwise` | `bool` | `_.IsCounterClockwiseIn2D` | `bool` |
| `Polyline2D.isCounterClockwise` | `p: Polyline2D -> bool` | `Polyline3D.isCounterClockwiseIn2D` | `pl: Polyline3D -> bool` |
| — | *plane or normal* | `_.IsPlanar` | `?tolerance: float -> bool` |
| — | *plane or normal* | `Polyline3D.isPlanar` | `tolerance: float -> pl: Polyline3D -> bool` |
| `_.LastPoint` | `Pt with get, set` | `_.LastPoint` | `Pnt with get, set` |
| `Polyline2D.lastPoint` | `p: Polyline2D -> Pt` | `Polyline3D.lastPoint` | `pl: Polyline3D -> Pnt` |
| `_.LastSegment` | `Line2D` | `_.LastSegment` | `Line3D` |
| `Polyline2D.lastSegment` | `p: Polyline2D -> Line2D` | `Polyline3D.lastSegment` | `pl: Polyline3D -> Line3D` |
| `_.Length` | `float` | `_.Length` | `float` |
| `Polyline2D.length` | `p: Polyline2D -> float` | `Polyline3D.length` | `p: Polyline3D -> float` |
| `_.Move` | `v: Vc -> unit` | `_.Move` | `v: Vec -> unit` |
| `Polyline2D.move` | `v: Vc -> pl: Polyline2D -> Polyline2D` | `Polyline3D.move` | `v: Vec -> pl: Polyline3D -> Polyline3D` |
| `_.MovePoint` | `pointIndex: int * v: Vc -> unit` | `_.MovePoint` | `pointIndex: int * v: Vec -> unit` |
| `Polyline2D.movePoint` | `pointIndex: int -> v: Vc -> p: Polyline2D -> unit` | `Polyline3D.movePoint` | `pointIndex: int -> v: Vec -> p: Polyline3D -> unit` |
| `_.MovePointPreservingClosure` | `pointIndex: int * v: Vc -> unit` | `_.MovePointPreservingClosure` | `pointIndex: int * v: Vec -> unit` |
| `Polyline2D.movePointPreservingClosure` | `pointIndex: int -> v: Vc -> p: Polyline2D -> unit` | `Polyline3D.movePointPreservingClosure` | `pointIndex: int -> v: Vec -> p: Polyline3D -> unit` |
| `_.MoveX` | `distance: float -> unit` | `_.MoveX` | `distance: float -> unit` |
| `Polyline2D.moveX` | `distance: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.moveX` | `distance: float -> pl: Polyline3D -> Polyline3D` |
| `_.MoveXY` | `pointIndex: int * x: float * y: float -> unit` | `_.MoveXYZ` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline2D.moveXY` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` | `Polyline3D.moveXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.MoveXYPreservingClosure` | `pointIndex: int * x: float * y: float -> unit` | `_.MoveXYZPreservingClosure` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline2D.moveXYPreservingClosure` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` | `Polyline3D.moveXYZPreservingClosure` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.MoveY` | `distance: float -> unit` | `_.MoveY` | `distance: float -> unit` |
| `Polyline2D.moveY` | `distance: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.moveY` | `distance: float -> pl: Polyline3D -> Polyline3D` |
| — | *Z axis* | `_.MoveZ` | `distance: float -> unit` |
| — | *Z axis* | `Polyline3D.moveZ` | `distance: float -> pl: Polyline3D -> Polyline3D` |
| `_.PointCount` | `int` | `_.PointCount` | `int` |
| `Polyline2D.pointCount` | `p: Polyline2D -> int` | `Polyline3D.pointCount` | `p: Polyline3D -> int` |
| `_.RemoveDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> unit` | `_.RemoveDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> unit` |
| `Polyline2D.removeDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.removeDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> pl: Polyline3D -> Polyline3D` |
| `_.RemoveDuplicatePoints` | `distanceTolerance: float -> unit` | `_.RemoveDuplicatePoints` | `distanceTolerance: float -> unit` |
| `Polyline2D.removeDuplicatePoints` | `distanceTolerance: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.removeDuplicatePoints` | `distanceTolerance: float -> pl: Polyline3D -> Polyline3D` |
| `_.RemoveDuplicatePointsAndReport` | `distanceTolerance: float -> ResizeArray<Pt>` | `_.RemoveDuplicatePointsAndReport` | `distanceTolerance: float -> ResizeArray<Pnt>` |
| `Polyline2D.removeDuplicatePointsAndReport` | `distanceTolerance: float -> pl: Polyline2D -> Polyline2D * ResizeArray<Pt>` | `Polyline3D.removeDuplicatePointsAndReport` | `distanceTolerance: float -> pl: Polyline3D -> Polyline3D * ResizeArray<Pnt>` |
| `_.RemoveDuplicatePointsFaithfully` | `distanceTolerance: float -> unit` | `_.RemoveDuplicatePointsFaithfully` | `distanceTolerance: float -> unit` |
| `Polyline2D.removeDuplicatePointsFaithfully` | `distanceTolerance: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.removeDuplicatePointsFaithfully` | `distanceTolerance: float -> pl: Polyline3D -> Polyline3D` |
| `_.RemoveUTurns` | `minCos: float<cosine> -> unit` | `_.RemoveUTurns` | `minCos: float<cosine> -> unit` |
| `Polyline2D.removeUTurns` | `minCos: float<cosine> -> polyLine: Polyline2D -> Polyline2D` | `Polyline3D.removeUTurns` | `minCos: float<cosine> -> polyLine: Polyline3D -> Polyline3D` |
| `_.RemoveUTurnsDeeply` | `minCos: float<cosine> -> unit` | `_.RemoveUTurnsDeeply` | `minCos: float<cosine> -> unit` |
| `Polyline2D.removeUTurnsDeeply` | `minCos: float<cosine> -> polyLine: Polyline2D -> Polyline2D` | `Polyline3D.removeUTurnsDeeply` | `minCos: float<cosine> -> polyLine: Polyline3D -> Polyline3D` |
| `_.Reverse` | `unit -> unit` | `_.Reverse` | `unit -> unit` |
| `Polyline2D.reverse` | `p: Polyline2D -> Polyline2D` | `Polyline3D.reverse` | `p: Polyline3D -> Polyline3D` |
| `_.Rotate` | `r: Rotation2D -> unit` | `_.Rotate` | `q: Quaternion -> unit` |
| `Polyline2D.rotate` | `r: Rotation2D -> pl: Polyline2D -> Polyline2D` | `Polyline3D.rotate` | `q: Quaternion -> pl: Polyline3D -> Polyline3D` |
| `_.RotateAround` | `cen: Pt -> r: Rotation2D -> unit` | `_.RotateAround` | `cen: Pnt -> q: Quaternion -> unit` |
| `Polyline2D.rotateAround` | `cen: Pt -> r: Rotation2D -> pl: Polyline2D -> Polyline2D` | `Polyline3D.rotateAround` | `cen: Pnt -> q: Quaternion -> pl: Polyline3D -> Polyline3D` |
| `_.RotateDegrees` | `angDegree: float -> unit` | — | *a 3D rotation also needs an axis* |
| `Polyline2D.rotateDegrees` | `angDegree: float -> pl: Polyline2D -> Polyline2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> unit` | — | *a 3D rotation also needs an axis* |
| `Polyline2D.rotateDegreesAround` | `cen: Pt -> angDegree: float -> pl: Polyline2D -> Polyline2D` | — | *a 3D rotation also needs an axis* |
| — | *rotation about a world axis* | `_.RotateOnZ` | `r: Rotation2D -> unit` |
| — | *rotation about a world axis* | `Polyline3D.rotateOnZ` | `r: Rotation2D -> pl: Polyline3D -> Polyline3D` |
| — | *rotation about a world axis* | `_.RotateOnZAround` | `cen: Pnt -> r: Rotation2D -> unit` |
| — | *rotation about a world axis* | `Polyline3D.rotateOnZAround` | `cen: Pnt -> r: Rotation2D -> pl: Polyline3D -> Polyline3D` |
| `_.RotateRadians` | `angRadians: float -> unit` | — | *a 3D rotation also needs an axis* |
| `Polyline2D.rotateRadians` | `angRadians: float -> pl: Polyline2D -> Polyline2D` | — | *a 3D rotation also needs an axis* |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> unit` | — | *a 3D rotation also needs an axis* |
| `Polyline2D.rotateRadiansAround` | `cen: Pt -> angRadians: float -> pl: Polyline2D -> Polyline2D` | — | *a 3D rotation also needs an axis* |
| `_.Scale` | `factor: float -> unit` | `_.Scale` | `factor: float -> unit` |
| `Polyline2D.scale` | `factor: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.scale` | `factor: float -> pl: Polyline3D -> Polyline3D` |
| `_.ScaleOn` | `cen: Pt -> factor: float -> unit` | `_.ScaleOn` | `cen: Pnt -> factor: float -> unit` |
| `Polyline2D.scaleOn` | `cen: Pt -> factor: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.scaleOn` | `cen: Pnt -> factor: float -> pl: Polyline3D -> Polyline3D` |
| `_.SecondLastPoint` | `Pt with get, set` | `_.SecondLastPoint` | `Pnt with get, set` |
| `Polyline2D.secondLastPoint` | `p: Polyline2D -> Pt` | `Polyline3D.secondLastPoint` | `pl: Polyline3D -> Pnt` |
| `_.SecondPoint` | `Pt with get, set` | `_.SecondPoint` | `Pnt with get, set` |
| `Polyline2D.secondPoint` | `p: Polyline2D -> Pt` | `Polyline3D.secondPoint` | `pl: Polyline3D -> Pnt` |
| `_.SegmentCount` | `int` | `_.SegmentCount` | `int` |
| `Polyline2D.segmentCount` | `p: Polyline2D -> int` | `Polyline3D.segmentCount` | `p: Polyline3D -> int` |
| `_.Segments` | `ResizeArray<Line2D>` | `_.Segments` | `ResizeArray<Line3D>` |
| `Polyline2D.segments` | `p: Polyline2D -> ResizeArray<Line2D>` | `Polyline3D.segments` | `pl: Polyline3D -> ResizeArray<Line3D>` |
| `_.SegmentVectors` | `ResizeArray<Vc>` | `_.SegmentVectors` | `ResizeArray<Vec>` |
| `Polyline2D.segmentVectors` | `p: Polyline2D -> ResizeArray<Vc>` | `Polyline3D.segmentVectors` | `pl: Polyline3D -> ResizeArray<Vec>` |
| `_.SegmentVectorsXY` | `ResizeArray<float>` | `_.SegmentVectorsXYZ` | `ResizeArray<float>` |
| `Polyline2D.segmentVectorsXY` | `p: Polyline2D -> ResizeArray<float>` | `Polyline3D.segmentVectorsXYZ` | `p: Polyline3D -> ResizeArray<float>` |
| `_.SetPoint` | `pointIndex: int * pt: Pt -> unit` | `_.SetPoint` | `pointIndex: int * pnt: Pnt -> unit` |
| `Polyline2D.setPoint` | `pointIndex: int -> pt: Pt -> p: Polyline2D -> unit` | `Polyline3D.setPoint` | `pointIndex: int -> pnt: Pnt -> p: Polyline3D -> unit` |
| `_.SetPointPreservingClosure` | `pointIndex: int * pt: Pt -> unit` | `_.SetPointPreservingClosure` | `pointIndex: int * pnt: Pnt -> unit` |
| `Polyline2D.setPointPreservingClosure` | `pointIndex: int -> pt: Pt -> p: Polyline2D -> unit` | `Polyline3D.setPointPreservingClosure` | `pointIndex: int -> pnt: Pnt -> p: Polyline3D -> unit` |
| `_.SetXY` | `pointIndex: int * x: float * y: float -> unit` | `_.SetXYZ` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline2D.setXY` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` | `Polyline3D.setXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.SetXYPreservingClosure` | `pointIndex: int * x: float * y: float -> unit` | `_.SetXYZPreservingClosure` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline2D.setXYPreservingClosure` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` | `Polyline3D.setXYZPreservingClosure` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.SignedArea` | `float` | `_.SignedAreaIn2D` | `float` |
| `Polyline2D.signedArea` | `p: Polyline2D -> float` | `Polyline3D.signedAreaIn2D` | `pl: Polyline3D -> float` |
| `_.Start` | `Pt with get, set` | `_.Start` | `Pnt with get, set` |
| `Polyline2D.start` | `p: Polyline2D -> Pt` | `Polyline3D.start` | `pl: Polyline3D -> Pnt` |
| `_.ToString` | `unit -> string` | `_.ToString` | `unit -> string` |
| — | *transformation matrix* | `_.Transform` | `m: Matrix -> unit` |
| — | *transformation matrix* | `Polyline3D.transform` | `m: Matrix -> pl: Polyline3D -> Polyline3D` |
| — | *transformation matrix* | `_.TransformRigid` | `m: RigidMatrix -> unit` |
| — | *transformation matrix* | `Polyline3D.transformRigid` | `m: RigidMatrix -> pl: Polyline3D -> Polyline3D` |
| — | *plane or normal* | `_.TryAverageNormal` | `Vec voption` |
| — | *plane or normal* | `Polyline3D.tryAverageNormal` | `pl: Polyline3D -> Vec voption` |
| — | *plane or normal* | `_.TryAveragePlane` | `?tolerance: float -> NPlane voption` |
| — | *plane or normal* | `Polyline3D.tryAveragePlane` | `tolerance: float -> pl: Polyline3D -> NPlane voption` |
| — | *plane or normal* | `_.TryPlane` | `?tolerance: float -> NPlane voption` |
| — | *plane or normal* | `Polyline3D.tryPlane` | `tolerance: float -> pl: Polyline3D -> NPlane voption` |
| `_.WindingNumber` | `point: Pt -> int` | — | *orientation in the plane* |
| `Polyline2D.windingNumber` | `point: Pt -> pl: Polyline2D -> int` | — | *orientation in the plane* |
| `_.XYs` | `ResizeArray<float>` | `_.XYZs` | `ResizeArray<float>` |
| `Polyline2D.xys` | `p: Polyline2D -> ResizeArray<float>` | `Polyline3D.xyzs` | `p: Polyline3D -> ResizeArray<float>` |
| **Other static members** | | | |
| `Polyline2D.createEmpty` | `capacity: int -> Polyline2D` | `Polyline3D.createEmpty` | `capacity: int -> Polyline3D` |
| `Polyline2D.createFromBRectCCW` | `r: BRect -> Polyline2D` | — | *orientation in the plane* |
| `Polyline2D.createFromBRectCW` | `r: BRect -> Polyline2D` | — | *orientation in the plane* |
| — | *import of 2D points* | `Polyline3D.createFromMembersXY` | `xyObjs: ^T seq -> Polyline3D` |
| — | *import of 2D points* | `Polyline3D.createFromMembersxy` | `xyObjs: ^T seq -> Polyline3D` |
| `Polyline2D.createFromMembersXY` | `xyObjs: ^T seq -> Polyline2D` | `Polyline3D.createFromMembersXYZ` | `xyzObjs: ^T seq -> Polyline3D` |
| `Polyline2D.createFromMembersxy` | `xyObjs: ^T seq -> Polyline2D` | `Polyline3D.createFromMembersxyz` | `xyzObjs: ^T seq -> Polyline3D` |
| `Polyline2D.createFromPoints` | `points: Pt seq -> Polyline2D` | `Polyline3D.createFromPoints` | `points: Pnt seq -> Polyline3D` |
| `Polyline2D.createFromRectCCW` | `r: Rect2D -> Polyline2D` | `Polyline3D.createFromRect3D` | `r: Rect3D -> Polyline3D` |
| `Polyline2D.createFromRectCW` | `r: Rect2D -> Polyline2D` | — | *orientation in the plane* |
| `Polyline2D.createFromXYs` | `xys: ResizeArray<float> -> Polyline2D` | `Polyline3D.createFromXYZs` | `xyzs: ResizeArray<float> -> Polyline3D` |
| `Polyline2D.end'` | `p: Polyline2D -> Pt` | `Polyline3D.end'` | `pl: Polyline3D -> Pnt` |
| `Polyline2D.equalsExact` | `pl1: Polyline2D -> pl2: Polyline2D -> bool` | `Polyline3D.equalsExact` | `pl1: Polyline3D -> pl2: Polyline3D -> bool` |
| `Polyline2D.equalsWithin` | `tol: float -> pl1: Polyline2D -> pl2: Polyline2D -> bool` | `Polyline3D.equalsWithin` | `tol: float -> pl1: Polyline3D -> pl2: Polyline3D -> bool` |
| `Polyline2D.findAllSelfIntersections` | `pl: Polyline2D -> ResizeArray<Pt * int * int>` | `Polyline3D.findAllSelfIntersections` | `pl: Polyline3D -> ResizeArray<Pnt * int * int>` |
| — | *skew tolerance of 3D lines* | `Polyline3D.findAllSelfIntersectionsWithin` | `maxSkewDistance: float -> pl: Polyline3D -> ResizeArray<Pnt * int * int>` |
| `Polyline2D.iter` | `action: (float -> float -> unit) -> pl: Polyline2D -> unit` | `Polyline3D.iter` | `action: (float -> float -> float -> unit) -> pl: Polyline3D -> unit` |
| `Polyline2D.iteri` | `action: (int -> float -> float -> unit) -> pl: Polyline2D -> unit` | `Polyline3D.iteri` | `action: (int -> float -> float -> float -> unit) -> pl: Polyline3D -> unit` |
| `Polyline2D.iteriPt` | `action: (int -> Pt -> unit) -> pl: Polyline2D -> unit` | `Polyline3D.iteriPnt` | `action: (int -> Pnt -> unit) -> pl: Polyline3D -> unit` |
| `Polyline2D.iterLineSegments` | `action: (Line2D -> unit) -> pl: Polyline2D -> unit` | `Polyline3D.iterLineSegments` | `action: (Line3D -> unit) -> pl: Polyline3D -> unit` |
| `Polyline2D.iterPt` | `action: (Pt -> unit) -> pl: Polyline2D -> unit` | `Polyline3D.iterPnt` | `action: (Pnt -> unit) -> pl: Polyline3D -> unit` |
| `Polyline2D.iterSegments` | `action: (float -> float -> float -> float -> unit) -> pl: Polyline2D -> unit` | `Polyline3D.iterSegments` | `action: (float -> float -> float -> float -> float -> float -> unit) -> pl: Polyline3D -> unit` |
| `Polyline2D.map` | `mapping: (float -> float -> Pt) -> pl: Polyline2D -> Polyline2D` | `Polyline3D.map` | `mapping: (float -> float -> float -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline2D.mapi` | `mapping: (int -> float -> float -> Pt) -> pl: Polyline2D -> Polyline2D` | `Polyline3D.mapi` | `mapping: (int -> float -> float -> float -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline2D.mapiPt` | `mapping: (int -> Pt -> Pt) -> pl: Polyline2D -> Polyline2D` | `Polyline3D.mapiPnt` | `mapping: (int -> Pnt -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline2D.mapPt` | `mapping: (Pt -> Pt) -> pl: Polyline2D -> Polyline2D` | `Polyline3D.mapPnt` | `mapping: (Pnt -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline2D.offset` | `offsetDistance: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.offset` | `inPlaneOffsetDistance: float -> perpendicularOffsetDistance: float -> polyLine: Polyline3D -> Polyline3D` |
| — | *plane or normal* | `Polyline3D.offsetByNormal` | `refNormal: UnitVec -> inPlaneOffsetDistance: float -> perpendicularOffsetDistance: float -> polyLine: Polyline3D -> Polyline3D` |
| — | *plane or normal* | `Polyline3D.offsetByNormalCustom` | `polyLine: Polyline3D * inPlaneOffsetDistance: float * perpendicularOffsetDistance: float * refNormal: UnitVec * ?loop: bool * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline2D.offsetCustom` | `polyLine: Polyline2D * constantOffsetDistance: float * ?loop: bool * ?checkOrientation: bool * ?uTurnBehavior: UTurn * ?useUTurnBehaviorAbove: float<cosine> -> Polyline2D` | `Polyline3D.offsetCustom` | `polyLine: Polyline3D * inPlaneOffsetDistance: float * perpendicularOffsetDistance: float * ?loop: bool * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline2D.offsetVariable` | `multipleOffsetDistances: IList<float> -> pl: Polyline2D -> Polyline2D` | `Polyline3D.offsetVariable` | `inPlaneOffsetDistances: IList<float> -> perpendicularOffsetDistances: IList<float> -> polyLine: Polyline3D -> Polyline3D` |
| — | *plane or normal* | `Polyline3D.offsetVariableByNormal` | `refNormal: UnitVec -> inPlaneOffsetDistances: IList<float> -> perpendicularOffsetDistances: IList<float> -> polyLine: Polyline3D -> Polyline3D` |
| — | *plane or normal* | `Polyline3D.offsetVariableByNormalCustom` | `polyLine: Polyline3D * inPlaneOffsetDistances: IList<float> * perpendicularOffsetDistances: IList<float> * refNormal: UnitVec * ?loop: bool * ?varDistParallelBehavior: VarDistParallel * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline2D.offsetVariableCustom` | `polyLine: Polyline2D * multipleOffsetDistances: IList<float> * ?loop: bool * ?checkOrientation: bool * ?varDistParallelBehavior: VarDistParallel * ?uTurnBehavior: UTurn * ?useVarDistParallelBehaviorBelow: float<cosine> * ?useUTurnBehaviorAbove: float<cosine> -> Polyline2D` | `Polyline3D.offsetVariableCustom` | `polyLine: Polyline3D * inPlaneOffsetDistances: IList<float> * perpendicularOffsetDistances: IList<float> * ?loop: bool * ?varDistParallelBehavior: VarDistParallel * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline2D.subPolyline` | `a: float -> b: float -> pl: Polyline2D -> Polyline2D` | `Polyline3D.subPolyline` | `a: float -> b: float -> pl: Polyline3D -> Polyline3D` |
| `Polyline2D.tryFind` | `condition: (float -> float -> bool) -> pl: Polyline2D -> Pt voption` | `Polyline3D.tryFind` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> Pnt voption` |
| `Polyline2D.tryFindIndex` | `condition: (float -> float -> bool) -> pl: Polyline2D -> int voption` | `Polyline3D.tryFindIndex` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> int voption` |
| `Polyline2D.tryFindLast` | `condition: (float -> float -> bool) -> pl: Polyline2D -> Pt voption` | `Polyline3D.tryFindLast` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> Pnt voption` |
| `Polyline2D.tryFindLastIndex` | `condition: (float -> float -> bool) -> pl: Polyline2D -> int voption` | `Polyline3D.tryFindLastIndex` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> int voption` |
| `Polyline2D.tryFindSelfIntersection` | `pl: Polyline2D -> (Pt * int * int) voption` | `Polyline3D.tryFindSelfIntersection` | `pl: Polyline3D -> (Pnt * int * int) voption` |
| — | *skew tolerance of 3D lines* | `Polyline3D.tryFindSelfIntersectionWithin` | `maxSkewDistance: float -> pl: Polyline3D -> (Pnt * int * int) voption` |

## Topology2D / Topology3D

| Topology2D | Signature | Topology3D | Signature |
|:--|:--|:--|:--|
| `Topology2D.join` | `getLine: ('T -> Line2D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T>>` | `Topology3D.join` | `getLine: ('T -> Line3D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T>>` |
| `Topology2D.joinReversing` | `getLine: ('T -> Line2D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T * bool>>` | `Topology3D.joinReversing` | `getLine: ('T -> Line3D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T * bool>>` |
| `Topology2D.sortToLoop` | `getLine: ('T -> Line2D) -> ts: ResizeArray<'T> -> unit` | `Topology3D.sortToLoop` | `getLine: ('T -> Line3D) -> ts: ResizeArray<'T> -> unit` |
| `Topology2D.sortToLoopWithReversing` | `getLine: ('T -> Line2D) -> reverseInPlace: (int -> 'T -> unit) -> ts: ResizeArray<'T> -> unit` | `Topology3D.sortToLoopWithReversing` | `getLine: ('T -> Line3D) -> reverseInPlace: (int -> 'T -> unit) -> ts: ResizeArray<'T> -> unit` |

## module Similarity2D

| Similarity2D | Signature |
|:--|:--|
| `Similarity2D.areSimilar` | `tol: float -> a: ObjectToCheck -> b: ObjectToCheck -> bool` |
| `Similarity2D.getGrouped` | `tolerance: float -> sims: ResizeArray<ObjectToCheck> -> items: ResizeArray<'T> -> ResizeArray<ResizeArray<'T>>` |
| `Similarity2D.getSimilarityData` | `ptss: ResizeArray<string * ResizeArray<Pt>> -> ObjectToCheck` |

## Similarity2D.GroupInsideObjectToCheck

| GroupInsideObjectToCheck | Signature |
|:--|:--|
| `_.Category` | `string` |
| `_.BRect` | `BRect` |
| `_.Points` | `Pt array` |

## Similarity2D.ObjectToCheck

| ObjectToCheck | Signature |
|:--|:--|
| `_.Extent` | `Pt` |
| `_.Groups` | `GroupInsideObjectToCheck array` |
