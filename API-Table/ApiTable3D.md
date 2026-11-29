# Euclid 3D API

All public 3D geometry types of Euclid, with their members and functions.
The general utilities and helper types are in [ApiTableGeneral.md](ApiTableGeneral.md). [ApiTableCompare2D-3D.md](https://github.com/goswinr/Euclid/blob/main/API-Table/ApiTableCompare2D-3D.md) lists 2D and 3D side by side.

- Instance members and fields start with `_.`, e.g. `_.DistanceTo`.
- Static members are qualified with their type name. They are listed right below their instance counterpart,
  also when its name differs, like `Vc.areParallel` below `_.IsParallelTo`.
  The static members without an instance counterpart follow at the end of each table.
- A property shows only its type. `with get, set` marks a property that can be set. `?name` marks an optional parameter.

Generated from the sources by `API-Table/ApiTable.fsx`. Do not edit by hand.

## Contents

- [Vec](#vec)
- [UnitVec](#unitvec)
- [Pnt](#pnt)
- [Quaternion](#quaternion)
- [PPlane](#pplane)
- [Matrix](#matrix)
- [RigidMatrix](#rigidmatrix)
- [Line3D](#line3d)
- [XLine3D.XCone](#xline3dxcone)
- [XLine3D.XRayParam](#xline3dxrayparam)
- [XLine3D.XRay](#xline3dxray)
- [XLine3D.XParam](#xline3dxparam)
- [XLine3D.XPnt](#xline3dxpnt)
- [XLine3D.ClParams](#xline3dclparams)
- [XLine3D.ClPnts](#xline3dclpnts)
- [XLine3D.XEnds](#xline3dxends)
- [module XLineXYZ](#module-xlinexyz)
- [XLine3D](#xline3d)
- [MatrixDecomposition](#matrixdecomposition)
- [NPlane](#nplane)
- [Rect3D](#rect3d)
- [Box](#box)
- [FreeBox](#freebox)
- [BBox](#bbox)
- [Tria3D](#tria3d)
- [Points3D](#points3d)
- [module Offset3D](#module-offset3d)
- [Offset3D.VarDistParallel](#offset3dvardistparallel)
- [Offset3D.OffsetDirection](#offset3doffsetdirection)
- [Polyline3D](#polyline3d)
- [Topology3D](#topology3d)

## Vec

| Vec | Signature |
|:--|:--|
| `new` | `x: float * y: float * z: float -> Vec` |
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.Z` | `float` |
| `_.AngleDiamondInXYTo` | `b: Vec -> float` |
| `_.AsFSharpCode` | `string` |
| `_.AsPnt` | `Pnt` |
| `Vec.asPnt` | `v: Vec -> Pnt` |
| `_.AsPt` | `Pt` |
| `Vec.asPt` | `v: Vec -> Pt` |
| `_.AsString` | `string` |
| `_.AsVc` | `Vc` |
| `Vec.asVc` | `v: Vec -> Vc` |
| `_.Cross` | `b: UnitVec -> Vec` |
| `_.Cross` | `b: Vec -> Vec` |
| `Vec.cross` | `a: Vec * b: Vec -> Vec` |
| `Vec.cross` | `a: Vec * b: UnitVec -> Vec` |
| `Vec.cross` | `a: UnitVec * b: Vec -> Vec` |
| `_.Direction180InXY` | `float` |
| `Vec.direction180InXY` | `v: Vec -> float` |
| `_.Direction2PiInXY` | `float` |
| `Vec.direction2PiInXY` | `v: Vec -> float` |
| `_.Direction360InXY` | `float` |
| `Vec.direction360InXY` | `v: Vec -> float` |
| `_.DirectionDiamondInXY` | `float` |
| `Vec.directionDiamondInXY` | `v: Vec -> float` |
| `_.DirectionPiInXY` | `float` |
| `Vec.directionPiInXY` | `v: Vec -> float` |
| `_.Dot` | `b: Vec -> float` |
| `_.Dot` | `b: UnitVec -> float` |
| `Vec.dot` | `a: Vec -> b: Vec -> float` |
| `_.Half` | `Vec` |
| `Vec.half` | `v: Vec -> Vec` |
| `_.IsHorizontal` | `bool` |
| `Vec.isHorizontal` | `v: Vec -> bool` |
| `_.IsNotZero` | `bool` |
| `Vec.isNotZero` | `v: Vec -> bool` |
| `_.IsOppositeOrientation` | `other: Vec -> bool` |
| `_.IsOppositeOrientation` | `other: UnitVec -> bool` |
| `Vec.isOppositeOrientation` | `v: Vec -> other: Vec -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `Vec.areParallelAndOriented` | `minCosine: float<cosine> -> a: Vec -> b: Vec -> bool` |
| `Vec.isParallelAndOrientedToUnitVec` | `minCosine: float<cosine> -> b: UnitVec -> a: Vec -> bool` |
| `_.IsParallelTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `Vec.areParallel` | `minCosine: float<cosine> -> a: Vec -> b: Vec -> bool` |
| `Vec.isParallelToUnitVec` | `minCosine: float<cosine> -> b: UnitVec -> a: Vec -> bool` |
| `_.IsPerpendicularTo` | `other: Vec * ?maxCosine: float<cosine> -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVec * ?maxCosine: float<cosine> -> bool` |
| `Vec.arePerpendicular` | `maxCosine: float<cosine> -> a: Vec -> b: Vec -> bool` |
| `Vec.isPerpendicularToUnitVec` | `maxCosine: float<cosine> -> b: UnitVec -> a: Vec -> bool` |
| `_.IsTiny` | `tol: float -> bool` |
| `Vec.isTiny` | `tol: float -> v: Vec -> bool` |
| `_.IsTinySq` | `tol: float -> bool` |
| `Vec.isTinySq` | `tol: float -> v: Vec -> bool` |
| `_.IsUnit` | `bool` |
| `Vec.isUnit` | `v: Vec -> bool` |
| `_.IsVertical` | `bool` |
| `Vec.isVertical` | `v: Vec -> bool` |
| `_.IsXAligned` | `bool` |
| `Vec.isXAligned` | `v: Vec -> bool` |
| `_.IsYAligned` | `bool` |
| `Vec.isYAligned` | `v: Vec -> bool` |
| `_.IsZAligned` | `bool` |
| `Vec.isZAligned` | `v: Vec -> bool` |
| `_.IsZero` | `bool` |
| `Vec.isZero` | `v: Vec -> bool` |
| `_.Length` | `float` |
| `Vec.length` | `v: Vec -> float` |
| `_.LengthInXY` | `float` |
| `Vec.lengthInXY` | `v: Vec -> float` |
| `_.LengthInXYSq` | `float` |
| `Vec.lengthInXYSq` | `v: Vec -> float` |
| `_.LengthSq` | `float` |
| `Vec.lengthSq` | `v: Vec -> float` |
| `_.MatchesOrientation` | `other: Vec -> bool` |
| `_.MatchesOrientation` | `other: UnitVec -> bool` |
| `Vec.matchesOrientation` | `v: Vec -> other: Vec -> bool` |
| `_.PerpendicularInXY` | `Vec` |
| `Vec.perpendicularInXY` | `v: Vec -> Vec` |
| `_.Rotate` | `q: Quaternion -> Vec` |
| `Vec.rotate` | `q: Quaternion -> vec: Vec -> Vec` |
| `_.Rotate2Dby90CCW` | `Vec` |
| `Vec.rotate2Dby90CCW` | `v: Vec -> Vec` |
| `_.Rotate2Dby90CW` | `Vec` |
| `Vec.rotate2Dby90CW` | `v: Vec -> Vec` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Vec` |
| `Vec.rotateByQuarterCircle` | `numberOfQuarters: int -> v: Vec -> Vec` |
| `_.ToString` | `unit -> string` |
| `_.Transform` | `m: Matrix -> Vec` |
| `Vec.transform` | `m: Matrix -> v: Vec -> Vec` |
| `_.TransformRigid` | `m: RigidMatrix -> Vec` |
| `Vec.transformRigid` | `m: RigidMatrix -> v: Vec -> Vec` |
| `_.Unitized` | `UnitVec` |
| `_.WithLength` | `desiredLength: float -> Vec` |
| `Vec.withLength` | `desiredLength: float -> v: Vec -> Vec` |
| `_.WithX` | `x: float -> Vec` |
| `Vec.withX` | `x: float -> v: Vec -> Vec` |
| `_.WithY` | `y: float -> Vec` |
| `Vec.withY` | `y: float -> v: Vec -> Vec` |
| `_.WithZ` | `z: float -> Vec` |
| `Vec.withZ` | `z: float -> v: Vec -> Vec` |
| **Other static members** | |
| `Vec.add` | `a: Vec -> b: Vec -> Vec` |
| `Vec.addX` | `x: float -> v: Vec -> Vec` |
| `Vec.addY` | `y: float -> v: Vec -> Vec` |
| `Vec.addZ` | `z: float -> v: Vec -> Vec` |
| `Vec.angle180` | `a: Vec -> b: Vec -> float` |
| `Vec.angle2PiInXY` | `a: Vec -> b: Vec -> float` |
| `Vec.angle360InXY` | `a: Vec -> b: Vec -> float` |
| `Vec.angle90` | `a: Vec -> b: Vec -> float` |
| `Vec.angleDiamondInXY` | `a: Vec -> b: Vec -> float` |
| `Vec.angleHalfPi` | `a: Vec -> b: Vec -> float` |
| `Vec.anglePi` | `a: Vec -> b: Vec -> float` |
| `Vec.bisector` | `a: Vec -> b: Vec -> Vec` |
| `Vec.create` | `x: float -> y: float -> z: float -> Vec` |
| `Vec.createFromMembersXYZ` | `vec: ^T -> Vec` |
| `Vec.createFromMembersxyz` | `vec: ^T -> Vec` |
| `Vec.createFromPnt` | `pnt: Pnt -> Vec` |
| `Vec.createFromTo` | `start: Pnt -> endValue: Pnt -> Vec` |
| `Vec.createFromUnitVec` | `v: UnitVec -> Vec` |
| `Vec.createFromVcWithZ` | `z: float -> v: Vc -> Vec` |
| `Vec.determinant3` | `u: Vec * v: Vec * w: Vec -> float` |
| `Vec.difference` | `a: Vec -> b: Vec -> float` |
| `Vec.differenceSq` | `a: Vec -> b: Vec -> float` |
| `Vec.DivideByInt` | `v: Vec * i: int -> Vec` |
| `Vec.dotUnitVec` | `a: Vec -> b: UnitVec -> float` |
| `Vec.equalsExact` | `a: Vec -> b: Vec -> bool` |
| `Vec.equalsWithin` | `tol: float -> a: Vec -> b: Vec -> bool` |
| `Vec.getX` | `v: Vec -> float` |
| `Vec.getY` | `v: Vec -> float` |
| `Vec.getZ` | `v: Vec -> float` |
| `Vec.lerp` | `start: Vec -> endValue: Vec -> rel: float -> Vec` |
| `Vec.matchOrientation` | `orientationToMatch: Vec -> vecToFlip: Vec -> Vec` |
| `Vec.matchUnitVecOrientation` | `orientationToMatch: UnitVec -> vecToFlip: Vec -> Vec` |
| `Vec.notEqualsWithin` | `tol: float -> a: Vec -> b: Vec -> bool` |
| `Vec.orientDown` | `v: Vec -> Vec` |
| `Vec.orientUp` | `v: Vec -> Vec` |
| `Vec.perpendicularInVerticalPlane` | `v: Vec -> Vec` |
| `Vec.projectToXYPlane` | `v: Vec -> Vec` |
| `Vec.reverse` | `v: Vec -> Vec` |
| `Vec.rotateOnX` | `r: Rotation2D -> v: Vec -> Vec` |
| `Vec.rotateOnXDegrees` | `angDegree: float -> v: Vec -> Vec` |
| `Vec.rotateOnY` | `r: Rotation2D -> v: Vec -> Vec` |
| `Vec.rotateOnYDegrees` | `angDegree: float -> v: Vec -> Vec` |
| `Vec.rotateOnZ` | `r: Rotation2D -> v: Vec -> Vec` |
| `Vec.rotateOnZDegrees` | `angDegree: float -> v: Vec -> Vec` |
| `Vec.scale` | `f: float -> v: Vec -> Vec` |
| `Vec.slerp` | `start: Vec -> endValue: Vec -> rel: float -> Vec` |
| `Vec.slopeDegrees` | `v: Vec -> float` |
| `Vec.slopePercent` | `v: Vec -> float` |
| `Vec.slopeRadians` | `v: Vec -> float` |
| `Vec.tryUnitize` | `v: Vec -> UnitVec voption` |
| `Vec.unitize` | `v: Vec -> UnitVec` |
| `Vec.unitizeAsVec` | `v: Vec -> Vec` |
| `Vec.unitizeOrDefault` | `defaultUnitVector: UnitVec -> v: Vec -> UnitVec` |
| `Vec.unitizeUnchecked` | `v: Vec -> UnitVec` |
| `Vec.unitizeWithErrorMessage` | `errMsg: string -> v: Vec -> UnitVec` |
| `Vec.XAxis` | `Vec` |
| `Vec.YAxis` | `Vec` |
| `Vec.ZAxis` | `Vec` |
| `Vec.Zero` | `Vec` |
| `( *** )` | `a: Vec * b: Vec -> float` |
| `( * )` | `a: Vec * f: float -> Vec` |
| `( * )` | `f: float * a: Vec -> Vec` |
| `( + )` | `a: Vec * b: Vec -> Vec` |
| `( - )` | `a: Vec * b: Vec -> Vec` |
| `( / )` | `v: Vec * f: float -> Vec` |
| `( ~- )` | `v: Vec -> Vec` |

## UnitVec

| UnitVec | Signature |
|:--|:--|
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.Z` | `float` |
| `_.AngleDiamondInXYTo` | `b: UnitVec -> float` |
| `_.AsFSharpCode` | `string` |
| `_.AsPnt` | `Pnt` |
| `UnitVec.asPnt` | `v: UnitVec -> Pnt` |
| `_.AsPt` | `Pt` |
| `UnitVec.asPt` | `v: UnitVec -> Pt` |
| `_.AsString` | `string` |
| `_.AsUnitVc` | `UnitVc` |
| `UnitVec.asUnitVc` | `v: UnitVec -> UnitVc` |
| `_.AsVc` | `Vc` |
| `UnitVec.asVc` | `v: UnitVec -> Vc` |
| `_.AsVec` | `Vec` |
| `UnitVec.asVec` | `v: UnitVec -> Vec` |
| `_.Cross` | `b: UnitVec -> Vec` |
| `_.Cross` | `b: Vec -> Vec` |
| `UnitVec.cross` | `a: UnitVec * b: UnitVec -> Vec` |
| `UnitVec.cross` | `a: UnitVec * b: Vec -> Vec` |
| `UnitVec.cross` | `a: Vec * b: UnitVec -> Vec` |
| `_.Direction180InXY` | `float` |
| `UnitVec.direction180InXY` | `v: UnitVec -> float` |
| `_.Direction2PiInXY` | `float` |
| `UnitVec.direction2PiInXY` | `v: UnitVec -> float` |
| `_.Direction360InXY` | `float` |
| `UnitVec.direction360InXY` | `v: UnitVec -> float` |
| `_.DirectionDiamondInXY` | `float` |
| `UnitVec.directionDiamondInXY` | `v: UnitVec -> float` |
| `_.DirectionPiInXY` | `float` |
| `UnitVec.directionPiInXY` | `v: UnitVec -> float` |
| `_.Dot` | `b: UnitVec -> float` |
| `_.Dot` | `b: Vec -> float` |
| `UnitVec.dot` | `a: UnitVec -> b: UnitVec -> float` |
| `_.DotCosine` | `b: UnitVec -> float<cosine>` |
| `UnitVec.dotCosine` | `a: UnitVec -> b: UnitVec -> float<cosine>` |
| `_.IsHorizontal` | `bool` |
| `UnitVec.isHorizontal` | `v: UnitVec -> bool` |
| `_.IsOppositeOrientation` | `other: UnitVec -> bool` |
| `_.IsOppositeOrientation` | `other: Vec -> bool` |
| `UnitVec.isOppositeOrientation` | `other: UnitVec -> v: UnitVec -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `UnitVec.areParallelAndOriented` | `minCosine: float<cosine> -> a: UnitVec -> b: UnitVec -> bool` |
| `_.IsParallelTo` | `other: UnitVec * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelTo` | `other: Vec * ?minCosine: float<cosine> -> bool` |
| `UnitVec.areParallel` | `minCosine: float<cosine> -> a: UnitVec -> b: UnitVec -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVec * ?maxCosine: float<cosine> -> bool` |
| `_.IsPerpendicularTo` | `other: Vec * ?maxCosine: float<cosine> -> bool` |
| `UnitVec.arePerpendicular` | `maxCosine: float<cosine> -> a: UnitVec -> b: UnitVec -> bool` |
| `_.IsVertical` | `bool` |
| `UnitVec.isVertical` | `v: UnitVec -> bool` |
| `_.IsXAligned` | `bool` |
| `UnitVec.isXAligned` | `v: UnitVec -> bool` |
| `_.IsYAligned` | `bool` |
| `UnitVec.isYAligned` | `v: UnitVec -> bool` |
| `_.IsZAligned` | `bool` |
| `UnitVec.isZAligned` | `v: UnitVec -> bool` |
| `_.LengthInXY` | `float` |
| `UnitVec.lengthInXY` | `v: UnitVec -> float` |
| `_.LengthInXYSq` | `float` |
| `UnitVec.lengthInXYSq` | `v: UnitVec -> float` |
| `_.MatchesOrientation` | `other: UnitVec -> bool` |
| `_.MatchesOrientation` | `other: Vec -> bool` |
| `UnitVec.matchesOrientation` | `other: UnitVec -> v: UnitVec -> bool` |
| `_.PerpendicularInXY` | `Vec` |
| `UnitVec.perpendicularInXY` | `v: UnitVec -> Vec` |
| `_.Rotate` | `q: Quaternion -> UnitVec` |
| `UnitVec.rotate` | `q: Quaternion -> uVec: UnitVec -> UnitVec` |
| `_.Rotate2Dby90CCW` | `UnitVec` |
| `UnitVec.rotate2Dby90CCW` | `v: UnitVec -> UnitVec` |
| `_.Rotate2Dby90CW` | `UnitVec` |
| `UnitVec.rotate2Dby90CW` | `v: UnitVec -> UnitVec` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> UnitVec` |
| `UnitVec.rotateByQuarterCircle` | `numberOfQuarters: int -> v: UnitVec -> UnitVec` |
| `_.ToString` | `unit -> string` |
| `_.TransformRigid` | `m: RigidMatrix -> UnitVec` |
| `UnitVec.transformRigid` | `m: RigidMatrix -> v: UnitVec -> UnitVec` |
| `_.WithX` | `x: float -> Vec` |
| `UnitVec.withX` | `x: float -> v: UnitVec -> Vec` |
| `_.WithY` | `y: float -> Vec` |
| `UnitVec.withY` | `y: float -> v: UnitVec -> Vec` |
| `_.WithZ` | `z: float -> Vec` |
| `UnitVec.withZ` | `z: float -> v: UnitVec -> Vec` |
| **Other static members** | |
| `UnitVec.add` | `a: UnitVec -> b: UnitVec -> Vec` |
| `UnitVec.addX` | `x: float -> v: UnitVec -> Vec` |
| `UnitVec.addY` | `y: float -> v: UnitVec -> Vec` |
| `UnitVec.addZ` | `z: float -> v: UnitVec -> Vec` |
| `UnitVec.angle180` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.angle2PiInXY` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.angle360InXY` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.angle90` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.angleDiamondInXY` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.angleHalfPi` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.anglePi` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.create` | `x: float -> y: float -> z: float -> UnitVec` |
| `UnitVec.createFromMembersXYZ` | `vec: ^T -> UnitVec` |
| `UnitVec.createFromMembersxyz` | `vec: ^T -> UnitVec` |
| `UnitVec.createFromPnt` | `pnt: Pnt -> UnitVec` |
| `UnitVec.createFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> UnitVec` |
| `UnitVec.createFromVec` | `v: Vec -> UnitVec` |
| `UnitVec.createUnchecked` | `x: float * y: float * z: float -> UnitVec` |
| `UnitVec.createWithErrorMessage` | `msg: string -> x: float -> y: float -> z: float -> UnitVec` |
| `UnitVec.determinant3` | `u: UnitVec * v: UnitVec * w: UnitVec -> float` |
| `UnitVec.difference` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.differenceSq` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.dotVec` | `a: UnitVec -> b: Vec -> float` |
| `UnitVec.equalsExact` | `a: UnitVec -> b: UnitVec -> bool` |
| `UnitVec.equalsWithin` | `tol: float -> a: UnitVec -> b: UnitVec -> bool` |
| `UnitVec.getX` | `v: UnitVec -> float` |
| `UnitVec.getY` | `v: UnitVec -> float` |
| `UnitVec.getZ` | `v: UnitVec -> float` |
| `UnitVec.lerp` | `start: UnitVec -> endValue: UnitVec -> rel: float -> Vec` |
| `UnitVec.matchOrientation` | `orientationToMatch: UnitVec -> vecToFlip: UnitVec -> UnitVec` |
| `UnitVec.matchVecOrientation` | `orientationToMatch: Vec -> vecToFlip: UnitVec -> UnitVec` |
| `UnitVec.notEqualsWithin` | `tol: float -> a: UnitVec -> b: UnitVec -> bool` |
| `UnitVec.orientDown` | `v: UnitVec -> UnitVec` |
| `UnitVec.orientUp` | `v: UnitVec -> UnitVec` |
| `UnitVec.perpendicularInVerticalPlane` | `v: UnitVec -> Vec` |
| `UnitVec.projectToXYPlane` | `v: UnitVec -> Vec` |
| `UnitVec.reverse` | `v: UnitVec -> UnitVec` |
| `UnitVec.rotateOnX` | `r: Rotation2D -> v: UnitVec -> UnitVec` |
| `UnitVec.rotateOnXDegrees` | `angDegree: float -> v: UnitVec -> UnitVec` |
| `UnitVec.rotateOnY` | `r: Rotation2D -> v: UnitVec -> UnitVec` |
| `UnitVec.rotateOnYDegrees` | `angDegree: float -> v: UnitVec -> UnitVec` |
| `UnitVec.rotateOnZ` | `r: Rotation2D -> v: UnitVec -> UnitVec` |
| `UnitVec.rotateOnZDegrees` | `angDegree: float -> v: UnitVec -> UnitVec` |
| `UnitVec.scale` | `f: float -> v: UnitVec -> Vec` |
| `UnitVec.sine` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.slerp` | `start: UnitVec -> endValue: UnitVec -> rel: float -> UnitVec` |
| `UnitVec.slopeDegrees` | `v: UnitVec -> float` |
| `UnitVec.slopePercent` | `v: UnitVec -> float` |
| `UnitVec.slopeRadians` | `v: UnitVec -> float` |
| `UnitVec.tangent` | `a: UnitVec -> b: UnitVec -> float` |
| `UnitVec.XAxis` | `UnitVec` |
| `UnitVec.YAxis` | `UnitVec` |
| `UnitVec.ZAxis` | `UnitVec` |
| `( *** )` | `a: UnitVec * b: UnitVec -> float` |
| `( *** )` | `a: UnitVec * b: Vec -> float` |
| `( *** )` | `a: Vec * b: UnitVec -> float` |
| `( * )` | `a: UnitVec * f: float -> Vec` |
| `( * )` | `f: float * a: UnitVec -> Vec` |
| `( + )` | `a: UnitVec * b: UnitVec -> Vec` |
| `( + )` | `a: Vec * b: UnitVec -> Vec` |
| `( + )` | `a: UnitVec * b: Vec -> Vec` |
| `( - )` | `a: UnitVec * b: UnitVec -> Vec` |
| `( - )` | `a: UnitVec * b: Vec -> Vec` |
| `( - )` | `a: Vec * b: UnitVec -> Vec` |
| `( / )` | `v: UnitVec * f: float -> Vec` |
| `( ~- )` | `v: UnitVec -> UnitVec` |

## Pnt

| Pnt | Signature |
|:--|:--|
| `new` | `x: float * y: float * z: float -> Pnt` |
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.Z` | `float` |
| `_.AsFSharpCode` | `string` |
| `_.AsPt` | `Pt` |
| `Pnt.asPt` | `pnt: Pnt -> Pt` |
| `_.AsString` | `string` |
| `_.AsVc` | `Vc` |
| `Pnt.asVc` | `pnt: Pnt -> Vc` |
| `_.AsVec` | `Vec` |
| `Pnt.asVec` | `pnt: Pnt -> Vec` |
| `_.ClosestPointOnLine` | `ln: Line3D -> Pnt` |
| `Pnt.closestPointOnLine` | `ln: Line3D -> testPnt: Pnt -> Pnt` |
| `_.Direction2PiInXYTo` | `o: Pnt -> float` |
| `Pnt.direction2PiInXYFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> float` |
| `_.Direction360InXYTo` | `o: Pnt -> float` |
| `Pnt.direction360InXYFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> float` |
| `_.DirectionDiamondInXYTo` | `o: Pnt -> float` |
| `Pnt.directionDiamondInXYFromTo` | `fromPnt: Pnt -> toPnt: Pnt -> float` |
| `_.DistanceFromOrigin` | `float` |
| `Pnt.distanceFromOrigin` | `pnt: Pnt -> float` |
| `_.DistanceFromOriginSq` | `float` |
| `Pnt.distanceFromOriginSq` | `pnt: Pnt -> float` |
| `_.DistanceInXYFromOrigin` | `float` |
| `Pnt.distanceInXYFromOrigin` | `pnt: Pnt -> float` |
| `_.DistanceInXYFromOriginSq` | `float` |
| `Pnt.distanceInXYFromOriginSq` | `pnt: Pnt -> float` |
| `_.DistanceTo` | `b: Pnt -> float` |
| `Pnt.distance` | `a: Pnt -> b: Pnt -> float` |
| `_.DistanceToLine` | `ln: Line3D -> float` |
| `Pnt.distanceToLine` | `ln: Line3D -> testPnt: Pnt -> float` |
| `_.DistanceToLineSq` | `ln: Line3D -> float` |
| `Pnt.distanceToLineSq` | `ln: Line3D -> testPnt: Pnt -> float` |
| `_.DistanceToSq` | `b: Pnt -> float` |
| `Pnt.distanceSq` | `a: Pnt -> b: Pnt -> float` |
| `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `Pnt.distanceToXYZ` | `x: float -> y: float -> z: float -> p: Pnt -> float` |
| `_.DistanceToXYZSq` | `x: float * y: float * z: float -> float` |
| `Pnt.distanceToXYZSq` | `x: float -> y: float -> z: float -> p: Pnt -> float` |
| `_.IsAlmostOrigin` | `tol: float -> bool` |
| `Pnt.isAlmostOrigin` | `tol: float -> pnt: Pnt -> bool` |
| `_.IsInvalid` | `bool` |
| `Pnt.isInvalid` | `pnt: Pnt -> bool` |
| `_.IsNotOrigin` | `bool` |
| `Pnt.isNotOrigin` | `pnt: Pnt -> bool` |
| `_.IsOrigin` | `bool` |
| `Pnt.isOrigin` | `pnt: Pnt -> bool` |
| `_.IsValid` | `bool` |
| `Pnt.isValid` | `pnt: Pnt -> bool` |
| `_.Rotate` | `q: Quaternion -> Pnt` |
| `Pnt.rotate` | `q: Quaternion -> pnt: Pnt -> Pnt` |
| `_.Rotate2Dby90CCW` | `Pnt` |
| `Pnt.rotate2Dby90CCW` | `pnt: Pnt -> Pnt` |
| `_.Rotate2Dby90CW` | `Pnt` |
| `Pnt.rotate2Dby90CW` | `pnt: Pnt -> Pnt` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Pnt` |
| `Pnt.rotateAround` | `cen: Pnt -> q: Quaternion -> pnt: Pnt -> Pnt` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Pnt` |
| `Pnt.rotateByQuarterCircle` | `numberOfQuarters: int -> pnt: Pnt -> Pnt` |
| `_.ToString` | `unit -> string` |
| `_.Transform` | `m: Matrix -> Pnt` |
| `Pnt.transform` | `m: Matrix -> p: Pnt -> Pnt` |
| `_.TransformRigid` | `m: RigidMatrix -> Pnt` |
| `Pnt.transformRigid` | `m: RigidMatrix -> p: Pnt -> Pnt` |
| `_.TransformRigidRotateOnly` | `m: RigidMatrix -> Pnt` |
| `Pnt.transformRigidRotateOnly` | `m: RigidMatrix -> p: Pnt -> Pnt` |
| `_.WithDistanceFromOrigin` | `l: float -> Pnt` |
| `Pnt.withDistanceFromOrigin` | `l: float -> pnt: Pnt -> Pnt` |
| `_.WithX` | `x: float -> Pnt` |
| `Pnt.withX` | `x: float -> pnt: Pnt -> Pnt` |
| `_.WithY` | `y: float -> Pnt` |
| `Pnt.withY` | `y: float -> pnt: Pnt -> Pnt` |
| `_.WithZ` | `z: float -> Pnt` |
| `Pnt.withZ` | `z: float -> pnt: Pnt -> Pnt` |
| **Other static members** | |
| `Pnt.add` | `a: Pnt -> b: Pnt -> Pnt` |
| `Pnt.angle180Points` | `pntPrev: Pnt -> pntThis: Pnt -> pntNext: Pnt -> float` |
| `Pnt.anglePiPoints` | `pntPrev: Pnt -> pntThis: Pnt -> pntNext: Pnt -> float` |
| `Pnt.bisector` | `pntPrev: Pnt -> pntThis: Pnt -> pntNext: Pnt -> Vec` |
| `Pnt.closestOfTwo` | `pnt1: Pnt -> pnt2: Pnt -> referencePoint: Pnt -> Pnt` |
| `Pnt.create` | `x: float -> y: float -> z: float -> Pnt` |
| `Pnt.createFromMembersXYZ` | `pt: ^T -> Pnt` |
| `Pnt.createFromMembersxyz` | `pt: ^T -> Pnt` |
| `Pnt.createFromPt` | `p: Pt -> Pnt` |
| `Pnt.createFromPtWithZ` | `z: float -> p: Pt -> Pnt` |
| `Pnt.createFromUnitVec` | `v: UnitVec -> Pnt` |
| `Pnt.createFromVec` | `v: Vec -> Pnt` |
| `Pnt.distanceInXY` | `a: Pnt -> b: Pnt -> float` |
| `Pnt.DivideByInt` | `pnt: Pnt * i: int -> Pnt` |
| `Pnt.divPnt` | `fromPnt: Pnt -> toPnt: Pnt -> rel: float -> Pnt` |
| `Pnt.equalsExact` | `a: Pnt -> b: Pnt -> bool` |
| `Pnt.equalsWithin` | `tol: float -> a: Pnt -> b: Pnt -> bool` |
| `Pnt.extendToZLevel` | `fromPnt: Pnt -> toPnt: Pnt -> z: float -> Pnt` |
| `Pnt.getX` | `pnt: Pnt -> float` |
| `Pnt.getY` | `pnt: Pnt -> float` |
| `Pnt.getZ` | `pnt: Pnt -> float` |
| `Pnt.lerp` | `fromPnt: Pnt -> toPnt: Pnt -> rel: float -> Pnt` |
| `Pnt.midPnt` | `a: Pnt -> b: Pnt -> Pnt` |
| `Pnt.move` | `shift: Vec -> pnt: Pnt -> Pnt` |
| `Pnt.moveX` | `x: float -> pnt: Pnt -> Pnt` |
| `Pnt.moveY` | `y: float -> pnt: Pnt -> Pnt` |
| `Pnt.moveZ` | `z: float -> pnt: Pnt -> Pnt` |
| `Pnt.normalOf3Points` | `a: Pnt -> b: Pnt -> c: Pnt -> Vec` |
| `Pnt.normalOfTwoPointsInXY` | `fromPnt: Pnt -> toPnt: Pnt -> Vec` |
| `Pnt.notEqualsWithin` | `tol: float -> a: Pnt -> b: Pnt -> bool` |
| `Pnt.Origin` | `Pnt` |
| `Pnt.pointAtDistance` | `fromPnt: Pnt -> dirPnt: Pnt -> distance: float -> Pnt` |
| `Pnt.projectedParameterBetweenPoints` | `fromPnt: Pnt -> toPnt: Pnt -> testPnt: Pnt -> float` |
| `Pnt.projectedParameterOnUnitVec` | `fromPnt: Pnt -> uv: UnitVec -> testPnt: Pnt -> float` |
| `Pnt.projectedParameterOnVec` | `fromPnt: Pnt -> v: Vec -> testPnt: Pnt -> float` |
| `Pnt.projectToXYPlane` | `pnt: Pnt -> Pnt` |
| `Pnt.rotateOnX` | `r: Rotation2D -> p: Pnt -> Pnt` |
| `Pnt.rotateOnXAround` | `cen: Pnt -> r: Rotation2D -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnXDegrees` | `angDegree: float -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnXDegreesAround` | `cen: Pnt -> angDegree: float -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnY` | `r: Rotation2D -> p: Pnt -> Pnt` |
| `Pnt.rotateOnYAround` | `cen: Pnt -> r: Rotation2D -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnYDegrees` | `angDegree: float -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnYDegreesAround` | `cen: Pnt -> angDegree: float -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnZ` | `r: Rotation2D -> p: Pnt -> Pnt` |
| `Pnt.rotateOnZAround` | `cen: Pnt -> r: Rotation2D -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnZDegrees` | `angDegree: float -> pnt: Pnt -> Pnt` |
| `Pnt.rotateOnZDegreesAround` | `cen: Pnt -> angDegree: float -> pnt: Pnt -> Pnt` |
| `Pnt.scale` | `f: float -> pnt: Pnt -> Pnt` |
| `Pnt.scaleOn` | `cen: Pnt -> factor: float -> pnt: Pnt -> Pnt` |
| `Pnt.snap` | `precision: float -> pnt: Pnt -> Pnt` |
| `Pnt.snapIfClose` | `snapDistance: float -> snapTo: Pnt -> pnt: Pnt -> Pnt` |
| `Pnt.Zero` | `Pnt` |
| `( * )` | `a: Pnt * f: float -> Pnt` |
| `( * )` | `f: float * a: Pnt -> Pnt` |
| `( + )` | `a: Pnt * b: Pnt -> Pnt` |
| `( + )` | `p: Pnt * v: Vec -> Pnt` |
| `( + )` | `p: Pnt * v: UnitVec -> Pnt` |
| `( - )` | `a: Pnt * b: Pnt -> Vec` |
| `( - )` | `p: Pnt * v: UnitVec -> Pnt` |
| `( - )` | `p: Pnt * v: Vec -> Pnt` |
| `( / )` | `p: Pnt * f: float -> Pnt` |

## Quaternion

| Quaternion | Signature |
|:--|:--|
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.Z` | `float` |
| `_.W` | `float` |
| `_.AngleInDegrees` | `float` |
| `Quaternion.angleInDegrees` | `q: Quaternion -> float` |
| `_.AngleInRadians` | `float` |
| `Quaternion.angleInRadians` | `q: Quaternion -> float` |
| `_.AsFSharpCode` | `string` |
| `Quaternion.asFSharpCode` | `q: Quaternion -> string` |
| `_.AsString` | `string` |
| `Quaternion.asString` | `q: Quaternion -> string` |
| `_.Axis` | `Vec` |
| `Quaternion.axis` | `q: Quaternion -> Vec` |
| `_.Conjugate` | `Quaternion` |
| `Quaternion.conjugate` | `q: Quaternion -> Quaternion` |
| `_.Half` | `Quaternion` |
| `Quaternion.half` | `rotation: Quaternion -> Quaternion` |
| `_.Inverse` | `Quaternion` |
| `Quaternion.inverse` | `q: Quaternion -> Quaternion` |
| `_.Normalize` | `unit -> Quaternion` |
| `Quaternion.normalize` | `q: Quaternion -> Quaternion` |
| `_.ScaleAngle` | `factor: float -> Quaternion` |
| `Quaternion.scaleAngle` | `factor: float -> rotation: Quaternion -> Quaternion` |
| `_.Slerp` | `finish: Quaternion * factor: float -> Quaternion` |
| `Quaternion.slerp` | `start: Quaternion -> finish: Quaternion -> factor: float -> Quaternion` |
| `_.SlerpEncoded` | `finish: Quaternion * factor: float -> Quaternion` |
| `Quaternion.slerpEncoded` | `start: Quaternion -> finish: Quaternion -> factor: float -> Quaternion` |
| `_.Then` | `other: Quaternion -> Quaternion` |
| `_.ToString` | `unit -> string` |
| `_.WithAngleInDegrees` | `angleInDegrees: float -> Quaternion` |
| `Quaternion.withAngleInDegrees` | `angleInDegrees: float -> q: Quaternion -> Quaternion` |
| `_.WithAngleInRadians` | `angleInRadians: float -> Quaternion` |
| `Quaternion.withAngleInRadians` | `angleInRadians: float -> q: Quaternion -> Quaternion` |
| **Other static members** | |
| `Quaternion.andThen` | `next: Quaternion -> q: Quaternion -> Quaternion` |
| `Quaternion.create` | `x: float * y: float * z: float * w: float -> Quaternion` |
| `Quaternion.createFromDegreesUnitVec` | `axis: UnitVec -> angleInDegrees: float -> Quaternion` |
| `Quaternion.createFromDegreesVec` | `axis: Vec -> angleInDegrees: float -> Quaternion` |
| `Quaternion.createFromEulerXYZDegrees` | `degreesX: float -> degreesY: float -> degreesZ: float -> Quaternion` |
| `Quaternion.createFromEulerXYZRadians` | `radiansX: float -> radiansY: float -> radiansZ: float -> Quaternion` |
| `Quaternion.createFromEulerXZYDegrees` | `degreesX: float -> degreesZ: float -> degreesY: float -> Quaternion` |
| `Quaternion.createFromEulerXZYRadians` | `radiansX: float -> radiansZ: float -> radiansY: float -> Quaternion` |
| `Quaternion.createFromEulerYXZDegrees` | `degreesY: float -> degreesX: float -> degreesZ: float -> Quaternion` |
| `Quaternion.createFromEulerYXZRadians` | `radiansY: float -> radiansX: float -> radiansZ: float -> Quaternion` |
| `Quaternion.createFromEulerYZXDegrees` | `degreesY: float -> degreesZ: float -> degreesX: float -> Quaternion` |
| `Quaternion.createFromEulerYZXRadians` | `radiansY: float -> radiansZ: float -> radiansX: float -> Quaternion` |
| `Quaternion.createFromEulerZXYDegrees` | `degreesZ: float -> degreesX: float -> degreesY: float -> Quaternion` |
| `Quaternion.createFromEulerZXYRadians` | `radiansZ: float -> radiansX: float -> radiansY: float -> Quaternion` |
| `Quaternion.createFromEulerZYXDegrees` | `degreesZ: float -> degreesY: float -> degreesX: float -> Quaternion` |
| `Quaternion.createFromEulerZYXRadians` | `radiansZ: float -> radiansY: float -> radiansX: float -> Quaternion` |
| `Quaternion.createFromRadiansUnitVec` | `axis: UnitVec -> angleInRadians: float -> Quaternion` |
| `Quaternion.createFromRadiansVec` | `axis: Vec -> angleInRadians: float -> Quaternion` |
| `Quaternion.createFromRigidMatrix` | `orthoMatrix: RigidMatrix -> Quaternion` |
| `Quaternion.createFromUnitVecs` | `vecFrom: UnitVec -> vecTo: UnitVec -> Quaternion` |
| `Quaternion.createFromVecs` | `vecFrom: Vec -> vecTo: Vec -> Quaternion` |
| `Quaternion.createUnchecked` | `x: float * y: float * z: float * w: float -> Quaternion` |
| `Quaternion.equalsExact` | `a: Quaternion -> b: Quaternion -> bool` |
| `Quaternion.equalsRotationWithin` | `tolerance: float -> a: Quaternion -> b: Quaternion -> bool` |
| `Quaternion.equalsWithin` | `tolerance: float -> a: Quaternion -> b: Quaternion -> bool` |
| `Quaternion.Identity` | `Quaternion` |
| `Quaternion.multiply` | `l: Quaternion * r: Quaternion -> Quaternion` |
| `Quaternion.toEulerAnglesZYX` | `q: Quaternion -> float * float * float` |
| `Quaternion.tryCreateFromMatrix` | `matrix: Matrix -> Quaternion voption` |
| `( *** )` | `l: Quaternion * r: Quaternion -> Quaternion` |
| `( *** )` | `v: Vec * q: Quaternion -> Vec` |
| `( *** )` | `v: UnitVec * q: Quaternion -> UnitVec` |
| `( *** )` | `p: Pnt * q: Quaternion -> Pnt` |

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

## Line3D

| Line3D | Signature |
|:--|:--|
| `new` | `fromPnt: Pnt * toPnt: Pnt -> Line3D` |
| `new` | `fromX: float * fromY: float * fromZ: float * toX: float * toY: float * toZ: float -> Line3D` |
| `_.FromX` | `float` |
| `_.FromY` | `float` |
| `_.FromZ` | `float` |
| `_.ToX` | `float` |
| `_.ToY` | `float` |
| `_.ToZ` | `float` |
| `_.AsFSharpCode` | `string` |
| `Line3D.asFSharpCode` | `ln: Line3D -> string` |
| `_.AsString` | `string` |
| `Line3D.asString` | `ln: Line3D -> string` |
| `_.ClosestParameter` | `p: Pnt -> float` |
| `Line3D.closestParameter` | `p: Pnt -> ln: Line3D -> float` |
| `_.ClosestParameters` | `lnB: Line3D -> float * float` |
| `Line3D.closestParameters` | `lnA: Line3D -> lnB: Line3D -> float * float` |
| `_.ClosestParameterXYZ` | `x: float * y: float * z: float -> float` |
| `Line3D.closestParameterXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.ClosestPoint` | `p: Pnt -> Pnt` |
| `Line3D.closestPoint` | `p: Pnt -> ln: Line3D -> Pnt` |
| `_.ClosestPoints` | `lnB: Line3D -> Pnt * Pnt` |
| `Line3D.closestPoints` | `lnA: Line3D -> lnB: Line3D -> Pnt * Pnt` |
| `_.DistanceRayPoint` | `p: Pnt -> float` |
| `Line3D.distanceRayPoint` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceRayPointSq` | `p: Pnt -> float` |
| `Line3D.distanceRayPointSq` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceRayXYZ` | `x: float * y: float * z: float -> float` |
| `Line3D.distanceRayXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.DistanceRayXYZSq` | `x: float * y: float * z: float -> float` |
| `Line3D.distanceRayXYZSq` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.DistanceToPnt` | `p: Pnt -> float` |
| `Line3D.distanceToPnt` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceToPntSq` | `p: Pnt -> float` |
| `Line3D.distanceToPntSq` | `p: Pnt -> ln: Line3D -> float` |
| `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `Line3D.distanceToXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.DistanceToXYZSq` | `x: float * y: float * z: float -> float` |
| `Line3D.distanceToXYZSq` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.End` | `Pnt` |
| `_.EvaluateAt` | `p: float -> Pnt` |
| `Line3D.evaluateAt` | `t: float -> ln: Line3D -> Pnt` |
| `_.Extend` | `distAtStart: float * distAtEnd: float -> Line3D` |
| `Line3D.extend` | `distAtStart: float -> distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendEnd` | `distAtEnd: float -> Line3D` |
| `Line3D.extendEnd` | `distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendEndRelative` | `relAtEnd: float -> Line3D` |
| `Line3D.extendEndRelative` | `relAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendRelative` | `relAtStart: float * relAtEnd: float -> Line3D` |
| `Line3D.extendRelative` | `relAtStart: float -> relAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ExtendStart` | `distAtStart: float -> Line3D` |
| `Line3D.extendStart` | `distAtStart: float -> ln: Line3D -> Line3D` |
| `_.ExtendStartRelative` | `relAtStart: float -> Line3D` |
| `Line3D.extendStartRelative` | `relAtStart: float -> ln: Line3D -> Line3D` |
| `_.From` | `Pnt` |
| `Line3D.from` | `l: Line3D -> Pnt` |
| `_.IsCoincidentAndOpposingToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` |
| `Line3D.areCoincidentAndOpposingFast` | `squaredParallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsCoincidentAndOrientedToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?minDotProduct: float -> bool` |
| `Line3D.areCoincidentAndOrientedFast` | `squaredParallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsCoincidentTo` | `other: Line3D * ?distanceTolerance: float * ?minTangent: float<tangent> -> bool` |
| `Line3D.areCoincident` | `distanceTolerance: float -> minTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsCoincidentToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float -> bool` |
| `Line3D.areCoincidentFast` | `squaredParallelogramAreaTolerance: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsHorizontal` | `bool` |
| `Line3D.isHorizontal` | `l: Line3D -> bool` |
| `_.IsParallelAndOpposingToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` |
| `Line3D.areParallelAndOpposingFast` | `squaredParallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Line3D * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vec * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVec * ?minTangent: float<tangent> -> bool` |
| `Line3D.areParallelAndOriented` | `minTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.isParallelAndOrientedToUnitVec` | `minTangent: float<tangent> -> other: UnitVec -> ln: Line3D -> bool` |
| `Line3D.isParallelAndOrientedToVec` | `minTangent: float<tangent> -> other: Vec -> ln: Line3D -> bool` |
| `_.IsParallelAndOrientedToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float * ?minDotProduct: float -> bool` |
| `Line3D.areParallelAndOrientedFast` | `squaredParallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsParallelTo` | `other: Line3D * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelTo` | `other: Vec * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelTo` | `other: UnitVec * ?minTangent: float<tangent> -> bool` |
| `Line3D.areParallel` | `minTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.isParallelToUnitVec` | `minTangent: float<tangent> -> other: UnitVec -> ln: Line3D -> bool` |
| `Line3D.isParallelToVec` | `minTangent: float<tangent> -> other: Vec -> ln: Line3D -> bool` |
| `_.IsParallelToFast` | `other: Line3D * ?squaredParallelogramAreaTolerance: float -> bool` |
| `Line3D.areParallelFast` | `squaredParallelogramAreaTolerance: float -> lnA: Line3D -> lnB: Line3D -> bool` |
| `_.IsPerpendicularTo` | `other: Line3D * ?maxTangent: float<tangent> -> bool` |
| `_.IsPerpendicularTo` | `other: Vec * ?maxTangent: float<tangent> -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVec * ?maxTangent: float<tangent> -> bool` |
| `Line3D.arePerpendicular` | `maxTangent: float<tangent> -> lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.isPerpendicularToUnitVec` | `maxTangent: float<tangent> -> other: UnitVec -> ln: Line3D -> bool` |
| `Line3D.isPerpendicularToVec` | `maxTangent: float<tangent> -> other: Vec -> ln: Line3D -> bool` |
| `_.IsTiny` | `tol: float -> bool` |
| `Line3D.isTiny` | `tol: float -> l: Line3D -> bool` |
| `_.IsTinySq` | `tol: float -> bool` |
| `Line3D.isTinySq` | `tol: float -> l: Line3D -> bool` |
| `_.IsVertical` | `bool` |
| `Line3D.isVertical` | `l: Line3D -> bool` |
| `_.IsXAligned` | `bool` |
| `Line3D.isXAligned` | `l: Line3D -> bool` |
| `_.IsYAligned` | `bool` |
| `Line3D.isYAligned` | `l: Line3D -> bool` |
| `_.IsZAligned` | `bool` |
| `Line3D.isZAligned` | `l: Line3D -> bool` |
| `_.IsZeroLength` | `bool` |
| `Line3D.isZeroLength` | `l: Line3D -> bool` |
| `_.Length` | `float` |
| `Line3D.length` | `l: Line3D -> float` |
| `_.LengthFromParameter` | `t: float -> float` |
| `Line3D.lengthFromParameter` | `t: float -> ln: Line3D -> float` |
| `_.LengthSq` | `float` |
| `Line3D.lengthSq` | `l: Line3D -> float` |
| `_.LengthTillParameter` | `p: float -> float` |
| `Line3D.lengthTillParameter` | `p: float -> ln: Line3D -> float` |
| `_.MatchesOrientation` | `otherLn: Line3D -> bool` |
| `_.MatchesOrientation` | `v: Vec -> bool` |
| `_.MatchesOrientation` | `v: UnitVec -> bool` |
| `Line3D.matchesOrientation` | `l: Line3D -> ln: Line3D -> bool` |
| `_.MatchesOrientation45` | `l: Line3D -> bool` |
| `Line3D.matchesOrientation45` | `l: Line3D -> ln: Line3D -> bool` |
| `_.Mid` | `Pnt` |
| `Line3D.mid` | `ln: Line3D -> Pnt` |
| `_.Move` | `v: Vec -> Line3D` |
| `Line3D.move` | `v: Vec -> ln: Line3D -> Line3D` |
| `_.MoveX` | `distance: float -> Line3D` |
| `Line3D.moveX` | `distance: float -> ln: Line3D -> Line3D` |
| `_.MoveY` | `distance: float -> Line3D` |
| `Line3D.moveY` | `distance: float -> ln: Line3D -> Line3D` |
| `_.MoveZ` | `distance: float -> Line3D` |
| `Line3D.moveZ` | `distance: float -> ln: Line3D -> Line3D` |
| `_.RayClosestParameter` | `p: Pnt -> float` |
| `Line3D.rayClosestParameter` | `p: Pnt -> ln: Line3D -> float` |
| `_.RayClosestParameters` | `lnB: Line3D -> float * float` |
| `Line3D.rayClosestParameters` | `lnA: Line3D -> lnB: Line3D -> float * float` |
| `_.RayClosestParameterXYZ` | `x: float * y: float * z: float -> float` |
| `Line3D.rayClosestParameterXYZ` | `x: float -> y: float -> z: float -> ln: Line3D -> float` |
| `_.RayClosestPoint` | `p: Pnt -> Pnt` |
| `Line3D.rayClosestPoint` | `p: Pnt -> ln: Line3D -> Pnt` |
| `_.RayClosestPoints` | `lnB: Line3D -> Pnt * Pnt` |
| `Line3D.rayClosestPoints` | `lnA: Line3D -> lnB: Line3D -> Pnt * Pnt` |
| `_.Reversed` | `Line3D` |
| `Line3D.reversed` | `ln: Line3D -> Line3D` |
| `_.Rotate` | `q: Quaternion -> Line3D` |
| `Line3D.rotate` | `q: Quaternion -> ln: Line3D -> Line3D` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Line3D` |
| `Line3D.rotateAround` | `cen: Pnt -> q: Quaternion -> ln: Line3D -> Line3D` |
| `_.Scale` | `factor: float -> Line3D` |
| `Line3D.scale` | `factor: float -> ln: Line3D -> Line3D` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> Line3D` |
| `Line3D.scaleOn` | `cen: Pnt -> factor: float -> ln: Line3D -> Line3D` |
| `_.Shrink` | `distAtStart: float * distAtEnd: float -> Line3D` |
| `Line3D.shrink` | `distAtStart: float -> distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ShrinkEnd` | `distAtEnd: float -> Line3D` |
| `Line3D.shrinkEnd` | `distAtEnd: float -> ln: Line3D -> Line3D` |
| `_.ShrinkStart` | `distAtStart: float -> Line3D` |
| `Line3D.shrinkStart` | `distAtStart: float -> ln: Line3D -> Line3D` |
| `_.Start` | `Pnt` |
| `Line3D.start` | `l: Line3D -> Pnt` |
| `_.SubLine` | `start: float * endParameter: float -> Line3D` |
| `Line3D.subLine` | `start: float -> endParameter: float -> ln: Line3D -> Line3D` |
| `_.To` | `Pnt` |
| `_.ToString` | `unit -> string` |
| `_.Transform` | `m: Matrix -> Line3D` |
| `Line3D.transform` | `m: Matrix -> ln: Line3D -> Line3D` |
| `_.TransformRigid` | `m: RigidMatrix -> Line3D` |
| `Line3D.transformRigid` | `m: RigidMatrix -> ln: Line3D -> Line3D` |
| `_.TryRayClosestParameters` | `lnB: Line3D -> (float * float) voption` |
| `Line3D.tryRayClosestParameters` | `lnA: Line3D -> lnB: Line3D -> (float * float) voption` |
| `_.TryRayClosestPoints` | `lnB: Line3D -> (Pnt * Pnt) voption` |
| `Line3D.tryRayClosestPoints` | `lnA: Line3D -> lnB: Line3D -> (Pnt * Pnt) voption` |
| `_.UnitTangent` | `UnitVec` |
| `Line3D.unitTangent` | `ln: Line3D -> UnitVec` |
| `_.Vector` | `Vec` |
| `Line3D.vector` | `ln: Line3D -> Vec` |
| `_.VectorX` | `float` |
| `Line3D.vectorX` | `ln: Line3D -> float` |
| `_.VectorY` | `float` |
| `Line3D.vectorY` | `ln: Line3D -> float` |
| `_.VectorZ` | `float` |
| `Line3D.vectorZ` | `ln: Line3D -> float` |
| **Other static members** | |
| `Line3D.areNotParallel` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.create` | `start: Pnt -> finish: Pnt -> Line3D` |
| `Line3D.createFromLine2D` | `ln: Line2D -> Line3D` |
| `Line3D.createFromLine2DWithZ` | `zLevel: float -> ln: Line2D -> Line3D` |
| `Line3D.createFromPntAndVec` | `p: Pnt -> v: Vec -> Line3D` |
| `Line3D.createFromVec` | `v: Vec -> Line3D` |
| `Line3D.distanceToLine` | `lnA: Line3D -> lnB: Line3D -> float` |
| `Line3D.distanceToLineSq` | `lnA: Line3D -> lnB: Line3D -> float` |
| `Line3D.divide` | `segments: int -> ln: Line3D -> Pnt array` |
| `Line3D.divideEvery` | `dist: float -> l: Line3D -> ResizeArray<Pnt>` |
| `Line3D.divideInsideEvery` | `dist: float -> l: Line3D -> ResizeArray<Pnt>` |
| `Line3D.divideMaxLength` | `maxSegmentLength: float -> ln: Line3D -> Pnt array` |
| `Line3D.divideMinLength` | `minSegmentLength: float -> ln: Line3D -> Pnt array` |
| `Line3D.doIntersect` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.doIntersectOrOverlap` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.doRaysIntersect` | `lnA: Line3D -> lnB: Line3D -> bool` |
| `Line3D.end'` | `l: Line3D -> Pnt` |
| `Line3D.equalsExact` | `a: Line3D -> b: Line3D -> bool` |
| `Line3D.equalsWithin` | `tol: float -> a: Line3D -> b: Line3D -> bool` |
| `Line3D.fromX` | `l: Line3D -> float` |
| `Line3D.fromY` | `l: Line3D -> float` |
| `Line3D.fromZ` | `l: Line3D -> float` |
| `Line3D.intersectCone` | `coneRadius: float -> coneBaseZ: float -> coneTipZ: float -> ray: Line3D -> float * float` |
| `Line3D.intersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt` |
| `Line3D.isTouchingEndOf` | `squareTolerance: float -> a: Line3D -> b: Line3D -> bool` |
| `Line3D.lengthToPntOnLine` | `pnt: Pnt -> ln: Line3D -> float` |
| `Line3D.matchesOrientationUnitVec` | `v: UnitVec -> ln: Line3D -> bool` |
| `Line3D.matchesOrientationVec` | `v: Vec -> ln: Line3D -> bool` |
| `Line3D.matchOrientation` | `orientationToMatch: Line3D -> lineToFlip: Line3D -> Line3D` |
| `Line3D.matchUnitVecOrientation` | `orientationToMatch: UnitVec -> lineToFlip: Line3D -> Line3D` |
| `Line3D.matchVecOrientation` | `orientationToMatch: Vec -> lineToFlip: Line3D -> Line3D` |
| `Line3D.notEqualsWithin` | `tol: float -> a: Line3D -> b: Line3D -> bool` |
| `Line3D.offset` | `distHorizontal: float -> distNormal: float -> l: Line3D -> Line3D` |
| `Line3D.offsetXY` | `amount: float -> ln: Line3D -> Line3D` |
| `Line3D.pointAtDistance` | `dist: float -> ln: Line3D -> Pnt` |
| `Line3D.pointAtDistanceFromEnd` | `dist: float -> ln: Line3D -> Pnt` |
| `Line3D.projectOntoRay` | `rayToProjectOnto: Line3D -> lineToProject: Line3D -> Line3D` |
| `Line3D.projectOntoRayParameters` | `rayToProjectOnto: Line3D -> lineToProject: Line3D -> float * float` |
| `Line3D.rotateOnZ` | `r: Rotation2D -> ln: Line3D -> Line3D` |
| `Line3D.rotateOnZAround` | `cen: Pnt -> r: Rotation2D -> ln: Line3D -> Line3D` |
| `Line3D.split` | `gap: float -> segments: int -> ln: Line3D -> Line3D array` |
| `Line3D.splitMaxLength` | `gap: float -> maxSegmentLength: float -> ln: Line3D -> Line3D array` |
| `Line3D.splitMinLength` | `gap: float -> minSegmentLength: float -> ln: Line3D -> Line3D array` |
| `Line3D.to'` | `l: Line3D -> Pnt` |
| `Line3D.toLine2D` | `ln: Line3D -> Line2D` |
| `Line3D.toX` | `l: Line3D -> float` |
| `Line3D.toY` | `l: Line3D -> float` |
| `Line3D.toZ` | `l: Line3D -> float` |
| `Line3D.tryGetOverlap` | `lnA: Line3D -> lnB: Line3D -> (float * float) voption` |
| `Line3D.tryIntersect` | `lnA: Line3D -> lnB: Line3D -> Pnt voption` |
| `Line3D.tryIntersectCone` | `coneRadius: float -> coneBaseZ: float -> coneTipZ: float -> ray: Line3D -> (float * float) voption` |
| `Line3D.tryIntersectOrOverlap` | `lnA: Line3D -> lnB: Line3D -> Pnt voption` |
| `Line3D.tryIntersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `Line3D.tryProjectOntoLine` | `onToLine: Line3D -> lineToProject: Line3D -> Line3D voption` |
| `Line3D.tryProjectOntoLineParameters` | `onToLine: Line3D -> lineToProject: Line3D -> (float * float) voption` |
| `Line3D.withEnd` | `pnt: Pnt -> ln: Line3D -> Line3D` |
| `Line3D.withFrom` | `pnt: Pnt -> ln: Line3D -> Line3D` |
| `Line3D.withLengthFromMid` | `len: float -> ln: Line3D -> Line3D` |
| `Line3D.withLengthFromStart` | `len: float -> ln: Line3D -> Line3D` |
| `Line3D.withLengthToEnd` | `len: float -> ln: Line3D -> Line3D` |
| `Line3D.withStart` | `pnt: Pnt -> ln: Line3D -> Line3D` |
| `Line3D.withTo` | `pnt: Pnt -> ln: Line3D -> Line3D` |

## XLine3D.XCone

| XCone | Signature |
|:--|:--|
| `NoIntersection` | `XCone` |
| `Intersecting` | `float * float -> XCone` |
| `IntersectingOne` | `float -> XCone` |
| `Touching` | `float -> XCone` |
| `ThroughTip` | `float -> XCone` |
| `LineOnCone` | `tipParam: float * onConeTowardsPositiveT: bool -> XCone` |

## XLine3D.XRayParam

| XRayParam | Signature |
|:--|:--|
| `SkewOrX` | `twoParams: float * float -> XRayParam` |
| `Parallel` | `XRayParam` |
| `TooShortA` | `XRayParam` |
| `TooShortB` | `XRayParam` |
| `TooShortBoth` | `XRayParam` |

## XLine3D.XRay

| XRay | Signature |
|:--|:--|
| `Intersect` | `xPnt: Pnt -> XRay` |
| `Skew` | `closestPntA: Pnt * closestPntB: Pnt * squareDist: float -> XRay` |
| `Parallel` | `XRay` |
| `TooShortA` | `XRay` |
| `TooShortB` | `XRay` |
| `TooShortBoth` | `XRay` |

## XLine3D.XParam

| XParam | Signature |
|:--|:--|
| `Intersect` | `twoParams: float * float -> XParam` |
| `Skew` | `paramA: float * paramB: float * squareDist: float -> XParam` |
| `Apart` | `XParam` |
| `Parallel` | `XParam` |
| `TooShortA` | `XParam` |
| `TooShortB` | `XParam` |
| `TooShortBoth` | `XParam` |

## XLine3D.XPnt

| XPnt | Signature |
|:--|:--|
| `Intersect` | `xPnt: Pnt -> XPnt` |
| `Skew` | `closestPntA: Pnt * closestPntB: Pnt * squareDist: float -> XPnt` |
| `Apart` | `XPnt` |
| `Parallel` | `XPnt` |
| `TooShortA` | `XPnt` |
| `TooShortB` | `XPnt` |
| `TooShortBoth` | `XPnt` |

## XLine3D.ClParams

| ClParams | Signature |
|:--|:--|
| `Intersect` | `paramA: float * paramB: float -> ClParams` |
| `Skew` | `paramA: float * paramB: float * squareDist: float -> ClParams` |
| `Parallel` | `paramA: float * paramB: float -> ClParams` |
| `Apart` | `paramA: float * paramB: float * squareDist: float -> ClParams` |
| `TooShortA` | `ClParams` |
| `TooShortB` | `ClParams` |
| `TooShortBoth` | `ClParams` |

## XLine3D.ClPnts

| ClPnts | Signature |
|:--|:--|
| `Intersect` | `pnt: Pnt -> ClPnts` |
| `Skew` | `pntA: Pnt * pntB: Pnt * squareDist: float -> ClPnts` |
| `Parallel` | `pntA: Pnt * pntB: Pnt -> ClPnts` |
| `Apart` | `pntA: Pnt * pntB: Pnt * squareDist: float -> ClPnts` |
| `TooShortA` | `ClPnts` |
| `TooShortB` | `ClPnts` |
| `TooShortBoth` | `ClPnts` |

## XLine3D.XEnds

| XEnds | Signature |
|:--|:--|
| `NotTouching` | `XEnds` |
| `StartA_StartB` | `XEnds` |
| `EndA_EndB` | `XEnds` |
| `EndA_StartB` | `XEnds` |
| `StartA_EndB` | `XEnds` |
| `Identical` | `XEnds` |
| `IdenticalFlipped` | `XEnds` |

## module XLineXYZ

| XLineXYZ | Signature |
|:--|:--|
| `XLineXYZ.classifyClosestParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tangent: float<tangent> * tooShortTolerance: float -> ClParams` |
| `XLineXYZ.classifyClosestPoints` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tangent: float<tangent> * tooShortTolerance: float -> ClPnts` |
| `XLineXYZ.classifyIntersection` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> XPnt` |
| `XLineXYZ.classifyIntersectionParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> XParam` |
| `XLineXYZ.classifyRayClosestParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tangent: float<tangent> * tooShortTolerance: float -> XRayParam` |
| `XLineXYZ.classifyRayIntersection` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> XRay` |
| `XLineXYZ.closestParameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float * float` |
| `XLineXYZ.distanceSq` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float` |
| `XLineXYZ.doIntersect` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> bool` |
| `XLineXYZ.doOverlap` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * tolerance: float -> bool` |
| `XLineXYZ.doRaysIntersect` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float -> bool` |
| `XLineXYZ.intersectRays` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> Pnt` |
| `XLineXYZ.isWithinRanges` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float -> bool` |
| `XLineXYZ.parameterA` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float` |
| `XLineXYZ.parameters` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float * float` |
| `XLineXYZ.tryClosestParameterRayA` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> float voption` |
| `XLineXYZ.tryClosestPntRayA` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float -> Pnt voption` |
| `XLineXYZ.tryIntersect` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> Pnt voption` |
| `XLineXYZ.tryIntersectRays` | `pAx: float * pAy: float * pAz: float * pBx: float * pBy: float * pBz: float * vAx: float * vAy: float * vAz: float * vBx: float * vBy: float * vBz: float * maxSkewDistance: float * tangent: float<tangent> * tooShortTolerance: float -> Pnt voption` |

## XLine3D

| XLine3D | Signature |
|:--|:--|
| `XLine3D.classifyClosestParameters` | `lineA: Line3D -> lineB: Line3D -> ClParams` |
| `XLine3D.classifyClosestParametersCustom` | `lineA: Line3D * lineB: Line3D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClParams` |
| `XLine3D.classifyClosestPoints` | `lineA: Line3D -> lineB: Line3D -> ClPnts` |
| `XLine3D.classifyClosestPointsCustom` | `lineA: Line3D * lineB: Line3D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClPnts` |
| `XLine3D.classifyConeIntersection` | `coneRadius: float -> coneBaseZ: float -> coneTipZ: float -> ray: Line3D -> XCone` |
| `XLine3D.classifyEndsTouching` | `a: Line3D -> b: Line3D -> XEnds` |
| `XLine3D.classifyEndsTouchingWithin` | `tolerance: float -> a: Line3D -> b: Line3D -> XEnds` |
| `XLine3D.classifyIntersection` | `lineA: Line3D -> lineB: Line3D -> XPnt` |
| `XLine3D.classifyIntersectionCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> XPnt` |
| `XLine3D.classifyIntersectionParameters` | `lnA: Line3D -> lnB: Line3D -> XParam` |
| `XLine3D.classifyIntersectionParametersCustom` | `lnA: Line3D * lnB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> XParam` |
| `XLine3D.classifyRayClosestParameters` | `lineA: Line3D -> lineB: Line3D -> XRayParam` |
| `XLine3D.classifyRayClosestParametersCustom` | `lineA: Line3D * lineB: Line3D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRayParam` |
| `XLine3D.classifyRayIntersection` | `lineA: Line3D -> lineB: Line3D -> XRay` |
| `XLine3D.classifyRayIntersectionCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRay` |
| `XLine3D.closestParameters` | `lineA: Line3D -> lineB: Line3D -> float * float` |
| `XLine3D.distanceSq` | `lineA: Line3D -> lineB: Line3D -> float` |
| `XLine3D.doIntersect` | `lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine3D.doIntersectCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> bool` |
| `XLine3D.doOverlap` | `lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine3D.doOverlapWithin` | `tolerance: float -> lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine3D.doRaysIntersect` | `lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine3D.doRaysIntersectWithin` | `maxSkewDistance: float -> lineA: Line3D -> lineB: Line3D -> bool` |
| `XLine3D.intersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt` |
| `XLine3D.isWithinRanges` | `maxSkewDistance: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float * lineA: Line3D * lineB: Line3D -> bool` |
| `XLine3D.parameterA` | `lineA: Line3D -> lineB: Line3D -> float` |
| `XLine3D.parameters` | `lineA: Line3D -> lineB: Line3D -> float * float` |
| `XLine3D.tryClosestParameterRayA` | `lineA: Line3D -> lineB: Line3D -> float voption` |
| `XLine3D.tryClosestPntRayA` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `XLine3D.tryIntersect` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `XLine3D.tryIntersectCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> Pnt voption` |
| `XLine3D.tryIntersectRays` | `lineA: Line3D -> lineB: Line3D -> Pnt voption` |
| `XLine3D.tryIntersectRaysCustom` | `lineA: Line3D * lineB: Line3D * ?maxSkewDistance: float * ?tangent: float<tangent> * ?tooShortTolerance: float -> Pnt voption` |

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

## Rect3D

| Rect3D | Signature |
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
| `_.Area` | `float` |
| `Rect3D.area` | `r: Rect3D -> float` |
| `_.AsFSharpCode` | `string` |
| `Rect3D.asFSharpCode` | `r: Rect3D -> string` |
| `_.AsString` | `string` |
| `Rect3D.asString` | `r: Rect3D -> string` |
| `_.Center` | `Pnt` |
| `Rect3D.center` | `r: Rect3D -> Pnt` |
| `_.ClosestParameters` | `p: Pnt -> float * float` |
| `Rect3D.closestParameters` | `p: Pnt -> r: Rect3D -> float * float` |
| `_.ClosestPoint` | `p: Pnt -> Pnt` |
| `Rect3D.closestPoint` | `p: Pnt -> r: Rect3D -> Pnt` |
| `_.CountZeroSides` | `int` |
| `Rect3D.countZeroSides` | `r: Rect3D -> int` |
| `_.Diagonal` | `Vec` |
| `Rect3D.diagonal` | `r: Rect3D -> Vec` |
| `_.DiagonalLine` | `Line3D` |
| `Rect3D.diagonalLine` | `r: Rect3D -> Line3D` |
| `_.Edge01` | `Line3D` |
| `Rect3D.edge01` | `r: Rect3D -> Line3D` |
| `_.Edge03` | `Line3D` |
| `Rect3D.edge03` | `r: Rect3D -> Line3D` |
| `_.Edge10` | `Line3D` |
| `Rect3D.edge10` | `r: Rect3D -> Line3D` |
| `_.Edge12` | `Line3D` |
| `Rect3D.edge12` | `r: Rect3D -> Line3D` |
| `_.Edge21` | `Line3D` |
| `Rect3D.edge21` | `r: Rect3D -> Line3D` |
| `_.Edge23` | `Line3D` |
| `Rect3D.edge23` | `r: Rect3D -> Line3D` |
| `_.Edge30` | `Line3D` |
| `Rect3D.edge30` | `r: Rect3D -> Line3D` |
| `_.Edge32` | `Line3D` |
| `Rect3D.edge32` | `r: Rect3D -> Line3D` |
| `_.Edges` | `Line3D array` |
| `Rect3D.edges` | `r: Rect3D -> Line3D array` |
| `_.EdgeX` | `Line3D` |
| `Rect3D.edgeX` | `r: Rect3D -> Line3D` |
| `_.EdgeY` | `Line3D` |
| `Rect3D.edgeY` | `r: Rect3D -> Line3D` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float -> Pnt` |
| `Rect3D.evaluateAt` | `xParameter: float -> yParameter: float -> r: Rect3D -> Pnt` |
| `_.EvaluateDistance` | `xDistance: float * yDistance: float -> Pnt` |
| `Rect3D.evaluateDistance` | `xDistance: float -> yDistance: float -> r: Rect3D -> Pnt` |
| `_.FarCorner` | `Pnt` |
| `Rect3D.farCorner` | `r: Rect3D -> Pnt` |
| `_.FlipOnDiagonal02` | `Rect3D` |
| `Rect3D.flipOnDiagonal02` | `r: Rect3D -> Rect3D` |
| `_.FlipOnDiagonal13` | `Rect3D` |
| `Rect3D.flipOnDiagonal13` | `r: Rect3D -> Rect3D` |
| `_.FlipOnLocalX` | `Rect3D` |
| `Rect3D.flipOnLocalX` | `r: Rect3D -> Rect3D` |
| `_.FlipOnLocalY` | `Rect3D` |
| `Rect3D.flipOnLocalY` | `r: Rect3D -> Rect3D` |
| `_.GetEdge` | `i: int -> Line3D` |
| `Rect3D.getEdge` | `i: int -> r: Rect3D -> Line3D` |
| `_.HasArea` | `bool` |
| `Rect3D.hasArea` | `r: Rect3D -> bool` |
| `_.IsLine` | `bool` |
| `Rect3D.isLine` | `r: Rect3D -> bool` |
| `_.IsPoint` | `bool` |
| `Rect3D.isPoint` | `r: Rect3D -> bool` |
| `_.IsValid` | `bool` |
| `Rect3D.isValid` | `r: Rect3D -> bool` |
| `_.IsZero` | `bool` |
| `Rect3D.isZero` | `r: Rect3D -> bool` |
| `_.LongestEdge` | `float` |
| `Rect3D.longestEdge` | `r: Rect3D -> float` |
| `_.LongestEdgeSq` | `float` |
| `Rect3D.longestEdgeSq` | `r: Rect3D -> float` |
| `_.Move` | `v: Vec -> Rect3D` |
| `Rect3D.move` | `v: Vec -> r: Rect3D -> Rect3D` |
| `_.MoveX` | `distance: float -> Rect3D` |
| `Rect3D.moveX` | `distance: float -> r: Rect3D -> Rect3D` |
| `_.MoveY` | `distance: float -> Rect3D` |
| `Rect3D.moveY` | `distance: float -> r: Rect3D -> Rect3D` |
| `_.MoveZ` | `distance: float -> Rect3D` |
| `Rect3D.moveZ` | `distance: float -> r: Rect3D -> Rect3D` |
| `_.Normal` | `Vec` |
| `Rect3D.normal` | `r: Rect3D -> Vec` |
| `_.NormalUnit` | `UnitVec` |
| `Rect3D.normalUnit` | `r: Rect3D -> UnitVec` |
| `_.Origin` | `Pnt` |
| `Rect3D.origin` | `r: Rect3D -> Pnt` |
| `_.Plane` | `PPlane` |
| `Rect3D.plane` | `r: Rect3D -> PPlane` |
| `_.Pnt0` | `Pnt` |
| `Rect3D.pnt0` | `r: Rect3D -> Pnt` |
| `_.Pnt1` | `Pnt` |
| `Rect3D.pnt1` | `r: Rect3D -> Pnt` |
| `_.Pnt2` | `Pnt` |
| `Rect3D.pnt2` | `r: Rect3D -> Pnt` |
| `_.Pnt3` | `Pnt` |
| `Rect3D.pnt3` | `r: Rect3D -> Pnt` |
| `_.Points` | `Pnt array` |
| `Rect3D.points` | `r: Rect3D -> Pnt array` |
| `_.PointsLooped` | `Pnt array` |
| `Rect3D.pointsLooped` | `r: Rect3D -> Pnt array` |
| `_.PointsXYZ` | `ResizeArray<float>` |
| `Rect3D.pointsXYZ` | `r: Rect3D -> ResizeArray<float>` |
| `_.PointsXYZLooped` | `ResizeArray<float>` |
| `Rect3D.pointsXYZLooped` | `r: Rect3D -> ResizeArray<float>` |
| `_.Rotate` | `q: Quaternion -> Rect3D` |
| `Rect3D.rotate` | `q: Quaternion -> r: Rect3D -> Rect3D` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> Rect3D` |
| `Rect3D.rotateAround` | `cen: Pnt -> q: Quaternion -> r: Rect3D -> Rect3D` |
| `_.RotateOrientation180` | `Rect3D` |
| `Rect3D.rotateOrientation180` | `r: Rect3D -> Rect3D` |
| `_.RotateOrientation90CCW` | `Rect3D` |
| `Rect3D.rotateOrientation90CCW` | `r: Rect3D -> Rect3D` |
| `_.RotateOrientation90CW` | `Rect3D` |
| `Rect3D.rotateOrientation90CW` | `r: Rect3D -> Rect3D` |
| `_.Scale` | `factor: float -> Rect3D` |
| `Rect3D.scale` | `factor: float -> r: Rect3D -> Rect3D` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> Rect3D` |
| `Rect3D.scaleOn` | `cen: Pnt -> factor: float -> r: Rect3D -> Rect3D` |
| `_.ShortestEdge` | `float` |
| `Rect3D.shortestEdge` | `r: Rect3D -> float` |
| `_.ShortestEdgeSq` | `float` |
| `Rect3D.shortestEdgeSq` | `r: Rect3D -> float` |
| `_.SizeX` | `float` |
| `Rect3D.sizeX` | `r: Rect3D -> float` |
| `_.SizeXSq` | `float` |
| `Rect3D.sizeXSq` | `r: Rect3D -> float` |
| `_.SizeY` | `float` |
| `Rect3D.sizeY` | `r: Rect3D -> float` |
| `_.SizeYSq` | `float` |
| `Rect3D.sizeYSq` | `r: Rect3D -> float` |
| `_.ToString` | `unit -> string` |
| `_.TransformRigid` | `m: RigidMatrix -> Rect3D` |
| `Rect3D.transformRigid` | `m: RigidMatrix -> r: Rect3D -> Rect3D` |
| `_.XAxis` | `Vec` |
| `Rect3D.xAxis` | `r: Rect3D -> Vec` |
| `_.XAxisUnit` | `UnitVec` |
| `Rect3D.xAxisUnit` | `r: Rect3D -> UnitVec` |
| `_.XCorner` | `Pnt` |
| `Rect3D.xCorner` | `r: Rect3D -> Pnt` |
| `_.YAxis` | `Vec` |
| `Rect3D.yAxis` | `r: Rect3D -> Vec` |
| `_.YAxisUnit` | `UnitVec` |
| `Rect3D.yAxisUnit` | `r: Rect3D -> UnitVec` |
| `_.YCorner` | `Pnt` |
| `Rect3D.yCorner` | `r: Rect3D -> Pnt` |
| **Other static members** | |
| `Rect3D.createCenteredFromPlane` | `sizeX: float -> sizeY: float -> pl: PPlane -> Rect3D` |
| `Rect3D.createFrom3Points` | `origin: Pnt -> xPnt: Pnt -> yPnt: Pnt -> Rect3D` |
| `Rect3D.createFromBounds2D` | `minX: float * minY: float * maxX: float * maxY: float -> Rect3D` |
| `Rect3D.createFromPlane` | `sizeX: float -> sizeY: float -> pl: PPlane -> Rect3D` |
| `Rect3D.createFromVecs` | `x: Vec -> y: Vec -> origin: Pnt -> Rect3D` |
| `Rect3D.createFromVecsUnchecked` | `origin: Pnt * x: Vec * y: Vec -> Rect3D` |
| `Rect3D.createUnchecked` | `originX: float * originY: float * originZ: float * xAxisX: float * xAxisY: float * xAxisZ: float * yAxisX: float * yAxisY: float * yAxisZ: float -> Rect3D` |
| `Rect3D.equalsExact` | `a: Rect3D -> b: Rect3D -> bool` |
| `Rect3D.equalsWithin` | `tol: float -> a: Rect3D -> b: Rect3D -> bool` |
| `Rect3D.expand` | `dist: float -> r: Rect3D -> Rect3D` |
| `Rect3D.expandRelative` | `factor: float -> r: Rect3D -> Rect3D` |
| `Rect3D.expandRelativeXY` | `factorX: float -> factorY: float -> r: Rect3D -> Rect3D` |
| `Rect3D.expandXY` | `distX: float -> distY: float -> r: Rect3D -> Rect3D` |
| `Rect3D.fitToPoints` | `pts: IList<Pnt> -> refRect: Rect3D -> Rect3D` |
| `Rect3D.fitToPointsXYZ` | `xyzs: IList<float> -> refRect: Rect3D -> Rect3D` |
| `Rect3D.grid` | `xCount: int -> yCount: int -> rect: Rect3D -> Pnt array array` |
| `Rect3D.gridMaxLength` | `xMaxLen: float -> yMaxLen: float -> rect: Rect3D -> Pnt array array` |
| `Rect3D.gridMinLength` | `xMinLen: float -> yMinLen: float -> rect: Rect3D -> Pnt array array` |
| `Rect3D.intersectLine` | `ln: Line3D -> r: Rect3D -> Pnt` |
| `Rect3D.intersectRay` | `ln: Line3D -> r: Rect3D -> float` |
| `Rect3D.iterPointsCCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect3D.iterPointsCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect3D.iterPointsLoopedCCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect3D.iterPointsLoopedCW` | `action: (float -> float -> float -> unit) -> r: Rect3D -> unit` |
| `Rect3D.moveAlongLocalX` | `distX: float -> r: Rect3D -> Rect3D` |
| `Rect3D.moveAlongLocalY` | `distY: float -> r: Rect3D -> Rect3D` |
| `Rect3D.moveAlongLocalZ` | `distZ: float -> r: Rect3D -> Rect3D` |
| `Rect3D.notEqualsWithin` | `tol: float -> a: Rect3D -> b: Rect3D -> bool` |
| `Rect3D.offset` | `dist: float -> rect: Rect3D -> Rect3D` |
| `Rect3D.offsetCorner` | `rect: Rect3D * corner: int * xOffset: float * yOffset: float * xSize: float * ySize: float -> Rect3D` |
| `Rect3D.offsetEdge` | `rect: Rect3D * edgeIdx: int * offEdge: float * width: float * offStart: float * offEnd: float -> Rect3D` |
| `Rect3D.offsetVariable` | `dist: float array -> rect: Rect3D -> Rect3D` |
| `Rect3D.offsetZ` | `offsetDistance: float -> r: Rect3D -> Rect3D` |
| `Rect3D.subDivide` | `xCount: int -> yCount: int -> xGap: float -> yGap: float -> rect: Rect3D -> Rect3D array array` |
| `Rect3D.subDivideMaxLength` | `rect: Rect3D * xMaxLen: float * yMaxLen: float * xGap: float * yGap: float -> Rect3D array array` |
| `Rect3D.subDivideMinLength` | `rect: Rect3D * xMinLen: float * yMinLen: float * xGap: float * yGap: float -> Rect3D array array` |
| `Rect3D.tryCreateFrom3Points` | `origin: Pnt -> xPnt: Pnt -> yPnt: Pnt -> Rect3D voption` |
| `Rect3D.tryIntersectLine` | `ln: Line3D -> r: Rect3D -> Pnt voption` |
| `Rect3D.tryIntersectRay` | `ln: Line3D -> r: Rect3D -> float voption` |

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

## BBox

| BBox | Signature |
|:--|:--|
| `_.MinX` | `float` |
| `_.MinY` | `float` |
| `_.MinZ` | `float` |
| `_.MaxX` | `float` |
| `_.MaxY` | `float` |
| `_.MaxZ` | `float` |
| `_.AsBox` | `Box` |
| `BBox.asBox` | `b: BBox -> Box` |
| `_.AsBRect` | `BRect` |
| `BBox.asBRect` | `b: BBox -> BRect` |
| `_.AsFSharpCode` | `string` |
| `BBox.asFSharpCode` | `b: BBox -> string` |
| `_.AsString` | `string` |
| `BBox.asString` | `b: BBox -> string` |
| `_.BackFace` | `Rect3D` |
| `BBox.backFace` | `b: BBox -> Rect3D` |
| `_.BottomFace` | `Rect3D` |
| `BBox.bottomFace` | `b: BBox -> Rect3D` |
| `_.BottomPoints` | `Pnt array` |
| `BBox.bottomPoints` | `b: BBox -> Pnt array` |
| `_.BottomPointsLooped` | `Pnt array` |
| `BBox.bottomPointsLooped` | `b: BBox -> Pnt array` |
| `_.Center` | `Pnt` |
| `BBox.center` | `b: BBox -> Pnt` |
| `_.Contains` | `o: BBox -> bool` |
| `BBox.contains` | `boxInside: BBox -> surroundingBox: BBox -> bool` |
| `_.ContainsPnt` | `p: Pnt -> bool` |
| `BBox.containsPnt` | `pnt: Pnt -> box: BBox -> bool` |
| `_.ContainsXYZ` | `x: float * y: float * z: float -> bool` |
| `BBox.containsXYZ` | `x: float -> y: float -> z: float -> box: BBox -> bool` |
| `_.CountZeroSides` | `int` |
| `BBox.countZeroSides` | `b: BBox -> int` |
| `_.Diagonal` | `Vec` |
| `BBox.diagonal` | `b: BBox -> Vec` |
| `_.DoesIntersectPlane` | `pl: NPlane -> bool` |
| `BBox.doesIntersectPlane` | `pl: NPlane -> b: BBox -> bool` |
| `_.Edge01` | `Line3D` |
| `BBox.edge01` | `b: BBox -> Line3D` |
| `_.Edge03` | `Line3D` |
| `BBox.edge03` | `b: BBox -> Line3D` |
| `_.Edge04` | `Line3D` |
| `BBox.edge04` | `b: BBox -> Line3D` |
| `_.Edge10` | `Line3D` |
| `BBox.edge10` | `b: BBox -> Line3D` |
| `_.Edge12` | `Line3D` |
| `BBox.edge12` | `b: BBox -> Line3D` |
| `_.Edge15` | `Line3D` |
| `BBox.edge15` | `b: BBox -> Line3D` |
| `_.Edge21` | `Line3D` |
| `BBox.edge21` | `b: BBox -> Line3D` |
| `_.Edge23` | `Line3D` |
| `BBox.edge23` | `b: BBox -> Line3D` |
| `_.Edge26` | `Line3D` |
| `BBox.edge26` | `b: BBox -> Line3D` |
| `_.Edge30` | `Line3D` |
| `BBox.edge30` | `b: BBox -> Line3D` |
| `_.Edge32` | `Line3D` |
| `BBox.edge32` | `b: BBox -> Line3D` |
| `_.Edge37` | `Line3D` |
| `BBox.edge37` | `b: BBox -> Line3D` |
| `_.Edge40` | `Line3D` |
| `BBox.edge40` | `b: BBox -> Line3D` |
| `_.Edge45` | `Line3D` |
| `BBox.edge45` | `b: BBox -> Line3D` |
| `_.Edge47` | `Line3D` |
| `BBox.edge47` | `b: BBox -> Line3D` |
| `_.Edge51` | `Line3D` |
| `BBox.edge51` | `b: BBox -> Line3D` |
| `_.Edge54` | `Line3D` |
| `BBox.edge54` | `b: BBox -> Line3D` |
| `_.Edge56` | `Line3D` |
| `BBox.edge56` | `b: BBox -> Line3D` |
| `_.Edge62` | `Line3D` |
| `BBox.edge62` | `b: BBox -> Line3D` |
| `_.Edge65` | `Line3D` |
| `BBox.edge65` | `b: BBox -> Line3D` |
| `_.Edge67` | `Line3D` |
| `BBox.edge67` | `b: BBox -> Line3D` |
| `_.Edge73` | `Line3D` |
| `BBox.edge73` | `b: BBox -> Line3D` |
| `_.Edge74` | `Line3D` |
| `BBox.edge74` | `b: BBox -> Line3D` |
| `_.Edge76` | `Line3D` |
| `BBox.edge76` | `b: BBox -> Line3D` |
| `_.Edges` | `Line3D array` |
| `BBox.edges` | `b: BBox -> Line3D array` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float * zParameter: float -> Pnt` |
| `BBox.evaluateAt` | `xParameter: float -> yParameter: float -> zParameter: float -> b: BBox -> Pnt` |
| `_.Expand` | `dist: float -> BBox` |
| `BBox.expand` | `dist: float -> b: BBox -> BBox` |
| `_.ExpandClamped` | `dist: float -> BBox` |
| `BBox.expandClamped` | `dist: float -> b: BBox -> BBox` |
| `_.ExpandClampedXYZ` | `xDist: float * yDist: float * zDist: float -> BBox` |
| `BBox.expandClampedXYZ` | `xDist: float -> yDist: float -> zDist: float -> b: BBox -> BBox` |
| `_.ExpandXAxis` | `startDist: float * endDist: float -> BBox` |
| `BBox.expandXAxis` | `startDist: float -> endDist: float -> b: BBox -> BBox` |
| `_.ExpandXYZ` | `xDist: float * yDist: float * zDist: float -> BBox` |
| `BBox.expandXYZ` | `xDist: float -> yDist: float -> zDist: float -> b: BBox -> BBox` |
| `_.ExpandYAxis` | `startDist: float * endDist: float -> BBox` |
| `BBox.expandYAxis` | `startDist: float -> endDist: float -> b: BBox -> BBox` |
| `_.ExpandZAxis` | `startDist: float * endDist: float -> BBox` |
| `BBox.expandZAxis` | `startDist: float -> endDist: float -> b: BBox -> BBox` |
| `_.Faces` | `Rect3D array` |
| `BBox.faces` | `b: BBox -> Rect3D array` |
| `_.FrontFace` | `Rect3D` |
| `BBox.frontFace` | `b: BBox -> Rect3D` |
| `_.GetEdge` | `edgeIndex: int -> Line3D` |
| `BBox.getEdge` | `edgeIndex: int -> b: BBox -> Line3D` |
| `_.GetFace` | `faceIndex: int -> Rect3D` |
| `BBox.getFace` | `faceIndex: int -> b: BBox -> Rect3D` |
| `_.GetLine` | `startPointIndex: int * endPointIndex: int -> Line3D` |
| `BBox.getLine` | `startPointIndex: int -> endPointIndex: int -> b: BBox -> Line3D` |
| `_.GetPoint` | `pointIndex: int -> Pnt` |
| `BBox.getPoint` | `pointIndex: int -> b: BBox -> Pnt` |
| `_.HasVolume` | `bool` |
| `BBox.hasVolume` | `b: BBox -> bool` |
| `_.Intersection` | `a: BBox -> BBox` |
| `BBox.intersection` | `a: BBox -> b: BBox -> BBox` |
| `_.IntersectPlane` | `pl: NPlane -> ResizeArray<Pnt>` |
| `BBox.intersectPlane` | `pl: NPlane -> b: BBox -> ResizeArray<Pnt>` |
| `_.IntersectRay` | `ray: Line3D -> float * float` |
| `BBox.intersectRay` | `ray: Line3D -> b: BBox -> float * float` |
| `_.IsFlat` | `bool` |
| `BBox.isFlat` | `b: BBox -> bool` |
| `_.IsLine` | `bool` |
| `BBox.isLine` | `b: BBox -> bool` |
| `_.IsOverlapping` | `a: BBox -> bool` |
| `BBox.isOverlapping` | `a: BBox -> b: BBox -> bool` |
| `_.IsOverlappingOrClose` | `a: BBox * tolerance: float -> bool` |
| `BBox.isOverlappingOrClose` | `tolerance: float -> a: BBox -> b: BBox -> bool` |
| `_.IsPoint` | `bool` |
| `BBox.isPoint` | `b: BBox -> bool` |
| `_.IsTouching` | `other: BBox * ?tolerance: float -> bool` |
| `BBox.isTouching` | `tolerance: float -> other: BBox -> thisBox: BBox -> bool` |
| `_.IsValid` | `bool` |
| `BBox.isValid` | `b: BBox -> bool` |
| `_.IsZero` | `bool` |
| `BBox.isZero` | `b: BBox -> bool` |
| `_.LeftFace` | `Rect3D` |
| `BBox.leftFace` | `b: BBox -> Rect3D` |
| `_.LongestEdge` | `float` |
| `BBox.longestEdge` | `b: BBox -> float` |
| `_.MaxPnt` | `Pnt` |
| `BBox.maxPnt` | `b: BBox -> Pnt` |
| `_.MinPnt` | `Pnt` |
| `BBox.minPnt` | `b: BBox -> Pnt` |
| `_.Pnt0` | `Pnt` |
| `BBox.pnt0` | `b: BBox -> Pnt` |
| `_.Pnt1` | `Pnt` |
| `BBox.pnt1` | `b: BBox -> Pnt` |
| `_.Pnt2` | `Pnt` |
| `BBox.pnt2` | `b: BBox -> Pnt` |
| `_.Pnt3` | `Pnt` |
| `BBox.pnt3` | `b: BBox -> Pnt` |
| `_.Pnt4` | `Pnt` |
| `BBox.pnt4` | `b: BBox -> Pnt` |
| `_.Pnt5` | `Pnt` |
| `BBox.pnt5` | `b: BBox -> Pnt` |
| `_.Pnt6` | `Pnt` |
| `BBox.pnt6` | `b: BBox -> Pnt` |
| `_.Pnt7` | `Pnt` |
| `BBox.pnt7` | `b: BBox -> Pnt` |
| `_.Points` | `Pnt array` |
| `BBox.points` | `b: BBox -> Pnt array` |
| `_.RightFace` | `Rect3D` |
| `BBox.rightFace` | `b: BBox -> Rect3D` |
| `_.ShortestEdge` | `float` |
| `BBox.shortestEdge` | `b: BBox -> float` |
| `_.SizeX` | `float` |
| `BBox.sizeX` | `b: BBox -> float` |
| `_.SizeY` | `float` |
| `BBox.sizeY` | `b: BBox -> float` |
| `_.SizeZ` | `float` |
| `BBox.sizeZ` | `b: BBox -> float` |
| `_.TopFace` | `Rect3D` |
| `BBox.topFace` | `b: BBox -> Rect3D` |
| `_.TopPoints` | `Pnt array` |
| `BBox.topPoints` | `b: BBox -> Pnt array` |
| `_.TopPointsLooped` | `Pnt array` |
| `BBox.topPointsLooped` | `b: BBox -> Pnt array` |
| `_.ToString` | `unit -> string` |
| `_.TouchingSide` | `other: BBox * ?tolerance: float -> int` |
| `BBox.touchingSide` | `tolerance: float -> other: BBox -> thisBox: BBox -> int` |
| `_.TryIntersection` | `a: BBox -> BBox voption` |
| `BBox.tryIntersection` | `a: BBox -> b: BBox -> BBox voption` |
| `_.TryIntersectRay` | `ray: Line3D -> (float * float) voption` |
| `BBox.tryIntersectRay` | `ray: Line3D -> b: BBox -> (float * float) voption` |
| `_.Union` | `a: BBox -> BBox` |
| `BBox.union` | `a: BBox -> b: BBox -> BBox` |
| `_.UnionPnt` | `p: Pnt -> BBox` |
| `BBox.unionPnt` | `p: Pnt -> b: BBox -> BBox` |
| `_.Volume` | `float` |
| `BBox.volume` | `b: BBox -> float` |
| **Other static members** | |
| `BBox.create` | `a: Pnt -> b: Pnt -> BBox` |
| `BBox.createCentered` | `sizeX: float -> sizeY: float -> sizeZ: float -> center: Pnt -> BBox` |
| `BBox.createFromBox` | `b: Box -> BBox` |
| `BBox.createFromBRect` | `minZ: float -> maxZ: float -> r: BRect -> BBox` |
| `BBox.createFromIList` | `ps: IList<Pnt> -> BBox` |
| `BBox.createFromLine` | `l: Line3D -> BBox` |
| `BBox.createFromRect3D` | `r: Rect3D -> BBox` |
| `BBox.createFromSeq` | `ps: Pnt seq -> BBox` |
| `BBox.createUnchecked` | `minX: float * minY: float * minZ: float * maxX: float * maxY: float * maxZ: float -> BBox` |
| `BBox.createXYZ` | `ax: float * ay: float * az: float * bx: float * by: float * bz: float -> BBox` |
| `BBox.equalsExact` | `a: BBox -> b: BBox -> bool` |
| `BBox.equalsWithin` | `tol: float -> a: BBox -> b: BBox -> bool` |
| `BBox.expandRelative` | `factor: float -> b: BBox -> BBox` |
| `BBox.expandRelativeXYZ` | `factorX: float -> factorY: float -> factorZ: float -> b: BBox -> BBox` |
| `BBox.move` | `v: Vec -> b: BBox -> BBox` |
| `BBox.moveX` | `translation: float -> b: BBox -> BBox` |
| `BBox.moveY` | `translation: float -> b: BBox -> BBox` |
| `BBox.moveZ` | `translation: float -> b: BBox -> BBox` |
| `BBox.notEqualsWithin` | `tol: float -> a: BBox -> b: BBox -> bool` |
| `BBox.scale` | `factor: float -> b: BBox -> BBox` |

## Tria3D

| Tria3D | Signature |
|:--|:--|
| `Tria3D.area` | `a: Pnt -> b: Pnt -> c: Pnt -> float` |
| `Tria3D.areaDouble` | `a: Pnt -> b: Pnt -> c: Pnt -> float` |
| `Tria3D.intersectLine` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> Pnt` |
| `Tria3D.intersectRay` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> float` |
| `Tria3D.intersectRayXYZ` | `lnFromX: float * lnFromY: float * lnFromZ: float * lnToX: float * lnToY: float * lnToZ: float * ptAx: float * ptAy: float * ptAz: float * ptBx: float * ptBy: float * ptBz: float * ptCx: float * ptCy: float * ptCz: float -> float` |
| `Tria3D.intersectTriaVectorsWithRay` | `lnFromX: float * lnFromY: float * lnFromZ: float * dirX: float * dirY: float * dirZ: float * ptAx: float * ptAy: float * ptAz: float * e1x: float * e1y: float * e1z: float * e2x: float * e2y: float * e2z: float -> float` |
| `Tria3D.isLinear` | `a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria3D.isLinearFast` | `a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria3D.isLinearFastWithin` | `maxAreaParallelogram: float -> a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria3D.isLinearWithin` | `distanceTolerance: float -> a: Pnt -> b: Pnt -> c: Pnt -> bool` |
| `Tria3D.offset` | `dist: float -> a: Pnt -> b: Pnt -> c: Pnt -> Pnt * Pnt * Pnt` |
| `Tria3D.offsetPnt` | `dist: float -> prev: Pnt -> next: Pnt -> pntToOffset: Pnt -> Pnt` |
| `Tria3D.offsetPntVariable` | `distPrev: float -> distNext: float -> prev: Pnt -> next: Pnt -> pntToOffset: Pnt -> Pnt` |
| `Tria3D.tryIntersectLine` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> Pnt voption` |
| `Tria3D.tryIntersectRay` | `p1: Pnt -> p2: Pnt -> p3: Pnt -> line: Line3D -> float voption` |
| `Tria3D.tryIntersectRayXYZ` | `lnFromX: float * lnFromY: float * lnFromZ: float * lnToX: float * lnToY: float * lnToZ: float * ptAx: float * ptAy: float * ptAz: float * ptBx: float * ptBy: float * ptBz: float * ptCx: float * ptCy: float * ptCz: float -> float voption` |
| `Tria3D.tryIntersectTriaVectorsWithRay` | `lnFromX: float * lnFromY: float * lnFromZ: float * dirX: float * dirY: float * dirZ: float * ptAx: float * ptAy: float * ptAz: float * e1x: float * e1y: float * e1z: float * e2x: float * e2y: float * e2z: float -> float voption` |
| `Tria3D.tryOffsetPntVariable` | `distPrev: float -> distNext: float -> prev: Pnt -> next: Pnt -> pntToOffset: Pnt -> Pnt voption` |

## Points3D

| Points3D | Signature |
|:--|:--|
| `Points3D.center` | `pts: IList<Pnt> -> Pnt` |
| `Points3D.closestPoint` | `pnt: Pnt -> pts: IList<Pnt> -> Pnt` |
| `Points3D.closestPointIndex` | `pnt: Pnt -> pts: IList<Pnt> -> int` |
| `Points3D.closestPointsIndices` | `xs: IList<Pnt> -> ys: IList<Pnt> -> int * int` |
| `Points3D.minDistanceBetweenPointSets` | `xs: IList<Pnt> -> ys: IList<Pnt> -> float` |
| `Points3D.mostDistantPoint` | `checkAgainst: IList<Pnt> -> findPointFrom: IList<Pnt> -> Pnt` |
| `Points3D.mostDistantPointIndices` | `checkAgainst: IList<Pnt> -> findPointFrom: IList<Pnt> -> int * int` |
| `Points3D.normalOfPoints` | `pts: IList<Pnt> -> Vec` |

## module Offset3D

| Offset3D | Signature |
|:--|:--|
| `Offset3D.getOffsetDirections` | `xyzs: ResizeArray<float> * uvs: ResizeArray<float> * refNormal: UnitVec * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<OffsetDirection>` |
| `Offset3D.getSegmentUnitVectors` | `xyzs: ResizeArray<float> -> ResizeArray<float>` |
| `Offset3D.offset` | `distanceInPlane: float -> distancePerpendicular: float -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| `Offset3D.offsetByNormal` | `refNormal: UnitVec -> distanceInPlane: float -> distancePerpendicular: float -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| `Offset3D.offsetByNormalCustom` | `xyzs: ResizeArray<float> * distanceInPlane: float * distancePerpendicular: float * refNormal: UnitVec * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset3D.offsetCustom` | `xyzs: ResizeArray<float> * distanceInPlane: float * distancePerpendicular: float * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset3D.offsetVariable` | `distancesInPlane: IList<float> -> distancesPerpendicular: IList<float> -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| `Offset3D.offsetVariableByNormal` | `refNormal: UnitVec -> distancesInPlane: IList<float> -> distancesPerpendicular: IList<float> -> xyzs: ResizeArray<float> -> ResizeArray<float>` |
| `Offset3D.offsetVariableByNormalCustom` | `xyzs: ResizeArray<float> * distancesInPlane: IList<float> * distancesPerpendicular: IList<float> * refNormal: UnitVec * varDistParallelBehavior: VarDistParallel * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset3D.offsetVariableCustom` | `xyzs: ResizeArray<float> * distancesInPlane: IList<float> * distancesPerpendicular: IList<float> * varDistParallelBehavior: VarDistParallel * considerCollinearBelow: float<cosine> * failAtUTurnAbove: float<cosine> -> ResizeArray<float>` |
| `Offset3D.offsetVariableWithDirections` | `xyzs: ResizeArray<float> * uvs: ResizeArray<float> * dirs: ResizeArray<OffsetDirection> * distancesInPlane: IList<float> * distancesPerpendicular: IList<float> * varDistParallelBehavior: VarDistParallel * considerCollinearBelow: float<cosine> -> ResizeArray<float>` |
| `Offset3D.offsetWithDirections` | `xyzs: ResizeArray<float> * dirs: ResizeArray<OffsetDirection> * distanceInPlane: float * distancePerpendicular: float -> ResizeArray<float>` |
| `Offset3D.removeUTurns` | `xyzs: ResizeArray<float> * uvs: ResizeArray<float> * minCos: float<cosine> -> ResizeArray<float>` |
| `Offset3D.setOffCorner` | `res: ResizeArray<float> * x: float * y: float * z: float * distanceInPlane: float * distancePerpendicular: float * previousInPlane: UnitVec * nextInPlane: UnitVec * perpendicular: UnitVec * cosine: float -> unit` |

## Offset3D.VarDistParallel

| VarDistParallel | Signature |
|:--|:--|
| `Fail` | `VarDistParallel = 1` |
| `Skip` | `VarDistParallel = 2` |
| `Proportional` | `VarDistParallel = 3` |
| `Project` | `VarDistParallel = 4` |

## Offset3D.OffsetDirection

| OffsetDirection | Signature |
|:--|:--|
| `_.PreviousInPlane` | `UnitVec` |
| `_.NextInPlane` | `UnitVec` |
| `_.Perpendicular` | `UnitVec` |

## Polyline3D

| Polyline3D | Signature |
|:--|:--|
| `new` | `capacity: int -> Polyline3D` |
| `_.AddPoint` | `pnt: Pnt -> unit` |
| `Polyline3D.addPoint` | `pnt: Pnt -> p: Polyline3D -> unit` |
| `_.AddXYZ` | `x: float * y: float * z: float -> unit` |
| `Polyline3D.addXYZ` | `x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.AreaIn2D` | `float` |
| `Polyline3D.areaIn2D` | `pl: Polyline3D -> float` |
| `_.AsFSharpCode` | `string` |
| `Polyline3D.asFSharpCode` | `pl: Polyline3D -> string` |
| `_.AsPoints` | `ResizeArray<Pnt>` |
| `Polyline3D.asPoints` | `p: Polyline3D -> ResizeArray<Pnt>` |
| `_.AsString` | `string` |
| `Polyline3D.asString` | `pl: Polyline3D -> string` |
| `_.AverageNormal` | `Vec` |
| `Polyline3D.averageNormal` | `pl: Polyline3D -> Vec` |
| `_.AveragePlane` | `?tolerance: float -> NPlane` |
| `Polyline3D.averagePlane` | `tolerance: float -> pl: Polyline3D -> NPlane` |
| `_.BoundingBox` | `BBox` |
| `Polyline3D.boundingBox` | `pl: Polyline3D -> BBox` |
| `_.Center` | `Pnt` |
| `Polyline3D.center` | `pl: Polyline3D -> Pnt` |
| `_.Clone` | `unit -> Polyline3D` |
| `Polyline3D.clone` | `pl: Polyline3D -> Polyline3D` |
| `_.Close` | `?toleranceForAddingPoint: float -> unit` |
| `Polyline3D.close` | `toleranceForAddingPoint: float -> pl: Polyline3D -> Polyline3D` |
| `_.ClosestParameter` | `p: Pnt -> float` |
| `Polyline3D.closestParameter` | `pnt: Pnt -> pl: Polyline3D -> float` |
| `_.ClosestParameterXYZ` | `x: float * y: float * z: float -> float` |
| `Polyline3D.closestParameterXYZ` | `x: float -> y: float -> z: float -> pl: Polyline3D -> float` |
| `_.ClosestPoint` | `p: Pnt -> Pnt` |
| `Polyline3D.closestPoint` | `pnt: Pnt -> pl: Polyline3D -> Pnt` |
| `_.ClosestPointIndex` | `p: Pnt -> int` |
| `Polyline3D.closestPointIndex` | `pnt: Pnt -> pl: Polyline3D -> int` |
| `_.DistanceToPnt` | `p: Pnt -> float` |
| `Polyline3D.distanceToPnt` | `pnt: Pnt -> pl: Polyline3D -> float` |
| `_.DistanceToXYZ` | `x: float * y: float * z: float -> float` |
| `Polyline3D.distanceToXYZ` | `x: float -> y: float -> z: float -> pl: Polyline3D -> float` |
| `_.Duplicate` | `unit -> Polyline3D` |
| `Polyline3D.duplicate` | `pl: Polyline3D -> Polyline3D` |
| `_.End` | `Pnt with get, set` |
| `_.EnsureClockwiseIn2D` | `unit -> unit` |
| `Polyline3D.ensureClockwiseIn2D` | `pl: Polyline3D -> Polyline3D` |
| `_.EnsureCounterClockwiseIn2D` | `unit -> unit` |
| `Polyline3D.ensureCounterClockwiseIn2D` | `pl: Polyline3D -> Polyline3D` |
| `_.EvaluateAt` | `t: float -> Pnt` |
| `Polyline3D.evaluateAt` | `t: float -> pl: Polyline3D -> Pnt` |
| `_.FirstPoint` | `Pnt with get, set` |
| `Polyline3D.firstPoint` | `pl: Polyline3D -> Pnt` |
| `_.FirstSegment` | `Line3D` |
| `Polyline3D.firstSegment` | `pl: Polyline3D -> Line3D` |
| `_.GetPoint` | `pointIndex: int -> Pnt` |
| `Polyline3D.getPoint` | `pointIndex: int -> p: Polyline3D -> Pnt` |
| `_.GetSegment` | `i: int -> Line3D` |
| `Polyline3D.getSegment` | `i: int -> pl: Polyline3D -> Line3D` |
| `_.GetX` | `pointIndex: int -> float` |
| `Polyline3D.getX` | `pointIndex: int -> p: Polyline3D -> float` |
| `_.GetY` | `pointIndex: int -> float` |
| `Polyline3D.getY` | `pointIndex: int -> p: Polyline3D -> float` |
| `_.GetZ` | `pointIndex: int -> float` |
| `Polyline3D.getZ` | `pointIndex: int -> p: Polyline3D -> float` |
| `_.IsAlmostClosed` | `tolerance: float -> bool` |
| `Polyline3D.isAlmostClosed` | `tolerance: float -> pl: Polyline3D -> bool` |
| `_.IsClockwiseIn2D` | `bool` |
| `Polyline3D.isClockwiseIn2D` | `pl: Polyline3D -> bool` |
| `_.IsClosed` | `bool` |
| `Polyline3D.isClosed` | `pl: Polyline3D -> bool` |
| `_.IsCounterClockwiseIn2D` | `bool` |
| `Polyline3D.isCounterClockwiseIn2D` | `pl: Polyline3D -> bool` |
| `_.IsPlanar` | `?tolerance: float -> bool` |
| `Polyline3D.isPlanar` | `tolerance: float -> pl: Polyline3D -> bool` |
| `_.LastPoint` | `Pnt with get, set` |
| `Polyline3D.lastPoint` | `pl: Polyline3D -> Pnt` |
| `_.LastSegment` | `Line3D` |
| `Polyline3D.lastSegment` | `pl: Polyline3D -> Line3D` |
| `_.Length` | `float` |
| `Polyline3D.length` | `p: Polyline3D -> float` |
| `_.Move` | `v: Vec -> unit` |
| `Polyline3D.move` | `v: Vec -> pl: Polyline3D -> Polyline3D` |
| `_.MovePoint` | `pointIndex: int * v: Vec -> unit` |
| `Polyline3D.movePoint` | `pointIndex: int -> v: Vec -> p: Polyline3D -> unit` |
| `_.MovePointPreservingClosure` | `pointIndex: int * v: Vec -> unit` |
| `Polyline3D.movePointPreservingClosure` | `pointIndex: int -> v: Vec -> p: Polyline3D -> unit` |
| `_.MoveX` | `distance: float -> unit` |
| `Polyline3D.moveX` | `distance: float -> pl: Polyline3D -> Polyline3D` |
| `_.MoveXYZ` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline3D.moveXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.MoveXYZPreservingClosure` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline3D.moveXYZPreservingClosure` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.MoveY` | `distance: float -> unit` |
| `Polyline3D.moveY` | `distance: float -> pl: Polyline3D -> Polyline3D` |
| `_.MoveZ` | `distance: float -> unit` |
| `Polyline3D.moveZ` | `distance: float -> pl: Polyline3D -> Polyline3D` |
| `_.PointCount` | `int` |
| `Polyline3D.pointCount` | `p: Polyline3D -> int` |
| `_.RemoveDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> unit` |
| `Polyline3D.removeDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> pl: Polyline3D -> Polyline3D` |
| `_.RemoveDuplicatePoints` | `distanceTolerance: float -> unit` |
| `Polyline3D.removeDuplicatePoints` | `distanceTolerance: float -> pl: Polyline3D -> Polyline3D` |
| `_.RemoveDuplicatePointsAndReport` | `distanceTolerance: float -> ResizeArray<Pnt>` |
| `Polyline3D.removeDuplicatePointsAndReport` | `distanceTolerance: float -> pl: Polyline3D -> Polyline3D * ResizeArray<Pnt>` |
| `_.RemoveDuplicatePointsFaithfully` | `distanceTolerance: float -> unit` |
| `Polyline3D.removeDuplicatePointsFaithfully` | `distanceTolerance: float -> pl: Polyline3D -> Polyline3D` |
| `_.RemoveUTurns` | `minCos: float<cosine> -> unit` |
| `Polyline3D.removeUTurns` | `minCos: float<cosine> -> polyLine: Polyline3D -> Polyline3D` |
| `_.RemoveUTurnsDeeply` | `minCos: float<cosine> -> unit` |
| `Polyline3D.removeUTurnsDeeply` | `minCos: float<cosine> -> polyLine: Polyline3D -> Polyline3D` |
| `_.Reverse` | `unit -> unit` |
| `Polyline3D.reverse` | `p: Polyline3D -> Polyline3D` |
| `_.Rotate` | `q: Quaternion -> unit` |
| `Polyline3D.rotate` | `q: Quaternion -> pl: Polyline3D -> Polyline3D` |
| `_.RotateAround` | `cen: Pnt -> q: Quaternion -> unit` |
| `Polyline3D.rotateAround` | `cen: Pnt -> q: Quaternion -> pl: Polyline3D -> Polyline3D` |
| `_.RotateOnZ` | `r: Rotation2D -> unit` |
| `Polyline3D.rotateOnZ` | `r: Rotation2D -> pl: Polyline3D -> Polyline3D` |
| `_.RotateOnZAround` | `cen: Pnt -> r: Rotation2D -> unit` |
| `Polyline3D.rotateOnZAround` | `cen: Pnt -> r: Rotation2D -> pl: Polyline3D -> Polyline3D` |
| `_.Scale` | `factor: float -> unit` |
| `Polyline3D.scale` | `factor: float -> pl: Polyline3D -> Polyline3D` |
| `_.ScaleOn` | `cen: Pnt -> factor: float -> unit` |
| `Polyline3D.scaleOn` | `cen: Pnt -> factor: float -> pl: Polyline3D -> Polyline3D` |
| `_.SecondLastPoint` | `Pnt with get, set` |
| `Polyline3D.secondLastPoint` | `pl: Polyline3D -> Pnt` |
| `_.SecondPoint` | `Pnt with get, set` |
| `Polyline3D.secondPoint` | `pl: Polyline3D -> Pnt` |
| `_.SegmentCount` | `int` |
| `Polyline3D.segmentCount` | `p: Polyline3D -> int` |
| `_.Segments` | `ResizeArray<Line3D>` |
| `Polyline3D.segments` | `pl: Polyline3D -> ResizeArray<Line3D>` |
| `_.SegmentVectors` | `ResizeArray<Vec>` |
| `Polyline3D.segmentVectors` | `pl: Polyline3D -> ResizeArray<Vec>` |
| `_.SegmentVectorsXYZ` | `ResizeArray<float>` |
| `Polyline3D.segmentVectorsXYZ` | `p: Polyline3D -> ResizeArray<float>` |
| `_.SetPoint` | `pointIndex: int * pnt: Pnt -> unit` |
| `Polyline3D.setPoint` | `pointIndex: int -> pnt: Pnt -> p: Polyline3D -> unit` |
| `_.SetPointPreservingClosure` | `pointIndex: int * pnt: Pnt -> unit` |
| `Polyline3D.setPointPreservingClosure` | `pointIndex: int -> pnt: Pnt -> p: Polyline3D -> unit` |
| `_.SetXYZ` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline3D.setXYZ` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.SetXYZPreservingClosure` | `pointIndex: int * x: float * y: float * z: float -> unit` |
| `Polyline3D.setXYZPreservingClosure` | `pointIndex: int -> x: float -> y: float -> z: float -> p: Polyline3D -> unit` |
| `_.SignedAreaIn2D` | `float` |
| `Polyline3D.signedAreaIn2D` | `pl: Polyline3D -> float` |
| `_.Start` | `Pnt with get, set` |
| `Polyline3D.start` | `pl: Polyline3D -> Pnt` |
| `_.ToString` | `unit -> string` |
| `_.Transform` | `m: Matrix -> unit` |
| `Polyline3D.transform` | `m: Matrix -> pl: Polyline3D -> Polyline3D` |
| `_.TransformRigid` | `m: RigidMatrix -> unit` |
| `Polyline3D.transformRigid` | `m: RigidMatrix -> pl: Polyline3D -> Polyline3D` |
| `_.TryAverageNormal` | `Vec voption` |
| `Polyline3D.tryAverageNormal` | `pl: Polyline3D -> Vec voption` |
| `_.TryAveragePlane` | `?tolerance: float -> NPlane voption` |
| `Polyline3D.tryAveragePlane` | `tolerance: float -> pl: Polyline3D -> NPlane voption` |
| `_.TryPlane` | `?tolerance: float -> NPlane voption` |
| `Polyline3D.tryPlane` | `tolerance: float -> pl: Polyline3D -> NPlane voption` |
| `_.XYZs` | `ResizeArray<float>` |
| `Polyline3D.xyzs` | `p: Polyline3D -> ResizeArray<float>` |
| **Other static members** | |
| `Polyline3D.createEmpty` | `capacity: int -> Polyline3D` |
| `Polyline3D.createFromMembersXY` | `xyObjs: ^T seq -> Polyline3D` |
| `Polyline3D.createFromMembersxy` | `xyObjs: ^T seq -> Polyline3D` |
| `Polyline3D.createFromMembersXYZ` | `xyzObjs: ^T seq -> Polyline3D` |
| `Polyline3D.createFromMembersxyz` | `xyzObjs: ^T seq -> Polyline3D` |
| `Polyline3D.createFromPoints` | `points: Pnt seq -> Polyline3D` |
| `Polyline3D.createFromRect3D` | `r: Rect3D -> Polyline3D` |
| `Polyline3D.createFromXYZs` | `xyzs: ResizeArray<float> -> Polyline3D` |
| `Polyline3D.end'` | `pl: Polyline3D -> Pnt` |
| `Polyline3D.equalsExact` | `pl1: Polyline3D -> pl2: Polyline3D -> bool` |
| `Polyline3D.equalsWithin` | `tol: float -> pl1: Polyline3D -> pl2: Polyline3D -> bool` |
| `Polyline3D.findAllSelfIntersections` | `pl: Polyline3D -> ResizeArray<Pnt * int * int>` |
| `Polyline3D.findAllSelfIntersectionsWithin` | `maxSkewDistance: float -> pl: Polyline3D -> ResizeArray<Pnt * int * int>` |
| `Polyline3D.iter` | `action: (float -> float -> float -> unit) -> pl: Polyline3D -> unit` |
| `Polyline3D.iteri` | `action: (int -> float -> float -> float -> unit) -> pl: Polyline3D -> unit` |
| `Polyline3D.iteriPnt` | `action: (int -> Pnt -> unit) -> pl: Polyline3D -> unit` |
| `Polyline3D.iterLineSegments` | `action: (Line3D -> unit) -> pl: Polyline3D -> unit` |
| `Polyline3D.iterPnt` | `action: (Pnt -> unit) -> pl: Polyline3D -> unit` |
| `Polyline3D.iterSegments` | `action: (float -> float -> float -> float -> float -> float -> unit) -> pl: Polyline3D -> unit` |
| `Polyline3D.map` | `mapping: (float -> float -> float -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline3D.mapi` | `mapping: (int -> float -> float -> float -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline3D.mapiPnt` | `mapping: (int -> Pnt -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline3D.mapPnt` | `mapping: (Pnt -> Pnt) -> pl: Polyline3D -> Polyline3D` |
| `Polyline3D.offset` | `inPlaneOffsetDistance: float -> perpendicularOffsetDistance: float -> polyLine: Polyline3D -> Polyline3D` |
| `Polyline3D.offsetByNormal` | `refNormal: UnitVec -> inPlaneOffsetDistance: float -> perpendicularOffsetDistance: float -> polyLine: Polyline3D -> Polyline3D` |
| `Polyline3D.offsetByNormalCustom` | `polyLine: Polyline3D * inPlaneOffsetDistance: float * perpendicularOffsetDistance: float * refNormal: UnitVec * ?loop: bool * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline3D.offsetCustom` | `polyLine: Polyline3D * inPlaneOffsetDistance: float * perpendicularOffsetDistance: float * ?loop: bool * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline3D.offsetVariable` | `inPlaneOffsetDistances: IList<float> -> perpendicularOffsetDistances: IList<float> -> polyLine: Polyline3D -> Polyline3D` |
| `Polyline3D.offsetVariableByNormal` | `refNormal: UnitVec -> inPlaneOffsetDistances: IList<float> -> perpendicularOffsetDistances: IList<float> -> polyLine: Polyline3D -> Polyline3D` |
| `Polyline3D.offsetVariableByNormalCustom` | `polyLine: Polyline3D * inPlaneOffsetDistances: IList<float> * perpendicularOffsetDistances: IList<float> * refNormal: UnitVec * ?loop: bool * ?varDistParallelBehavior: VarDistParallel * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline3D.offsetVariableCustom` | `polyLine: Polyline3D * inPlaneOffsetDistances: IList<float> * perpendicularOffsetDistances: IList<float> * ?loop: bool * ?varDistParallelBehavior: VarDistParallel * ?considerCollinearBelow: float<cosine> * ?failAtUTurnAbove: float<cosine> -> Polyline3D` |
| `Polyline3D.subPolyline` | `a: float -> b: float -> pl: Polyline3D -> Polyline3D` |
| `Polyline3D.tryFind` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> Pnt voption` |
| `Polyline3D.tryFindIndex` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> int voption` |
| `Polyline3D.tryFindLast` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> Pnt voption` |
| `Polyline3D.tryFindLastIndex` | `condition: (float -> float -> float -> bool) -> pl: Polyline3D -> int voption` |
| `Polyline3D.tryFindSelfIntersection` | `pl: Polyline3D -> (Pnt * int * int) voption` |
| `Polyline3D.tryFindSelfIntersectionWithin` | `maxSkewDistance: float -> pl: Polyline3D -> (Pnt * int * int) voption` |

## Topology3D

| Topology3D | Signature |
|:--|:--|
| `Topology3D.join` | `getLine: ('T -> Line3D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T>>` |
| `Topology3D.joinReversing` | `getLine: ('T -> Line3D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T * bool>>` |
| `Topology3D.sortToLoop` | `getLine: ('T -> Line3D) -> ts: ResizeArray<'T> -> unit` |
| `Topology3D.sortToLoopWithReversing` | `getLine: ('T -> Line3D) -> reverseInPlace: (int -> 'T -> unit) -> ts: ResizeArray<'T> -> unit` |
