# Euclid 2D API

All public 2D geometry types of Euclid, with their members and functions.
The general utilities and helper types are in [ApiTableGeneral.md](ApiTableGeneral.md). [ApiTableCompare2D-3D.md](https://github.com/goswinr/Euclid/blob/main/API-Table/ApiTableCompare2D-3D.md) lists 2D and 3D side by side.

- Instance members and fields start with `_.`, e.g. `_.DistanceTo`.
- Static members are qualified with their type name. They are listed right below their instance counterpart,
  also when its name differs, like `Vc.areParallel` below `_.IsParallelTo`.
  The static members without an instance counterpart follow at the end of each table.
- A property shows only its type. `with get, set` marks a property that can be set. `?name` marks an optional parameter.

Generated from the sources by `API-Table/ApiTable.fsx`. Do not edit by hand.

## Contents

- [Vc](#vc)
- [UnitVc](#unitvc)
- [Pt](#pt)
- [Rotation2D](#rotation2d)
- [Line2D](#line2d)
- [XLine2D.XRayParam](#xline2dxrayparam)
- [XLine2D.XRay](#xline2dxray)
- [XLine2D.XParam](#xline2dxparam)
- [XLine2D.XPt](#xline2dxpt)
- [XLine2D.ClParams](#xline2dclparams)
- [XLine2D.ClPts](#xline2dclpts)
- [XLine2D.XEnds](#xline2dxends)
- [module XLineXY](#module-xlinexy)
- [XLine2D](#xline2d)
- [Rect2D](#rect2d)
- [BRect](#brect)
- [Tria2D](#tria2d)
- [Points2D](#points2d)
- [module Offset2D](#module-offset2d)
- [Offset2D.UTurn](#offset2duturn)
- [Offset2D.VarDistParallel](#offset2dvardistparallel)
- [Polyline2D](#polyline2d)
- [Topology2D](#topology2d)
- [module Similarity2D](#module-similarity2d)
- [Similarity2D.GroupInsideObjectToCheck](#similarity2dgroupinsideobjecttocheck)
- [Similarity2D.ObjectToCheck](#similarity2dobjecttocheck)

## Vc

| Vc | Signature |
|:--|:--|
| `new` | `x: float * y: float -> Vc` |
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.AngleDiamondTo` | `b: Vc -> float` |
| `Vc.angleDiamond` | `a: Vc -> b: Vc -> float` |
| `_.AsFSharpCode` | `string` |
| `_.AsPnt` | `Pnt` |
| `Vc.asPnt` | `v: Vc -> Pnt` |
| `_.AsPt` | `Pt` |
| `Vc.asPt` | `v: Vc -> Pt` |
| `_.AsString` | `string` |
| `_.AsVec` | `Vec` |
| `Vc.asVec` | `v: Vc -> Vec` |
| `_.Cross` | `b: Vc -> float` |
| `_.Cross` | `b: UnitVc -> float` |
| `Vc.cross` | `a: Vc * b: Vc -> float` |
| `Vc.cross` | `a: UnitVc * b: Vc -> float` |
| `Vc.cross` | `a: Vc * b: UnitVc -> float` |
| `_.Direction180` | `float` |
| `Vc.direction180` | `v: Vc -> float` |
| `_.Direction2Pi` | `float` |
| `Vc.direction2Pi` | `v: Vc -> float` |
| `_.Direction360` | `float` |
| `Vc.direction360` | `v: Vc -> float` |
| `_.DirectionDiamond` | `float` |
| `Vc.directionDiamond` | `a: Vc -> float` |
| `_.DirectionPi` | `float` |
| `Vc.directionPi` | `v: Vc -> float` |
| `_.Dot` | `b: Vc -> float` |
| `_.Dot` | `b: UnitVc -> float` |
| `Vc.dot` | `a: Vc -> b: Vc -> float` |
| `_.Half` | `Vc` |
| `Vc.half` | `v: Vc -> Vc` |
| `_.IsNotZero` | `bool` |
| `Vc.isNotZero` | `v: Vc -> bool` |
| `_.IsOppositeOrientation` | `other: Vc -> bool` |
| `_.IsOppositeOrientation` | `other: UnitVc -> bool` |
| `Vc.isOppositeOrientation` | `v: Vc -> other: Vc -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vc * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` |
| `Vc.areParallelAndOriented` | `minCosine: float<cosine> -> a: Vc -> b: Vc -> bool` |
| `Vc.isParallelAndOrientedToUnitVc` | `minCosine: float<cosine> -> other: UnitVc -> vector: Vc -> bool` |
| `_.IsParallelTo` | `other: Vc * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` |
| `Vc.areParallel` | `minCosine: float<cosine> -> a: Vc -> b: Vc -> bool` |
| `Vc.isParallelToUnitVc` | `minCosine: float<cosine> -> b: UnitVc -> a: Vc -> bool` |
| `_.IsPerpendicularTo` | `other: Vc * ?maxCosine: float<cosine> -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVc * ?maxCosine: float<cosine> -> bool` |
| `Vc.arePerpendicular` | `maxCosine: float<cosine> -> a: Vc -> b: Vc -> bool` |
| `Vc.isPerpendicularToUnitVc` | `maxCosine: float<cosine> -> other: UnitVc -> vector: Vc -> bool` |
| `_.IsTiny` | `tol: float -> bool` |
| `Vc.isTiny` | `tol: float -> v: Vc -> bool` |
| `_.IsTinySq` | `tol: float -> bool` |
| `Vc.isTinySq` | `tol: float -> v: Vc -> bool` |
| `_.IsUnit` | `bool` |
| `Vc.isUnit` | `v: Vc -> bool` |
| `_.IsXAligned` | `bool` |
| `Vc.isXAligned` | `v: Vc -> bool` |
| `_.IsYAligned` | `bool` |
| `Vc.isYAligned` | `v: Vc -> bool` |
| `_.IsZero` | `bool` |
| `Vc.isZero` | `v: Vc -> bool` |
| `_.Length` | `float` |
| `Vc.length` | `v: Vc -> float` |
| `_.LengthSq` | `float` |
| `Vc.lengthSq` | `v: Vc -> float` |
| `_.MatchesOrientation` | `other: Vc -> bool` |
| `_.MatchesOrientation` | `other: UnitVc -> bool` |
| `Vc.matchesOrientation` | `v: Vc -> other: Vc -> bool` |
| `_.Rotate` | `r: Rotation2D -> Vc` |
| `Vc.rotate` | `r: Rotation2D -> v: Vc -> Vc` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Vc` |
| `Vc.rotateByQuarterCircle` | `numberOfQuarters: int -> v: Vc -> Vc` |
| `_.Rotated90CCW` | `Vc` |
| `Vc.rotate90CCW` | `v: Vc -> Vc` |
| `_.Rotated90CW` | `Vc` |
| `Vc.rotate90CW` | `v: Vc -> Vc` |
| `_.RotateDegrees` | `angDegree: float -> Vc` |
| `Vc.rotateDegrees` | `angDegree: float -> v: Vc -> Vc` |
| `_.RotateRadians` | `angRadians: float -> Vc` |
| `Vc.rotateRadians` | `angRadians: float -> v: Vc -> Vc` |
| `_.ToString` | `unit -> string` |
| `_.Unitized` | `UnitVc` |
| `Vc.unitize` | `v: Vc -> UnitVc` |
| `_.WithLength` | `desiredLength: float -> Vc` |
| `Vc.withLength` | `desiredLength: float -> v: Vc -> Vc` |
| `_.WithX` | `x: float -> Vc` |
| `Vc.withX` | `x: float -> v: Vc -> Vc` |
| `_.WithY` | `y: float -> Vc` |
| `Vc.withY` | `y: float -> v: Vc -> Vc` |
| `_.WithZ` | `z: float -> Vec` |
| `Vc.withZ` | `z: float -> v: Vc -> Vec` |
| **Other static members** | |
| `Vc.add` | `a: Vc -> b: Vc -> Vc` |
| `Vc.addX` | `x: float -> v: Vc -> Vc` |
| `Vc.addY` | `y: float -> v: Vc -> Vc` |
| `Vc.angle180` | `a: Vc -> b: Vc -> float` |
| `Vc.angle2Pi` | `a: Vc -> b: Vc -> float` |
| `Vc.angle360` | `a: Vc -> b: Vc -> float` |
| `Vc.angle90` | `a: Vc -> b: Vc -> float` |
| `Vc.angleHalfPi` | `a: Vc -> b: Vc -> float` |
| `Vc.anglePi` | `a: Vc -> b: Vc -> float` |
| `Vc.angleToX180` | `v: Vc -> float` |
| `Vc.angleToXPi` | `vc: Vc -> float` |
| `Vc.bisector` | `a: Vc -> b: Vc -> Vc` |
| `Vc.create` | `x: float -> y: float -> Vc` |
| `Vc.createFromMembersXY` | `vec: ^T -> Vc` |
| `Vc.createFromMembersxy` | `vec: ^T -> Vc` |
| `Vc.createFromPnt` | `pnt: Pnt -> Vc` |
| `Vc.createFromTo` | `start: Pt -> endValue: Pt -> Vc` |
| `Vc.createFromUnitVc` | `v: UnitVc -> Vc` |
| `Vc.difference` | `a: Vc -> b: Vc -> float` |
| `Vc.differenceSq` | `a: Vc -> b: Vc -> float` |
| `Vc.DivideByInt` | `v: Vc * i: int -> Vc` |
| `Vc.dotUnitVc` | `a: Vc -> b: UnitVc -> float` |
| `Vc.equalsExact` | `a: Vc -> b: Vc -> bool` |
| `Vc.equalsWithin` | `tol: float -> a: Vc -> b: Vc -> bool` |
| `Vc.getX` | `v: Vc -> float` |
| `Vc.getY` | `v: Vc -> float` |
| `Vc.lerp` | `start: Vc -> endValue: Vc -> rel: float -> Vc` |
| `Vc.matchOrientation` | `orientationToMatch: Vc -> vecToFlip: Vc -> Vc` |
| `Vc.matchUnitVcOrientation` | `orientationToMatch: UnitVc -> vecToFlip: Vc -> Vc` |
| `Vc.notEqualsWithin` | `tol: float -> a: Vc -> b: Vc -> bool` |
| `Vc.reverse` | `v: Vc -> Vc` |
| `Vc.scale` | `f: float -> v: Vc -> Vc` |
| `Vc.slerp` | `start: Vc -> endValue: Vc -> rel: float -> Vc` |
| `Vc.slopeDegrees` | `v: Vc -> float` |
| `Vc.slopePercent` | `v: Vc -> float` |
| `Vc.slopeRadians` | `v: Vc -> float` |
| `Vc.tryUnitize` | `v: Vc -> UnitVc voption` |
| `Vc.unitizeAsVc` | `v: Vc -> Vc` |
| `Vc.unitizeOrDefault` | `defaultUnitVector: UnitVc -> v: Vc -> UnitVc` |
| `Vc.unitizeUnchecked` | `v: Vc -> UnitVc` |
| `Vc.unitizeWithErrorMessage` | `errMsg: string -> v: Vc -> UnitVc` |
| `Vc.XAxis` | `Vc` |
| `Vc.YAxis` | `Vc` |
| `Vc.Zero` | `Vc` |
| `( *** )` | `a: Vc * b: Vc -> float` |
| `( * )` | `v: Vc * f: float -> Vc` |
| `( * )` | `f: float * v: Vc -> Vc` |
| `( + )` | `a: Vc * b: Vc -> Vc` |
| `( - )` | `a: Vc * b: Vc -> Vc` |
| `( / )` | `v: Vc * f: float -> Vc` |
| `( ~- )` | `v: Vc -> Vc` |

## UnitVc

| UnitVc | Signature |
|:--|:--|
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.AngleDiamondTo` | `b: UnitVc -> float` |
| `UnitVc.angleDiamond` | `a: UnitVc -> b: UnitVc -> float` |
| `_.AsFSharpCode` | `string` |
| `_.AsPnt` | `Pnt` |
| `UnitVc.asPnt` | `v: UnitVc -> Pnt` |
| `_.AsPt` | `Pt` |
| `UnitVc.asPt` | `v: UnitVc -> Pt` |
| `_.AsString` | `string` |
| `_.AsUnitVec` | `UnitVec` |
| `UnitVc.asUnitVec` | `v: UnitVc -> UnitVec` |
| `_.AsVc` | `Vc` |
| `UnitVc.asVc` | `v: UnitVc -> Vc` |
| `_.AsVec` | `Vec` |
| `UnitVc.asVec` | `v: UnitVc -> Vec` |
| `_.Cross` | `b: Vc -> float` |
| `_.Cross` | `b: UnitVc -> float` |
| `UnitVc.cross` | `a: UnitVc * b: UnitVc -> float` |
| `UnitVc.cross` | `a: UnitVc * b: Vc -> float` |
| `UnitVc.cross` | `a: Vc * b: UnitVc -> float` |
| `_.Direction180` | `float` |
| `UnitVc.direction180` | `v: UnitVc -> float` |
| `_.Direction2Pi` | `float` |
| `UnitVc.direction2Pi` | `v: UnitVc -> float` |
| `_.Direction360` | `float` |
| `UnitVc.direction360` | `v: UnitVc -> float` |
| `_.DirectionDiamond` | `float` |
| `UnitVc.directionDiamond` | `a: UnitVc -> float` |
| `_.DirectionPi` | `float` |
| `UnitVc.directionPi` | `v: UnitVc -> float` |
| `_.Dot` | `b: UnitVc -> float` |
| `_.Dot` | `b: Vc -> float` |
| `UnitVc.dot` | `a: UnitVc -> b: UnitVc -> float` |
| `_.DotCosine` | `b: UnitVc -> float<cosine>` |
| `UnitVc.dotCosine` | `a: UnitVc -> b: UnitVc -> float<cosine>` |
| `_.IsOppositeOrientation` | `other: UnitVc -> bool` |
| `_.IsOppositeOrientation` | `other: Vc -> bool` |
| `UnitVc.isOppositeOrientation` | `other: UnitVc -> v: UnitVc -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vc * ?minCosine: float<cosine> -> bool` |
| `UnitVc.areParallelAndOriented` | `minCosine: float<cosine> -> a: UnitVc -> b: UnitVc -> bool` |
| `_.IsParallelTo` | `other: UnitVc * ?minCosine: float<cosine> -> bool` |
| `_.IsParallelTo` | `other: Vc * ?minCosine: float<cosine> -> bool` |
| `UnitVc.areParallel` | `minCosine: float<cosine> -> a: UnitVc -> b: UnitVc -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVc * ?maxCosine: float<cosine> -> bool` |
| `_.IsPerpendicularTo` | `other: Vc * ?maxCosine: float<cosine> -> bool` |
| `UnitVc.arePerpendicular` | `maxCosine: float<cosine> -> a: UnitVc -> b: UnitVc -> bool` |
| `_.IsXAligned` | `bool` |
| `UnitVc.isXAligned` | `v: UnitVc -> bool` |
| `_.IsYAligned` | `bool` |
| `UnitVc.isYAligned` | `v: UnitVc -> bool` |
| `_.MatchesOrientation` | `other: UnitVc -> bool` |
| `_.MatchesOrientation` | `other: Vc -> bool` |
| `UnitVc.matchesOrientation` | `other: UnitVc -> v: UnitVc -> bool` |
| `_.Rotate` | `r: Rotation2D -> UnitVc` |
| `UnitVc.rotate` | `r: Rotation2D -> v: UnitVc -> UnitVc` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> UnitVc` |
| `UnitVc.rotateByQuarterCircle` | `numberOfQuarters: int -> v: UnitVc -> UnitVc` |
| `_.Rotated90CCW` | `UnitVc` |
| `UnitVc.rotate90CCW` | `v: UnitVc -> UnitVc` |
| `_.Rotated90CW` | `UnitVc` |
| `UnitVc.rotate90CW` | `v: UnitVc -> UnitVc` |
| `_.RotateDegrees` | `angDegree: float -> UnitVc` |
| `UnitVc.rotateDegrees` | `angDegree: float -> v: UnitVc -> UnitVc` |
| `_.RotateRadians` | `angRadians: float -> UnitVc` |
| `UnitVc.rotateRadians` | `angRadians: float -> v: UnitVc -> UnitVc` |
| `_.ToString` | `unit -> string` |
| `_.WithX` | `x: float -> Vc` |
| `UnitVc.withX` | `x: float -> v: UnitVc -> Vc` |
| `_.WithY` | `y: float -> Vc` |
| `UnitVc.withY` | `y: float -> v: UnitVc -> Vc` |
| `_.WithZ` | `z: float -> Vec` |
| `UnitVc.withZ` | `z: float -> v: UnitVc -> Vec` |
| **Other static members** | |
| `UnitVc.add` | `a: UnitVc -> b: UnitVc -> Vc` |
| `UnitVc.addX` | `x: float -> v: UnitVc -> Vc` |
| `UnitVc.addY` | `y: float -> v: UnitVc -> Vc` |
| `UnitVc.angle180` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.angle2Pi` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.angle360` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.angle90` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.angleHalfPi` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.anglePi` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.angleToX180` | `v: UnitVc -> float` |
| `UnitVc.angleToXPi` | `v: UnitVc -> float` |
| `UnitVc.create` | `x: float -> y: float -> UnitVc` |
| `UnitVc.createFromMembersXY` | `vec: ^T -> UnitVc` |
| `UnitVc.createFromMembersxy` | `vec: ^T -> UnitVc` |
| `UnitVc.createFromPt` | `pt: Pt -> UnitVc` |
| `UnitVc.createFromTo` | `fromPt: Pt -> toPt: Pt -> UnitVc` |
| `UnitVc.createFromVc` | `v: Vc -> UnitVc` |
| `UnitVc.createUnchecked` | `x: float * y: float -> UnitVc` |
| `UnitVc.createWithErrorMessage` | `msg: string -> x: float -> y: float -> UnitVc` |
| `UnitVc.difference` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.differenceSq` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.dotVc` | `a: UnitVc -> b: Vc -> float` |
| `UnitVc.equalsExact` | `a: UnitVc -> b: UnitVc -> bool` |
| `UnitVc.equalsWithin` | `tol: float -> a: UnitVc -> b: UnitVc -> bool` |
| `UnitVc.getX` | `v: UnitVc -> float` |
| `UnitVc.getY` | `v: UnitVc -> float` |
| `UnitVc.lerp` | `start: UnitVc -> endValue: UnitVc -> rel: float -> Vc` |
| `UnitVc.matchOrientation` | `orientationToMatch: UnitVc -> vecToFlip: UnitVc -> UnitVc` |
| `UnitVc.matchVcOrientation` | `orientationToMatch: Vc -> vecToFlip: UnitVc -> UnitVc` |
| `UnitVc.notEqualsWithin` | `tol: float -> a: UnitVc -> b: UnitVc -> bool` |
| `UnitVc.reverse` | `v: UnitVc -> UnitVc` |
| `UnitVc.scale` | `scale: float -> v: UnitVc -> Vc` |
| `UnitVc.sine` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.slerp` | `start: UnitVc -> endValue: UnitVc -> rel: float -> UnitVc` |
| `UnitVc.slopeDegrees` | `v: UnitVc -> float` |
| `UnitVc.slopePercent` | `v: UnitVc -> float` |
| `UnitVc.slopeRadians` | `v: UnitVc -> float` |
| `UnitVc.tangent` | `a: UnitVc -> b: UnitVc -> float` |
| `UnitVc.XAxis` | `UnitVc` |
| `UnitVc.YAxis` | `UnitVc` |
| `( *** )` | `a: UnitVc * b: UnitVc -> float` |
| `( *** )` | `a: UnitVc * b: Vc -> float` |
| `( *** )` | `a: Vc * b: UnitVc -> float` |
| `( * )` | `a: UnitVc * f: float -> Vc` |
| `( * )` | `f: float * a: UnitVc -> Vc` |
| `( + )` | `a: UnitVc * b: UnitVc -> Vc` |
| `( + )` | `a: Vc * b: UnitVc -> Vc` |
| `( + )` | `a: UnitVc * b: Vc -> Vc` |
| `( - )` | `a: UnitVc * b: UnitVc -> Vc` |
| `( - )` | `a: Vc * b: UnitVc -> Vc` |
| `( - )` | `a: UnitVc * b: Vc -> Vc` |
| `( / )` | `v: UnitVc * f: float -> Vc` |
| `( ~- )` | `v: UnitVc -> UnitVc` |

## Pt

| Pt | Signature |
|:--|:--|
| `new` | `x: float * y: float -> Pt` |
| `_.X` | `float` |
| `_.Y` | `float` |
| `_.AsFSharpCode` | `string` |
| `_.AsPnt` | `Pnt` |
| `Pt.asPnt` | `pt: Pt -> Pnt` |
| `_.AsString` | `string` |
| `_.AsVc` | `Vc` |
| `Pt.asVc` | `pt: Pt -> Vc` |
| `_.AsVec` | `Vec` |
| `Pt.asVec` | `pt: Pt -> Vec` |
| `_.ClosestPointOnLine` | `ln: Line2D -> Pt` |
| `Pt.closestPointOnLine` | `ln: Line2D -> testPt: Pt -> Pt` |
| `_.Direction2PiTo` | `o: Pt -> float` |
| `Pt.direction2PiFromTo` | `fromPt: Pt -> toPt: Pt -> float` |
| `_.Direction360To` | `o: Pt -> float` |
| `Pt.direction360FromTo` | `fromPt: Pt -> toPt: Pt -> float` |
| `_.DirectionDiamondTo` | `o: Pt -> float` |
| `Pt.directionDiamondFromTo` | `fromPt: Pt -> toPt: Pt -> float` |
| `_.DistanceFromOrigin` | `float` |
| `Pt.distanceFromOrigin` | `pt: Pt -> float` |
| `_.DistanceFromOriginSq` | `float` |
| `Pt.distanceFromOriginSq` | `pt: Pt -> float` |
| `_.DistanceTo` | `b: Pt -> float` |
| `Pt.distance` | `a: Pt -> b: Pt -> float` |
| `_.DistanceToLine` | `ln: Line2D -> float` |
| `Pt.distanceToLine` | `ln: Line2D -> testPt: Pt -> float` |
| `_.DistanceToLineSq` | `ln: Line2D -> float` |
| `Pt.distanceToLineSq` | `ln: Line2D -> testPt: Pt -> float` |
| `_.DistanceToSq` | `b: Pt -> float` |
| `Pt.distanceSq` | `a: Pt -> b: Pt -> float` |
| `_.DistanceToXY` | `x: float * y: float -> float` |
| `Pt.distanceToXY` | `x: float -> y: float -> p: Pt -> float` |
| `_.DistanceToXYSq` | `x: float * y: float -> float` |
| `Pt.distanceToXYSq` | `x: float -> y: float -> p: Pt -> float` |
| `_.IsAlmostOrigin` | `tol: float -> bool` |
| `Pt.isAlmostOrigin` | `tol: float -> pt: Pt -> bool` |
| `_.IsInvalid` | `bool` |
| `Pt.isInvalid` | `pt: Pt -> bool` |
| `_.IsNotOrigin` | `bool` |
| `Pt.isNotOrigin` | `pt: Pt -> bool` |
| `_.IsOrigin` | `bool` |
| `Pt.isOrigin` | `pt: Pt -> bool` |
| `_.IsValid` | `bool` |
| `Pt.isValid` | `pt: Pt -> bool` |
| `_.Rotate` | `r: Rotation2D -> Pt` |
| `Pt.rotate` | `r: Rotation2D -> p: Pt -> Pt` |
| `_.RotateAround` | `cen: Pt -> r: Rotation2D -> Pt` |
| `Pt.rotateAround` | `cen: Pt -> r: Rotation2D -> pt: Pt -> Pt` |
| `_.RotateByQuarterCircle` | `numberOfQuarters: int -> Pt` |
| `Pt.rotateByQuarterCircle` | `numberOfQuarters: int -> v: Pt -> Pt` |
| `_.Rotated90CCW` | `Pt` |
| `Pt.rotate90CCW` | `pt: Pt -> Pt` |
| `_.Rotated90CW` | `Pt` |
| `Pt.rotate90CW` | `pt: Pt -> Pt` |
| `_.RotateDegrees` | `angDegree: float -> Pt` |
| `Pt.rotateDegrees` | `angDegree: float -> pt: Pt -> Pt` |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> Pt` |
| `Pt.rotateDegreesAround` | `cen: Pt -> angDegree: float -> pt: Pt -> Pt` |
| `_.RotateRadians` | `angRadians: float -> Pt` |
| `Pt.rotateRadians` | `angRadians: float -> pt: Pt -> Pt` |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> Pt` |
| `Pt.rotateRadiansAround` | `cen: Pt -> angRadians: float -> pt: Pt -> Pt` |
| `_.ToString` | `unit -> string` |
| `_.WithDistanceFromOrigin` | `l: float -> Pt` |
| `Pt.withDistanceFromOrigin` | `l: float -> pt: Pt -> Pt` |
| `_.WithX` | `x: float -> Pt` |
| `Pt.withX` | `x: float -> pt: Pt -> Pt` |
| `_.WithY` | `y: float -> Pt` |
| `Pt.withY` | `y: float -> pt: Pt -> Pt` |
| `_.WithZ` | `z: float -> Pnt` |
| `Pt.withZ` | `z: float -> pt: Pt -> Pnt` |
| **Other static members** | |
| `Pt.add` | `a: Pt -> b: Pt -> Pt` |
| `Pt.angle180Points` | `ptPrev: Pt -> ptThis: Pt -> ptNext: Pt -> float` |
| `Pt.anglePiPoints` | `ptPrev: Pt -> ptThis: Pt -> ptNext: Pt -> float` |
| `Pt.bisector` | `ptPrev: Pt -> ptThis: Pt -> ptNext: Pt -> Vc` |
| `Pt.closestOfTwo` | `pt1: Pt -> pt2: Pt -> referencePoint: Pt -> Pt` |
| `Pt.create` | `x: float -> y: float -> Pt` |
| `Pt.createFromMembersXY` | `pt: ^T -> Pt` |
| `Pt.createFromMembersxy` | `pt: ^T -> Pt` |
| `Pt.createFromPnt` | `p: Pnt -> Pt` |
| `Pt.createFromUnitVc` | `v: UnitVc -> Pt` |
| `Pt.createFromVc` | `v: Vc -> Pt` |
| `Pt.DivideByInt` | `pt: Pt * i: int -> Pt` |
| `Pt.divPt` | `fromPt: Pt -> toPt: Pt -> rel: float -> Pt` |
| `Pt.equalsExact` | `a: Pt -> b: Pt -> bool` |
| `Pt.equalsWithin` | `tol: float -> a: Pt -> b: Pt -> bool` |
| `Pt.getX` | `pt: Pt -> float` |
| `Pt.getY` | `pt: Pt -> float` |
| `Pt.lerp` | `fromPt: Pt -> toPt: Pt -> rel: float -> Pt` |
| `Pt.midPt` | `a: Pt -> b: Pt -> Pt` |
| `Pt.move` | `shift: Vc -> pt: Pt -> Pt` |
| `Pt.moveX` | `x: float -> pt: Pt -> Pt` |
| `Pt.moveY` | `y: float -> pt: Pt -> Pt` |
| `Pt.notEqualsWithin` | `tol: float -> a: Pt -> b: Pt -> bool` |
| `Pt.Origin` | `Pt` |
| `Pt.pointAtDistance` | `fromPt: Pt -> dirPt: Pt -> distance: float -> Pt` |
| `Pt.projectedParameterBetweenPoints` | `fromPt: Pt -> toPt: Pt -> testPt: Pt -> float` |
| `Pt.projectedParameterOnUnitVc` | `fromPt: Pt -> uv: UnitVc -> testPt: Pt -> float` |
| `Pt.projectedParameterOnVc` | `fromPt: Pt -> v: Vc -> testPt: Pt -> float` |
| `Pt.scale` | `f: float -> pt: Pt -> Pt` |
| `Pt.scaleOn` | `cen: Pt -> factor: float -> pt: Pt -> Pt` |
| `Pt.snap` | `precision: float -> pt: Pt -> Pt` |
| `Pt.snapIfClose` | `snapDistance: float -> snapTo: Pt -> pt: Pt -> Pt` |
| `Pt.Zero` | `Pt` |
| `( * )` | `a: Pt * f: float -> Pt` |
| `( * )` | `f: float * a: Pt -> Pt` |
| `( + )` | `p: Pt * v: Vc -> Pt` |
| `( + )` | `p: Pt * v: UnitVc -> Pt` |
| `( + )` | `a: Pt * b: Pt -> Pt` |
| `( - )` | `a: Pt * b: Pt -> Vc` |
| `( - )` | `a: Pt * b: Vc -> Pt` |
| `( - )` | `a: Pt * b: UnitVc -> Pt` |
| `( / )` | `p: Pt * f: float -> Pt` |

## Rotation2D

| Rotation2D | Signature |
|:--|:--|
| `_.Sin` | `float` |
| `_.Cos` | `float` |
| `_.AddDegrees` | `deg: float -> Rotation2D` |
| `Rotation2D.addDegrees` | `deg: float -> r: Rotation2D -> Rotation2D` |
| `_.AddRadians` | `rad: float -> Rotation2D` |
| `Rotation2D.addRadians` | `rad: float -> r: Rotation2D -> Rotation2D` |
| `_.AngleInDegrees` | `float` |
| `Rotation2D.angleInDegrees` | `r: Rotation2D -> float` |
| `_.AngleInRadians` | `float` |
| `Rotation2D.angleInRadians` | `r: Rotation2D -> float` |
| `_.AsFSharpCode` | `string` |
| `Rotation2D.asFSharpCode` | `r: Rotation2D -> string` |
| `_.AsString` | `string` |
| `Rotation2D.asString` | `r: Rotation2D -> string` |
| `_.Half` | `Rotation2D` |
| `Rotation2D.half` | `rotation: Rotation2D -> Rotation2D` |
| `_.Inverse` | `Rotation2D` |
| `Rotation2D.inverse` | `r: Rotation2D -> Rotation2D` |
| `_.ScaleAngle` | `factor: float -> Rotation2D` |
| `Rotation2D.scaleAngle` | `factor: float -> rotation: Rotation2D -> Rotation2D` |
| `_.Slerp` | `finish: Rotation2D * factor: float -> Rotation2D` |
| `Rotation2D.slerp` | `start: Rotation2D -> finish: Rotation2D -> factor: float -> Rotation2D` |
| `_.Then` | `ro: Rotation2D -> Rotation2D` |
| `_.ToString` | `unit -> string` |
| **Other static members** | |
| `Rotation2D.andThen` | `ro: Rotation2D -> r: Rotation2D -> Rotation2D` |
| `Rotation2D.create` | `sine: float -> cosine: float -> Rotation2D` |
| `Rotation2D.createFromCosine` | `cos: float -> Rotation2D` |
| `Rotation2D.createFromDegrees` | `deg: float -> Rotation2D` |
| `Rotation2D.createFromRadians` | `rad: float -> Rotation2D` |
| `Rotation2D.createFromSine` | `sin: float -> Rotation2D` |
| `Rotation2D.createFromUnitVcs` | `a: UnitVc -> b: UnitVc -> Rotation2D` |
| `Rotation2D.createFromVcs` | `a: Vc -> b: Vc -> Rotation2D` |
| `Rotation2D.createUnchecked` | `sine: float * cosine: float -> Rotation2D` |
| `Rotation2D.equalsExact` | `a: Rotation2D -> b: Rotation2D -> bool` |
| `Rotation2D.equalsWithin` | `tol: float -> a: Rotation2D -> b: Rotation2D -> bool` |
| `Rotation2D.Identity` | `Rotation2D` |

## Line2D

| Line2D | Signature |
|:--|:--|
| `new` | `fromPt: Pt * toPt: Pt -> Line2D` |
| `new` | `fromX: float * fromY: float * toX: float * toY: float -> Line2D` |
| `_.FromX` | `float` |
| `_.FromY` | `float` |
| `_.ToX` | `float` |
| `_.ToY` | `float` |
| `_.AsFSharpCode` | `string` |
| `Line2D.asFSharpCode` | `l: Line2D -> string` |
| `_.AsString` | `string` |
| `Line2D.asString` | `l: Line2D -> string` |
| `_.ClosestParameter` | `p: Pt -> float` |
| `Line2D.closestParameter` | `p: Pt -> ln: Line2D -> float` |
| `_.ClosestParameters` | `lnB: Line2D -> float * float` |
| `Line2D.closestParameters` | `lnA: Line2D -> lnB: Line2D -> float * float` |
| `_.ClosestParameterXY` | `x: float * y: float -> float` |
| `Line2D.closestParameterXY` | `x: float -> y: float -> ln: Line2D -> float` |
| `_.ClosestPoint` | `p: Pt -> Pt` |
| `Line2D.closestPoint` | `p: Pt -> ln: Line2D -> Pt` |
| `_.ClosestPoints` | `lnB: Line2D -> Pt * Pt` |
| `Line2D.closestPoints` | `lnA: Line2D -> lnB: Line2D -> Pt * Pt` |
| `_.DistanceRayPoint` | `p: Pt -> float` |
| `Line2D.distanceRayPoint` | `p: Pt -> ln: Line2D -> float` |
| `_.DistanceRayPointSq` | `p: Pt -> float` |
| `Line2D.distanceRayPointSq` | `p: Pt -> ln: Line2D -> float` |
| `_.DistanceRayXY` | `x: float * y: float -> float` |
| `Line2D.distanceRayXY` | `x: float -> y: float -> ln: Line2D -> float` |
| `_.DistanceRayXYSq` | `x: float * y: float -> float` |
| `Line2D.distanceRayXYSq` | `x: float -> y: float -> ln: Line2D -> float` |
| `_.DistanceToPt` | `p: Pt -> float` |
| `Line2D.distanceToPt` | `p: Pt -> ln: Line2D -> float` |
| `_.DistanceToPtSq` | `p: Pt -> float` |
| `Line2D.distanceToPtSq` | `p: Pt -> ln: Line2D -> float` |
| `_.DistanceToXY` | `x: float * y: float -> float` |
| `Line2D.distanceToXY` | `x: float -> y: float -> ln: Line2D -> float` |
| `_.DistanceToXYSq` | `x: float * y: float -> float` |
| `Line2D.distanceToXYSq` | `x: float -> y: float -> ln: Line2D -> float` |
| `_.End` | `Pt` |
| `_.EvaluateAt` | `p: float -> Pt` |
| `Line2D.evaluateAt` | `t: float -> ln: Line2D -> Pt` |
| `_.Extend` | `distAtStart: float * distAtEnd: float -> Line2D` |
| `Line2D.extend` | `distAtStart: float -> distAtEnd: float -> ln: Line2D -> Line2D` |
| `_.ExtendEnd` | `distAtEnd: float -> Line2D` |
| `Line2D.extendEnd` | `distAtEnd: float -> ln: Line2D -> Line2D` |
| `_.ExtendEndRelative` | `relAtEnd: float -> Line2D` |
| `Line2D.extendEndRelative` | `relAtEnd: float -> ln: Line2D -> Line2D` |
| `_.ExtendRelative` | `relAtStart: float * relAtEnd: float -> Line2D` |
| `Line2D.extendRelative` | `relAtStart: float -> relAtEnd: float -> ln: Line2D -> Line2D` |
| `_.ExtendStart` | `distAtStart: float -> Line2D` |
| `Line2D.extendStart` | `distAtStart: float -> ln: Line2D -> Line2D` |
| `_.ExtendStartRelative` | `relAtStart: float -> Line2D` |
| `Line2D.extendStartRelative` | `relAtStart: float -> ln: Line2D -> Line2D` |
| `_.From` | `Pt` |
| `Line2D.from` | `l: Line2D -> Pt` |
| `_.IsCoincidentAndOpposingToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` |
| `Line2D.areCoincidentAndOpposingFast` | `parallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsCoincidentAndOrientedToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?minDotProduct: float -> bool` |
| `Line2D.areCoincidentAndOrientedFast` | `parallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsCoincidentTo` | `other: Line2D * ?distanceTolerance: float * ?minTangent: float<tangent> -> bool` |
| `Line2D.areCoincident` | `distanceTolerance: float -> minTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsCoincidentToFast` | `other: Line2D * ?parallelogramAreaTolerance: float -> bool` |
| `Line2D.areCoincidentFast` | `parallelogramAreaTolerance: float -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsParallelAndOpposingToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?maxDotProduct: float -> bool` |
| `Line2D.areParallelAndOpposingFast` | `parallelogramAreaTolerance: float -> maxDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Line2D * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: Vc * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelAndOrientedTo` | `other: UnitVc * ?minTangent: float<tangent> -> bool` |
| `Line2D.areParallelAndOriented` | `minTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` |
| `Line2D.isParallelAndOrientedToUnitVc` | `minTangent: float<tangent> -> other: UnitVc -> ln: Line2D -> bool` |
| `Line2D.isParallelAndOrientedToVc` | `minTangent: float<tangent> -> other: Vc -> ln: Line2D -> bool` |
| `_.IsParallelAndOrientedToFast` | `other: Line2D * ?parallelogramAreaTolerance: float * ?minDotProduct: float -> bool` |
| `Line2D.areParallelAndOrientedFast` | `parallelogramAreaTolerance: float -> minDotProduct: float -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsParallelTo` | `other: Line2D * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelTo` | `other: Vc * ?minTangent: float<tangent> -> bool` |
| `_.IsParallelTo` | `other: UnitVc * ?minTangent: float<tangent> -> bool` |
| `Line2D.areParallel` | `minTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` |
| `Line2D.isParallelToUnitVc` | `minTangent: float<tangent> -> other: UnitVc -> ln: Line2D -> bool` |
| `Line2D.isParallelToVc` | `minTangent: float<tangent> -> other: Vc -> ln: Line2D -> bool` |
| `_.IsParallelToFast` | `other: Line2D * ?parallelogramAreaTolerance: float -> bool` |
| `Line2D.areParallelFast` | `parallelogramAreaTolerance: float -> lnA: Line2D -> lnB: Line2D -> bool` |
| `_.IsPerpendicularTo` | `other: Line2D * ?maxTangent: float<tangent> -> bool` |
| `_.IsPerpendicularTo` | `other: Vc * ?maxTangent: float<tangent> -> bool` |
| `_.IsPerpendicularTo` | `other: UnitVc * ?maxTangent: float<tangent> -> bool` |
| `Line2D.arePerpendicular` | `maxTangent: float<tangent> -> lnA: Line2D -> lnB: Line2D -> bool` |
| `Line2D.isPerpendicularToUnitVc` | `maxTangent: float<tangent> -> other: UnitVc -> ln: Line2D -> bool` |
| `Line2D.isPerpendicularToVc` | `maxTangent: float<tangent> -> other: Vc -> ln: Line2D -> bool` |
| `_.IsPointOnLeft` | `pt: Pt -> bool` |
| `Line2D.isPointOnLeft` | `pt: Pt -> ln: Line2D -> bool` |
| `_.IsPointOnRight` | `pt: Pt -> bool` |
| `Line2D.isPointOnRight` | `pt: Pt -> ln: Line2D -> bool` |
| `_.IsTiny` | `tol: float -> bool` |
| `Line2D.isTiny` | `tol: float -> l: Line2D -> bool` |
| `_.IsTinySq` | `tol: float -> bool` |
| `Line2D.isTinySq` | `tol: float -> l: Line2D -> bool` |
| `_.IsXAligned` | `bool` |
| `Line2D.isXAligned` | `l: Line2D -> bool` |
| `_.IsXYOnLeft` | `x: float * y: float -> bool` |
| `Line2D.isXYOnLeft` | `x: float -> y: float -> ln: Line2D -> bool` |
| `_.IsXYOnRight` | `x: float * y: float -> bool` |
| `Line2D.isXYOnRight` | `x: float -> y: float -> ln: Line2D -> bool` |
| `_.IsYAligned` | `bool` |
| `Line2D.isYAligned` | `l: Line2D -> bool` |
| `_.IsZeroLength` | `bool` |
| `Line2D.isZeroLength` | `l: Line2D -> bool` |
| `_.Length` | `float` |
| `Line2D.length` | `l: Line2D -> float` |
| `_.LengthFromParameter` | `t: float -> float` |
| `Line2D.lengthFromParameter` | `t: float -> ln: Line2D -> float` |
| `_.LengthSq` | `float` |
| `Line2D.lengthSq` | `l: Line2D -> float` |
| `_.LengthTillParameter` | `p: float -> float` |
| `Line2D.lengthTillParameter` | `p: float -> ln: Line2D -> float` |
| `_.MatchesOrientation` | `otherLn: Line2D -> bool` |
| `_.MatchesOrientation` | `v: Vc -> bool` |
| `_.MatchesOrientation` | `v: UnitVc -> bool` |
| `Line2D.matchesOrientation` | `l: Line2D -> ln: Line2D -> bool` |
| `_.MatchesOrientation45` | `l: Line2D -> bool` |
| `Line2D.matchesOrientation45` | `l: Line2D -> ln: Line2D -> bool` |
| `_.Mid` | `Pt` |
| `Line2D.mid` | `ln: Line2D -> Pt` |
| `_.Move` | `v: Vc -> Line2D` |
| `Line2D.move` | `v: Vc -> ln: Line2D -> Line2D` |
| `_.MoveX` | `distance: float -> Line2D` |
| `Line2D.moveX` | `distance: float -> ln: Line2D -> Line2D` |
| `_.MoveY` | `distance: float -> Line2D` |
| `Line2D.moveY` | `distance: float -> ln: Line2D -> Line2D` |
| `_.RayClosestParameter` | `pt: Pt -> float` |
| `Line2D.rayClosestParameter` | `p: Pt -> ln: Line2D -> float` |
| `_.RayClosestParameterXY` | `x: float * y: float -> float` |
| `Line2D.rayClosestParameterXY` | `x: float -> y: float -> ln: Line2D -> float` |
| `_.RayClosestPoint` | `pt: Pt -> Pt` |
| `Line2D.rayClosestPoint` | `p: Pt -> ln: Line2D -> Pt` |
| `_.Reversed` | `Line2D` |
| `Line2D.reverse` | `ln: Line2D -> Line2D` |
| `_.Rotate` | `r: Rotation2D -> Line2D` |
| `Line2D.rotate` | `r: Rotation2D -> ln: Line2D -> Line2D` |
| `_.RotateAround` | `cen: Pt -> r: Rotation2D -> Line2D` |
| `Line2D.rotateAround` | `cen: Pt -> r: Rotation2D -> ln: Line2D -> Line2D` |
| `_.RotateDegrees` | `angDegree: float -> Line2D` |
| `Line2D.rotateDegrees` | `angDegree: float -> ln: Line2D -> Line2D` |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> Line2D` |
| `Line2D.rotateDegreesAround` | `cen: Pt -> angDegree: float -> ln: Line2D -> Line2D` |
| `_.RotateRadians` | `angRadians: float -> Line2D` |
| `Line2D.rotateRadians` | `angRadians: float -> ln: Line2D -> Line2D` |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> Line2D` |
| `Line2D.rotateRadiansAround` | `cen: Pt -> angRadians: float -> ln: Line2D -> Line2D` |
| `_.Scale` | `factor: float -> Line2D` |
| `Line2D.scale` | `factor: float -> ln: Line2D -> Line2D` |
| `_.ScaleOn` | `cen: Pt -> factor: float -> Line2D` |
| `Line2D.scaleOn` | `cen: Pt -> factor: float -> ln: Line2D -> Line2D` |
| `_.Shrink` | `distAtStart: float * distAtEnd: float -> Line2D` |
| `Line2D.shrink` | `distAtStart: float -> distAtEnd: float -> ln: Line2D -> Line2D` |
| `_.ShrinkEnd` | `distAtEnd: float -> Line2D` |
| `Line2D.shrinkEnd` | `distAtEnd: float -> ln: Line2D -> Line2D` |
| `_.ShrinkStart` | `distAtStart: float -> Line2D` |
| `Line2D.shrinkStart` | `distAtStart: float -> ln: Line2D -> Line2D` |
| `_.Start` | `Pt` |
| `Line2D.start` | `l: Line2D -> Pt` |
| `_.SubLine` | `start: float * endParameter: float -> Line2D` |
| `Line2D.subLine` | `start: float -> endParameter: float -> ln: Line2D -> Line2D` |
| `_.To` | `Pt` |
| `_.ToString` | `unit -> string` |
| `_.UnitTangent` | `UnitVc` |
| `Line2D.unitTangent` | `ln: Line2D -> UnitVc` |
| `_.Vector` | `Vc` |
| `Line2D.vector` | `ln: Line2D -> Vc` |
| `_.VectorX` | `float` |
| `Line2D.vectorX` | `l: Line2D -> float` |
| `_.VectorY` | `float` |
| `Line2D.vectorY` | `l: Line2D -> float` |
| **Other static members** | |
| `Line2D.areNotParallel` | `lnA: Line2D -> lnB: Line2D -> bool` |
| `Line2D.create` | `start: Pt -> finish: Pt -> Line2D` |
| `Line2D.createFromLine3D` | `ln: Line3D -> Line2D` |
| `Line2D.createFromPtAndVc` | `p: Pt -> v: Vc -> Line2D` |
| `Line2D.createFromVc` | `v: Vc -> Line2D` |
| `Line2D.cross` | `a: Line2D * b: Line2D -> float` |
| `Line2D.distanceToLine` | `lnA: Line2D -> lnB: Line2D -> float` |
| `Line2D.distanceToLineSq` | `lnA: Line2D -> lnB: Line2D -> float` |
| `Line2D.divide` | `segments: int -> ln: Line2D -> Pt array` |
| `Line2D.divideEvery` | `dist: float -> l: Line2D -> ResizeArray<Pt>` |
| `Line2D.divideInsideEvery` | `dist: float -> l: Line2D -> ResizeArray<Pt>` |
| `Line2D.divideMaxLength` | `maxSegmentLength: float -> ln: Line2D -> Pt array` |
| `Line2D.divideMinLength` | `minSegmentLength: float -> ln: Line2D -> Pt array` |
| `Line2D.doIntersect` | `lnA: Line2D -> lnB: Line2D -> bool` |
| `Line2D.doIntersectOrOverlap` | `lnA: Line2D -> lnB: Line2D -> bool` |
| `Line2D.end'` | `l: Line2D -> Pt` |
| `Line2D.equalsExact` | `a: Line2D -> b: Line2D -> bool` |
| `Line2D.equalsWithin` | `tol: float -> a: Line2D -> b: Line2D -> bool` |
| `Line2D.fromX` | `l: Line2D -> float` |
| `Line2D.fromY` | `l: Line2D -> float` |
| `Line2D.intersectRays` | `lnA: Line2D -> lnB: Line2D -> Pt` |
| `Line2D.isTouchingEndOf` | `squareTolerance: float -> a: Line2D -> b: Line2D -> bool` |
| `Line2D.lengthToPtOnLine` | `pt: Pt -> ln: Line2D -> float` |
| `Line2D.matchesOrientationUnitVc` | `v: UnitVc -> ln: Line2D -> bool` |
| `Line2D.matchesOrientationVc` | `v: Vc -> ln: Line2D -> bool` |
| `Line2D.matchOrientation` | `orientationToMatch: Line2D -> lineToFlip: Line2D -> Line2D` |
| `Line2D.matchUnitVcOrientation` | `orientationToMatch: UnitVc -> lineToFlip: Line2D -> Line2D` |
| `Line2D.matchVcOrientation` | `orientationToMatch: Vc -> lineToFlip: Line2D -> Line2D` |
| `Line2D.notEqualsWithin` | `tol: float -> a: Line2D -> b: Line2D -> bool` |
| `Line2D.offset` | `distance: float -> ln: Line2D -> Line2D` |
| `Line2D.pointAtDistance` | `dist: float -> ln: Line2D -> Pt` |
| `Line2D.pointAtDistanceFromEnd` | `dist: float -> ln: Line2D -> Pt` |
| `Line2D.projectOntoRay` | `rayToProjectOnto: Line2D -> lineToProject: Line2D -> Line2D` |
| `Line2D.projectOntoRayParameters` | `rayToProjectOnto: Line2D -> lineToProject: Line2D -> float * float` |
| `Line2D.split` | `gap: float -> segments: int -> ln: Line2D -> Line2D array` |
| `Line2D.splitMaxLength` | `gap: float -> maxSegmentLength: float -> ln: Line2D -> Line2D array` |
| `Line2D.splitMinLength` | `gap: float -> minSegmentLength: float -> ln: Line2D -> Line2D array` |
| `Line2D.to'` | `l: Line2D -> Pt` |
| `Line2D.toLine3D` | `zLevel: float -> ln: Line2D -> Line3D` |
| `Line2D.toX` | `l: Line2D -> float` |
| `Line2D.toY` | `l: Line2D -> float` |
| `Line2D.tryGetOverlap` | `lnA: Line2D -> lnB: Line2D -> (float * float) voption` |
| `Line2D.tryIntersect` | `lnA: Line2D -> lnB: Line2D -> Pt voption` |
| `Line2D.tryIntersectOrOverlap` | `lnA: Line2D -> lnB: Line2D -> Pt voption` |
| `Line2D.tryIntersectRays` | `lineA: Line2D -> lineB: Line2D -> Pt voption` |
| `Line2D.tryProjectOntoLine` | `onToLine: Line2D -> lineToProject: Line2D -> Line2D voption` |
| `Line2D.tryProjectOntoLineParameters` | `onToLine: Line2D -> lineToProject: Line2D -> (float * float) voption` |
| `Line2D.withEnd` | `pt: Pt -> ln: Line2D -> Line2D` |
| `Line2D.withFrom` | `pt: Pt -> ln: Line2D -> Line2D` |
| `Line2D.withLengthFromMid` | `len: float -> ln: Line2D -> Line2D` |
| `Line2D.withLengthFromStart` | `len: float -> ln: Line2D -> Line2D` |
| `Line2D.withLengthToEnd` | `len: float -> ln: Line2D -> Line2D` |
| `Line2D.withStart` | `pt: Pt -> ln: Line2D -> Line2D` |
| `Line2D.withTo` | `pt: Pt -> ln: Line2D -> Line2D` |

## XLine2D.XRayParam

| XRayParam | Signature |
|:--|:--|
| `Intersect` | `twoParams: float * float -> XRayParam` |
| `Parallel` | `XRayParam` |
| `TooShortA` | `XRayParam` |
| `TooShortB` | `XRayParam` |
| `TooShortBoth` | `XRayParam` |

## XLine2D.XRay

| XRay | Signature |
|:--|:--|
| `Intersect` | `xPt: Pt -> XRay` |
| `Parallel` | `XRay` |
| `TooShortA` | `XRay` |
| `TooShortB` | `XRay` |
| `TooShortBoth` | `XRay` |

## XLine2D.XParam

| XParam | Signature |
|:--|:--|
| `Intersect` | `twoParams: float * float -> XParam` |
| `Apart` | `XParam` |
| `Parallel` | `XParam` |
| `TooShortA` | `XParam` |
| `TooShortB` | `XParam` |
| `TooShortBoth` | `XParam` |

## XLine2D.XPt

| XPt | Signature |
|:--|:--|
| `Intersect` | `xPt: Pt -> XPt` |
| `Apart` | `XPt` |
| `Parallel` | `XPt` |
| `TooShortA` | `XPt` |
| `TooShortB` | `XPt` |
| `TooShortBoth` | `XPt` |

## XLine2D.ClParams

| ClParams | Signature |
|:--|:--|
| `Intersect` | `paramA: float * paramB: float -> ClParams` |
| `Parallel` | `paramA: float * paramB: float -> ClParams` |
| `Apart` | `paramA: float * paramB: float -> ClParams` |
| `TooShortA` | `ClParams` |
| `TooShortB` | `ClParams` |
| `TooShortBoth` | `ClParams` |

## XLine2D.ClPts

| ClPts | Signature |
|:--|:--|
| `Intersect` | `pt: Pt -> ClPts` |
| `Parallel` | `ptA: Pt * ptB: Pt -> ClPts` |
| `Apart` | `ptA: Pt * ptB: Pt -> ClPts` |
| `TooShortA` | `ClPts` |
| `TooShortB` | `ClPts` |
| `TooShortBoth` | `ClPts` |

## XLine2D.XEnds

| XEnds | Signature |
|:--|:--|
| `NotTouching` | `XEnds` |
| `StartA_StartB` | `XEnds` |
| `EndA_EndB` | `XEnds` |
| `EndA_StartB` | `XEnds` |
| `StartA_EndB` | `XEnds` |
| `Identical` | `XEnds` |
| `IdenticalFlipped` | `XEnds` |

## module XLineXY

| XLineXY | Signature |
|:--|:--|
| `XLineXY.classifyClosestParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> ClParams` |
| `XLineXY.classifyClosestPoints` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> ClPts` |
| `XLineXY.classifyIntersection` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XPt` |
| `XLineXY.classifyIntersectionParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XParam` |
| `XLineXY.classifyRayIntersection` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XRay` |
| `XLineXY.classifyRayIntersectionParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> * tooShortTolerance: float -> XRayParam` |
| `XLineXY.closestParameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float * float` |
| `XLineXY.distanceSq` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float` |
| `XLineXY.doIntersect` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> bool` |
| `XLineXY.doOverlap` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tolerance: float -> bool` |
| `XLineXY.intersectRays` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> Pt` |
| `XLineXY.isWithinRanges` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float -> bool` |
| `XLineXY.parameterA` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float` |
| `XLineXY.parameters` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float * float` |
| `XLineXY.tryIntersect` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> Pt voption` |
| `XLineXY.tryIntersectInRangeA` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * minParameterA: float * maxParameterA: float -> Pt voption` |
| `XLineXY.tryIntersectInRanges` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float -> Pt voption` |
| `XLineXY.tryIntersectRays` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float * tangent: float<tangent> -> Pt voption` |
| `XLineXY.tryParameterA` | `pAx: float * pAy: float * pBx: float * pBy: float * vAx: float * vAy: float * vBx: float * vBy: float -> float voption` |

## XLine2D

| XLine2D | Signature |
|:--|:--|
| `XLine2D.classifyClosestParameters` | `lineA: Line2D -> lineB: Line2D -> ClParams` |
| `XLine2D.classifyClosestParametersCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClParams` |
| `XLine2D.classifyClosestPoints` | `lineA: Line2D -> lineB: Line2D -> ClPts` |
| `XLine2D.classifyClosestPointsCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> ClPts` |
| `XLine2D.classifyEndsTouching` | `a: Line2D -> b: Line2D -> XEnds` |
| `XLine2D.classifyEndsTouchingWithin` | `tolerance: float -> a: Line2D -> b: Line2D -> XEnds` |
| `XLine2D.classifyIntersection` | `lineA: Line2D -> lineB: Line2D -> XPt` |
| `XLine2D.classifyIntersectionCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XPt` |
| `XLine2D.classifyIntersectionParameters` | `lnA: Line2D -> lnB: Line2D -> XParam` |
| `XLine2D.classifyIntersectionParametersCustom` | `lnA: Line2D * lnB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XParam` |
| `XLine2D.classifyRayIntersection` | `lineA: Line2D -> lineB: Line2D -> XRay` |
| `XLine2D.classifyRayIntersectionCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRay` |
| `XLine2D.classifyRayIntersectionParameters` | `lineA: Line2D -> lineB: Line2D -> XRayParam` |
| `XLine2D.classifyRayIntersectionParametersCustom` | `lineA: Line2D * lineB: Line2D * ?tangent: float<tangent> * ?tooShortTolerance: float -> XRayParam` |
| `XLine2D.closestParameters` | `lineA: Line2D -> lineB: Line2D -> float * float` |
| `XLine2D.distanceSq` | `lineA: Line2D -> lineB: Line2D -> float` |
| `XLine2D.doIntersect` | `lineA: Line2D -> lineB: Line2D -> bool` |
| `XLine2D.doOverlap` | `lineA: Line2D -> lineB: Line2D -> bool` |
| `XLine2D.doOverlapWithin` | `tolerance: float -> lineA: Line2D -> lineB: Line2D -> bool` |
| `XLine2D.intersectRays` | `lineA: Line2D -> lineB: Line2D -> Pt` |
| `XLine2D.isWithinRanges` | `minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float * lineA: Line2D * lineB: Line2D -> bool` |
| `XLine2D.parameterA` | `lineA: Line2D -> lineB: Line2D -> float` |
| `XLine2D.parameters` | `lineA: Line2D -> lineB: Line2D -> float * float` |
| `XLine2D.tryIntersect` | `lineA: Line2D -> lineB: Line2D -> Pt voption` |
| `XLine2D.tryIntersectInRangeA` | `minParameterA: float -> maxParameterA: float -> lineA: Line2D -> lineB: Line2D -> Pt voption` |
| `XLine2D.tryIntersectInRanges` | `minParameterA: float * maxParameterA: float * minParameterB: float * maxParameterB: float * lineA: Line2D * lineB: Line2D -> Pt voption` |
| `XLine2D.tryIntersectRays` | `lineA: Line2D -> lineB: Line2D -> Pt voption` |
| `XLine2D.tryIntersectRaysWithin` | `tangent: float<tangent> -> lineA: Line2D -> lineB: Line2D -> Pt voption` |
| `XLine2D.tryParameterA` | `lineA: Line2D -> lineB: Line2D -> float voption` |

## Rect2D

| Rect2D | Signature |
|:--|:--|
| `_.OriginX` | `float` |
| `_.OriginY` | `float` |
| `_.XAxisX` | `float` |
| `_.XAxisY` | `float` |
| `_.YAxisX` | `float` |
| `_.YAxisY` | `float` |
| `_.Area` | `float` |
| `Rect2D.area` | `r: Rect2D -> float` |
| `_.AsFSharpCode` | `string` |
| `Rect2D.asFSharpCode` | `r: Rect2D -> string` |
| `_.AsString` | `string` |
| `Rect2D.asString` | `r: Rect2D -> string` |
| `_.Center` | `Pt` |
| `Rect2D.center` | `r: Rect2D -> Pt` |
| `_.ClosestParameters` | `p: Pt -> float * float` |
| `Rect2D.closestParameters` | `p: Pt -> r: Rect2D -> float * float` |
| `_.ClosestPoint` | `p: Pt -> Pt` |
| `Rect2D.closestPoint` | `p: Pt -> r: Rect2D -> Pt` |
| `_.ContainsPt` | `p: Pt -> bool` |
| `Rect2D.containsPt` | `p: Pt -> r: Rect2D -> bool` |
| `_.ContainsXY` | `x: float * y: float -> bool` |
| `Rect2D.containsXY` | `x: float -> y: float -> r: Rect2D -> bool` |
| `_.CountZeroSides` | `int` |
| `Rect2D.countZeroSides` | `r: Rect2D -> int` |
| `_.Diagonal` | `Vc` |
| `Rect2D.diagonal` | `r: Rect2D -> Vc` |
| `_.DiagonalLine` | `Line2D` |
| `Rect2D.diagonalLine` | `r: Rect2D -> Line2D` |
| `_.Edge01` | `Line2D` |
| `Rect2D.edge01` | `r: Rect2D -> Line2D` |
| `_.Edge03` | `Line2D` |
| `Rect2D.edge03` | `r: Rect2D -> Line2D` |
| `_.Edge10` | `Line2D` |
| `Rect2D.edge10` | `r: Rect2D -> Line2D` |
| `_.Edge12` | `Line2D` |
| `Rect2D.edge12` | `r: Rect2D -> Line2D` |
| `_.Edge21` | `Line2D` |
| `Rect2D.edge21` | `r: Rect2D -> Line2D` |
| `_.Edge23` | `Line2D` |
| `Rect2D.edge23` | `r: Rect2D -> Line2D` |
| `_.Edge30` | `Line2D` |
| `Rect2D.edge30` | `r: Rect2D -> Line2D` |
| `_.Edge32` | `Line2D` |
| `Rect2D.edge32` | `r: Rect2D -> Line2D` |
| `_.Edges` | `Line2D array` |
| `Rect2D.edges` | `r: Rect2D -> Line2D array` |
| `_.EdgeX` | `Line2D` |
| `Rect2D.edgeX` | `r: Rect2D -> Line2D` |
| `_.EdgeY` | `Line2D` |
| `Rect2D.edgeY` | `r: Rect2D -> Line2D` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float -> Pt` |
| `Rect2D.evaluateAt` | `xParameter: float -> yParameter: float -> r: Rect2D -> Pt` |
| `_.EvaluateDistance` | `xDistance: float * yDistance: float -> Pt` |
| `Rect2D.evaluateDistance` | `xDistance: float -> yDistance: float -> r: Rect2D -> Pt` |
| `_.FarCorner` | `Pt` |
| `Rect2D.farCorner` | `r: Rect2D -> Pt` |
| `_.GetEdge` | `i: int -> Line2D` |
| `Rect2D.getEdge` | `i: int -> r: Rect2D -> Line2D` |
| `_.HasArea` | `bool` |
| `Rect2D.hasArea` | `r: Rect2D -> bool` |
| `_.IsLine` | `bool` |
| `Rect2D.isLine` | `r: Rect2D -> bool` |
| `_.IsPoint` | `bool` |
| `Rect2D.isPoint` | `r: Rect2D -> bool` |
| `_.IsValid` | `bool` |
| `Rect2D.isValid` | `r: Rect2D -> bool` |
| `_.IsZero` | `bool` |
| `Rect2D.isZero` | `r: Rect2D -> bool` |
| `_.LongestEdge` | `float` |
| `Rect2D.longestEdge` | `r: Rect2D -> float` |
| `_.LongestEdgeSq` | `float` |
| `Rect2D.longestEdgeSq` | `r: Rect2D -> float` |
| `_.Move` | `v: Vc -> Rect2D` |
| `Rect2D.move` | `v: Vc -> r: Rect2D -> Rect2D` |
| `_.MoveX` | `distance: float -> Rect2D` |
| `Rect2D.moveX` | `distance: float -> r: Rect2D -> Rect2D` |
| `_.MoveY` | `distance: float -> Rect2D` |
| `Rect2D.moveY` | `distance: float -> r: Rect2D -> Rect2D` |
| `_.Origin` | `Pt` |
| `Rect2D.origin` | `r: Rect2D -> Pt` |
| `_.Points` | `Pt array` |
| `Rect2D.points` | `r: Rect2D -> Pt array` |
| `_.PointsLooped` | `Pt array` |
| `Rect2D.pointsLooped` | `r: Rect2D -> Pt array` |
| `_.PointsXYCCW` | `ResizeArray<float>` |
| `Rect2D.pointsXYCCW` | `r: Rect2D -> ResizeArray<float>` |
| `_.PointsXYCW` | `ResizeArray<float>` |
| `Rect2D.pointsXYCW` | `r: Rect2D -> ResizeArray<float>` |
| `_.PointsXYLoopedCCW` | `ResizeArray<float>` |
| `Rect2D.pointsXYLoopedCCW` | `r: Rect2D -> ResizeArray<float>` |
| `_.PointsXYLoopedCW` | `ResizeArray<float>` |
| `Rect2D.pointsXYLoopedCW` | `r: Rect2D -> ResizeArray<float>` |
| `_.Pt0` | `Pt` |
| `Rect2D.pt0` | `r: Rect2D -> Pt` |
| `_.Pt1` | `Pt` |
| `Rect2D.pt1` | `r: Rect2D -> Pt` |
| `_.Pt2` | `Pt` |
| `Rect2D.pt2` | `r: Rect2D -> Pt` |
| `_.Pt3` | `Pt` |
| `Rect2D.pt3` | `r: Rect2D -> Pt` |
| `_.Rotate` | `rot: Rotation2D -> Rect2D` |
| `Rect2D.rotate` | `rot: Rotation2D -> rect: Rect2D -> Rect2D` |
| `_.RotateAround` | `cen: Pt -> rot: Rotation2D -> Rect2D` |
| `Rect2D.rotateAround` | `cen: Pt -> rot: Rotation2D -> rect: Rect2D -> Rect2D` |
| `_.RotateDegrees` | `angDegree: float -> Rect2D` |
| `Rect2D.rotateDegrees` | `angDegree: float -> r: Rect2D -> Rect2D` |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> Rect2D` |
| `Rect2D.rotateDegreesAround` | `cen: Pt -> angDegree: float -> r: Rect2D -> Rect2D` |
| `_.RotatedOrientation180` | `Rect2D` |
| `Rect2D.rotateOrientation180` | `r: Rect2D -> Rect2D` |
| `_.RotatedOrientation90CCW` | `Rect2D` |
| `Rect2D.rotateOrientation90CCW` | `r: Rect2D -> Rect2D` |
| `_.RotatedOrientation90CW` | `Rect2D` |
| `Rect2D.rotateOrientation90CW` | `r: Rect2D -> Rect2D` |
| `_.RotateRadians` | `angRadians: float -> Rect2D` |
| `Rect2D.rotateRadians` | `angRadians: float -> r: Rect2D -> Rect2D` |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> Rect2D` |
| `Rect2D.rotateRadiansAround` | `cen: Pt -> angRadians: float -> r: Rect2D -> Rect2D` |
| `_.Scale` | `factor: float -> Rect2D` |
| `Rect2D.scale` | `factor: float -> r: Rect2D -> Rect2D` |
| `_.ScaleOn` | `cen: Pt -> factor: float -> Rect2D` |
| `Rect2D.scaleOn` | `cen: Pt -> factor: float -> r: Rect2D -> Rect2D` |
| `_.ShortestEdge` | `float` |
| `Rect2D.shortestEdge` | `r: Rect2D -> float` |
| `_.ShortestEdgeSq` | `float` |
| `Rect2D.shortestEdgeSq` | `r: Rect2D -> float` |
| `_.SizeX` | `float` |
| `Rect2D.sizeX` | `r: Rect2D -> float` |
| `_.SizeXSq` | `float` |
| `Rect2D.sizeXSq` | `r: Rect2D -> float` |
| `_.SizeY` | `float` |
| `Rect2D.sizeY` | `r: Rect2D -> float` |
| `_.SizeYSq` | `float` |
| `Rect2D.sizeYSq` | `r: Rect2D -> float` |
| `_.ToString` | `unit -> string` |
| `_.XAxis` | `Vc` |
| `Rect2D.xAxis` | `r: Rect2D -> Vc` |
| `_.XAxisUnit` | `UnitVc` |
| `Rect2D.xAxisUnit` | `r: Rect2D -> UnitVc` |
| `_.XCorner` | `Pt` |
| `Rect2D.xCorner` | `r: Rect2D -> Pt` |
| `_.YAxis` | `Vc` |
| `Rect2D.yAxis` | `r: Rect2D -> Vc` |
| `_.YAxisUnit` | `UnitVc` |
| `Rect2D.yAxisUnit` | `r: Rect2D -> UnitVc` |
| `_.YCorner` | `Pt` |
| `Rect2D.yCorner` | `r: Rect2D -> Pt` |
| **Other static members** | |
| `Rect2D.clipLine` | `line: Line2D -> rect: Rect2D -> Line2D` |
| `Rect2D.createCenteredFromUnitVc` | `sizeX: float -> sizeY: float -> directionX: UnitVc -> center: Pt -> Rect2D` |
| `Rect2D.createCenteredFromVc` | `sizeY: float -> x: Vc -> center: Pt -> Rect2D` |
| `Rect2D.createFrom3Points` | `origin: Pt -> xPt: Pt -> yPt: Pt -> Rect2D` |
| `Rect2D.createFromBounds` | `minX: float * minY: float * maxX: float * maxY: float -> Rect2D` |
| `Rect2D.createFromLine` | `offRight: float -> offLeft: float -> line: Line2D -> Rect2D` |
| `Rect2D.createFromPointsAndVc` | `dirX: Vc -> pts: IList<Pt> -> Rect2D` |
| `Rect2D.createFromUnitVc` | `sizeX: float -> sizeY: float -> directionX: UnitVc -> origin: Pt -> Rect2D` |
| `Rect2D.createFromVc` | `sizeY: float -> x: Vc -> origin: Pt -> Rect2D` |
| `Rect2D.createFromVcs` | `x: Vc -> y: Vc -> origin: Pt -> Rect2D` |
| `Rect2D.createFromVcsUnchecked` | `origin: Pt * x: Vc * y: Vc -> Rect2D` |
| `Rect2D.createUnchecked` | `originX: float * originY: float * xaxisX: float * xaxisY: float * yaxisX: float * yaxisY: float -> Rect2D` |
| `Rect2D.equalsExact` | `a: Rect2D -> b: Rect2D -> bool` |
| `Rect2D.equalsWithin` | `tol: float -> a: Rect2D -> b: Rect2D -> bool` |
| `Rect2D.expand` | `dist: float -> r: Rect2D -> Rect2D` |
| `Rect2D.expandRelative` | `factor: float -> r: Rect2D -> Rect2D` |
| `Rect2D.expandRelativeXY` | `factorX: float -> factorY: float -> r: Rect2D -> Rect2D` |
| `Rect2D.expandXY` | `distX: float -> distY: float -> r: Rect2D -> Rect2D` |
| `Rect2D.fitToPoints` | `pts: IList<Pt> -> refRect: Rect2D -> Rect2D` |
| `Rect2D.fitToPointsXY` | `xys: IList<float> -> refRect: Rect2D -> Rect2D` |
| `Rect2D.grid` | `xCount: int -> yCount: int -> rect: Rect2D -> Pt array array` |
| `Rect2D.gridMaxLength` | `xMaxLen: float -> yMaxLen: float -> rect: Rect2D -> Pt array array` |
| `Rect2D.gridMinLength` | `xMinLen: float -> yMinLen: float -> rect: Rect2D -> Pt array array` |
| `Rect2D.intersectLine` | `line: Line2D -> rect: Rect2D -> float * float` |
| `Rect2D.intersectRay` | `ray: Line2D -> rect: Rect2D -> float * float` |
| `Rect2D.iterPointsCCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` |
| `Rect2D.iterPointsCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` |
| `Rect2D.iterPointsLoopedCCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` |
| `Rect2D.iterPointsLoopedCW` | `action: (float -> float -> unit) -> r: Rect2D -> unit` |
| `Rect2D.moveAlongLocalX` | `distX: float -> r: Rect2D -> Rect2D` |
| `Rect2D.moveAlongLocalY` | `distY: float -> r: Rect2D -> Rect2D` |
| `Rect2D.notEqualsWithin` | `tol: float -> a: Rect2D -> b: Rect2D -> bool` |
| `Rect2D.offset` | `dist: float -> rect: Rect2D -> Rect2D` |
| `Rect2D.offsetCorner` | `rect: Rect2D * corner: int * xOffset: float * yOffset: float * xWidth: float * yHeight: float -> Rect2D` |
| `Rect2D.offsetEdge` | `rect: Rect2D * edgeIdx: int * offEdge: float * width: float * offStart: float * offEnd: float -> Rect2D` |
| `Rect2D.offsetVariable` | `dist: float array -> rect: Rect2D -> Rect2D` |
| `Rect2D.subDivide` | `xCount: int -> yCount: int -> xGap: float -> yGap: float -> rect: Rect2D -> Rect2D array array` |
| `Rect2D.subDivideMaxLength` | `rect: Rect2D * xMaxLen: float * yMaxLen: float * xGap: float * yGap: float -> Rect2D array array` |
| `Rect2D.subDivideMinLength` | `rect: Rect2D * xMinLen: float * yMinLen: float * xGap: float * yGap: float -> Rect2D array array` |
| `Rect2D.tryClipLine` | `line: Line2D -> rect: Rect2D -> Line2D voption` |
| `Rect2D.tryCreateFrom3Points` | `origin: Pt -> xPt: Pt -> yPt: Pt -> Rect2D voption` |
| `Rect2D.tryIntersectLine` | `line: Line2D -> rect: Rect2D -> (float * float) voption` |
| `Rect2D.tryIntersectRay` | `ray: Line2D -> rect: Rect2D -> (float * float) voption` |

## BRect

| BRect | Signature |
|:--|:--|
| `_.MinX` | `float` |
| `_.MinY` | `float` |
| `_.MaxX` | `float` |
| `_.MaxY` | `float` |
| `_.Area` | `float` |
| `BRect.area` | `r: BRect -> float` |
| `_.AsFSharpCode` | `string` |
| `BRect.asFSharpCode` | `r: BRect -> string` |
| `_.AsRect2D` | `Rect2D` |
| `BRect.asRect2D` | `r: BRect -> Rect2D` |
| `_.AsString` | `string` |
| `BRect.asString` | `r: BRect -> string` |
| `_.Center` | `Pt` |
| `BRect.center` | `r: BRect -> Pt` |
| `_.Contains` | `o: BRect -> bool` |
| `BRect.contains` | `rectInside: BRect -> surroundingRect: BRect -> bool` |
| `_.ContainsPt` | `p: Pt -> bool` |
| `BRect.containsPt` | `pt: Pt -> rect: BRect -> bool` |
| `_.ContainsXY` | `x: float * y: float -> bool` |
| `BRect.containsXY` | `x: float -> y: float -> rect: BRect -> bool` |
| `_.CountZeroSides` | `int` |
| `BRect.countZeroSides` | `r: BRect -> int` |
| `_.Diagonal` | `Vc` |
| `BRect.diagonal` | `r: BRect -> Vc` |
| `_.Edge01` | `Line2D` |
| `BRect.edge01` | `r: BRect -> Line2D` |
| `_.Edge03` | `Line2D` |
| `BRect.edge03` | `r: BRect -> Line2D` |
| `_.Edge10` | `Line2D` |
| `BRect.edge10` | `r: BRect -> Line2D` |
| `_.Edge12` | `Line2D` |
| `BRect.edge12` | `r: BRect -> Line2D` |
| `_.Edge21` | `Line2D` |
| `BRect.edge21` | `r: BRect -> Line2D` |
| `_.Edge23` | `Line2D` |
| `BRect.edge23` | `r: BRect -> Line2D` |
| `_.Edge30` | `Line2D` |
| `BRect.edge30` | `r: BRect -> Line2D` |
| `_.Edge32` | `Line2D` |
| `BRect.edge32` | `r: BRect -> Line2D` |
| `_.Edges` | `Line2D array` |
| `BRect.edges` | `r: BRect -> Line2D array` |
| `_.EvaluateAt` | `xParameter: float * yParameter: float -> Pt` |
| `BRect.evaluateAt` | `xParameter: float -> yParameter: float -> r: BRect -> Pt` |
| `_.Expand` | `dist: float -> BRect` |
| `BRect.expand` | `dist: float -> r: BRect -> BRect` |
| `_.ExpandClamped` | `dist: float -> BRect` |
| `BRect.expandClamped` | `dist: float -> r: BRect -> BRect` |
| `_.ExpandClampedXY` | `xDist: float * yDist: float -> BRect` |
| `BRect.expandClampedXY` | `xDist: float -> yDist: float -> r: BRect -> BRect` |
| `_.ExpandXAxis` | `startDist: float * endDist: float -> BRect` |
| `BRect.expandXAxis` | `startDist: float -> endDist: float -> r: BRect -> BRect` |
| `_.ExpandXY` | `xDist: float * yDist: float -> BRect` |
| `BRect.expandXY` | `xDist: float -> yDist: float -> r: BRect -> BRect` |
| `_.ExpandYAxis` | `startDist: float * endDist: float -> BRect` |
| `BRect.expandYAxis` | `startDist: float -> endDist: float -> r: BRect -> BRect` |
| `_.GetEdge` | `edgeIndex: int -> Line2D` |
| `BRect.getEdge` | `edgeIndex: int -> r: BRect -> Line2D` |
| `_.GetLine` | `startPointIndex: int * endPointIndex: int -> Line2D` |
| `BRect.getLine` | `startPointIndex: int -> endPointIndex: int -> r: BRect -> Line2D` |
| `_.GetPoint` | `pointIndex: int -> Pt` |
| `BRect.getPoint` | `pointIndex: int -> r: BRect -> Pt` |
| `_.HasArea` | `bool` |
| `BRect.hasArea` | `r: BRect -> bool` |
| `_.Intersection` | `a: BRect -> BRect` |
| `BRect.intersection` | `a: BRect -> b: BRect -> BRect` |
| `_.IntersectRay` | `ray: Line2D -> float * float` |
| `BRect.intersectRay` | `ray: Line2D -> r: BRect -> float * float` |
| `_.IsLine` | `bool` |
| `BRect.isLine` | `r: BRect -> bool` |
| `_.IsOverlapping` | `a: BRect -> bool` |
| `BRect.isOverlapping` | `a: BRect -> b: BRect -> bool` |
| `_.IsOverlappingOrClose` | `a: BRect * tolerance: float -> bool` |
| `BRect.isOverlappingOrClose` | `tolerance: float -> a: BRect -> b: BRect -> bool` |
| `_.IsPoint` | `bool` |
| `BRect.isPoint` | `r: BRect -> bool` |
| `_.IsTouching` | `other: BRect * ?tolerance: float -> bool` |
| `BRect.isTouching` | `tolerance: float -> other: BRect -> this: BRect -> bool` |
| `_.IsValid` | `bool` |
| `BRect.isValid` | `r: BRect -> bool` |
| `_.IsZero` | `bool` |
| `BRect.isZero` | `r: BRect -> bool` |
| `_.LongestEdge` | `float` |
| `BRect.longestEdge` | `r: BRect -> float` |
| `_.MaxPt` | `Pt` |
| `BRect.maxPt` | `r: BRect -> Pt` |
| `_.MinPt` | `Pt` |
| `BRect.minPt` | `r: BRect -> Pt` |
| `_.Points` | `Pt array` |
| `BRect.points` | `r: BRect -> Pt array` |
| `_.PointsLooped` | `Pt array` |
| `BRect.pointsLooped` | `r: BRect -> Pt array` |
| `_.Pt0` | `Pt` |
| `BRect.pt0` | `r: BRect -> Pt` |
| `_.Pt1` | `Pt` |
| `BRect.pt1` | `r: BRect -> Pt` |
| `_.Pt2` | `Pt` |
| `BRect.pt2` | `r: BRect -> Pt` |
| `_.Pt3` | `Pt` |
| `BRect.pt3` | `r: BRect -> Pt` |
| `_.ShortestEdge` | `float` |
| `BRect.shortestEdge` | `r: BRect -> float` |
| `_.SizeX` | `float` |
| `BRect.sizeX` | `r: BRect -> float` |
| `_.SizeY` | `float` |
| `BRect.sizeY` | `r: BRect -> float` |
| `_.ToString` | `unit -> string` |
| `_.TouchingSide` | `other: BRect * ?tolerance: float -> int` |
| `BRect.touchingSide` | `other: BRect -> tolerance: float -> this: BRect -> int` |
| `_.TryIntersection` | `a: BRect -> BRect voption` |
| `BRect.tryIntersection` | `a: BRect -> b: BRect -> BRect voption` |
| `_.TryIntersectRay` | `ray: Line2D -> (float * float) voption` |
| `BRect.tryIntersectRay` | `ray: Line2D -> r: BRect -> (float * float) voption` |
| `_.Union` | `b: BRect -> BRect` |
| `BRect.union` | `a: BRect -> b: BRect -> BRect` |
| `_.UnionPt` | `p: Pt -> BRect` |
| `BRect.unionPt` | `p: Pt -> r: BRect -> BRect` |
| **Other static members** | |
| `BRect.create` | `a: Pt -> b: Pt -> BRect` |
| `BRect.createCentered` | `sizeX: float -> sizeY: float -> center: Pt -> BRect` |
| `BRect.createFromIList` | `ps: IList<Pt> -> BRect` |
| `BRect.createFromLine` | `l: Line2D -> BRect` |
| `BRect.createFromRect2D` | `r: Rect2D -> BRect` |
| `BRect.createFromRect3D` | `r: Rect3D -> BRect` |
| `BRect.createFromSeq` | `ps: Pt seq -> BRect` |
| `BRect.createUnchecked` | `minX: float * minY: float * maxX: float * maxY: float -> BRect` |
| `BRect.createXY` | `ptAx: float * ptAy: float * ptBx: float * ptBy: float -> BRect` |
| `BRect.equalsExact` | `a: BRect -> b: BRect -> bool` |
| `BRect.equalsWithin` | `tol: float -> a: BRect -> b: BRect -> bool` |
| `BRect.expandRelative` | `factor: float -> r: BRect -> BRect` |
| `BRect.expandRelativeXY` | `factorX: float -> factorY: float -> r: BRect -> BRect` |
| `BRect.move` | `v: Vc -> r: BRect -> BRect` |
| `BRect.moveX` | `translation: float -> r: BRect -> BRect` |
| `BRect.moveY` | `translation: float -> r: BRect -> BRect` |
| `BRect.notEqualsWithin` | `tol: float -> a: BRect -> b: BRect -> bool` |
| `BRect.scale` | `factor: float -> r: BRect -> BRect` |

## Tria2D

| Tria2D | Signature |
|:--|:--|
| `Tria2D.area` | `a: Pt -> b: Pt -> c: Pt -> float` |
| `Tria2D.areaDouble` | `a: Pt -> b: Pt -> c: Pt -> float` |
| `Tria2D.areaSigned` | `a: Pt -> b: Pt -> c: Pt -> float` |
| `Tria2D.det` | `a: Pt * b: Pt * c: Pt -> float` |
| `Tria2D.isLinear` | `a: Pt -> b: Pt -> c: Pt -> bool` |
| `Tria2D.isLinearFast` | `a: Pt -> b: Pt -> c: Pt -> bool` |
| `Tria2D.isLinearFastWithin` | `maxAreaParallelogram: float -> a: Pt -> b: Pt -> c: Pt -> bool` |
| `Tria2D.isLinearWithin` | `distanceTolerance: float -> a: Pt -> b: Pt -> c: Pt -> bool` |
| `Tria2D.offset` | `dist: float -> a: Pt -> b: Pt -> c: Pt -> Pt * Pt * Pt` |
| `Tria2D.offsetPt` | `dist: float -> prev: Pt -> next: Pt -> ptToOffset: Pt -> Pt` |
| `Tria2D.offsetPtVariable` | `distPrev: float -> distNext: float -> prev: Pt -> next: Pt -> ptToOffset: Pt -> Pt` |
| `Tria2D.offsetPtVariableByNormals` | `prevDist: float -> nextDist: float -> prevN: UnitVc -> nextN: UnitVc -> ptToOffset: Pt -> Pt` |
| `Tria2D.tryOffsetPtVariable` | `distPrev: float -> distNext: float -> prev: Pt -> next: Pt -> ptToOffset: Pt -> Pt voption` |
| `Tria2D.tryOffsetPtVariableByNormals` | `prevDist: float -> nextDist: float -> prevN: UnitVc -> nextN: UnitVc -> ptToOffset: Pt -> Pt voption` |

## Points2D

| Points2D | Signature |
|:--|:--|
| `Points2D.center` | `pts: IList<Pt> -> Pt` |
| `Points2D.closestPoint` | `pt: Pt -> pts: IList<Pt> -> Pt` |
| `Points2D.closestPointIndex` | `pt: Pt -> pts: IList<Pt> -> int` |
| `Points2D.closestPointsIndices` | `xs: IList<Pt> -> ys: IList<Pt> -> int * int` |
| `Points2D.getSignedArea` | `ps: IList<Pt> -> float` |
| `Points2D.minDistanceBetweenPointSets` | `xs: IList<Pt> -> ys: IList<Pt> -> float` |
| `Points2D.mostDistantPoint` | `checkAgainst: IList<Pt> -> findPointFrom: IList<Pt> -> Pt` |
| `Points2D.mostDistantPointIndices` | `checkAgainst: IList<Pt> -> findPointFrom: IList<Pt> -> int * int` |

## module Offset2D

| Offset2D | Signature |
|:--|:--|
| `Offset2D.makeOffsetDirections` | `xys: ResizeArray<float> -> ResizeArray<float>` |
| `Offset2D.makeUnitTangents` | `xys: ResizeArray<float> -> ResizeArray<float>` |
| `Offset2D.offset` | `dist: float -> xys: ResizeArray<float> -> ResizeArray<float>` |
| `Offset2D.offsetCustom` | `xys: ResizeArray<float> * distance: float * uTurnBehavior: UTurn * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetVariable` | `dists: IList<float> -> xys: ResizeArray<float> -> ResizeArray<float>` |
| `Offset2D.offsetVariableCustom` | `xys: ResizeArray<float> * distances: IList<float> * varDistParallelBehavior: VarDistParallel * uTurnBehavior: UTurn * useVarDistParallelBehaviorBelow: float<cosine> * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetVariableWithDirections` | `xys: ResizeArray<float> * nDirs: ResizeArray<float> * dists: IList<float> * varDistParallelBehavior: VarDistParallel * uTurnBehavior: UTurn * useVarDistParallelBehaviorBelow: float<cosine> * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.offsetWithDirections` | `xys: ResizeArray<float> * dirs: ResizeArray<float> * dist: float * uTurnBehavior: UTurn * useUTurnBehaviorAbove: float<cosine> -> ResizeArray<float>` |
| `Offset2D.removeUTurns` | `xys: ResizeArray<float> * ns: ResizeArray<float> * minCos: float<cosine> -> ResizeArray<float>` |
| `Offset2D.setOffCorner` | `res: ResizeArray<float> * x: float * y: float * dist: float * nPrevX: float * nPrevY: float * nNextX: float * nNextY: float * cosine: float -> unit` |

## Offset2D.UTurn

| UTurn | Signature |
|:--|:--|
| `Fail` | `UTurn = 1` |
| `Chamfer` | `UTurn = 2` |
| `UseThreshold` | `UTurn = 3` |

## Offset2D.VarDistParallel

| VarDistParallel | Signature |
|:--|:--|
| `Fail` | `VarDistParallel = 1` |
| `Skip` | `VarDistParallel = 2` |
| `Proportional` | `VarDistParallel = 3` |
| `Project` | `VarDistParallel = 4` |
| `StepWithTwoPoints` | `VarDistParallel = 5` |

## Polyline2D

| Polyline2D | Signature |
|:--|:--|
| `new` | `capacity: int -> Polyline2D` |
| `_.AddPoint` | `pt: Pt -> unit` |
| `Polyline2D.addPoint` | `pt: Pt -> p: Polyline2D -> unit` |
| `_.AddXY` | `x: float * y: float -> unit` |
| `Polyline2D.addXY` | `x: float -> y: float -> p: Polyline2D -> unit` |
| `_.Area` | `float` |
| `Polyline2D.area` | `p: Polyline2D -> float` |
| `_.AsFSharpCode` | `string` |
| `Polyline2D.asFSharpCode` | `p: Polyline2D -> string` |
| `_.AsPoints` | `ResizeArray<Pt>` |
| `Polyline2D.asPoints` | `p: Polyline2D -> ResizeArray<Pt>` |
| `_.AsString` | `string` |
| `Polyline2D.asString` | `p: Polyline2D -> string` |
| `_.BoundingRectangle` | `BRect` |
| `Polyline2D.boundingRectangle` | `p: Polyline2D -> BRect` |
| `_.Center` | `Pt` |
| `Polyline2D.center` | `p: Polyline2D -> Pt` |
| `_.Clone` | `unit -> Polyline2D` |
| `Polyline2D.clone` | `p: Polyline2D -> Polyline2D` |
| `_.Close` | `?toleranceForAddingPoint: float -> unit` |
| `Polyline2D.close` | `toleranceForAddingPoint: float -> pl: Polyline2D -> Polyline2D` |
| `_.ClosestParameter` | `p: Pt -> float` |
| `Polyline2D.closestParameter` | `pt: Pt -> pl: Polyline2D -> float` |
| `_.ClosestParameterXY` | `x: float * y: float -> float` |
| `Polyline2D.closestParameterXY` | `x: float -> y: float -> pl: Polyline2D -> float` |
| `_.ClosestPoint` | `p: Pt -> Pt` |
| `Polyline2D.closestPoint` | `pt: Pt -> pl: Polyline2D -> Pt` |
| `_.ClosestPointIndex` | `p: Pt -> int` |
| `Polyline2D.closestPointIndex` | `pt: Pt -> pl: Polyline2D -> int` |
| `_.ContainsPt` | `pt: Pt -> bool` |
| `Polyline2D.containsPt` | `pt: Pt -> pl: Polyline2D -> bool` |
| `_.ContainsXY` | `x: float * y: float -> bool` |
| `Polyline2D.containsXY` | `x: float -> y: float -> pl: Polyline2D -> bool` |
| `_.DistanceToPt` | `p: Pt -> float` |
| `Polyline2D.distanceToPt` | `pt: Pt -> pl: Polyline2D -> float` |
| `_.DistanceToPtSigned` | `pt: Pt -> float` |
| `Polyline2D.distanceToPtSigned` | `pt: Pt -> pl: Polyline2D -> float` |
| `_.DistanceToXY` | `x: float * y: float -> float` |
| `Polyline2D.distanceToXY` | `x: float -> y: float -> pl: Polyline2D -> float` |
| `_.DistanceToXYSigned` | `x: float * y: float -> float` |
| `Polyline2D.distanceToXYSigned` | `x: float -> y: float -> pl: Polyline2D -> float` |
| `_.Duplicate` | `unit -> Polyline2D` |
| `Polyline2D.duplicate` | `p: Polyline2D -> Polyline2D` |
| `_.End` | `Pt with get, set` |
| `_.EnsureClockwise` | `unit -> unit` |
| `Polyline2D.ensureClockwise` | `pl: Polyline2D -> Polyline2D` |
| `_.EnsureCounterClockwise` | `unit -> unit` |
| `Polyline2D.ensureCounterClockwise` | `pl: Polyline2D -> Polyline2D` |
| `_.EvaluateAt` | `t: float -> Pt` |
| `Polyline2D.evaluateAt` | `t: float -> pl: Polyline2D -> Pt` |
| `_.FindLabelPoint` | `precision: float -> Pt * float` |
| `Polyline2D.findLabelPoint` | `precision: float -> pl: Polyline2D -> Pt * float` |
| `_.FirstPoint` | `Pt with get, set` |
| `Polyline2D.firstPoint` | `p: Polyline2D -> Pt` |
| `_.FirstSegment` | `Line2D` |
| `Polyline2D.firstSegment` | `p: Polyline2D -> Line2D` |
| `_.GetPoint` | `pointIndex: int -> Pt` |
| `Polyline2D.getPoint` | `pointIndex: int -> p: Polyline2D -> Pt` |
| `_.GetSegment` | `i: int -> Line2D` |
| `Polyline2D.getSegment` | `i: int -> p: Polyline2D -> Line2D` |
| `_.GetX` | `pointIndex: int -> float` |
| `Polyline2D.getX` | `pointIndex: int -> p: Polyline2D -> float` |
| `_.GetY` | `pointIndex: int -> float` |
| `Polyline2D.getY` | `pointIndex: int -> p: Polyline2D -> float` |
| `_.IsAlmostClosed` | `tolerance: float -> bool` |
| `Polyline2D.isAlmostClosed` | `tolerance: float -> p: Polyline2D -> bool` |
| `_.IsClockwise` | `bool` |
| `Polyline2D.isClockwise` | `p: Polyline2D -> bool` |
| `_.IsClosed` | `bool` |
| `Polyline2D.isClosed` | `p: Polyline2D -> bool` |
| `_.IsCounterClockwise` | `bool` |
| `Polyline2D.isCounterClockwise` | `p: Polyline2D -> bool` |
| `_.LastPoint` | `Pt with get, set` |
| `Polyline2D.lastPoint` | `p: Polyline2D -> Pt` |
| `_.LastSegment` | `Line2D` |
| `Polyline2D.lastSegment` | `p: Polyline2D -> Line2D` |
| `_.Length` | `float` |
| `Polyline2D.length` | `p: Polyline2D -> float` |
| `_.Move` | `v: Vc -> unit` |
| `Polyline2D.move` | `v: Vc -> pl: Polyline2D -> Polyline2D` |
| `_.MovePoint` | `pointIndex: int * v: Vc -> unit` |
| `Polyline2D.movePoint` | `pointIndex: int -> v: Vc -> p: Polyline2D -> unit` |
| `_.MovePointPreservingClosure` | `pointIndex: int * v: Vc -> unit` |
| `Polyline2D.movePointPreservingClosure` | `pointIndex: int -> v: Vc -> p: Polyline2D -> unit` |
| `_.MoveX` | `distance: float -> unit` |
| `Polyline2D.moveX` | `distance: float -> pl: Polyline2D -> Polyline2D` |
| `_.MoveXY` | `pointIndex: int * x: float * y: float -> unit` |
| `Polyline2D.moveXY` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` |
| `_.MoveXYPreservingClosure` | `pointIndex: int * x: float * y: float -> unit` |
| `Polyline2D.moveXYPreservingClosure` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` |
| `_.MoveY` | `distance: float -> unit` |
| `Polyline2D.moveY` | `distance: float -> pl: Polyline2D -> Polyline2D` |
| `_.PointCount` | `int` |
| `Polyline2D.pointCount` | `p: Polyline2D -> int` |
| `_.RemoveDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> unit` |
| `Polyline2D.removeDuplicateAndCollinearPoints` | `angleTolerance: float<cosine> -> distanceTolerance: float -> pl: Polyline2D -> Polyline2D` |
| `_.RemoveDuplicatePoints` | `distanceTolerance: float -> unit` |
| `Polyline2D.removeDuplicatePoints` | `distanceTolerance: float -> pl: Polyline2D -> Polyline2D` |
| `_.RemoveDuplicatePointsAndReport` | `distanceTolerance: float -> ResizeArray<Pt>` |
| `Polyline2D.removeDuplicatePointsAndReport` | `distanceTolerance: float -> pl: Polyline2D -> Polyline2D * ResizeArray<Pt>` |
| `_.RemoveDuplicatePointsFaithfully` | `distanceTolerance: float -> unit` |
| `Polyline2D.removeDuplicatePointsFaithfully` | `distanceTolerance: float -> pl: Polyline2D -> Polyline2D` |
| `_.RemoveUTurns` | `minCos: float<cosine> -> unit` |
| `Polyline2D.removeUTurns` | `minCos: float<cosine> -> polyLine: Polyline2D -> Polyline2D` |
| `_.RemoveUTurnsDeeply` | `minCos: float<cosine> -> unit` |
| `Polyline2D.removeUTurnsDeeply` | `minCos: float<cosine> -> polyLine: Polyline2D -> Polyline2D` |
| `_.Reverse` | `unit -> unit` |
| `Polyline2D.reverse` | `p: Polyline2D -> Polyline2D` |
| `_.Rotate` | `r: Rotation2D -> unit` |
| `Polyline2D.rotate` | `r: Rotation2D -> pl: Polyline2D -> Polyline2D` |
| `_.RotateAround` | `cen: Pt -> r: Rotation2D -> unit` |
| `Polyline2D.rotateAround` | `cen: Pt -> r: Rotation2D -> pl: Polyline2D -> Polyline2D` |
| `_.RotateDegrees` | `angDegree: float -> unit` |
| `Polyline2D.rotateDegrees` | `angDegree: float -> pl: Polyline2D -> Polyline2D` |
| `_.RotateDegreesAround` | `cen: Pt -> angDegree: float -> unit` |
| `Polyline2D.rotateDegreesAround` | `cen: Pt -> angDegree: float -> pl: Polyline2D -> Polyline2D` |
| `_.RotateRadians` | `angRadians: float -> unit` |
| `Polyline2D.rotateRadians` | `angRadians: float -> pl: Polyline2D -> Polyline2D` |
| `_.RotateRadiansAround` | `cen: Pt -> angRadians: float -> unit` |
| `Polyline2D.rotateRadiansAround` | `cen: Pt -> angRadians: float -> pl: Polyline2D -> Polyline2D` |
| `_.Scale` | `factor: float -> unit` |
| `Polyline2D.scale` | `factor: float -> pl: Polyline2D -> Polyline2D` |
| `_.ScaleOn` | `cen: Pt -> factor: float -> unit` |
| `Polyline2D.scaleOn` | `cen: Pt -> factor: float -> pl: Polyline2D -> Polyline2D` |
| `_.SecondLastPoint` | `Pt with get, set` |
| `Polyline2D.secondLastPoint` | `p: Polyline2D -> Pt` |
| `_.SecondPoint` | `Pt with get, set` |
| `Polyline2D.secondPoint` | `p: Polyline2D -> Pt` |
| `_.SegmentCount` | `int` |
| `Polyline2D.segmentCount` | `p: Polyline2D -> int` |
| `_.Segments` | `ResizeArray<Line2D>` |
| `Polyline2D.segments` | `p: Polyline2D -> ResizeArray<Line2D>` |
| `_.SegmentVectors` | `ResizeArray<Vc>` |
| `Polyline2D.segmentVectors` | `p: Polyline2D -> ResizeArray<Vc>` |
| `_.SegmentVectorsXY` | `ResizeArray<float>` |
| `Polyline2D.segmentVectorsXY` | `p: Polyline2D -> ResizeArray<float>` |
| `_.SetPoint` | `pointIndex: int * pt: Pt -> unit` |
| `Polyline2D.setPoint` | `pointIndex: int -> pt: Pt -> p: Polyline2D -> unit` |
| `_.SetPointPreservingClosure` | `pointIndex: int * pt: Pt -> unit` |
| `Polyline2D.setPointPreservingClosure` | `pointIndex: int -> pt: Pt -> p: Polyline2D -> unit` |
| `_.SetXY` | `pointIndex: int * x: float * y: float -> unit` |
| `Polyline2D.setXY` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` |
| `_.SetXYPreservingClosure` | `pointIndex: int * x: float * y: float -> unit` |
| `Polyline2D.setXYPreservingClosure` | `pointIndex: int -> x: float -> y: float -> p: Polyline2D -> unit` |
| `_.SignedArea` | `float` |
| `Polyline2D.signedArea` | `p: Polyline2D -> float` |
| `_.Start` | `Pt with get, set` |
| `Polyline2D.start` | `p: Polyline2D -> Pt` |
| `_.ToString` | `unit -> string` |
| `_.WindingNumber` | `point: Pt -> int` |
| `Polyline2D.windingNumber` | `point: Pt -> pl: Polyline2D -> int` |
| `_.XYs` | `ResizeArray<float>` |
| `Polyline2D.xys` | `p: Polyline2D -> ResizeArray<float>` |
| **Other static members** | |
| `Polyline2D.createEmpty` | `capacity: int -> Polyline2D` |
| `Polyline2D.createFromBRectCCW` | `r: BRect -> Polyline2D` |
| `Polyline2D.createFromBRectCW` | `r: BRect -> Polyline2D` |
| `Polyline2D.createFromMembersXY` | `xyObjs: ^T seq -> Polyline2D` |
| `Polyline2D.createFromMembersxy` | `xyObjs: ^T seq -> Polyline2D` |
| `Polyline2D.createFromPoints` | `points: Pt seq -> Polyline2D` |
| `Polyline2D.createFromRectCCW` | `r: Rect2D -> Polyline2D` |
| `Polyline2D.createFromRectCW` | `r: Rect2D -> Polyline2D` |
| `Polyline2D.createFromXYs` | `xys: ResizeArray<float> -> Polyline2D` |
| `Polyline2D.end'` | `p: Polyline2D -> Pt` |
| `Polyline2D.equalsExact` | `pl1: Polyline2D -> pl2: Polyline2D -> bool` |
| `Polyline2D.equalsWithin` | `tol: float -> pl1: Polyline2D -> pl2: Polyline2D -> bool` |
| `Polyline2D.findAllSelfIntersections` | `pl: Polyline2D -> ResizeArray<Pt * int * int>` |
| `Polyline2D.iter` | `action: (float -> float -> unit) -> pl: Polyline2D -> unit` |
| `Polyline2D.iteri` | `action: (int -> float -> float -> unit) -> pl: Polyline2D -> unit` |
| `Polyline2D.iteriPt` | `action: (int -> Pt -> unit) -> pl: Polyline2D -> unit` |
| `Polyline2D.iterLineSegments` | `action: (Line2D -> unit) -> pl: Polyline2D -> unit` |
| `Polyline2D.iterPt` | `action: (Pt -> unit) -> pl: Polyline2D -> unit` |
| `Polyline2D.iterSegments` | `action: (float -> float -> float -> float -> unit) -> pl: Polyline2D -> unit` |
| `Polyline2D.map` | `mapping: (float -> float -> Pt) -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.mapi` | `mapping: (int -> float -> float -> Pt) -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.mapiPt` | `mapping: (int -> Pt -> Pt) -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.mapPt` | `mapping: (Pt -> Pt) -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.offset` | `offsetDistance: float -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.offsetCustom` | `polyLine: Polyline2D * constantOffsetDistance: float * ?loop: bool * ?checkOrientation: bool * ?uTurnBehavior: UTurn * ?useUTurnBehaviorAbove: float<cosine> -> Polyline2D` |
| `Polyline2D.offsetVariable` | `multipleOffsetDistances: IList<float> -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.offsetVariableCustom` | `polyLine: Polyline2D * multipleOffsetDistances: IList<float> * ?loop: bool * ?checkOrientation: bool * ?varDistParallelBehavior: VarDistParallel * ?uTurnBehavior: UTurn * ?useVarDistParallelBehaviorBelow: float<cosine> * ?useUTurnBehaviorAbove: float<cosine> -> Polyline2D` |
| `Polyline2D.subPolyline` | `a: float -> b: float -> pl: Polyline2D -> Polyline2D` |
| `Polyline2D.tryFind` | `condition: (float -> float -> bool) -> pl: Polyline2D -> Pt voption` |
| `Polyline2D.tryFindIndex` | `condition: (float -> float -> bool) -> pl: Polyline2D -> int voption` |
| `Polyline2D.tryFindLast` | `condition: (float -> float -> bool) -> pl: Polyline2D -> Pt voption` |
| `Polyline2D.tryFindLastIndex` | `condition: (float -> float -> bool) -> pl: Polyline2D -> int voption` |
| `Polyline2D.tryFindSelfIntersection` | `pl: Polyline2D -> (Pt * int * int) voption` |

## Topology2D

| Topology2D | Signature |
|:--|:--|
| `Topology2D.join` | `getLine: ('T -> Line2D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T>>` |
| `Topology2D.joinReversing` | `getLine: ('T -> Line2D) -> splitDistance: float -> xs: ResizeArray<'T> -> ResizeArray<ResizeArray<'T * bool>>` |
| `Topology2D.sortToLoop` | `getLine: ('T -> Line2D) -> ts: ResizeArray<'T> -> unit` |
| `Topology2D.sortToLoopWithReversing` | `getLine: ('T -> Line2D) -> reverseInPlace: (int -> 'T -> unit) -> ts: ResizeArray<'T> -> unit` |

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
