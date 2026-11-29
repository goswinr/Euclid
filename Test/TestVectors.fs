module TestVectors

open Euclid

open EuclidTestSupport

let tol = Accuracy.veryHigh
let tolMed = Accuracy.medium

// Angles in degrees with interpolation factors, for the slerp tests.
// The factors include full turns in both directions, and the angles include almost parallel and almost opposite vectors.
let slerpCases =
    [
        90.0  , [0.0; 0.25; 0.5; 1.0; 1.5; 2.0; 3.0; 5.0; 50.3; -1.0; -3.0; -4.0; -4.5; -5.0; -5.5; -6.5; -9.0]
        45.0  , [0.3; 1.0; 11.0; -7.0; -8.5; -10.0]
        170.0 , [0.5; 1.0; 1.5; -1.0; -2.0; -2.5; -3.0]
        179.94, [0.5; 1.0; -2.5]
        179.96, [0.5; 1.0; -2.5]
        179.99, [0.5; 1.0; 3.0]
        0.06  , [0.5; 1.0; 1000.0; -1000.0]
        0.049 , [0.0; 0.5; 1.0; 1000.0; -1000.0]
        1e-4  , [0.5; 1.0; 1000.0; -1000.0]
    ]

let toRad (degrees:float) : float =
    degrees * System.Math.PI / 180.0

/// Rotates a 2D unit-vector counter-clockwise by an angle in radians.
let rotated2 (u:UnitVc) (radians:float) : UnitVc =
    let s, c = sin radians, cos radians
    UnitVc.createUnchecked (u.X*c - u.Y*s, u.X*s + u.Y*c)

/// Rotates a 3D unit-vector by an angle in radians around an axis that is perpendicular to it.
let rotated3 (axis:UnitVec) (u:UnitVec) (radians:float) : UnitVec =
    let p = UnitVec.cross (axis, u)
    let s, c = sin radians, cos radians
    UnitVec.createUnchecked (u.X*c + p.X*s, u.Y*c + p.Y*s, u.Z*c + p.Z*s)

let tests =
    testList "Basic Vector and Point Types" [
        test "unit-vector angle functions preserve dimensional sign conventions" {
            let a = UnitVec.create 1. 2. 2.
            let perpendicular = UnitVec.create 2. (-2.) 1.
            let acute = UnitVec.createFromVec (a.AsVec + perpendicular.AsVec)
            let obtuse = UnitVec.createFromVec (-a.AsVec + perpendicular.AsVec)
            Expect.floatClose tol (UnitVec.sine a acute) (sqrt 0.5) "acute sine"
            Expect.floatClose tol (UnitVec.sine acute a) (sqrt 0.5) "unsigned sine"
            Expect.floatClose tol (UnitVec.tangent a acute) 1. "acute tangent"
            Expect.floatClose tol (UnitVec.tangent a obtuse) -1. "obtuse tangent"
            Expect.equal (UnitVec.sine a a) 0. "parallel"
            Expect.equal (UnitVec.sine a -a) 0. "opposite"
            Expect.isTrue (System.Double.IsPositiveInfinity(UnitVec.tangent UnitVec.XAxis UnitVec.YAxis)) "perpendicular infinity"
            Expect.equal (UnitVc.sine UnitVc.XAxis UnitVc.YAxis) 1. "2D CCW sign"
            Expect.equal (UnitVc.sine UnitVc.YAxis UnitVc.XAxis) -1. "2D CW sign"
        }
        test "Vc comparison wrappers handle short vectors and orientation" {
            let other = UnitVc.create 3. 4.
            Expect.isTrue (Vc.isParallelAndOrientedToUnitVc Cosine.``0.25`` other (Vc(6.,8.))) "parallel"
            Expect.isFalse (Vc.isParallelAndOrientedToUnitVc Cosine.``0.25`` other (Vc(-6.,-8.))) "opposite"
            Expect.isTrue (Vc.isPerpendicularToUnitVc Cosine.``89.75`` other (Vc(-8.,6.))) "perpendicular"
            for v in [Vc(0.,0.);Vc(1e-14,0.)] do
                Expect.throws (fun () -> Vc.isParallelAndOrientedToUnitVc Cosine.``0.25`` other v |> ignore) "short parallel"
                Expect.throws (fun () -> Vc.isPerpendicularToUnitVc Cosine.``89.75`` other v |> ignore) "short perpendicular"
        }

        testList "Pt (2D Point)" [
            test "create 2D point" {
                let pt = Pt(1.0, 2.0)
                "X is 1.0" |> Expect.floatClose tol pt.X 1.0
                "Y is 2.0" |> Expect.floatClose tol pt.Y 2.0
            }

            test "distance between points" {
                let pt1 = Pt(0.0, 0.0)
                let pt2 = Pt(3.0, 4.0)
                let dist = Pt.distance pt1 pt2
                "distance is 5.0" |> Expect.floatClose tol dist 5.0
            }

            test "distanceSq between points" {
                let pt1 = Pt(0.0, 0.0)
                let pt2 = Pt(3.0, 4.0)
                let distSq = Pt.distanceSq pt1 pt2
                "distanceSq is 25.0" |> Expect.floatClose tol distSq 25.0
            }

            test "point addition with vector" {
                let pt = Pt(1.0, 2.0)
                let vc = Vc(3.0, 4.0)
                let result = pt + vc
                "result X is 4.0" |> Expect.floatClose tol result.X 4.0
                "result Y is 6.0" |> Expect.floatClose tol result.Y 6.0
            }

            test "point subtraction yields vector" {
                let pt1 = Pt(5.0, 7.0)
                let pt2 = Pt(2.0, 3.0)
                let vc = pt1 - pt2
                "vector X is 3.0" |> Expect.floatClose tol vc.X 3.0
                "vector Y is 4.0" |> Expect.floatClose tol vc.Y 4.0
            }

            test "direction2PiFromTo uses natural (fromPt, toPt) order" {
                let o = Pt(0.0, 0.0)
                // angle from origin towards +Y is pi/2
                "from origin to +Y" |> Expect.floatClose tol (Pt.direction2PiFromTo o (Pt(0.0, 1.0))) (System.Math.PI / 2.0)
                // angle from origin towards +X is 0
                "from origin to +X" |> Expect.floatClose tol (Pt.direction2PiFromTo o (Pt(1.0, 0.0))) 0.0
                "direction360FromTo from origin to +Y is 90" |> Expect.floatClose tol (Pt.direction360FromTo o (Pt(0.0, 1.0))) 90.0
            }

            test "directionDiamondFromTo uses natural (fromPt, toPt) order like 3D" {
                let a = Pt(3.0, -2.0)
                let b = Pt(1.5, 2.0) // b - a = (-1.5, 4.0), between 90 and 180 degrees
                let d = Pt.directionDiamondFromTo a b
                "same as instance member" |> Expect.floatClose tol d (a.DirectionDiamondTo b)
                "same as 3D" |> Expect.floatClose tol d (Pnt.directionDiamondInXYFromTo (Pnt(a.X, a.Y, 5.0)) (Pnt(b.X, b.Y, -1.0)))
                "diamond angle between 1.0 and 2.0" |> Expect.isTrue (d > 1.0 && d < 2.0)
            }
        ]

        testList "Vc (2D Vector)" [
            test "create 2D vector" {
                let vc = Vc(3.0, 4.0)
                "X is 3.0" |> Expect.floatClose tol vc.X 3.0
                "Y is 4.0" |> Expect.floatClose tol vc.Y 4.0
            }

            test "vector length" {
                let vc = Vc(3.0, 4.0)
                let len = vc.Length
                "length is 5.0" |> Expect.floatClose tol len 5.0
            }

            test "vector lengthSq" {
                let vc = Vc(3.0, 4.0)
                let lenSq = vc.LengthSq
                "lengthSq is 25.0" |> Expect.floatClose tol lenSq 25.0
            }

            test "vector addition" {
                let vc1 = Vc(1.0, 2.0)
                let vc2 = Vc(3.0, 4.0)
                let result = vc1 + vc2
                "result X is 4.0" |> Expect.floatClose tol result.X 4.0
                "result Y is 6.0" |> Expect.floatClose tol result.Y 6.0
            }

            test "vector subtraction" {
                let vc1 = Vc(5.0, 7.0)
                let vc2 = Vc(2.0, 3.0)
                let result = vc1 - vc2
                "result X is 3.0" |> Expect.floatClose tol result.X 3.0
                "result Y is 4.0" |> Expect.floatClose tol result.Y 4.0
            }

            test "vector scalar multiplication" {
                let vc = Vc(2.0, 3.0)
                let result = vc * 2.0
                "result X is 4.0" |> Expect.floatClose tol result.X 4.0
                "result Y is 6.0" |> Expect.floatClose tol result.Y 6.0
            }

            test "vector scalar division" {
                let vc = Vc(6.0, 8.0)
                let result = vc / 2.0
                "result X is 3.0" |> Expect.floatClose tol result.X 3.0
                "result Y is 4.0" |> Expect.floatClose tol result.Y 4.0
            }

            test "angleDiamond uses natural (a, b) order" {
                // diamond angle CCW from +X to +Y is 1.0 (a quarter turn)
                "from +X to +Y is 1.0" |> Expect.floatClose tol (Vc.angleDiamond (Vc(1.0, 0.0)) (Vc(0.0, 1.0))) 1.0
                // the reverse direction is 3.0 (three quarter turns CCW)
                "from +Y to +X is 3.0" |> Expect.floatClose tol (Vc.angleDiamond (Vc(0.0, 1.0)) (Vc(1.0, 0.0))) 3.0
            }

            test "isParallelToUnitVc ignores orientation and fails on zero length" {
                let u = UnitVc.create 3.0 4.0
                let v = Vc(6.0, 8.0)
                "same direction" |> Expect.isTrue (Vc.isParallelToUnitVc Cosine.``0.25`` u v)
                "opposite direction" |> Expect.isTrue (Vc.isParallelToUnitVc Cosine.``0.25`` u (Vc(-0.3, -0.4)))
                "0.1 degrees off is within 0.25 degrees" |> Expect.isTrue (Vc.isParallelToUnitVc Cosine.``0.25`` u (v.RotateDegrees 0.1))
                let off = v.RotateDegrees 1.0
                "1 degree off is outside 0.25 degrees" |> Expect.isFalse (Vc.isParallelToUnitVc Cosine.``0.25`` u off)
                "1 degree off is within 2.5 degrees" |> Expect.isTrue (Vc.isParallelToUnitVc Cosine.``2.5`` u off)
                "perpendicular" |> Expect.isFalse (Vc.isParallelToUnitVc Cosine.``0.25`` u (Vc(-4.0, 3.0)))
                "static matches member" |> Expect.equal (Vc.isParallelToUnitVc Cosine.``2.5`` u off) (off.IsParallelTo(u, Cosine.``2.5``))
                "zero length fails" |> Expect.throws (fun () -> Vc.isParallelToUnitVc Cosine.``0.25`` u Vc.Zero |> ignore)
                "very short fails" |> Expect.throws (fun () -> Vc.isParallelToUnitVc Cosine.``0.25`` u (Vc(1e-13, 0.0)) |> ignore)
            }
        ]

        testList "UnitVc (2D Unit Vector)" [
            test "create unit vector from components" {
                let uvc = UnitVc.create 3.0 4.0
                "X and Y are normalized" |> Expect.isTrue (abs(uvc.X * uvc.X + uvc.Y * uvc.Y - 1.0) < 1e-9)
            }

            test "unit vector X and Y components" {
                let uvc = UnitVc.create 3.0 4.0
                "X is 0.6" |> Expect.floatClose tolMed uvc.X 0.6
                "Y is 0.8" |> Expect.floatClose tolMed uvc.Y 0.8
            }

            test "create unit vector from zero throws" {
                let f() = UnitVc.create 0.0 0.0 |> ignore
                "throws on zero vector" |> Expect.throws f
            }

            test "create unit vector from very small throws" {
                let f() = UnitVc.create 1e-15 0.0 |> ignore
                "throws on very small vector" |> Expect.throws f
            }

            test "unit vector from normalized Vc" {
                let vc = Vc(3.0, 4.0)
                let uvc = UnitVc.create vc.X vc.Y
                let direct = vc / vc.Length
                "X matches direct normalization" |> Expect.floatClose tol uvc.X direct.X
                "Y matches direct normalization" |> Expect.floatClose tol uvc.Y direct.Y
            }
        ]

        testList "Pnt (3D Point)" [
            test "create 3D point" {
                let pnt = Pnt(1.0, 2.0, 3.0)
                "X is 1.0" |> Expect.floatClose tol pnt.X 1.0
                "Y is 2.0" |> Expect.floatClose tol pnt.Y 2.0
                "Z is 3.0" |> Expect.floatClose tol pnt.Z 3.0
            }

            test "distance between 3D points" {
                let pnt1 = Pnt(0.0, 0.0, 0.0)
                let pnt2 = Pnt(1.0, 2.0, 2.0)
                let dist = Pnt.distance pnt1 pnt2
                "distance is 3.0" |> Expect.floatClose tol dist 3.0
            }

            test "distanceSq between 3D points" {
                let pnt1 = Pnt(0.0, 0.0, 0.0)
                let pnt2 = Pnt(1.0, 2.0, 2.0)
                let distSq = Pnt.distanceSq pnt1 pnt2
                "distanceSq is 9.0" |> Expect.floatClose tol distSq 9.0
            }

            test "point addition with 3D vector" {
                let pnt = Pnt(1.0, 2.0, 3.0)
                let vec = Vec(4.0, 5.0, 6.0)
                let result = pnt + vec
                "result X is 5.0" |> Expect.floatClose tol result.X 5.0
                "result Y is 7.0" |> Expect.floatClose tol result.Y 7.0
                "result Z is 9.0" |> Expect.floatClose tol result.Z 9.0
            }

            test "point subtraction yields 3D vector" {
                let pnt1 = Pnt(5.0, 7.0, 9.0)
                let pnt2 = Pnt(2.0, 3.0, 4.0)
                let vec = pnt1 - pnt2
                "vector X is 3.0" |> Expect.floatClose tol vec.X 3.0
                "vector Y is 4.0" |> Expect.floatClose tol vec.Y 4.0
                "vector Z is 5.0" |> Expect.floatClose tol vec.Z 5.0
            }

            test "normalOf3Pts follows CCW convention (+Z in XY plane)" {
                // counter-clockwise points in the XY plane must give a +Z normal,
                // matching NPlane.createFrom3Points and Points3D.normalOfPoints
                let a = Pnt(0.0, 0.0, 0.0)
                let b = Pnt(1.0, 0.0, 0.0)
                let c = Pnt(0.0, 1.0, 0.0)
                let n = Pnt.normalOf3Points a b c |> Vec.unitize
                "normal is +Z" |> Expect.floatClose tol n.Z 1.0
            }
        ]

        testList "Vec (3D Vector)" [
            test "create 3D vector" {
                let vec = Vec(3.0, 4.0, 0.0)
                "X is 3.0" |> Expect.floatClose tol vec.X 3.0
                "Y is 4.0" |> Expect.floatClose tol vec.Y 4.0
                "Z is 0.0" |> Expect.floatClose tol vec.Z 0.0
            }

            test "3D vector length" {
                let vec = Vec(2.0, 3.0, 6.0)
                let len = vec.Length
                "length is 7.0" |> Expect.floatClose tol len 7.0
            }

            test "3D vector lengthSq" {
                let vec = Vec(2.0, 3.0, 6.0)
                let lenSq = vec.LengthSq
                "lengthSq is 49.0" |> Expect.floatClose tol lenSq 49.0
            }

            test "3D vector addition" {
                let vec1 = Vec(1.0, 2.0, 3.0)
                let vec2 = Vec(4.0, 5.0, 6.0)
                let result = vec1 + vec2
                "result X is 5.0" |> Expect.floatClose tol result.X 5.0
                "result Y is 7.0" |> Expect.floatClose tol result.Y 7.0
                "result Z is 9.0" |> Expect.floatClose tol result.Z 9.0
            }

            test "3D vector subtraction" {
                let vec1 = Vec(5.0, 7.0, 9.0)
                let vec2 = Vec(2.0, 3.0, 4.0)
                let result = vec1 - vec2
                "result X is 3.0" |> Expect.floatClose tol result.X 3.0
                "result Y is 4.0" |> Expect.floatClose tol result.Y 4.0
                "result Z is 5.0" |> Expect.floatClose tol result.Z 5.0
            }

            test "3D vector scalar multiplication" {
                let vec = Vec(2.0, 3.0, 4.0)
                let result = vec * 2.0
                "result X is 4.0" |> Expect.floatClose tol result.X 4.0
                "result Y is 6.0" |> Expect.floatClose tol result.Y 6.0
                "result Z is 8.0" |> Expect.floatClose tol result.Z 8.0
            }

            test "3D vector scalar division" {
                let vec = Vec(6.0, 8.0, 10.0)
                let result = vec / 2.0
                "result X is 3.0" |> Expect.floatClose tol result.X 3.0
                "result Y is 4.0" |> Expect.floatClose tol result.Y 4.0
                "result Z is 5.0" |> Expect.floatClose tol result.Z 5.0
            }

            test "3D vector cross product" {
                let vec1 = Vec(1.0, 0.0, 0.0)
                let vec2 = Vec(0.0, 1.0, 0.0)
                let cross = Vec.cross(vec1, vec2)
                "cross X is 0.0" |> Expect.floatClose tol cross.X 0.0
                "cross Y is 0.0" |> Expect.floatClose tol cross.Y 0.0
                "cross Z is 1.0" |> Expect.floatClose tol cross.Z 1.0
            }

            test "3D vector dot product" {
                let vec1 = Vec(1.0, 2.0, 3.0)
                let vec2 = Vec(4.0, 5.0, 6.0)
                let dot = Vec.dot vec1 vec2
                "dot is 32.0" |> Expect.floatClose tol dot 32.0
            }
        ]

        testList "UnitVec (3D Unit Vector)" [
            test "create 3D unit vector from components" {
                let uvec = UnitVec.create 3.0 4.0 0.0
                "X Y Z are normalized" |> Expect.isTrue (abs(uvec.X * uvec.X + uvec.Y * uvec.Y + uvec.Z * uvec.Z - 1.0) < 1e-9)
            }

            test "3D unit vector X Y Z components" {
                let uvec = UnitVec.create 2.0 3.0 6.0
                let len = sqrt(4.0 + 9.0 + 36.0)
                "X is 2/7" |> Expect.floatClose tolMed uvec.X (2.0/len)
                "Y is 3/7" |> Expect.floatClose tolMed uvec.Y (3.0/len)
                "Z is 6/7" |> Expect.floatClose tolMed uvec.Z (6.0/len)
            }

            test "create 3D unit vector from zero throws" {
                let f() = UnitVec.create 0.0 0.0 0.0 |> ignore
                "throws on zero vector" |> Expect.throws f
            }

            test "create 3D unit vector from very small throws" {
                let f() = UnitVec.create 1e-15 0.0 0.0 |> ignore
                "throws on very small vector" |> Expect.throws f
            }

            test "3D unit vector from normalized Vec" {
                let vec = Vec(3.0, 4.0, 0.0)
                let uvec = UnitVec.create vec.X vec.Y vec.Z
                let direct = vec / vec.Length
                "X matches direct normalization" |> Expect.floatClose tol uvec.X direct.X
                "Y matches direct normalization" |> Expect.floatClose tol uvec.Y direct.Y
                "Z matches direct normalization" |> Expect.floatClose tol uvec.Z direct.Z
            }

            test "3D unit vector dot product" {
                let uvec1 = UnitVec.create 1.0 0.0 0.0
                let uvec2 = UnitVec.create 1.0 1.0 0.0
                let dot = UnitVec.dot uvec1 uvec2
                "dot is 1/sqrt(2)" |> Expect.floatClose tolMed dot (1.0 / sqrt 2.0)
            }

            test "3D unit vector cross product" {
                let uvec1 = UnitVec.create 1.0 0.0 0.0
                let uvec2 = UnitVec.create 0.0 1.0 0.0
                let cross = UnitVec.cross(uvec1, uvec2)
                "cross X is 0.0" |> Expect.floatClose tol cross.X 0.0
                "cross Y is 0.0" |> Expect.floatClose tol cross.Y 0.0
                "cross Z is 1.0" |> Expect.floatClose tol cross.Z 1.0
            }
        ]

        testList "Edge Cases" [
            test "2D zero vector has zero length" {
                let vc = Vc(0.0, 0.0)
                "length is 0.0" |> Expect.floatClose tol vc.Length 0.0
            }

            test "3D zero vector has zero length" {
                let vec = Vec(0.0, 0.0, 0.0)
                "length is 0.0" |> Expect.floatClose tol vec.Length 0.0
            }

            test "2D very small vector has small length" {
                let vc = Vc(1e-10, 1e-10)
                "length is very small" |> Expect.isTrue (vc.Length < 1e-9)
            }

            test "3D very small vector has small length" {
                let vec = Vec(1e-10, 1e-10, 1e-10)
                "length is very small" |> Expect.isTrue (vec.Length < 1e-9)
            }

            test "2D point equality" {
                let pt1 = Pt(1.0, 2.0)
                let pt2 = Pt(1.0, 2.0)
                let dist = Pt.distance pt1 pt2
                "identical points have zero distance" |> Expect.floatClose tol dist 0.0
            }

            test "3D point equality" {
                let pnt1 = Pnt(1.0, 2.0, 3.0)
                let pnt2 = Pnt(1.0, 2.0, 3.0)
                let dist = Pnt.distance pnt1 pnt2
                "identical points have zero distance" |> Expect.floatClose tol dist 0.0
            }

            test "2D negative vector" {
                let vc = Vc(3.0, 4.0)
                let neg = vc * -1.0
                "negative X is -3.0" |> Expect.floatClose tol neg.X -3.0
                "negative Y is -4.0" |> Expect.floatClose tol neg.Y -4.0
            }

            test "3D negative vector" {
                let vec = Vec(3.0, 4.0, 5.0)
                let neg = vec * -1.0
                "negative X is -3.0" |> Expect.floatClose tol neg.X -3.0
                "negative Y is -4.0" |> Expect.floatClose tol neg.Y -4.0
                "negative Z is -5.0" |> Expect.floatClose tol neg.Z -5.0
            }
        ]

        // The expected values are the exact results of the previous implementation with the Pnt, Pt, Vec and Vc operators.
        testList "Point and vector helpers (exact values)" [
            let a = Pnt(0.1, 0.2, 0.3)
            let b = Pnt(1.7, -2.3, 0.9)
            let c = Pnt(3.3, 4.1, -1.2)
            let a2 = Pt(0.1, 0.2)
            let b2 = Pt(1.7, -2.3)
            let c2 = Pt(3.3, 4.1)
            let inline expectPnt (p:Pnt) x y z = Expect.isTrue (p.X = x && p.Y = y && p.Z = z) $"expected {x}, {y}, {z} but got {p.X}, {p.Y}, {p.Z}"
            let inline expectVec (v:Vec) x y z = Expect.isTrue (v.X = x && v.Y = y && v.Z = z) $"expected {x}, {y}, {z} but got {v.X}, {v.Y}, {v.Z}"
            let inline expectPt (p:Pt) x y = Expect.isTrue (p.X = x && p.Y = y) $"expected {x}, {y} but got {p.X}, {p.Y}"
            let inline expectVc (v:Vc) x y = Expect.isTrue (v.X = x && v.Y = y) $"expected {x}, {y} but got {v.X}, {v.Y}"

            test "midPt" {
                expectPnt (Pnt.midPnt a b) 0.9 -1.0499999999999998 0.6
                expectPt (Pt.midPt a2 b2) 0.9 -1.0499999999999998
            }

            test "bisector" {
                expectVec (Pnt.bisector a b c) -0.29725786343783056 1.7500074769917058 -0.5014676062610133
                expectVc (Pt.bisector a2 b2 c2) -0.29651807138703434 1.8124139008068432
                expectVec (Vec.bisector (Vec(1.1, -0.3, 2.2)) (Vec(-0.7, 3.3, 0.4))) 0.2378631884558816 0.850358788684926 1.0055967053802806
                expectVc (Vc.bisector (Vc(1.1, -0.3)) (Vc(-0.7, 3.3))) 0.757259612882669 0.7151167193103325
            }

            test "bisector fails on zero length" {
                "Pnt.bisector" |> Expect.throws (fun () -> Pnt.bisector a a c |> ignore)
                "Pt.bisector" |> Expect.throws (fun () -> Pt.bisector a2 a2 c2 |> ignore)
                "Vec.bisector" |> Expect.throws (fun () -> Vec.bisector Vec.Zero (Vec(1, 0, 0)) |> ignore)
                "Vc.bisector" |> Expect.throws (fun () -> Vc.bisector Vc.Zero (Vc(1, 0)) |> ignore)
            }

            test "normalOf3Pts" {
                expectVec (Pnt.normalOf3Points a b c) 1.4100000000000001 4.32 14.239999999999998
            }

            test "extendToZLevel" {
                expectPnt (Pnt.extendToZLevel a b 2.7) 6.499999999999999 -9.8 2.7
                "same level" |> Expect.throws (fun () -> Pnt.extendToZLevel (Pnt(0, 0, 1)) (Pnt(1, 0, 1)) 2.0 |> ignore)
            }

            test "projectedParameter" {
                "Pnt uv"  |> Expect.equal (Pnt.projectedParameterOnUnitVec a (UnitVec.create 0.3 0.4 0.5) c) 2.503158005400378
                "Pnt vec" |> Expect.equal (Pnt.projectedParameterOnVec a (Vec(0.3, 0.4, 0.5)) c) 3.539999999999999
                "Pnt pts" |> Expect.equal (Pnt.projectedParameterBetweenPoints a b c) -0.6030534351145038
                "Pt uv"   |> Expect.equal (Pt.projectedParameterOnUnitVc a2 (UnitVc.create 0.3 0.4) c2) 5.039999999999999
                "Pt vec"  |> Expect.equal (Pt.projectedParameterOnVc a2 (Vc(0.3, 0.4)) c2) 10.079999999999998
                "Pt pts"  |> Expect.equal (Pt.projectedParameterBetweenPoints a2 b2 c2) -0.5255391600454029
            }
        ]
        testList "Curried interpolation and dot products" [
            test "lerp keeps start, finish and factor order" {
                let a = Pt(3.5, -7.25)
                let b = Pt(-12.0, 4.5)
                "Pt 0" |> Expect.isTrue (Pt.equalsExact (Pt.lerp a b 0.0) a)
                "Pt 1" |> Expect.isTrue (Pt.equalsExact (Pt.lerp a b 1.0) b)
                "Pt 0.25" |> Expect.isTrue (Pt.distance (Pt.lerp a b 0.25) (Pt(a.X + (b.X-a.X)*0.25, a.Y + (b.Y-a.Y)*0.25)) < 1e-12)
                let p = Pnt(3.5, -7.25, 11.0)
                let q = Pnt(-12.0, 4.5, -2.0)
                "Pnt 0" |> Expect.isTrue (Pnt.equalsExact (Pnt.lerp p q 0.0) p)
                "Pnt 1" |> Expect.isTrue (Pnt.equalsExact (Pnt.lerp p q 1.0) q)
                let fromP = Pnt.lerp p q
                "Pnt partial" |> Expect.isTrue (Pnt.distance (fromP 0.5) (Pnt(-4.25, -1.375, 4.5)) < 1e-12)
                let v = Vec(1.0, 2.0, 3.0)
                let w = Vec(-4.0, 0.5, 2.0)
                "Vec 0" |> Expect.isTrue (Vec.equalsExact (Vec.lerp v w 0.0) v)
                "Vec 1" |> Expect.isTrue (Vec.equalsExact (Vec.lerp v w 1.0) w)
                let vc = Vc(1.0, 2.0)
                let wc = Vc(-4.0, 0.5)
                "Vc 0" |> Expect.isTrue (Vc.equalsExact (Vc.lerp vc wc 0.0) vc)
                "Vc 1" |> Expect.isTrue (Vc.equalsExact (Vc.lerp vc wc 1.0) wc)
            }

            test "UnitVc and UnitVec lerp return ordinary vectors, slerp returns unit vectors" {
                let a = UnitVc.XAxis
                let b = UnitVc.YAxis
                let (m:Vc) = UnitVc.lerp a b 0.5
                "UnitVc lerp is not unitized" |> Expect.isTrue (abs (m.Length - sqrt 0.5) < 1e-12)
                let (s:UnitVc) = UnitVc.slerp a b 0.5
                "UnitVc slerp is unitized" |> Expect.isTrue (abs (s.X - sqrt 0.5) < 1e-12 && abs (s.Y - sqrt 0.5) < 1e-12)
                let (m3:Vec) = UnitVec.lerp UnitVec.XAxis UnitVec.ZAxis 0.5
                "UnitVec lerp is not unitized" |> Expect.isTrue (abs (m3.Length - sqrt 0.5) < 1e-12)
                let (s3:UnitVec) = UnitVec.slerp UnitVec.XAxis UnitVec.ZAxis 0.5
                "UnitVec slerp is unitized" |> Expect.isTrue (abs (s3.X - sqrt 0.5) < 1e-12 && abs (s3.Z - sqrt 0.5) < 1e-12)
            }

            test "slerp on UnitVc and UnitVec rotates by the interpolated angle" {
                let start2 = UnitVc.create 0.6 -1.7
                let start3 = UnitVec.create 0.3 -0.5 0.8
                let axis = UnitVec.createFromVec (Vec.cross (start3.AsVec, Vec(1.0, -0.2, 0.1)))
                for ang, rels in slerpCases do
                    let a = toRad ang
                    let end2 = rotated2 start2 a
                    let end3 = rotated3 axis start3 a
                    let mirrored = rotated2 start2 -a // the clockwise direction in 2D
                    for rel in rels do
                        let r2 = UnitVc.slerp start2 end2 rel
                        let rm = UnitVc.slerp start2 mirrored rel
                        let r3 = UnitVec.slerp start3 end3 rel
                        $"UnitVc {ang} deg at {rel}" |> Expect.isTrue (UnitVc.equalsWithin 1e-11 r2 (rotated2 start2 (a*rel)))
                        $"UnitVc -{ang} deg at {rel}" |> Expect.isTrue (UnitVc.equalsWithin 1e-11 rm (rotated2 start2 (-a*rel)))
                        $"UnitVec {ang} deg at {rel}" |> Expect.isTrue (UnitVec.equalsWithin 1e-11 r3 (rotated3 axis start3 (a*rel)))
                        $"UnitVc length {ang} deg at {rel}" |> Expect.isTrue (abs (r2.AsVc.Length - 1.0) < 1e-11)
                        $"UnitVec length {ang} deg at {rel}" |> Expect.isTrue (abs (r3.AsVec.Length - 1.0) < 1e-11)
            }

            test "slerp on Vc and Vec rotates by the interpolated angle and interpolates the length" {
                let start2 = UnitVc.create 0.6 -1.7
                let start3 = UnitVec.create 0.3 -0.5 0.8
                let axis = UnitVec.createFromVec (Vec.cross (start3.AsVec, Vec(1.0, -0.2, 0.1)))
                for ang, rels in slerpCases do
                    let a = toRad ang
                    let end2 = rotated2 start2 a
                    let end3 = rotated3 axis start3 a
                    for rel in rels do
                        // the length shrinks for positive factors, for negative factors, and never
                        // at factor 1000 or -1000 the shrinking length becomes negative and flips the result
                        for sLen, eLen in [5.0, 4.95; 4.95, 5.0; 3.0, 3.0] do
                            let len = sLen + rel * (eLen - sLen)
                            let r2 = Vc.slerp (start2 * sLen) (end2 * eLen) rel
                            let r3 = Vec.slerp (start3 * sLen) (end3 * eLen) rel
                            $"Vc {ang} deg at {rel}" |> Expect.isTrue (Vc.equalsWithin 1e-10 r2 (rotated2 start2 (a*rel) * len))
                            $"Vec {ang} deg at {rel}" |> Expect.isTrue (Vec.equalsWithin 1e-10 r3 (rotated3 axis start3 (a*rel) * len))
            }

            test "slerp with very small factors keeps its relative precision" {
                for rel in [1e-9; -1e-9; 1e-7; -1e-7] do
                    let expected = sin (System.Math.PI * 0.5 * rel)
                    let close x = abs (x - expected) < 1e-12 * abs expected
                    $"UnitVc {rel}" |> Expect.isTrue (close (UnitVc.slerp UnitVc.XAxis UnitVc.YAxis rel).Y)
                    $"UnitVec {rel}" |> Expect.isTrue (close (UnitVec.slerp UnitVec.XAxis UnitVec.ZAxis rel).Z)
                    $"Vc {rel}" |> Expect.isTrue (close (Vc.slerp Vc.XAxis Vc.YAxis rel).Y)
                    $"Vec {rel}" |> Expect.isTrue (close (Vec.slerp Vec.XAxis Vec.ZAxis rel).Z)
            }

            test "slerp between identical directions" {
                let u2 = UnitVc.create 0.6 -1.7
                let u3 = UnitVec.create 0.3 -0.5 0.8
                let v2 = Vc(1.5, -2.5)
                let v3 = Vec(1.5, -2.5, 0.7)
                for rel in [-1000.0; -1.0; 0.0; 0.5; 1.0; 1000.0] do
                    $"UnitVc {rel}" |> Expect.isTrue (UnitVc.equalsWithin 1e-12 (UnitVc.slerp u2 u2 rel) u2)
                    $"UnitVec {rel}" |> Expect.isTrue (UnitVec.equalsWithin 1e-12 (UnitVec.slerp u3 u3 rel) u3)
                    $"Vc {rel}" |> Expect.isTrue (Vc.equalsWithin 1e-12 (Vc.slerp v2 v2 rel) v2)
                    $"Vec {rel}" |> Expect.isTrue (Vec.equalsWithin 1e-12 (Vec.slerp v3 v3 rel) v3)
                // the same as lerp, also where the length becomes zero and negative
                for rel in [-3.0; -1.0; -0.5; 0.0; 0.5; 1.0; 3.0] do
                    $"Vc length {rel}" |> Expect.isTrue (Vc.equalsWithin 1e-12 (Vc.slerp v2 (v2 * 2.0) rel) (Vc.lerp v2 (v2 * 2.0) rel))
                    $"Vec length {rel}" |> Expect.isTrue (Vec.equalsWithin 1e-12 (Vec.slerp v3 (v3 * 2.0) rel) (Vec.lerp v3 (v3 * 2.0) rel))
                "Vc negative length is flipped" |> Expect.isTrue (Vc.equalsWithin 1e-12 (Vc.slerp v2 (v2 * 2.0) -3.0) (v2 * -2.0))
                "Vec negative length is flipped" |> Expect.isTrue (Vec.equalsWithin 1e-12 (Vec.slerp v3 (v3 * 2.0) -3.0) (v3 * -2.0))
            }

            test "slerp with a negative extrapolated length flips the interpolated direction" {
                // lengths 2 and 1 give the length -1 at factor 3
                let r2 = Vc.slerp (Vc(2.0, 0.0)) (Vc(0.0, 1.0)) 3.0 // the direction at 270 degrees is -Y
                "Vc" |> Expect.isTrue (Vc.equalsWithin 1e-12 r2 (Vc(0.0, 1.0)))
                let r3 = Vec.slerp (Vec(0.0, 0.0, 2.0)) (Vec(1.0, 0.0, 0.0)) 3.0 // the direction at 270 degrees is -X
                "Vec" |> Expect.isTrue (Vec.equalsWithin 1e-12 r3 (Vec(1.0, 0.0, 0.0)))
                // the result passes zero continuously
                "Vc zero length" |> Expect.isTrue (Vc.equalsWithin 1e-12 (Vc.slerp (Vc(2.0, 0.0)) (Vc(0.0, 1.0)) 2.0) Vc.Zero)
                "Vec zero length" |> Expect.isTrue (Vec.equalsWithin 1e-12 (Vec.slerp (Vec(0.0, 0.0, 2.0)) (Vec(1.0, 0.0, 0.0)) 2.0) Vec.Zero)
            }

            test "slerp returns the exact start at factor 0" {
                let u2 = UnitVc.create 0.6 -1.7
                let u3 = UnitVec.create 0.3 -0.5 0.8
                let v2 = Vc(1.5, -2.5)
                let v3 = Vec(1.5, -2.5, 0.7)
                "UnitVc" |> Expect.isTrue (UnitVc.equalsExact (UnitVc.slerp u2 UnitVc.YAxis 0.0) u2)
                "UnitVec" |> Expect.isTrue (UnitVec.equalsExact (UnitVec.slerp u3 UnitVec.YAxis 0.0) u3)
                "Vc" |> Expect.isTrue (Vc.equalsExact (Vc.slerp v2 (Vc(-0.4, 7.0)) 0.0) v2)
                "Vec" |> Expect.isTrue (Vec.equalsExact (Vec.slerp v3 (Vec(-0.4, 7.0, 2.0)) 0.0) v3)
            }

            test "slerp between opposite 2D directions turns counter-clockwise" {
                let u2 = UnitVc.create 0.6 -1.7
                for rel in [0.0; 0.25; 0.5; 1.0; 1.5; 2.5; -0.5; -3.25] do
                    let expected = rotated2 u2 (System.Math.PI * rel)
                    $"UnitVc {rel}" |> Expect.isTrue (UnitVc.equalsWithin 1e-12 (UnitVc.slerp u2 -u2 rel) expected)
                    let len = 2.0 + rel * (3.0 - 2.0)
                    let r = Vc.slerp (u2 * 2.0) (u2 * -3.0) rel
                    $"Vc {rel}" |> Expect.isTrue (Vc.equalsWithin 1e-12 r (expected * len))
                // within 1e-12 radians of opposite the way is counter-clockwise, even if the shortest way is clockwise
                let cw = rotated2 u2 (System.Math.PI + 1e-13)
                "UnitVc within tolerance" |> Expect.isTrue (UnitVc.equalsWithin 1e-12 (UnitVc.slerp u2 cw 0.5) (rotated2 u2 (System.Math.PI * 0.5)))
                "Vc within tolerance" |> Expect.isTrue (Vc.equalsWithin 1e-12 (Vc.slerp (u2 * 2.0) (cw * 2.0) 0.5) (rotated2 u2 (System.Math.PI * 0.5) * 2.0))
                // beyond it the shortest way applies
                let cwFar = rotated2 u2 (System.Math.PI + 1e-9)
                "UnitVc beyond tolerance" |> Expect.isTrue (UnitVc.equalsWithin 1e-12 (UnitVc.slerp u2 cwFar 0.5) (rotated2 u2 (System.Math.PI * -0.5 + 5e-10)))
            }

            test "slerp between opposite 3D directions passes the horizontal counter-clockwise perpendicular" {
                // start and the horizontal unit-vector 90 degrees counter-clockwise from it in the XY plane
                let cases =
                    [
                        UnitVec.create 0.3 -0.5 0.8  , UnitVec.create 0.5 0.3 0.0 // tilted up
                        UnitVec.create 0.3 -0.5 -0.8 , UnitVec.create 0.5 0.3 0.0 // tilted down
                        UnitVec.create 0.6 -1.7 0.0  , UnitVec.create 1.7 0.6 0.0 // horizontal
                        UnitVec.ZAxis                , UnitVec.XAxis              // vertical
                        -UnitVec.ZAxis               , UnitVec.XAxis
                    ]
                for s, q in cases do
                    for rel in [0.0; 0.25; 0.5; 1.0; 1.5; 2.5; -0.5; -3.25] do
                        let t = System.Math.PI * rel
                        let expected = UnitVec.createUnchecked (s.X*cos t + q.X*sin t, s.Y*cos t + q.Y*sin t, s.Z*cos t + q.Z*sin t)
                        $"UnitVec {s} at {rel}" |> Expect.isTrue (UnitVec.equalsWithin 1e-12 (UnitVec.slerp s -s rel) expected)
                        let len = 2.0 + rel * (3.0 - 2.0)
                        let r = Vec.slerp (s * 2.0) (s * -3.0) rel
                        $"Vec {s} at {rel}" |> Expect.isTrue (Vec.equalsWithin 1e-12 r (expected * len))
                // a horizontal start turns like its 2D counterpart
                let h2 = UnitVc.create 0.6 -1.7
                let h3 = UnitVec.create 0.6 -1.7 0.0
                for rel in [0.25; 0.5; 0.75] do
                    let r2 = UnitVc.slerp h2 -h2 rel
                    let r3 = UnitVec.slerp h3 -h3 rel
                    $"horizontal like 2D at {rel}" |> Expect.isTrue (UnitVec.equalsWithin 1e-12 r3 (UnitVec.createUnchecked (r2.X, r2.Y, 0.0)))
                // Within 1e-12 radians of opposite the default way applies, beyond it the shortest way.
                // The end vectors differ from the opposite of start only in X, so their plane with start is exactly known.
                // The default way passes -X, the shortest way +X.
                let s = UnitVec.createUnchecked (0.0, 0.6, 0.8)
                let sv = Vec(0.0, 3.0, 4.0)
                "UnitVec within tolerance" |> Expect.isTrue (UnitVec.equalsWithin 1e-12 (UnitVec.slerp s (UnitVec.createUnchecked (1e-13, -0.6, -0.8)) 0.5) -UnitVec.XAxis)
                "Vec within tolerance" |> Expect.isTrue (Vec.equalsWithin 1e-12 (Vec.slerp sv (Vec(2e-12, -6.0, -8.0)) 0.5) (Vec.XAxis * -7.5))
                for rel in [0.25; 0.5; 1.0; 1.5] do
                    let t = rel * (System.Math.PI - 1e-9)
                    let expected = UnitVec.createUnchecked (sin t, s.Y*cos t, s.Z*cos t)
                    $"UnitVec beyond tolerance at {rel}" |> Expect.isTrue (UnitVec.equalsWithin 1e-12 (UnitVec.slerp s (UnitVec.createUnchecked (1e-9, -0.6, -0.8)) rel) expected)
                    $"Vec beyond tolerance at {rel}" |> Expect.isTrue (Vec.equalsWithin 1e-11 (Vec.slerp sv (Vec(1e-8, -6.0, -8.0)) rel) (expected * (5.0 + rel * 5.0)))
                // A tilted start: the end vector differs from its opposite by an exact amount in X, so the plane is exactly known too.
                // Taking the perpendicular part directly from the end vector would be off by about 3e-8 here.
                let st = UnitVec.create 0.3 -0.5 0.8
                let et = UnitVec.createUnchecked (-st.X + 1e-9, -st.Y, -st.Z)
                let perp = Vec(1.0 - st.X*st.X, -st.Y*st.X, -st.Z*st.X) // the X-axis minus its part along start
                let angle = System.Math.PI - (et.X + st.X) * perp.Length // the subtraction is exact
                let q = perp.Unitized
                for rel in [0.25; 0.5; 1.0; 1.5] do
                    let t = rel * angle
                    let expected = UnitVec.createUnchecked (st.X*cos t + q.X*sin t, st.Y*cos t + q.Y*sin t, st.Z*cos t + q.Z*sin t)
                    $"tilted UnitVec beyond tolerance at {rel}" |> Expect.isTrue (UnitVec.equalsWithin 1e-12 (UnitVec.slerp st et rel) expected)
            }

            test "slerp fails on too short and not finite inputs" {
                let u2 = UnitVc.create 0.6 -1.7
                let u3 = UnitVec.create 0.3 -0.5 0.8
                for rel in [nan; infinity; -infinity] do
                    for e2, e3 in [UnitVc.YAxis, UnitVec.YAxis; u2, u3] do // also on identical directions
                        $"UnitVc factor {rel}" |> Expect.throws (fun () -> UnitVc.slerp u2 e2 rel |> ignore)
                        $"UnitVec factor {rel}" |> Expect.throws (fun () -> UnitVec.slerp u3 e3 rel |> ignore)
                        $"Vc factor {rel}" |> Expect.throws (fun () -> Vc.slerp u2.AsVc e2.AsVc rel |> ignore)
                        $"Vec factor {rel}" |> Expect.throws (fun () -> Vec.slerp u3.AsVec e3.AsVec rel |> ignore)
                for short in [0.0; 1e-13] do
                    $"Vc start {short}" |> Expect.throws (fun () -> Vc.slerp (Vc(short, 0.0)) Vc.YAxis 0.5 |> ignore)
                    $"Vc end {short}" |> Expect.throws (fun () -> Vc.slerp Vc.YAxis (Vc(short, 0.0)) 0.5 |> ignore)
                    $"Vec start {short}" |> Expect.throws (fun () -> Vec.slerp (Vec(short, 0.0, 0.0)) Vec.YAxis 0.5 |> ignore)
                    $"Vec end {short}" |> Expect.throws (fun () -> Vec.slerp Vec.YAxis (Vec(short, 0.0, 0.0)) 0.5 |> ignore)
                "UnitVc NaN start" |> Expect.throws (fun () -> UnitVc.slerp (UnitVc.createUnchecked(nan, nan)) u2 0.5 |> ignore)
                "UnitVc NaN end" |> Expect.throws (fun () -> UnitVc.slerp u2 (UnitVc.createUnchecked(nan, nan)) 0.5 |> ignore)
                "UnitVec NaN start" |> Expect.throws (fun () -> UnitVec.slerp (UnitVec.createUnchecked(nan, nan, nan)) u3 0.5 |> ignore)
                "UnitVec NaN end" |> Expect.throws (fun () -> UnitVec.slerp u3 (UnitVec.createUnchecked(nan, nan, nan)) 0.5 |> ignore)
            }

            test "dot products of mixed vector types" {
                let v = Vec(1.0, -2.0, 3.0)
                let u = UnitVec.create 2.0 3.0 6.0
                let expected = (1.0*2.0 - 2.0*3.0 + 3.0*6.0) / 7.0
                "Vec.dot" |> Expect.isTrue (abs (Vec.dot v (Vec(2.0, 3.0, 6.0)) - expected * 7.0) < 1e-12)
                "Vec.dotUnitVec" |> Expect.isTrue (abs (Vec.dotUnitVec v u - expected) < 1e-12)
                "UnitVec.dotVec" |> Expect.isTrue (abs (UnitVec.dotVec u v - expected) < 1e-12)
                "UnitVec.dot" |> Expect.isTrue (abs (UnitVec.dot u u - 1.0) < 1e-12)
                let vc = Vc(1.0, -2.0)
                let uc = UnitVc.create 3.0 4.0
                "Vc.dotUnitVc" |> Expect.isTrue (abs (Vc.dotUnitVc vc uc - (-1.0)) < 1e-12)
                "UnitVc.dotVc" |> Expect.isTrue (abs (UnitVc.dotVc uc vc - (-1.0)) < 1e-12)
                let dotWithV = Vec.dot v
                "partial application" |> Expect.isTrue (abs (dotWithV Vec.ZAxis - 3.0) < 1e-12)
            }
        ]
    ]
