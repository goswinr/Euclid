module TestBox

open Euclid

open EuclidTestSupport

let inline eqPnt a b = Pnt.distance a b < 1e-9
let inline eqVec a b = Vec.length (a - b) < 1e-9
let inline eqFloat a b = abs(a - b) < 1e-9
let inline eqLine (a:Line3D) (b:Line3D) = eqPnt a.From b.From && eqPnt a.To b.To

let tests =
    testList "Box" [

        testList "Constructor and Basic Properties" [
            test "createUnchecked from origin and axes" {
                let origin = Pnt(0., 0., 0.)
                let xAxis = Vec(10., 0., 0.)
                let yAxis = Vec(0., 5., 0.)
                let zAxis = Vec(0., 0., 3.)
                let box = Box.createFromAxesUnchecked(origin, xAxis, yAxis, zAxis)
                Expect.isTrue (eqPnt box.Origin origin) "Origin should match"
                Expect.isTrue (eqVec box.XAxis xAxis) "Xaxis should match"
                Expect.isTrue (eqVec box.YAxis yAxis) "Yaxis should match"
                Expect.isTrue (eqVec box.ZAxis zAxis) "Zaxis should match"
            }

            test "SizeX, SizeY, SizeZ" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.SizeX 10. "SizeX should be 10"
                Expect.equal box.SizeY 5. "SizeY should be 5"
                Expect.equal box.SizeZ 3. "SizeZ should be 3"
            }

            test "SizeXSq, SizeYSq, SizeZSq" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.SizeXSq 100. "SizeXSq should be 100"
                Expect.equal box.SizeYSq 25. "SizeYSq should be 25"
                Expect.equal box.SizeZSq 9. "SizeZSq should be 9"
            }

            test "FarCorner" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let expected = Pnt(11., 7., 6.)
                Expect.isTrue (eqPnt box.FarCorner expected) "FarCorner should be sum of origin and all axes"
            }

            test "Diagonal" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let expected = Vec(10., 5., 3.)
                Expect.isTrue (eqVec box.Diagonal expected) "Diagonal should be sum of all axes"
            }

            test "Center" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let expected = Pnt(5., 5., 5.)
                Expect.isTrue (eqPnt box.Center expected) "Center should be at (5, 5, 5)"
            }

            test "Volume" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.Volume 150. "Volume should be 150"
            }
        ]

        testList "Creation Methods" [
            test "createFromPlane" {
                let pl = PPlane.createFromXAxisAndYAxis Vec.XAxis Vec.YAxis Pnt.Origin
                let box = Box.createFromPlane 10. 5. 3. pl
                Expect.equal box.SizeX 10. "SizeX should be 10"
                Expect.equal box.SizeY 5. "SizeY should be 5"
                Expect.equal box.SizeZ 3. "SizeZ should be 3"
            }

            test "createFromBoundingBox" {
                let bbox = BBox.create (Pnt(0., 0., 0.)) (Pnt(10., 5., 3.))
                let box = bbox.AsBox
                Expect.equal box.SizeX 10. "SizeX should be 10"
                Expect.equal box.SizeY 5. "SizeY should be 5"
                Expect.equal box.SizeZ 3. "SizeZ should be 3"
                Expect.isTrue (eqPnt box.Origin bbox.MinPnt) "Origin should be at BBox min point"
            }

            test "createFromRect2D" {
                let rect = Rect2D.createFromUnitVc 10. 5. UnitVc.XAxis Pt.Origin
                let box = Box.createFromRect2D 2. 8. rect
                Expect.equal box.SizeX 10. "SizeX should be 10"
                Expect.equal box.SizeY 5. "SizeY should be 5"
                Expect.equal box.SizeZ 6. "SizeZ should be 6"
            }

            test "createFromRect3D" {
                let rect = Rect3D.createFromVecs (Vec.XAxis*10.) (Vec.YAxis*5.) Pnt.Origin
                let box = Box.createFromRect3D 2. 8. rect
                Expect.equal box.SizeX 10. "SizeX should be 10"
                Expect.equal box.SizeY 5. "SizeY should be 5"
                Expect.equal box.SizeZ 6. "SizeZ should be 6"
            }

            test "createFromDirsAndPoints with multiple points" {
                let pts = ResizeArray([Pnt(0., 0., 0.); Pnt(10., 0., 0.); Pnt(0., 5., 0.); Pnt(0., 0., 3.)])
                let box = Box.createFromPointsAndVecs Vec.XAxis Vec.YAxis pts
                Expect.isTrue (box.SizeX >= 0.) "Should create valid box"
            }

            test "createFromDirsAndPoints includes the first point" {
                // the first point is the plane origin, all others lie in the positive octant
                let pts = ResizeArray([Pnt(0., 0., 0.); Pnt(10., 2., 1.); Pnt(4., 5., 3.)])
                let box = Box.createFromPointsAndVecs Vec.XAxis Vec.YAxis pts
                Expect.isTrue (eqPnt box.Origin Pnt.Origin) $"Origin should be at the first point, but is {box.Origin}"
                Expect.isTrue (eqFloat box.SizeX 10.) $"SizeX should be 10, but is {box.SizeX}"
                Expect.isTrue (eqFloat box.SizeY 5.) $"SizeY should be 5, but is {box.SizeY}"
                Expect.isTrue (eqFloat box.SizeZ 3.) $"SizeZ should be 3, but is {box.SizeZ}"
            }

            test "createFromPlaneAndPoints includes the first point" {
                // the first point is the only one with negative coordinates
                let pts = ResizeArray([Pnt(-5., -5., -5.); Pnt(1., 1., 1.); Pnt(2., 3., 4.)])
                let box = Box.createFromPointsAndPlane PPlane.WorldXY pts
                Expect.isTrue (eqPnt box.Origin (Pnt(-5., -5., -5.))) $"Origin should be at the first point, but is {box.Origin}"
                Expect.isTrue (eqFloat box.SizeX 7.) $"SizeX should be 7, but is {box.SizeX}"
                Expect.isTrue (eqFloat box.SizeY 8.) $"SizeY should be 8, but is {box.SizeY}"
                Expect.isTrue (eqFloat box.SizeZ 9.) $"SizeZ should be 9, but is {box.SizeZ}"
            }

            test "createFromPlaneAndPoints with two points" {
                let pts = ResizeArray([Pnt(3., 4., 5.); Pnt(1., 1., 1.)])
                let box = Box.createFromPointsAndPlane PPlane.WorldXY pts
                Expect.isTrue (eqPnt box.Origin (Pnt(1., 1., 1.))) $"Origin should be at the min corner, but is {box.Origin}"
                Expect.isTrue (eqPnt box.FarCorner (Pnt(3., 4., 5.))) $"FarCorner should be at the first point, but is {box.FarCorner}"
            }

            test "createFromDirsAndPoints rejects too few points" {
                let pts = ResizeArray([Pnt(0., 0., 0.)])
                Expect.throws (fun () -> Box.createFromPointsAndVecs Vec.XAxis Vec.YAxis pts |> ignore) "Should throw with just 1 point"
            }

            test "createFromDirsAndPoints rejects zero-length dirX" {
                let pts = ResizeArray([Pnt(0., 0., 0.); Pnt(10., 0., 0.)])
                Expect.throws (fun () -> Box.createFromPointsAndVecs Vec.Zero Vec.YAxis pts |> ignore) "Should throw with zero dirX"
            }

            test "createFromDirsAndPoints rejects zero-length dirY" {
                let pts = ResizeArray([Pnt(0., 0., 0.); Pnt(10., 0., 0.)])
                Expect.throws (fun () -> Box.createFromPointsAndVecs Vec.XAxis Vec.Zero pts |> ignore) "Should throw with zero dirY"
            }

            // a rotated, right-handed frame away from the origin, with exact integer dot products
            let crOrigin = Pnt(10., -20., 5.)
            let crX = Vec(2., 2., 1.)
            let crY = Vec(-1., 2., -2.)
            let crZ = Vec(-4., 2., 4.)

            test "create keeps a rotated right-handed frame exactly" {
                let box = Box.create crX crY crZ crOrigin
                let expected = Box.createFromAxesUnchecked(crOrigin, crX, crY, crZ)
                Expect.isTrue (Box.equalsExact box expected) "Box.create should store origin and axes unchanged"
            }

            test "create accepts axes skewed within the perpendicular tolerance" {
                let y = crY + Vec(0., 0., 3e-10)
                let box = Box.create crX y crZ crOrigin
                Expect.equal box.YAxisZ y.Z "Y-axis should be stored unchanged"
            }

            test "create rejects a left-handed frame" {
                Expect.throws (fun () -> Box.create crX crY (-crZ) crOrigin |> ignore) "Should throw for a left-handed frame"
            }

            test "create rejects axes that are not perpendicular" {
                Expect.throws (fun () -> Box.create crX (crY + Vec(0., 0., 1e-6)) crZ crOrigin |> ignore) "Should throw for skewed axes"
            }

            test "create rejects a zero-length axis" {
                Expect.throws (fun () -> Box.create Vec.Zero crY crZ crOrigin |> ignore) "Should throw for zero X-axis"
                Expect.throws (fun () -> Box.create crX Vec.Zero crZ crOrigin |> ignore) "Should throw for zero Y-axis"
                Expect.throws (fun () -> Box.create crX crY Vec.Zero crOrigin |> ignore) "Should throw for zero Z-axis"
            }
        ]

        testList "Unit Axis Methods" [
            test "XaxisUnit for standard box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let unitX = box.XAxisUnit
                Expect.isTrue (eqVec unitX.AsVec (Vec(1., 0., 0.))) "XaxisUnit should be (1, 0, 0)"
            }

            test "YaxisUnit for standard box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let unitY = box.YAxisUnit
                Expect.isTrue (eqVec unitY.AsVec (Vec(0., 1., 0.))) "YaxisUnit should be (0, 1, 0)"
            }

            test "ZaxisUnit for standard box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let unitZ = box.ZAxisUnit
                Expect.isTrue (eqVec unitZ.AsVec (Vec(0., 0., 1.))) "ZaxisUnit should be (0, 0, 1)"
            }

            test "XaxisUnit throws for zero-length axis" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec.Zero, Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.throws (fun () -> box.XAxisUnit |> ignore) "Should throw for zero-length Xaxis"
            }
        ]

        testList "Evaluation" [
            test "EvaluateAt origin (0, 0, 0)" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let pt = box.EvaluateAt(0., 0., 0.)
                Expect.isTrue (eqPnt pt box.Origin) "Should return Origin at (0, 0, 0)"
            }

            test "EvaluateAt far corner (1, 1, 1)" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let pt = box.EvaluateAt(1., 1., 1.)
                Expect.isTrue (eqPnt pt box.FarCorner) "Should return FarCorner at (1, 1, 1)"
            }

            test "EvaluateAt center (0.5, 0.5, 0.5)" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let pt = box.EvaluateAt(0.5, 0.5, 0.5)
                Expect.isTrue (eqPnt pt (Pnt(5., 5., 5.))) "Should return center at (0.5, 0.5, 0.5)"
            }
        ]

        testList "Size Methods" [
            test "LongestEdge" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.LongestEdge 10. "Longest edge should be 10"
            }

            test "ShortestEdge" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.ShortestEdge 3. "Shortest edge should be 3"
            }

            test "LongestEdgeSq" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.LongestEdgeSq 100. "Longest edge squared should be 100"
            }

            test "ShortestEdgeSq" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.ShortestEdgeSq 9. "Shortest edge squared should be 9"
            }
        ]

        testList "Validation Methods" [
            test "IsZero for tiny box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(1e-13, 0., 0.), Vec(0., 1e-13, 0.), Vec(0., 0., 1e-13))
                Expect.isTrue box.IsZero "Tiny box should be zero"
            }

            test "IsPoint is same as IsZero" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(1e-13, 0., 0.), Vec(0., 1e-13, 0.), Vec(0., 0., 1e-13))
                Expect.equal box.IsPoint box.IsZero "IsPoint should equal IsZero"
            }

            test "IsLine for box with one dimension" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 1e-13, 0.), Vec(0., 0., 1e-13))
                Expect.isTrue box.IsLine "Box with one dimension should be a line"
            }

            test "IsFlat for box with two dimensions" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 1e-13))
                Expect.isTrue box.IsFlat "Box with two dimensions should be flat"
            }

            test "IsValid for normal box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.isTrue box.IsValid "Normal box should be valid"
            }

            test "HasVolume for normal box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.isTrue box.HasVolume "Normal box should have volume"
            }

            test "CountZeroSides for normal box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.equal box.CountZeroSides 0 "Normal box should have 0 zero sides"
            }

            test "CountZeroSides for flat box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 1e-13))
                Expect.equal box.CountZeroSides 1 "Flat box should have 1 zero side"
            }

            test "CountZeroSides for line box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 1e-13, 0.), Vec(0., 0., 1e-13))
                Expect.equal box.CountZeroSides 2 "Line box should have 2 zero sides"
            }

            test "CountZeroSides for point box" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(1e-13, 0., 0.), Vec(0., 1e-13, 0.), Vec(0., 0., 1e-13))
                Expect.equal box.CountZeroSides 3 "Point box should have 3 zero sides"
            }
        ]

        testList "Transformation Methods" [
            test "move by vector" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.move (Vec(5., 3., 2.)) box
                Expect.isTrue (eqPnt moved.Origin (Pnt(5., 3., 2.))) "Origin should be moved"
                Expect.isTrue (eqVec moved.XAxis box.XAxis) "Xaxis should be unchanged"
            }

            test "Move instance method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = box.Move(Vec(5., 3., 2.))
                Expect.isTrue (eqPnt moved.Origin (Pnt(5., 3., 2.))) "Origin should be moved"
                Expect.isTrue (eqVec moved.XAxis box.XAxis) "Xaxis should be unchanged"
            }

            test "MoveX instance method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = box.MoveX(5.)
                Expect.isTrue (eqPnt moved.Origin (Pnt(5., 0., 0.))) "Origin should be moved in X"
            }

            test "MoveY instance method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = box.MoveY(3.)
                Expect.isTrue (eqPnt moved.Origin (Pnt(0., 3., 0.))) "Origin should be moved in Y"
            }

            test "MoveZ instance method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = box.MoveZ(2.)
                Expect.isTrue (eqPnt moved.Origin (Pnt(0., 0., 2.))) "Origin should be moved in Z"
            }

            test "moveX static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.moveX 5. box
                Expect.isTrue (eqPnt moved.Origin (Pnt(5., 0., 0.))) "Origin should be moved in X"
            }

            test "moveY static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.moveY 3. box
                Expect.isTrue (eqPnt moved.Origin (Pnt(0., 3., 0.))) "Origin should be moved in Y"
            }

            test "moveZ static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.moveZ 2. box
                Expect.isTrue (eqPnt moved.Origin (Pnt(0., 0., 2.))) "Origin should be moved in Z"
            }

            test "Transform with identity matrix" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let transformed = box.TransformRigid(RigidMatrix.Identity)
                Expect.isTrue (eqPnt transformed.Origin box.Origin) "Origin should be unchanged with identity"
                Expect.isTrue (eqVec transformed.XAxis box.XAxis) "Xaxis should be unchanged"
            }

            test "Transform with translation matrix" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let m = RigidMatrix.createTranslation(Vec(5., 3., 2.))
                let transformed = box.TransformRigid(m)
                Expect.isTrue (eqPnt transformed.Origin (Pnt(5., 3., 2.))) "Origin should be translated"
            }

            test "transform static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let m = RigidMatrix.createTranslation(Vec(5., 3., 2.))
                let transformed = Box.transformRigid m box
                Expect.isTrue (eqPnt transformed.Origin (Pnt(5., 3., 2.))) "Origin should be translated"
            }

            test "TransformRigid instance method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let m = RigidMatrix.createTranslation(Vec(5., 3., 2.))
                let transformed = box.TransformRigid(m)
                Expect.isTrue (eqPnt transformed.Origin (Pnt(5., 3., 2.))) "Origin should be translated"
            }

            test "transformRigid static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let m = RigidMatrix.createTranslation(Vec(5., 3., 2.))
                let transformed = Box.transformRigid m box
                Expect.isTrue (eqPnt transformed.Origin (Pnt(5., 3., 2.))) "Origin should be translated"
            }

            test "Rotate with identity quaternion" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let rotated = box.Rotate(Quaternion.Identity)
                Expect.isTrue (eqPnt rotated.Origin box.Origin) "Origin should be unchanged with identity quaternion"
                Expect.isTrue (eqVec rotated.XAxis box.XAxis) "Xaxis should be unchanged"
            }

            test "Rotate 90 degrees around Z axis" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 0., 0.), Vec(1., 0., 0.), Vec(0., 1., 0.), Vec(0., 0., 1.))
                let q = Quaternion.createFromDegreesUnitVec UnitVec.ZAxis 90.
                let rotated = box.Rotate(q)
                Expect.isTrue (eqPnt rotated.Origin (Pnt(0., 1., 0.))) "Origin should be rotated 90 degrees"
            }

            test "rotate static method" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 0., 0.), Vec(1., 0., 0.), Vec(0., 1., 0.), Vec(0., 0., 1.))
                let q = Quaternion.createFromDegreesUnitVec UnitVec.ZAxis 90.
                let rotated = Box.rotate q box
                Expect.isTrue (eqPnt rotated.Origin (Pnt(0., 1., 0.))) "Origin should be rotated 90 degrees"
            }

            test "RotateAround keeps center point fixed" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let center = box.Center
                let q = Quaternion.createFromDegreesUnitVec UnitVec.ZAxis 90.
                let rotated = box.RotateAround center q
                Expect.isTrue (eqPnt rotated.Center center) "Center should remain fixed"
            }

            test "rotateAround static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let center = box.Center
                let q = Quaternion.createFromDegreesUnitVec UnitVec.ZAxis 90.
                let rotated = Box.rotateAround center q box
                Expect.isTrue (eqPnt rotated.Center center) "Center should remain fixed"
            }

            test "moveAlongLocalX" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.moveAlongLocalX 5. box
                Expect.isTrue (eqPnt moved.Origin (Pnt(5., 0., 0.))) "Should move along X-axis"
            }

            test "moveAlongLocalY" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.moveAlongLocalY 3. box
                Expect.isTrue (eqPnt moved.Origin (Pnt(0., 3., 0.))) "Should move along Y-axis"
            }

            test "moveAlongLocalZ" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let moved = Box.moveAlongLocalZ 2. box
                Expect.isTrue (eqPnt moved.Origin (Pnt(0., 0., 2.))) "Should move along Z-axis"
            }

            test "Scale from world origin" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let scaled = box.Scale 2.
                Expect.isTrue (eqPnt scaled.Origin (Pnt(2., 4., 6.))) "Origin should be scaled"
                Expect.equal scaled.SizeX 20. "SizeX should be scaled"
                Expect.equal scaled.SizeY 10. "SizeY should be scaled"
                Expect.equal scaled.SizeZ 6. "SizeZ should be scaled"
            }

            test "ScaleOn center point" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let scaled = box.ScaleOn (Pnt(5., 5., 5.)) 2.
                Expect.isTrue (eqPnt scaled.Center box.Center) "Center should remain at same position"
                Expect.equal scaled.SizeX 20. "SizeX should be scaled"
            }

            test "scale static method" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let scaled = Box.scale 2. box
                Expect.equal scaled.SizeX 20. "SizeX should be scaled"
            }
        ]

        testList "Expansion Methods" [
            test "expand by positive distance" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let expanded = Box.expand 1. box
                Expect.isTrue (box.SizeX < expanded.SizeX) "Should expand in X"
                Expect.isTrue (box.SizeY < expanded.SizeY) "Should expand in Y"
                Expect.isTrue (box.SizeZ < expanded.SizeZ) "Should expand in Z"
            }

            test "expand throws on underflow" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                Expect.throws (fun () -> Box.expand -2. box |> ignore) "Should throw when shrinking causes underflow"
            }

            test "expandXYZ with different distances" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let expanded = Box.expandXYZ 1. 2. 3. box
                Expect.isTrue (box.SizeX < expanded.SizeX) "Should expand in X"
                Expect.isTrue (box.SizeY < expanded.SizeY) "Should expand in Y"
                Expect.isTrue (box.SizeZ < expanded.SizeZ) "Should expand in Z"
            }

            test "expandRelative with factor 1.5" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let expanded = Box.expandRelative 1.5 box
                Expect.isTrue (eqPnt expanded.Center box.Center) "Center should remain the same"
                Expect.equal expanded.SizeX 15. "SizeX should be 15"
                Expect.equal expanded.SizeY 15. "SizeY should be 15"
                Expect.equal expanded.SizeZ 15. "SizeZ should be 15"
            }

            test "expandRelative rejects negative factor" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                Expect.throws (fun () -> Box.expandRelative -0.5 box |> ignore) "Should throw on negative factor"
            }

            test "expandRelativeXYZ with different factors" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let expanded = Box.expandRelativeXYZ 1.5 0.5 2.0 box
                Expect.isTrue (eqPnt expanded.Center box.Center) "Center should remain the same"
                Expect.equal expanded.SizeX 15. "SizeX should be 15"
                Expect.equal expanded.SizeY 5. "SizeY should be 5"
                Expect.equal expanded.SizeZ 20. "SizeZ should be 20"
            }

            // rotated and away from the origin, so that translation and rotation bugs show up
            let rotBox () =
                let q = Quaternion.createFromEulerXYZDegrees 23. (-41.) 67.
                Box.createFromAxesUnchecked(Pnt(13., -7., 5.), Vec(10., 0., 0.), Vec(0., 6., 0.), Vec(0., 0., 4.)).Rotate q

            // signed distance of each new face plane from the old one, along the old inward face normal
            let faceShifts (before:Box) (after:Box) =
                let normals = [| before.ZAxisUnit; before.YAxisUnit; -before.XAxisUnit; -before.YAxisUnit; before.XAxisUnit; -before.ZAxisUnit |]
                Array.init 6 (fun i -> (after.Faces.[i].Center - before.Faces.[i].Center) *** normals.[i])

            test "offset moves each face by its own distance" {
                let box = rotBox ()
                let d = [| 0.5; -1.0; 2.0; -0.25; 1.5; -3.0 |]
                let r = Box.offset d.[0] d.[1] d.[2] d.[3] d.[4] d.[5] box
                let shifts = faceShifts box r
                for i = 0 to 5 do
                    Expect.isTrue (eqFloat shifts.[i] d.[i]) $"Face {i} should move by {d.[i]} but moved by {shifts.[i]}"
                Expect.isTrue (eqFloat r.SizeX (10. - 1.5 - 2.0)) "SizeX"
                Expect.isTrue (eqFloat r.SizeY (6. + 1.0 + 0.25)) "SizeY"
                Expect.isTrue (eqFloat r.SizeZ (4. - 0.5 + 3.0)) "SizeZ"
                Expect.isTrue (eqVec r.XAxisUnit.AsVec box.XAxisUnit.AsVec) "X direction kept"
                Expect.isTrue (eqVec r.YAxisUnit.AsVec box.YAxisUnit.AsVec) "Y direction kept"
                Expect.isTrue (eqVec r.ZAxisUnit.AsVec box.ZAxisUnit.AsVec) "Z direction kept"
            }

            test "offset with equal distances matches expand by the negated distance" {
                let box = rotBox ()
                Expect.isTrue (Box.equalsWithin 1e-9 (Box.offset 1.2 1.2 1.2 1.2 1.2 1.2 box) (Box.expand -1.2 box)) "positive"
                Expect.isTrue (Box.equalsWithin 1e-9 (Box.offset (-0.7) (-0.7) (-0.7) (-0.7) (-0.7) (-0.7) box) (Box.expand 0.7 box)) "negative"
            }

            test "offset with all zero distances returns the same box" {
                let box = rotBox ()
                Expect.isTrue (Box.equalsExact (Box.offset 0. 0. 0. 0. 0. 0. box) box) "unchanged"
            }

            test "offset rejects collapse along every axis" {
                let box = rotBox ()
                Expect.throws (fun () -> Box.offset 0. 0. box.SizeX 0. 0. 0. box |> ignore) "X collapsed"
                Expect.throws (fun () -> Box.offset 0. box.SizeY 0. 0. 0. 0. box |> ignore) "Y collapsed"
                Expect.throws (fun () -> Box.offset box.SizeZ 0. 0. 0. 0. 0. box |> ignore) "Z collapsed"
                Expect.throws (fun () -> Box.offset (box.SizeZ - 1e-8) 0. 0. 0. 0. 0. box |> ignore) "numerically zero axis"
            }

            test "offset fails if the box would get inverted" {
                let box = rotBox ()
                Expect.throws (fun () -> Box.offset 0. 0. 6. 0. 4.1 0. box |> ignore) "X inverted"
                Expect.throws (fun () -> Box.offset 0. 3. 0. 3.1 0. 0. box |> ignore) "Y inverted"
                Expect.throws (fun () -> Box.offset 4.1 0. 0. 0. 0. 0. box |> ignore) "Z inverted by a single face"
            }

            test "offset fails on non-finite distances" {
                let box = rotBox ()
                for distance in [nan; infinity; -infinity] do
                    Expect.throws (fun () -> Box.offset 0. 0. distance 0. 0. 0. box |> ignore) "non-finite distance"
            }

            test "offset rejects flat boxes while unchecked construction allows them" {
                let q = Quaternion.createFromEulerXYZDegrees 10. 20. 30.
                let flat = Box.createFromAxesUnchecked(Pnt(3., 4., 5.), Vec(10., 0., 0.), Vec(0., 6., 0.), Vec.Zero).Rotate q
                Expect.isTrue flat.IsFlat "unchecked flat box remains supported"
                Expect.throws (fun () -> Box.offset (-1.) 0. 0. 0. 0. (-2.) flat |> ignore) "cannot offset a flat box"
                Expect.throws (fun () -> Box.offset 0. 0. 0. 0. 0. 0. flat |> ignore) "zero offset also rejects flat input"
            }

            test "offset rejects line and point boxes" {
                let line = Box.createFromAxesUnchecked(Pnt(3., 4., 5.), Vec(1., 2., 3.), Vec.Zero, Vec.Zero)
                Expect.throws (fun () -> Box.offset 0. 0. (-1.) 0. (-2.) 0. line |> ignore) "line input"
                let point = Box.createFromAxesUnchecked(Pnt(3.,4.,5.), Vec.Zero, Vec.Zero, Vec.Zero)
                Expect.throws (fun () -> Box.offset 0. 0. 0. 0. 0. 0. point |> ignore) "point input"
            }
        ]

        testList "Containment" [
            test "Contains point inside" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let pt = Pnt(5., 5., 5.)
                Expect.isTrue (box.ContainsPnt pt) "Box should contain point inside"
            }

            test "Contains point on boundary" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let pt = Pnt(10., 5., 5.)
                Expect.isTrue (box.ContainsPnt pt) "Box should contain point on boundary"
            }

            test "Contains point outside" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let pt = Pnt(11., 5., 5.)
                Expect.isFalse (box.ContainsPnt pt) "Box should not contain point outside"
            }

            test "contains static method" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let pt = Pnt(5., 5., 5.)
                Expect.isTrue (Box.containsPnt pt box) "Static method should work"
            }
        ]

        testList "BBox Conversion" [
            test "BBox for axis-aligned box" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let bbox = BBox.createFromBox box
                Expect.equal bbox.MinX 1. "BBox MinX should be 1"
                Expect.equal bbox.MinY 2. "BBox MinY should be 2"
                Expect.equal bbox.MinZ 3. "BBox MinZ should be 3"
                Expect.equal bbox.MaxX 11. "BBox MaxX should be 11"
                Expect.equal bbox.MaxY 7. "BBox MaxY should be 7"
                Expect.equal bbox.MaxZ 6. "BBox MaxZ should be 6"
            }

            test "BBox for rotated box" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 10., 0.), Vec(-10., 10., 0.), Vec(0., 0., 10.))
                let bbox = BBox.createFromBox box
                Expect.isTrue (bbox.MinX <= 0.) "BBox should contain origin"
                Expect.isTrue (bbox.MaxX >= 0.) "BBox should contain all corners"
            }
        ]

        testList "Plane Conversion" [
            test "Plane from box" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let plane = box.Plane
                Expect.isTrue (eqPnt plane.Origin box.Origin) "Plane origin should match box origin"
            }
        ]

        testList "Points and Edges" [
            test "Points array has 8 points" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let pts = box.Points
                Expect.equal pts.Length 8 "Should have 8 points"
            }

            test "Pnt0 is Origin" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.isTrue (eqPnt box.Pnt0 box.Origin) "Pnt0 should equal Origin"
            }

            test "Pnt6 is FarCorner" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                Expect.isTrue (eqPnt box.Pnt6 box.FarCorner) "Pnt6 should equal FarCorner"
            }

            test "Edges array has 12 edges" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let edges = box.Edges
                Expect.equal edges.Length 12 "Should have 12 edges"
            }

            test "Edge01 is parallel to Xaxis" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let edge = box.Edge01
                Expect.isTrue (eqPnt edge.From box.Pnt0) "Edge01 should start at Pnt0"
            }

            test "Box edges equal BBox edges after conversion" {
                // An axis-aligned Box converts to an identical BBox, so every named edge must coincide.
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let bbox = BBox.createFromBox box
                Expect.isTrue (eqLine box.Edge01 bbox.Edge01) "Edge01 should match"
                Expect.isTrue (eqLine box.Edge12 bbox.Edge12) "Edge12 should match"
                Expect.isTrue (eqLine box.Edge32 bbox.Edge32) "Edge32 should match"
                Expect.isTrue (eqLine box.Edge03 bbox.Edge03) "Edge03 should match"
                Expect.isTrue (eqLine box.Edge04 bbox.Edge04) "Edge04 should match"
                Expect.isTrue (eqLine box.Edge15 bbox.Edge15) "Edge15 should match"
                Expect.isTrue (eqLine box.Edge26 bbox.Edge26) "Edge26 should match"
                Expect.isTrue (eqLine box.Edge37 bbox.Edge37) "Edge37 should match"
                Expect.isTrue (eqLine box.Edge45 bbox.Edge45) "Edge45 should match"
                Expect.isTrue (eqLine box.Edge56 bbox.Edge56) "Edge56 should match"
                Expect.isTrue (eqLine box.Edge76 bbox.Edge76) "Edge76 should match"
                Expect.isTrue (eqLine box.Edge47 bbox.Edge47) "Edge47 should match"
            }

            test "Box reverse edges are the reverse of the forward edges" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let isReverseOf (fwd:Line3D) (rev:Line3D) = eqPnt fwd.From rev.To && eqPnt fwd.To rev.From
                Expect.isTrue (isReverseOf box.Edge01 box.Edge10) "Edge10 should be the reverse of Edge01"
                Expect.isTrue (isReverseOf box.Edge12 box.Edge21) "Edge21 should be the reverse of Edge12"
                Expect.isTrue (isReverseOf box.Edge32 box.Edge23) "Edge23 should be the reverse of Edge32"
                Expect.isTrue (isReverseOf box.Edge03 box.Edge30) "Edge30 should be the reverse of Edge03"
                Expect.isTrue (isReverseOf box.Edge04 box.Edge40) "Edge40 should be the reverse of Edge04"
                Expect.isTrue (isReverseOf box.Edge15 box.Edge51) "Edge51 should be the reverse of Edge15"
                Expect.isTrue (isReverseOf box.Edge26 box.Edge62) "Edge62 should be the reverse of Edge26"
                Expect.isTrue (isReverseOf box.Edge37 box.Edge73) "Edge73 should be the reverse of Edge37"
                Expect.isTrue (isReverseOf box.Edge45 box.Edge54) "Edge54 should be the reverse of Edge45"
                Expect.isTrue (isReverseOf box.Edge56 box.Edge65) "Edge65 should be the reverse of Edge56"
                Expect.isTrue (isReverseOf box.Edge76 box.Edge67) "Edge67 should be the reverse of Edge76"
                Expect.isTrue (isReverseOf box.Edge47 box.Edge74) "Edge74 should be the reverse of Edge47"
            }

            test "GetLine returns the line between any two different corners" {
                let box = Box.createFromAxesUnchecked(Pnt(5., 3., 2.), Vec(8., 6., 0.), Vec(-3., 4., 0.), Vec(0., 0., 7.))
                let pts = box.Points
                for i in 0..7 do
                    for j in 0..7 do
                        if i <> j then
                            let ln = box.GetLine(i, j)
                            Expect.isTrue (eqPnt ln.From pts.[i]) $"GetLine({i}, {j}).From should be point {i}"
                            Expect.isTrue (eqPnt ln.To pts.[j]) $"GetLine({i}, {j}).To should be point {j}"
                            Expect.isTrue (eqPnt (Box.getLine i j box).To pts.[j]) $"Box.getLine {i} {j} should match GetLine"
            }

            test "GetLine is bit-identical to GetPoint" {
                let box =
                    Box.createFromAxesUnchecked(Pnt(1.1, -2.3, 0.7), Vec(0.3, 0., 0.), Vec(0., 0.7, 0.), Vec(0., 0., 0.9))
                    |> Box.rotate (Quaternion.createFromDegreesVec (Vec(1., 2., 3.)) 37.)
                for i in 0..7 do
                    for j in 0..7 do
                        if i <> j then
                            let ln = box.GetLine(i, j)
                            let a = box.GetPoint i
                            let b = box.GetPoint j
                            Expect.equal [ln.FromX; ln.FromY; ln.FromZ; ln.ToX; ln.ToY; ln.ToZ] [a.X; a.Y; a.Z; b.X; b.Y; b.Z] $"GetLine({i}, {j})"
            }

            test "GetLine matches the named edges" {
                let box = Box.createFromAxesUnchecked(Pnt(5., 3., 2.), Vec(8., 6., 0.), Vec(-3., 4., 0.), Vec(0., 0., 7.))
                let same (a:Line3D) (b:Line3D) = eqPnt a.From b.From && eqPnt a.To b.To
                Expect.isTrue (same (box.GetLine(0, 1)) box.Edge01) "GetLine(0, 1) should be Edge01"
                Expect.isTrue (same (box.GetLine(1, 0)) box.Edge10) "GetLine(1, 0) should be Edge10"
                Expect.isTrue (same (box.GetLine(3, 2)) box.Edge32) "GetLine(3, 2) should be Edge32"
                Expect.isTrue (same (box.GetLine(2, 6)) box.Edge26) "GetLine(2, 6) should be Edge26"
                Expect.isTrue (same (box.GetLine(7, 4)) box.Edge74) "GetLine(7, 4) should be Edge74"
            }

            test "GetLine fails on equal or out of range indices" {
                let box = Box.createFromAxesUnchecked(Pnt(5., 3., 2.), Vec(8., 6., 0.), Vec(-3., 4., 0.), Vec(0., 0., 7.))
                Expect.throws (fun () -> box.GetLine(3, 3) |> ignore) "Equal indices should throw"
                Expect.throws (fun () -> box.GetLine(-1, 2) |> ignore) "Negative start index should throw"
                Expect.throws (fun () -> box.GetLine(2, 8) |> ignore) "End index 8 should throw"
                Expect.throws (fun () -> box.GetLine(8, 8) |> ignore) "Equal out of range indices should throw"
            }

            test "Box edges equal BBox edges via GetEdge after conversion" {
                // The 12 edges must also coincide index-by-index through GetEdge / Edges.
                let box = Box.createFromAxesUnchecked(Pnt(-4., 1., -2.), Vec(7., 0., 0.), Vec(0., 9., 0.), Vec(0., 0., 6.))
                let bbox = BBox.createFromBox box
                for i in 0..11 do
                    Expect.isTrue (eqLine (box.GetEdge i) (bbox.GetEdge i)) $"Edge at index {i} should match"
                    Expect.isTrue (eqLine box.Edges.[i] bbox.Edges.[i]) $"Edges.[{i}] should match"
            }

            test "Faces array has 6 faces" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let faces = box.Faces
                Expect.equal faces.Length 6 "Should have 6 faces"
            }

            test "BottomFace has correct origin" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let bottom = box.BottomFace
                Expect.isTrue (eqPnt bottom.Origin box.Origin) "Bottom face should start at origin"
            }

            test "TopFace has correct origin" {
                let box = Box.createFromAxesUnchecked(Pnt(1., 2., 3.), Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let top = box.TopFace
                Expect.isTrue (eqPnt top.Origin (box.Origin + box.ZAxis)) "Top face should be offset by Zaxis"
            }
        ]

        testList "Equality Methods" [
            test "equals with exact match" {
                let a = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let b = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                Expect.isTrue (Box.equalsExact a b) "Exact boxes should be equal"
            }

            test "equals with tolerance" {
                let a = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let b = Box.createFromAxesUnchecked(Pnt(0.001, 0.001, 0.001), Vec(10.001, 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                Expect.isTrue (Box.equalsWithin 0.01 a b) "Boxes should be equal within tolerance"
                Expect.isFalse (Box.equalsWithin 0.0001 a b) "Boxes should not be equal with small tolerance"
            }

            test "notEquals" {
                let a = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                let b = Box.createFromAxesUnchecked(Pnt(1., 1., 1.), Vec(10., 0., 0.), Vec(0., 10., 0.), Vec(0., 0., 10.))
                Expect.isTrue (Box.notEqualsWithin 0.5 a b) "Different boxes should not be equal"
            }
        ]

        testList "Face Area Methods" [
            test "AreaOfBiggestFace" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let area = box.AreaOfBiggestFace
                Expect.equal area 50. "Biggest face should be X*Y = 50"
            }

            test "AreaOfSmallestFace" {
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(10., 0., 0.), Vec(0., 5., 0.), Vec(0., 0., 3.))
                let area = box.AreaOfSmallestFace
                Expect.equal area 15. "Smallest face should be Y*Z = 15"
            }
        ]

        testList "Box.createFromPlaneAndPoints" [
            test "all positive projections" {
                // Plane at origin with standard axes
                let pl = PPlane.WorldXY
                // Points all in positive octant
                let pts = [| Pnt(1., 1., 1.); Pnt(2., 1., 1.); Pnt(2., 2., 1.); Pnt(1., 2., 1.)
                             Pnt(1., 1., 2.); Pnt(2., 1., 2.); Pnt(2., 2., 2.); Pnt(1., 2., 2.) |]
                let box = Box.createFromPointsAndPlane pl pts
                "positive - origin X" |> Expect.isTrue (eqFloat box.Origin.X 1.0)
                "positive - origin Y" |> Expect.isTrue (eqFloat box.Origin.Y 1.0)
                "positive - origin Z" |> Expect.isTrue (eqFloat box.Origin.Z 1.0)
                "positive - SizeX" |> Expect.isTrue (eqFloat box.SizeX 1.0)
                "positive - SizeY" |> Expect.isTrue (eqFloat box.SizeY 1.0)
                "positive - SizeZ" |> Expect.isTrue (eqFloat box.SizeZ 1.0)
            }

            test "all negative projections" {
                // Plane at origin with standard axes
                let pl = PPlane.WorldXY
                // Points all in negative octant
                let pts = [| Pnt(-2., -2., -2.); Pnt(-1., -2., -2.); Pnt(-1., -1., -2.); Pnt(-2., -1., -2.)
                             Pnt(-2., -2., -1.); Pnt(-1., -2., -1.); Pnt(-1., -1., -1.); Pnt(-2., -1., -1.) |]
                let box = Box.createFromPointsAndPlane pl pts
                "negative - origin X" |> Expect.isTrue (eqFloat box.Origin.X -2.0)
                "negative - origin Y" |> Expect.isTrue (eqFloat box.Origin.Y -2.0)
                "negative - origin Z" |> Expect.isTrue (eqFloat box.Origin.Z -2.0)
                "negative - SizeX" |> Expect.isTrue (eqFloat box.SizeX 1.0)
                "negative - SizeY" |> Expect.isTrue (eqFloat box.SizeY 1.0)
                "negative - SizeZ" |> Expect.isTrue (eqFloat box.SizeZ 1.0)
            }

            test "mixed projections" {
                // Plane at origin with standard axes
                let pl = PPlane.WorldXY
                // Points spanning across origin
                let pts = [| Pnt(-1., -1., -1.); Pnt(2., -1., -1.); Pnt(2., 1., -1.); Pnt(-1., 1., -1.)
                             Pnt(-1., -1., 1.); Pnt(2., -1., 1.); Pnt(2., 1., 1.); Pnt(-1., 1., 1.) |]
                let box = Box.createFromPointsAndPlane pl pts
                "mixed - origin X" |> Expect.isTrue (eqFloat box.Origin.X -1.0)
                "mixed - origin Y" |> Expect.isTrue (eqFloat box.Origin.Y -1.0)
                "mixed - origin Z" |> Expect.isTrue (eqFloat box.Origin.Z -1.0)
                "mixed - SizeX" |> Expect.isTrue (eqFloat box.SizeX 3.0)
                "mixed - SizeY" |> Expect.isTrue (eqFloat box.SizeY 2.0)
                "mixed - SizeZ" |> Expect.isTrue (eqFloat box.SizeZ 2.0)
            }

            test "offset plane" {
                // Plane offset from origin
                let pl = PPlane.createFromXAxisAndYAxis Vec.XAxis Vec.YAxis (Pnt(10., 10., 10.))
                // Points relative to offset
                let pts = [| Pnt(11., 11., 11.); Pnt(13., 11., 11.); Pnt(13., 12., 11.); Pnt(11., 12., 11.)
                             Pnt(11., 11., 12.); Pnt(13., 11., 12.); Pnt(13., 12., 12.); Pnt(11., 12., 12.) |]
                let box = Box.createFromPointsAndPlane pl pts
                "offset - origin X" |> Expect.isTrue (eqFloat box.Origin.X 11.0)
                "offset - origin Y" |> Expect.isTrue (eqFloat box.Origin.Y 11.0)
                "offset - origin Z" |> Expect.isTrue (eqFloat box.Origin.Z 11.0)
                "offset - SizeX" |> Expect.isTrue (eqFloat box.SizeX 2.0)
                "offset - SizeY" |> Expect.isTrue (eqFloat box.SizeY 1.0)
                "offset - SizeZ" |> Expect.isTrue (eqFloat box.SizeZ 1.0)
            }
        ]

        testList "tryGetBoxBetween" [
            test "returns the box between separated boxes" {
                let a = Box.createFromBounds(0., 0., 0., 1., 1., 1.)
                let b = Box.createFromBounds(0., 0., 2., 1., 1., 3.)
                let result = Box.tryGetBoxBetween a b
                Expect.isTrue result.IsSome "Should find the box between the inputs"
                Expect.isTrue (eqFloat result.Value.SizeZ 1.) "The gap should be one unit high"
            }

            test "returns None for a gap below the box size tolerance" {
                let tiny = 0.5e-6
                let a = Box.createFromBounds(0., 0., 0., 1., 1., 1.)
                let b = Box.createFromBounds(0., 0., 1. + tiny, 1., 1., 2. + tiny)
                let result = Box.tryGetBoxBetween a b
                Expect.isTrue result.IsNone "A gap below the valid box size should return None"
            }

            test "returns None for a transverse overlap below the box size tolerance" {
                let tiny = 0.5e-6
                let a = Box.createFromBounds(0., 0., 0., 1., 1., 1.)
                let b = Box.createFromBounds(1. - tiny, 0., 2., 2. - tiny, 1., 3.)
                let result = Box.tryGetBoxBetween a b
                Expect.isTrue result.IsNone "A transverse overlap below the valid box size should return None"
            }
        ]

        testList "IntersectRay" [
            test "ray through center of axis-aligned box" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(-5., 1., 1.), Pnt(5., 1., 1.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect"
                let tEntry, tExit = result.Value
                Expect.isTrue (eqFloat tEntry 0.5) $"Entry parameter should be 0.5, got {tEntry}"
                Expect.isTrue (eqFloat tExit 0.7) $"Exit parameter should be 0.7, got {tExit}"
            }

            test "ray missing box" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(-5., 10., 10.), Pnt(5., 10., 10.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsNone "Should not intersect"
            }

            test "ray starting inside box" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(1., 1., 1.), Pnt(3., 1., 1.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect"
                let tEntry, tExit = result.Value
                Expect.isTrue (tEntry < 0.0) $"Entry should be negative (behind ray origin), got {tEntry}"
                Expect.isTrue (tExit > 0.0) $"Exit should be positive, got {tExit}"
            }

            test "ray parallel to box face but outside" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(-1., 5., 1.), Pnt(3., 5., 1.)) // parallel to X, but Y=5 is outside
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsNone "Should not intersect (ray parallel but outside)"
            }

            test "ray parallel to box face inside slab" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(-5., 1., 1.), Pnt(5., 1., 1.)) // parallel to X, Y and Z inside box
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect"
            }

            test "rotated box ray intersection" {
                // Create a box rotated 45 degrees around Z axis
                let sqrt2over2 = sqrt 2.0 / 2.0
                let xAxis = Vec(sqrt2over2, sqrt2over2, 0.) * 2.0
                let yAxis = Vec(-sqrt2over2, sqrt2over2, 0.) * 2.0
                let zAxis = Vec(0., 0., 2.)
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), xAxis, yAxis, zAxis)
                // Ray along world X through center height
                let ray = Line3D(Pnt(-5., 0., 1.), Pnt(5., 0., 1.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect rotated box"
            }

            test "ray too short (zero length)" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(1., 1., 1.), Pnt(1., 1., 1.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsNone "Should return None for zero-length ray"
            }

            test "ray grazing box corner" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(1., 3., 2.), Pnt(3., 1., 2.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect at the corner only"
                let tEntry, tExit = result.Value
                Expect.isTrue (eqFloat tEntry 0.5) $"Entry parameter should be 0.5, got {tEntry}"
                Expect.isTrue (eqFloat tExit 0.5) $"Exit parameter should be 0.5, got {tExit}"
            }

            test "ray along box edge" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(0., 0., -1.), Pnt(0., 0., 3.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect along edge"
                let tEntry, tExit = result.Value
                Expect.isTrue (eqFloat tEntry 0.25) $"Entry parameter should be 0.25, got {tEntry}"
                Expect.isTrue (eqFloat tExit 0.75) $"Exit parameter should be 0.75, got {tExit}"
            }

            test "ray on box face" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(-1., 1., 0.), Pnt(3., 1., 0.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect along the bottom face"
                let tEntry, tExit = result.Value
                Expect.isTrue (eqFloat tEntry 0.25) $"Entry parameter should be 0.25, got {tEntry}"
                Expect.isTrue (eqFloat tExit 0.75) $"Exit parameter should be 0.75, got {tExit}"
            }

            test "static intersectRay function" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(2., 0., 0.), Vec(0., 2., 0.), Vec(0., 0., 2.))
                let ray = Line3D(Pnt(-5., 1., 1.), Pnt(5., 1., 1.))
                let result = Box.tryIntersectRay ray box
                Expect.isTrue result.IsSome "Static function should also work"
            }

            test "intersection points can be computed from parameters" {
                let box = Box.createFromAxesUnchecked(Pnt(0., 0., 0.), Vec(4., 0., 0.), Vec(0., 4., 0.), Vec(0., 0., 4.))
                let ray = Line3D(Pnt(-2., 2., 2.), Pnt(6., 2., 2.))
                let result = box.TryIntersectRay(ray)
                Expect.isTrue result.IsSome "Should intersect"
                let tEntry, tExit = result.Value
                // Compute actual intersection points
                let entryPt = ray.From + ray.Vector * tEntry
                let exitPt = ray.From + ray.Vector * tExit
                // Entry should be at x=0, exit at x=4
                Expect.isTrue (eqFloat entryPt.X 0.0) $"Entry X should be 0, got {entryPt.X}"
                Expect.isTrue (eqFloat exitPt.X 4.0) $"Exit X should be 4, got {exitPt.X}"
            }
        ]

        testList "IntersectPlane" [
            test "returns an empty ResizeArray when the plane misses" {
                let s = sqrt 0.5
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(2.*s, 2.*s, 0.), Vec(-2.*s, 2.*s, 0.), Vec(0., 0., 2.))
                let plane = NPlane.createFromNormal (Vec(0., 0., 1.)) (Pnt(0., 0., 3.))
                let points: ResizeArray<Pnt> = box.IntersectPlane plane

                Expect.equal points.Count 0 "A plane outside the oriented box should return an empty ResizeArray"
                Expect.isFalse (box.DoesIntersectPlane plane) "DoesIntersectPlane should report the miss"
                Expect.isFalse (Box.doesIntersectPlane plane box) "The static member should report the miss"
            }

            test "returns four points through the middle of a rotated box" {
                let s = sqrt 0.5
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(2.*s, 2.*s, 0.), Vec(-2.*s, 2.*s, 0.), Vec(0., 0., 2.))
                let plane = NPlane.createFromNormal (Vec(0., 0., 1.)) (Pnt(0., 0., 1.))
                let points = box.IntersectPlane plane

                Expect.equal points.Count 4 "A plane through the middle should produce a quadrilateral"
                Expect.isTrue (box.DoesIntersectPlane plane) "DoesIntersectPlane should report the intersection"
                for point in points do
                    Expect.isTrue (box.ContainsPnt point) "Every intersection point should lie on the rotated box"
                    Expect.isTrue (abs (plane.DistanceToPntSigned point) < 1e-9) "Every point should lie on the plane"
            }

            test "returns six points for a diagonal section of a rotated box" {
                let s = sqrt 0.5
                let xAxis = Vec(2.*s, 2.*s, 0.)
                let yAxis = Vec(-2.*s, 2.*s, 0.)
                let zAxis = Vec(0., 0., 2.)
                let box = Box.createFromAxesUnchecked(Pnt.Origin, xAxis, yAxis, zAxis)
                let plane = NPlane.createFromNormal (xAxis + yAxis + zAxis) box.Center
                let points = box.IntersectPlane plane

                Expect.equal points.Count 6 "A diagonal plane through the center should produce a hexagon"
                for point in points do
                    Expect.isTrue (box.ContainsPnt point) "Every intersection point should lie on the rotated box"
                    Expect.isTrue (abs (plane.DistanceToPntSigned point) < 1e-9) "Every point should lie on the plane"
            }

            test "sorts polygon points counter-clockwise around the plane normal" {
                let s = sqrt 0.5
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(2.*s, 2.*s, 0.), Vec(-2.*s, 2.*s, 0.), Vec(0., 0., 2.))
                let plane = NPlane.createFromNormal (Vec(-2., 1., 3.)) box.Center
                let points = box.IntersectPlane plane
                let mutable twiceAreaDotNormal = 0.0

                for i = 0 to points.Count - 1 do
                    let a = points.[i]
                    let b = points.[(i + 1) % points.Count]
                    twiceAreaDotNormal <-
                        twiceAreaDotNormal
                        + plane.NormalX * (a.Y * b.Z - a.Z * b.Y)
                        + plane.NormalY * (a.Z * b.X - a.X * b.Z)
                        + plane.NormalZ * (a.X * b.Y - a.Y * b.X)

                Expect.isTrue (twiceAreaDotNormal > 0.0) "The winding should follow the plane normal"
            }

            test "returns one point when the plane touches a corner" {
                let s = sqrt 0.5
                let xAxis = Vec(2.*s, 2.*s, 0.)
                let yAxis = Vec(-2.*s, 2.*s, 0.)
                let zAxis = Vec(0., 0., 2.)
                let box = Box.createFromAxesUnchecked(Pnt.Origin, xAxis, yAxis, zAxis)
                let plane = NPlane.createFromNormal (xAxis + yAxis + zAxis) box.Origin
                let points = box.IntersectPlane plane

                Expect.equal points.Count 1 "A corner touch should return one point"
                Expect.isTrue (eqPnt points.[0] box.Origin) "The touching corner should be returned"
            }

            test "returns two points when the plane touches an edge" {
                let s = sqrt 0.5
                let xAxis = Vec(2.*s, 2.*s, 0.)
                let yAxis = Vec(-2.*s, 2.*s, 0.)
                let zAxis = Vec(0., 0., 2.)
                let box = Box.createFromAxesUnchecked(Pnt.Origin, xAxis, yAxis, zAxis)
                let plane = NPlane.createFromNormal (xAxis + yAxis) box.Origin
                let points = box.IntersectPlane plane

                Expect.equal points.Count 2 "An edge touch should return its two endpoints"
                Expect.isTrue (points |> Seq.exists (eqPnt box.Origin)) "The lower edge point should be returned"
                Expect.isTrue (points |> Seq.exists (eqPnt (box.Origin + zAxis))) "The upper edge point should be returned"
            }

            test "returns four unique corners when the plane coincides with a face" {
                let s = sqrt 0.5
                let xAxis = Vec(2.*s, 2.*s, 0.)
                let yAxis = Vec(-2.*s, 2.*s, 0.)
                let zAxis = Vec(0., 0., 2.)
                let box = Box.createFromAxesUnchecked(Pnt.Origin, xAxis, yAxis, zAxis)
                let plane = NPlane.createFromNormal zAxis box.Origin
                let points = box.IntersectPlane plane

                Expect.equal points.Count 4 "A coincident face should return its four corners"
                for i = 0 to points.Count - 1 do
                    for j = i + 1 to points.Count - 1 do
                        Expect.isFalse (eqPnt points.[i] points.[j]) "Face corners should not be duplicated"
            }

            test "static member agrees with the instance member" {
                let s = sqrt 0.5
                let box = Box.createFromAxesUnchecked(Pnt.Origin, Vec(2.*s, 2.*s, 0.), Vec(-2.*s, 2.*s, 0.), Vec(0., 0., 2.))
                let plane = NPlane.createFromNormal (Vec(1., 2., 3.)) box.Center
                let instancePoints = box.IntersectPlane plane
                let staticPoints = Box.intersectPlane plane box

                Expect.equal staticPoints.Count instancePoints.Count "Both APIs should return the same point count"
                for i = 0 to instancePoints.Count - 1 do
                    Expect.isTrue (eqPnt staticPoints.[i] instancePoints.[i]) "Both APIs should return the same points"
            }
        ]
    ]
