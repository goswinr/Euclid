namespace Euclid

open System
open EuclidErrors
open System.ComponentModel


/// When Euclid is opened this module will be auto-opened.
/// It only contains extension members for type Pt.
[<AutoOpen; EditorBrowsable(EditorBrowsableState.Never)>]
module AutoOpenPt =
    open UtilEuclid

    type Pt with

        /// Returns a boolean indicating whether X or Y is NaN or Infinity.
        member inline p.IsInvalid : bool =
            isNanInfinity p.X || isNanInfinity p.Y

        /// Same as pt.IsInvalid.
        static member inline isInvalid (pt:Pt) : bool =
            pt.IsInvalid

        /// Returns a boolean indicating whether X and Y are both valid (not NaN or Infinity).
        member inline p.IsValid : bool =
            not p.IsInvalid

        /// Returns a boolean indicating whether X and Y are both valid (not NaN or Infinity).
        static member inline isValid (pt:Pt) : bool =
            pt.IsValid

        /// Returns the 2D point as 2D vector.
        member inline p.AsVc : Vc =
            Vc(p.X, p.Y)

        /// Returns the 2D point as 2D vector.
        static member inline asVc (pt:Pt) : Vc =
            pt.AsVc

        /// Returns the 2D point as 3D vector. Using 0.0 for Z.
        member inline p.AsVec : Vec =
            Vec(p.X, p.Y, 0.0)

        /// Returns the 2D point as 3D vector. Using 0.0 for Z.
        static member inline asVec (pt:Pt) : Vec =
            pt.AsVec

        /// Returns the 2D point as 3D point. Using 0.0 for Z.
        /// Use the member pt.WithZ to set Z to a different value.
        member inline p.AsPnt : Pnt =
            Pnt(p.X, p.Y, 0.0)

        /// Returns the 2D point as 3D point. Using 0.0 for Z.
        /// Use the member pt.WithZ to set Z to a different value.
        static member inline asPnt (pt:Pt) : Pnt =
            pt.AsPnt

        /// Returns a boolean indicating whether X and Y are exactly 0.0.
        member inline pt.IsOrigin : bool =
            pt.X = 0.0 && pt.Y = 0.0

        /// Returns a boolean indicating whether X and Y are exactly 0.0.
        static member inline isOrigin (pt:Pt) : bool =
            pt.IsOrigin

        /// Returns a boolean indicating if any of X and Y is not exactly 0.0.
        member inline p.IsNotOrigin : bool =
            p.X <> 0.0 || p.Y <> 0.0

        /// Returns a boolean indicating if any of X and Y is not exactly 0.0.
        static member inline isNotOrigin (pt:Pt) : bool =
            pt.IsNotOrigin

        /// Returns a boolean indicating whether the absolute value of X and Y is each less than the given tolerance.
        member inline pt.IsAlmostOrigin tol : bool =
            abs pt.X < tol && abs pt.Y < tol

        /// Returns a boolean indicating whether the absolute value of X and Y is each less than the given tolerance.
        static member inline isAlmostOrigin tol (pt:Pt) : bool =
            pt.IsAlmostOrigin tol

        /// Returns new 2D point with new X coordinate, Y stays the same.
        member inline pt.WithX x : Pt =
            Pt (x, pt.Y)

        /// Returns new 2D point with new X coordinate, Y stays the same.
        static member inline withX x (pt:Pt) : Pt =
            Pt(x, pt.Y)

        /// Returns new 2D point with new Y coordinate, X stays the same.
        member inline pt.WithY y : Pt =
            Pt (pt.X, y)

        /// Returns new 2D point with new Y coordinate, X stays the same.
        static member inline withY y (pt:Pt) : Pt =
            Pt(pt.X, y)

        /// Returns new 3D point with Z coordinate, X and Y stay the same.
        /// If you want Z to be 0.0 you can use pt.AsPnt too.
        member inline pt.WithZ z : Pnt =
            Pnt (pt.X, pt.Y, z)

        /// Returns new 3D point with Z coordinate, X and Y stay the same.
        /// If you want Z to be 0.0 you can use pt.AsPnt too.
        static member inline withZ z (pt:Pt) : Pnt =
            pt.WithZ z

        /// Returns the distance between two 2D points.
        /// The static counterpart is Pt.distance.
        member inline p.DistanceTo (b:Pt) : float =
            let x = p.X-b.X
            let y = p.Y-b.Y
            sqrt(x*x + y*y)

        /// Returns the distance between two 2D points.
        /// The instance counterpart is Pt.DistanceTo.
        static member inline distance (a:Pt) (b:Pt) : float =
            a.DistanceTo b

        /// Returns the distance between a 2D point and given x, y coordinates.
        member inline p.DistanceToXY (x:float, y:float) : float =
            let dx = p.X - x
            let dy = p.Y - y
            sqrt(dx*dx + dy*dy)

        /// Returns the distance between a 2D point and given x, y coordinates.
        static member inline distanceToXY (x:float) (y:float) (p:Pt) : float =
            p.DistanceToXY (x, y)


        /// Returns the squared distance between two 2D points.
        /// This operation is slightly faster than the distance function, and sufficient for many algorithms like finding closest points.
        /// The static counterpart is Pt.distanceSq.
        member inline p.DistanceToSq (b:Pt) : float =
            let x = p.X-b.X
            let y = p.Y-b.Y
            x*x + y*y

        /// Returns the squared distance between two 2D points.
        /// This operation is slightly faster than the distance function, and sufficient for many algorithms like finding closest points.
        /// The instance counterpart is Pt.DistanceToSq.
        static member inline distanceSq (a:Pt) (b:Pt) : float =
            a.DistanceToSq b


        /// Returns the squared distance between a 2D point and given x, y coordinates.
        member inline p.DistanceToXYSq (x:float, y:float) : float =
            let dx = p.X - x
            let dy = p.Y - y
            dx*dx + dy*dy

        /// Returns the squared distance between a 2D point and given x, y coordinates.
        static member inline distanceToXYSq (x:float) (y:float) (p:Pt) : float =
            p.DistanceToXYSq (x, y)


        /// Returns the distance from Origin (0, 0)
        member inline pt.DistanceFromOrigin : float =
            sqrt (pt.X*pt.X + pt.Y*pt.Y)

        /// Returns the distance from Origin (0, 0)
        static member inline distanceFromOrigin (pt:Pt) : float =
            pt.DistanceFromOrigin

        /// Returns the squared distance from Origin (0, 0)
        member inline pt.DistanceFromOriginSq : float =
            pt.X*pt.X + pt.Y*pt.Y

        /// Returns the squared distance from Origin (0, 0)
        static member inline distanceFromOriginSq (pt:Pt) : float =
            pt.DistanceFromOriginSq

        /// Returns new 2D point with given distance from Origin by scaling it up or down.
        member inline pt.WithDistanceFromOrigin (l:float) : Pt =
            let d = pt.DistanceFromOrigin
            if isTooTiny d then failTooSmall "Pt.WithDistanceFromOrigin" pt
            pt * (l/d)

        /// Returns new 2D point with given distance from Origin by scaling it up or down.
        static member inline withDistanceFromOrigin (l:float) (pt:Pt) : Pt =
            pt.WithDistanceFromOrigin l

        /// <summary>Rotate the 2D point counter-clockwise around the World Origin by a 2D Rotation (that has cos and sin precomputed).</summary>
        /// <param name="r">The rotation to apply.</param>
        /// <returns>The rotated 2D point.</returns>
        member inline pt.Rotate (r:Rotation2D) : Pt =
            Pt(r.Cos*pt.X - r.Sin*pt.Y,
                r.Sin*pt.X + r.Cos*pt.Y)

        /// <summary>Rotate a 2D point counter-clockwise around the World Origin by a 2D Rotation (that has cos and sin precomputed).</summary>
        /// <param name="r">The rotation to apply.</param>
        /// <param name="p">The 2D point to rotate.</param>
        /// <returns>The rotated 2D point.</returns>
        static member inline rotate (r:Rotation2D) (p:Pt) : Pt =
            Pt(r.Cos*p.X - r.Sin*p.Y,
                r.Sin*p.X + r.Cos*p.Y)

        /// <summary>Rotate the 2D point counter-clockwise around the World Origin by an angle in degrees.</summary>
        /// <param name="angDegree">The rotation angle in degrees.</param>
        /// <returns>The rotated 2D point.</returns>
        /// <remarks>For better performance precompute the Rotation2D struct and rotate with this.Rotate(rotation2D).</remarks>
        member inline pt.RotateDegrees (angDegree:float) : Pt =
            pt.Rotate (Rotation2D.createFromDegrees angDegree)

        /// <summary>Rotate a 2D point counter-clockwise around the World Origin by an angle in degrees.</summary>
        /// <param name="angDegree">The rotation angle in degrees.</param>
        /// <param name="pt">The 2D point to rotate.</param>
        /// <returns>The rotated 2D point.</returns>
        /// <remarks>For better performance precompute the Rotation2D struct and rotate with Pt.rotate.</remarks>
        static member inline rotateDegrees (angDegree:float) (pt:Pt) : Pt =
            Pt.rotate (Rotation2D.createFromDegrees angDegree) pt

        /// <summary>Rotate the 2D point counter-clockwise by an angle in radians.</summary>
        /// <remarks>For better performance precompute the Rotation2D struct and rotate with this.Rotate(rotation2D).</remarks>
        member inline pt.RotateRadians angRadians  : Pt =
            pt.Rotate (Rotation2D.createFromRadians angRadians)

        /// <summary>Rotate the 2D point counter-clockwise by an angle in radians.</summary>
        /// <remarks>For better performance precompute the Rotation2D struct and rotate with Pt.rotate.</remarks>
        static member inline rotateRadians angRadians (pt:Pt) : Pt =
            pt.RotateRadians angRadians

        /// 90-degree rotation counter-clockwise.
        /// The static counterpart is Pt.rotate90CCW.
        member inline pt.Rotated90CCW : Pt =
            Pt( -pt.Y, pt.X)

        /// 90-degree rotation counter-clockwise.
        /// The instance counterpart is Pt.Rotated90CCW.
        static member inline rotate90CCW (pt:Pt) : Pt =
            pt.Rotated90CCW

        /// 90-degree rotation clockwise.
        /// The static counterpart is Pt.rotate90CW.
        member inline pt.Rotated90CW : Pt =
            Pt(pt.Y, -pt.X)

        /// 90-degree rotation clockwise.
        /// The instance counterpart is Pt.Rotated90CW.
        static member inline rotate90CW (pt:Pt) : Pt =
            pt.Rotated90CW

        /// Rotates the 2D point by a given number of quarter-circles (i.e. multiples of 90
        /// degrees or Pi/2 radians). A positive number rotates counter-clockwise, a
        /// negative number rotates clockwise. The length of the vector is preserved.
        member inline pt.RotateByQuarterCircle(numberOfQuarters:int) : Pt =
            Pt.rotateByQuarterCircle numberOfQuarters pt

        /// Rotates a point by a given number of quarter-circles (i.e. multiples of 90
        /// degrees or Pi/2 radians). A positive number rotates counter-clockwise, a
        /// negative number rotates clockwise. The length of the vector is preserved.
        static member rotateByQuarterCircle (numberOfQuarters:int) (v:Pt) : Pt=
            let mutable nQuad = numberOfQuarters % 4
            if nQuad < 0 then nQuad <- nQuad + 4
            match nQuad with
            | 0 -> v
            | 1 -> Pt(-v.Y, v.X)
            | 2 -> Pt(-v.X, -v.Y)
            | 3 -> Pt(v.Y, -v.X)
            | _ -> v // should never happen

        /// Returns the Diamond Angle from this point to another point.
        /// Calculates the proportion of X to Y component.
        /// It is always positive and in the range of 0.0 to 4.0 (for 360 degrees)
        /// 0.0 = XAxis, going counter-clockwise.
        /// It is the fastest angle calculation since it does not involve Cosine or ArcTangent functions.
        /// Fails if the two points are coincident or too close together.
        /// The static counterpart is Pt.directionDiamondFromTo.
        member inline p.DirectionDiamondTo(o:Pt) : float =
            // https://stackoverflow.com/a/14675998/969070
            let x = o.X-p.X
            let y = o.Y-p.Y
            if isTooTiny (abs(x) + abs(y)) then failTooSmall "Pt.DirectionDiamondTo" p
            if y >= 0.0 then
                if x >= 0.0 then
                    y/(x+y)
                else
                    1.0 - x/(-x+y)
            else
                if x < 0.0 then
                    2.0 - y/(-x-y)
                else
                    3.0 + x/(x-y)

        /// Returns the Diamond Angle from 'fromPt' to 'toPt'.
        /// Calculates the proportion of X to Y component.
        /// It is always positive and in the range of 0.0 to 4.0 (for 360 degrees)
        /// 0.0 = XAxis, going counter-clockwise.
        /// It is the fastest angle calculation since it does not involve Cosine or ArcTangent functions.
        /// Fails if the two points are coincident or too close together.
        /// The instance counterpart is Pt.DirectionDiamondTo.
        static member inline directionDiamondFromTo (fromPt:Pt) (toPt:Pt) : float =
            fromPt.DirectionDiamondTo(toPt)

        /// Returns the angle in radians from this point to another point.
        /// 0.0 = XAxis, going counter-clockwise till two Pi.
        /// Fails if the two points are coincident or too close together.
        /// The static counterpart is Pt.direction2PiFromTo.
        member inline p.Direction2PiTo(o:Pt) : float =
            // https://stackoverflow.com/a/14675998/969070
            let x = o.X-p.X
            let y = o.Y-p.Y
            if isTooTiny (abs(x) + abs(y)) then failTooSmall "Pt.Direction2PiTo" p
            let a = Math.Atan2(y, x)
            if a < 0. then  a + UtilEuclid.twoPi
            else            a

        /// Returns the angle in radians from 'fromPt' to 'toPt'.
        /// 0.0 = XAxis, going counter-clockwise till two Pi.
        /// Fails if the two points are coincident or too close together.
        /// The instance counterpart is Pt.Direction2PiTo.
        static member inline direction2PiFromTo (fromPt:Pt) (toPt:Pt) : float =
            fromPt.Direction2PiTo(toPt)

        /// Returns the angle in degrees from this point to another point.
        /// 0.0 = XAxis, going counter-clockwise till 360.
        /// Fails if the two points are coincident or too close together.
        /// The static counterpart is Pt.direction360FromTo.
        member inline p.Direction360To(o:Pt) : float =
            p.Direction2PiTo o |> toDegrees

        /// Returns the angle in degrees from 'fromPt' to 'toPt'.
        /// 0.0 = XAxis, going counter-clockwise till 360.
        /// Fails if the two points are coincident or too close together.
        /// The instance counterpart is Pt.Direction360To.
        static member inline direction360FromTo (fromPt:Pt) (toPt:Pt) : float =
            fromPt.Direction360To(toPt)

        /// Returns the closest point on a finite line segment to test point.
        /// The line segment is given as a Line2D `ln`.
        /// Fails if the line is degenerate (zero-length).
        member inline testPt.ClosestPointOnLine(ln:Line2D) : Pt =
            XLineXY.clPtLn(ln.FromX, ln.FromY, ln.VectorX, ln.VectorY, testPt.X, testPt.Y)

        /// Returns the closest point on a finite line segment to test point.
        /// The line segment is given as a Line2D `ln`.
        /// Fails if the line is degenerate (zero-length).
        static member inline closestPointOnLine (ln:Line2D) (testPt:Pt) : Pt =
            testPt.ClosestPointOnLine(ln)

        /// Returns the squared distance between point and finite line segment.
        /// The line segment is given as a Line2D `ln`.
        member inline testPt.DistanceToLineSq(ln:Line2D) : float =
            XLineXY.sqDistLnPt(ln.FromX, ln.FromY, ln.VectorX, ln.VectorY, testPt.X, testPt.Y)

        /// Returns the squared distance between point and finite line segment.
        /// The line segment is given as a Line2D `ln`.
        static member inline distanceToLineSq (ln:Line2D) (testPt:Pt) : float =
            testPt.DistanceToLineSq(ln)

        /// Returns the distance between point and finite line segment.
        /// The line segment is given as a Line2D `ln`.
        member inline testPt.DistanceToLine(ln:Line2D) : float =
            testPt.DistanceToLineSq ln |> sqrt

        /// Returns the distance between point and finite line segment.
        /// The line segment is given as a Line2D `ln`.
        static member inline distanceToLine (ln:Line2D) (testPt:Pt) : float =
            testPt.DistanceToLine(ln)



        // #endregion
        // #region Static members



        /// Checks if two 2D points are equal within tolerance.
        /// The tolerance applies to the X and Y coordinates separately, not to the Euclidean distance between the points.
        /// Use Pt.equalsExact to check for an exact match.
        static member inline equalsWithin (tol:float) (a:Pt) (b:Pt) : bool =
            abs (a.X-b.X) <= tol &&
            abs (a.Y-b.Y) <= tol

        /// Checks if two 2D points are exactly equal.
        /// Compares each field with the = operator, so a NaN value is never equal.
        static member inline equalsExact (a:Pt) (b:Pt) : bool =
            a.X = b.X &&
            a.Y = b.Y

        /// Check if two 2D points are not equal within a given tolerance.
        /// The tolerance applies to the X and Y coordinates separately, not to the Euclidean distance between the points.
        static member notEqualsWithin (tol:float) (a:Pt) (b:Pt) : bool =
            abs (a.X-b.X) > tol ||
            abs (a.Y-b.Y) > tol

        /// Accepts any type that has X and Y (UPPERCASE) members that can be converted to float values.
        /// Internally this is not using reflection at runtime but F# Statically Resolved Type Parameters at compile time.
        static member inline createFromMembersXY pt : Pt =
            let x = ( ^T : (member X: _) pt)
            let y = ( ^T : (member Y: _) pt)
            try
                Pt(float x, float y)
            with e ->
                fail2 "Pt.createFromMembersXY" pt e |> unbox // unbox to make type checker happy

        /// Accepts any type that has x and y (lowercase) members that can be converted to float values.
        /// Internally this is not using reflection at runtime but F# Statically Resolved Type Parameters at compile time.
        static member inline createFromMembersxy pt : Pt =
            let x = ( ^T : (member x: _) pt)
            let y = ( ^T : (member y: _) pt)
            try
                Pt(float x, float y)
            with e ->
                fail2 "Pt.createFromMembersxy" pt e |> unbox // unbox to make type checker happy


        /// Create a 2D point from X and Y components.
        static member inline create (x:float) (y:float) : Pt =
            Pt(x, y)

        /// Create 2D point from 3D point. Ignoring Z component.
        static member inline createFromPnt (p:Pnt) : Pt =
            Pt (p.X, p.Y)

        /// Create 2D point from 2D vector.
        static member inline createFromVc (v:Vc) : Pt =
            Pt (v.X, v.Y)

        /// Create 2D point from 2D unit-vector.
        static member inline createFromUnitVc (v:UnitVc) : Pt =
            Pt (v.X, v.Y)

        /// Gets the X value of 2D point.
        static member inline getX (pt:Pt) : float =
            pt.X

        /// Gets the Y value of 2D point.
        static member inline getY (pt:Pt) : float =
            pt.Y

        /// Adds two 2D points. Returns a new 2D point.
        static member inline add (a:Pt) (b:Pt) : Pt =
            a + b

        /// Returns the midpoint of two 2D points.
        static member inline midPt (a:Pt) (b:Pt) : Pt =
            Pt((a.X + b.X) * 0.5, (a.Y + b.Y) * 0.5)

        /// Scales a 2D point by a factor. Returns a new 2D point.
        static member inline scale (f:float) (pt:Pt) : Pt =
            pt*f

        /// <summary>Scales a 2D point by a factor around a given center point.</summary>
        /// <param name="cen">The center point of the scaling.</param>
        /// <param name="factor">The scale factor.</param>
        /// <param name="pt">The 2D point to scale.</param>
        /// <returns>The scaled 2D point.</returns>
        static member inline scaleOn (cen:Pt) (factor:float) (pt:Pt) : Pt =
            Pt(cen.X + (pt.X - cen.X) * factor,
               cen.Y + (pt.Y - cen.Y) * factor)

        /// Move a 2D point by a vector.
        static member inline move (shift:Vc) (pt:Pt) : Pt =
            pt + shift

        /// Add a float to X component of a 2D point. Returns a new 2D point.
        static member inline moveX (x:float) (pt:Pt) : Pt =
            Pt (pt.X+x, pt.Y)

        /// Add a float to Y component of a 2D point. Returns a new 2D point.
        static member inline moveY (y:float) (pt:Pt) : Pt =
            Pt (pt.X, pt.Y+y)

        /// Returns angle between three 2D Points in radians. Range 0.0 to Pi.
        static member inline anglePiPoints (ptPrev:Pt) (ptThis:Pt) (ptNext:Pt) : float =
            anglePiOfVcs "Pt.anglePiPoints"
                (ptPrev.X - ptThis.X) (ptPrev.Y - ptThis.Y)
                (ptNext.X - ptThis.X) (ptNext.Y - ptThis.Y)

        /// Returns angle between three 2D Points in degrees. Range 0.0 to 180
        static member inline angle180Points (ptPrev:Pt) (ptThis:Pt) (ptNext:Pt) : float =
            Pt.anglePiPoints ptPrev ptThis ptNext |> toDegrees

        /// Returns a (not unitized) bisector vector in the middle direction from ptThis.
        /// Code : (ptPrev-ptThis).Unitized  + (ptNext-ptThis).Unitized
        /// ptPrev * ptThis * ptNext ->   bisector vector
        static member inline bisector (ptPrev:Pt) (ptThis:Pt) (ptNext:Pt) : Vc =
            let ax = ptPrev.X - ptThis.X
            let ay = ptPrev.Y - ptThis.Y
            let bx = ptNext.X - ptThis.X
            let by = ptNext.Y - ptThis.Y
            let la = sqrt (ax*ax + ay*ay)
            if isTooTiny la then failTooSmall "Pt.bisector: ptPrev to ptThis" (Vc(ax, ay))
            let lb = sqrt (bx*bx + by*by)
            if isTooTiny lb then failTooSmall "Pt.bisector: ptNext to ptThis" (Vc(bx, by))
            Vc(ax/la + bx/lb, ay/la + by/lb)

        /// <summary>Rotate a 2D point counter-clockwise around a center point by a 2D Rotation (that has cos and sin precomputed).</summary>
        /// <param name="cen">The center point of the rotation.</param>
        /// <param name="r">The rotation to apply.</param>
        /// <param name="pt">The 2D point to rotate.</param>
        /// <returns>The rotated 2D point.</returns>
        static member inline rotateAround (cen:Pt) (r:Rotation2D) (pt:Pt) : Pt =
            let x = pt.X - cen.X
            let y = pt.Y - cen.Y
            Pt (r.Cos*x - r.Sin*y + cen.X,
                r.Sin*x + r.Cos*y + cen.Y)

        /// <summary>Rotate the 2D point counter-clockwise around a center point by a 2D Rotation (that has cos and sin precomputed).</summary>
        /// <param name="cen">The center point of the rotation.</param>
        /// <param name="r">The rotation to apply.</param>
        /// <returns>The rotated 2D point.</returns>
        member inline pt.RotateAround (cen:Pt) (r:Rotation2D) : Pt =
            Pt.rotateAround cen r pt

        /// <summary>Rotate the 2D point counter-clockwise around a center point by an angle in degrees.</summary>
        /// <param name="cen">The center point of the rotation.</param>
        /// <param name="angDegree">The rotation angle in degrees.</param>
        /// <returns>The rotated 2D point.</returns>
        member inline pt.RotateDegreesAround (cen:Pt) (angDegree:float) : Pt =
            Pt.rotateAround cen (Rotation2D.createFromDegrees angDegree) pt

        /// <summary>Rotate a 2D point counter-clockwise around a center point by an angle in degrees.</summary>
        /// <param name="cen">The center point of the rotation.</param>
        /// <param name="angDegree">The rotation angle in degrees.</param>
        /// <param name="pt">The 2D point to rotate.</param>
        /// <returns>The rotated 2D point.</returns>
        static member inline rotateDegreesAround (cen:Pt) (angDegree:float) (pt:Pt) : Pt =
            Pt.rotateAround cen (Rotation2D.createFromDegrees angDegree) pt

        /// <summary>Rotate the 2D point counter-clockwise around a center point by an angle in radians.</summary>
        /// <param name="cen">The center point of the rotation.</param>
        /// <param name="angRadians">The rotation angle in radians.</param>
        /// <returns>The rotated 2D point.</returns>
        member inline pt.RotateRadiansAround (cen:Pt) (angRadians:float) : Pt =
            Pt.rotateAround cen (Rotation2D.createFromRadians angRadians) pt

        /// <summary>Rotate a 2D point counter-clockwise around a center point by an angle in radians.</summary>
        /// <param name="cen">The center point of the rotation.</param>
        /// <param name="angRadians">The rotation angle in radians.</param>
        /// <param name="pt">The 2D point to rotate.</param>
        /// <returns>The rotated 2D point.</returns>
        static member inline rotateRadiansAround (cen:Pt) (angRadians:float) (pt:Pt) : Pt =
            Pt.rotateAround cen (Rotation2D.createFromRadians angRadians) pt

        /// Returns a point that is at a given distance from a 2D point in the direction of another point.
        static member inline pointAtDistance (fromPt:Pt) (dirPt:Pt) (distance:float) : Pt =
            let x = dirPt.X - fromPt.X
            let y = dirPt.Y - fromPt.Y
            let len = sqrt(x*x + y*y)
            if isTooTiny len then failTooClose "Pt.pointAtDistance" fromPt dirPt
            let fac = distance / len
            Pt(fromPt.X + x*fac,
               fromPt.Y + y*fac)

        /// Linearly interpolates between two 2D points.
        /// e.g. rel=0.5 will return the middle point, rel=1.0 the endPoint,
        /// rel=3.0 a point three times the distance beyond the end point.
        /// Same as Pt.lerp.
        static member inline divPt (fromPt:Pt) (toPt:Pt) (rel:float) : Pt =
            Pt( fromPt.X + (toPt.X-fromPt.X)*rel,
                fromPt.Y + (toPt.Y-fromPt.Y)*rel)

        /// Linearly interpolates between two 2D points.
        /// e.g. rel=0.5 will return the middle point, rel=1.0 the endPoint,
        /// rel=3.0 a point three times the distance beyond the end point.
        /// Same as Pt.divPt.
        static member inline lerp (fromPt:Pt) (toPt:Pt) (rel:float) : Pt =
            Pt.divPt fromPt toPt rel

        /// Snaps to a point if it is within the snapDistance.
        /// otherwise returns the original point.
        static member inline snapIfClose (snapDistance:float) (snapTo:Pt) (pt:Pt) : Pt =
            let v = snapTo-pt
            if v.Length < snapDistance then snapTo else pt

        /// Snaps the point's coordinates to the given precision.
        /// e.g. snap 0.1 Pt(0.123, 0.456) -> Pt(0.1, 0.5)
        /// e.g. snap 10  Pt(3    , 19)    -> Pt(0  , 20)
        /// does: (Math.Round (x/precision)) * precision
        static member inline snap (precision:float) (pt:Pt) : Pt =
            if isTooTiny (precision) then fail $"Pt.snap: precision too small or negative:{precision}"
            Pt( (Math.Round (pt.X/precision)) * precision,
                (Math.Round (pt.Y/precision)) * precision)

        /// <summary>
        /// Projects a test point onto an endless line defined by an origin point and a unit direction vector.
        /// </summary>
        /// <param name="fromPt">The origin point of the endless line.</param>
        /// <param name="uv">The unit direction vector describing the orientation of the endless line.</param>
        /// <param name="testPt">The point to be projected onto the line.</param>
        /// <returns>The parameter (scalar value) along the unit vector at which the projection of testPt falls on the line.</returns>
        static member inline projectedParameterOnUnitVc (fromPt:Pt) (uv:UnitVc) (testPt:Pt) : float =
            (testPt.X - fromPt.X) * uv.X + (testPt.Y - fromPt.Y) * uv.Y

        /// <summary>
        /// Projects a test point onto an endless line defined by an origin point and a direction vector.
        /// </summary>
        /// <param name="fromPt">The origin point of the endless line.</param>
        /// <param name="v">The direction vector of the endless line. Does not need to be unitized.</param>
        /// <param name="testPt">The point to be projected onto the line.</param>
        /// <returns>The parameter (scaling factor for the direction vector) at which the projection of testPt falls on the line.</returns>
        static member inline projectedParameterOnVc (fromPt:Pt) (v:Vc) (testPt:Pt) : float =
            let lenSq = v.LengthSq
            if isTooTinySq(lenSq) then failTooSmall "Pt.projectedParameterOnVc" v
            (v.X * (testPt.X - fromPt.X) + v.Y * (testPt.Y - fromPt.Y)) / lenSq

        /// <summary>
        /// Projects a test point onto an endless line defined by two points.
        /// </summary>
        /// <param name="fromPt">The start point defining the endless line.</param>
        /// <param name="toPt">The end point defining the direction of the endless line.</param>
        /// <param name="testPt">The point to be projected onto the line.</param>
        /// <returns>The parameter along the line direction (fromPt to toPt) at which the projection of testPt falls.
        /// A value of 0.0 corresponds to fromPt, 1.0 corresponds to toPt.</returns>
        static member inline projectedParameterBetweenPoints (fromPt:Pt) (toPt:Pt) (testPt:Pt) : float =
            let vx = toPt.X - fromPt.X
            let vy = toPt.Y - fromPt.Y
            let lenSq = vx*vx + vy*vy
            if isTooTinySq(lenSq) then failTooClose "Pt.projectedParameterBetweenPoints" fromPt toPt
            (vx * (testPt.X - fromPt.X) + vy * (testPt.Y - fromPt.Y)) / lenSq

        /// Returns the closer point of the two points to the reference given point.
        /// When both points are equally close, the first point is returned.
        static member closestOfTwo (pt1:Pt) (pt2:Pt) (referencePoint:Pt) : Pt =
            let d1 = Pt.distanceSq pt1 referencePoint
            let d2 = Pt.distanceSq pt2 referencePoint
            if d1 <= d2 then
                pt1
            else
                pt2

        // #endregion
