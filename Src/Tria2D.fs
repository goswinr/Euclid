namespace Euclid

open System
open UtilEuclid
open EuclidErrors

/// A type containing only static member functions for operations on 2D Triangles.
type Tria2D =

    /// Returns the determinant (2D cross product), i.e., the signed double area of a triangle.
    /// If the result is positive, the points are in counter-clockwise order.
    static member inline  det (a:Pt, b:Pt, c:Pt) :float =
        // 2 edges of the triangle as vectors
        let vX = b.X - a.X
        let vY = b.Y - a.Y
        let wX = c.X - a.X
        let wY = c.Y - a.Y
        // Cross Product of the two edges
        vX * wY - vY * wX

    /// Returns the signed area of a triangle.
    /// If the result is positive, the points are in counter-clockwise order.
    static member inline areaSigned (a:Pt) (b:Pt) (c:Pt) :float =
        Tria2D.det(a, b, c) * 0.5

    /// Returns the double area of a triangle.
    /// This is the fastest way to get a comparison or sorting value for the areas of triangles.
    /// This is just the absolute value of the 2D Cross Product.
    static member inline areaDouble (a:Pt) (b:Pt) (c:Pt) :float =
        abs(Tria2D.det(a, b, c))

    /// Returns the area of a triangle described by 3 points.
    static member inline area (a:Pt) (b:Pt) (c:Pt) : float =
        Tria2D.areaDouble a b c *  0.5


    /// Checks if three points are in one line.
    /// This is a very fast check, but it is hard to find an appropriate tolerance.
    /// The tolerance maxAreaParallelogram is the area of the parallelogram described by two vectors created from the 3 points.
    /// So it also returns TRUE if the points are equal or very close to each other.
    /// Returns FALSE for NaN input values.
    /// Use Tria2D.isLinearWithin if you need better control over the actual tolerance distance.
    /// Use Tria2D.isLinearFast for the default tolerance of 0.001.
    static member inline isLinearFastWithin (maxAreaParallelogram:float) (a:Pt) (b:Pt) (c:Pt) : bool =
        let doubleArea = Tria2D.areaDouble a b c
        doubleArea < maxAreaParallelogram

    /// Checks if three points are in one line.
    /// This is a very fast check, but it is hard to find an appropriate tolerance. (Default is 0.001)
    /// This tolerance is the area of the parallelogram described by two vectors created from the 3 points.
    /// So it also returns TRUE if the points are equal or very close to each other.
    /// Returns FALSE for NaN input values.
    /// Use Tria2D.isLinear if you need better control over the actual tolerance distance.
    /// Uses the default maxAreaParallelogram of 0.001. Use Tria2D.isLinearFastWithin to set it.
    static member inline isLinearFast (a:Pt) (b:Pt) (c:Pt) : bool =
        Tria2D.isLinearFastWithin 0.001 a b c


    /// Checks if three points are in one line.
    /// By finding the biggest angle in the triangle.
    /// And then measuring the distance from this point to the line defined by the other two points.
    /// Returns TRUE if this distance is less than distanceTolerance, or if two points are closer than distanceTolerance.
    /// Use Tria2D.isLinear for the default distanceTolerance of 1e-6.
    static member isLinearWithin (distanceTolerance:float) (a:Pt) (b:Pt) (c:Pt) : bool =
        let inline _distanceSqLineToPtInfinite(lnFrom:Pt, lnTo:Pt, p:Pt,  lnSqLen:float) =
            // rewritten from Line3D.distanceLineToPtInfinite
            // http://mathworld.wolfram.com/Point-LineDistance3-Dimensional.html
            let x = lnFrom.X - lnTo.X
            let y = lnFrom.Y - lnTo.Y
            let u = lnFrom.X - p.X
            let v = lnFrom.Y - p.Y
            let dot = x*u + y*v
            let t = dot/lnSqLen
            let x' = lnFrom.X - x * t
            let y' = lnFrom.Y - y * t
            let u' = x' - p.X
            let v' = y' - p.Y
            u'*u' + v'*v'

        let abX = b.X - a.X
        let abY = b.Y - a.Y
        let bcX = c.X - b.X
        let bcY = c.Y - b.Y
        let caX = a.X - c.X
        let caY = a.Y - c.Y
        let abLenSq = abX*abX + abY*abY
        let bcLenSq = bcX*bcX + bcY*bcY
        let caLenSq = caX*caX + caY*caY
        let distSq = distanceTolerance*distanceTolerance
        // previously:
        // Fails if any of the points are closer than the given distance tolerance to each other.
        // if not(distSq < abLenSq) then EuclidException.Raisef "Points.areInLine failed on very short line %O to %O " a b
        // if not(distSq < bcLenSq) then EuclidException.Raisef "Points.areInLine failed on very short line %O to %O " b c
        // if not(distSq < caLenSq) then EuclidException.Raisef "Points.areInLine failed on very short line %O to %O " c a
        if abLenSq < distSq || bcLenSq < distSq || caLenSq < distSq then // two or more points are too close to each other
            true
        else
            let dotA = abX*caX + abY*caY
            let dotB = bcX*abX + bcY*abY
            let dotC = caX*bcX + caY*bcY
            // the corner with the biggest dot product is the one with the biggest angle,
            // so the one with the closest distance to the opposite line in this triangle
            if dotA > dotB && dotA > dotC then
                _distanceSqLineToPtInfinite(b, c, a, bcLenSq) < distSq
            elif dotB > dotA && dotB > dotC then
                _distanceSqLineToPtInfinite(c, a, b, caLenSq) < distSq
            else
                _distanceSqLineToPtInfinite(a, b, c, abLenSq) < distSq

    /// Checks if three points are in one line.
    /// By finding the biggest angle in the triangle.
    /// And then measuring the distance from this point to the line defined by the other two points.
    /// Uses the default distanceTolerance of 1e-6. Use Tria2D.isLinearWithin to set it.
    static member isLinear (a:Pt) (b:Pt) (c:Pt) : bool =
        Tria2D.isLinearWithin 1e-6 a b c


    /// Returns the offset point based on the previous and next normals, the distance and the precomputed cosine (= dot product of nPrev * nNext).
    /// Returns Infinity if the cosine is -1.0 (normals in opposite directions at a 180-degree U-turn).
    static member inline private offsetPtCore (pt:Pt) (dist:float) (nPrev:UnitVc) (nNext:UnitVc) (cosine:float) : Pt =
        // based on https://www.angusj.com/clipper2/Docs/Trigonometry.htm
        pt + (nPrev + nNext) * (dist / (1.0 + cosine)) // offset point


    /// Returns the capped offset point for a near-180-degree U-turn corner.
    /// The exact miter would shoot towards infinity, so the corner is capped at the 179-degree
    /// threshold. The result is scaled by 'dist' and lies on the same side as 'offsetPtCore'.
    /// This mirrors Offset2D.handleUTurn with UTurn.UseThreshold.
    static member inline private offsetPtUTurn (pt:Pt) (dist:float) (nPrev:UnitVc) (nNext:UnitVc) : Pt =
        let v = nPrev.Rotated90CCW + nNext.Rotated90CW // the offset direction, with length of almost 2.0
        let cosHalf = sqrt ((1.0 + float Cosine.``179.0``) / 2.0) // cosine of half the threshold angle = cosine of 89.5 degrees
        pt + v * (0.5 * dist / cosHalf) // hypotenuse = adjacent / cos(angle); *0.5 because v length is almost 2.0


    /// Returns the offset point based on the previous and next normals, the distance and the precomputed cosine (= dot product of nPrev * nNext).
    /// Checks for 180 degrees U-turns and caps them at 179 degrees.
    static member inline private offsetPtCoreSafe (pt:Pt) (dist:float) (nPrev:UnitVc) (nNext:UnitVc) (cosine:float) : Pt =
        if withMeasure cosine < Cosine.``179.0`` then // check for 180 degrees U-turns, (0.0 degrees are handled fine)
            Tria2D.offsetPtUTurn pt dist nPrev nNext
        else
            Tria2D.offsetPtCore pt dist nPrev nNext cosine


    /// Offsets one point by a given distance.
    /// If the points 'prev', 'this' and 'next' are in counter-clockwise order, the offset is inwards.
    /// Otherwise it is outwards.
    /// A negative offset distance inverts the direction.
    static member offsetPt (dist:float) (prev:Pt) (next:Pt) (ptToOffset:Pt) : Pt =
        let vPrev = ptToOffset - prev |> Vc.unitize
        let vNext = next - ptToOffset |> Vc.unitize
        let nPrev = vPrev |> UnitVc.rotate90CCW
        let nNext = vNext |> UnitVc.rotate90CCW
        let cosine = nPrev *** nNext
        // check for 180 degrees U-turns. 179 degrees is exactly -0.9998476951563913
        // 0 degrees are handled fine
        if withMeasure cosine < Cosine.``179.0`` then // check for 180 degrees U-turns, (0.0 degrees are handled fine)
            Tria2D.offsetPtUTurn ptToOffset dist nPrev nNext
        else
            Tria2D.offsetPtCore ptToOffset dist nPrev nNext cosine


    /// Offsets all points by a given distance.
    /// If the points are in counter-clockwise order, the offset is inwards.
    /// Otherwise it is outwards.
    /// A negative offset distance inverts the direction.
    static member offset (dist:float) (a:Pt) (b:Pt) (c:Pt) : Pt*Pt*Pt =
        let na = b-a |> Vc.unitize |> UnitVc.rotate90CCW
        let nb = c-b |> Vc.unitize |> UnitVc.rotate90CCW
        let nc = a-c |> Vc.unitize |> UnitVc.rotate90CCW
        let cosineA = na *** nc
        let  cosineB = na *** nb
        let  cosineC = nb *** nc
        (Tria2D.offsetPtCoreSafe a dist na nc cosineA,
         Tria2D.offsetPtCoreSafe b dist na nb cosineB,
         Tria2D.offsetPtCoreSafe c dist nb nc cosineC)


    /// Finds the offset point based on
    /// the previous and next unit normals (= offset direction),
    /// and their offset distances.
    /// Returns ValueNone if the two normals are parallel, unless they point in the same direction and the distances are equal.
    /// This is the core function for offsetting variable. it is used by Tria2D.tryOffsetPtVar(..).
    static member tryOffsetPtVariableByNormals (prevDist:float) (nextDist:float) (prevN:UnitVc) (nextN:UnitVc) (ptToOffset:Pt) : Pt voption =
        // first get two offset lines to intersect:
        let prevPt = ptToOffset + prevN * prevDist
        let nextPt = ptToOffset + nextN * nextDist
        let prevDir = prevN.Rotated90CCW // for line-line intersection it doesn't matter which side they are rotated to
        let nextDir = nextN.Rotated90CCW

        // Start line-line intersection:
        // first check if the two lines are parallel:
        let aXb = prevDir.Cross nextDir // the cross product of the two vectors

        if abs aXb > zeroLengthTolerance then  // not parallel
            // find line-line intersection using 2D Cross Product:
            // https://www.youtube.com/watch?v=c065KoXooSw and
            // https://gist.github.com/EgoMoose/f3d22a503e0598c12d1e3926dc72fb19det
            let tPrev = ((nextPt-prevPt).Cross nextDir) / aXb
            // evaluate the parameter on prev
            let xPt = prevPt + prevDir * tPrev // the offset point
            ValueSome xPt

        elif abs (prevDist - nextDist) < zeroLengthTolerance && prevDir *** nextDir > 0.0 then // parallel, same direction, and offset distances are the same, so no intersection is needed
            ValueSome prevPt //(pt + prevN * prevDist + nextN * nextDist * 0.5) // average out?
        else
            ValueNone

    /// Finds the offset point based on
    /// the previous and next unit normals (= offset direction),
    /// and their offset distances.
    /// Fails if the two normals are parallel, unless they point in the same direction and the distances are equal.
    /// Use Tria2D.tryOffsetPtVarByNormals to get ValueNone instead.
    static member offsetPtVariableByNormals (prevDist:float) (nextDist:float) (prevN:UnitVc) (nextN:UnitVc) (ptToOffset:Pt) : Pt =
        match Tria2D.tryOffsetPtVariableByNormals prevDist nextDist prevN nextN ptToOffset with
        | ValueSome pt -> pt
        | ValueNone -> fail $"Tria2D.offsetPtVariableByNormals: the normals {prevN} and {nextN} are parallel, so the offset lines at distances {prevDist} and {nextDist} from {ptToOffset} do not intersect."

    /// Finds the offset point based on
    /// the previous and next points,
    /// and their offset distances.
    /// A positive offset distance will be to the left side of the line from 'prev' to 'ptToOffset'.
    /// A negative offset distance inverts the direction.
    /// Returns ValueNone if the three points are collinear, unless they go in the same direction and the distances are equal.
    /// This function uses Tria2D.tryOffsetPtVarByNormals(..) internally.
    static member tryOffsetPtVariable (distPrev:float) (distNext:float) (prev:Pt) (next:Pt) (ptToOffset:Pt) : Pt voption =
        let vPrev = ptToOffset - prev |> Vc.unitize
        let vNext = next - ptToOffset |> Vc.unitize
        let nPrev = vPrev |> UnitVc.rotate90CCW
        let nNext = vNext |> UnitVc.rotate90CCW
        Tria2D.tryOffsetPtVariableByNormals distPrev distNext nPrev nNext ptToOffset

    /// Finds the offset point based on
    /// the previous and next points,
    /// and their offset distances.
    /// A positive offset distance will be to the left side of the line from 'prev' to 'ptToOffset'.
    /// A negative offset distance inverts the direction.
    /// Fails if the three points are collinear, unless they go in the same direction and the distances are equal.
    /// Use Tria2D.tryOffsetPtVar to get ValueNone instead.
    static member offsetPtVariable (distPrev:float) (distNext:float) (prev:Pt) (next:Pt) (ptToOffset:Pt) : Pt =
        match Tria2D.tryOffsetPtVariable distPrev distNext prev next ptToOffset with
        | ValueSome pt -> pt
        | ValueNone -> fail $"Tria2D.offsetPtVariable: the points are collinear, so the offset lines at distances {distPrev} and {distNext} do not intersect: prev {prev}, ptToOffset {ptToOffset}, next {next}"

