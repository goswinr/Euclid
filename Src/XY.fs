module internal XY

let inline length (x:float) (y:float) : float =
    sqrt (x*x + y*y)

let inline lengthSq (x:float) (y:float) : float =
    x*x + y*y

let inline dot (x1:float) (y1:float) (x2:float) (y2:float) : float =
    x1*x2 + y1*y2

/// Returns the distance between the tips of two vectors.
let inline dist (ax:float) (ay:float) (bx:float) (by:float) : float =
    let x = bx-ax
    let y = by-ay
    sqrt(x*x+y*y)

/// Returns the angle between two 2D unit-vectors in radians, given by their components.
/// Takes vector orientation into account.
/// Range 0.0 to Pi ( = 0 to 180 degrees).
/// See UnitVc.anglePi for why this does not just use the arc cosine of the dot product.
let inline anglePiOfUnit (ax:float) (ay:float) (bx:float) (by:float) : float =
    // The "straight forward" method of acos(u.v) has large precision
    // issues when the dot product is near +/-1.  This is due to the
    // steep slope of the acos function as we approach +/- 1.  Slight
    // precision errors in the dot product calculation cause large
    // variation in the output value.
    // To avoid this we use an alternative method which finds the
    // angle bisector by (u-v)/2
    // Because u and v and unit-vectors, (u-v)/2 forms a right angle
    // with the angle bisector.  The hypotenuse is 1, therefore
    // 2*asin(|u-v|/2) gives us the angle between u and v.
    // The largest possible value of |u-v| occurs with perpendicular
    // vectors and is sqrt(2)/2 which is well away from extreme slope
    // at +/-1. (See Windows OS Bug 01706299 for details) (from WPF reference source code)
    let dot = ax*bx + ay*by
    if -0.98 < dot && dot < 0.98 then // threshold for switching 0.98 ?
        acos dot
    else
        if dot < 0. then System.Math.PI - 2.0 * asin(dist (-ax) (-ay) bx by * 0.5)
        else                              2.0 * asin(dist   ax    ay  bx by * 0.5)

/// Returns the angle between two 2D unit-vectors in radians, given by their components.
/// Ignores vector orientation.
/// Range 0.0 to Pi/2 ( = 0 to 90 degrees).
let inline angleHalfPiOfUnit (ax:float) (ay:float) (bx:float) (by:float) : float =
    let dot = ax*bx + ay*by
    let dotAbs = abs dot // constrains the result to range 0-90 degrees
    if dotAbs < 0.98 then
        acos dotAbs
    else
        if dot < 0. then 2.0 * asin(dist (-ax) (-ay) bx by * 0.5)
        else             2.0 * asin(dist   ax    ay  bx by * 0.5)