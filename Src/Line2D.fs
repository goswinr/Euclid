namespace Euclid

open System.Runtime.CompilerServices // for [<IsByRefLike; IsReadOnly>]
open System.Runtime.Serialization // for serialization of struct fields only but not properties via  [<DataMember>] attribute. with Newtonsoft.Json or similar
#if !FABLE_COMPILER
open System.Text.Json.Serialization
#endif

/// A struct containing 4 floats, representing an immutable finite line in 2D.
[<Struct;NoEquality;NoComparison>] // because it's made up from floats
[<IsReadOnly>]
[<DataContract>] // for using DataMember on fields, for Newtonsoft.Json
#if !FABLE_COMPILER
[<JsonConverter(typeof<Line2DJsonConverter>)>]
#endif
type Line2D =
    // [<DataMember>] //to serialize this struct field (but not properties) with Newtonsoft.Json and similar

    /// The field holding the X coordinate of the start point of the line.
    [<DataMember>] val FromX:float

    /// The field holding the Y coordinate of the start point of the line.
    [<DataMember>] val FromY:float

    /// The field holding the X coordinate of the end point of the line.
    [<DataMember>] val ToX  :float

    /// The field holding the Y coordinate of the end point of the line.
    [<DataMember>] val ToY  :float

    /// Create a Line2D from 2D start point and 2D end point.
    new (fromPt:Pt, toPt:Pt) =
        {FromX=fromPt.X; FromY=fromPt.Y; ToX=toPt.X; ToY=toPt.Y; }

    /// Create a Line2D from 2D start point's x and y and 2D end point's x and y.
    new (fromX, fromY, toX, toY) =
        {FromX=fromX; FromY=fromY;  ToX=toX; ToY=toY}

    /// The X component of the line Direction/Vector.
    member inline ln.VectorX : float =
        ln.ToX - ln.FromX

    /// The Y component of the line Direction/Vector.
    member inline ln.VectorY : float =
        ln.ToY - ln.FromY

    /// Returns the length of the line.
    member inline ln.Length : float =
        let x = ln.VectorX
        let y = ln.VectorY
        sqrt(x*x + y*y)

    /// Returns the squared length of the line.
    member inline ln.LengthSq : float =
        let x = ln.VectorX
        let y = ln.VectorY
        x*x + y*y

    /// Format 2D line into string including type name, X and Y for start and end points, and Length.
    /// Using nice floating point number formatting.
    override ln.ToString() : string =
        let fx = Format.float ln.FromX
        let fy = Format.float ln.FromY
        let tx = Format.float ln.ToX
        let ty = Format.float ln.ToY
        let l  = Format.float ln.Length
        $"Euclid.Line2D from X=%s{fx}|Y=%s{fy} to X=%s{tx}|Y=%s{ty} Length:%s{l}"

    /// Format 2D line into string from X and Y for start and end points.
    /// Using nice floating point number formatting.
    /// But without full type name as in ln.ToString()
    member ln.AsString : string =
        let fx = Format.float ln.FromX
        let fy = Format.float ln.FromY
        let tx = Format.float ln.ToX
        let ty = Format.float ln.ToY
        $"X=%s{fx}|Y=%s{fy} to X=%s{tx}|Y=%s{ty}"

    /// Format 2D line into an F# code string that can be used to recreate the line.
    member ln.AsFSharpCode : string =
        let f = Format.floatAsFSharpCode
        $"Line2D({f ln.FromX}, {f ln.FromY}, {f ln.ToX}, {f ln.ToY})"

    /// The start point of the Line2D. Same as ln.Start.
    member inline ln.From : Pt =
        Pt(ln.FromX, ln.FromY)

    /// The end point of the Line2D. Same as ln.End.
    member inline ln.To : Pt =
        Pt(ln.ToX, ln.ToY)

    /// The start point of the Line2D. Same as ln.From.
    member inline ln.Start : Pt =
        Pt(ln.FromX, ln.FromY)

    /// The end point of the Line2D. Same as ln.To.
    member inline ln.End : Pt =
        Pt(ln.ToX, ln.ToY)

    /// Returns the vector from the start to the end point of the Line2D.
    /// The returned vector has the same length as the Line2D.
    member inline ln.Vector : Vc =
        Vc(ln.VectorX, ln.VectorY)



    // /// Operator to Rotate by Rotation2D around Origin.
    // /// Multiplies (or applies) a Rotation2D to a 2D line.
    // static member inline ( *** ) (ln:Line2D, r:Rotation2D) =  ln.Rotate(r)

#if !FABLE_COMPILER

/// Serializes a Line2D as its start and end coordinates with System.Text.Json.
and internal Line2DJsonConverter() =
    inherit JsonConverter<Line2D>()

    override _.Write(writer, line, options) =
        writer.WriteStartObject()
        JsonConvert.writeFloat writer options "FromX" line.FromX
        JsonConvert.writeFloat writer options "FromY" line.FromY
        JsonConvert.writeFloat writer options "ToX" line.ToX
        JsonConvert.writeFloat writer options "ToY" line.ToY
        writer.WriteEndObject()

    override _.Read(reader, _, options) =
        JsonConvert.readStartObject &reader "Euclid.Line2D"
        let fromX = JsonConvert.readFloat &reader options "Euclid.Line2D" "FromX"
        let fromY = JsonConvert.readFloat &reader options "Euclid.Line2D" "FromY"
        let toX = JsonConvert.readFloat &reader options "Euclid.Line2D" "ToX"
        let toY = JsonConvert.readFloat &reader options "Euclid.Line2D" "ToY"
        JsonConvert.readEndObject &reader "Euclid.Line2D"
        Line2D(fromX, fromY, toX, toY)
#endif

