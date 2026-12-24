module CalendarIndex exposing (carrierLead, correctorStroke, dateAngle, dateFlank, dateReach, dateRoot, dateTip, dayAngle, dayFlank, dayReach, dayRoot, dayTip, driver, phase, pushDay, starOffset, toothLead)

import CalendarSurvey
import Geometry exposing (Point, polar, tau)
import Layout



-- Centre distance in mm. The indexing planes and working radii are
-- fitted to the photographs, not dimensioned in the parts catalogue.


driver : Point
driver =
    let
        ( x, y ) =
            Layout.dateWheel
    in
    ( 1.37 * x, 1.37 * y )


bearing =
    atan2 (Tuple.second driver) (Tuple.first driver)


dateReach =
    2.985


dayReach =
    3.084


dateRoot =
    9.27


dateFlank =
    0.32



-- Virtual flank intersection below the rounded gullet.


dayRoot =
    2.2


dayFlank =
    0.48


dateTip =
    8.64


correctorPivot =
    ( 153 * 13.7 / 385, -103 * 13.7 / 385 )


correctorStroke =
    degrees 16


pushPeak =
    starOffset - Layout.stemDirection - 7 * tau / 14



-- The crest just grazes the inner corner of the returning fold.


dayTip =
    let
        ( x, y ) =
            correctorPivot

        projection =
            x * cos pushPeak + y * sin pushPeak
    in
    projection - sqrt (projection * projection + norm2 CalendarSurvey.pushCorner - norm2 correctorPivot)


pushDay stroke =
    let
        ( x, y ) =
            correctorPivot

        angle =
            correctorStroke * stroke

        move ( u, v ) =
            ( x + u * cos angle - v * sin angle, y + u * sin angle + v * cos angle )

        corner =
            move CalendarSurvey.pushCorner

        r =
            sqrt (norm2 corner)

        pitch =
            tau / 14

        onStar =
            crossing r (polar dayTip pushPeak) (polar dayRoot (pushPeak + dayFlank * pitch))

        onLip =
            crossing dayTip corner (move CalendarSurvey.pushShoulder)

        travel =
            if r > dayTip then
                0

            else
                max (az onStar - az corner) (pushPeak - az onLip) / pitch
    in
    max travel (snap 0.65 0.99 stroke)


starOffset =
    0.36 * tau / 14


toothLead =
    0.24



-- The driver turns 15 degrees per hour. Both angles are at midnight.


dateAngle =
    bearing + degrees 25


dayAngle =
    bearing + pi - degrees 5


at angle ( x, y ) =
    let
        ( cx, cy ) =
            driver
    in
    ( cx + x * cos angle - y * sin angle, cy + x * sin angle + y * cos angle )


norm2 ( x, y ) =
    x * x + y * y


az ( x, y ) =
    atan2 y x



-- Intersect a straight working flank with the circle swept by the
-- opposite corner. Choose the root on the segment, nearest its tip.


crossing radius ( x, y ) ( u, v ) =
    let
        dx =
            u - x

        dy =
            v - y

        a =
            dx * dx + dy * dy

        b =
            x * dx + y * dy

        root =
            sqrt (max 0 (b * b - a * (x * x + y * y - radius * radius)))

        t =
            clamp 0
                1
                ((-b
                    + (if b < 0 then
                        -root

                       else
                        root
                      )
                 )
                    / a
                )
    in
    ( x + t * dx, y + t * dy )


snap start stop t =
    let
        q =
            clamp 0 1 ((t - start) / (stop - start))
    in
    q * q * (3 - 2 * q)


datePitch =
    tau / 31


tooth =
    Layout.stemDirection + (toFloat (round ((bearing - Layout.stemDirection) / datePitch - toothLead)) + toothLead) * datePitch



-- First contact of the date nib and the stationary ring, in the wheel frame.


stopAngle =
    let
        relative ( x, y ) =
            ( x - Tuple.first driver, y - Tuple.second driver )
    in
    az (crossing dateReach (relative (polar dateTip tooth)) (relative (polar dateRoot (tooth - dateFlank * datePitch)))) - dateAngle



-- Lost motion is estimated. The 48T rim keeps its train ratio while
-- the pin and lower finger wait for the upper heel to take up the gap.


carrierLead clock =
    let
        seconds =
            clock - 86400 * toFloat (floor ((clock + 43200) / 86400))

        toStop =
            stopAngle - tau * seconds / 86400
    in
    clamp 0 (degrees 10 * snap -14400 -8400 seconds) toStop



-- Fractions of one date pitch and two weekday pitches. The onset and
-- release of jumper assistance are estimates, not spring-force results.


phase : Float -> { date : Float, day : Float }
phase clock =
    let
        t =
            clock - 86400 * toFloat (floor ((clock + 43200) / 86400))
    in
    if t < -5400 || t >= 7200 then
        { date = 0, day = 0 }

    else
        let
            rotation =
                tau * t / 86400

            nib =
                at (dateAngle + rotation + carrierLead clock) ( dateReach, 0 )

            contact =
                crossing (sqrt (norm2 nib)) (polar dateTip tooth) (polar dateRoot (tooth - dateFlank * datePitch))

            push =
                (az nib - az contact) / datePitch

            pitch =
                tau / 14

            peak =
                toFloat (ceiling ((bearing - starOffset) / pitch)) * pitch + starOffset

            angle =
                dayAngle + rotation

            tip =
                at angle ( dayReach, 0 )

            r =
                sqrt (norm2 tip)

            flank =
                crossing r (polar dayTip peak) (polar dayRoot (peak + dayFlank * pitch))

            onStar =
                (az flank - az tip) / pitch

            onFinger =
                if r > dayTip then
                    0

                else
                    (peak - az (crossing dayTip tip (at angle dayShoulder))) / pitch

            stroke =
                max onStar onFinger
        in
        { date =
            if t < 0 then
                clamp 0 1 (max push (snap -1200 0 t))

            else
                0
        , day =
            if t < 0 then
                clamp 0 1 (max stroke (snap -360 0 t))

            else
                clamp 0 1 (max (stroke - 1) (snap 5400 7200 t))
        }



-- Vector from the day finger's centre to the corner beside its tip.


dayShoulder =
    CalendarSurvey.dayShoulder dayReach
