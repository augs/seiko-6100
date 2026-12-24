module Profile exposing (Profile, reference)


type alias Profile =
    { name : String, diameter : Float, height : Float, rate : Int, jewels : Int }


reference : Profile
reference =
    Profile "Seiko 7009A" 27.4 4.9 21600 17
