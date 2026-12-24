module Profile exposing (Profile, reference)


type alias Profile =
    { name : String, diameter : Float, height : Float, rate : Int, jewels : Int }


reference : Profile
reference =
    Profile "Seiko 6100A" 27.0 3.55 21600 21
