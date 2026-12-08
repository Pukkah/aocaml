let test =
  {| 
The first floor contains a hydrogen-compatible microchip and a lithium-compatible microchip.
The second floor contains a hydrogen generator.
The third floor contains a lithium generator.
The fourth floor contains nothing relevant.
|}
  |> String.trim
;;

type item =
  { element : string
  ; kind : [ `Generator | `Microchip ]
  }

let floors =
  [| [ { element = "hydrogen"; kind = `Microchip }
     ; { element = "lithium"; kind = `Microchip }
     ]
   ; [ { element = "hydrogen"; kind = `Generator } ]
   ; [ { element = "lithium"; kind = `Generator } ]
   ; []
  |]
;;

let run () = ()
