type t

val v: (float * float) -> (float * float) -> t

val wgs84_project: t -> Claudius.Screen.t -> (float * float) -> (int * int)

val bng_project: t -> Claudius.Screen.t -> (float * float) -> (int * int)

