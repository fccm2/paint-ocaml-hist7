module Vec2d = struct
type vec2d = int * int  (* x, y *)

let add (ax, ay) (bx, by) =
  (ax + bx,
   ay + by)

let sub (ax, ay) (bx, by) =
  (ax - bx,
   ay - by)

let mul (x, y) k =
  (x * k,
   y * k)

let div (x, y) k =
  (x / k,
   y / k)

let ( +. ) = add ;;
let ( -. ) = sub ;;
let ( *. ) = mul ;;
let ( /. ) = div ;;
end

module Cub_curv = struct
  let interval = (0, 100)

  let pnt (p1, p2, p3, p4) t =
    let ti = 100 - t in
    let ti2 = ti * ti in
    let ti3 = ti * ti2 in
    let t2 = t * t in
    let t3 = t * t2 in
    Vec2d.(
      ( p1 *. (ti3 / 100_00) +.
        p2 *. ((3 * ti2 * t) / 100_00) +.
        p3 *. ((3 * ti * t2) / 100_00) +.
        p4 *. (t3 / 100_00)
      ) /. 100
    )

end
