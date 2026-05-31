module Fld = Paint.Fld
module P = Paint
let ltr_E_ps (x, y) = [
  (x+1, y-8);
  (x+1, y-7);
  (x+1, y-6);
  (x+1, y-5);
  (x+1, y-4);
  (x+1, y-3);
  (x+1, y-2);
  (x+1, y-1);
  (x+1, y-0);

  (x+2, y-8);
  (x+2, y-0);
  (x+2, y-4);

  (x+3, y-8);
  (x+3, y-0);
  (x+3, y-4);

  (x+4, y-8);
  (x+4, y-0);
  (x+4, y-4);

  (x+5, y-8);
  (x+5, y-0);

  (x+6, y-8);
  (x+6, y-0);

  (x+7, y-8);
  (x+7, y-0);
]
let ltr_D_ps (x, y) = [
  (x+1, y-8);
  (x+1, y-7);
  (x+1, y-6);
  (x+1, y-5);
  (x+1, y-4);
  (x+1, y-3);
  (x+1, y-2);
  (x+1, y-1);
  (x+1, y-0);

  (x+2, y-8);
  (x+2, y-0);

  (x+3, y-8);
  (x+3, y-0);

  (x+4, y-8);
  (x+4, y-0);

  (x+5, y-8);
  (x+5, y-0);

  (x+6, y-7);
  (x+7, y-6);
  (x+7, y-5);
  (x+7, y-4);
  (x+7, y-3);
  (x+7, y-2);
  (x+6, y-1);
]
let ltr_C_ps (x, y) = [
  (x+3, y-8);
  (x+2, y-7);
  (x+1, y-6);
  (x+1, y-5);
  (x+1, y-4);
  (x+1, y-3);
  (x+1, y-2);
  (x+2, y-1);
  (x+3, y-0);

  (x+4, y-8);
  (x+4, y-0);

  (x+5, y-8);
  (x+5, y-0);

  (x+6, y-8);
  (x+6, y-0);

  (x+7, y-7);
  (x+7, y-1);
]
let ltr_B_ps (x, y) = [
  (x+1, y-8);
  (x+1, y-7);
  (x+1, y-6);
  (x+1, y-5);
  (x+1, y-4);
  (x+1, y-3);
  (x+1, y-2);
  (x+1, y-1);
  (x+1, y-0);

  (x+2, y-8);
  (x+2, y-0);
  (x+2, y-4);

  (x+3, y-8);
  (x+3, y-0);
  (x+3, y-4);

  (x+4, y-8);
  (x+4, y-0);
  (x+4, y-4);

  (x+5, y-8);
  (x+5, y-0);
  (x+5, y-4);

  (x+6, y-7);
  (x+7, y-6);
  (x+6, y-5);
  (x+6, y-3);
  (x+7, y-2);
  (x+6, y-1);
]
let ltr_A_ps (x, y) = [
  (x+3, y-7);
  (x+2, y-6);
  (x+1, y-5);
  (x+1, y-4);
  (x+1, y-3);
  (x+1, y-2);
  (x+1, y-1);
  (x+1, y-0);

  (x+4, y-8);
  (x+5, y-7);
  (x+6, y-6);
  (x+7, y-5);
  (x+7, y-4);
  (x+7, y-3);
  (x+7, y-2);
  (x+7, y-1);
  (x+7, y-0);

  (x+2, y-3);
  (x+3, y-3);
  (x+4, y-3);
  (x+5, y-3);
  (x+6, y-3);
]
let () =
  let mg = P.new_img () in
  let mg = P.add_clr 1 (1, 1, 1) mg in
  let mg = P.add_clr 0 (0, 1, 1) mg in

  let add_ltr ltr d mg (x, y) =
    match ltr with
    | 'E' ->
        let ps = ltr_E_ps (x, y) in
        let mg = Fld.fld_init (fun mg p -> P.add_pnt p d mg) mg ps in
        (mg)
    | 'D' ->
        let ps = ltr_D_ps (x, y) in
        let mg = Fld.fld_init (fun mg p -> P.add_pnt p d mg) mg ps in
        (mg)
    | 'C' ->
        let ps = ltr_C_ps (x, y) in
        let mg = Fld.fld_init (fun mg p -> P.add_pnt p d mg) mg ps in
        (mg)
    | 'B' ->
        let ps = ltr_B_ps (x, y) in
        let mg = Fld.fld_init (fun mg p -> P.add_pnt p d mg) mg ps in
        (mg)
    | 'A' ->
        let ps = ltr_A_ps (x, y) in
        let mg = Fld.fld_init (fun mg p -> P.add_pnt p d mg) mg ps in
        (mg)
    | _ ->
        (mg)
  in
  let mg = add_ltr 'A' 0 mg (10, 15) in
  let mg = add_ltr 'B' 0 mg (20, 15) in
  let mg = add_ltr 'C' 0 mg (30, 15) in
  let mg = add_ltr 'D' 0 mg (40, 15) in
  let mg = add_ltr 'E' 0 mg (50, 15) in

  (*
  let mg = P.add_pnt (10, 15) 1 mg in
  *)

  P.print_img (0, 0, 90, 45) mg
