open TestUtils
open P4.SmallCTypes
open P4.Typecheck

module A = Alcotest
let ast = A.testable pp_stmt (=)

let test_typecheck_and _ = 
  (* int main(){
        x = true; 
        if(x){
          x = true && false;
        };
    } *)
  let ast = [
    Declare(Bool_Type, "x");
    Assign("x",Bool(true));
    If(ID("x"),
      [Assign("x",And(Bool(true),Bool(false)))], []
      )] in
  Alcotest.(check bool) "" true (typecheck ast)

let test_typecheck2 _ = 
  (* int main(){
        x = true; 
        x = 3;
    } *)
  let ast = [
    Declare(Bool_Type, "x");
    Assign("x",Bool(true));
    Assign("x",Int(3))] in
  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_div _ = 
  (* int main(){
        x = 0; 
        y = 1 / x;
    } *)
  let ast = [
    Declare(Int_Type, "x");
    Assign ("x", Int 0);
    Declare(Int_Type, "y");
    Assign ("y", Div (Int 1, ID "x"))] in
  Alcotest.(check bool) "" true (typecheck ast)


(* int main(){x = 1 + 2;} *)
let test_add = {typed=[Declare(Int_Type, "x"); Assign("x",Add(Int(1),Int(2)))];
                       untyped=[Declare(Int_Type, "x"); Assign("x",Add(Int(1),Int(2)))];
                       should_typecheck=true;}

let test_typecheck_add  _ = 
  (*int main(){
      x = true;
      y = 1;
      y = (8 * x);
    } *)
  let ast =
    [
      Declare(Bool_Type, "x");
      Assign ("x", Bool true);
      Declare(Int_Type, "y");
      Assign ("y", Int 1);
      Assign ("y", Mult (Int 8, ID "x"))
    ]
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)
       
let test_typecheck_mult  _ = 
  (*int main(){
      x = true;
      y = 1;
      y = (8 * x);
    } *)
  let ast =
    [
      Declare(Bool_Type, "x");
      Assign ("x", Bool true);
      Declare(Int_Type, "y");
      Assign ("y", Int 1);
      Assign ("y", Mult (Int 8, ID "x"))
    ]
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)
   
let test_typecheck_sub  _ = 
  (* int main(){
      x = true;
      y = 1;
      y = (8 - x);
    } *)
  let ast =
    [
      Declare(Bool_Type, "x");
      Assign ("x", Bool true);
      Declare(Int_Type, "y");
      Assign ("y", Int 1);
      Assign ("y", Sub (Int 8, ID "x"))
    ]
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_div2 _ =   
  (*int main(){
      x = true;
      y = 1;
      y = (8 / x);
    }*)
  let ast =
    [
      Declare(Bool_Type, "x");
      Assign ("x", Bool true);
      Declare(Int_Type, "y");
      Assign ("y", Int 1);
      Assign ("y", Div (Int 8, ID "x"))
    ]
       in  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_and2 _ = 
  (*int main(){
      x = 1;
      y = true && x;
    }  *)
  let ast =
    [
      Declare(Int_Type, "x");
      Assign ("x", Int 1);
      Declare(Bool_Type, "y");
      Assign ("y", And (Bool true, ID "x"))
    ]
        in  type_error_handler (fun () -> ast |> typecheck |> ignore)

let test_typecheck_or _ = 
  (*int main(){
      x = 5;
      y = false || x;
    }  *)
  let ast =
    [
      Declare(Int_Type, "x");
      Assign ("x", Int 5);
      Declare(Bool_Type, "y");
      Assign ("y", Or (Bool false, ID "x"))
    ]
        in  type_error_handler (fun () -> ast |> typecheck |> ignore)

  
let test_typecheck_not _ = 
  (*int main(){
      x = 5;
      y = !x;
    }  *)
  let ast =
    [
      Declare(Int_Type, "x");
      Assign ("x", Int 5);
      Declare(Bool_Type, "y");
      Assign ("y", Not (ID "x"))
    ]
        in  type_error_handler (fun () -> ast |> typecheck |> ignore)
  

let test_typecheck_else _ =
  (* int main(){
      if (4 == 5){
       x = 2;
      } 
      else {
       y = 3;
      }
     } *)
  let ast = [If (Equal (Int 4, Int 5),
              [Declare(Int_Type, "x"); Assign ("x", Int 2)],
              [Declare(Int_Type, "y"); Assign ("y", Int 3)])] in
  Alcotest.(check bool) "" true (typecheck ast)


let test_typecheck_for _ = 
  (* int main() {
      x = true;
      for (a from 10 to x) {
        x = false;
      }
     }  *)
  let ast = [
    Declare(Bool_Type, "x");
    Assign ("x", Bool true);
    For ("a", Int 10, ID "x", [Assign ("x", Bool false)])
   ] in
  type_error_handler (fun () -> ast |> typecheck |> ignore)


let test_typecheck_if _ = 
  (* int main(){
      x = true;
      if (x == 1) {
          y = 1; 
      }
    } *)
  let ast = [
    Declare(Bool_Type, "x");
    Assign ("x", Bool true);
    If (Equal (ID "x", Int 1), [Declare(Int_Type, "y"); Assign ("y", Int 1)], [])
   ] in
  type_error_handler (fun () -> ast |> typecheck |> ignore)


let test_typecheck_print _ = 
  (* int main() {
      x = true;
      y = 1;
      printf(x == y);
     } *)
  let ast = [
    Declare(Bool_Type, "x");
    Assign ("x", Bool true);
    Declare(Int_Type, "y");
    Assign ("y", Int 1);
    Print (Equal (ID "x", ID "y"))
   ] in
  type_error_handler (fun () -> ast |> typecheck |> ignore)


let test_typecheck_while1 _ =   
  (* int main(){
        x = 1;
        while (x) {
          x = x + 1;
        } 
    } *)   
    let ast = 
      [
        Declare(Int_Type, "x");
        Assign ("x", Int 1);
        While (ID "x", [Assign ("x", Add (ID "x", Int 1))])
      ]
    in type_error_handler (fun () -> ast |> typecheck |> ignore)
                       

let test_typecheck_while2 _ = 
    (* 
    int main(){
          x = true;
          y = true;
          while (x && y) {
            printf(y);
          }
    }  *)
  let ast = 
    [
      Declare(Bool_Type, "x");
      Assign ("x", Bool true);
      Declare(Bool_Type, "y");
      Assign ("y", Bool true);
      While (And (ID "x", ID "y"), [Print (ID "y")])
    ]
  in   Alcotest.(check bool) "" true (typecheck ast)


 let test_typecheck_for67 _ = 
  (* int main() {
      y = 6;
      for (x from 6 to 7 ) {
          if (x == y) {
              printf(x );
            } else {
              printf(y + 1);
        }
      }
    } *)
  let ast =
    [
      Declare(Int_Type, "y");
      Assign ("y", Int 6);
      For ("x", Int 6, Int 7,
        [If (Equal (ID "x", ID "y"), 
          [Print (ID "x")],
          [Print (Add (ID "y", Int 1))])])
    ]
  in  Alcotest.(check bool) "" true (typecheck ast)

  let test_typecheck_multi _ =
    let ast =
      (Defns [
        Fun { ret_type = Int_Type; name = "add"; params = [("a", Int_Type); ("b", Int_Type)]; body = [Return (Add (ID "a", ID "b"))] };
        Main [Declare (Int_Type, "r"); Assign ("r", Call ("add", [Int 1; Int 2]))]])
    in  Alcotest.(check bool) "" true (typecheck_defn ast)