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
