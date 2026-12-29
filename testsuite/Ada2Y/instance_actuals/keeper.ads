generic
   type T is private;
   Inp : in T;
package Keeper is
   Copy : T := Inp;
end Keeper;
