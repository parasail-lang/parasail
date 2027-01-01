with Ada.Finalization;
package Counted is
   type T is new Ada.Finalization.Limited_Controlled with record N : Integer := 0; end record;
   overriding procedure Finalize (X : in out T);
   function Make (N : Integer) return T;
   function Mk (N : Integer) return T'Class is (Make (N));
   type Int is limited interface;
   type U is new Ada.Finalization.Limited_Controlled and Int with record N : Integer := 0; end record;
   overriding procedure Finalize (X : in out U);
   function Mki (N : Integer) return Int'Class;
end Counted;
