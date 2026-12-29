package Shapes is
   type Shape is tagged private;
   type Square is new Shape with private;
   type Key is private;
   function Area (S : Shape) return Integer;
   function Area (S : Square) return Integer;
   function Make (Side : Integer) return Square;
   function "<" (L, R : Key) return Boolean;
   function Key_Of (S : Square) return Key;
   function Show (K : Key; Offset : Integer := 1) return String
     with Pre => Is_Good (K);
   function Is_Good (K : Key) return Boolean;
   Default : constant Key;
   function Next (K : Key := Default) return Key;
private
   type Shape is tagged record Count : Integer := 1; end record;
   type Square is new Shape with record Side : Integer := 2; end record;
   type Key is range 0 .. 1000;
   Default : constant Key := 5;
   function Is_Good (K : Key) return Boolean is (K > 0);
   function Next (K : Key := Default) return Key is (K + 1);
end Shapes;
