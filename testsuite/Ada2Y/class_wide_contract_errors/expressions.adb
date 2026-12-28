--  The expression of a class-wide contract applies to all descendants, so the
--  parameters can only be operands of primitive operations, RM 6.1.1 (7).
--  The contract of a body belongs to its declaration, 13.1.1 (18).
procedure Expressions is
   package Types is
      type T is tagged null record;
      function Is_OK (Obj : T) return Boolean is (True);

      package Nested is
         function Is_Good (Obj : T) return Boolean;
         function Is_Fine (Obj : T'Class) return Boolean;
         function Make return T;
      end Nested;

      type Ptr is access all T;
      Global : Ptr;
      Flag : Boolean := True;

      procedure P1 (Obj : in out T)
        with Pre'Class => Is_OK (Obj) and Nested.Is_Fine (Obj) and Flag;
      procedure P2 (Obj : in out T)
        with Pre'Class => Nested.Is_Good (Obj);  --  Error
      procedure P3 (Obj : in out T)
        with Post'Class => Is_OK (Nested.Make);  --  Error
      procedure P4 (Obj : in out T)
        with Post'Class => Obj /= Global.all;  --  Error
      procedure P5 (Obj : in out T);
   end Types;

   package body Types is
      package body Nested is
         function Is_Good (Obj : T) return Boolean is (True);
         function Is_Fine (Obj : T'Class) return Boolean is (True);
         function Make return T is (null record);
      end Nested;

      procedure P1 (Obj : in out T) is null;
      procedure P2 (Obj : in out T) is null;
      procedure P3 (Obj : in out T) is null;
      procedure P4 (Obj : in out T) is null;
      procedure P5 (Obj : in out T) with Pre => Is_OK (Obj) is  --  Error
      begin
         null;
      end P5;
   end Types;
begin
   null;
end Expressions;
