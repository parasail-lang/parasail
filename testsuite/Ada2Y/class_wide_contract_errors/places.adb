--  Where Pre'Class, Post'Class, Pre and Post can be given, RM 6.1.1 (9),
--  13.1.1 (16 .. 18)
procedure Places is
   package Types is
      type T is tagged null record;
      function Is_OK (Obj : T) return Boolean is (True);

      procedure Good (Obj : in out T) with Pre'Class => Is_OK (Obj);
      function Make return T is (null record) with Post'Class => Is_OK (Make'Result);
      procedure Through (Obj : access T) is null with Pre'Class => Is_OK (Obj.all);

      procedure Class_Wide (Obj : T'Class) is null
        with Pre'Class => Is_OK (Obj);  --  Error
      procedure Untagged (N : Integer) is null
        with Post'Class => N > 0;  --  Error
      procedure Nothing (Obj : T) is null
        with Pre => Is_OK (Obj);  --  Error
      procedure Unknown (Obj : T) is null with Post => Is_OK (Obj);  --  Error

      package Nested is
         procedure Not_Primitive (Obj : T) is null
           with Pre'Class => Is_OK (Obj);  --  Error
      end Nested;

      protected type Shared is
         procedure Set (N : Integer) with Pre'Class => N > 0;  --  Error
         entry Wait (N : Integer) with Post'Class => N > 0;  --  Error
      end Shared;

      type A is abstract tagged null record;
      function Size (Obj : A) return Integer is abstract
        with Pre'Class => True;
      function Count (Obj : A) return Integer is abstract
        with Post => Count'Result > 0;  --  Error
   end Types;

   package body Types is
      procedure Good (Obj : in out T) with Pre'Class => True is  --  Error
      begin
         null;
      end Good;

      protected body Shared is
         procedure Set (N : Integer) is null;
         entry Wait (N : Integer) when True is
         begin
            null;
         end Wait;
      end Shared;
   end Types;
begin
   null;
end Places;
