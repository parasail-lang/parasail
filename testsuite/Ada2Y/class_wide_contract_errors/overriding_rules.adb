--  Class-wide contracts of operations that override or inherit others,
--  RM 6.1.1 (10 .. 17.1)
procedure Overriding_Rules is
   package Types is
      type Root is tagged null record;
      function Is_OK (Obj : Root) return Boolean is (True);
      procedure Without (Obj : in out Root) is null;
      procedure Trivial (Obj : in out Root) is null with Pre'Class => True;
      procedure Has_One (Obj : in out Root) is null
        with Pre'Class => Is_OK (Obj);

      type Settable is interface;
      function Is_Set (Obj : Settable) return Boolean is abstract;
      procedure Use_It (Obj : in out Settable) is abstract
        with Pre'Class => Is_Set (Obj);

      type Parent is tagged null record;
      function Is_Set (Obj : Parent) return Boolean is (True);
      procedure Use_It (Obj : in out Parent) is null
        with Pre'Class => Is_Set (Obj);

      type Good is new Parent and Settable with private;
      type Bad is new Parent and Settable with private;  --  Error

      type Derived is new Root with null record;
      procedure Without (Obj : in out Derived)
        with Pre'Class => Is_OK (Obj);  --  Error
      procedure Trivial (Obj : in out Derived) with Pre'Class => Is_OK (Obj);
      procedure Has_One (Obj : in out Derived) with Pre'Class => Is_OK (Obj);

      type Renaming_One is new Root with null record;
      procedure Other (Obj : in out Renaming_One) is null;
      procedure Has_One (Obj : in out Renaming_One) renames Other;  --  Error
      procedure Without (Obj : in out Renaming_One) renames Other;
   private
      type Good is new Parent and Settable with null record;
      function Is_Set (Obj : Good) return Boolean is (True);
      procedure Use_It (Obj : in out Good) is null;

      type Bad is new Parent and Settable with null record;
      function Is_Set (Obj : Bad) return Boolean is (True);

      type Hidden is new Root with null record;
      procedure Without (Obj : in out Hidden) is null
        with Pre'Class => Is_OK (Obj);  --  Error
   end Types;

   package body Types is
      procedure Without (Obj : in out Derived) is null;
      procedure Trivial (Obj : in out Derived) is null;
      procedure Has_One (Obj : in out Derived) is null;
   end Types;
begin
   null;
end Overriding_Rules;
