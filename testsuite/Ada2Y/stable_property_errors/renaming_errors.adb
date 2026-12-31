--  A primitive renaming of a subprogram that is not primitive, or has other
--  stable property functions, RM 7.3.4 (17/5)

procedure Renaming_Errors is
   package P is
      type Journal is record
         Issue : Natural := 0;
      end record
        with Stable_Properties => (Issue_Of);
      function Issue_Of (J : Journal) return Natural is (J.Issue);

      procedure Bind (J : in out Journal);
      procedure Next (J : in out Journal)
        with Stable_Properties => (not Issue_Of);
      procedure Bind_Again (J : in out Journal) renames Bind;   --  OK
      procedure Following (J : in out Journal) renames Next;    --  Error

      package Machines is
         procedure Fold (J : in out Journal);
      end Machines;
      procedure Fold (J : in out Journal) renames Machines.Fold;  --  Error

      type Other is null record;
      package Others_Too is
         procedure Fold (X : in out Other);
      end Others_Too;
      procedure Fold (X : in out Other) renames Others_Too.Fold;
      --  OK: this type has no stable properties
   end P;

   package body P is
      procedure Bind (J : in out Journal) is null;
      procedure Next (J : in out Journal) is null;
      package body Machines is
         procedure Fold (J : in out Journal) is null;
      end Machines;
      package body Others_Too is
         procedure Fold (X : in out Other) is null;
      end Others_Too;
   end P;
begin
   null;
end Renaming_Errors;
