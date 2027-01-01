with Ada.Text_IO;                    --  Error
package Dep1 with Preelaborate is
end Dep1;

with Ada.Strings.Unbounded;          --  Error
package Dep2 with Pure is
end Dep2;

with Ada.Strings.Unbounded, Ada.Containers.Indefinite_Vectors;
package Dep3 with Preelaborate is
   function "+" (L, R : Integer) return Integer is (L - R);
   A : Integer := 3 + 4;             --  Error
   package P is
      pragma Pure;                   --  Error
   end P;
end Dep3;

package Dep4 is
end Dep4;

package Dep4.Child with Preelaborate is   --  Error
end Dep4.Child;

pragma Pure (Dep5);                  --  Error
package Dep5 is
end Dep5;
