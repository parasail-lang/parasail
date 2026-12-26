--  Puts tasks in an order that respects their dependencies, using the
--  containers.  Compare with examples/dgraph.psl.

with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Topological_Sort is

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);
   package Graphs is new Ada.Containers.Indefinite_Ordered_Maps
     (String, Name_Sets.Set, "=" => Name_Sets."=");
   package Name_Lists is new Ada.Containers.Indefinite_Vectors
     (Positive, String);

   Cycle : exception;

   procedure Add_Edge (G : in out Graphs.Map; From, To : String) is

      procedure Add_Node (Name : String) is
      begin
         if not G.Contains (Name) then
            G.Insert (Name, Name_Sets.Empty_Set);
         end if;
      end Add_Node;
   begin
      Add_Node (From);
      Add_Node (To);
      G (To).Include (From);
   end Add_Edge;

   function Sorted (G : Graphs.Map) return Name_Lists.Vector is
      Result : Name_Lists.Vector;
      Done, Active : Name_Sets.Set;

      procedure Visit (Name : String) is
      begin
         if Active.Contains (Name) then
            raise Cycle with Name;
         elsif not Done.Contains (Name) then
            Active.Insert (Name);
            for Needed of G (Name) loop
               Visit (Needed);
            end loop;
            Active.Delete (Name);
            Done.Insert (Name);
            Result.Append (Name);
         end if;
      end Visit;
   begin
      for C in G.Iterate loop
         Visit (Graphs.Key (C));
      end loop;
      return Result;
   end Sorted;

   Dressing : Graphs.Map;
begin
   Add_Edge (Dressing, "socks", "shoes");
   Add_Edge (Dressing, "trousers", "shoes");
   Add_Edge (Dressing, "trousers", "belt");
   Add_Edge (Dressing, "shirt", "tie");
   Add_Edge (Dressing, "shirt", "belt");
   Add_Edge (Dressing, "tie", "jacket");
   Add_Edge (Dressing, "belt", "jacket");
   for Name of Sorted (Dressing) loop
      Put (Name & " ");
   end loop;
   New_Line;

   Add_Edge (Dressing, "jacket", "shirt");
   declare
      Order : constant Name_Lists.Vector := Sorted (Dressing);
   begin
      Put_Line ("There is an order of" & Order.Length'Image);
   end;
exception
   when Cycle =>
      Put_Line ("There is no order now");
end Topological_Sort;
