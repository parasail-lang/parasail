--  Renamings of primitive subprograms, RM 7.3.4 (17/5), and inherited ones

with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Renamings is
   package P is
      type Journal is tagged record
         Issue, Pages : Natural := 0;
      end record
        with Stable_Properties => (Issue_Of);
      function Issue_Of (J : Journal) return Natural is (J.Issue);

      procedure Bind (J : in out Journal);
      procedure Next (J : in out Journal)
        with Stable_Properties => (not Issue_Of);

      --  Renamings that are primitive too
      procedure Bind_Again (J : in out Journal) renames Bind;
      procedure Following (J : in out Journal)
        with Stable_Properties => (not Issue_Of);

      type Weekly is new Journal with null record
        with Stable_Properties => (Issue_Of);

      --  The renamed one is inherited
      procedure Bind_Weekly (W : in out Weekly) renames Bind;
      overriding procedure Next (W : in out Weekly)
        with Stable_Properties => (not Issue_Of);
   private
      --  A renaming as body
      procedure Following (J : in out Journal) renames Next;
   end P;

   package body P is
      procedure Bind (J : in out Journal) is
      begin
         J.Pages := J.Pages + 10;
         if J.Pages > 25 then
            J.Issue := J.Issue + 1;
         end if;
      end Bind;
      procedure Next (J : in out Journal) is
      begin
         J.Issue := J.Issue + 1;
      end Next;
      procedure Next (W : in out Weekly) is
      begin
         W.Issue := W.Issue + 7;
      end Next;
   end P;

   J : P.Journal;
   W : P.Weekly;

   --  Not primitive, so the rule doesn't apply
   procedure Bind (J : in out P.Journal) renames P.Bind;
begin
   J.Next;
   J.Following;
   Put_Line ("Issue" & J.Issue'Image);
   begin
      Bind (J);
      J.Bind_Again;
      Put_Line ("Pages" & J.Pages'Image);
      J.Bind_Again;
      Put_Line ("No check has failed");
   exception
      when Assertion_Error => Put_Line ("Journal: Assertion_Error");
   end;
   W.Next;
   Put_Line ("Issue" & W.Issue'Image);
   begin
      W.Bind;
      W.Bind_Weekly;
      Put_Line ("Pages" & W.Pages'Image);
      W.Bind_Again;
      Put_Line ("No check has failed");
   exception
      when Assertion_Error => Put_Line ("Weekly: Assertion_Error");
   end;
end Renamings;
