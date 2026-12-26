--  Packages with state, nested packages, initialization, and renaming
with Ada.Text_IO; use Ada.Text_IO;
procedure State is
   package Counter is
      procedure Bump (By : Positive := 1);
      function Value return Natural;
      package Statistics is
         Calls : Natural := 0;
         function Average return Natural;
      end Statistics;
   end Counter;

   package body Counter is
      Total : Natural;
      procedure Log (S : String);

      procedure Bump (By : Positive := 1) is
      begin
         Total := Total + By;
         Statistics.Calls := Statistics.Calls + 1;
         Log ("bump" & By'Image);
      end Bump;

      function Value return Natural is (Total);

      package body Statistics is
         function Average return Natural is (Total / Calls);
      end Statistics;

      procedure Log (S : String) is
      begin
         Put_Line ("[" & S & "]");
      end Log;
   begin
      Total := 100;
      Log ("ready");
   end Counter;

   package Stats renames Counter.Statistics;
   procedure Add (N : Positive := 2) renames Counter.Bump;
   Calls : Natural renames Stats.Calls;
begin
   Counter.Bump;
   Add;
   Add (17);
   Put_Line (Counter.Value'Image & Calls'Image & Stats.Average'Image);
   Calls := 1;
   Put_Line (Counter.Statistics.Average'Image);
end State;
