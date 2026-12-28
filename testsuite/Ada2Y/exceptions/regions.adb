--  Exceptions that pass subprograms with strings and arrays, which have
--  storage regions.  The handler and what follows it need storage, too.
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;
procedure Regions is
   Failure : exception;
   type Numbers is array (Positive range <>) of Integer;

   function Image (N : Integer) return String is
      S : constant String := N'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   --  Raise Failure at the given depth; each level has a region of its own
   function Build (Depth : Natural; Text : String) return String is
      List : Numbers (1 .. 50) := (others => Depth);
      Name : constant String := Text & Image (Depth);
   begin
      if Depth = 0 then
         raise Failure with Name;
      end if;
      List (Depth) := Build (Depth - 1, Name)'Length;
      return Name & Image (List (Depth));
   end Build;

   function Sum (List : Numbers) return Integer is
      Result : Integer := 0;
   begin
      for N of List loop
         Result := Result + N;
      end loop;
      return Result;
   end Sum;

   --  The frame of the handler goes on with its local objects
   procedure Handle (N : Positive; Total : in out Integer) is
      First : constant String := "first " & Image (N);
      Kept  : Numbers (1 .. 20) := (others => N);
   begin
      begin
         Put_Line ("wrong " & Build (5, "x"));
      exception
         when Failure => Kept (1) := 0;
      end;
      declare
         Second : constant String := First & " second " & Image (N);
         More   : Numbers (1 .. 30) := (others => 1);
      begin
         begin
            Total := Total + Build (3, Second)'Length;
         exception
            when Failure => More (2) := 0;
         end;
         if Second /= "first " & Image (N) & " second " & Image (N)
           or else First /= "first " & Image (N)
           or else Sum (Kept) /= 19 * N or else Sum (More) /= 29
         then
            Put_Line ("damaged" & N'Image);
         end if;
         Total := Total + Second'Length;
      end;
   end Handle;

   --  Exceptions from a handler, and from checks in the run-time
   function Nested (N : Positive) return Integer is
      S : constant String := Image (N);
   begin
      begin
         declare
            X : constant Integer := Integer'Value (Build (2, S) & "x");
         begin
            return X;
         end;
      exception
         when Failure =>
            declare
               T : constant String := S & S;
               X : constant Integer := Integer'Value (T & "?");
            begin
               return X;
            end;
      end;
   exception
      when Constraint_Error =>
         return Integer'Value (S) + S'Length;
   end Nested;

   procedure Leave_Loops (Count : in out Integer) is
   begin
      for I in 1 .. 10 loop
         declare
            S : constant String := Image (I);
         begin
            for J in 1 .. 10 loop
               declare
                  T : constant String := S & Image (J);
               begin
                  if J > I then
                     raise Failure with T;
                  end if;
                  Count := Count + T'Length;
               end;
            end loop;
         exception
            when Failure => Count := Count + S'Length;
         end;
      end loop;
   end Leave_Loops;

   Total, Count, Nest : Integer := 0;
   Log : Unbounded_String;
begin
   for I in 1 .. 60 loop
      Handle (I, Total);
      Nest := Nest + Nested (I);
      if I mod 20 = 0 then
         Leave_Loops (Count);
         Append (Log, Image (I) & ";");
      end if;
   end loop;
   Put_Line (Total'Image & Nest'Image & Count'Image & " " & To_String (Log));
end Regions;
