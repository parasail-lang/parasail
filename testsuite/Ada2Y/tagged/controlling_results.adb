--  The result of a dispatching call of a function with a controlling result
--  keeps its tag.
with Ada.Tags;
with Ada.Text_IO; use Ada.Text_IO;
procedure Controlling_Results is
   package Numbers is
      type Number is tagged record
         Value : Integer := 1;
      end record;
      function Next (N : Number; By : Integer := 1) return Number;
      function "+" (Left, Right : Number) return Number is
        (Value => Left.Value + Right.Value);
      function Name (N : Number) return String is ("number");
      function Image (N : Number'Class) return String is
        (N.Name & N.Value'Image);

      type Marked is new Number with record
         Mark : Character := '*';
      end record;
      overriding function Next (N : Marked; By : Integer := 1) return Marked;
      overriding function "+" (Left, Right : Marked) return Marked is
        (Value => 100 + Left.Value + Right.Value, Mark => Right.Mark);
      overriding function Name (N : Marked) return String is
        ("marked " & N.Mark);
   end Numbers;

   package body Numbers is
      function Next (N : Number; By : Integer := 1) return Number is
        (Value => N.Value + By);

      function Next (N : Marked; By : Integer := 1) return Marked is
         Result : Marked := N;
      begin
         Result.Value := Result.Value + 10 * By;
         Result.Mark := Character'Succ (N.Mark);
         return Result;
      end Next;
   end Numbers;
   use Numbers;

   function Twice (N : Number'Class) return Number'Class is
     (Next (Next (N), By => 2));

   function Choose (N : Number'Class; Which : Boolean) return Number'Class is
     (if Which then N.Next else N);

   procedure Test (N : Number'Class) is
      Copy : Number'Class := Next (N);
   begin
      Put_Line (Image (N) & ", " & Image (Copy));
      Copy := Copy.Next (5);
      Put_Line (Image (Copy) & Integer'Image (N.Next.Value)
                & Integer'Image (Next (N, 3).Value));
      Put_Line (Image (Twice (N)) & ", " & N.Next.Next.Name);
      Put_Line (Image (Choose (N, True)) & ", " & Image (Choose (N, False)));
      Put_Line (Image (N + Copy) & ", " & Image (N + N.Next));
      Put_Line (Image (Number (N.Next)));
      if Copy in Marked'Class then
         Put_Line ("mark " & Marked (Copy).Mark);
      end if;
      Put_Line (Boolean'Image (Ada.Tags."=" (Copy'Tag, N'Tag)));
   end Test;

   N : Number;
   M : Marked;
begin
   Test (N);
   Test (M);
   Put_Line (Image (N.Next) & ", " & Image (M.Next));
   Test (M.Next);
end Controlling_Results;
