--  Allocated objects whose Finalize belongs to one of several frames
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization; use Ada.Finalization;
procedure Collections is
   protected Log is
      procedure Add (Name, Of_Frame : Integer);
      function Bad return Integer;
      function Count return Integer;
   private
      Num_Bad, Num : Integer := 0;
   end Log;
   protected body Log is
      procedure Add (Name, Of_Frame : Integer) is
      begin
         Num := Num + 1;
         if Name /= Of_Frame then
            Num_Bad := Num_Bad + 1;
         end if;
      end Add;
      function Bad return Integer is (Num_Bad);
      function Count return Integer is (Num);
   end Log;

   procedure Work (N : Integer; Depth : Integer) is
      type T is new Controlled with record
         Name : Integer;
      end record;
      overriding procedure Finalize (X : in out T);
      procedure Finalize (X : in out T) is
      begin
         Log.Add (X.Name, N * 10 + Depth);
      end Finalize;
      type Ptr is access T;
      P, Q : Ptr;
   begin
      P := new T'(Controlled with Name => N * 10 + Depth);
      if Depth > 0 then
         Work (N, Depth - 1);
      end if;
      delay 0.002;
      Q := new T'(Controlled with Name => N * 10 + Depth);
      if Q.Name /= P.Name then
         Put_Line ("wrong names");
      end if;
   end Work;
begin
   Work (1, 2);
   Put_Line (Log.Count'Image & Log.Bad'Image);
   declare
      task type Worker (N : Integer);
      task body Worker is
      begin
         for I in 1 .. 5 loop
            Work (N, 2);
         end loop;
      end Worker;
      A : Worker (2);
      B : Worker (3);
      C : Worker (4);
   begin
      null;
   end;
   Put_Line (Log.Bad'Image);
end Collections;
