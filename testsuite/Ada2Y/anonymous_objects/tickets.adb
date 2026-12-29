with Ada.Text_IO; use Ada.Text_IO;
package body Tickets is

   Last_Id : Natural := 0;
   In_Use  : Integer := 0;

   procedure Issue (T : in out Ticket; Number : Integer) is
   begin
      Last_Id := Last_Id + 1;
      In_Use := In_Use + 1;
      T.Id := Last_Id;
      T.Number := Number;
      Put_Line ("  new" & Number'Image);
   end Issue;

   procedure Adjust (Object : in out Ticket) is
   begin
      if Object.Id /= 0 then
         In_Use := In_Use + 1;
      end if;
   end Adjust;

   procedure Finalize (Object : in out Ticket) is
   begin
      if Object.Id /= 0 then
         In_Use := In_Use - 1;
         Object.Id := 0;
         Object.Number := -1;
      end if;
   end Finalize;

   package body Office is

      function New_Ticket (Number : Integer) return Ticket is
      begin
         return T : Ticket do
            Issue (T, Number);
         end return;
      end New_Ticket;

      function New_Permit (Number : Integer) return Ticket'Class is
      begin
         return P : Permit do
            Issue (Ticket (P), Number);
         end return;
      end New_Permit;

      function New_Wallet (Number : Integer) return Wallet is
      begin
         return W : Wallet do
            Issue (W.First, Number);
            W.Count := Number + 1;
         end return;
      end New_Wallet;

      function New_Envelope (Number : Integer) return Envelope is
      begin
         return E : Envelope do
            Issue (E.Inside, Number);
         end return;
      end New_Envelope;

      function New_Outer (Number : Integer) return Outer is
      begin
         return O : Outer do
            Issue (O.Inner.First, Number);
            O.Inner.Count := Number + 1;
         end return;
      end New_Outer;

      function New_Roll (Length : Positive) return Roll is
      begin
         return R : Roll (1 .. Length) do
            for I in R'Range loop
               Issue (R (I), 10 * I);
            end loop;
         end return;
      end New_Roll;

      function New_Label (Length : Natural) return Label is
      begin
         return L : Label (Length) do
            Issue (L.Owner, Length);
         end return;
      end New_Label;

      function New_Pass (Number : Integer) return Pass is
      begin
         return P : Pass do
            Issue (P.Holder, Number);
         end return;
      end New_Pass;

   end Office;

   procedure Show (Name : String; Value : Integer) is
   begin
      Put_Line ("  " & Name & Value'Image & ", in use:" & In_Use'Image);
   end Show;

   procedure Title (Name : String) is
   begin
      Put_Line (Name);
      if In_Use /= 0 then
         Put_Line ("  still in use:" & In_Use'Image);
         In_Use := 0;
      end if;
   end Title;

end Tickets;
