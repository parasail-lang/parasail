package Steps is
   generic
      Finish : access procedure;
   procedure Finally;

   procedure Each (Process : not null access procedure (X : Integer));

   procedure Add (X : Integer);
   Sum : Integer := 0;
end Steps;
