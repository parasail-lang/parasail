--  What an overriding or implementing subprogram looks like, RM 3.9.2 (10),
--  9.1 (9.9), 9.4 (11.9), 9.5 (17)
procedure Conformance is
   package P is
      type Root is tagged null record;
      procedure A (X : in out Root; N : Integer);
      procedure B (X : Root; N : in out Integer);

      type Child is new Root with null record;
      overriding procedure A (X : in out Child; N : Natural);   --  Wrong
      overriding procedure B (X : Child; N : Integer);          --  Wrong

      type Lock is synchronized interface;
      procedure Take (L : in out Lock; N : Integer) is abstract;
      function  Held (L : Lock) return Boolean is abstract;
      procedure Wait (L : in out Lock) is null
        with Synchronization => By_Entry;
      procedure Drop (L : Lock) is null;

      type Any is limited interface;
      procedure Give (A : in out Any) is null                   --  Wrong
        with Synchronization => By_Entry;

      protected type Good is new Lock with
         procedure Take (N : Integer);
         function  Held return Boolean;
         entry     Wait;
      end Good;

      protected type Bad is new Lock with
         procedure Take (N : in out Integer);                   --  Wrong
         function  Held return Boolean;
         procedure Wait;                                        --  Wrong
         procedure Drop;                                        --  Wrong
      end Bad;

      protected type Both is new Lock with
         procedure Take (N : Integer);
         function  Held return Boolean;
      end Both;
      procedure Take (L : in out Both; N : Integer);            --  Wrong
   end P;
begin
   null;
end Conformance;
