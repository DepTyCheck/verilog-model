-- Seed: 7316622103366317738,3863183390627224675

entity bpxbf is
  port (xhconphem : out real; dn : buffer boolean; xpsmtfe : buffer real);
end bpxbf;

architecture uc of bpxbf is
  
begin
  -- Single-driven assignments
  xhconphem <= xpsmtfe;
  dn <= FALSE;
end uc;

entity tgq is
  port (narxnqtwy : buffer real);
end tgq;

architecture eya of tgq is
  signal rqgkhmpw : real;
  signal qdilr : boolean;
  signal ufq : real;
  signal t : real;
  signal ijl : boolean;
  signal m : real;
  signal vhkhrgt : real;
  signal fiei : boolean;
  signal tbqrn : real;
  signal ocwwtjm : boolean;
  signal wegl : real;
begin
  kx : entity work.bpxbf
    port map (xhconphem => wegl, dn => ocwwtjm, xpsmtfe => narxnqtwy);
  yqexn : entity work.bpxbf
    port map (xhconphem => tbqrn, dn => fiei, xpsmtfe => vhkhrgt);
  llfwkjgvaf : entity work.bpxbf
    port map (xhconphem => m, dn => ijl, xpsmtfe => t);
  pkmyi : entity work.bpxbf
    port map (xhconphem => ufq, dn => qdilr, xpsmtfe => rqgkhmpw);
end eya;



-- Seed after: 1773850150229660452,3863183390627224675
