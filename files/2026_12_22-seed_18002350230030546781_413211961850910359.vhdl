-- Seed: 18002350230030546781,413211961850910359

entity umhthmdt is
  port (ynb : buffer integer; ans : in integer; bxrvcjsvme : buffer real; mojn : buffer boolean);
end umhthmdt;

architecture tk of umhthmdt is
  
begin
  -- Single-driven assignments
  ynb <= ans;
  bxrvcjsvme <= 8#37700.26#;
  mojn <= FALSE;
end tk;

entity pv is
  port (ixzgvoplz : out bit; pcmj : linkage character);
end pv;

architecture fq of pv is
  signal dqvlwr : boolean;
  signal sjpldsg : real;
  signal vds : boolean;
  signal v : real;
  signal r : integer;
  signal ojniffx : boolean;
  signal mdwokobu : real;
  signal foiqdz : integer;
  signal memamoutn : integer;
begin
  pnmr : entity work.umhthmdt
    port map (ynb => memamoutn, ans => foiqdz, bxrvcjsvme => mdwokobu, mojn => ojniffx);
  junlrtqtu : entity work.umhthmdt
    port map (ynb => foiqdz, ans => r, bxrvcjsvme => v, mojn => vds);
  qs : entity work.umhthmdt
    port map (ynb => r, ans => memamoutn, bxrvcjsvme => sjpldsg, mojn => dqvlwr);
  
  -- Single-driven assignments
  ixzgvoplz <= ixzgvoplz;
end fq;



-- Seed after: 18319352523390138116,413211961850910359
