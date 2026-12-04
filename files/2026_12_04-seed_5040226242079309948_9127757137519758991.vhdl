-- Seed: 5040226242079309948,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity rpsv is
  port (frjpw : in boolean; sbphuruar : inout std_logic);
end rpsv;

architecture kwzzptelx of rpsv is
  
begin
  -- Multi-driven assignments
  sbphuruar <= sbphuruar;
  sbphuruar <= '1';
  sbphuruar <= sbphuruar;
  sbphuruar <= sbphuruar;
end kwzzptelx;

library ieee;
use ieee.std_logic_1164.all;

entity vx is
  port (bi : in std_logic);
end vx;

library ieee;
use ieee.std_logic_1164.all;

architecture jtslwme of vx is
  signal yxidkbwmoh : boolean;
  signal smdfonoru : std_logic;
  signal rdpvg : std_logic;
  signal okbevxfvq : boolean;
begin
  vlpja : entity work.rpsv
    port map (frjpw => okbevxfvq, sbphuruar => rdpvg);
  olb : entity work.rpsv
    port map (frjpw => okbevxfvq, sbphuruar => smdfonoru);
  zjpjnisccs : entity work.rpsv
    port map (frjpw => yxidkbwmoh, sbphuruar => smdfonoru);
  
  -- Single-driven assignments
  okbevxfvq <= FALSE;
  yxidkbwmoh <= TRUE;
  
  -- Multi-driven assignments
  smdfonoru <= 'Z';
  rdpvg <= bi;
  rdpvg <= '1';
  smdfonoru <= bi;
end jtslwme;

library ieee;
use ieee.std_logic_1164.all;

entity xhul is
  port (hbpt : inout time; nbygfsfv : buffer character; epcuqe : inout std_logic);
end xhul;

library ieee;
use ieee.std_logic_1164.all;

architecture iydrtxfnsl of xhul is
  signal ndknjfwsg : std_logic;
  signal iz : boolean;
begin
  nchejskrym : entity work.rpsv
    port map (frjpw => iz, sbphuruar => epcuqe);
  mvwvftgxf : entity work.rpsv
    port map (frjpw => iz, sbphuruar => epcuqe);
  wbwlq : entity work.rpsv
    port map (frjpw => iz, sbphuruar => ndknjfwsg);
  
  -- Single-driven assignments
  nbygfsfv <= 'f';
  iz <= TRUE;
  hbpt <= hbpt;
  
  -- Multi-driven assignments
  ndknjfwsg <= epcuqe;
  epcuqe <= epcuqe;
  ndknjfwsg <= '-';
  epcuqe <= '1';
end iydrtxfnsl;

entity ksg is
  port (wdory : linkage time);
end ksg;

library ieee;
use ieee.std_logic_1164.all;

architecture orku of ksg is
  signal dvyxhzna : boolean;
  signal lw : std_logic;
  signal lte : boolean;
  signal vfttrjgbb : std_logic;
  signal zxwgo : character;
  signal opxcw : time;
begin
  gqdeyuemo : entity work.xhul
    port map (hbpt => opxcw, nbygfsfv => zxwgo, epcuqe => vfttrjgbb);
  d : entity work.rpsv
    port map (frjpw => lte, sbphuruar => lw);
  ctcgxgpwie : entity work.rpsv
    port map (frjpw => dvyxhzna, sbphuruar => vfttrjgbb);
  
  -- Single-driven assignments
  lte <= lte;
  dvyxhzna <= TRUE;
end orku;



-- Seed after: 136040953306272821,9127757137519758991
