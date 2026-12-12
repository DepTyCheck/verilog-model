-- Seed: 8066263052826062073,17111002878717095789

entity lb is
  port (zdsqrg : buffer integer; chlqrbybpl : out time);
end lb;

architecture dwovhphc of lb is
  
begin
  -- Single-driven assignments
  chlqrbybpl <= 2#1_0_1_0_1# ps;
  zdsqrg <= zdsqrg;
end dwovhphc;

entity sfumnwyia is
  port (brlzy : inout time);
end sfumnwyia;

architecture ryvu of sfumnwyia is
  signal hsa : time;
  signal hnbdyk : integer;
  signal ukldjzqnk : time;
  signal hpicv : integer;
begin
  jtxizft : entity work.lb
    port map (zdsqrg => hpicv, chlqrbybpl => ukldjzqnk);
  vptxs : entity work.lb
    port map (zdsqrg => hnbdyk, chlqrbybpl => hsa);
  
  -- Single-driven assignments
  brlzy <= 2_2_0.0 fs;
end ryvu;

library ieee;
use ieee.std_logic_1164.all;

entity u is
  port (ibz : linkage std_logic; g : out std_logic; ppshgh : buffer boolean);
end u;

architecture ovmlmnhlo of u is
  signal luphibjr : time;
  signal odppmaak : integer;
  signal rqlkvconza : time;
begin
  b : entity work.sfumnwyia
    port map (brlzy => rqlkvconza);
  sqdtd : entity work.lb
    port map (zdsqrg => odppmaak, chlqrbybpl => luphibjr);
  
  -- Single-driven assignments
  ppshgh <= FALSE;
  
  -- Multi-driven assignments
  g <= g;
end ovmlmnhlo;

entity alzimqf is
  port (njqullcist : in string(2 downto 5); opsjssdk : linkage real);
end alzimqf;

architecture xtxeailb of alzimqf is
  signal poz : time;
  signal cq : integer;
  signal tdp : time;
  signal r : integer;
  signal cg : time;
  signal rvv : integer;
begin
  e : entity work.lb
    port map (zdsqrg => rvv, chlqrbybpl => cg);
  kn : entity work.lb
    port map (zdsqrg => r, chlqrbybpl => tdp);
  qdkiq : entity work.lb
    port map (zdsqrg => cq, chlqrbybpl => poz);
end xtxeailb;



-- Seed after: 16835574795332179770,17111002878717095789
