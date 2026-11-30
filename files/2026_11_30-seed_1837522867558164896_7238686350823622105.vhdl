-- Seed: 1837522867558164896,7238686350823622105

entity excqh is
  port (ot : inout real);
end excqh;

architecture k of excqh is
  
begin
  -- Single-driven assignments
  ot <= ot;
end k;

library ieee;
use ieee.std_logic_1164.all;

entity sgyoblg is
  port (mkasgrl : out std_logic_vector(1 downto 1));
end sgyoblg;

architecture bzzh of sgyoblg is
  signal gemzu : real;
begin
  knnybjh : entity work.excqh
    port map (ot => gemzu);
  
  -- Multi-driven assignments
  mkasgrl <= mkasgrl;
  mkasgrl <= mkasgrl;
  mkasgrl <= mkasgrl;
  mkasgrl <= "Z";
end bzzh;

entity oseguqiv is
  port (u : in real);
end oseguqiv;

library ieee;
use ieee.std_logic_1164.all;

architecture otjxvk of oseguqiv is
  signal jkldszusbm : std_logic_vector(1 downto 1);
  signal alzsdjgtzo : real;
  signal zni : real;
  signal ilunl : real;
begin
  qpjuv : entity work.excqh
    port map (ot => ilunl);
  itimc : entity work.excqh
    port map (ot => zni);
  jne : entity work.excqh
    port map (ot => alzsdjgtzo);
  hle : entity work.sgyoblg
    port map (mkasgrl => jkldszusbm);
  
  -- Multi-driven assignments
  jkldszusbm <= "X";
  jkldszusbm <= "U";
end otjxvk;



-- Seed after: 13773441232086636237,7238686350823622105
