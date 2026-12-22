-- Seed: 17272135974820045087,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity malrjf is
  port (vmtx : buffer time; kbhgrjyoa : in std_logic_vector(1 downto 3));
end malrjf;

architecture vbvrbjvevu of malrjf is
  
begin
  -- Single-driven assignments
  vmtx <= vmtx;
end vbvrbjvevu;

entity e is
  port (wqebx : buffer severity_level; dh : in boolean);
end e;

architecture bborf of e is
  
begin
  -- Single-driven assignments
  wqebx <= NOTE;
end bborf;

entity rp is
  port (s : linkage bit);
end rp;

library ieee;
use ieee.std_logic_1164.all;

architecture wmn of rp is
  signal ckfzhx : time;
  signal cymguzjytw : std_logic_vector(1 downto 3);
  signal cvcdw : time;
  signal etbx : std_logic_vector(1 downto 3);
  signal gbujaqacmr : time;
  signal nsz : boolean;
  signal clepleav : severity_level;
begin
  uqr : entity work.e
    port map (wqebx => clepleav, dh => nsz);
  jy : entity work.malrjf
    port map (vmtx => gbujaqacmr, kbhgrjyoa => etbx);
  zaizoxtmwi : entity work.malrjf
    port map (vmtx => cvcdw, kbhgrjyoa => cymguzjytw);
  xettaq : entity work.malrjf
    port map (vmtx => ckfzhx, kbhgrjyoa => etbx);
  
  -- Multi-driven assignments
  etbx <= (others => '0');
end wmn;



-- Seed after: 18002350230030546781,413211961850910359
