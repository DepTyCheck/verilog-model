-- Seed: 9271446814961570613,3863183390627224675

entity vmpiklz is
  port (bflj : inout bit);
end vmpiklz;

architecture yragvwkz of vmpiklz is
  
begin
  -- Single-driven assignments
  bflj <= '1';
end yragvwkz;

library ieee;
use ieee.std_logic_1164.all;

entity dvyznv is
  port (bup : buffer integer; dtkx : in std_logic);
end dvyznv;

architecture jwwlazwt of dvyznv is
  signal xfu : bit;
  signal mynugyi : bit;
  signal gfmjtie : bit;
begin
  rx : entity work.vmpiklz
    port map (bflj => gfmjtie);
  x : entity work.vmpiklz
    port map (bflj => mynugyi);
  sxysbzxv : entity work.vmpiklz
    port map (bflj => xfu);
  
  -- Single-driven assignments
  bup <= 8#2#;
end jwwlazwt;



-- Seed after: 14904957570487021832,3863183390627224675
