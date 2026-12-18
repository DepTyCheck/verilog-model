-- Seed: 120830213869792787,11247572906553390835

entity llezh is
  port (pxvxkiaidl : out time);
end llezh;

architecture mxiup of llezh is
  
begin
  
end mxiup;

entity f is
  port (pnzqgpfb : linkage integer; d : inout time);
end f;

architecture wkg of f is
  signal bjsc : time;
  signal kjolcr : time;
begin
  jiwcbsoji : entity work.llezh
    port map (pxvxkiaidl => kjolcr);
  gp : entity work.llezh
    port map (pxvxkiaidl => bjsc);
  hfnzluisc : entity work.llezh
    port map (pxvxkiaidl => d);
end wkg;

library ieee;
use ieee.std_logic_1164.all;

entity ujl is
  port (ktngqv : linkage std_logic; hwq : linkage time; hmdo : inout severity_level);
end ujl;

architecture skvvqngtr of ujl is
  signal jr : time;
  signal wwj : time;
  signal tyg : time;
  signal wtwqrc : integer;
begin
  s : entity work.f
    port map (pnzqgpfb => wtwqrc, d => tyg);
  glpjoxfylq : entity work.llezh
    port map (pxvxkiaidl => wwj);
  ghunpl : entity work.llezh
    port map (pxvxkiaidl => jr);
  
  -- Single-driven assignments
  hmdo <= FAILURE;
end skvvqngtr;



-- Seed after: 12381877010309706879,11247572906553390835
