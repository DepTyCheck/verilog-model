-- Seed: 1011681171565541468,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity pdw is
  port (orwluxq : inout std_logic_vector(1 downto 2); sjzcex : buffer time);
end pdw;

architecture glz of pdw is
  
begin
  
end glz;

library ieee;
use ieee.std_logic_1164.all;

entity xsa is
  port (rinzi : in real; eogxaiob : inout std_logic_vector(0 downto 3));
end xsa;

architecture uaqzyhq of xsa is
  signal hy : time;
begin
  utbrfig : entity work.pdw
    port map (orwluxq => eogxaiob, sjzcex => hy);
end uaqzyhq;

entity tww is
  port (tqjnly : buffer integer; bxbdzp : buffer integer; uiwiy : linkage integer; pto : buffer time);
end tww;

library ieee;
use ieee.std_logic_1164.all;

architecture wl of tww is
  signal otowke : std_logic_vector(0 downto 3);
  signal rkow : real;
  signal kakplar : std_logic_vector(0 downto 3);
  signal szdnzd : real;
  signal yxaemzdat : real;
  signal icl : time;
  signal fv : std_logic_vector(0 downto 3);
begin
  yfsrepfc : entity work.pdw
    port map (orwluxq => fv, sjzcex => icl);
  ukisgeiq : entity work.xsa
    port map (rinzi => yxaemzdat, eogxaiob => fv);
  po : entity work.xsa
    port map (rinzi => szdnzd, eogxaiob => kakplar);
  vcavlxa : entity work.xsa
    port map (rinzi => rkow, eogxaiob => otowke);
  
  -- Single-driven assignments
  pto <= pto;
  yxaemzdat <= 2#1_0.0_0_1#;
  szdnzd <= yxaemzdat;
  bxbdzp <= 403;
  
  -- Multi-driven assignments
  fv <= fv;
  otowke <= (others => '0');
  fv <= "";
end wl;



-- Seed after: 179185352662672547,5055548114047852695
