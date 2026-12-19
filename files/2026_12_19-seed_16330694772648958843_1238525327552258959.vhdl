-- Seed: 16330694772648958843,1238525327552258959

entity stnsxp is
  port (iwlib : out real; zmo : inout bit_vector(2 to 4); xx : linkage real_vector(2 downto 2));
end stnsxp;

architecture a of stnsxp is
  
begin
  
end a;

library ieee;
use ieee.std_logic_1164.all;

entity cdaed is
  port (daa : inout std_logic; qshcu : in integer_vector(2 downto 0); fyzlyrivd : buffer real_vector(2 to 2));
end cdaed;

architecture jvsrt of cdaed is
  signal vrv : bit_vector(2 to 4);
  signal xkq : real;
begin
  fyz : entity work.stnsxp
    port map (iwlib => xkq, zmo => vrv, xx => fyzlyrivd);
end jvsrt;

library ieee;
use ieee.std_logic_1164.all;

entity qlg is
  port (lxlekqaoq : inout std_logic_vector(4 downto 4); flb : buffer time; qqqma : buffer real_vector(4 to 2); abzyafu : out real);
end qlg;

library ieee;
use ieee.std_logic_1164.all;

architecture qfb of qlg is
  signal yky : real_vector(2 downto 2);
  signal q : bit_vector(2 to 4);
  signal o : real;
  signal xfqdcqzk : real_vector(2 to 2);
  signal xmyyb : integer_vector(2 downto 0);
  signal m : std_logic;
begin
  hvhwlkq : entity work.cdaed
    port map (daa => m, qshcu => xmyyb, fyzlyrivd => xfqdcqzk);
  yukc : entity work.stnsxp
    port map (iwlib => o, zmo => q, xx => yky);
  
  -- Single-driven assignments
  xmyyb <= (30, 16#C2D5#, 4);
  flb <= 4 fs;
  qqqma <= (others => 0.0);
  abzyafu <= abzyafu;
end qfb;

entity nqcrnxzgyr is
  port (wjgxvao : inout boolean; nof : in time; tmfyhevjn : inout time);
end nqcrnxzgyr;

architecture znl of nqcrnxzgyr is
  
begin
  -- Single-driven assignments
  tmfyhevjn <= tmfyhevjn;
  wjgxvao <= wjgxvao;
end znl;



-- Seed after: 8403152121893457069,1238525327552258959
