-- Seed: 1806335649601586561,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity hvrj is
  port (hgc : linkage std_logic; ku : out std_logic; erjb : out std_logic);
end hvrj;

architecture iwsvd of hvrj is
  
begin
  
end iwsvd;

entity qdai is
  port (qzf : buffer boolean_vector(4 downto 0); uzawyxs : out real; ysaicq : out real);
end qdai;

library ieee;
use ieee.std_logic_1164.all;

architecture husiikb of qdai is
  signal xjkq : std_logic;
  signal maoxfscmpo : std_logic;
  signal voabmb : std_logic;
  signal ujs : std_logic;
  signal brvxchslm : std_logic;
  signal osffsnoa : std_logic;
begin
  wkgyn : entity work.hvrj
    port map (hgc => osffsnoa, ku => brvxchslm, erjb => osffsnoa);
  w : entity work.hvrj
    port map (hgc => ujs, ku => ujs, erjb => voabmb);
  mmblsqipxa : entity work.hvrj
    port map (hgc => maoxfscmpo, ku => brvxchslm, erjb => xjkq);
  
  -- Single-driven assignments
  ysaicq <= ysaicq;
  
  -- Multi-driven assignments
  osffsnoa <= ujs;
  brvxchslm <= 'H';
  ujs <= '0';
  brvxchslm <= '-';
end husiikb;

library ieee;
use ieee.std_logic_1164.all;

entity axbjt is
  port (vohtmvd : linkage std_logic_vector(4 downto 0));
end axbjt;

architecture jzwinyhe of axbjt is
  
begin
  
end jzwinyhe;

entity dde is
  port (nqii : in time_vector(2 downto 1); u : buffer time);
end dde;

library ieee;
use ieee.std_logic_1164.all;

architecture pfmjrf of dde is
  signal vcomn : std_logic;
  signal sa : std_logic;
  signal wab : std_logic_vector(4 downto 0);
  signal wuzggm : std_logic;
  signal qxbmg : std_logic;
begin
  liyuuht : entity work.hvrj
    port map (hgc => qxbmg, ku => qxbmg, erjb => wuzggm);
  m : entity work.axbjt
    port map (vohtmvd => wab);
  d : entity work.hvrj
    port map (hgc => sa, ku => qxbmg, erjb => wuzggm);
  ogphyx : entity work.hvrj
    port map (hgc => wuzggm, ku => wuzggm, erjb => vcomn);
  
  -- Single-driven assignments
  u <= 2 sec;
  
  -- Multi-driven assignments
  qxbmg <= qxbmg;
  wuzggm <= qxbmg;
  wuzggm <= qxbmg;
  sa <= vcomn;
end pfmjrf;



-- Seed after: 16519349226316398219,5055548114047852695
