-- Seed: 10331749049724249397,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity nth is
  port (eey : in real; gwy : buffer time_vector(4 downto 4); mcifmqehul : buffer std_logic_vector(0 downto 0));
end nth;

architecture bvbvfmlyxt of nth is
  
begin
  -- Single-driven assignments
  gwy <= gwy;
  
  -- Multi-driven assignments
  mcifmqehul <= (others => 'L');
end bvbvfmlyxt;

library ieee;
use ieee.std_logic_1164.all;

entity qglotu is
  port (fdoluykjh : linkage std_logic; cwyve : linkage real; czk : inout time);
end qglotu;

library ieee;
use ieee.std_logic_1164.all;

architecture mhipr of qglotu is
  signal dl : time_vector(4 downto 4);
  signal z : std_logic_vector(0 downto 0);
  signal yirs : time_vector(4 downto 4);
  signal mbyhcilfao : real;
begin
  qly : entity work.nth
    port map (eey => mbyhcilfao, gwy => yirs, mcifmqehul => z);
  nqcrtu : entity work.nth
    port map (eey => mbyhcilfao, gwy => dl, mcifmqehul => z);
  
  -- Single-driven assignments
  czk <= czk;
  mbyhcilfao <= 003.3;
  
  -- Multi-driven assignments
  z <= "Z";
  z <= z;
  z <= (others => 'X');
  z <= z;
end mhipr;

entity li is
  port (nq : in real);
end li;

library ieee;
use ieee.std_logic_1164.all;

architecture gkvgisuel of li is
  signal enas : time_vector(4 downto 4);
  signal b : std_logic_vector(0 downto 0);
  signal wocqc : time_vector(4 downto 4);
begin
  yashulbixc : entity work.nth
    port map (eey => nq, gwy => wocqc, mcifmqehul => b);
  dzhlioytzu : entity work.nth
    port map (eey => nq, gwy => enas, mcifmqehul => b);
end gkvgisuel;

entity qukwdzw is
  port (hmutd : in time);
end qukwdzw;

library ieee;
use ieee.std_logic_1164.all;

architecture nuwbzjocu of qukwdzw is
  signal lipnuu : time;
  signal gtfpw : real;
  signal lebza : std_logic;
  signal uvwiybfyh : time;
  signal qiubt : std_logic;
  signal kelmbwhszj : std_logic_vector(0 downto 0);
  signal pkl : time_vector(4 downto 4);
  signal twiewkqfvl : real;
begin
  jzmsnpqyf : entity work.nth
    port map (eey => twiewkqfvl, gwy => pkl, mcifmqehul => kelmbwhszj);
  bo : entity work.qglotu
    port map (fdoluykjh => qiubt, cwyve => twiewkqfvl, czk => uvwiybfyh);
  dsard : entity work.qglotu
    port map (fdoluykjh => lebza, cwyve => gtfpw, czk => lipnuu);
end nuwbzjocu;



-- Seed after: 10560930876071164963,12666732293717370003
