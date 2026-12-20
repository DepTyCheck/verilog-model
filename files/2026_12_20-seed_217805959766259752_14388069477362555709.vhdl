-- Seed: 217805959766259752,14388069477362555709

entity ijofsglcr is
  port (nsbrafnyqo : buffer string(3 to 5));
end ijofsglcr;

architecture kvmumoy of ijofsglcr is
  
begin
  -- Single-driven assignments
  nsbrafnyqo <= nsbrafnyqo;
end kvmumoy;

entity xoxauxvnpm is
  port (gebcys : linkage boolean_vector(3 downto 0));
end xoxauxvnpm;

architecture pbliaf of xoxauxvnpm is
  signal kpcmpzueg : string(3 to 5);
begin
  b : entity work.ijofsglcr
    port map (nsbrafnyqo => kpcmpzueg);
end pbliaf;

library ieee;
use ieee.std_logic_1164.all;

entity jvqcc is
  port (uadgs : in boolean_vector(3 to 4); ke : linkage std_logic; iykeqolz : in time);
end jvqcc;

architecture ih of jvqcc is
  signal lurkkoi : boolean_vector(3 downto 0);
  signal rxhau : boolean_vector(3 downto 0);
  signal lw : string(3 to 5);
begin
  tkvx : entity work.ijofsglcr
    port map (nsbrafnyqo => lw);
  uskek : entity work.xoxauxvnpm
    port map (gebcys => rxhau);
  cvfa : entity work.xoxauxvnpm
    port map (gebcys => lurkkoi);
end ih;



-- Seed after: 2040681491576952323,14388069477362555709
