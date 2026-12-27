-- Seed: 4911792438503799772,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity kqdkz is
  port (oeyfysmbe : buffer std_logic_vector(0 to 2); rzroueuub : inout std_logic_vector(2 downto 0); q : linkage std_logic);
end kqdkz;

architecture c of kqdkz is
  
begin
  
end c;

entity aqz is
  port (hpb : buffer integer);
end aqz;

library ieee;
use ieee.std_logic_1164.all;

architecture gy of aqz is
  signal relu : std_logic_vector(2 downto 0);
  signal vzjm : std_logic_vector(2 downto 0);
  signal tov : std_logic;
  signal puopz : std_logic_vector(2 downto 0);
  signal nsmseey : std_logic_vector(0 to 2);
begin
  jcnsszqfo : entity work.kqdkz
    port map (oeyfysmbe => nsmseey, rzroueuub => puopz, q => tov);
  yydklq : entity work.kqdkz
    port map (oeyfysmbe => nsmseey, rzroueuub => vzjm, q => tov);
  zstct : entity work.kqdkz
    port map (oeyfysmbe => nsmseey, rzroueuub => relu, q => tov);
  
  -- Single-driven assignments
  hpb <= hpb;
  
  -- Multi-driven assignments
  nsmseey <= nsmseey;
end gy;

entity zmdz is
  port (fmtcp : inout integer_vector(1 downto 1));
end zmdz;

architecture fi of zmdz is
  
begin
  
end fi;



-- Seed after: 14862085861182919747,18332943743717102771
