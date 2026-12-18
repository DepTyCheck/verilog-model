-- Seed: 1281672566658004590,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity kyhmbkbzi is
  port (zibcbcn : inout time_vector(2 downto 4); i : in std_logic);
end kyhmbkbzi;

architecture dt of kyhmbkbzi is
  
begin
  -- Single-driven assignments
  zibcbcn <= zibcbcn;
end dt;

library ieee;
use ieee.std_logic_1164.all;

entity leh is
  port (o : buffer time_vector(3 to 4); bylgww : buffer std_logic; ilckyjqun : out boolean; qvmiy : linkage real);
end leh;

library ieee;
use ieee.std_logic_1164.all;

architecture tmahdrq of leh is
  signal iwcpinu : time_vector(2 downto 4);
  signal kzmd : std_logic;
  signal x : time_vector(2 downto 4);
  signal wrucjhby : time_vector(2 downto 4);
begin
  cnzulmu : entity work.kyhmbkbzi
    port map (zibcbcn => wrucjhby, i => bylgww);
  rt : entity work.kyhmbkbzi
    port map (zibcbcn => x, i => kzmd);
  kpa : entity work.kyhmbkbzi
    port map (zibcbcn => iwcpinu, i => bylgww);
  
  -- Multi-driven assignments
  kzmd <= 'H';
  bylgww <= 'H';
  bylgww <= bylgww;
  kzmd <= bylgww;
end tmahdrq;



-- Seed after: 1777880299951317985,11247572906553390835
