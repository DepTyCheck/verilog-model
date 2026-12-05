-- Seed: 4101071246714031491,2367547912866441307

library ieee;
use ieee.std_logic_1164.all;

entity kdvbmk is
  port (zbcsrd : in std_logic_vector(0 downto 1); upyrihmnz : buffer std_logic);
end kdvbmk;

architecture dmv of kdvbmk is
  
begin
  -- Multi-driven assignments
  upyrihmnz <= '-';
  upyrihmnz <= 'W';
  upyrihmnz <= '-';
  upyrihmnz <= upyrihmnz;
end dmv;

library ieee;
use ieee.std_logic_1164.all;

entity zoiaera is
  port (g : out character; vvrsa : buffer std_logic_vector(1 downto 4); cyrvpua : out real);
end zoiaera;

library ieee;
use ieee.std_logic_1164.all;

architecture lzg of zoiaera is
  signal cstb : std_logic_vector(0 downto 1);
  signal zhpe : std_logic_vector(0 downto 1);
  signal jkdt : std_logic;
  signal tl : std_logic_vector(0 downto 1);
begin
  bcp : entity work.kdvbmk
    port map (zbcsrd => tl, upyrihmnz => jkdt);
  exjrtd : entity work.kdvbmk
    port map (zbcsrd => zhpe, upyrihmnz => jkdt);
  qdld : entity work.kdvbmk
    port map (zbcsrd => cstb, upyrihmnz => jkdt);
  
  -- Single-driven assignments
  cyrvpua <= 2#1.10011#;
  
  -- Multi-driven assignments
  vvrsa <= zhpe;
  tl <= (others => '0');
  jkdt <= '0';
end lzg;



-- Seed after: 2299349195741257381,2367547912866441307
