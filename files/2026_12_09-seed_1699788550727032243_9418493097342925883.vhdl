-- Seed: 1699788550727032243,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity ygfticns is
  port (toyxbt : in std_logic_vector(3 downto 0); sae : out real; qdgfdw : out integer; zsoocgfph : inout integer);
end ygfticns;

architecture vjaqqdi of ygfticns is
  
begin
  -- Single-driven assignments
  sae <= 8#4_0_0_3.7#;
  zsoocgfph <= qdgfdw;
end vjaqqdi;

library ieee;
use ieee.std_logic_1164.all;

entity iaeyqmtzrp is
  port (rby : inout std_logic_vector(1 downto 1); cyrpkl : linkage std_logic_vector(3 downto 4));
end iaeyqmtzrp;

library ieee;
use ieee.std_logic_1164.all;

architecture eeifeo of iaeyqmtzrp is
  signal zcdnxpirk : integer;
  signal ryyxlvzmp : integer;
  signal b : real;
  signal ugnm : integer;
  signal r : integer;
  signal wrgrlvy : real;
  signal edydnlp : integer;
  signal qt : integer;
  signal ssvrbo : real;
  signal visdgivko : std_logic_vector(3 downto 0);
begin
  fifzavray : entity work.ygfticns
    port map (toyxbt => visdgivko, sae => ssvrbo, qdgfdw => qt, zsoocgfph => edydnlp);
  hwjrys : entity work.ygfticns
    port map (toyxbt => visdgivko, sae => wrgrlvy, qdgfdw => r, zsoocgfph => ugnm);
  tfnijqfnl : entity work.ygfticns
    port map (toyxbt => visdgivko, sae => b, qdgfdw => ryyxlvzmp, zsoocgfph => zcdnxpirk);
  
  -- Multi-driven assignments
  rby <= (others => 'H');
  rby <= "X";
  visdgivko <= ('H', 'L', 'H', '0');
  rby <= (others => '1');
end eeifeo;



-- Seed after: 14045146797400032976,9418493097342925883
