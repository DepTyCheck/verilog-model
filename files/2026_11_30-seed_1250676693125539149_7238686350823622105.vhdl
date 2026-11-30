-- Seed: 1250676693125539149,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity isuuhcp is
  port (axv : out std_logic_vector(3 downto 3); upsxg : out time; nmjlpqcg : buffer time_vector(3 downto 4); nymqovlly : inout integer);
end isuuhcp;

architecture nadxeu of isuuhcp is
  
begin
  -- Single-driven assignments
  nymqovlly <= 2#01#;
  
  -- Multi-driven assignments
  axv <= axv;
  axv <= axv;
  axv <= (others => 'H');
  axv <= "1";
end nadxeu;

library ieee;
use ieee.std_logic_1164.all;

entity bbfpsw is
  port (fpestpx : in boolean; icnoiwml : out std_logic_vector(4 downto 3); bzx : in severity_level; ssixfc : buffer std_logic);
end bbfpsw;

library ieee;
use ieee.std_logic_1164.all;

architecture swnfams of bbfpsw is
  signal ommftogtvj : integer;
  signal jw : time_vector(3 downto 4);
  signal kbeeg : time;
  signal yjgrdmzm : integer;
  signal emfpeovh : time_vector(3 downto 4);
  signal gxyiniffuw : time;
  signal zvuzu : std_logic_vector(3 downto 3);
  signal tmapfp : integer;
  signal uoduhkxmc : time_vector(3 downto 4);
  signal loix : time;
  signal qrmxn : std_logic_vector(3 downto 3);
begin
  xngp : entity work.isuuhcp
    port map (axv => qrmxn, upsxg => loix, nmjlpqcg => uoduhkxmc, nymqovlly => tmapfp);
  xmpfnis : entity work.isuuhcp
    port map (axv => zvuzu, upsxg => gxyiniffuw, nmjlpqcg => emfpeovh, nymqovlly => yjgrdmzm);
  xghr : entity work.isuuhcp
    port map (axv => qrmxn, upsxg => kbeeg, nmjlpqcg => jw, nymqovlly => ommftogtvj);
  
  -- Multi-driven assignments
  ssixfc <= ssixfc;
  ssixfc <= '-';
  zvuzu <= (others => 'U');
end swnfams;



-- Seed after: 12021435709800014848,7238686350823622105
