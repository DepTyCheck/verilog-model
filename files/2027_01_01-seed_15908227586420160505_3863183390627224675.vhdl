-- Seed: 15908227586420160505,3863183390627224675

entity jujdahyi is
  port (fywdh : inout integer; zchuetmku : out real; qh : inout real_vector(3 downto 4));
end jujdahyi;

architecture dxwsjdkegl of jujdahyi is
  
begin
  -- Single-driven assignments
  qh <= (others => 0.0);
  zchuetmku <= zchuetmku;
end dxwsjdkegl;

library ieee;
use ieee.std_logic_1164.all;

entity k is
  port (e : inout std_logic; uuxx : in std_logic_vector(3 downto 0); arg : in real);
end k;

architecture fmvza of k is
  signal ksegt : real_vector(3 downto 4);
  signal tqt : real;
  signal ffkrcxrqu : integer;
  signal xpe : real_vector(3 downto 4);
  signal mnzn : real;
  signal y : integer;
  signal vlubbs : real_vector(3 downto 4);
  signal bp : real;
  signal ph : integer;
begin
  kwsi : entity work.jujdahyi
    port map (fywdh => ph, zchuetmku => bp, qh => vlubbs);
  dmnfuep : entity work.jujdahyi
    port map (fywdh => y, zchuetmku => mnzn, qh => xpe);
  ysctofsqw : entity work.jujdahyi
    port map (fywdh => ffkrcxrqu, zchuetmku => tqt, qh => ksegt);
  
  -- Multi-driven assignments
  e <= e;
  e <= '1';
  e <= e;
end fmvza;



-- Seed after: 13212206680450707763,3863183390627224675
