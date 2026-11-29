-- Seed: 17164171014971731054,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity wrn is
  port (kzyfumrn : buffer integer; qhnvjzumfq : out std_logic_vector(4 to 2); sgamw : inout std_logic);
end wrn;

architecture rixrvhsz of wrn is
  
begin
  
end rixrvhsz;

library ieee;
use ieee.std_logic_1164.all;

entity oxnsdrontn is
  port (sgto : buffer time; c : inout std_logic_vector(2 to 3); euhsnmy : in time; omim : linkage boolean);
end oxnsdrontn;

library ieee;
use ieee.std_logic_1164.all;

architecture wntyt of oxnsdrontn is
  signal sixoiux : integer;
  signal cjctlxbug : std_logic_vector(4 to 2);
  signal pn : integer;
  signal fsugymd : std_logic_vector(4 to 2);
  signal pewgy : integer;
  signal uoewseszl : std_logic;
  signal bxcfpog : std_logic_vector(4 to 2);
  signal rnwe : integer;
begin
  gzskxo : entity work.wrn
    port map (kzyfumrn => rnwe, qhnvjzumfq => bxcfpog, sgamw => uoewseszl);
  vk : entity work.wrn
    port map (kzyfumrn => pewgy, qhnvjzumfq => fsugymd, sgamw => uoewseszl);
  a : entity work.wrn
    port map (kzyfumrn => pn, qhnvjzumfq => cjctlxbug, sgamw => uoewseszl);
  xwdjqf : entity work.wrn
    port map (kzyfumrn => sixoiux, qhnvjzumfq => bxcfpog, sgamw => uoewseszl);
  
  -- Single-driven assignments
  sgto <= euhsnmy;
  
  -- Multi-driven assignments
  uoewseszl <= 'L';
  c <= "LZ";
end wntyt;



-- Seed after: 4264046101146634013,13336116871805595947
