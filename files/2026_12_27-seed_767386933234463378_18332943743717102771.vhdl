-- Seed: 767386933234463378,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity dn is
  port (xc : buffer std_logic; kzuamrfi : in real; kkjfzfmk : out std_logic_vector(2 to 3); lcq : out integer);
end dn;

architecture bhlabguer of dn is
  
begin
  -- Single-driven assignments
  lcq <= 3013;
  
  -- Multi-driven assignments
  kkjfzfmk <= ('W', '-');
  kkjfzfmk <= kkjfzfmk;
  kkjfzfmk <= ('X', '1');
end bhlabguer;

entity ioqmf is
  port (dzlwqvnlp : out real; tkisth : in string(1 downto 3); zpk : out time);
end ioqmf;

library ieee;
use ieee.std_logic_1164.all;

architecture xe of ioqmf is
  signal ifxiztw : integer;
  signal evwv : std_logic_vector(2 to 3);
  signal tbtlcvfccv : real;
  signal kl : integer;
  signal mczqmv : std_logic_vector(2 to 3);
  signal oovzkhkqe : real;
  signal bctfvuf : std_logic;
  signal mgwsstfq : integer;
  signal bskbh : real;
  signal alhc : integer;
  signal kk : std_logic_vector(2 to 3);
  signal xen : std_logic;
begin
  oochg : entity work.dn
    port map (xc => xen, kzuamrfi => dzlwqvnlp, kkjfzfmk => kk, lcq => alhc);
  icrryps : entity work.dn
    port map (xc => xen, kzuamrfi => bskbh, kkjfzfmk => kk, lcq => mgwsstfq);
  aczcza : entity work.dn
    port map (xc => bctfvuf, kzuamrfi => oovzkhkqe, kkjfzfmk => mczqmv, lcq => kl);
  ugnzgzxqs : entity work.dn
    port map (xc => xen, kzuamrfi => tbtlcvfccv, kkjfzfmk => evwv, lcq => ifxiztw);
  
  -- Single-driven assignments
  bskbh <= 8#3_3_1.2#;
  tbtlcvfccv <= 2#0.01111#;
  oovzkhkqe <= 2.4;
  zpk <= zpk;
  dzlwqvnlp <= 8#2.5415#;
  
  -- Multi-driven assignments
  kk <= kk;
end xe;

entity ijsbvjcrx is
  port (lanksz : inout bit_vector(3 downto 3));
end ijsbvjcrx;

architecture zkbovp of ijsbvjcrx is
  
begin
  -- Single-driven assignments
  lanksz <= (others => '0');
end zkbovp;



-- Seed after: 9518435619996778103,18332943743717102771
