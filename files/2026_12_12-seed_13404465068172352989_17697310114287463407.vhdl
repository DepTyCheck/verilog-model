-- Seed: 13404465068172352989,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity nfrxt is
  port (srpqat : buffer std_logic_vector(2 downto 3); g : in integer_vector(2 to 3));
end nfrxt;

architecture tlwug of nfrxt is
  
begin
  -- Multi-driven assignments
  srpqat <= (others => '0');
  srpqat <= "";
end tlwug;

library ieee;
use ieee.std_logic_1164.all;

entity simpyhwn is
  port (hdkqt : buffer integer; ixictq : out std_logic_vector(0 downto 2));
end simpyhwn;

library ieee;
use ieee.std_logic_1164.all;

architecture nrhiyb of simpyhwn is
  signal lwqek : integer_vector(2 to 3);
  signal qhhffvoabf : std_logic_vector(2 downto 3);
  signal mstuq : std_logic_vector(2 downto 3);
  signal zfdrv : integer_vector(2 to 3);
  signal tgb : std_logic_vector(2 downto 3);
begin
  bahe : entity work.nfrxt
    port map (srpqat => tgb, g => zfdrv);
  jgwrqvehxy : entity work.nfrxt
    port map (srpqat => mstuq, g => zfdrv);
  ggae : entity work.nfrxt
    port map (srpqat => qhhffvoabf, g => lwqek);
  
  -- Single-driven assignments
  lwqek <= zfdrv;
  zfdrv <= zfdrv;
  hdkqt <= 33;
  
  -- Multi-driven assignments
  ixictq <= "";
  tgb <= (others => '0');
end nrhiyb;

library ieee;
use ieee.std_logic_1164.all;

entity ckxn is
  port (dp : buffer std_logic);
end ckxn;

library ieee;
use ieee.std_logic_1164.all;

architecture i of ckxn is
  signal uvzomou : integer_vector(2 to 3);
  signal pmhqoehyt : integer_vector(2 to 3);
  signal mwqx : std_logic_vector(0 downto 2);
  signal sqxfius : integer;
  signal ejsg : integer_vector(2 to 3);
  signal valcbwajy : std_logic_vector(2 downto 3);
begin
  sgx : entity work.nfrxt
    port map (srpqat => valcbwajy, g => ejsg);
  fr : entity work.simpyhwn
    port map (hdkqt => sqxfius, ixictq => mwqx);
  vqizek : entity work.nfrxt
    port map (srpqat => valcbwajy, g => pmhqoehyt);
  zrpctrnl : entity work.nfrxt
    port map (srpqat => valcbwajy, g => uvzomou);
  
  -- Single-driven assignments
  ejsg <= (2#1_1_0_0_0#, 8#2#);
  pmhqoehyt <= ejsg;
  
  -- Multi-driven assignments
  mwqx <= valcbwajy;
  dp <= dp;
  mwqx <= mwqx;
  dp <= dp;
end i;

library ieee;
use ieee.std_logic_1164.all;

entity zlqaj is
  port (nzdbdpndy : inout std_logic_vector(1 downto 0); rd : inout real; k : linkage time);
end zlqaj;

architecture ebqcvmqpe of zlqaj is
  
begin
  -- Single-driven assignments
  rd <= rd;
end ebqcvmqpe;



-- Seed after: 2512716872953049582,17697310114287463407
