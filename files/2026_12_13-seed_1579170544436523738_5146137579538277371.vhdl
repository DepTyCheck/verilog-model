-- Seed: 1579170544436523738,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity zlugrghde is
  port (botxtvu : buffer std_logic_vector(2 downto 3); cymocwfdqt : out boolean; nrqwxahod : out integer);
end zlugrghde;

architecture dtdslzhvoi of zlugrghde is
  
begin
  
end dtdslzhvoi;

entity bbg is
  port (ubyai : out time; h : out real; r : linkage severity_level; vuoe : inout severity_level);
end bbg;

library ieee;
use ieee.std_logic_1164.all;

architecture rhhuqpx of bbg is
  signal fg : integer;
  signal kgwxxn : boolean;
  signal pv : std_logic_vector(2 downto 3);
  signal lznudihu : integer;
  signal rvmxx : boolean;
  signal gz : std_logic_vector(2 downto 3);
  signal gswy : integer;
  signal oflvmf : boolean;
  signal otngmfywgb : std_logic_vector(2 downto 3);
begin
  yaptehydd : entity work.zlugrghde
    port map (botxtvu => otngmfywgb, cymocwfdqt => oflvmf, nrqwxahod => gswy);
  rqobvp : entity work.zlugrghde
    port map (botxtvu => gz, cymocwfdqt => rvmxx, nrqwxahod => lznudihu);
  fktdq : entity work.zlugrghde
    port map (botxtvu => pv, cymocwfdqt => kgwxxn, nrqwxahod => fg);
  
  -- Single-driven assignments
  vuoe <= vuoe;
  h <= h;
  
  -- Multi-driven assignments
  gz <= otngmfywgb;
  otngmfywgb <= (others => '0');
  otngmfywgb <= (others => '0');
end rhhuqpx;



-- Seed after: 788444351003425285,5146137579538277371
