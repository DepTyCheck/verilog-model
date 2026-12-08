-- Seed: 18277770170957666847,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity uqhwlasxik is
  port (utilvtyz : inout time; otzngsgz : buffer time; hwrxcsbhld : out std_logic_vector(2 to 4); yiz : buffer integer_vector(2 downto 4));
end uqhwlasxik;

architecture coye of uqhwlasxik is
  
begin
  -- Single-driven assignments
  utilvtyz <= 1 hr;
  
  -- Multi-driven assignments
  hwrxcsbhld <= "H01";
end coye;

entity smko is
  port (zfwgi : buffer integer; oocqthi : buffer string(4 downto 5));
end smko;

architecture khcpxix of smko is
  
begin
  -- Single-driven assignments
  zfwgi <= zfwgi;
  oocqthi <= oocqthi;
end khcpxix;

entity ffpmxwtng is
  port (eoskq : linkage real; imw : inout integer);
end ffpmxwtng;

library ieee;
use ieee.std_logic_1164.all;

architecture zuyunroii of ffpmxwtng is
  signal gsznpzf : integer_vector(2 downto 4);
  signal tipqagsar : std_logic_vector(2 to 4);
  signal v : time;
  signal ixnjvaos : time;
  signal bmmkb : integer_vector(2 downto 4);
  signal ppocircpqy : std_logic_vector(2 to 4);
  signal nngrjo : time;
  signal dwlaibcg : time;
begin
  dzmqtuca : entity work.uqhwlasxik
    port map (utilvtyz => dwlaibcg, otzngsgz => nngrjo, hwrxcsbhld => ppocircpqy, yiz => bmmkb);
  pfxdfsyfx : entity work.uqhwlasxik
    port map (utilvtyz => ixnjvaos, otzngsgz => v, hwrxcsbhld => tipqagsar, yiz => gsznpzf);
  
  -- Single-driven assignments
  imw <= 123;
  
  -- Multi-driven assignments
  ppocircpqy <= ('X', 'W', 'Z');
  ppocircpqy <= ('1', '0', 'Z');
end zuyunroii;



-- Seed after: 17281910673950779601,5375405236294463907
