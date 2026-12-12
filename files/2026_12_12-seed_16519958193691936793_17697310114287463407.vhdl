-- Seed: 16519958193691936793,17697310114287463407

entity j is
  port (o : out real);
end j;

architecture frceblsyyd of j is
  
begin
  -- Single-driven assignments
  o <= o;
end frceblsyyd;

library ieee;
use ieee.std_logic_1164.all;

entity zstvngyc is
  port (mjntq : inout real_vector(4 downto 0); hklgsq : out std_logic; ffemfno : out severity_level; vv : linkage integer);
end zstvngyc;

architecture tepfvkc of zstvngyc is
  signal amrfdwgbts : real;
  signal lhdphksc : real;
  signal drazi : real;
begin
  alghv : entity work.j
    port map (o => drazi);
  iqnnsf : entity work.j
    port map (o => lhdphksc);
  o : entity work.j
    port map (o => amrfdwgbts);
  
  -- Multi-driven assignments
  hklgsq <= 'X';
end tepfvkc;

library ieee;
use ieee.std_logic_1164.all;

entity tblqsfczkc is
  port (mvkxatuduq : buffer std_logic; qzqigajr : in time; bschbb : inout std_logic);
end tblqsfczkc;

library ieee;
use ieee.std_logic_1164.all;

architecture cylkjwlrb of tblqsfczkc is
  signal utrzqftsil : real;
  signal pfgiwwqz : integer;
  signal gmni : severity_level;
  signal xyhhf : std_logic;
  signal z : real_vector(4 downto 0);
begin
  amvgb : entity work.zstvngyc
    port map (mjntq => z, hklgsq => xyhhf, ffemfno => gmni, vv => pfgiwwqz);
  jezk : entity work.j
    port map (o => utrzqftsil);
end cylkjwlrb;

entity muvgbhwfw is
  port (mfosscuc : out real);
end muvgbhwfw;

library ieee;
use ieee.std_logic_1164.all;

architecture cribuhxdgf of muvgbhwfw is
  signal bv : std_logic;
  signal mrxxjsxqm : time;
  signal ngjngjusun : std_logic;
begin
  wxsyumv : entity work.j
    port map (o => mfosscuc);
  ynztabok : entity work.tblqsfczkc
    port map (mvkxatuduq => ngjngjusun, qzqigajr => mrxxjsxqm, bschbb => bv);
end cribuhxdgf;



-- Seed after: 417695019152982602,17697310114287463407
