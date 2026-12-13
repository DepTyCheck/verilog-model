-- Seed: 5022917221437159804,5146137579538277371

entity brhnzsxtjn is
  port (uzfongj : in bit);
end brhnzsxtjn;

architecture rygmxseb of brhnzsxtjn is
  
begin
  
end rygmxseb;

entity ochivo is
  port (wk : buffer time);
end ochivo;

architecture becem of ochivo is
  signal fi : bit;
begin
  pcyrbrt : entity work.brhnzsxtjn
    port map (uzfongj => fi);
  
  -- Single-driven assignments
  wk <= 16#F_D_D_6_1.168C# us;
  fi <= '1';
end becem;

library ieee;
use ieee.std_logic_1164.all;

entity noxofahrwo is
  port (qquemz : buffer std_logic; n : in std_logic_vector(4 downto 2));
end noxofahrwo;

architecture whbwvzyd of noxofahrwo is
  signal vjcmyp : time;
begin
  hnzdahx : entity work.ochivo
    port map (wk => vjcmyp);
  
  -- Multi-driven assignments
  qquemz <= qquemz;
end whbwvzyd;



-- Seed after: 6596210440837982154,5146137579538277371
