-- Seed: 11917617506257697737,12666732293717370003

entity rygc is
  port (tiamdms : buffer time; hthy : out real; lgymrv : buffer bit);
end rygc;

architecture dqrkria of rygc is
  
begin
  -- Single-driven assignments
  lgymrv <= '0';
  tiamdms <= 11021 fs;
  hthy <= hthy;
end dqrkria;

entity arflvtqy is
  port (jwlkbrgly : in string(1 downto 2); lrrpfspyxv : inout bit_vector(1 downto 4));
end arflvtqy;

architecture vb of arflvtqy is
  
begin
  -- Single-driven assignments
  lrrpfspyxv <= (others => '0');
end vb;

library ieee;
use ieee.std_logic_1164.all;

entity zrqdiu is
  port (pjorigm : inout time; taqalkakko : buffer integer; rwjzho : in time; o : buffer std_logic);
end zrqdiu;

architecture j of zrqdiu is
  signal pttpaz : bit;
  signal zptlxjso : real;
  signal wqsblun : time;
  signal wmfqxjwqq : bit;
  signal ujo : real;
begin
  dpkorrlyut : entity work.rygc
    port map (tiamdms => pjorigm, hthy => ujo, lgymrv => wmfqxjwqq);
  voocoknlkc : entity work.rygc
    port map (tiamdms => wqsblun, hthy => zptlxjso, lgymrv => pttpaz);
  
  -- Single-driven assignments
  taqalkakko <= taqalkakko;
  
  -- Multi-driven assignments
  o <= 'H';
  o <= o;
  o <= o;
end j;

entity dymbnqpunh is
  port (qrfkkvcy : buffer integer);
end dymbnqpunh;

architecture jwxbpilar of dymbnqpunh is
  signal coowzpj : bit;
  signal uxxijbdibc : real;
  signal sybky : time;
  signal vccxnwg : bit_vector(1 downto 4);
  signal gqthpx : bit_vector(1 downto 4);
  signal imtvao : string(1 downto 2);
begin
  yj : entity work.arflvtqy
    port map (jwlkbrgly => imtvao, lrrpfspyxv => gqthpx);
  njt : entity work.arflvtqy
    port map (jwlkbrgly => imtvao, lrrpfspyxv => vccxnwg);
  d : entity work.rygc
    port map (tiamdms => sybky, hthy => uxxijbdibc, lgymrv => coowzpj);
  
  -- Single-driven assignments
  imtvao <= imtvao;
end jwxbpilar;



-- Seed after: 7386228739269234588,12666732293717370003
