-- Seed: 8594328973149162986,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity gnf is
  port (li : buffer std_logic; amlpvm : in std_logic);
end gnf;

architecture tflk of gnf is
  
begin
  -- Multi-driven assignments
  li <= amlpvm;
  li <= li;
  li <= amlpvm;
  li <= '1';
end tflk;

library ieee;
use ieee.std_logic_1164.all;

entity knnkntmehy is
  port (irqjhwt : in std_logic_vector(0 downto 3));
end knnkntmehy;

library ieee;
use ieee.std_logic_1164.all;

architecture aju of knnkntmehy is
  signal w : std_logic;
  signal wp : std_logic;
begin
  kuifcm : entity work.gnf
    port map (li => wp, amlpvm => w);
  aftl : entity work.gnf
    port map (li => wp, amlpvm => w);
  
  -- Multi-driven assignments
  wp <= w;
end aju;

library ieee;
use ieee.std_logic_1164.all;

entity rilulq is
  port (qedd : out integer; xut : out time; cm : in std_logic; yqthjcy : inout integer_vector(4 to 1));
end rilulq;

architecture tx of rilulq is
  
begin
  -- Single-driven assignments
  xut <= 320 ps;
  qedd <= 16#381B#;
  yqthjcy <= (others => 0);
end tx;



-- Seed after: 12802711184944199827,9127757137519758991
