-- Seed: 4937685916109883122,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity ccu is
  port (enacqzgs : buffer string(5 to 2); otyt : buffer std_logic_vector(4 downto 2); psuth : out boolean_vector(4 to 0));
end ccu;

architecture tlixwcpp of ccu is
  
begin
  -- Single-driven assignments
  psuth <= (others => TRUE);
  
  -- Multi-driven assignments
  otyt <= ('W', '-', '-');
end tlixwcpp;

library ieee;
use ieee.std_logic_1164.all;

entity ypelwfcpuw is
  port (b : in std_logic; edzh : inout time_vector(4 to 2); cxxll : linkage std_logic_vector(2 to 1); p : buffer integer);
end ypelwfcpuw;

library ieee;
use ieee.std_logic_1164.all;

architecture aegyuin of ypelwfcpuw is
  signal oes : boolean_vector(4 to 0);
  signal owjs : std_logic_vector(4 downto 2);
  signal hrjzmpxto : string(5 to 2);
  signal bpvjez : boolean_vector(4 to 0);
  signal k : string(5 to 2);
  signal zcuh : boolean_vector(4 to 0);
  signal assyger : std_logic_vector(4 downto 2);
  signal qi : string(5 to 2);
begin
  kkgkj : entity work.ccu
    port map (enacqzgs => qi, otyt => assyger, psuth => zcuh);
  jbqbryzqp : entity work.ccu
    port map (enacqzgs => k, otyt => assyger, psuth => bpvjez);
  gunjroieiu : entity work.ccu
    port map (enacqzgs => hrjzmpxto, otyt => owjs, psuth => oes);
  
  -- Single-driven assignments
  p <= p;
  edzh <= (others => 0 ns);
  
  -- Multi-driven assignments
  assyger <= "L0L";
  assyger <= assyger;
end aegyuin;



-- Seed after: 14971427303668197603,14388069477362555709
