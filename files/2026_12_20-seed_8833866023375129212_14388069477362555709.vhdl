-- Seed: 8833866023375129212,14388069477362555709

entity eszecizm is
  port (ll : inout boolean_vector(4 to 0); llx : out boolean_vector(0 downto 2));
end eszecizm;

architecture door of eszecizm is
  
begin
  -- Single-driven assignments
  llx <= ll;
  ll <= (others => TRUE);
end door;



-- Seed after: 17880210369973373382,14388069477362555709
