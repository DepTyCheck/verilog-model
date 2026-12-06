-- Seed: 1990272358218865859,15332573895350793837

entity add is
  port (n : buffer character; iz : out boolean_vector(2 to 1));
end add;

architecture pf of add is
  
begin
  -- Single-driven assignments
  iz <= (others => TRUE);
  n <= 'q';
end pf;



-- Seed after: 13659537331880136993,15332573895350793837
