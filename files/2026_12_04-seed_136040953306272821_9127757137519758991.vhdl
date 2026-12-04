-- Seed: 136040953306272821,9127757137519758991

entity oj is
  port (zddkbo : buffer bit_vector(1 to 4); rw : buffer time);
end oj;

architecture lvoc of oj is
  
begin
  -- Single-driven assignments
  zddkbo <= ('0', '1', '1', '0');
  rw <= 01.0 ns;
end lvoc;



-- Seed after: 11551524746025338155,9127757137519758991
