-- Seed: 8862993108391179614,4483133019030050441

entity lrd is
  port (edc : inout character; wzusup : buffer severity_level; uikpwtlk : buffer time);
end lrd;

architecture v of lrd is
  
begin
  -- Single-driven assignments
  wzusup <= ERROR;
  edc <= 'i';
  uikpwtlk <= 1_1_2 us;
end v;



-- Seed after: 3002543304312241209,4483133019030050441
