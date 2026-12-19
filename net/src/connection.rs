use std::{
    io::{self, BufReader, ErrorKind, Read, Write},
    net::{Shutdown, TcpStream},
    sync::mpsc::{Receiver, SendError, Sender, TryRecvError, channel},
    thread,
};

use serde::{Serialize, de::DeserializeOwned};
use tracing::{debug, error};

/// The length prefix comes from the other side, so without a limit a corrupt or
/// malicious one could make us allocate up to 4 GiB
const MAX_FRAME_SIZE: usize = 64 * 1024 * 1024;

/// One end of a two-way message stream. It's always a pair of channels, what's
/// on the other end of them is up to the constructor.
pub struct Connection<Out, In> {
    outgoing: Sender<Out>,
    incoming: Receiver<In>,
}

impl<Out, In> Connection<Out, In> {
    /// Both ends of a connection within the same process. Messages are moved
    /// across as they are, so nothing gets serialized.
    pub fn in_memory_pair() -> (Connection<Out, In>, Connection<In, Out>) {
        let (near_outgoing, far_incoming) = channel();
        let (far_outgoing, near_incoming) = channel();
        (
            Connection {
                outgoing: near_outgoing,
                incoming: near_incoming,
            },
            Connection {
                outgoing: far_outgoing,
                incoming: far_incoming,
            },
        )
    }

    /// Never blocks. `Ok` only means that the message was queued, not that the
    /// other side received it.
    pub fn send(&self, message: Out) -> Result<(), SendError<Out>> {
        self.outgoing.send(message)
    }

    /// Never blocks. Everything received before a disconnect is returned before
    /// `TryRecvError::Disconnected` is.
    pub fn try_recv(&self) -> Result<In, TryRecvError> {
        self.incoming.try_recv()
    }
}

impl<Out, In> Connection<Out, In>
where
    Out: Serialize + Send + 'static,
    In: DeserializeOwned + Send + 'static,
{
    /// Dropping the connection still sends whatever was queued before closing
    /// the stream.
    pub fn tcp(stream: TcpStream) -> io::Result<Self> {
        // Messages are small and should go out right away, not wait to be batched
        stream.set_nodelay(true)?;
        let write_stream = stream.try_clone()?;

        let (outgoing, to_write) = channel();
        let (received, incoming) = channel();

        thread::Builder::new()
            .name("connection-writer".to_string())
            .spawn(move || run_writer(write_stream, to_write))?;
        thread::Builder::new()
            .name("connection-reader".to_string())
            .spawn(move || run_reader(stream, received))?;

        Ok(Self { outgoing, incoming })
    }
}

fn run_writer<Out: Serialize>(mut stream: TcpStream, to_write: Receiver<Out>) {
    for message in to_write {
        if let Err(error) = write_message(&mut stream, &message) {
            log_stream_error("write to", &error);
            // Also stops the reader, so the owner sees a disconnect
            let _ = stream.shutdown(Shutdown::Both);
            return;
        }
    }
    // Only the write half: closing both could discard messages that the other
    // side hasn't read yet. It answers the end of our stream by closing its own.
    let _ = stream.shutdown(Shutdown::Write);
}

fn run_reader<In: DeserializeOwned>(stream: TcpStream, received: Sender<In>) {
    let mut reader = BufReader::new(stream);
    loop {
        match read_message(&mut reader) {
            Ok(Some(message)) => {
                if received.send(message).is_err() {
                    return;
                }
            }
            Ok(None) => return,
            Err(error) => {
                log_stream_error("read from", &error);
                let _ = reader.get_ref().shutdown(Shutdown::Both);
                return;
            }
        }
    }
}

/// Someone leaving abruptly is normal, anything else is likely a bug
fn log_stream_error(operation: &str, error: &io::Error) {
    match error.kind() {
        ErrorKind::ConnectionReset
        | ErrorKind::ConnectionAborted
        | ErrorKind::BrokenPipe
        | ErrorKind::UnexpectedEof => debug!("Connection lost: {error}"),
        _ => error!("Failed to {operation} connection, closing it: {error}"),
    }
}

/// A frame is the length of the message as a big-endian `u32`, followed by the
/// message as JSON
fn write_message<T: Serialize>(writer: &mut impl Write, message: &T) -> io::Result<()> {
    let body = serde_json::to_vec(message)?;
    check_frame_size(body.len())?;

    let mut frame = Vec::with_capacity(size_of::<u32>() + body.len());
    frame.extend_from_slice(&(body.len() as u32).to_be_bytes());
    frame.extend_from_slice(&body);
    writer.write_all(&frame)
}

/// `None` if the stream ended cleanly, i.e. between two messages
fn read_message<T: DeserializeOwned>(reader: &mut impl Read) -> io::Result<Option<T>> {
    let mut length = [0; size_of::<u32>()];
    // `read_exact` can't tell a clean end from one in the middle of the length
    let first_read = loop {
        match reader.read(&mut length) {
            Err(error) if error.kind() == ErrorKind::Interrupted => continue,
            result => break result?,
        }
    };
    if first_read == 0 {
        return Ok(None);
    }
    reader.read_exact(&mut length[first_read..])?;

    let length = u32::from_be_bytes(length) as usize;
    check_frame_size(length)?;
    let mut body = vec![0; length];
    reader.read_exact(&mut body)?;
    Ok(Some(serde_json::from_slice(&body)?))
}

fn check_frame_size(size: usize) -> io::Result<()> {
    if size > MAX_FRAME_SIZE {
        return Err(io::Error::new(
            ErrorKind::InvalidData,
            format!("message of {size} bytes exceeds the limit of {MAX_FRAME_SIZE}"),
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::{net::TcpListener, sync::mpsc::RecvTimeoutError, time::Duration};

    use serde::Deserialize;

    use super::*;

    const TIMEOUT: Duration = Duration::from_secs(10);

    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct Ping(String);

    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct Pong(u32);

    type Pair = (Connection<Ping, Pong>, Connection<Pong, Ping>);

    fn stream_pair() -> (TcpStream, TcpStream) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let near = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
        let (far, _) = listener.accept().unwrap();
        (near, far)
    }

    fn tcp_pair() -> Pair {
        let (near, far) = stream_pair();
        (
            Connection::tcp(near).unwrap(),
            Connection::tcp(far).unwrap(),
        )
    }

    fn recv<Out, In>(connection: &Connection<Out, In>) -> In {
        connection.incoming.recv_timeout(TIMEOUT).unwrap()
    }

    fn assert_disconnects<Out, In>(connection: &Connection<Out, In>) {
        // Blocks until the sender is gone, after which `try_recv` has to agree
        assert!(matches!(
            connection.incoming.recv_timeout(TIMEOUT),
            Err(RecvTimeoutError::Disconnected)
        ));
        assert!(matches!(
            connection.try_recv(),
            Err(TryRecvError::Disconnected)
        ));
    }

    fn check_both_directions_in_order((near, far): Pair) {
        assert!(matches!(near.try_recv(), Err(TryRecvError::Empty)));
        for i in 0..100 {
            near.send(Ping(i.to_string())).unwrap();
            far.send(Pong(i)).unwrap();
        }
        for i in 0..100 {
            assert_eq!(recv(&far), Ping(i.to_string()));
            assert_eq!(recv(&near), Pong(i));
        }
    }

    fn check_queued_messages_survive_drop((near, far): Pair) {
        for i in 0..100 {
            near.send(Ping(i.to_string())).unwrap();
        }
        drop(near);
        for i in 0..100 {
            assert_eq!(recv(&far), Ping(i.to_string()));
        }
        assert_disconnects(&far);
    }

    #[test]
    fn in_memory_both_directions_in_order() {
        check_both_directions_in_order(Connection::in_memory_pair());
    }

    #[test]
    fn tcp_both_directions_in_order() {
        check_both_directions_in_order(tcp_pair());
    }

    #[test]
    fn in_memory_queued_messages_survive_drop() {
        check_queued_messages_survive_drop(Connection::in_memory_pair());
    }

    #[test]
    fn tcp_queued_messages_survive_drop() {
        check_queued_messages_survive_drop(tcp_pair());
    }

    #[test]
    fn tcp_message_larger_than_one_read() {
        let (near, far) = tcp_pair();
        let text = "x".repeat(1024 * 1024);
        near.send(Ping(text.clone())).unwrap();
        assert_eq!(recv(&far), Ping(text));
    }

    #[test]
    fn tcp_malformed_message_disconnects() {
        let (mut raw, far) = stream_pair();
        let connection: Connection<Pong, Ping> = Connection::tcp(far).unwrap();
        raw.write_all(&3u32.to_be_bytes()).unwrap();
        raw.write_all(b"???").unwrap();
        assert_disconnects(&connection);
    }

    #[test]
    fn oversized_frame_is_rejected() {
        let frame = u32::MAX.to_be_bytes();
        let error = read_message::<Ping>(&mut frame.as_slice()).unwrap_err();
        assert_eq!(error.kind(), ErrorKind::InvalidData);
    }

    #[test]
    fn only_a_stream_ending_between_messages_is_clean() {
        let mut frame = Vec::new();
        write_message(&mut frame, &Ping("hello".to_string())).unwrap();

        assert_eq!(read_message::<Ping>(&mut [].as_slice()).unwrap(), None);
        for end in 1..frame.len() {
            let error = read_message::<Ping>(&mut &frame[..end]).unwrap_err();
            assert_eq!(error.kind(), ErrorKind::UnexpectedEof);
        }
        assert_eq!(
            read_message(&mut frame.as_slice()).unwrap(),
            Some(Ping("hello".to_string()))
        );
    }
}
