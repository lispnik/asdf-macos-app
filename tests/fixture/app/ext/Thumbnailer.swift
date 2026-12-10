// A Quick Look thumbnail extension that draws nothing: enough to show that an
// extension compiles, links against a framework of its own, and is signed.
import QuickLookThumbnailing

class Thumbnailer: QLThumbnailProvider {
    override func provideThumbnail(for request: QLFileThumbnailRequest,
                                   _ handler: @escaping (QLThumbnailReply?, Error?) -> Void) {
        handler(nil, nil)
    }
}
